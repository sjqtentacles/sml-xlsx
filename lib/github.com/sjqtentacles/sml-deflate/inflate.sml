(* inflate.sml -- RFC 1951 DEFLATE decompression.

   One decoder core serves the whole-string functions of [Inflate] and the
   incremental [InflateStream]:
     - a bit reader that consumes the input LSB-first (RFC 1951 3.1.1) through
       a small bit buffer, fetching a byte only when it is needed;
     - canonical Huffman decoding from a code-length list (3.2.2): a lookup
       table indexed by the next 9 (literal/length), 6 (distance) or 7 (code
       length) bits answers the short codes in one step, and the per-length
       first-code and count arrays decode the longer ones;
     - the fixed literal/length and distance codes (3.2.6), built once;
     - dynamic codes from the encoded code-length sequence (3.2.7);
     - LZ77 length/distance back-references into a growing output buffer.

   The core works in units (a block header, one symbol with its extra bits and
   distance) and remembers where the current unit began. When the input runs
   out inside a unit it goes back to that point and reports it, so a caller
   can continue with more input; the whole-string functions treat the same
   report as a truncated stream. *)

local

structure Core =
struct
  (* 1 block type, 2 stored length, 3 Huffman code or code set, 4 distance *)
  exception Fail of int
  exception NeedMore   (* the input ended inside a unit *)
  exception Full       (* more output than the caller's limit *)

  val window = 32768

  (* ----- Huffman tables -----
     [fast] is indexed by the next [root] input bits (first bit in the lowest
     position) and holds symbol * 16 + length for every code of at most [root]
     bits, 0 elsewhere. For the rest, and for codes nothing is assigned to,
     [count], [first] and [offs] give per code length the number of codes, the
     first code (3.2.2) and the index of its symbol in [syms], which lists the
     symbols in code order. *)
  type table =
    { fast : int vector, mask : word, maxLen : int,
      count : int vector, first : int vector, offs : int vector,
      syms : int vector }

  (* the low [len] bits of [code] in reverse order *)
  fun revBits (code, len) =
    let
      fun loop (0, _, acc) = acc
        | loop (k, c, acc) = loop (k - 1, c div 2, acc * 2 + c mod 2)
    in
      loop (len, code, 0)
    end

  (* Reject the code-length sets zlib rejects: over-subscribed ones (Kraft sum
     above 1) and incomplete ones. A set with no codes, or with just one code of
     length 1, is let through when [allowSingle] holds: 3.2.7 encodes "one
     distance code" and "no distance codes" that way. *)
  fun checkLengths allowSingle (lengths : int vector) =
    let
      val full = 32768                      (* 2^15, the Kraft sum of 1 *)
      fun weight (0, _) = 0
        | weight (len, w) = if len = 1 then w else weight (len - 1, w div 2)
      val (sum, used) =
        Vector.foldl (fn (len, (sum, used)) =>
                        (sum + weight (len, full div 2),
                         if len > 0 then used + 1 else used)) (0, 0) lengths
    in
      if sum = full
         orelse (allowSingle andalso
                 (used = 0 orelse (used = 1 andalso sum = full div 2)))
      then () else raise Fail 3
    end

  (* Build the decoding table for code lengths indexed by symbol (each 0..15).
     The set must have passed [checkLengths] or be one of the fixed sets. *)
  fun buildTable (rootWanted, lengths : int vector) : table =
    let
      val n = Vector.length lengths
      val maxLen = Vector.foldl Int.max 0 lengths
      val root = Int.max (1, Int.min (rootWanted, maxLen))
      val count = Array.array (16, 0)
      val () = Vector.app
                 (fn len => if len > 0
                            then Array.update (count, len,
                                               Array.sub (count, len) + 1)
                            else ()) lengths
      val first = Array.array (16, 0)
      val offs = Array.array (16, 0)
      fun starts (bits, code) =
        if bits > 15 then ()
        else
          let val code' = (code + Array.sub (count, bits - 1)) * 2 in
            Array.update (first, bits, code');
            Array.update (offs, bits, Array.sub (offs, bits - 1)
                                      + Array.sub (count, bits - 1));
            starts (bits + 1, code')
          end
      val () = starts (1, 0)
      val syms = Array.array (Int.max (n, 1), 0)
      val next = Array.tabulate (16, fn i => Array.sub (offs, i))
      val nextCode = Array.tabulate (16, fn i => Array.sub (first, i))
      val size = Word.toInt (Word.<< (0w1, Word.fromInt root))
      val fast = Array.array (size, 0)
      fun place sym =
        if sym >= n then ()
        else
          let val len = Vector.sub (lengths, sym) in
            (if len = 0 then ()
             else
               let
                 val code = Array.sub (nextCode, len)
               in
                 Array.update (syms, Array.sub (next, len), sym);
                 Array.update (next, len, Array.sub (next, len) + 1);
                 Array.update (nextCode, len, code + 1);
                 if len > root then ()
                 else
                   let
                     val step = Word.toInt (Word.<< (0w1, Word.fromInt len))
                     val entry = sym * 16 + len
                     fun fill i =
                       if i >= size then ()
                       else (Array.update (fast, i, entry); fill (i + step))
                   in
                     fill (revBits (code, len))
                   end
               end);
            place (sym + 1)
          end
      val () = place 0
    in
      { fast = Array.vector fast, mask = Word.fromInt (size - 1),
        maxLen = maxLen, count = Array.vector count,
        first = Array.vector first, offs = Array.vector offs,
        syms = Array.vector syms }
    end

  (* length/distance base+extra tables (RFC 1951 3.2.5) *)
  val lenBase = Vector.fromList [3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,35,43,51,59,
                  67,83,99,115,131,163,195,227,258]
  val lenExtra = Vector.fromList [0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,5,0]
  val distBase = Vector.fromList [1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,257,385,513,769,
                   1025,1537,2049,3073,4097,6145,8193,12289,16385,24577]
  val distExtra = Vector.fromList [0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,9,9,10,10,11,11,
                    12,12,13,13]
  (* order in which code-length code lengths are sent (3.2.7) *)
  val clOrder = Vector.fromList [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15]

  (* the fixed codes (RFC 1951 3.2.6), built once *)
  val fixedLit =
    buildTable (9, Vector.tabulate (288, fn i =>
      if i <= 143 then 8
      else if i <= 255 then 9
      else if i <= 279 then 7
      else 8))
  val fixedDist = buildTable (5, Vector.tabulate (30, fn _ => 5))

  (* Where the decoder is between units. *)
  datatype mode =
      BlockStart                       (* before a block header *)
    | StoredData of int * bool         (* bytes left in a stored block, BFINAL *)
    | Coded of table * table * bool    (* inside a compressed block, BFINAL *)
    | Finished                         (* after the final block *)

  datatype status = Ended | NeedInput | Limit | Failed of int

  (* Where the output goes.
     [Own (seed, limit)]: a buffer of this call's own that starts with [seed]
     (a preset dictionary) and grows by doubling; it holds all the output, and
     never more than [limit] bytes of it.
     [Window {arr, len, base, max}]: the caller's sliding window. [arr] holds
     earlier output in [0, len), of which a back-reference may reach [base,
     len); the decoder appends at [len]. When the array is full the output
     made so far is cut off as a string, and the last 32768 bytes move to the
     front of another array (of at most [slideCap] bytes), so the positions
     below [len] of [arr] itself are never written. At most [max] bytes of
     output are made. *)
  datatype store =
      Own of string * int option
    | Window of {arr : CharArray.array, len : int, base : int, max : int}

  val slideCap = 4 * window

  (* Whether [more] bytes can be added to [produced] without passing [limit],
     for 0 <= produced <= limit and more >= 0. Written as a subtraction so
     that no sum is formed that could leave the range of int. *)
  fun fits {limit : int, produced : int, more : int} =
    produced <= limit andalso more <= limit - produced

  (* Decode from byte [pos] of [input], continuing from the bit buffer and mode
     given, until the final block ends, the input runs out or the output limit
     is reached.

     The result carries the buffer ([buf], of which [len] bytes are used),
     the output as the strings [chunks] (newest first) followed by the bytes
     [outStart, len) of [buf], whether [buf] is another array than the one
     given ([fresh]), and where to continue. After [Ended], [pos - nbits div
     8] is the index after the last byte the stream touched. *)
  fun decode {input : string, pos = pos0 : int, bitbuf = bb0 : word,
              nbits = nb0 : int, mode = mode0 : mode, store : store} =
    let
      val size = String.size input
      val pos = ref pos0
      val bitbuf = ref bb0
      val nbits = ref nb0
      val mode = ref mode0
      (* start of the current unit *)
      val cpPos = ref pos0
      val cpBuf = ref bb0
      val cpN = ref nb0
      fun mark () = (cpPos := !pos; cpBuf := !bitbuf; cpN := !nbits)

      (* ----- output buffer ----- *)
      val slide = case store of Window _ => true | Own _ => false
      val seedLen = case store of
                        Own (seed, _) => String.size seed
                      | Window {len, ...} => len
      val hardCap =
        case store of
            Own (_, SOME m) => (SOME (seedLen + m) handle Overflow => NONE)
          | _ => NONE
      fun clamp n = case hardCap of NONE => n | SOME m => Int.min (n, m)
      val buf =
        ref (case store of
                 Window {arr, ...} => arr
               | Own (seed, _) =>
                   let val a = CharArray.array (clamp (seedLen + 1024), #"\000") in
                     if seedLen = 0 then ()
                     else CharArray.copyVec {src = seed, dst = a, di = 0};
                     a
                   end)
      val cap = ref (CharArray.length (!buf))
      val len = ref seedLen
      (* back-references reach [base, len) *)
      val base = ref (case store of Window {base, ...} => base | Own _ => 0)
      (* Window only: the output is [chunks], [flushed] bytes in all, and then
         [outStart, len) of the buffer; [fresh] once the buffer is an array
         made here. *)
      val maxOut = case store of Window {max, ...} => Int.max (max, 0) | Own _ => 0
      val outStart = ref seedLen
      val flushed = ref 0
      val chunks = ref ([] : string list)
      val fresh = ref false
      (* Writing is allowed below [stop]: the end of the array, or where the
         output reaches [maxOut] if that comes first. *)
      val stop = ref 0
      fun setStop () =
        if not slide then stop := !cap
        else
          let val produced = !flushed + (!len - !outStart) in
            stop := (if fits {limit = maxOut, produced = produced,
                              more = !cap - !len}
                     then !cap
                     else !len + (maxOut - produced))
          end
      val () = setStop ()
      fun atLimit () = case hardCap of NONE => false | SOME m => !cap >= m
      (* Own: the capacity doubles up to the largest array and never passes
         the limit, so only a full buffer has to check it. *)
      fun growOnce () =
        let
          val newCap = clamp (if !cap > CharArray.maxLen div 2
                              then CharArray.maxLen else !cap * 2)
          val nb = CharArray.array (newCap, #"\000")
        in
          CharArraySlice.copy
            {src = CharArraySlice.slice (!buf, 0, SOME (!len)), dst = nb, di = 0};
          buf := nb; cap := newCap; stop := newCap
        end
      (* Window, array full: hand the output so far over as a string and go on
         at the front of an array that is this call's own, keeping the window.
         A small array is replaced by one twice the size first. *)
      fun relocate () =
        let
          val n = !len - !outStart
          val () =
            if n = 0 then ()
            else (chunks := CharArraySlice.vector
                              (CharArraySlice.slice (!buf, !outStart, SOME n))
                            :: !chunks;
                  flushed := !flushed + n)
          val keep = Int.min (!len - !base, window)
          val newCap = if !cap >= slideCap then !cap
                       else Int.min (slideCap, Int.max (1024, 2 * !cap))
          val dst = if !fresh andalso newCap = !cap then !buf
                    else CharArray.array (newCap, #"\000")
        in
          (* the two ranges may overlap when [dst] is [buf]; copy allows it *)
          CharArraySlice.copy
            {src = CharArraySlice.slice (!buf, !len - keep, SOME keep),
             dst = dst, di = 0};
          buf := dst; cap := newCap; fresh := true;
          len := keep; base := 0; outStart := keep;
          setStop ()
        end
      fun full () =
        if slide then
          (if !stop < !cap then raise Full else relocate ();
           if !len < !stop then () else raise Full)
        else if atLimit () then raise Full
        else growOnce ()
      (* Own: past the largest array the update raises Subscript. *)
      fun putChar c =
        (if !len < !stop then () else full ();
         CharArray.update (!buf, !len, c);
         len := !len + 1)
      (* make room for [k] more bytes (at most 65535); false if the limit or
         the largest array is in the way *)
      fun reserve k =
        if !len + k <= !stop then true
        else if slide then
          (if !stop < !cap then false else (relocate (); reserve k))
        else if atLimit () orelse !cap >= CharArray.maxLen then false
        else (growOnce (); reserve k)

      (* copy [length] bytes from [dist] back *)
      fun copyMatch (length, dist) =
        if not (reserve length) then
          let
            fun slowCopy k =
              if k >= length then ()
              else (putChar (CharArray.sub (!buf, !len - dist)); slowCopy (k + 1))
          in
            slowCopy 0
          end
        else if dist >= length then
          (CharArraySlice.copy
             {src = CharArraySlice.slice (!buf, !len - dist, SOME length),
              dst = !buf, di = !len};
           len := !len + length)
        else
          let
            val b = !buf
            val from = !len - dist
            val to = !len
            fun run k =
              if k >= length then ()
              else (CharArray.update (b, to + k, CharArray.sub (b, from + k));
                    run (k + 1))
          in
            run 0; len := to + length
          end

      (* ----- bit reader ----- *)
      fun fetch () =
        (bitbuf := Word.orb (!bitbuf,
                     Word.<< (Word.fromInt (Char.ord (String.sub (input, !pos))),
                              Word.fromInt (!nbits)));
         nbits := !nbits + 8;
         pos := !pos + 1)
      fun need n =
        if !nbits >= n then ()
        else if !pos >= size then raise NeedMore
        else (fetch (); need n)
      (* top up to 15 bits, a whole code, as far as the input goes *)
      fun fill () =
        if !nbits < 15 andalso !pos < size then (fetch (); fill ()) else ()
      fun drop n =
        (bitbuf := Word.>> (!bitbuf, Word.fromInt n); nbits := !nbits - n)
      (* read n bits (0..13), first bit lowest *)
      fun getBits 0 = 0
        | getBits n =
            let
              val () = need n
              val v = Word.toInt (Word.andb (!bitbuf,
                                    Word.<< (0w1, Word.fromInt n) - 0w1))
            in
              drop n; v
            end

      (* codes longer than the lookup table, and unassigned ones *)
      fun slowSym (t : table) =
        let
          val maxLen = #maxLen t
          fun go (len, code) =
            if len > maxLen then raise Fail 3
            else if len > !nbits then raise NeedMore
            else
              let
                val bit = Word.toInt (Word.andb
                            (Word.>> (!bitbuf, Word.fromInt (len - 1)), 0w1))
                val code = code * 2 + bit
                val d = code - Vector.sub (#first t, len)
              in
                if d >= 0 andalso d < Vector.sub (#count t, len)
                then (drop len;
                      Vector.sub (#syms t, Vector.sub (#offs t, len) + d))
                else go (len + 1, code)
              end
        in
          go (1, 0)
        end

      fun getSym (t : table) =
        let
          val () = if !nbits < 15 then fill () else ()
          val e = Vector.sub (#fast t,
                              Word.toInt (Word.andb (!bitbuf, #mask t)))
        in
          if e = 0 then slowSym t
          else
            let val l = e mod 16 in
              if l > !nbits then raise NeedMore else (drop l; e div 16)
            end
        end

      (* ----- blocks ----- *)
      fun afterBlock final = mode := (if final then Finished else BlockStart)

      (* dynamic block: read the code-length code lengths, decode the
         literal/length and distance lengths, build the two tables (3.2.7) *)
      fun dynamicHeader final =
        let
          val hlit = getBits 5 + 257
          val hdist = getBits 5 + 1
          (* symbols 286-287 and distance codes 30-31 never occur (3.2.5) *)
          val () = if hlit > 286 orelse hdist > 30 then raise Fail 3 else ()
          val hclen = getBits 4 + 4
          val clLens = Array.array (19, 0)
          fun readCl i =
            if i >= hclen then ()
            else (Array.update (clLens, Vector.sub (clOrder, i), getBits 3);
                  readCl (i + 1))
          val () = readCl 0
          val () = checkLengths false (Array.vector clLens)
          val clTable = buildTable (7, Array.vector clLens)
          val total = hlit + hdist
          val all = Array.array (total, 0)
          fun fillRun (value, rep, j) =
            if rep = 0 then j
            else if j >= total then raise Fail 3     (* repeat overruns *)
            else (Array.update (all, j, value); fillRun (value, rep - 1, j + 1))
          fun readLens i =
            if i >= total then ()
            else
              let val sym = getSym clTable in
                if sym <= 15 then (Array.update (all, i, sym); readLens (i + 1))
                else if sym = 16 then
                  let
                    val rep = getBits 2 + 3
                    val prev = if i = 0 then raise Fail 3
                               else Array.sub (all, i - 1)
                  in
                    readLens (fillRun (prev, rep, i))
                  end
                else if sym = 17 then readLens (fillRun (0, getBits 3 + 3, i))
                else readLens (fillRun (0, getBits 7 + 11, i))
              end
          val () = readLens 0
          val litLens = Vector.tabulate (hlit, fn i => Array.sub (all, i))
          val distLens = Vector.tabulate (hdist, fn i => Array.sub (all, hlit + i))
          (* without an end-of-block code the block could never end *)
          val () = if Vector.sub (litLens, 256) = 0 then raise Fail 3 else ()
          val () = checkLengths true litLens
          val () = checkLengths true distLens
        in
          mode := Coded (buildTable (9, litLens), buildTable (6, distLens), final)
        end

      fun blockHeader () =
        let
          val final = getBits 1 = 1
          val btype = getBits 2
        in
          case btype of
              0 =>
                let
                  (* skip to the byte boundary; LEN and NLEN follow (3.2.4).
                     Whole bytes already in the bit buffer (at most two) are
                     read from there, and the fourth byte always empties it,
                     so the data starts at [pos]. *)
                  val () = drop (!nbits mod 8)
                  val lenLo = getBits 8
                  val lenHi = getBits 8
                  val nlenLo = getBits 8
                  val nlenHi = getBits 8
                in
                  (* NLEN is the one's complement of LEN *)
                  if lenLo + nlenLo = 255 andalso lenHi + nlenHi = 255 then ()
                  else raise Fail 2;
                  mode := StoredData (lenLo + lenHi * 256, final)
                end
            | 1 => mode := Coded (fixedLit, fixedDist, final)
            | 2 => dynamicHeader final
            | _ => raise Fail 1
        end

      fun storedData (n, final) =
        let
          val k = Int.min (n, size - !pos)
          val () =
            if reserve k then
              (CharArraySlice.copyVec
                 {src = CharVectorSlice.slice (input, !pos, SOME k),
                  dst = !buf, di = !len};
               len := !len + k)
            else
              let
                fun each i =
                  if i >= k then ()
                  else (putChar (String.sub (input, !pos + i)); each (i + 1))
              in
                each 0
              end
        in
          pos := !pos + k;
          if k < n then (mode := StoredData (n - k, final); mark (); raise NeedMore)
          else afterBlock final
        end

      fun codedData (lit, dist, final) =
        let
          fun loop () =
            let
              val () = mark ()
              val sym = getSym lit
            in
              if sym < 256 then (putChar (Char.chr sym); loop ())
              else if sym = 256 then afterBlock final
              else
                let
                  val li = sym - 257
                  val () = if li >= 29 then raise Fail 3 else ()
                  val length =
                    Vector.sub (lenBase, li) + getBits (Vector.sub (lenExtra, li))
                  val dsym = getSym dist
                  val () = if dsym >= 30 then raise Fail 3 else ()
                  val d =
                    Vector.sub (distBase, dsym) + getBits (Vector.sub (distExtra, dsym))
                in
                  if d > !len - !base then raise Fail 4 else ();
                  copyMatch (length, d);
                  loop ()
                end
            end
        in
          loop ()
        end

      fun steps () =
        case !mode of
            Finished => ()
          | BlockStart => (mark (); blockHeader (); steps ())
          | StoredData x => (storedData x; steps ())
          | Coded x => (codedData x; steps ())

      val status =
        (steps (); Ended)
        handle NeedMore =>
                 (pos := !cpPos; bitbuf := !cpBuf; nbits := !cpN; NeedInput)
             | Full => Limit
             | Fail k => Failed k
    in
      { status = status, buf = !buf, len = !len, base = !base,
        outStart = !outStart, chunks = !chunks, fresh = !fresh,
        pos = !pos, bitbuf = !bitbuf, nbits = !nbits, mode = !mode }
    end

  (* the last 32768 bytes of a dictionary are all a stream can reach *)
  fun dictTail dict =
    if String.size dict <= window then dict
    else String.extract (dict, String.size dict - window, NONE)

  (* ----- checksums for the containers -----
     Kept here so this file needs nothing beyond the Basis Library. *)

  (* Adler-32 (RFC 1950 8.2 and 9): two sums modulo 65521, the largest prime
     below 2^16. They are reduced once per 2600 bytes: from a = b = 65520,
     2600 bytes of 255 bring b to at most 1,032,649,020, below 2^30, the
     smallest "largest int" of the compilers in use. *)
  fun adlerUpdate (adler : Word32.word, s : string) =
    let
      val n = String.size s
      fun chunk (i, stop, a, b) =
        if i >= stop then (a, b)
        else
          let val a' = a + Char.ord (String.sub (s, i))
          in chunk (i + 1, stop, a', b + a') end
      fun loop (i, a, b) =
        if i >= n then (a, b)
        else
          let
            val stop = Int.min (n, i + 2600)
            val (a', b') = chunk (i, stop, a, b)
          in
            loop (stop, a' mod 65521, b' mod 65521)
          end
      val (a, b) =
        loop (0, Word32.toInt (Word32.andb (adler, 0wxFFFF)),
              Word32.toInt (Word32.>> (adler, 0w16)))
    in
      Word32.orb (Word32.<< (Word32.fromInt b, 0w16), Word32.fromInt a)
    end

  (* CRC-32 (RFC 1952 8): reflected polynomial 0xEDB88320, one table lookup
     per byte. The table is computed here, entry n being the CRC register
     after the single byte n. *)
  val crcTable =
    Vector.tabulate (256, fn n =>
      let
        fun step (c, 0) = c
          | step (c, k) =
              step (if Word32.andb (c, 0w1) = 0w1
                    then Word32.xorb (0wxEDB88320, Word32.>> (c, 0w1))
                    else Word32.>> (c, 0w1), k - 1)
      in
        step (Word32.fromInt n, 8)
      end)

  (* [crcUpdate (crc a, b) = crc (a ^ b)]; the CRC of no bytes is 0 *)
  fun crcUpdate (crc : Word32.word, s : string) =
    let
      val n = String.size s
      fun loop (i, c) =
        if i >= n then c
        else
          let
            val idx = Word32.toInt (Word32.andb
                        (Word32.xorb (c, Word32.fromInt (Char.ord (String.sub (s, i)))),
                         0wxFF))
          in
            loop (i + 1, Word32.xorb (Vector.sub (crcTable, idx), Word32.>> (c, 0w8)))
          end
    in
      Word32.notb (loop (0, Word32.notb crc))
    end
end

in

structure Inflate :> INFLATE =
struct
  (* The output and the index after the stream, NONE if the limit cut it.
     An output too large for an array ends in Subscript or Overflow. *)
  fun run (limit, dict, input, start) =
    let
      val r = Core.decode {input = input, pos = start, bitbuf = 0w0, nbits = 0,
                           mode = Core.BlockStart,
                           store = Core.Own (Core.dictTail dict, limit)}
      fun output () =
        CharArraySlice.vector
          (CharArraySlice.slice (#buf r, #outStart r, SOME (#len r - #outStart r)))
    in
      case #status r of
          Core.Ended => SOME (output (), SOME (#pos r - #nbits r div 8))
        | Core.Limit => SOME (output (), NONE)
        | Core.NeedInput => NONE
        | Core.Failed _ => NONE
    end
    handle Subscript => NONE
         | Overflow => NONE
         | Size => NONE

  fun inflateFromWithDict {dict} (input, start) =
    case run (NONE, dict, input, start) of
        SOME (out, SOME next) => SOME (out, next)
      | _ => NONE

  fun inflateFrom (input, start) = inflateFromWithDict {dict = ""} (input, start)

  fun inflateMax {max} (input, start) =
    Option.map (fn (out, next) => {output = out, next = next})
      (run (SOME (Int.max (max, 0)), "", input, start))

  fun inflate input = Option.map #1 (inflateFrom (input, 0))

  fun inflateWithDict {dict} input =
    Option.map #1 (inflateFromWithDict {dict = dict} (input, 0))
end

structure InflateStream :> INFLATE_STREAM =
struct
  datatype format = Raw | ZlibFmt | GzipFmt

  datatype error =
      Truncated
    | BadBlockType
    | BadStoredLength
    | BadHuffman
    | BadDistance
    | BadHeader
    | ChecksumMismatch
    | SizeMismatch
    | NeedDictionary of Word32.word
    | TrailingData
    | OutputLimit
    | OutputTooLarge

  datatype 'a result = Ok of 'a | Err of error

  (* Which part of the container the next input byte belongs to. Each stage
     but [Body] and the skipping ones waits until all its bytes are there. *)
  datatype stage =
      ZHead                 (* zlib: CMF, FLG *)
    | ZDict                 (* zlib: DICTID *)
    | GHead of bool         (* gzip: the 10 fixed bytes; true after a member *)
    | GXlen                 (* gzip: XLEN *)
    | GExtra of int         (* gzip: extra field bytes still to skip *)
    | GName                 (* gzip: inside the zero-terminated file name *)
    | GComment              (* gzip: inside the zero-terminated comment *)
    | GHcrc                 (* gzip: header CRC16 *)
    | Body                  (* the DEFLATE stream *)
    | ZTrail                (* zlib: Adler-32 *)
    | GTrail                (* gzip: CRC-32, ISIZE *)
    | Done                  (* raw, zlib: nothing may follow *)

  (* The window is the part [wbase, wlen) of the array [win] (its last 32768
     bytes at most). The array is shared by the states of one stream and is
     only ever appended to: [used] is how much of it has been written, by
     whichever state got furthest. A state with [wlen = !used] is at the end
     and the next [feed] appends in place; any other state is an earlier
     checkpoint, whose bytes below [wlen] are still there, and a [feed] of it
     first copies its window to an array of its own. When the array is full
     the decoder goes on in another one (Core.Window), so nothing a state can
     see is ever overwritten: states behave as immutable values, and a [feed]
     costs time in proportion to the bytes it reads and writes. *)
  type state =
    { format : format,
      dict : string option,      (* the reachable tail of the dictionary *)
      dictId : Word32.word,      (* Adler-32 of the whole dictionary *)
      stage : stage,
      flags : int,               (* gzip FLG of the current member *)
      hcrc : Word32.word,        (* CRC-32 of the gzip header bytes so far *)
      pending : string,          (* input of a unit that is not complete yet *)
      bitbuf : word,
      nbits : int,
      mode : Core.mode,
      win : CharArray.array,
      used : int ref,
      wlen : int,
      wbase : int,
      left : int option,         (* output still allowed ([withLimit]) *)
      adler : Word32.word,       (* of the output so far (zlib) *)
      crc : Word32.word,         (* of this member's output so far (gzip) *)
      total : Word32.word }      (* this member's output size mod 2^32 *)

  (* 2^31 - 1, or the largest int if that is smaller; no literal above 2^30 *)
  val maxFeedOutput =
    let val h = 1073741823 in
      case Int.maxInt of
          NONE => h * 2 + 1
        | SOME m => if m div 2 >= h then h * 2 + 1 else m
    end

  val fits = Core.fits

  fun arrayOf (s, cap) =
    let val a = CharArray.array (Int.max (cap, String.size s), #"\000") in
      CharArray.copyVec {src = s, dst = a, di = 0}; a
    end

  fun make (format, dict) : state =
    let
      val seed = case (format, dict) of (Raw, SOME d) => Core.dictTail d | _ => ""
    in
      { format = format,
        dict = Option.map Core.dictTail dict,
        dictId = (case dict of NONE => 0w0 | SOME d => Core.adlerUpdate (0w1, d)),
        stage = (case format of Raw => Body | ZlibFmt => ZHead | GzipFmt => GHead false),
        flags = 0, hcrc = 0w0, pending = "", bitbuf = 0w0, nbits = 0,
        mode = Core.BlockStart,
        win = arrayOf (seed, 0), used = ref (String.size seed),
        wlen = String.size seed, wbase = 0, left = NONE,
        adler = 0w1, crc = 0w0, total = 0w0 }
    end

  fun init {format} = make (format, NONE)
  fun initWithDict {format, dict} = make (format, SOME dict)

  fun withLimit {maxOutput} (st : state) : state =
    { format = #format st, dict = #dict st, dictId = #dictId st,
      stage = #stage st, flags = #flags st, hcrc = #hcrc st,
      pending = #pending st, bitbuf = #bitbuf st, nbits = #nbits st,
      mode = #mode st, win = #win st, used = #used st, wlen = #wlen st,
      wbase = #wbase st, left = SOME (Int.max (maxOutput, 0)),
      adler = #adler st, crc = #crc st, total = #total st }

  exception Stop of error

  fun coreError 1 = BadBlockType
    | coreError 2 = BadStoredLength
    | coreError 4 = BadDistance
    | coreError _ = BadHuffman

  (* [perCall]: the limit of [feedMax], if any *)
  fun feedWith (perCall : int option) (st : state, chunk : string) =
    let
      val input = if #pending st = "" then chunk else #pending st ^ chunk
      val size = String.size input
      val format = #format st
      val pos = ref 0
      val stage = ref (#stage st)
      val flags = ref (#flags st)
      val hcrc = ref (#hcrc st)
      val bitbuf = ref (#bitbuf st)
      val nbits = ref (#nbits st)
      val mode = ref (#mode st)
      val adler = ref (#adler st)
      val crc = ref (#crc st)
      val total = ref (#total st)
      val outs = ref ([] : string list)

      (* the window; [mine] once this call may write to [win] from [wlen] on,
         [moved] once [win] is another array than the state's *)
      val win = ref (#win st)
      val wlen = ref (#wlen st)
      val wbase = ref (#wbase st)
      val mine = ref false
      val moved = ref false

      (* The output this call may make, and what to say beyond it: the
         caller's limit if there is one within [maxFeedOutput], else the size
         a result can have on every compiler. *)
      val asked =
        case (Option.map (fn m => Int.max (m, 0)) perCall, #left st) of
            (NONE, l) => l
          | (p, NONE) => p
          | (SOME a, SOME b) => SOME (Int.min (a, b))
      val (allowed, beyond) =
        case asked of
            NONE => (maxFeedOutput, OutputTooLarge)
          | SOME m => if m <= maxFeedOutput then (m, OutputLimit)
                      else (maxFeedOutput, OutputTooLarge)
      val made = ref 0

      fun byte i = Char.ord (String.sub (input, !pos + i))
      fun have n = size - !pos >= n
      fun flag mask = (!flags div mask) mod 2 = 1
      (* the header CRC covers every header byte before it; only kept when
         the header has one (FHCRC, RFC 1952 2.3.1) *)
      fun headerBytes n =
        (if flag 2
         then hcrc := Core.crcUpdate (!hcrc, String.substring (input, !pos, n))
         else ();
         pos := !pos + n)
      fun word32 (i, shifts) =
        #2 (List.foldl
              (fn (sh, (k, acc)) =>
                 (k + 1, Word32.orb (acc, Word32.<< (Word32.fromInt (byte (i + k)), sh))))
              (0, 0w0) shifts)
      fun le32 i = word32 (i, [0w0, 0w8, 0w16, 0w24])
      fun be32 i = word32 (i, [0w24, 0w16, 0w8, 0w0])

      (* A new DEFLATE stream: nothing before it can be reached, so the
         window is empty (and stays where it is in the array), or it is the
         dictionary, in an array of this call's own. *)
      fun startBody seed =
        (if seed = "" then wbase := !wlen
         else (win := arrayOf (seed, Int.min (Core.slideCap, 2 * String.size seed));
               wlen := String.size seed; wbase := 0;
               mine := true; moved := true);
         mode := Core.BlockStart; bitbuf := 0w0; nbits := 0;
         adler := 0w1; crc := 0w0; total := 0w0; stage := Body)

      (* after the fixed gzip header (0) or an optional field: the next one,
         in the order extra, name, comment, header CRC (RFC 1952 2.3) *)
      fun gzipNext after =
        if after < 1 andalso flag 4 then stage := GXlen
        else if after < 2 andalso flag 8 then stage := GName
        else if after < 3 andalso flag 16 then stage := GComment
        else if after < 4 andalso flag 2 then stage := GHcrc
        else startBody ""

      (* skip to and over the next zero byte; false if it is not there yet *)
      fun skipZero () =
        let
          fun find i = if i >= size then NONE
                       else if String.sub (input, i) = #"\000" then SOME i
                       else find (i + 1)
        in
          case find (!pos) of
              NONE => (headerBytes (size - !pos); false)
            | SOME i => (headerBytes (i + 1 - !pos); true)
        end

      (* before the first write: an earlier checkpoint gets its own copy of
         its window (see [state]) *)
      fun claim () =
        if !mine then ()
        else if !(#used st) = !wlen then mine := true
        else
          let
            val keep = Int.min (!wlen - !wbase, Core.window)
            val a = CharArray.array
                      (Int.min (Core.slideCap, Int.max (1024, 2 * keep)), #"\000")
          in
            CharArraySlice.copy
              {src = CharArraySlice.slice (!win, !wlen - keep, SOME keep),
               dst = a, di = 0};
            win := a; wlen := keep; wbase := 0; mine := true; moved := true
          end

      fun emit piece =
        if piece = "" then ()
        else
          (outs := piece :: !outs;
           (case format of
                ZlibFmt => adler := Core.adlerUpdate (!adler, piece)
              | GzipFmt => crc := Core.crcUpdate (!crc, piece)
              | Raw => ());
           total := Word32.+ (!total, Word32.fromInt (String.size piece));
           made := !made + String.size piece)

      fun body () =
        let
          val () = claim ()
          val r = Core.decode
                    {input = input, pos = !pos, bitbuf = !bitbuf,
                     nbits = !nbits, mode = !mode,
                     store = Core.Window {arr = !win, len = !wlen, base = !wbase,
                                          max = allowed - !made}}
        in
          List.app emit (List.rev (#chunks r));
          emit (CharArraySlice.vector
                  (CharArraySlice.slice (#buf r, #outStart r,
                                         SOME (#len r - #outStart r))));
          win := #buf r; wlen := #len r; wbase := #base r;
          if #fresh r then moved := true else ();
          pos := #pos r; bitbuf := #bitbuf r; nbits := #nbits r; mode := #mode r;
          case #status r of
              Core.NeedInput => false
            | Core.Failed k => raise Stop (coreError k)
            | Core.Limit => raise Stop beyond
            | Core.Ended =>
                (* The trailer starts at the next byte boundary. Whole bytes
                   left in the bit buffer are given back; they are from this
                   input, since the unit that ended the stream did not fit
                   in the bits an earlier call left over. *)
                (pos := !pos - !nbits div 8; bitbuf := 0w0; nbits := 0;
                 stage := (case format of
                               Raw => Done | ZlibFmt => ZTrail | GzipFmt => GTrail);
                 true)
        end

      (* One stage; false when it has to wait for more input. A header is
         refused as soon as the bytes that are there cannot begin a valid one,
         so a wrong first byte is BadHeader and not a wait for the rest. *)
      fun step () =
        case !stage of
            ZHead =>
              let
                (* CM = 8, window at most 32 KB (RFC 1950 2.2) *)
                val () = if have 1 andalso (byte 0 mod 16 <> 8 orelse byte 0 div 16 > 7)
                         then raise Stop BadHeader else ()
              in
                have 2 andalso
                let
                  val cmf = byte 0 and flg = byte 1
                in
                  (* FCHECK *)
                  if (cmf * 256 + flg) mod 31 <> 0 then raise Stop BadHeader else ();
                  pos := !pos + 2;
                  if (flg div 32) mod 2 = 1 then stage := ZDict else startBody "";
                  true
                end
              end
          | ZDict =>
              have 4 andalso
              let val id = be32 0 in
                case #dict st of
                    SOME d =>
                      if #dictId st = id
                      then (pos := !pos + 4; startBody d; true)
                      else raise Stop (NeedDictionary id)
                  | NONE => raise Stop (NeedDictionary id)
              end
          | GHead _ =>
              let
                (* ID1, ID2, CM = 8, no reserved flag bits (RFC 1952 2.3) *)
                val n = size - !pos
                val () =
                  if (n >= 1 andalso byte 0 <> 0x1f)
                     orelse (n >= 2 andalso byte 1 <> 0x8b)
                     orelse (n >= 3 andalso byte 2 <> 8)
                     orelse (n >= 4 andalso byte 3 >= 32)
                  then raise Stop BadHeader else ()
              in
                have 10 andalso
                (flags := byte 3; hcrc := 0w0;
                 headerBytes 10; gzipNext 0; true)
              end
          | GXlen =>
              have 2 andalso
              let val n = byte 0 + byte 1 * 256
              in headerBytes 2; stage := GExtra n; true end
          | GExtra n =>
              let val k = Int.min (n, size - !pos) in
                headerBytes k;
                if k < n then (stage := GExtra (n - k); false)
                else (gzipNext 1; true)
              end
          | GName => skipZero () andalso (gzipNext 2; true)
          | GComment => skipZero () andalso (gzipNext 3; true)
          | GHcrc =>
              let
                val want = Word32.toInt (Word32.andb (!hcrc, 0wxFFFF))
                val () =
                  if (have 1 andalso byte 0 <> want mod 256)
                     orelse (have 2 andalso byte 1 <> want div 256)
                  then raise Stop BadHeader else ()
              in
                have 2 andalso (pos := !pos + 2; gzipNext 4; true)
              end
          | Body => have 1 andalso body ()
          | ZTrail =>
              have 4 andalso
              (if be32 0 <> !adler then raise Stop ChecksumMismatch else ();
               pos := !pos + 4; stage := Done; true)
          | GTrail =>
              have 8 andalso
              (if le32 0 <> !crc then raise Stop ChecksumMismatch
               else if le32 4 <> !total then raise Stop SizeMismatch
               else ();
               pos := !pos + 8; stage := GHead true; true)
          | Done => if have 1 then raise Stop TrailingData else false

      fun loop () = if step () then loop () else ()
      val () = loop ()
      val out = String.concat (List.rev (!outs))
      (* From here on nothing fails, so the shared mark moves only when the
         state that goes with it is returned. *)
      val used =
        if !moved then ref (!wlen)
        else if !mine then (#used st := !wlen; #used st)
        else #used st
    in
      Ok (out,
          { format = format, dict = #dict st, dictId = #dictId st,
            stage = !stage, flags = !flags, hcrc = !hcrc,
            pending = if !pos >= size then ""
                      else String.extract (input, !pos, NONE),
            bitbuf = !bitbuf, nbits = !nbits, mode = !mode,
            win = !win, used = used, wlen = !wlen, wbase = !wbase,
            left = Option.map (fn l => l - !made) (#left st),
            adler = !adler, crc = !crc, total = !total })
    end
    handle Stop e => Err e
         (* a string or array larger than the compiler has: the limits above
            keep these from happening on the compilers in use *)
         | Size => Err OutputTooLarge
         | Overflow => Err OutputTooLarge
         | Subscript => Err OutputTooLarge

  fun feed (st, chunk) = feedWith NONE (st, chunk)
  fun feedMax {maxOutput} (st, chunk) = feedWith (SOME maxOutput) (st, chunk)

  fun isDone (st : state) =
    case #stage st of
        Done => true
      | GHead true => #pending st = ""
      | _ => false

  fun finish st = if isDone st then Ok () else Err Truncated

  fun all (st, s) =
    case feed (st, s) of
        Err e => Err e
      | Ok (out, st) =>
          (case finish st of Ok () => Ok out | Err e => Err e)

  fun decode {format} s = all (init {format = format}, s)

  fun decodeMax {format, maxOutput} s =
    all (withLimit {maxOutput = maxOutput} (init {format = format}), s)

  fun errorToString Truncated = "truncated stream"
    | errorToString BadBlockType = "invalid block type"
    | errorToString BadStoredLength = "invalid stored block lengths"
    | errorToString BadHuffman = "invalid Huffman code"
    | errorToString BadDistance = "invalid distance too far back"
    | errorToString BadHeader = "invalid header"
    | errorToString ChecksumMismatch = "incorrect data check"
    | errorToString SizeMismatch = "incorrect length check"
    | errorToString (NeedDictionary id) =
        "preset dictionary needed (Adler-32 " ^ Word32.toString id ^ ")"
    | errorToString TrailingData = "data after the end of the stream"
    | errorToString OutputLimit = "more output than the limit allows"
    | errorToString OutputTooLarge = "more output than one call can return"
end

end
