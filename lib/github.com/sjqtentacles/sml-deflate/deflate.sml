(* deflate.sml -- RFC 1951 DEFLATE compression.

   A correctness-first encoder mirroring the structure of inflate.sml:

     - a bit writer that emits the input LSB-first (3.1.1), with a helper
       that emits Huffman codes MSB-first (the only big-endian element);
     - LZ77 match finding with a hash table + chains over a 32 KB window,
       producing a stream of literal / (length, distance) tokens (3.2.5);
     - canonical Huffman code construction from code lengths (3.2.2), shared
       by the fixed trees (3.2.6) and the per-block dynamic trees (3.2.7);
     - length-limited (<= 15-bit) Huffman length generation for dynamic
       blocks, with the run-length encoding of the code-length alphabet.

   `deflate` works out the size of each encoding (stored, fixed, dynamic) of
   the token stream from the symbol counts and writes the smallest, so the
   result is always valid and no worse than stored.

   The second half of the file is the streaming encoder behind `compress`,
   `start`, `write`, `flush` and `finish`: a sliding window, a block every
   16384 tokens, lazy matching from level 4. It shares the Huffman and block
   writing code above. Everything is deterministic. *)

structure Deflate :> DEFLATE =
struct
  (* ----- shared length/distance tables (RFC 1951 3.2.5) ----- *)
  val lenBase = Vector.fromList [3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,35,43,51,59,
                  67,83,99,115,131,163,195,227,258]
  val lenExtra = Vector.fromList [0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,5,0]
  val distBase = Vector.fromList [1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,257,385,513,769,
                   1025,1537,2049,3073,4097,6145,8193,12289,16385,24577]
  val distExtra = Vector.fromList [0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,9,9,10,10,11,11,
                    12,12,13,13]
  (* order in which code-length code lengths are transmitted (3.2.7) *)
  val clOrder = Vector.fromList [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15]

  (* powers of two for bit twiddling (index 0..15) *)
  val pow2 = Vector.fromList [1,2,4,8,16,32,64,128,256,512,1024,2048,4096,8192,16384,32768]
  fun p2 i = Vector.sub (pow2, i)

  (* ----- bit writer ----- *)
  (* state: growable byte buffer, plus the bits (fewer than 8 between calls)
     that do not fill a byte yet, first bit lowest *)
  type writer =
    { buf : CharArray.array ref, cap : int ref, len : int ref,
      acc : word ref, nbits : int ref }

  fun newWriter () : writer =
    { buf = ref (CharArray.array (1024, #"\000")), cap = ref 1024,
      len = ref 0, acc = ref 0w0, nbits = ref 0 }

  fun ensure (w : writer) extra =
    if !(#len w) + extra <= !(#cap w) then ()
    else
      let
        val newCap = ref (!(#cap w))
        val () = while !(#len w) + extra > !newCap do newCap := !newCap * 2
        val nb = CharArray.array (!newCap, #"\000")
      in
        CharArraySlice.copy
          { src = CharArraySlice.slice (!(#buf w), 0, SOME (!(#len w))),
            dst = nb, di = 0 };
        #buf w := nb; #cap w := !newCap
      end

  fun emitByte (w : writer) v =
    (ensure w 1;
     CharArray.update (!(#buf w), !(#len w), Char.chr (v mod 256));
     #len w := !(#len w) + 1)

  (* write the low n bits (n <= 16) of `value`, least-significant bit first
     (3.1.1). At most 7 + 16 bits are held at once. *)
  fun writeBits (w : writer) (value, n) =
    let
      val v = Word.andb (Word.fromInt value, Word.<< (0w1, Word.fromInt n) - 0w1)
      fun out (acc, nb) =
        if nb >= 8
        then (emitByte w (Word.toInt (Word.andb (acc, 0wxFF)));
              out (Word.>> (acc, 0w8), nb - 8))
        else (#acc w := acc; #nbits w := nb)
    in
      out (Word.orb (!(#acc w), Word.<< (v, Word.fromInt (!(#nbits w)))),
           !(#nbits w) + n)
    end

  (* the low `len` bits of `code` in reverse order: Huffman codes are sent
     most-significant bit first (3.1.1), so they are written reversed *)
  fun revBits (code, len) =
    let
      fun loop (0, _, acc) = acc
        | loop (k, c, acc) = loop (k - 1, c div 2, acc * 2 + c mod 2)
    in
      loop (len, code, 0)
    end

  (* write a Huffman code of `len` bits, most-significant bit first *)
  fun writeCode w (code, len) = writeBits w (revBits (code, len), len)

  (* pad the final partial byte with zero bits *)
  fun align (w : writer) =
    if !(#nbits w) > 0
    then (emitByte w (Word.toInt (!(#acc w))); #acc w := 0w0; #nbits w := 0)
    else ()

  (* the whole bytes written so far, which are then forgotten *)
  fun take (w : writer) =
    let
      val s = CharArraySlice.vector (CharArraySlice.slice (!(#buf w), 0, SOME (!(#len w))))
    in
      #len w := 0; s
    end

  fun finish (w : writer) = (align w; take w)

  (* ----- canonical Huffman codes from code lengths (3.2.2) ----- *)
  (* Returns a per-symbol code array (0 where the length is 0/unused). *)
  fun buildCanon (lengths : int vector) =
    let
      val n = Vector.length lengths
      val maxBits = Vector.foldl Int.max 0 lengths
      val blCount = Array.array (maxBits + 1, 0)
      val () = Vector.app
                 (fn len => if len > 0
                            then Array.update (blCount, len, Array.sub (blCount, len) + 1)
                            else ()) lengths
      val nextCode = Array.array (maxBits + 1, 0)
      val () =
        let
          fun loop (bits, code) =
            if bits > maxBits then ()
            else
              let val code' = (code + Array.sub (blCount, bits - 1)) * 2 in
                Array.update (nextCode, bits, code');
                loop (bits + 1, code')
              end
        in
          if maxBits >= 1 then loop (1, 0) else ()
        end
      val codes = Array.array (n, 0)
      val () =
        let
          fun loop sym =
            if sym >= n then ()
            else
              let val len = Vector.sub (lengths, sym) in
                (if len <> 0 then
                   (Array.update (codes, sym, Array.sub (nextCode, len));
                    Array.update (nextCode, len, Array.sub (nextCode, len) + 1))
                 else ());
                loop (sym + 1)
              end
        in
          loop 0
        end
    in
      codes
    end

  (* index into lenBase of each match length 3..258 *)
  val lenIndex =
    Vector.tabulate (259, fn len =>
      let
        fun loop i =
          if i + 1 < 29 andalso len >= Vector.sub (lenBase, i + 1) then loop (i + 1) else i
      in
        loop 0
      end)

  (* Distance symbols: one table for distances 1..256 and one, indexed by
     (distance - 1) div 128, for the rest. From symbol 16 (base 257) on every
     symbol covers a multiple of 128 distances starting at a multiple of 128
     plus 1 (3.2.5), so all distances of one such group share a symbol. *)
  fun distSearch dist =
    let
      fun loop i =
        if i + 1 < 30 andalso dist >= Vector.sub (distBase, i + 1) then loop (i + 1) else i
    in
      loop 0
    end
  val distNear = Vector.tabulate (257, distSearch)
  val distFar = Vector.tabulate (256, fn i => distSearch (i * 128 + 1))
  fun distIndex dist =
    if dist <= 256 then Vector.sub (distNear, dist)
    else Vector.sub (distFar, (dist - 1) div 128)

  (* map a match length (3..258) to (symbol, #extra bits, extra value) *)
  fun lenInfo len =
    let val i = Vector.sub (lenIndex, len)
    in (257 + i, Vector.sub (lenExtra, i), len - Vector.sub (lenBase, i)) end

  (* map a distance (1..32768) to (symbol, #extra bits, extra value) *)
  fun distInfo dist =
    let val i = distIndex dist
    in (i, Vector.sub (distExtra, i), dist - Vector.sub (distBase, i)) end

  (* fixed Huffman code lengths (3.2.6) *)
  val fixedLitLengths =
    Vector.tabulate (288, fn i =>
      if i <= 143 then 8 else if i <= 255 then 9 else if i <= 279 then 7 else 8)
  val fixedDistLengths = Vector.tabulate (30, fn _ => 5)

  (* canonical codes, each bit-reversed over its own length, ready for
     [writeBits] *)
  fun buildCanonRev (lengths : int vector) =
    let val codes = buildCanon lengths in
      Array.tabulate (Vector.length lengths, fn i =>
        revBits (Array.sub (codes, i), Vector.sub (lengths, i)))
    end

  val fixedLitRev = buildCanonRev fixedLitLengths
  val fixedDistRev = buildCanonRev fixedDistLengths
  val fixedLitLenArr = Array.tabulate (288, fn i => Vector.sub (fixedLitLengths, i))
  val fixedDistLenArr = Array.array (30, 5)

  (* ----- LZ77 tokens ----- *)
  datatype token = Lit of int | Mat of int * int   (* literal byte | (len, dist) *)

  val hashSize = 32768               (* hash table buckets (3-byte keys) *)
  val minMatch = 3
  val maxMatch = 258
  val maxDist = 32768

  fun chainFor level =
    case level of
        1 => 16 | 2 => 32 | 3 => 64 | 4 => 128 | 5 => 256
      | 6 => 512 | 7 => 1024 | 8 => 2048 | _ => 4096
  fun niceFor level =
    if level <= 2 then 32 else if level <= 4 then 64 else if level <= 6 then 128 else 258

  (* Tokenise `s` with greedy hash-chain match finding. *)
  fun lz77 (s, level) : token vector =
    let
      val n = String.size s
      val maxChain = chainFor level
      val niceLen = niceFor level
      fun b i = Char.ord (String.sub (s, i))

      val head = Array.array (hashSize, ~1)
      val prev = Array.array (Int.max (n, 1), ~1)
      fun hash i =
        (b i * 7919 + b (i + 1) * 263 + b (i + 2)) mod hashSize

      fun insert i =
        if i + 2 >= n then ()
        else
          let val h = hash i in
            Array.update (prev, i, Array.sub (head, h));
            Array.update (head, h, i)
          end

      (* growable token buffer *)
      val tcap = ref 256
      val tarr = ref (Array.array (!tcap, Lit 0))
      val tlen = ref 0
      fun push tok =
        (if !tlen >= !tcap then
           let val nc = !tcap * 2
               val na = Array.array (nc, Lit 0)
           in Array.copy { src = !tarr, dst = na, di = 0 }; tarr := na; tcap := nc end
         else ();
         Array.update (!tarr, !tlen, tok); tlen := !tlen + 1)

      fun findMatch i =
        if i + minMatch > n then (0, 0)
        else
          let
            val h = hash i
            val limit = Int.min (maxMatch, n - i)
            fun chain (cand, depth, bestLen, bestDist) =
              if cand < 0 orelse depth <= 0
                 orelse (i - cand) > maxDist orelse bestLen >= limit
              then (bestLen, bestDist)
              else
                let
                  (* quick reject: the byte past the current best must match *)
                  val ok = bestLen = 0
                           orelse b (cand + bestLen) = b (i + bestLen)
                in
                  if not ok
                  then chain (Array.sub (prev, cand), depth - 1, bestLen, bestDist)
                  else
                    let
                      fun ml k =
                        if k >= limit then k
                        else if b (cand + k) = b (i + k) then ml (k + 1) else k
                      val len = ml 0
                      val (bl, bd) =
                        if len > bestLen then (len, i - cand) else (bestLen, bestDist)
                    in
                      if bl >= niceLen then (bl, bd)
                      else chain (Array.sub (prev, cand), depth - 1, bl, bd)
                    end
                end
          in
            chain (Array.sub (head, h), maxChain, 0, 0)
          end

      fun loop i =
        if i >= n then ()
        else if i + minMatch > n then (push (Lit (b i)); insert i; loop (i + 1))
        else
          let val (len, dist) = findMatch i in
            if len >= minMatch then
              let
                fun ins j = if j >= i + len then () else (insert j; ins (j + 1))
              in
                push (Mat (len, dist)); ins i; loop (i + len)
              end
            else (push (Lit (b i)); insert i; loop (i + 1))
          end
    in
      loop 0;
      Vector.tabulate (!tlen, fn i => Array.sub (!tarr, i))
    end

  (* ----- emit a token stream given lit/len and distance code tables -----
     The code arrays hold the codes bit-reversed (see [buildCanonRev]). *)
  fun emitTokens w (litRev, litLen : int array, distRev, distLen : int array) toks =
    (Vector.app
       (fn Lit byte =>
              writeBits w (Array.sub (litRev, byte), Array.sub (litLen, byte))
         | Mat (len, dist) =>
              let
                val (lsym, leb, lev) = lenInfo len
                val (dsym, deb, dev) = distInfo dist
              in
                writeBits w (Array.sub (litRev, lsym), Array.sub (litLen, lsym));
                if leb > 0 then writeBits w (lev, leb) else ();
                writeBits w (Array.sub (distRev, dsym), Array.sub (distLen, dsym));
                if deb > 0 then writeBits w (dev, deb) else ()
              end)
       toks;
     (* end-of-block *)
     writeBits w (Array.sub (litRev, 256), Array.sub (litLen, 256)))

  (* ----- stored (uncompressed) blocks (3.2.4) ----- *)
  fun buildStored s =
    let
      val w = newWriter ()
      val n = String.size s
      fun block (off, this, isLast) =
        let
          val nlen = Word.toInt (Word.andb (Word.notb (Word.fromInt this), 0wxFFFF))
        in
          writeBits w (if isLast then 1 else 0, 1);
          writeBits w (0, 2);
          align w;
          emitByte w (this mod 256); emitByte w (this div 256);
          emitByte w (nlen mod 256); emitByte w (nlen div 256);
          ensure w this;
          CharArraySlice.copyVec
            { src = CharVectorSlice.slice (s, off, SOME this),
              dst = !(#buf w), di = !(#len w) };
          #len w := !(#len w) + this
        end
      fun loop off =
        if off >= n then ()
        else
          let
            val this = Int.min (n - off, 65535)
            val isLast = off + this >= n
          in
            block (off, this, isLast); loop (off + this)
          end
    in
      if n = 0 then block (0, 0, true) else loop 0;
      finish w
    end

  (* ----- length-limited Huffman length generation (for dynamic blocks) -----
     Build an optimal Huffman tree from symbol frequencies, then cap code
     lengths at `maxBits` using the classic bit-count redistribution, and
     finally assign lengths canonically (shortest to most-frequent). *)
  datatype htree = Leaf of int | Node of htree * htree

  fun genLengths (freq : int array, alpha, maxBits) =
    let
      val lengths = Array.array (alpha, 0)
      val used = ref []
      val () =
        let fun loop i = if i < 0 then ()
                         else (if Array.sub (freq, i) > 0 then used := i :: !used else ();
                               loop (i - 1))
        in loop (alpha - 1) end
      val usedList = !used                 (* ascending symbols *)
      val numUsed = List.length usedList
    in
      if numUsed = 0 then lengths
      else if numUsed = 1 then
        (Array.update (lengths, List.hd usedList, 1); lengths)
      else
        let
          (* repeatedly merge the two lowest-weight nodes *)
          fun extractMin nodes =
            let
              fun go (best, acc, rest) =
                case rest of
                    [] => (best, acc)
                  | x :: xs =>
                      if #1 x < #1 best then go (x, best :: acc, xs)
                      else go (best, x :: acc, xs)
            in
              case nodes of
                  [] => raise Empty
                | x :: xs => go (x, [], xs)
            end
          fun build nodes =
            case nodes of
                [single] => #2 single
              | _ =>
                  let
                    val (m1, r1) = extractMin nodes
                    val (m2, r2) = extractMin r1
                    val merged = (#1 m1 + #1 m2, Node (#2 m1, #2 m2))
                  in
                    build (merged :: r2)
                  end
          val nodes0 =
            List.map (fn sym => (Array.sub (freq, sym), Leaf sym)) usedList
          val tree = build nodes0
          (* depth of each symbol *)
          val depth = Array.array (alpha, 0)
          fun walk (t, d) =
            case t of
                Leaf sym => Array.update (depth, sym, d)
              | Node (a, b) => (walk (a, d + 1); walk (b, d + 1))
          val () = walk (tree, 0)
          val maxDepth =
            List.foldl (fn (sym, m) => Int.max (m, Array.sub (depth, sym))) 0 usedList
          val maxDepth = Int.max (maxDepth, 1)
          (* index up to max(maxDepth, maxBits): clamp reads high depths, the
             final assignment reads every length up to maxBits *)
          val bl = Array.array (Int.max (maxDepth, maxBits) + 1, 0)
          val () = List.app
                     (fn sym => let val d = Array.sub (depth, sym)
                                in Array.update (bl, d, Array.sub (bl, d) + 1) end)
                     usedList
          (* clamp anything beyond maxBits and rebalance to a valid code *)
          val () =
            if maxDepth > maxBits then
              let
                val () =
                  let fun loop bits =
                        if bits > maxDepth then ()
                        else (Array.update (bl, maxBits, Array.sub (bl, maxBits)
                                                          + Array.sub (bl, bits));
                              Array.update (bl, bits, 0);
                              loop (bits + 1))
                  in loop (maxBits + 1) end
                (* the clamped code is over-subscribed; measure by how much, in
                   units of one maxBits-long code *)
                fun kraft (bits, sum) =
                  if bits > maxBits then sum
                  else kraft (bits + 1, sum + Array.sub (bl, bits) * p2 (maxBits - bits))
                val excess = kraft (1, 0) - p2 maxBits
                (* each step hangs one maxBits-long code beside the deepest
                   shorter one, which lowers the sum by exactly one unit *)
                fun rebalance excess =
                  if excess <= 0 then ()
                  else
                    let
                      fun findBits bits =
                        if Array.sub (bl, bits) = 0 then findBits (bits - 1) else bits
                      val bits = findBits (maxBits - 1)
                    in
                      Array.update (bl, bits, Array.sub (bl, bits) - 1);
                      Array.update (bl, bits + 1, Array.sub (bl, bits + 1) + 2);
                      Array.update (bl, maxBits, Array.sub (bl, maxBits) - 1);
                      rebalance (excess - 1)
                    end
              in
                rebalance excess
              end
            else ()
          (* sort used symbols by frequency desc, then symbol asc *)
          val sorted = Array.fromList usedList
          val () =
            let
              val m = Array.length sorted
              fun key a = (Array.sub (freq, a), a)
              (* greater priority = larger freq, or equal freq and smaller sym *)
              fun gt (a, b) =
                let val (fa, sa) = key a and (fb, sb) = key b in
                  fa > fb orelse (fa = fb andalso sa < sb)
                end
              fun ins i =
                if i >= m then ()
                else
                  let
                    val v = Array.sub (sorted, i)
                    fun shift j =
                      if j >= 0 andalso gt (v, Array.sub (sorted, j))
                      then (Array.update (sorted, j + 1, Array.sub (sorted, j)); shift (j - 1))
                      else Array.update (sorted, j + 1, v)
                  in
                    shift (i - 1); ins (i + 1)
                  end
            in
              ins 1
            end
          (* assign: shortest lengths to the most-frequent symbols *)
          val () =
            let
              val idx = ref 0
              fun assignLen bits =
                if bits > maxBits then ()
                else
                  let
                    val cnt = Array.sub (bl, bits)
                    fun take k =
                      if k >= cnt then ()
                      else (Array.update (lengths, Array.sub (sorted, !idx), bits);
                            idx := !idx + 1; take (k + 1))
                  in
                    take 0; assignLen (bits + 1)
                  end
            in
              assignLen 1
            end
        in
          lengths
        end
    end

  (* A code is usable if it is a complete prefix code, or the single-symbol
     (1-bit) special case that conforming inflate accepts. *)
  fun validPrefix (lens : int array, maxBits) =
    let
      val n = Array.length lens
      val used = ref 0
      val kraft = ref 0
      val () =
        let fun loop i =
              if i >= n then ()
              else (let val l = Array.sub (lens, i) in
                      if l > 0 then (used := !used + 1; kraft := !kraft + p2 (maxBits - l))
                      else ()
                    end; loop (i + 1))
        in loop 0 end
    in
      !used <= 1 orelse !kraft = p2 maxBits
    end

  fun lastNonzero (a : int array) =
    let
      fun loop i =
        if i < 0 then ~1 else if Array.sub (a, i) <> 0 then i else loop (i - 1)
    in
      loop (Array.length a - 1)
    end

  (* run-length encode a code-length sequence into (sym, #extra, extra) items
     using symbols 0-15 (literal), 16 (copy prev 3-6), 17 (zeros 3-10),
     18 (zeros 11-138). *)
  fun buildRLE (combined : int array, seqLen) =
    let
      val acc = ref []
      fun add x = acc := x :: !acc
      fun loop i =
        if i >= seqLen then ()
        else
          let
            val v = Array.sub (combined, i)
            fun runEnd j =
              if j < seqLen andalso Array.sub (combined, j) = v then runEnd (j + 1) else j
            val j = runEnd (i + 1)
            val runlen = j - i
          in
            (if v = 0 then
               let
                 fun zr r =
                   if r <= 0 then ()
                   else if r >= 11 then
                     let val t = Int.min (r, 138) in add (18, 7, t - 11); zr (r - t) end
                   else if r >= 3 then add (17, 3, r - 3)   (* consumes 3..10 *)
                   else (add (0, 0, 0); zr (r - 1))
               in zr runlen end
             else
               (add (v, 0, 0);
                let
                  fun rr r =
                    if r <= 0 then ()
                    else if r >= 3 then
                      let val t = Int.min (r, 6) in add (16, 2, t - 3); rr (r - t) end
                    else (add (v, 0, 0); rr (r - 1))
                in rr (runlen - 1) end));
            loop j
          end
    in
      loop 0; List.rev (!acc)
    end

  (* ----- choosing and writing a block -----
     Symbol counts decide the block type: the cost in bits of each encoding
     follows from them, so only the cheapest one is written. *)

  type plan =
    { litLens : int array, distLens : int array, clLens : int array,
      hlit : int, hdist : int, hclen : int, rle : (int * int * int) list }

  (* Code lengths and header layout of a dynamic block (3.2.7) for the given
     counts; NONE if the generated lengths are not a usable code. *)
  fun planDynamic (litFreq : int array, distFreq : int array) : plan option =
    let
      val litLens = genLengths (litFreq, 286, 15)
      val anyDist = lastNonzero distFreq >= 0
      val distLens =
        if anyDist then genLengths (distFreq, 30, 15)
        else let val a = Array.array (30, 0) in Array.update (a, 0, 1); a end
    in
      if not (validPrefix (litLens, 15))
         orelse (anyDist andalso not (validPrefix (distLens, 15)))
      then NONE
      else
        let
          val hlit = Int.max (257, lastNonzero litLens + 1)
          val hdist = Int.max (1, lastNonzero distLens + 1)
          val seqLen = hlit + hdist
          val combined =
            Array.tabulate (seqLen, fn i =>
              if i < hlit then Array.sub (litLens, i) else Array.sub (distLens, i - hlit))
          val rle = buildRLE (combined, seqLen)
          val clFreq = Array.array (19, 0)
          val () = List.app (fn (sym, _, _) =>
                     Array.update (clFreq, sym, Array.sub (clFreq, sym) + 1)) rle
          val clLens = genLengths (clFreq, 19, 7)
          val hclen =
            let
              fun loop k =
                if k < 0 then 4
                else if Array.sub (clLens, Vector.sub (clOrder, k)) <> 0
                then Int.max (k + 1, 4)
                else loop (k - 1)
            in loop 18 end
        in
          if not (validPrefix (clLens, 7)) then NONE
          else SOME { litLens = litLens, distLens = distLens, clLens = clLens,
                      hlit = hlit, hdist = hdist, hclen = hclen, rle = rle }
        end
    end

  (* Costs are summed in LargeInt: a count times a code length can pass the
     31-bit int range for inputs of a few hundred megabytes. *)
  fun big i = LargeInt.fromInt i
  fun weighted (freq : int array, cost : int -> int) =
    Array.foldli (fn (i, f, acc) =>
                    if f = 0 then acc else LargeInt.+ (acc, LargeInt.* (big f, big (cost i))))
                 (big 0) freq

  (* bits of the extra-bits fields of all length and distance symbols *)
  fun extraCost (litFreq, distFreq) =
    LargeInt.+
      (weighted (litFreq, fn i => if i < 257 then 0 else Vector.sub (lenExtra, i - 257)),
       weighted (distFreq, fn i => Vector.sub (distExtra, i)))

  (* bits of a fixed block, block header included *)
  fun fixedCost (litFreq, distFreq) =
    LargeInt.+ (big 3,
      LargeInt.+ (extraCost (litFreq, distFreq),
        LargeInt.+ (weighted (litFreq, fn i => Vector.sub (fixedLitLengths, i)),
                    weighted (distFreq, fn _ => 5))))

  (* bits of a dynamic block, block header included *)
  fun dynamicCost (p : plan, litFreq, distFreq) =
    let
      val header =
        List.foldl (fn ((sym, extraBits, _), acc) =>
                      acc + Array.sub (#clLens p, sym) + extraBits)
                   (3 + 14 + 3 * #hclen p) (#rle p)
    in
      LargeInt.+ (big header,
        LargeInt.+ (extraCost (litFreq, distFreq),
          LargeInt.+ (weighted (litFreq, fn i => Array.sub (#litLens p, i)),
                      weighted (distFreq, fn i => Array.sub (#distLens p, i)))))
    end

  fun bytesOf bits = LargeInt.div (LargeInt.+ (bits, big 7), big 8)

  (* the block header and code description of a dynamic block *)
  fun writeDynamicHeader w (final, p : plan) =
    let
      val clLens = #clLens p
      val clRev = buildCanonRev (Array.vector clLens)
    in
      writeBits w (if final then 1 else 0, 1);
      writeBits w (2, 2);              (* BTYPE  = 10 (dynamic) *)
      writeBits w (#hlit p - 257, 5);
      writeBits w (#hdist p - 1, 5);
      writeBits w (#hclen p - 4, 4);
      let fun loop k =
            if k >= #hclen p then ()
            else (writeBits w (Array.sub (clLens, Vector.sub (clOrder, k)), 3);
                  loop (k + 1))
      in loop 0 end;
      List.app
        (fn (sym, extraBits, extraVal) =>
           (writeBits w (Array.sub (clRev, sym), Array.sub (clLens, sym));
            if extraBits > 0 then writeBits w (extraVal, extraBits) else ()))
        (#rle p)
    end

  (* literal/length and distance counts of a token stream, end-of-block
     included *)
  fun countTokens toks =
    let
      val litFreq = Array.array (286, 0)
      val distFreq = Array.array (30, 0)
      fun bump (a, i) = Array.update (a, i, Array.sub (a, i) + 1)
    in
      Vector.app
        (fn Lit byte => bump (litFreq, byte)
          | Mat (len, dist) =>
              (bump (litFreq, 257 + Vector.sub (lenIndex, len));
               bump (distFreq, distIndex dist)))
        toks;
      bump (litFreq, 256);
      (litFreq, distFreq)
    end

  (* ----- fixed-Huffman block (3.2.6) ----- *)
  fun buildFixed toks =
    let val w = newWriter () in
      writeBits w (1, 1);          (* BFINAL = 1 *)
      writeBits w (1, 2);          (* BTYPE  = 01 (fixed) *)
      emitTokens w (fixedLitRev, fixedLitLenArr, fixedDistRev, fixedDistLenArr) toks;
      finish w
    end

  (* ----- dynamic-Huffman block (3.2.7) ----- *)
  fun buildDynamic (p : plan, toks) =
    let val w = newWriter () in
      writeDynamicHeader w (true, p);
      emitTokens w (buildCanonRev (Array.vector (#litLens p)), #litLens p,
                    buildCanonRev (Array.vector (#distLens p)), #distLens p) toks;
      finish w
    end

  (* One block for the whole input: the smallest of stored, fixed and dynamic,
     the earlier one on a tie. *)
  fun deflate {level} s =
    if level <= 0 then buildStored s
    else
      let
        val toks = lz77 (s, level)
        val (litFreq, distFreq) = countTokens toks
        val n = String.size s
        val storedSize =
          if n = 0 then big 5
          else LargeInt.+ (big n, LargeInt.* (big 5, big ((n - 1) div 65535 + 1)))
        val fixedSize = bytesOf (fixedCost (litFreq, distFreq))
        val plan = planDynamic (litFreq, distFreq)
        val bestSize = LargeInt.min (storedSize, fixedSize)
        fun best () = if storedSize <= fixedSize then buildStored s else buildFixed toks
      in
        case plan of
            NONE => best ()
          | SOME p =>
              if bestSize <= bytesOf (dynamicCost (p, litFreq, distFreq))
              then best () else buildDynamic (p, toks)
      end

  (* ----- the streaming encoder -----
     [deflate] above reads the whole input before it writes one block. The
     encoder below takes the input in pieces, keeps a sliding window of the
     last 32768 bytes (RFC 1951 2: "the compressor ... uses a 32K window") and
     starts a new block every [blockTokens] tokens, so each part of the input
     gets Huffman codes of its own.

     Match finding follows the scheme RFC 1951 section 4 describes: 3-byte
     hash chains, and from level 4 on "lazy matching": a match is held back
     one byte, and dropped for a literal if the next position has a longer
     one.

     How hard to search is tuned the way zlib tunes it. The following values
     and rules are taken from zlib 1.2.12, deflate.c, by Jean-loup Gailly and
     Mark Adler; no code is taken from zlib:
       - the four numbers per level in [params] (a match this long shortens
         the search; lazy search stops above this; a match this long ends the
         search; chain links followed): zlib's configuration_table, fields
         good_length, max_lazy, nice_length and max_chain of levels 1-9, and
         which levels match lazily (4-9). At levels 1-3 zlib gives max_lazy
         another meaning; it is not used here and written as 0;
       - [tooFar] = 4096, zlib's TOO_FAR: a match of the shortest length
         that lies further back than this is dropped;
       - the rule that only a quarter of the chain is searched once the match
         held back has reached the "good" length (in zlib: chain_length >>= 2
         when prev_length >= good_match).
     zlib's notice, as its licence asks of those who use its source:

       Copyright (C) 1995-2022 Jean-loup Gailly and Mark Adler

       This software is provided 'as-is', without any express or implied
       warranty.  In no event will the authors be held liable for any damages
       arising from the use of this software.

       Permission is granted to anyone to use this software for any purpose,
       including commercial applications, and to alter it and redistribute it
       freely, subject to the following restrictions:

       1. The origin of this software must not be misrepresented; you must not
          claim that you wrote the original software. If you use this software
          in a product, an acknowledgment in the product documentation would be
          appreciated but is not required.
       2. Altered source versions must be plainly marked as such, and must not be
          misrepresented as being the original software.
       3. This notice may not be removed or altered from any source distribution.

       Jean-loup Gailly        Mark Adler
       jloup@gzip.org          madler@alumni.caltech.edu

     This file is not zlib and is not an altered version of it; the rest of
     it is under this repository's own licence. *)

  datatype flush = SyncFlush | FullFlush

  val winCap = 262144        (* window buffer: slides when this is full *)
  val blockTokens = 16384
  val minLook = 262          (* longest match + shortest match + 1 *)
  val tooFar = 4096          (* zlib's TOO_FAR: a 3-byte match further back
                                costs more than 3 literals *)

  type encoder =
    { level : int, lazy : bool, good : int, maxLazy : int, nice : int,
      chain : int,
      w : writer,
      (* win[0..n) is input; positions below [pos] are tokenised, below
         [covered] written into tokens of this or an earlier block, and
         [blockStart] is where the current block began. Positions below [ins]
         are in the hash table. *)
      win : CharArray.array ref, n : int ref, pos : int ref,
      blockStart : int ref, covered : int ref, ins : int ref,
      head : int array,        (* hash -> latest position, ~1 if none *)
      prev : int array,        (* position mod 32768 -> earlier position *)
      (* tokens of the current block: a literal is (byte, 0), a match
         (length, distance) *)
      tokL : int array, tokD : int array, ntok : int ref,
      (* lazy matching: the match found at pos - 1, and whether the byte
         there is still waiting to be written as a literal *)
      havePrev : bool ref, prevLen : int ref, prevDist : int ref,
      finished : bool ref }

  fun params level =
    (* (lazy, good, maxLazy, nice, chain) *)
    case level of
        1 => (false, 4, 0, 8, 4)
      | 2 => (false, 4, 0, 16, 8)
      | 3 => (false, 4, 0, 32, 32)
      | 4 => (true, 4, 4, 16, 16)
      | 5 => (true, 8, 16, 32, 32)
      | 6 => (true, 8, 16, 128, 128)
      | 7 => (true, 8, 32, 128, 256)
      | 8 => (true, 32, 128, 258, 1024)
      | _ => (true, 32, 258, 258, 4096)

  fun startWithDict {level, dict} : encoder =
    let
      val (lazy, good, maxLazy, nice, chain) = params level
      val dlen = Int.min (String.size dict, maxDist)
      val coded = level > 0
      val win = CharArray.array (dlen + 2048, #"\000")
      val () = CharArraySlice.copyVec
                 { src = CharVectorSlice.slice (dict, String.size dict - dlen, NONE),
                   dst = win, di = 0 }
    in
      { level = level, lazy = lazy, good = good, maxLazy = maxLazy, nice = nice,
        chain = chain, w = newWriter (),
        win = ref win, n = ref dlen, pos = ref dlen, blockStart = ref dlen,
        covered = ref dlen, ins = ref 0,
        head = Array.array (if coded then hashSize else 0, ~1),
        prev = Array.array (if coded then maxDist else 0, ~1),
        tokL = Array.array (if coded then blockTokens else 0, 0),
        tokD = Array.array (if coded then blockTokens else 0, 0),
        ntok = ref 0, havePrev = ref false, prevLen = ref 0, prevDist = ref 0,
        finished = ref false }
    end

  fun start {level} = startWithDict {level = level, dict = ""}

  fun slot p = Word.toInt (Word.andb (Word.fromInt p, 0wx7FFF))

  (* one stored block (3.2.4) of win[from, from + count) *)
  fun writeStored (e : encoder, from, count, final) =
    let
      val w = #w e
      val nlen = 65535 - count
    in
      writeBits w (if final then 1 else 0, 1);
      writeBits w (0, 2);
      align w;
      emitByte w (count mod 256); emitByte w (count div 256);
      emitByte w (nlen mod 256); emitByte w (nlen div 256);
      ensure w count;
      CharArraySlice.copy
        { src = CharArraySlice.slice (!(#win e), from, SOME count),
          dst = !(#buf w), di = !(#len w) };
      #len w := !(#len w) + count
    end

  (* End the current block: write its tokens with the cheapest of the three
     encodings. Stored is possible while the block's input, at most 65535
     bytes, is still in the window buffer; [slide] keeps it there. *)
  fun endBlock (e : encoder, final) =
    let
      val w = #w e
      val ntok = !(#ntok e)
      val from = !(#blockStart e)
      val span = !(#covered e) - from
      val tokL = #tokL e and tokD = #tokD e
      fun emit (litRev, litLen : int array, distRev, distLen : int array) =
        let
          fun loop i =
            if i >= ntok then ()
            else
              let val l = Array.sub (tokL, i) and d = Array.sub (tokD, i) in
                (if d = 0
                 then writeBits w (Array.sub (litRev, l), Array.sub (litLen, l))
                 else
                   let
                     val li = Vector.sub (lenIndex, l)
                     val di = distIndex d
                     val leb = Vector.sub (lenExtra, li)
                     val deb = Vector.sub (distExtra, di)
                   in
                     writeBits w (Array.sub (litRev, 257 + li), Array.sub (litLen, 257 + li));
                     if leb > 0 then writeBits w (l - Vector.sub (lenBase, li), leb) else ();
                     writeBits w (Array.sub (distRev, di), Array.sub (distLen, di));
                     if deb > 0 then writeBits w (d - Vector.sub (distBase, di), deb) else ()
                   end);
                loop (i + 1)
              end
        in
          loop 0;
          writeBits w (Array.sub (litRev, 256), Array.sub (litLen, 256))
        end
      fun fixed () =
        (writeBits w (if final then 1 else 0, 1);
         writeBits w (1, 2);
         emit (fixedLitRev, fixedLitLenArr, fixedDistRev, fixedDistLenArr))
    in
      if #level e <= 0 then
        (if span > 0 orelse final then writeStored (e, from, span, final) else ())
      else if ntok = 0 then
        (if final then fixed () else ())
      else
        let
          val litFreq = Array.array (286, 0)
          val distFreq = Array.array (30, 0)
          fun bump (a, i) = Array.update (a, i, Array.sub (a, i) + 1)
          fun count i =
            if i >= ntok then ()
            else
              (if Array.sub (tokD, i) = 0 then bump (litFreq, Array.sub (tokL, i))
               else (bump (litFreq, 257 + Vector.sub (lenIndex, Array.sub (tokL, i)));
                     bump (distFreq, distIndex (Array.sub (tokD, i))));
               count (i + 1))
          val () = (count 0; bump (litFreq, 256))
          val fixedBits = fixedCost (litFreq, distFreq)
          val plan = planDynamic (litFreq, distFreq)
          val dynBits =
            case plan of
                NONE => NONE
              | SOME p => SOME (dynamicCost (p, litFreq, distFreq))
          val codedBits =
            case dynBits of
                NONE => fixedBits
              | SOME d => LargeInt.min (d, fixedBits)
          (* header bits, padding to the byte boundary, LEN, NLEN, data *)
          val pad = (8 - (!(#nbits w) + 3) mod 8) mod 8
          val storedBits = big (3 + pad + 32 + 8 * Int.min (span, 65535))
        in
          if span <= 65535 andalso storedBits < codedBits
          then writeStored (e, from, span, final)
          else
            case (plan, dynBits) of
                (SOME p, SOME d) =>
                  if d < fixedBits
                  then (writeDynamicHeader w (final, p);
                        emit (buildCanonRev (Array.vector (#litLens p)), #litLens p,
                              buildCanonRev (Array.vector (#distLens p)), #distLens p))
                  else fixed ()
              | _ => fixed ()
        end;
      #blockStart e := !(#covered e);
      #ntok e := 0
    end

  fun pushToken (e : encoder, l, d) =
    let val k = !(#ntok e) in
      Array.update (#tokL e, k, l);
      Array.update (#tokD e, k, d);
      #covered e := !(#covered e) + (if d = 0 then 1 else l);
      #ntok e := k + 1;
      if k + 1 >= blockTokens then endBlock (e, false) else ()
    end

  (* Enter position i into the hash table; the earlier position with the same
     hash, or ~1. Needs win[i .. i+2]. *)
  fun insert (e : encoder, win, i) =
    let
      fun b j = Char.ord (CharArray.sub (win, j))
      val h = (b i * 7919 + b (i + 1) * 263 + b (i + 2)) mod hashSize
      val cand = Array.sub (#head e, h)
    in
      Array.update (#prev e, slot i, cand);
      Array.update (#head e, h, i);
      cand
    end

  (* enter the positions below [upTo] that are not in the table yet and have
     their three bytes *)
  fun catchUp (e : encoder, win, upTo) =
    let
      val n = !(#n e)
      fun loop i =
        if i < upTo andalso i + 2 < n then (ignore (insert (e, win, i)); loop (i + 1))
        else #ins e := i
    in
      loop (!(#ins e))
    end

  (* The longest match for position [pos] among the chain starting at [cand],
     following at most [depth] links: (length, distance) of one longer than
     [minLen], the nearest of the longest, or (0, 0). *)
  fun search (e : encoder, win, pos, cand0, depth0, minLen) =
    let
      val limit = Int.min (maxMatch, !(#n e) - pos)
      val nice = #nice e
      val prev = #prev e
      fun b j = CharArray.sub (win, j)
      fun matchLen (cand, k) =
        if k < limit andalso b (cand + k) = b (pos + k) then matchLen (cand, k + 1) else k
      fun chain (cand, depth, bestLen, bestDist) =
        if cand < 0 orelse depth <= 0 orelse pos - cand > maxDist
        then (bestLen, bestDist)
        else
          let
            (* a longer match has to agree at offset bestLen *)
            val len = if b (cand + bestLen) = b (pos + bestLen)
                      then matchLen (cand, 0) else 0
            val (bl, bd) = if len > bestLen then (len, pos - cand)
                           else (bestLen, bestDist)
          in
            if bl >= nice orelse bl >= limit then (bl, bd)
            else
              (* links go strictly backwards; a slot reused by a newer
                 position ends the chain *)
              let val next = Array.sub (prev, slot cand) in
                if next < cand then chain (next, depth - 1, bl, bd) else (bl, bd)
              end
          end
    in
      if minLen >= limit then (0, 0)
      else
        let val (bl, bd) = chain (cand0, depth0, minLen, 0)
        in if bl > minLen then (bl, bd) else (0, 0) end
    end

  (* Tokenise as far as the input allows. Unless [all] is set a position is
     only handled once a longest match could be seen in full, so the tokens do
     not depend on how the input was cut into [write] calls. *)
  fun process (e : encoder, all) =
    let
      val win = !(#win e)
      val n = !(#n e)
      val pos = #pos e
      val needed = if all then 1 else minLook
      fun lit p = pushToken (e, Char.ord (CharArray.sub (win, p)), 0)
      (* the chain for the current position, which is entered first *)
      fun enter p = (catchUp (e, win, p); #ins e := p + 1; insert (e, win, p))

      fun greedy () =
        if n - !pos < needed then ()
        else
          let
            val p = !pos
            val (len, dist) =
              if n - p < minMatch then (0, 0)
              else search (e, win, p, enter p, #chain e, minMatch - 1)
          in
            if len >= minMatch then (pushToken (e, len, dist); pos := p + len)
            else (lit p; pos := p + 1);
            greedy ()
          end

      fun lazy () =
        if n - !pos < needed then ()
        else
          let
            val p = !pos
            val pl = !(#prevLen e) and pd = !(#prevDist e)
            val (cl, cd) =
              if n - p < minMatch then (0, 0)
              else
                let val cand = enter p in
                  if pl >= #maxLazy e then (0, 0)
                  else
                    let
                      val depth = if pl >= #good e then #chain e div 4 else #chain e
                      val (l, d) = search (e, win, p, cand, depth,
                                           Int.max (pl, minMatch - 1))
                    in
                      if l = minMatch andalso d > tooFar then (0, 0) else (l, d)
                    end
                end
          in
            if pl >= minMatch andalso cl <= pl then
              (* the match at p - 1 stands *)
              (pushToken (e, pl, pd);
               pos := p - 1 + pl; #havePrev e := false; #prevLen e := 0)
            else
              (* the byte at p - 1, if it is waiting, goes out as a literal
                 and position p waits in its place *)
              (if !(#havePrev e) then lit (p - 1) else #havePrev e := true;
               #prevLen e := cl; #prevDist e := cd; pos := p + 1);
            lazy ()
          end
    in
      if #level e <= 0 then
        let
          fun blocks () =
            if n - !(#blockStart e) >= 65535
            then (#covered e := !(#blockStart e) + 65535; endBlock (e, false); blocks ())
            else ()
        in
          blocks ();
          if all then #covered e := n else ();
          pos := !(#covered e)
        end
      else if #lazy e then
        (lazy ();
         if all andalso !(#havePrev e)
         then (lit (!pos - 1); #havePrev e := false; #prevLen e := 0)
         else ())
      else greedy ()
    end

  (* Drop input from the front of the window buffer, a multiple of 32768
     bytes so that [slot] still names the same positions. Kept: 32768 bytes
     before [pos] for matches, and the current block while it can still
     become a stored block. *)
  fun slide (e : encoder) =
    let
      val low = !(#pos e) - maxDist
      val low = if !(#covered e) - !(#blockStart e) <= 65535
                then Int.min (low, !(#blockStart e)) else low
      val shift = (low div maxDist) * maxDist
      fun move r = r := !r - shift
      fun adjust a = Array.modify (fn v => if v < shift then ~1 else v - shift) a
    in
      if shift <= 0 then raise Fail "Deflate: window buffer too small"
      else
        (CharArraySlice.copy
           { src = CharArraySlice.slice (!(#win e), shift, SOME (!(#n e) - shift)),
             dst = !(#win e), di = 0 };
         move (#n e); move (#pos e); move (#blockStart e); move (#covered e);
         move (#ins e);
         adjust (#head e); adjust (#prev e))
    end

  (* room for at least one more input byte *)
  fun makeRoom (e : encoder) =
    let val cap = CharArray.length (!(#win e)) in
      if !(#n e) < cap then ()
      else if cap < winCap then
        let val nw = CharArray.array (Int.min (cap * 2, winCap), #"\000") in
          CharArraySlice.copy
            { src = CharArraySlice.slice (!(#win e), 0, SOME (!(#n e))),
              dst = nw, di = 0 };
          #win e := nw
        end
      else slide e
    end

  fun live (e : encoder) =
    if !(#finished e) then raise Fail "Deflate: encoder already finished" else ()

  fun write (e : encoder, s) =
    let
      val size = String.size s
      fun go off =
        if off >= size then ()
        else
          let
            val () = makeRoom e
            val k = Int.min (size - off, CharArray.length (!(#win e)) - !(#n e))
          in
            CharArraySlice.copyVec
              { src = CharVectorSlice.slice (s, off, SOME k),
                dst = !(#win e), di = !(#n e) };
            #n e := !(#n e) + k;
            process (e, false);
            go (off + k)
          end
    in
      live e; go 0; (take (#w e), e)
    end

  fun flush (e : encoder, kind) =
    let val w = #w e in
      live e;
      process (e, true);
      endBlock (e, false);
      (* an empty stored block: ends on a byte boundary with 00 00 FF FF *)
      writeBits w (0, 1); writeBits w (0, 2); align w;
      emitByte w 0; emitByte w 0; emitByte w 255; emitByte w 255;
      (case kind of
           SyncFlush => ()
         | FullFlush =>
             (* forget the past: no later match reaches before this point *)
             (Array.modify (fn _ => ~1) (#head e); #ins e := !(#pos e)));
      (take w, e)
    end

  fun finishEncoder (e : encoder) =
    (live e;
     process (e, true);
     endBlock (e, true);
     #finished e := true;
     finish (#w e))

  fun compress {level} s =
    let
      val e = start {level = level}
      val (a, e) = write (e, s)
    in
      a ^ finishEncoder e
    end

  fun deflateWithDict {level, dict} s =
    let
      val e = startWithDict {level = level, dict = dict}
      val (a, e) = write (e, s)
    in
      a ^ finishEncoder e
    end

  val finish = finishEncoder
end
