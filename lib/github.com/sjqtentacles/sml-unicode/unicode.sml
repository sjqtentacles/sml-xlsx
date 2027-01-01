(* unicode.sml

   Implementation of UNICODE. Pure SML, no FFI / threads / clock; all behaviour
   is a deterministic function of the input and the vendored `UnicodeData` and
   `UnicodeDataExtra` tables. Bit twiddling in the codecs is done with plain integer arithmetic
   (div / mod) so the code is identical under MLton and Poly/ML. *)

structure Unicode :> UNICODE =
struct

  exception Malformed of string

  datatype endian = BE | LE
  datatype form = NFC | NFD | NFKC | NFKD
  datatype 'a result = Ok of 'a | Err of {offset : int, reason : string}

  (* ----------------------------------------------------------------- *)
  (* small helpers                                                      *)
  (* ----------------------------------------------------------------- *)

  fun inRange lo hi x = x >= lo andalso x <= hi

  (* Binary search in a vector sorted by codepoint. `order` compares the
     codepoint sought with an entry. *)
  fun search order v =
    let
      fun go (lo, hi) =
        if lo >= hi then NONE
        else
          let
            val mid = (lo + hi) div 2
            val e = Vector.sub (v, mid)
          in
            case order e of
              EQUAL => SOME e
            | LESS => go (lo, mid)
            | GREATER => go (mid + 1, hi)
          end
    in go (0, Vector.length v) end

  (* value of cp in a (lo, hi, value) range table, or the default *)
  fun rangeValue table default cp =
    case search (fn (lo, hi, _) => if cp < lo then LESS
                                   else if cp > hi then GREATER else EQUAL) table of
      SOME (_, _, v) => v
    | NONE => default

  (* A table that is built the first time it is asked for. *)
  fun memo build =
    let val cell = ref NONE
    in
      fn () =>
        case !cell of
          SOME v => v
        | NONE => let val v = build () in cell := SOME v; v end
    end

  (* a `cp=a+b` table of UnicodeDataExtra, as a vector sorted by codepoint *)
  fun mapTable text =
    memo (fn () =>
      Vector.fromList
        (List.map (fn cp :: ds => (cp, ds) | [] => raise Fail "Unicode.mapTable")
                  (UnicodeData.entries text)))

  fun mapLookup table cp =
    Option.map #2 (search (fn (k, _) => Int.compare (cp, k)) (table ()))

  fun rangeTable text = memo (fn () => UnicodeData.ranges text)

  val maxCodepoint = 0x10FFFF
  fun isSurrogate cp = inRange 0xD800 0xDFFF cp
  fun isScalar cp = cp >= 0 andalso cp <= maxCodepoint andalso not (isSurrogate cp)

  (* ----------------------------------------------------------------- *)
  (* UTF-8                                                              *)
  (* ----------------------------------------------------------------- *)

  fun bytesOf s = List.map Char.ord (String.explode s)
  fun strOf bytes = String.implode (List.map Char.chr bytes)

  fun isCont b = b >= 0x80 andalso b <= 0xBF

  fun decodeUtf8 s =
    let
      fun cont b = if isCont b then b - 0x80
                   else raise Malformed "expected continuation byte"
      fun go [] = []
        | go (b0 :: rest) =
            if b0 < 0x80 then b0 :: go rest
            else if b0 < 0xC0 then
              raise Malformed "unexpected continuation byte"
            else if b0 < 0xE0 then
              (case rest of
                 b1 :: r =>
                   let val cp = (b0 - 0xC0) * 0x40 + cont b1
                   in if cp < 0x80 then raise Malformed "overlong 2-byte sequence"
                      else cp :: go r
                   end
               | [] => raise Malformed "truncated 2-byte sequence")
            else if b0 < 0xF0 then
              (case rest of
                 b1 :: b2 :: r =>
                   let val cp = (b0 - 0xE0) * 0x1000 + cont b1 * 0x40 + cont b2
                   in if cp < 0x800 then raise Malformed "overlong 3-byte sequence"
                      else if isSurrogate cp then raise Malformed "surrogate codepoint"
                      else cp :: go r
                   end
               | _ => raise Malformed "truncated 3-byte sequence")
            else if b0 < 0xF8 then
              (case rest of
                 b1 :: b2 :: b3 :: r =>
                   let val cp = (b0 - 0xF0) * 0x40000 + cont b1 * 0x1000
                                + cont b2 * 0x40 + cont b3
                   in if cp < 0x10000 then raise Malformed "overlong 4-byte sequence"
                      else if cp > maxCodepoint then raise Malformed "codepoint out of range"
                      else cp :: go r
                   end
               | _ => raise Malformed "truncated 4-byte sequence")
            else
              raise Malformed "invalid leading byte"
    in
      go (bytesOf s)
    end

  fun encodeOne cp =
    if not (isScalar cp) then
      raise Malformed "not a Unicode scalar value"
    else if cp < 0x80 then [cp]
    else if cp < 0x800 then
      [0xC0 + cp div 0x40, 0x80 + cp mod 0x40]
    else if cp < 0x10000 then
      [0xE0 + cp div 0x1000,
       0x80 + (cp div 0x40) mod 0x40,
       0x80 + cp mod 0x40]
    else
      [0xF0 + cp div 0x40000,
       0x80 + (cp div 0x1000) mod 0x40,
       0x80 + (cp div 0x40) mod 0x40,
       0x80 + cp mod 0x40]

  fun encodeUtf8 cps = strOf (List.concat (List.map encodeOne cps))

  (* ---- decoding by index, without building a list ---- *)

  (* One step of a decoder at byte i of s (i < n, n = size s):
       Good (cp, j)  a well-formed sequence, the next one starts at j;
       Short         the input ends inside a sequence that is well formed so far;
       Bad k         ill formed; the maximal subpart (Unicode Standard, section
                     3.9, "U+FFFD Substitution of Maximal Subparts") is k bytes.
     The ranges allowed for the second byte are those of Table 3-7. *)
  datatype step = Good of int * int | Short | Bad of int

  fun stepUtf8 (s, i, n) =
    let
      fun byte k = Char.ord (String.sub (s, k))
      val b0 = byte i
      fun tail (k, 0, cp) = Good (cp, i + k)
        | tail (k, need, cp) =
            if i + k >= n then Short
            else
              let val b = byte (i + k)
              in if isCont b then tail (k + 1, need - 1, cp * 0x40 + (b - 0x80))
                 else Bad k
              end
      fun lead (need, lo, hi, bits) =
        if i + 1 >= n then Short
        else
          let val b = byte (i + 1)
          in if b >= lo andalso b <= hi
             then tail (2, need - 1, bits * 0x40 + (b - 0x80))
             else Bad 1
          end
    in
      if b0 < 0x80 then Good (b0, i + 1)
      else if b0 < 0xC2 then Bad 1
      else if b0 < 0xE0 then lead (1, 0x80, 0xBF, b0 - 0xC0)
      else if b0 = 0xE0 then lead (2, 0xA0, 0xBF, 0)
      else if b0 = 0xED then lead (2, 0x80, 0x9F, 0xD)
      else if b0 < 0xF0 then lead (2, 0x80, 0xBF, b0 - 0xE0)
      else if b0 = 0xF0 then lead (3, 0x90, 0xBF, 0)
      else if b0 < 0xF4 then lead (3, 0x80, 0xBF, b0 - 0xF0)
      else if b0 = 0xF4 then lead (3, 0x80, 0x8F, 4)
      else Bad 1
    end

  (* Why the sequence at byte i is ill formed: the message `decodeUtf8` gives
     for it. Only called where `stepUtf8` did not answer Good. *)
  fun reasonAt (s, i, n) =
    let
      fun byte k = Char.ord (String.sub (s, i + k))
      val b0 = byte 0
      val avail = n - i - 1
      fun conts k = k = 0 orelse (isCont (byte k) andalso conts (k - 1))
    in
      if b0 < 0xC0 then "unexpected continuation byte"
      else if b0 < 0xE0 then
        if avail < 1 then "truncated 2-byte sequence"
        else if not (conts 1) then "expected continuation byte"
        else "overlong 2-byte sequence"
      else if b0 < 0xF0 then
        if avail < 2 then "truncated 3-byte sequence"
        else if not (conts 2) then "expected continuation byte"
        else if b0 = 0xE0 then "overlong 3-byte sequence"
        else "surrogate codepoint"
      else if b0 < 0xF8 then
        if avail < 3 then "truncated 4-byte sequence"
        else if not (conts 3) then "expected continuation byte"
        else if b0 = 0xF0 then "overlong 4-byte sequence"
        else "codepoint out of range"
      else "invalid leading byte"
    end

  fun foldUtf8 f init s =
    let
      val n = String.size s
      fun go (i, acc) =
        if i >= n then acc
        else
          case stepUtf8 (s, i, n) of
            Good (cp, j) => go (j, f (cp, acc))
          | _ => raise Malformed (reasonAt (s, i, n))
    in go (0, init) end

  fun utf8Length s = foldUtf8 (fn (_, k) => k + 1) 0 s

  fun validateUtf8 s =
    let
      val n = String.size s
      fun go i =
        if i >= n then NONE
        else case stepUtf8 (s, i, n) of
               Good (_, j) => go j
             | _ => SOME i
    in go 0 end

  fun decodeUtf8Result s =
    let
      val n = String.size s
      fun go (i, acc) =
        if i >= n then Ok (List.rev acc)
        else
          case stepUtf8 (s, i, n) of
            Good (cp, j) => go (j, cp :: acc)
          | _ => Err {offset = i, reason = reasonAt (s, i, n)}
    in go (0, []) end

  fun decodeUtf8Lossy s =
    let
      val n = String.size s
      fun go (i, acc) =
        if i >= n then List.rev acc
        else
          case stepUtf8 (s, i, n) of
            Good (cp, j) => go (j, cp :: acc)
          | Short => List.rev (0xFFFD :: acc)
          | Bad k => go (i + k, 0xFFFD :: acc)
    in go (0, []) end

  (* Incremental decoding: the state is the unfinished sequence, if any, at
     the end of the input so far (at most three bytes). *)
  structure Decoder =
  struct
    type decoder = string

    val start = ""

    (* Why the sequence at byte i can never be completed. `reasonAt` calls a
       sequence that the input ends inside "truncated", which is right at the
       end of the input but not here, where more could follow: say what the
       bytes already seen make certain instead. *)
    fun reason (s, i, n) =
      let
        val r = reasonAt (s, i, n)
        val b0 = Char.ord (String.sub (s, i))
      in
        if not (String.isPrefix "truncated" r) then r
        else if b0 < 0xC2 then "overlong 2-byte sequence"
        else if b0 > 0xF4 then "codepoint out of range"
        else
          let val b1 = Char.ord (String.sub (s, i + 1))
          in
            if not (isCont b1) then "expected continuation byte"
            else if b0 = 0xE0 andalso b1 < 0xA0 then "overlong 3-byte sequence"
            else if b0 = 0xED andalso b1 > 0x9F then "surrogate codepoint"
            else if b0 = 0xF0 andalso b1 < 0x90 then "overlong 4-byte sequence"
            else if b0 = 0xF4 andalso b1 > 0x8F then "codepoint out of range"
            else "expected continuation byte"
          end
      end

    fun feed (pending, chunk) =
      let
        val s = if pending = "" then chunk else pending ^ chunk
        val n = String.size s
        fun go (i, acc) =
          if i >= n then (List.rev acc, "")
          else
            case stepUtf8 (s, i, n) of
              Good (cp, j) => go (j, cp :: acc)
            | Short => (List.rev acc, String.extract (s, i, NONE))
            | Bad _ => raise Malformed (reason (s, i, n))
      in go (0, []) end

    fun finish pending =
      if pending = "" then ()
      else raise Malformed (reasonAt (pending, 0, String.size pending))
  end

  (* ----------------------------------------------------------------- *)
  (* UTF-16                                                             *)
  (* ----------------------------------------------------------------- *)

  fun unitsToBytes endian unit =
    let val hi = unit div 0x100 and lo = unit mod 0x100
    in case endian of BE => [hi, lo] | LE => [lo, hi] end

  fun decodeUtf16 endian s =
    let
      val bytes = bytesOf s
      fun unit (a, b) = case endian of BE => a * 0x100 + b | LE => b * 0x100 + a
      fun go [] = []
        | go [_] = raise Malformed "odd-length UTF-16 byte string"
        | go (a :: b :: rest) =
            let val u = unit (a, b)
            in
              if inRange 0xD800 0xDBFF u then
                (case rest of
                   c :: d :: rest' =>
                     let val u2 = unit (c, d)
                     in if inRange 0xDC00 0xDFFF u2 then
                          (0x10000 + (u - 0xD800) * 0x400 + (u2 - 0xDC00)) :: go rest'
                        else raise Malformed "unpaired high surrogate"
                     end
                 | _ => raise Malformed "unpaired high surrogate")
              else if inRange 0xDC00 0xDFFF u then
                raise Malformed "unpaired low surrogate"
              else
                u :: go rest
            end
    in
      go bytes
    end

  fun encodeUtf16 endian cps =
    let
      fun one cp =
        if not (isScalar cp) then raise Malformed "not a Unicode scalar value"
        else if cp < 0x10000 then unitsToBytes endian cp
        else
          let
            val v = cp - 0x10000
            val hi = 0xD800 + v div 0x400
            val lo = 0xDC00 + v mod 0x400
          in unitsToBytes endian hi @ unitsToBytes endian lo end
    in
      strOf (List.concat (List.map one cps))
    end

  (* ----------------------------------------------------------------- *)
  (* UTF-32, byte order marks                                           *)
  (* ----------------------------------------------------------------- *)

  fun decodeUtf32 endian s =
    let
      val n = String.size s
      fun byte k = Char.ord (String.sub (s, k))
      (* most significant byte first *)
      fun unit i =
        case endian of
          BE => (byte i, byte (i + 1), byte (i + 2), byte (i + 3))
        | LE => (byte (i + 3), byte (i + 2), byte (i + 1), byte i)
      fun go (i, acc) =
        if i >= n then List.rev acc
        else
          let val (b3, b2, b1, b0) = unit i
          in
            (* tested before any arithmetic: the unit may not fit an int *)
            if b3 <> 0 orelse b2 > 0x10 then raise Malformed "codepoint out of range"
            else
              let val cp = b2 * 0x10000 + b1 * 0x100 + b0
              in if isSurrogate cp then raise Malformed "surrogate codepoint"
                 else go (i + 4, cp :: acc)
              end
          end
    in
      if n mod 4 <> 0 then raise Malformed "UTF-32 length is not a multiple of 4"
      else go (0, [])
    end

  fun encodeUtf32 endian cps =
    let
      fun one cp =
        if not (isScalar cp) then raise Malformed "not a Unicode scalar value"
        else
          let val bytes = [0, cp div 0x10000, (cp div 0x100) mod 0x100, cp mod 0x100]
          in case endian of BE => bytes | LE => List.rev bytes end
    in
      strOf (List.concat (List.map one cps))
    end

  fun sniffBom s =
    if String.isPrefix "\239\187\191" s then SOME ("UTF-8", 3)
    else if String.isPrefix "\000\000\254\255" s then SOME ("UTF-32BE", 4)
    else if String.isPrefix "\255\254\000\000" s then SOME ("UTF-32LE", 4)
    else if String.isPrefix "\254\255" s then SOME ("UTF-16BE", 2)
    else if String.isPrefix "\255\254" s then SOME ("UTF-16LE", 2)
    else NONE

  (* ----------------------------------------------------------------- *)
  (* combining class / decomposition / composition                     *)
  (* ----------------------------------------------------------------- *)

  val ccc = rangeValue UnicodeData.combiningClassRanges 0

  val decompTable = Vector.fromList UnicodeData.canonicalDecomp

  fun decompOf cp =
    Option.map #2 (search (fn (k, _) => Int.compare (cp, k)) decompTable)

  (* Composition table: inverse of the length-2 canonical decompositions whose
     first element is a starter, less the composition exclusions. Built once at
     load, as buckets indexed by a hash of the pair. *)
  val buckets = 2048
  (* reduced first, so that no int in the input can overflow *)
  fun bucketOf (a, b) = ((a mod buckets) * 31 + b mod buckets) mod buckets

  val compositionTable : ((int * int) * int) list vector =
    let
      val t = Array.array (buckets, [])
      fun excluded cp = List.exists (fn x => x = cp) UnicodeData.compositionExclusions
      fun add (cp, [a, b]) =
            if ccc a = 0 andalso not (excluded cp)
            then let val i = bucketOf (a, b)
                 in Array.update (t, i, ((a, b), cp) :: Array.sub (t, i)) end
            else ()
        | add _ = ()
    in
      List.app add UnicodeData.canonicalDecomp;
      Vector.tabulate (buckets, fn i => Array.sub (t, i))
    end

  (* Hangul syllables decompose and compose by arithmetic (Unicode Standard,
     section 3.12): SBase AC00, LBase 1100, VBase 1161, TBase 11A7, with 19
     leading consonants, 21 vowels and 27 trailing consonants. Every range is
     tested before any subtraction, so no int can overflow. *)
  fun isHangulSyllable cp = inRange 0xAC00 0xD7A3 cp

  fun hangulDecomp cp =
    let
      val s = cp - 0xAC00
      val l = 0x1100 + s div 588
      val v = 0x1161 + (s mod 588) div 28
      val t = s mod 28
    in
      if t = 0 then [l, v] else [l, v, 0x11A7 + t]
    end

  fun hangulComposite (a, b) =
    if inRange 0x1100 0x1112 a then
      if inRange 0x1161 0x1175 b
      then SOME (0xAC00 + ((a - 0x1100) * 21 + (b - 0x1161)) * 28)
      else NONE
    else if isHangulSyllable a andalso (a - 0xAC00) mod 28 = 0
            andalso inRange 0x11A8 0x11C2 b
    then SOME (a + (b - 0x11A7))
    else NONE

  fun primaryComposite (a, b) =
    let
      fun look [] = NONE
        | look ((k, v) :: rest) = if k = (a, b) then SOME v else look rest
    in
      case hangulComposite (a, b) of
        NONE => look (Vector.sub (compositionTable, bucketOf (a, b)))
      | found => found
    end

  (* full canonical decomposition (recursive) *)
  fun decompose cp =
    if isHangulSyllable cp then hangulDecomp cp
    else
      case decompOf cp of
        SOME ds => List.concat (List.map decompose ds)
      | NONE => [cp]

  (* full compatibility decomposition: the tagged mappings as well *)
  val compatTable = mapTable UnicodeDataExtra.compatDecomp

  fun compatOf cp = mapLookup compatTable cp

  fun decomposeCompat cp =
    if isHangulSyllable cp then hangulDecomp cp
    else
      case compatOf cp of
        SOME ds => List.concat (List.map decomposeCompat ds)
      | NONE =>
          case decompOf cp of
            SOME ds => List.concat (List.map decomposeCompat ds)
          | NONE => [cp]

  (* canonical ordering: stable-sort each maximal run of non-starters by ccc *)
  fun stableSortByCcc [x] = [x]
    | stableSortByCcc xs =
        let
          (* A merge sort over (class, codepoint) pairs, so that a long run of
             mixed classes takes n log n steps. Taking from the left half on a
             tie keeps marks of equal class in input order. *)
          fun merge ([], right, acc) = List.revAppend (acc, right)
            | merge (left, [], acc) = List.revAppend (acc, left)
            | merge (left as (a as (ca : int, _)) :: left',
                     right as (b as (cb, _)) :: right', acc) =
                if ca <= cb then merge (left', right, a :: acc)
                else merge (left, right', b :: acc)
          fun sort (ps, n) =
            if n < 2 then ps
            else
              let val half = n div 2
              in
                merge (sort (List.take (ps, half), half),
                       sort (List.drop (ps, half), n - half), [])
              end
        in
          List.map #2 (sort (List.map (fn cp => (ccc cp, cp)) xs, List.length xs))
        end

  fun canonicalOrder cps =
    let
      fun go [] = []
        | go (x :: xs) =
            if ccc x = 0 then x :: go xs
            else
              let
                fun split (acc, []) = (List.rev acc, [])
                  | split (acc, y :: ys) =
                      if ccc y > 0 then split (y :: acc, ys)
                      else (List.rev acc, y :: ys)
                val (run, rest) = split ([x], xs)
              in
                stableSortByCcc run @ go rest
              end
    in
      go cps
    end

  fun nfd cps = canonicalOrder (List.concat (List.map decompose cps))
  fun nfkd cps = canonicalOrder (List.concat (List.map decomposeCompat cps))

  (* `out` is the finished output and `pending` the marks kept after the
     current starter, both newest first, so each step is constant time. *)
  fun compose [] = []
    | compose (first :: rest) =
        let
          fun loop (out, starter, pending, lastCC, []) =
                List.rev (pending @ (starter :: out))
            | loop (out, starter, pending, lastCC, c :: cs) =
                let val cc = ccc c
                in
                  case (if lastCC = 0 orelse lastCC < cc
                        then primaryComposite (starter, c) else NONE) of
                    SOME p => loop (out, p, pending, lastCC, cs)
                  | NONE =>
                      if cc = 0 then
                        loop (pending @ (starter :: out), c, [], 0, cs)
                      else
                        loop (out, starter, c :: pending, cc, cs)
                end
        in
          loop ([], first, [], 0, rest)
        end

  fun normalize NFD cps = nfd cps
    | normalize NFC cps = compose (nfd cps)
    | normalize NFKD cps = nfkd cps
    | normalize NFKC cps = compose (nfkd cps)

  fun normalizeString form s = encodeUtf8 (normalize form (decodeUtf8 s))

  (* The codepoints that can combine with the one before them: the second
     halves of the composition pairs, and the Hangul vowels and trailing
     consonants. In the terms of UAX #15 these have NFC_Quick_Check = Maybe. *)
  val secondBuckets = 256

  val secondTable =
    memo (fn () =>
      let
        val t = Array.array (secondBuckets, [])
        fun add ((_, b), _) =
          let val i = b mod secondBuckets
          in
            if List.exists (fn x => x = b) (Array.sub (t, i)) then ()
            else Array.update (t, i, b :: Array.sub (t, i))
          end
      in
        Vector.app (List.app add) compositionTable;
        Vector.tabulate (secondBuckets, fn i => Array.sub (t, i))
      end)

  fun mayCombineWithPrevious cp =
    inRange 0x1161 0x1175 cp orelse inRange 0x11A8 0x11C2 cp
    orelse List.exists (fn x => x = cp)
             (Vector.sub (secondTable (), cp mod secondBuckets))

  (* Quick check of UAX #15, section 9: a codepoint that the form never
     contains, or marks out of canonical order, answer false at once; a
     codepoint that may combine with the one before it sends the whole input
     to `normalize`; otherwise the input is normalized. *)
  fun isNormalized form cps =
    let
      val composing = form = NFC orelse form = NFKC
      val compat = form = NFKC orelse form = NFKD
      fun decomposes cp =
        isHangulSyllable cp orelse Option.isSome (decompOf cp)
        orelse (compat andalso Option.isSome (compatOf cp))
      fun never cp =
        if composing
        then not (isHangulSyllable cp) andalso decomposes cp
             andalso normalize form [cp] <> [cp]
        else decomposes cp
      fun go (_, []) = true
        | go (lastCC, c :: cs) =
            let val cc = ccc c
            in
              if cc <> 0 andalso lastCC > cc then false
              else if never c then false
              else if composing andalso mayCombineWithPrevious c
              then normalize form cps = cps
              else go (cc, cs)
            end
    in
      go (0, cps)
    end

  (* ----------------------------------------------------------------- *)
  (* case folding (simple, common-case)                                *)
  (* ----------------------------------------------------------------- *)

  fun foldOne cp =
    if inRange 0x0041 0x005A cp then cp + 0x20        (* ASCII A-Z      *)
    else if inRange 0x00C0 0x00D6 cp then cp + 0x20   (* Latin-1 A..O   *)
    else if inRange 0x00D8 0x00DE cp then cp + 0x20   (* Latin-1 O..Th  *)
    else if inRange 0x0391 0x03A1 cp then cp + 0x20   (* Greek A..R     *)
    else if inRange 0x03A3 0x03AB cp then cp + 0x20   (* Greek S..Y     *)
    else if cp = 0x03C2 then 0x03C3                   (* final sigma    *)
    else if inRange 0x0410 0x042F cp then cp + 0x20   (* Cyrillic A..Ya *)
    else if inRange 0x0400 0x040F cp then cp + 0x50   (* Cyrillic Ie..Dzhe *)
    else cp

  fun caseFold cps = List.map foldOne cps

  fun caseFoldString s = encodeUtf8 (caseFold (decodeUtf8 s))

  (* ----------------------------------------------------------------- *)
  (* full case mappings                                                 *)
  (* ----------------------------------------------------------------- *)

  val lowerTable = mapTable UnicodeDataExtra.lower
  val upperTable = mapTable UnicodeDataExtra.upper
  val titleTable = mapTable UnicodeDataExtra.titleNotUpper
  val foldTable = mapTable UnicodeDataExtra.foldNotLower
  val caseContextTable = rangeTable UnicodeDataExtra.caseContext

  fun lowerOf cp = case mapLookup lowerTable cp of SOME ds => ds | NONE => [cp]
  fun upperOf cp = case mapLookup upperTable cp of SOME ds => ds | NONE => [cp]
  fun titleOf cp = case mapLookup titleTable cp of SOME ds => ds | NONE => upperOf cp
  fun foldOf cp = case mapLookup foldTable cp of SOME ds => ds | NONE => lowerOf cp

  (* 0 neither, 1 cased, 2 or 3 case-ignorable. A character that is both
     counts as ignorable, as it does in ICU and in CPython. *)
  fun caseContext cp = rangeValue (caseContextTable ()) 0 cp

  (* whether a cased letter comes before, with only ignorable ones between *)
  fun afterCased (state, cp) =
    case caseContext cp of
      0 => false
    | 1 => true
    | _ => state

  fun beforeCased [] = false
    | beforeCased (cp :: rest) =
        (case caseContext cp of
           0 => false
         | 1 => true
         | _ => beforeCased rest)

  (* lowercase of cp, given the state before it and the codepoints after it;
     the only context rule is Final_Sigma (Unicode Standard, Table 3-17) *)
  fun lowerIn (state, cp, rest) =
    if cp = 0x03A3 then
      (if state andalso not (beforeCased rest) then [0x03C2] else [0x03C3])
    else lowerOf cp

  fun toLower cps =
    let
      fun go (_, [], acc) = List.rev acc
        | go (state, cp :: rest, acc) =
            go (afterCased (state, cp), rest,
                List.revAppend (lowerIn (state, cp, rest), acc))
    in go (false, cps, []) end

  fun toUpper cps = List.concat (List.map upperOf cps)

  fun toTitle cps =
    let
      fun go (_, [], acc) = List.rev acc
        | go (state, cp :: rest, acc) =
            go (afterCased (state, cp), rest,
                List.revAppend (if state then lowerIn (state, cp, rest)
                                else titleOf cp, acc))
    in go (false, cps, []) end

  fun caseFoldFull cps = List.concat (List.map foldOf cps)

  (* canonical caseless matching, definition D145 *)
  fun equalsCaseless (a, b) =
    let fun key x = nfd (caseFoldFull (nfd x))
    in key a = key b end

  (* ----------------------------------------------------------------- *)
  (* width                                                              *)
  (* ----------------------------------------------------------------- *)

  val width = rangeValue UnicodeData.widthRanges 1

  val ambiguousTable = rangeTable UnicodeDataExtra.ambiguous

  fun widthWith {ambiguousWide} cp =
    let val w = width cp
    in
      if ambiguousWide andalso w = 1
         andalso rangeValue (ambiguousTable ()) 0 cp = 1
      then 2 else w
    end

  (* ----------------------------------------------------------------- *)
  (* extended grapheme cluster segmentation (UAX #29)                   *)
  (* ----------------------------------------------------------------- *)

  (* Consonant is an Indic conjunct consonant (otherwise Other). Linker, a
     conjunct virama, and Zwnj both behave as Extend except in GB9c. *)
  datatype gbp = CR | LF | Control | Extend | Zwnj | Linker | ZWJ | RI
              | L | V | T | LV | LVT | SpacingMark | Prepend | ExtPict
              | Consonant | Other

  fun gbpOf cp =
    if cp = 0x200C then Zwnj
    else if inRange 0xAC00 0xD7A3 cp then
      (if (cp - 0xAC00) mod 28 = 0 then LV else LVT)
    else
      case rangeValue UnicodeData.graphemeBreakRanges 0 cp of
        1 => CR
      | 2 => LF
      | 3 => Control
      | 4 => Extend
      | 5 => ZWJ
      | 6 => RI
      | 7 => L
      | 8 => V
      | 9 => T
      | 10 => SpacingMark
      | 11 => Prepend
      | 12 => ExtPict
      | 13 => Consonant
      | 14 => Linker
      | _ => Other

  (* emoji-ZWJ tracking state for GB11 *)
  datatype estate = ENone | EPict | EPictZwj

  (* conjunct tracking state for GB9c: a consonant seen, then a linker *)
  datatype cstate = CNone | CConsonant | CLinked

  (* break between prev and curr, given (riCount, emojiState, conjunctState) of
     the cluster that prev currently belongs to *)
  fun breaks (prev, curr, ri, emoji, conj) =
    case (prev, curr) of
      (CR, LF) => false                              (* GB3  *)
    | (Control, _) => true                           (* GB4  *)
    | (CR, _) => true                                (* GB4  *)
    | (LF, _) => true                                (* GB4  *)
    | (_, Control) => true                           (* GB5  *)
    | (_, CR) => true                                (* GB5  *)
    | (_, LF) => true                                (* GB5  *)
    | (L, L) => false                                (* GB6  *)
    | (L, V) => false
    | (L, LV) => false
    | (L, LVT) => false
    | (LV, V) => false                               (* GB7  *)
    | (LV, T) => false
    | (V, V) => false
    | (V, T) => false
    | (LVT, T) => false                              (* GB8  *)
    | (T, T) => false
    | (_, Extend) => false                           (* GB9  *)
    | (_, Zwnj) => false                             (* GB9  *)
    | (_, Linker) => false                           (* GB9  *)
    | (_, ZWJ) => false                              (* GB9  *)
    | (_, SpacingMark) => false                      (* GB9a *)
    | (Prepend, _) => false                          (* GB9b *)
    | (_, Consonant) => conj <> CLinked              (* GB9c *)
    | (ZWJ, ExtPict) => emoji <> EPictZwj            (* GB11 *)
    | (RI, RI) => not (ri mod 2 = 1)                 (* GB12/13 *)
    | _ => true                                      (* GB999 *)

  (* advance emoji state when curr joins (no break) or starts a cluster *)
  fun nextEmoji (emoji, cat) =
    case cat of
      ExtPict => EPict
    | Extend  => if emoji = EPict then EPict else ENone
    | Zwnj    => if emoji = EPict then EPict else ENone
    | Linker  => if emoji = EPict then EPict else ENone
    | ZWJ     => if emoji = EPict then EPictZwj else ENone
    | _       => ENone

  fun nextConj (conj, cat) =
    case cat of
      Consonant => CConsonant
    | Linker    => if conj = CNone then CNone else CLinked
    | Extend    => conj
    | ZWJ       => conj
    | _         => CNone

  fun nextRi (ri, prevWasRi, cat, broke) =
    case cat of
      RI => if broke then 1 else (if prevWasRi then ri + 1 else 1)
    | _  => 0

  fun graphemes s =
    let
      val cps = decodeUtf8 s
      fun catOf cp = gbpOf cp

      (* clusters built in reverse; each cluster is a list of cps in order *)
      fun go (acc, cur, _, _, _, _, _, []) =
            List.rev (List.map List.rev (cur :: acc))
        | go (acc, cur, prevCat, ri, emoji, conj, prevWasRi, cp :: rest) =
            let val cat = catOf cp
            in
              case cur of
                [] =>
                  go (acc, [cp], cat, nextRi (ri, false, cat, true),
                      nextEmoji (ENone, cat), nextConj (CNone, cat),
                      cat = RI, rest)
              | _ =>
                  if breaks (prevCat, cat, ri, emoji, conj) then
                    go (cur :: acc, [cp], cat,
                        nextRi (ri, false, cat, true),
                        nextEmoji (ENone, cat), nextConj (CNone, cat),
                        cat = RI, rest)
                  else
                    go (acc, cp :: cur, cat,
                        nextRi (ri, prevWasRi, cat, false),
                        nextEmoji (emoji, cat), nextConj (conj, cat),
                        cat = RI, rest)
            end

      val clusters =
        case cps of
          [] => []
        | _ => go ([], [], Other, 0, ENone, CNone, false, cps)
    in
      List.map encodeUtf8 clusters
    end

  (* ---- the same segmentation by byte offset ---- *)

  (* what the rules need to know about the cluster being built *)
  fun clusterStart cat =
    (cat, nextRi (0, false, cat, true), nextEmoji (ENone, cat),
     nextConj (CNone, cat), cat = RI)

  (* NONE if there is a break before a codepoint of class cat *)
  fun clusterStep ((prevCat, ri, emoji, conj, prevWasRi), cat) =
    if breaks (prevCat, cat, ri, emoji, conj) then NONE
    else SOME (cat, nextRi (ri, prevWasRi, cat, false), nextEmoji (emoji, cat),
               nextConj (conj, cat), cat = RI)

  fun scalarAt (s, i, n) =
    case stepUtf8 (s, i, n) of
      Good found => found
    | _ => raise Malformed (reasonAt (s, i, n))

  (* f (first byte, byte after the last, codepoints, acc) for each cluster *)
  fun foldClusters f init s =
    let
      val n = String.size s
      fun go (i, first, cur, state, acc) =
        if i >= n then
          (if first = n then acc else f (first, n, List.rev cur, acc))
        else
          let
            val (cp, j) = scalarAt (s, i, n)
            val cat = gbpOf cp
          in
            case state of
              NONE => go (j, first, [cp], SOME (clusterStart cat), acc)
            | SOME st =>
                (case clusterStep (st, cat) of
                   SOME st' => go (j, first, cp :: cur, SOME st', acc)
                 | NONE => go (j, i, [cp], SOME (clusterStart cat),
                               f (first, i, List.rev cur, acc)))
          end
    in
      go (0, 0, [], NONE, init)
    end

  fun graphemeBoundaries s =
    List.rev (foldClusters (fn (_, stop, _, acc) => stop :: acc) [0] s)

  fun graphemeCount s = foldClusters (fn (_, _, _, k) => k + 1) 0 s

  fun nextBoundary (s, i) =
    let
      val n = String.size s
      fun go (j, st) =
        if j >= n then n
        else
          let val (cp, k) = scalarAt (s, j, n)
          in case clusterStep (st, gbpOf cp) of
               SOME st' => go (k, st')
             | NONE => j
          end
    in
      if i < 0 orelse i > n then raise Subscript
      else if i = n then n
      else
        let val (cp, k) = scalarAt (s, i, n)
        in go (k, clusterStart (gbpOf cp)) end
    end

  (* ---- width of a string ---- *)

  (* Columns of one cluster: the sum of its codepoints' widths, except that an
     emoji sequence is one glyph. *)
  fun clusterWidth [] = 0
    | clusterWidth (cps as first :: rest) =
        let
          fun sum () = List.foldl (fn (cp, k) => k + width cp) 0 cps
          fun joins cp =
            cp = 0xFE0F orelse cp = 0x200D orelse inRange 0x1F3FB 0x1F3FF cp
        in
          case gbpOf first of
            RI => 2
          | ExtPict =>
              (case rest of
                 0xFE0E :: _ => 1
               | _ => if List.exists joins rest then 2 else sum ())
          | _ =>
              (* keycap: # * or a digit, U+FE0F, U+20E3 *)
              (case rest of
                 0xFE0F :: 0x20E3 :: _ =>
                   if first = 0x23 orelse first = 0x2A orelse inRange 0x30 0x39 first
                   then 2 else sum ()
               | _ => sum ())
        end

  fun stringWidth s =
    foldClusters (fn (_, _, cps, k) => k + clusterWidth cps) 0 s

end
