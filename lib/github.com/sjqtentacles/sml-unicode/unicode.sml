(* unicode.sml

   Implementation of UNICODE. Pure SML, no FFI / threads / clock; all behaviour
   is a deterministic function of the input and the vendored `UnicodeData`
   tables. Bit twiddling in the codecs is done with plain integer arithmetic
   (div / mod) so the code is identical under MLton and Poly/ML. *)

structure Unicode :> UNICODE =
struct

  exception Malformed of string

  datatype endian = BE | LE
  datatype form = NFC | NFD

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

  fun primaryComposite (a, b) =
    let
      fun look [] = NONE
        | look ((k, v) :: rest) = if k = (a, b) then SOME v else look rest
    in look (Vector.sub (compositionTable, bucketOf (a, b))) end

  (* full canonical decomposition (recursive) *)
  fun decompose cp =
    case decompOf cp of
      SOME ds => List.concat (List.map decompose ds)
    | NONE => [cp]

  (* canonical ordering: stable-sort each maximal run of non-starters by ccc *)
  fun stableSortByCcc xs =
    let
      (* insertion sort. foldr inserts from the right, so x came before
         everything in the list: going in front of an equal class is what keeps
         the input order. *)
      fun insert (x, []) = [x]
        | insert (x, y :: ys) =
            if ccc x <= ccc y then x :: y :: ys
            else y :: insert (x, ys)
    in
      List.foldr (fn (x, acc) => insert (x, acc)) [] xs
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

  fun compose [] = []
    | compose (first :: rest) =
        let
          fun loop (committed, starter, pending, lastCC, []) =
                committed @ (starter :: pending)
            | loop (committed, starter, pending, lastCC, c :: cs) =
                let val cc = ccc c
                in
                  case (if lastCC = 0 orelse lastCC < cc
                        then primaryComposite (starter, c) else NONE) of
                    SOME p => loop (committed, p, pending, lastCC, cs)
                  | NONE =>
                      if cc = 0 then
                        loop (committed @ (starter :: pending), c, [], 0, cs)
                      else
                        loop (committed, starter, pending @ [c], cc, cs)
                end
        in
          loop ([], first, [], 0, rest)
        end

  fun normalize NFD cps = nfd cps
    | normalize NFC cps = compose (nfd cps)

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

  (* ----------------------------------------------------------------- *)
  (* width                                                              *)
  (* ----------------------------------------------------------------- *)

  val width = rangeValue UnicodeData.widthRanges 1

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

  fun graphemes s =
    let
      val cps = decodeUtf8 s
      fun catOf cp = gbpOf cp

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

end
