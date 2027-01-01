(* unicode.sig

   Pure-SML Unicode utilities: codecs (UTF-8 / UTF-16 / UTF-32), normalization
   (NFC / NFD / NFKC / NFKD), case mapping and folding, extended
   grapheme-cluster segmentation, and East-Asian display width.

   Codepoints are represented as plain `int`s (Unicode scalar values, i.e.
   0x0..0x10FFFF excluding the surrogate range 0xD800..0xDFFF). Byte strings
   are ordinary SML `string`s (a sequence of 8-bit `char`s); the codecs map
   between such byte strings and codepoint lists.

   Normalization, case mapping, grapheme segmentation and width use tables
   from the Unicode Character Database, version 16.0.0 (see `data.sml`). One part is incomplete: the simple fold `caseFold` covers
   only the ranges listed in the README's "Scope of Unicode data shipped"
   section, and returns other codepoints unchanged. `caseFoldFull` is complete.

   Only the codecs check that a number is a Unicode scalar value. The
   functions that take codepoints as `int` or `int list` and return codepoints
   or a property (`normalize`, `isNormalized`, the case functions, `width`,
   `widthWith`) accept any int and treat one outside Unicode as an unassigned
   codepoint: unchanged, no properties, width 1. *)

signature UNICODE =
sig
  (* Raised by the decoders on malformed input (e.g. a lone UTF-8
     continuation byte, a truncated multi-byte sequence, an odd-length
     UTF-16 byte string, or an unpaired surrogate). *)
  exception Malformed of string

  (* ---- UTF-8 ---- *)

  (* Decode a UTF-8 byte string to its list of codepoints. Raises
     `Malformed` on invalid/overlong/truncated sequences. *)
  val decodeUtf8 : string -> int list

  (* Encode a list of codepoints as a UTF-8 byte string. Raises `Malformed`
     on out-of-range codepoints or surrogate scalar values. *)
  val encodeUtf8 : int list -> string

  (* `decodeUtf8` without the exception: `Err` gives the byte offset at which
     the first ill-formed sequence starts and the message `decodeUtf8` would
     raise. *)
  datatype 'a result = Ok of 'a | Err of {offset : int, reason : string}
  val decodeUtf8Result : string -> int list result

  (* NONE for well-formed UTF-8, otherwise the byte offset at which the first
     ill-formed sequence starts. *)
  val validateUtf8 : string -> int option

  (* Decode, putting U+FFFD in place of each ill-formed part instead of
     raising: one U+FFFD per maximal subpart, the practice recommended in the
     Unicode Standard, section 3.9. Never raises. *)
  val decodeUtf8Lossy : string -> int list

  (* `foldUtf8 f init s` folds f over the codepoints of s, first to last,
     without building a list. Raises `Malformed` as `decodeUtf8` does, when it
     reaches the ill-formed sequence. *)
  val foldUtf8 : (int * 'a -> 'a) -> 'a -> string -> 'a

  (* Number of codepoints in a UTF-8 string. Raises `Malformed`. *)
  val utf8Length : string -> int

  (* Decoding input that arrives in chunks, which may split a sequence. *)
  structure Decoder :
  sig
    type decoder

    (* the state before any input *)
    val start : decoder

    (* The codepoints completed by this chunk, and the state after it. Raises
       `Malformed` as soon as the input cannot be well-formed UTF-8, without
       waiting for the rest of the sequence. The codepoints of all chunks, in
       order, are those `decodeUtf8` gives for the concatenated input; on bad
       input the message may differ. *)
    val feed : decoder * string -> int list * decoder

    (* Call at the end of the input: raises `Malformed` if it ended inside a
       sequence. *)
    val finish : decoder -> unit
  end

  (* ---- UTF-16 ---- *)

  (* Byte order for the UTF-16 and UTF-32 codecs. *)
  datatype endian = BE | LE

  (* Decode a UTF-16 byte string (2 bytes per code unit, surrogate pairs
     combined) to codepoints. Raises `Malformed` on odd length or an
     unpaired surrogate. *)
  val decodeUtf16 : endian -> string -> int list

  (* Encode codepoints as a UTF-16 byte string, emitting surrogate pairs for
     supplementary-plane codepoints. Raises `Malformed` on out-of-range
     codepoints or surrogate scalar values. *)
  val encodeUtf16 : endian -> int list -> string

  (* ---- UTF-32 ---- *)

  (* Decode a UTF-32 byte string (4 bytes per codepoint). Raises `Malformed`
     if the length is not a multiple of 4 or a unit is a surrogate or above
     U+10FFFF. *)
  val decodeUtf32 : endian -> string -> int list

  (* Encode codepoints as a UTF-32 byte string. Raises `Malformed` on
     out-of-range codepoints or surrogate scalar values. *)
  val encodeUtf32 : endian -> int list -> string

  (* ---- Byte order mark ---- *)

  (* If the string starts with a byte order mark: the encoding it announces,
     one of "UTF-8", "UTF-16BE", "UTF-16LE", "UTF-32BE", "UTF-32LE", and the
     length of the mark in bytes. FF FE 00 00 is read as UTF-32LE, though it
     is also a UTF-16LE mark followed by U+0000. No codec here strips or
     writes a mark: a decoded one is the codepoint U+FEFF. *)
  val sniffBom : string -> (string * int) option

  (* ---- Normalization ---- *)

  datatype form = NFC | NFD | NFKC | NFKD

  (* Normalization (UAX #15). NFD fully (canonically) decomposes and
     canonically orders combining marks; NFC additionally recomposes. NFKD and
     NFKC do the same with the compatibility mappings as well. Hangul
     syllables are decomposed to jamo, and jamo composed to syllables, by the
     arithmetic of the Unicode Standard, section 3.12. *)
  val normalize : form -> int list -> int list

  (* `normalize` on UTF-8. Raises `Malformed` on invalid UTF-8. *)
  val normalizeString : form -> string -> string

  (* Whether `normalize form x = x`, found without normalizing whenever the
     quick check of UAX #15 can decide. *)
  val isNormalized : form -> int list -> bool

  (* ---- Case ---- *)

  (* Simple (common-case) case folding: maps each codepoint to its folded
     form for case-insensitive comparison within the covered set. *)
  val caseFold : int list -> int list

  (* `caseFold` on UTF-8. Raises `Malformed` on invalid UTF-8. *)
  val caseFoldString : string -> string

  (* Full case folding of every codepoint (CaseFolding.txt, statuses C and
     F). The result can be longer than the input: U+00DF becomes "ss". No
     normalization is done; see `equalsCaseless`. *)
  val caseFoldFull : int list -> int list

  (* Full case mappings (UnicodeData.txt and the unconditional mappings of
     SpecialCasing.txt), which can change the length: `toUpper [0xDF]` is
     "SS". They take no language, so the Lithuanian, Turkish and Azeri rules
     are not applied.

     `toLower` applies the one context rule there is without a language,
     Final_Sigma: U+03A3 becomes U+03C2 when a cased letter comes before it
     and none comes after it, case-ignorable characters between being
     skipped; otherwise U+03C3. A character that is both cased and
     case-ignorable counts as ignorable, as in ICU and CPython.

     `toTitle` gives the titlecase mapping to each codepoint that has no
     cased letter before it (case-ignorable characters between being skipped,
     so the s of "it's" is not a new word) and the lowercase mapping to the
     others. It does not look for word boundaries (UAX #29), so "1st" becomes
     "1St". *)
  val toLower : int list -> int list
  val toUpper : int list -> int list
  val toTitle : int list -> int list

  (* Canonical caseless matching (Unicode Standard, section 3.13, definition
     D145): NFD, full case folding, NFD on both sides, then equality. *)
  val equalsCaseless : int list * int list -> bool

  (* ---- Segmentation ---- *)

  (* Split a UTF-8 string into extended grapheme clusters (UAX #29), each
     returned as a UTF-8 substring. Raises `Malformed` on invalid UTF-8. *)
  val graphemes : string -> string list

  (* The byte offsets at which clusters start or end, ascending: 0, the start
     of every later cluster, and the size of the string. The empty string
     gives [0]. Raises `Malformed` on invalid UTF-8. *)
  val graphemeBoundaries : string -> int list

  (* `nextBoundary (s, i)` is the byte offset after the cluster that starts at
     byte i, reading no further than one codepoint beyond it. i must be a
     boundary (the answer takes i as one, so it can differ from
     `graphemeBoundaries` if i is inside a cluster). `nextBoundary (s, size s)`
     is `size s`. Raises `Subscript` if i < 0 or i > size s, and `Malformed`
     if the bytes it reads are not valid UTF-8. *)
  val nextBoundary : string * int -> int

  (* Number of extended grapheme clusters. Raises `Malformed`. *)
  val graphemeCount : string -> int

  (* ---- Width ---- *)

  (* Monospace display width of a codepoint: 0 for nonspacing and enclosing
     marks, format characters (except the soft hyphen) and conjoining Hangul
     vowels and trailing consonants; 2 for East-Asian wide / fullwidth, which
     includes most emoji; otherwise 1, control characters included. *)
  val width : int -> int

  (* `width`, with a choice for the codepoints of East_Asian_Width Ambiguous
     (Greek, Cyrillic, box drawing and others, which CJK fonts draw wide):
     with `ambiguousWide = true` those of width 1 become 2. With false it is
     `width`. *)
  val widthWith : {ambiguousWide : bool} -> int -> int

  (* Columns taken by a UTF-8 string, cluster by cluster. A cluster counts the
     sum of `width` over its codepoints, except for emoji: one or two regional
     indicators (a flag) count 2; a pictograph followed by U+FE0E (text
     presentation) counts 1; a pictograph with U+FE0F, a skin tone or a
     zero-width joiner in its cluster counts 2; a keycap (# * or a digit, then
     U+FE0F U+20E3) counts 2. Control characters count 1 each, as in `width`.
     Raises `Malformed` on invalid UTF-8. *)
  val stringWidth : string -> int
end
