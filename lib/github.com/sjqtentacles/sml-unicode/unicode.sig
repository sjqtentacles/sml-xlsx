(* unicode.sig

   Pure-SML Unicode utilities: codecs (UTF-8 / UTF-16), canonical
   normalization (NFC / NFD), simple case folding, extended grapheme-cluster
   segmentation, and East-Asian display width.

   Codepoints are represented as plain `int`s (Unicode scalar values, i.e.
   0x0..0x10FFFF excluding the surrogate range 0xD800..0xDFFF). Byte strings
   are ordinary SML `string`s (a sequence of 8-bit `char`s); the codecs map
   between such byte strings and codepoint lists.

   Normalization, grapheme segmentation and width use tables from the Unicode
   Character Database, version 16.0.0 (see `data.sml`). Two parts are
   incomplete: `normalize` leaves Hangul as it is, and `caseFold` covers only
   the ranges listed in the README's "Scope of Unicode data shipped" section.
   Codepoints outside those are returned unchanged. *)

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

  (* ---- UTF-16 ---- *)

  (* Byte order for the UTF-16 codecs. *)
  datatype endian = BE | LE

  (* Decode a UTF-16 byte string (2 bytes per code unit, surrogate pairs
     combined) to codepoints. Raises `Malformed` on odd length or an
     unpaired surrogate. *)
  val decodeUtf16 : endian -> string -> int list

  (* Encode codepoints as a UTF-16 byte string, emitting surrogate pairs for
     supplementary-plane codepoints. *)
  val encodeUtf16 : endian -> int list -> string

  (* ---- Normalization ---- *)

  datatype form = NFC | NFD

  (* Canonical normalization. NFD fully (canonically) decomposes and
     canonically orders combining marks; NFC additionally recomposes. Hangul
     syllables and jamo are neither decomposed nor composed. *)
  val normalize : form -> int list -> int list

  (* ---- Case folding ---- *)

  (* Simple (common-case) case folding: maps each codepoint to its folded
     form for case-insensitive comparison within the covered set. *)
  val caseFold : int list -> int list

  (* ---- Segmentation ---- *)

  (* Split a UTF-8 string into extended grapheme clusters (UAX #29), each
     returned as a UTF-8 substring. Raises `Malformed` on invalid UTF-8. *)
  val graphemes : string -> string list

  (* ---- Width ---- *)

  (* Monospace display width of a codepoint: 0 for nonspacing and enclosing
     marks, format characters (except the soft hyphen) and conjoining Hangul
     vowels and trailing consonants; 2 for East-Asian wide / fullwidth, which
     includes most emoji; otherwise 1, control characters included. *)
  val width : int -> int
end
