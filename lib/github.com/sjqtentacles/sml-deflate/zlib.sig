(* zlib.sig

   RFC 1950 (zlib) and RFC 1952 (gzip) container wrappers around raw DEFLATE,
   in both directions. The decoders strip the container header, inflate the
   body, and verify the trailer checksum/length. The encoders wrap a
   `Deflate.deflate` body with the appropriate header and Adler-32 / CRC-32 +
   ISIZE trailer; `inflateZlib (deflateZlib x) = SOME x` and
   `inflateGzip (gzip x) = SOME x` for all inputs.

   `adler32` is exposed because zlib's trailer uses it (sml-codec provides
   CRC-32 for gzip, but not Adler-32).

   These functions take and return whole strings. For input in pieces, and
   for the reason a stream was rejected, see `InflateStream` (inflate.sig). *)

signature ZLIB =
sig
  (* zlib (RFC 1950): 2-byte header, DEFLATE body, 4-byte Adler-32 trailer.
     NONE if anything is wrong, including bytes left over around the trailer and
     a stream that needs a preset dictionary (FDICT). *)
  val inflateZlib : string -> string option
  (* [inflateZlibMax {max = m} s] is [inflateZlib s] producing at most [m] bytes
     of output (a negative [m] counts as 0). With [complete = true] the output
     is all of the data and every check of [inflateZlib] passed. With
     [complete = false] there is more: [output] is the first [m] bytes, and
     neither the rest nor the Adler-32 was checked. See [Inflate.inflateMax]. *)
  val inflateZlibMax : {max : int} -> string
                       -> {output : string, complete : bool} option
  (* gzip (RFC 1952): 10+ byte header, DEFLATE body, CRC-32 + ISIZE trailer.
     Several members back to back decode to their concatenated contents. NONE if
     anything is wrong, including bytes after the last member. *)
  val inflateGzip : string -> string option

  (* Wrap a DEFLATE-compressed body in a zlib (RFC 1950) container. *)
  val deflateZlib : {level : int} -> string -> string
  (* Wrap a DEFLATE-compressed body in a gzip (RFC 1952) container. *)
  val gzip : {level : int} -> string -> string

  (* Adler-32 checksum (RFC 1950 9). Exposed for reuse/testing. *)
  val adler32 : string -> Word32.word
  (* Adler-32 in pieces: [adler32Update (adler32 a, b) = adler32 (a ^ b)], and
     the checksum of no bytes, the value to start from, is 0w1. *)
  val adler32Update : Word32.word * string -> Word32.word

  (* ----- preset dictionaries (RFC 1950 2.2) ----- *)

  (* [deflateZlibWithDict {level, dict} s] is a zlib stream whose body is
     [Deflate.deflateWithDict {level, dict} s]. Its header has FDICT set and
     carries DICTID, the Adler-32 of [dict], so a decoder can tell which
     dictionary it needs. *)
  val deflateZlibWithDict : {level : int, dict : string} -> string -> string
  (* [inflateZlibWithDict {dict} s] decodes a zlib stream that may need the
     preset dictionary [dict]. NONE if the stream names another dictionary
     (its DICTID is not [adler32 dict]) and whenever [inflateZlib] gives NONE
     for another reason. A stream that asks for no dictionary is decoded as
     by [inflateZlib]. *)
  val inflateZlibWithDict : {dict : string} -> string -> string option

  (* ----- gzip headers and members as data (RFC 1952 2.3) ----- *)

  (* The fields of a member header: FTEXT, MTIME (seconds since 1970, 0 for
     none), XFL, OS (255 for unknown), and the optional extra field, original
     file name and comment (both ISO 8859-1, without the terminating zero).
     [hcrc] says whether the header carries its CRC16. *)
  type gzHeader =
    { text : bool, mtime : Word32.word, xfl : int, os : int,
      extra : string option, name : string option, comment : string option,
      hcrc : bool }

  (* no optional fields, MTIME 0, XFL 0, OS 255: nothing that varies from run
     to run *)
  val defaultHeader : gzHeader

  (* [gzipWith {level, header} s] is a one-member gzip file with the given
     header fields, its body compressed by [Deflate.compress {level}] (not the
     [Deflate.deflate] body that [gzip {level}] writes). NONE
     if the header cannot be written: a zero byte in [name] or [comment],
     [extra] longer than 65535 bytes, or [xfl] or [os] outside 0..255. *)
  val gzipWith : {level : int, header : gzHeader} -> string -> string option

  (* [gunzipMembers s] decodes every member of a gzip file and returns each
     one's header fields and contents, in order. NONE exactly when
     [inflateGzip s] is NONE; otherwise the contents concatenated are
     [inflateGzip s]. *)
  val gunzipMembers : string -> (gzHeader * string) list option
end
