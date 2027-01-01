(* deflate.sig

   RFC 1951 DEFLATE compression (deflate). Pure: takes the raw bytes as a
   string and returns a raw DEFLATE stream (no zlib/gzip container). The
   `level` field selects the effort/strategy:

     - level <= 0 : stored (uncompressed) blocks only, per RFC 1951 3.2.4.
     - level 1..9 : LZ77 match finding (hash chains) plus Huffman coding,
                    emitting whichever of stored / fixed-Huffman /
                    dynamic-Huffman blocks is smallest. Higher levels search
                    longer match chains.

   The output is always valid raw DEFLATE that `Inflate.inflate` (and any
   conforming inflate, e.g. zlib's) can decompress. Encoding is deterministic:
   the same input and level always yield the same bytes. *)

signature DEFLATE =
sig
  (* Compress a byte string to a raw DEFLATE (RFC 1951) stream: one block for
     the whole input, greedy matching at every level. Its output for a given
     input and level is kept stable from release to release. [compress] does
     better at levels 6-9 and works in bounded memory. *)
  val deflate : {level : int} -> string -> string

  (* [compress {level} s] is a raw DEFLATE stream for [s], like [deflate], from
     the streaming encoder below: a new block (with Huffman codes of its own)
     every 16384 symbols, each stored, fixed or dynamic, whichever is smallest,
     and from level 4 on lazy matching (RFC 1951 4), so the levels really
     differ:

       level <= 0   stored blocks only
       1, 2, 3      greedy matching, searching 4, 8, 32 earlier positions
       4 .. 9       lazy matching, searching 16, 32, 128, 256, 1024, 4096

     [compress {level} s = deflateWithDict {level, dict = ""} s], and it is
     what [start], [write] and [finish] produce for any way of cutting [s]
     into pieces. *)
  val compress : {level : int} -> string -> string

  (* [deflateWithDict {level, dict} s] compresses [s] as if it came right after
     [dict] (RFC 1950 2.2, "preset dictionary"): matches may reach into the last
     32768 bytes of [dict], which helps short inputs that resemble it. The
     decoder needs the same dictionary: [Inflate.inflateWithDict]. For the zlib
     container, which names the dictionary by its Adler-32, see
     [Zlib.deflateZlibWithDict]. *)
  val deflateWithDict : {level : int, dict : string} -> string -> string

  (* ----- streaming -----

       val e = Deflate.start {level = 6}
       val (out1, e) = Deflate.write (e, chunk1)
       val (out2, e) = Deflate.write (e, chunk2)
       val out3 = Deflate.finish e
       (* out1 ^ out2 ^ out3 is one raw DEFLATE stream of chunk1 ^ chunk2 *)

     Memory is bounded: a 256 KB window buffer, the hash chains and one block
     of symbols, however long the input. An encoder is a mutable object;
     [write] and [flush] return the encoder they were given, for threading it
     through folds. Do not go back to an encoder value used earlier. After
     [finish] every operation on the encoder raises [Fail]. *)
  type encoder

  val start : {level : int} -> encoder
  (* as [start], for a stream compressed with a preset dictionary *)
  val startWithDict : {level : int, dict : string} -> encoder

  (* [write (e, s)] takes more input; the result holds the whole bytes of
     compressed data that are ready, often none. Without a [flush] the
     concatenated output does not depend on how the input is cut into
     pieces. *)
  val write : encoder * string -> string * encoder

  (* [SyncFlush]: everything written so far can be decoded from the output so
     far. The current block is ended and an empty stored block follows, so the
     output ends on a byte boundary with the bytes 00 00 FF FF (the marker HTTP
     and SSH compression rely on). [FullFlush] does the same and also forgets
     the window, so a decoder can start afresh at this point. Flushing costs a
     few bytes and some compression each time. *)
  datatype flush = SyncFlush | FullFlush
  val flush : encoder * flush -> string * encoder

  (* [finish e] ends the stream with a final block and returns the rest of the
     output. *)
  val finish : encoder -> string
end
