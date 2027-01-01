(* inflate.sig

   RFC 1951 DEFLATE decompression (inflate). Pure: takes the raw deflate
   stream as a byte string and returns the decompressed bytes, or NONE on a
   malformed stream. Supports stored, fixed-Huffman, and dynamic-Huffman
   blocks with LZ77 back-references. *)

signature INFLATE =
sig
  (* Inflate a raw DEFLATE (RFC 1951) byte string. NONE on malformed input. *)
  val inflate : string -> string option

  (* [inflateFrom (s, start)] inflates the raw DEFLATE stream that begins at
     byte [start] of [s] and may be followed by other data: SOME (output, next)
     where [next] is the index just after the last byte the stream touches, or
     NONE on malformed input. For container formats that store a trailer or
     another member after the stream. *)
  val inflateFrom : string * int -> (string * int) option

  (* [inflateMax {max = m} (s, start)] is [inflateFrom (s, start)] producing at
     most [m] bytes of output (a negative [m] counts as 0). SOME {output, next}
     with [next = SOME i] when the stream ends within the limit: [output] is all
     of it and [i] is the index just after it. With [next = NONE] when the
     stream holds more: [output] is its first [m] bytes, decoding stopped there
     and the rest was not checked. NONE on input malformed before that point.
     For untrusted input: the output buffer never exceeds [m] bytes. *)
  val inflateMax : {max : int} -> string * int
                   -> {output : string, next : int option} option

  (* [inflateWithDict {dict} s] is [inflate s] for a stream that was compressed
     with the preset dictionary [dict] (see [Deflate.deflateWithDict]): the
     dictionary stands in front of the output, so back-references may reach into
     it. Only the last 32768 bytes of [dict] can be reached. With [dict = ""] it
     is [inflate]. A wrong dictionary is not detected here (the result is NONE
     or wrong bytes); the zlib container carries a checksum of the dictionary,
     see [Zlib.inflateZlibWithDict]. *)
  val inflateWithDict : {dict : string} -> string -> string option

  (* [inflateFromWithDict {dict} (s, start)] is to [inflateFrom] what
     [inflateWithDict] is to [inflate]. *)
  val inflateFromWithDict : {dict : string} -> string * int
                            -> (string * int) option
end

(* Incremental decoding with typed errors, for input that arrives in pieces
   (a socket, a file read in chunks) or is too large to hold twice.

     val st = InflateStream.init {format = InflateStream.GzipFmt}
     val Ok (out1, st) = InflateStream.feed (st, chunk1)
     val Ok (out2, st) = InflateStream.feed (st, chunk2)
     val Ok () = InflateStream.finish st
     (* out1 ^ out2 is the decoded data *)

   The input may be cut anywhere, including inside a header, a Huffman code or
   a trailer: the concatenated outputs are the same for every way of cutting
   it. A state behaves as an immutable value: feeding it does not change what
   it stands for, so it can be kept as a checkpoint and fed again. A state
   holds a window buffer of at most 128 KB (the last 32768 bytes of output are
   what a stream can refer back to), the few input bytes of a unit that is not
   yet complete, and running checksums; it never holds the whole input or
   output. The states of one stream share the window buffer.

   Cost. A [feed] takes time in proportion to the bytes it consumes and the
   bytes it returns, whatever the size of the pieces: it appends to the
   window buffer in place and does not copy the window. (Two bounded extras:
   a unit cut by the end of a piece, at most a few hundred bytes of a block
   header, is read again with the next piece; and feeding a state a second
   time, as a checkpoint, copies its window, up to 32 KB, once.) One [feed]
   of n bytes can return up to about 1032 * n bytes, so input that is not
   trusted needs an output limit: [withLimit], [feedMax] or [decodeMax].

   No exception escapes from these functions: every failure is an [Err]. *)
signature INFLATE_STREAM =
sig
  (* Raw is a bare RFC 1951 stream; ZlibFmt is RFC 1950 (header, Adler-32
     trailer); GzipFmt is RFC 1952 (header, CRC-32 and size trailer, any number
     of members back to back). *)
  datatype format = Raw | ZlibFmt | GzipFmt

  (* A header that cannot be valid is [BadHeader] as soon as the bytes that
     show it have been fed (a wrong first byte at once); [Truncated] means
     that everything fed so far is the beginning of a valid stream. *)
  datatype error =
      Truncated          (* the input ended before the stream did ([finish]) *)
    | BadBlockType       (* block type 3 (RFC 1951 3.2.3) *)
    | BadStoredLength    (* stored block: NLEN is not the complement of LEN *)
    | BadHuffman         (* invalid code-length set or unassigned code *)
    | BadDistance        (* a back-reference reaches before the start *)
    | BadHeader          (* zlib or gzip header is not valid *)
    | ChecksumMismatch   (* Adler-32 (zlib) or CRC-32 (gzip) does not match *)
    | SizeMismatch       (* gzip ISIZE does not match the output size *)
    | NeedDictionary of Word32.word
                         (* zlib stream needs the preset dictionary with this
                            Adler-32, and none or another one was given *)
    | TrailingData       (* bytes after the end of a raw or zlib stream *)
    | OutputLimit        (* more output than the limit given ([withLimit],
                            [feedMax], [decodeMax]) *)
    | OutputTooLarge     (* one call would return more than [maxFeedOutput]
                            bytes, with no smaller limit given *)

  datatype 'a result = Ok of 'a | Err of error

  type state

  val init : {format : format} -> state

  (* As [init], with a preset dictionary. Raw: the dictionary the stream was
     compressed with. ZlibFmt: used if the header asks for a dictionary (FDICT)
     and names this one; a stream that asks for none is decoded without it.
     GzipFmt: ignored (gzip has no dictionaries). *)
  val initWithDict : {format : format, dict : string} -> state

  (* [withLimit {maxOutput = m} st] is [st] allowed to produce at most [m]
     more bytes of output, over all the calls that follow (a negative [m]
     counts as 0; a limit set earlier is replaced). A stream with exactly [m]
     more bytes decodes as without the limit; the [feed] that would return the
     byte after those is [Err OutputLimit], and has then made no more than
     [m] bytes of output plus the window buffer. For input that is not
     trusted:
       InflateStream.withLimit {maxOutput = 10000000}
         (InflateStream.init {format = InflateStream.GzipFmt}) *)
  val withLimit : {maxOutput : int} -> state -> state

  (* [feed (st, chunk)] decodes as far as [chunk] allows: the output that
     became available and the state to continue from. After an [Err] the
     stream cannot be continued. Checksums are verified when the trailer has
     been read, so output returned earlier is unverified until then.
     If the output of this one call would be longer than [maxFeedOutput], the
     result is [Err OutputTooLarge] (on every compiler, also where longer
     strings exist); feed smaller pieces to decode such a stream. *)
  val feed : state * string -> (string * state) result

  (* [feedMax {maxOutput = m} (st, chunk)] is [feed (st, chunk)] if that
     returns at most [m] bytes, [Err OutputLimit] otherwise (a negative [m]
     counts as 0). The limit is for this call; a limit from [withLimit] holds
     as well. *)
  val feedMax : {maxOutput : int} -> state * string -> (string * state) result

  (* The most output one [feed] returns: 2^31 - 1 bytes, the longest string
     of the compiler with the shortest, so that results do not depend on the
     compiler. *)
  val maxFeedOutput : int

  (* [fits {limit, produced, more}]: whether [more] further bytes keep the
     output within [limit] when [produced] bytes exist, i.e. produced + more
     <= limit, computed without forming a sum that could overflow (for
     0 <= produced, 0 <= more). This is the check [feed] makes for every
     limit, [maxFeedOutput] included; it is exported so that it can be tested
     at sizes no test can allocate. *)
  val fits : {limit : int, produced : int, more : int} -> bool

  (* [finish st] is [Ok ()] if the input fed so far is a complete stream (for
     gzip: one or more complete members), [Err Truncated] otherwise. *)
  val finish : state -> unit result

  (* Whether [finish] would succeed. *)
  val isDone : state -> bool

  (* All at once: [decode {format} s] feeds [s] and finishes. It accepts what
     [Inflate.inflate], [Zlib.inflateZlib] and [Zlib.inflateGzip] accept and
     says why when it does not, except that for [Raw] it reports bytes after
     the final block as [TrailingData] where [Inflate.inflate] ignores them. *)
  val decode : {format : format} -> string -> string result

  (* [decodeMax {format, maxOutput = m} s] is [decode {format} s] if the
     output has at most [m] bytes, [Err OutputLimit] otherwise; decoding
     stops at the limit, so the memory used is a small multiple of [m] (plus
     the window buffer) whatever [s] holds. *)
  val decodeMax : {format : format, maxOutput : int} -> string -> string result

  (* A short English description, for messages. *)
  val errorToString : error -> string
end
