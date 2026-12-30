(* zlib.sml -- RFC 1950 (zlib) and RFC 1952 (gzip) container decoding. *)

structure Zlib :> ZLIB =
struct
  (* ----- Adler-32 (RFC 1950 9) ----- *)
  fun adler32 s =
    let
      val modAdler = 65521
      fun loop (i, a, b) =
        if i >= String.size s then (a, b)
        else
          let
            val a' = (a + Char.ord (String.sub (s, i))) mod modAdler
            val b' = (b + a') mod modAdler
          in
            loop (i + 1, a', b')
          end
      val (a, b) = loop (0, 1, 0)
    in
      Word32.orb (Word32.<< (Word32.fromInt b, 0w16), Word32.fromInt a)
    end

  fun byte s i = Char.ord (String.sub (s, i))

  (* serialise a Word32 as 4 bytes, little- or big-endian *)
  fun w32byte (w, shift) =
    Char.chr (Word32.toInt (Word32.andb (Word32.>> (w, shift), 0wxFF)))
  fun le32 w = String.implode [w32byte (w, 0w0),  w32byte (w, 0w8),
                               w32byte (w, 0w16), w32byte (w, 0w24)]
  fun be32 w = String.implode [w32byte (w, 0w24), w32byte (w, 0w16),
                               w32byte (w, 0w8),  w32byte (w, 0w0)]

  (* ----- zlib encode (RFC 1950) ----- *)
  fun deflateZlib {level} s =
    let
      (* CM = 8 (deflate), CINFO = 7 (32K window) -> CMF = 0x78 *)
      val cmf = 0x78
      val flevel = if level >= 7 then 3 else if level >= 6 then 2
                   else if level >= 2 then 1 else 0
      val flgBase = flevel * 64               (* FLEVEL in the top two bits *)
      (* FCHECK makes (CMF*256 + FLG) a multiple of 31; FDICT = 0 *)
      val fcheck = (31 - (cmf * 256 + flgBase) mod 31) mod 31
      val flg = flgBase + fcheck
      val header = String.implode [Char.chr cmf, Char.chr flg]
      val body = Deflate.deflate {level = level} s
    in
      header ^ body ^ be32 (adler32 s)
    end

  (* ----- gzip encode (RFC 1952) ----- *)
  fun gzip {level} s =
    let
      val xfl = if level >= 7 then 2 else if level <= 1 then 4 else 0
      (* magic, CM=8, FLG=0, MTIME=0 (deterministic), XFL, OS=255 (unknown) *)
      val header = String.implode
        [Char.chr 0x1f, Char.chr 0x8b, Char.chr 0x08, Char.chr 0x00,
         Char.chr 0x00, Char.chr 0x00, Char.chr 0x00, Char.chr 0x00,
         Char.chr xfl, Char.chr 0xff]
      val body = Deflate.deflate {level = level} s
      val isize = Word32.fromInt (String.size s)
    in
      header ^ body ^ le32 (Crc32.crc s) ^ le32 isize
    end

  (* ----- zlib (RFC 1950) ----- *)
  fun zlibHeaderOk s =
    String.size s >= 2 andalso
    let
      val cmf = byte s 0
      val flg = byte s 1
      val cm = cmf mod 16          (* compression method, must be 8 *)
      val cinfo = cmf div 16       (* log2 (window size) - 8, at most 7 *)
      val fdict = (flg div 32) mod 2   (* needs a preset dictionary *)
    in
      cm = 8 andalso cinfo <= 7 andalso fdict = 0
      (* header check *)
      andalso (cmf * 256 + flg) mod 31 = 0
    end

  (* the Adler-32 trailer (big-endian) at [tpos] must end the input *)
  fun zlibTrailerOk (s, tpos, out) =
    tpos + 4 = String.size s
    andalso String.extract (s, tpos, NONE) = be32 (adler32 out)

  fun inflateZlib s =
    if not (zlibHeaderOk s) then NONE
    else
      case Inflate.inflateFrom (s, 2) of
          NONE => NONE
        | SOME (out, tpos) =>
            if zlibTrailerOk (s, tpos, out) then SOME out else NONE

  fun inflateZlibMax limit s =
    if not (zlibHeaderOk s) then NONE
    else
      case Inflate.inflateMax limit (s, 2) of
          NONE => NONE
        | SOME {output, next = NONE} => SOME {output = output, complete = false}
        | SOME {output, next = SOME tpos} =>
            if zlibTrailerOk (s, tpos, output)
            then SOME {output = output, complete = true} else NONE

  (* ----- gzip (RFC 1952) ----- *)
  (* Decode the member starting at [start]: SOME (output, index after it). *)
  fun gzipMember (s, start) =
    if String.size s - start < 18 then NONE
    else if byte s start <> 0x1f orelse byte s (start + 1) <> 0x8b
            orelse byte s (start + 2) <> 8
    then NONE
    else
      let
        val flg = byte s (start + 3)
        val fextra = (flg div 4) mod 2
        val fname = (flg div 8) mod 2
        val fcomment = (flg div 16) mod 2
        val fhcrc = (flg div 2) mod 2
        (* fixed header is 10 bytes; then optional fields *)
        fun skipExtra pos =
          if fextra = 0 then pos
          else
            let val xlen = byte s pos + byte s (pos + 1) * 256
            in pos + 2 + xlen end
        fun skipZ pos =
          (* skip a zero-terminated string starting at pos *)
          if pos >= String.size s then pos
          else if byte s pos = 0 then pos + 1
          else skipZ (pos + 1)
        val p1 = skipExtra (start + 10)
        val p2 = if fname = 1 then skipZ p1 else p1
        val p3 = if fcomment = 1 then skipZ p2 else p2
        val bodyStart = if fhcrc = 1 then p3 + 2 else p3
        (* CRC16: the low half of the CRC-32 of the header before it *)
        fun headerCrcOk () =
          fhcrc = 0 orelse
          String.substring (s, p3, 2) =
            String.substring
              (le32 (Crc32.crc (String.substring (s, start, p3 - start))), 0, 2)
      in
        if flg >= 32                        (* reserved bits must be zero *)
           orelse bodyStart > String.size s - 8
           orelse not (headerCrcOk ())
        then NONE
        else
          case Inflate.inflateFrom (s, bodyStart) of
              NONE => NONE
            | SOME (out, tpos) =>
                (* CRC-32 and ISIZE, both little-endian *)
                if tpos + 8 <= String.size s
                   andalso String.substring (s, tpos, 8) =
                             le32 (Crc32.crc out)
                             ^ le32 (Word32.fromInt (String.size out))
                then SOME (out, tpos + 8) else NONE
      end

  (* A gzip file is one or more members back to back (RFC 1952 2.2); the output
     is the concatenation of theirs. *)
  fun inflateGzip s =
    let
      fun loop (pos, acc) =
        case gzipMember (s, pos) of
            NONE => NONE
          | SOME (out, next) =>
              if next = String.size s
              then SOME (String.concat (List.rev (out :: acc)))
              else loop (next, out :: acc)
    in
      loop (0, [])
    end
end
