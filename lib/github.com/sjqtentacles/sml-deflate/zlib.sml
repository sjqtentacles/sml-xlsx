(* zlib.sml -- RFC 1950 (zlib) and RFC 1952 (gzip) containers around raw
   DEFLATE, encoding and decoding. *)

structure Zlib :> ZLIB =
struct
  (* ----- Adler-32 (RFC 1950 8.2 and 9) -----
     Two sums modulo 65521, the largest prime below 2^16, reduced once per
     2600 bytes: from a = b = 65520, 2600 bytes of 255 bring b to at most
     1,032,649,020, below 2^30, so the sums fit the smallest int in use. *)
  fun adler32Update (adler : Word32.word, s : string) =
    let
      val modAdler = 65521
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
            loop (stop, a' mod modAdler, b' mod modAdler)
          end
      val (a, b) =
        loop (0, Word32.toInt (Word32.andb (adler, 0wxFFFF)) mod modAdler,
              Word32.toInt (Word32.>> (adler, 0w16)) mod modAdler)
    in
      Word32.orb (Word32.<< (Word32.fromInt b, 0w16), Word32.fromInt a)
    end

  fun adler32 s = adler32Update (0w1, s)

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

  (* As [deflateZlib], with FDICT set and DICTID, the Adler-32 of the
     dictionary, after the header (RFC 1950 2.2). *)
  fun deflateZlibWithDict {level, dict} s =
    let
      val cmf = 0x78
      val flevel = if level >= 7 then 3 else if level >= 6 then 2
                   else if level >= 2 then 1 else 0
      val flgBase = flevel * 64 + 32
      val fcheck = (31 - (cmf * 256 + flgBase) mod 31) mod 31
      val header = String.implode [Char.chr cmf, Char.chr (flgBase + fcheck)]
      val body = Deflate.deflateWithDict {level = level, dict = dict} s
    in
      header ^ be32 (adler32 dict) ^ body ^ be32 (adler32 s)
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

  fun inflateZlibWithDict {dict} s =
    if String.size s < 2 then NONE
    else
      let
        val cmf = byte s 0
        val flg = byte s 1
        val fdict = (flg div 32) mod 2 = 1
        val bodyStart = if fdict then 6 else 2
      in
        if cmf mod 16 <> 8 orelse cmf div 16 > 7
           orelse (cmf * 256 + flg) mod 31 <> 0
           orelse String.size s < bodyStart
           (* DICTID names the dictionary the stream needs *)
           orelse (fdict andalso String.substring (s, 2, 4) <> be32 (adler32 dict))
        then NONE
        else
          case Inflate.inflateFromWithDict {dict = if fdict then dict else ""}
                                           (s, bodyStart) of
              NONE => NONE
            | SOME (out, tpos) =>
                if zlibTrailerOk (s, tpos, out) then SOME out else NONE
      end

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
  type gzHeader =
    { text : bool, mtime : Word32.word, xfl : int, os : int,
      extra : string option, name : string option, comment : string option,
      hcrc : bool }

  val defaultHeader : gzHeader =
    { text = false, mtime = 0w0, xfl = 0, os = 255,
      extra = NONE, name = NONE, comment = NONE, hcrc = false }

  fun readLe32 (s, i) =
    List.foldr (fn (k, acc) =>
                  Word32.orb (Word32.<< (acc, 0w8), Word32.fromInt (byte s (i + k))))
               0w0 [0, 1, 2, 3]

  (* Decode the member starting at [start]: SOME (header, output, index after
     it). *)
  fun gzipMemberFull (s, start) =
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
        (* the optional fields, read once the header is known to be whole *)
        fun header () : gzHeader =
          { text = flg mod 2 = 1,
            mtime = readLe32 (s, start + 4),
            xfl = byte s (start + 8),
            os = byte s (start + 9),
            extra = if fextra = 1
                    then SOME (String.substring (s, start + 12, p1 - (start + 12)))
                    else NONE,
            name = if fname = 1
                   then SOME (String.substring (s, p1, p2 - 1 - p1)) else NONE,
            comment = if fcomment = 1
                      then SOME (String.substring (s, p2, p3 - 1 - p2)) else NONE,
            hcrc = fhcrc = 1 }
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
                then SOME (header (), out, tpos + 8) else NONE
      end

  (* A gzip file is one or more members back to back (RFC 1952 2.2). *)
  fun gunzipMembers s =
    let
      fun loop (pos, acc) =
        case gzipMemberFull (s, pos) of
            NONE => NONE
          | SOME (h, out, next) =>
              if next = String.size s then SOME (List.rev ((h, out) :: acc))
              else loop (next, (h, out) :: acc)
    in
      loop (0, [])
    end

  (* the output is the concatenation of the members' *)
  fun inflateGzip s =
    Option.map (fn members => String.concat (List.map #2 members))
      (gunzipMembers s)

  (* ----- gzip encode with a chosen header (RFC 1952 2.3) ----- *)
  fun gzipWith {level, header : gzHeader} s =
    let
      fun noNul NONE = true
        | noNul (SOME t) = not (CharVector.exists (fn c => c = #"\000") t)
      fun byteOk v = v >= 0 andalso v <= 255
      fun bit (b, v) = if b then v else 0
      fun zstr NONE = ""
        | zstr (SOME t) = t ^ "\000"
    in
      if not (byteOk (#xfl header) andalso byteOk (#os header)
              andalso noNul (#name header) andalso noNul (#comment header)
              andalso (case #extra header of
                           NONE => true | SOME x => String.size x <= 65535))
      then NONE
      else
        let
          val flg = bit (#text header, 1) + bit (#hcrc header, 2)
                    + bit (isSome (#extra header), 4)
                    + bit (isSome (#name header), 8)
                    + bit (isSome (#comment header), 16)
          val extra =
            case #extra header of
                NONE => ""
              | SOME x => String.implode [Char.chr (String.size x mod 256),
                                          Char.chr (String.size x div 256)] ^ x
          val head =
            String.concat
              [ String.implode [Char.chr 0x1f, Char.chr 0x8b, Char.chr 8, Char.chr flg],
                le32 (#mtime header),
                String.implode [Char.chr (#xfl header), Char.chr (#os header)],
                extra, zstr (#name header), zstr (#comment header) ]
          val hcrc = if #hcrc header
                     then String.substring (le32 (Crc32.crc head), 0, 2) else ""
        in
          SOME (String.concat
                  [ head, hcrc, Deflate.compress {level = level} s,
                    le32 (Crc32.crc s), le32 (Word32.fromInt (String.size s)) ])
        end
    end
end
