(* xml.sml

   Recursive-descent XML parser, DOM, and serializer with namespace support.
   Pure Standard ML; the only dependency is the vendored sml-unicode, used to
   encode numeric character references as UTF-8. Deterministic and identical
   across MLton and Poly/ML. *)

structure Xml :> XML =
struct
  datatype node =
      Element of { name     : string
                 , ns       : string option
                 , attrs    : (string * string) list
                 , children : node list }
    | Text of string
    | Comment of string
    | CData of string

  exception Xml of string

  type error = { line : int, col : int, offset : int, msg : string }
  datatype 'a result = Ok of 'a | Error of error

  datatype misc = MiscComment of string | MiscPI of string * string

  type document =
    { decl    : { version : string, encoding : string option
                , standalone : bool option } option
    , doctype : string option
    , before  : misc list
    , root    : node
    , after   : misc list }

  (* How the parser reports a failure internally: the message `parse` raises
     and where it stopped. *)
  exception At of error

  fun err msg = raise Xml msg

  (* The XML 1.0 reserved namespace bound to the `xml` prefix. *)
  val xmlNsUri = "http://www.w3.org/XML/1998/namespace"
  (* The one bound to `xmlns` itself, which no declaration may name. *)
  val xmlnsNsUri = "http://www.w3.org/2000/xmlns/"

  (* ---- characters and names (XML 1.0, productions 2, 4 and 4a) ----------- *)

  fun inRanges ranges (cp : int) = List.exists (fn (lo, hi) => lo <= cp andalso cp <= hi) ranges

  fun isXmlChar cp =
    if cp < 0x20 then cp = 0x9 orelse cp = 0xA orelse cp = 0xD
    else inRanges [(0x20, 0xD7FF), (0xE000, 0xFFFD), (0x10000, 0x10FFFF)] cp

  (* The colon is left out: it only separates a prefix from a local name. *)
  val isNameStart = inRanges
    [ (0x61, 0x7A), (0x41, 0x5A), (0x5F, 0x5F), (0xC0, 0xD6), (0xD8, 0xF6)
    , (0xF8, 0x2FF), (0x370, 0x37D), (0x37F, 0x1FFF), (0x200C, 0x200D)
    , (0x2070, 0x218F), (0x2C00, 0x2FEF), (0x3001, 0xD7FF), (0xF900, 0xFDCF)
    , (0xFDF0, 0xFFFD), (0x10000, 0xEFFFF) ]
  fun isNameRest cp =
    isNameStart cp
    orelse inRanges [ (0x30, 0x39), (0x2D, 0x2E), (0xB7, 0xB7), (0x300, 0x36F)
                    , (0x203F, 0x2040) ] cp

  (* A name without a colon, and one with at most a single prefix. *)
  fun isNCName s =
    case Unicode.decodeUtf8 s of
        [] => false
      | c :: cs => isNameStart c andalso List.all isNameRest cs
  fun isQName s =
    let val parts = String.fields (fn c => c = #":") s
    in List.length parts <= 2 andalso List.all isNCName parts end

  (* VersionNum and EncName (XML 1.0, productions 26 and 81). *)
  fun isVersionNum v =
    String.isPrefix "1." v andalso String.size v > 2
    andalso CharVector.all (fn c => c >= #"0" andalso c <= #"9") (String.extract (v, 2, NONE))
  fun isEncName e =
    let
      fun letter c = (c >= #"a" andalso c <= #"z") orelse (c >= #"A" andalso c <= #"Z")
      fun rest c = letter c orelse (c >= #"0" andalso c <= #"9") orelse Char.contains "._-" c
    in
      String.size e > 0 andalso letter (String.sub (e, 0)) andalso CharVector.all rest e
    end

  (* ---- escaping ---------------------------------------------------------- *)

  (* A reader turns a literal CR into LF, and a literal tab, LF or CR in an
     attribute value into a space; character references are left alone. *)
  fun escapeText s =
    String.translate
      (fn #"&" => "&amp;"
        | #"<" => "&lt;"
        | #">" => "&gt;"
        | #"\r" => "&#13;"
        | c    => String.str c)
      s

  fun escapeAttr s =
    String.translate
      (fn #"&"  => "&amp;"
        | #"<"  => "&lt;"
        | #">"  => "&gt;"
        | #"\"" => "&quot;"
        | #"\t" => "&#9;"
        | #"\n" => "&#10;"
        | #"\r" => "&#13;"
        | c     => String.str c)
      s

  (* ---- entity decoding --------------------------------------------------- *)

  (* `rest` is everything after the `#` in a character reference, e.g. "65"
     (decimal) or "x41" (hex; the x is lower case). Returns the UTF-8 encoding of the
     codepoint. *)
  fun parseCharRef rest =
    let
      val (isHex, ds) =
        if String.isPrefix "x" rest
        then (true, String.extract (rest, 1, NONE))
        else (false, rest)
      val () = if ds = "" then err "empty character reference" else ()
      val base = if isHex then 16 else 10
      fun digitVal c =
        if c >= #"0" andalso c <= #"9" then SOME (ord c - ord #"0")
        else if isHex andalso c >= #"a" andalso c <= #"f" then SOME (ord c - ord #"a" + 10)
        else if isHex andalso c >= #"A" andalso c <= #"F" then SOME (ord c - ord #"A" + 10)
        else NONE
      fun fold (c, acc) =
        case acc of
            NONE => NONE
          | SOME v =>
              (* stop here: more digits could overflow a 32-bit int *)
              if v > 0x10FFFF then err "character reference out of range"
              else (case digitVal c of SOME d => SOME (v * base + d) | NONE => NONE)
    in
      case CharVector.foldl fold (SOME 0) ds of
          SOME cp =>
            if cp > 0x10FFFF then err "character reference out of range"
            else if isXmlChar cp then Unicode.encodeUtf8 [cp]
            else err "character reference to a character XML forbids"
        | NONE => err "malformed character reference"
    end

  (* Decode the name/number between `&` and `;`. *)
  fun decodeEntity ent =
    case ent of
        "lt"   => "<"
      | "gt"   => ">"
      | "amp"  => "&"
      | "quot" => "\""
      | "apos" => "'"
      | _ =>
          if String.size ent >= 1 andalso String.sub (ent, 0) = #"#" then
            parseCharRef (String.extract (ent, 1, NONE))
          else err ("unknown entity: &" ^ ent ^ ";")

  (* Expand all entity references in a raw (text or attribute) segment. *)
  fun decodeEntities raw =
    let
      val m = String.size raw
      fun go (i, acc) =
        if i >= m then String.concat (List.rev acc)
        else
          let val c = String.sub (raw, i) in
            if c = #"&" then
              let
                fun findSemi j =
                  if j >= m then err "unterminated entity reference"
                  else if String.sub (raw, j) = #";" then j
                  else findSemi (j + 1)
                val semi = findSemi (i + 1)
                val ent = String.substring (raw, i + 1, semi - (i + 1))
              in
                go (semi + 1, decodeEntity ent :: acc)
              end
            else
              go (i + 1, String.str c :: acc)
          end
    in
      go (0, [])
    end

  (* ---- namespace scope --------------------------------------------------- *)

  type scope = { dflt : string option, prefixes : (string * string) list }
  val emptyScope : scope = { dflt = NONE, prefixes = [] }

  (* Fold an element's attributes into the in-scope namespace bindings. *)
  fun addDecls (attrs, { dflt, prefixes } : scope) : scope =
    let
      fun upd ((k, v), (d, ps)) =
        if k = "xmlns" then ((if v = "" then NONE else SOME v), ps)
        else if String.isPrefix "xmlns:" k then (d, (String.extract (k, 6, NONE), v) :: ps)
        else (d, ps)
      val (d', ps') = List.foldl upd (dflt, prefixes) attrs
    in
      { dflt = d', prefixes = ps' }
    end

  (* Split a qualified name into (prefix option, local name). *)
  fun splitName nm =
    let
      val k = String.size nm
      fun find i =
        if i >= k then NONE
        else if String.sub (nm, i) = #":" then SOME i
        else find (i + 1)
    in
      case find 0 of
          SOME i => (SOME (String.substring (nm, 0, i)), String.extract (nm, i + 1, NONE))
        | NONE => (NONE, nm)
    end

  (* Resolve a raw element name against a scope to (local name, ns URI). *)
  fun resolve (rawname, { dflt, prefixes } : scope) =
    let val (pfx, loc) = splitName rawname in
      case pfx of
          NONE => (loc, dflt)
        | SOME "xml" => (loc, SOME xmlNsUri)
        | SOME p =>
            (case List.find (fn (k, _) => k = p) prefixes of
                 SOME (_, uri) => (loc, SOME uri)
               | NONE => err ("unbound namespace prefix: " ^ p))
    end

  (* The rules for an element's attributes, given the scope inside it: legal
     namespace declarations, bound prefixes and no name given twice, neither as
     written nor after resolving prefixes. *)
  fun checkAttrs (attrs, scope) =
    let
      fun reserved uri = uri = xmlNsUri orelse uri = xmlnsNsUri
      fun badDecl k = err ("illegal namespace declaration: " ^ k)
      fun one ((k, v), (raws, resolved)) =
        let
          val () = if List.exists (fn k' => k' = k) raws
                   then err ("duplicate attribute: " ^ k) else ()
          val resolved' =
            case splitName k of
                (NONE, "xmlns") => if reserved v then badDecl k else resolved
              | (NONE, _) => resolved
              | (SOME "xmlns", p) =>
                  if (if p = "xml" then v = xmlNsUri
                      else p <> "xmlns" andalso v <> "" andalso not (reserved v))
                  then resolved else badDecl k
              | (SOME _, _) =>
                  let val r = resolve (k, scope)
                  in if List.exists (fn r' => r' = r) resolved
                     then err ("duplicate attribute: " ^ k) else r :: resolved
                  end
        in (k :: raws, resolved') end
    in
      ignore (List.foldl one ([], []) attrs)
    end

  fun declaresDefault attrs = List.exists (fn (k, _) => k = "xmlns") attrs

  (* Reconstruct a qualified name for serialization from the resolved ns and
     the in-scope declarations. Also returns the declaration to add to the
     element when none in scope fits: the default one, or a new prefix if
     `attrs` already declares another default. `added` says that the default
     in scope was added that way, so an element without a namespace has to
     undo it. *)
  fun qualify (loc, ns, attrs, added, { dflt, prefixes } : scope) =
    case (case ns of SOME "" => NONE | _ => ns) of
        NONE => (loc, if added then [("xmlns", "")] else [])
      | SOME uri =>
          if dflt = SOME uri then (loc, [])
          else
            let
              (* an inner declaration may have rebound p to another URI *)
              fun bound p = Option.map #2 (List.find (fn (k, _) => k = p) prefixes)
              fun fresh i =
                let val p = "ns" ^ Int.toString i
                in if Option.isSome (bound p) then fresh (i + 1) else p end
            in
              case List.find (fn (p, u) => u = uri andalso bound p = SOME uri) prefixes of
                   SOME (p, _) => (p ^ ":" ^ loc, [])
                 | NONE =>
                     if uri = xmlNsUri then ("xml:" ^ loc, [])
                     else if declaresDefault attrs then
                       let val p = fresh 1
                       in (p ^ ":" ^ loc, [("xmlns:" ^ p, uri)]) end
                     else (loc, [("xmlns", uri)])
            end

  (* ---- parser ------------------------------------------------------------ *)

  (* XML 1.0 (2.11): CRLF and a lone CR are read as LF. *)
  fun normalizeEol s =
    case String.fields (fn c => c = #"\r") s of
        first :: rest =>
          String.concat
            (first :: List.map (fn f => if String.isPrefix "\n" f then f else "\n" ^ f) rest)
      | [] => s

  (* Does the XML declaration, if any, name ISO-8859-1 as the encoding? *)
  fun declaresLatin1 s =
    let
      val decl = #1 (Substring.position "?>"
                       (Substring.full (if String.isPrefix "<?xml" s then s else "")))
      val (_, enc) = Substring.position "encoding" decl
      val value = String.tokens (fn c => Char.isSpace c orelse Char.contains "='\"" c)
                    (Substring.string (Substring.triml 8 enc))
    in
      case value of
          v :: _ => String.map Char.toLower v = "iso-8859-1"
        | [] => false
    end

  (* Input that says it is ISO-8859-1 is converted, unless it is valid UTF-8:
     then it was converted before and only the declaration is out of date. *)
  fun toUtf8 s =
    if declaresLatin1 s
       andalso not ((ignore (Unicode.decodeUtf8 s); true) handle Unicode.Malformed _ => false)
    then String.translate
           (fn c => if ord c < 0x80 then str c else Unicode.encodeUtf8 [ord c]) s
    else s

  (* The input must be UTF-8 and hold only characters XML allows. A multi-byte
     sequence has no ASCII byte in it, so only the runs between them need
     decoding. *)
  fun checkInput s =
    let
      fun runOk run =
        List.all isXmlChar (Unicode.decodeUtf8 run
                            handle Unicode.Malformed m => err ("invalid UTF-8: " ^ m))
    in
      if CharVector.all (fn c => ord c >= 0x80 orelse isXmlChar (ord c)) s
         andalso List.all runOk (String.tokens (fn c => ord c < 0x80) s)
      then () else err "input contains a character XML forbids"
    end

  fun isSpaceChar c = c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"

  (* The body of an XML declaration after `<?xml` and its white space (XML 1.0,
     productions 23 to 26, 32, 80 and 81): version, then optionally encoding,
     then optionally standalone. *)
  fun parseDecl d =
    let
      val m = String.size d
      fun bad () = err "malformed XML declaration"
      fun ws i = if i < m andalso isSpaceChar (String.sub (d, i)) then ws (i + 1) else i
      fun pseudo (name, i) =
        if String.isPrefix name (String.extract (d, i, NONE)) then
          let
            val j = ws (i + String.size name)
            val () = if j < m andalso String.sub (d, j) = #"=" then () else bad ()
            val k = ws (j + 1)
            val q = if k < m then String.sub (d, k) else bad ()
            val () = if q = #"\"" orelse q = #"'" then () else bad ()
            fun close e =
              if e >= m then bad () else if String.sub (d, e) = q then e else close (e + 1)
            val e = close (k + 1)
          in
            SOME (String.substring (d, k + 1, e - k - 1), e + 1)
          end
        else NONE
      fun opt (name, i) =
        let val j = ws i in
          if j > i then
            (case pseudo (name, j) of SOME (v, k) => (SOME v, k) | NONE => (NONE, i))
          else (NONE, i)
        end
      val (version, i) = case pseudo ("version", 0) of SOME r => r | NONE => bad ()
      val (encoding, i) = opt ("encoding", i)
      val (standalone, i) = opt ("standalone", i)
      val () = if ws i = m then () else bad ()
      val () = if isVersionNum version then () else bad ()
      val () = case encoding of
                   SOME e => if isEncName e then () else bad ()
                 | NONE => ()
      val standalone =
        case standalone of
            NONE => NONE
          | SOME "yes" => SOME true
          | SOME "no" => SOME false
          | SOME _ => bad ()
    in
      { version = version, encoding = encoding, standalone = standalone }
    end

  (* The byte offset of the first thing `checkInput` objects to. *)
  fun firstBadOffset s =
    let
      val m = String.size s
      fun seqLen b = if b < 0xE0 then 2 else if b < 0xF0 then 3 else 4
      fun go i =
        if i >= m then m
        else
          let val b = ord (String.sub (s, i)) in
            if b < 0x80 then (if isXmlChar b then go (i + 1) else i)
            else
              let
                val k = Int.min (seqLen b, m - i)
                val ok = List.all isXmlChar (Unicode.decodeUtf8 (String.substring (s, i, k)))
                         handle Unicode.Malformed _ => false
              in
                if ok then go (i + k) else i
              end
          end
    in
      go 0
    end

  (* Where byte offset `p` of the text the parser works on lies in the caller's
     string `original`: the byte offset there, and the line and column (both
     from 1, the column in characters) counted in `original` itself. The
     parser's text differs from `original` in up to two ways: if `widened`,
     each byte above 0x7F was made two; if `folded`, each CRLF pair was made
     one LF. A line ends at a CRLF pair, at a CR on its own and at an LF
     (XML 1.0, 2.11). A byte order mark is not a column. *)
  fun locate (original, widened, folded, p, msg) : error =
    let
      val m = String.size original
      fun isCrLf i =
        String.sub (original, i) = #"\r" andalso i + 1 < m
        andalso String.sub (original, i + 1) = #"\n"
      fun back (i, j) =
        if j >= p orelse i >= m then i
        else if folded andalso isCrLf i then back (i + 1, j)
        else back (i + 1, j + (if widened andalso ord (String.sub (original, i)) >= 0x80
                               then 2 else 1))
      val offset = back (0, 0)
      val hasBom = not widened andalso String.isPrefix "\239\187\191" original
      fun count (i, line, col) =
        if i >= offset then (line, col)
        else
          let val c = String.sub (original, i) in
            if c = #"\n" then count (i + 1, line + 1, 1)
            else if c = #"\r" then count (if isCrLf i then i + 2 else i + 1, line + 1, 1)
            else if not widened andalso ord c >= 0x80 andalso ord c < 0xC0
            then count (i + 1, line, col)
            else count (i + 1, line, col + 1)
          end
      val (line, col) = count (if hasBom then 3 else 0, 1, 1)
    in
      { line = line, col = col, offset = offset, msg = msg }
    end

  (* The encodings `parseDocument` can read, by the name in the declaration
     (compared without regard to case). *)
  datatype encoding = Utf8 | Latin1 | Ascii
  fun encodingNamed e =
    case String.map Char.toLower e of
        "utf-8" => SOME Utf8
      | "iso-8859-1" => SOME Latin1
      | "us-ascii" => SOME Ascii
      | _ => NONE

  (* The whole parser. `strict` also parses the XML declaration, which `parse`
     has always skipped without looking inside. Raises `At` only. *)
  fun parseCore strict original : document =
    let
      val source = toUtf8 original
      val widened = String.size source <> String.size original
      val () = checkInput source
               handle Xml m =>
                 raise At (locate (original, widened, false, firstBadOffset source, m))
      val input = normalizeEol source
      val n = String.size input
      (* skip a leading UTF-8 byte order mark *)
      val pos = ref (if String.isPrefix "\239\187\191" input then 3 else 0)

      fun peek () = if !pos < n then SOME (String.sub (input, !pos)) else NONE
      fun adv () = pos := !pos + 1
      fun eof () = !pos >= n
      fun looking str =
        let val k = String.size str
        in !pos + k <= n andalso String.substring (input, !pos, k) = str end

      val isWs = isSpaceChar
      fun skipWs () =
        case peek () of SOME c => if isWs c then (adv (); skipWs ()) else () | NONE => ()

      (* Where a name may end; its characters are checked once it is read. *)
      fun isNameChar c =
        not (isWs c) andalso c <> #"/" andalso c <> #">" andalso c <> #"<"
        andalso c <> #"=" andalso c <> #"\"" andalso c <> #"'"

      fun readName () =
        let
          val start = !pos
          fun loop () =
            case peek () of SOME c => if isNameChar c then (adv (); loop ()) else () | NONE => ()
        in
          loop ();
          if !pos = start then err "expected a name"
          else
            let val name = String.substring (input, start, !pos - start)
            in if isQName name then name else err ("malformed name: " ^ name) end
        end

      fun readAttrValue () =
        case peek () of
            SOME q =>
              if q = #"\"" orelse q = #"'" then
                let
                  val () = adv ()
                  val start = !pos
                  fun loop () =
                    case peek () of
                        SOME c => if c = q then () else (adv (); loop ())
                      | NONE => err "unterminated attribute value"
                  val () = loop ()
                  val raw = String.substring (input, start, !pos - start)
                  val () = adv ()  (* closing quote *)
                  val () = if CharVector.exists (fn c => c = #"<") raw
                           then err "'<' in an attribute value" else ()
                in
                  (* 3.3.3: literal white space becomes a space, but not
                     character references, which are decoded afterwards *)
                  decodeEntities (String.map (fn c => if isWs c then #" " else c) raw)
                end
              else err "expected quote for attribute value"
          | NONE => err "expected attribute value"

      fun parseAttrs () =
        let
          fun loop acc =
            let val start = !pos in
              skipWs ();
              case peek () of
                  SOME c =>
                    if c = #"/" orelse c = #">" then List.rev acc
                    else if !pos = start then err "expected white space before an attribute"
                    else
                      let
                        val k = readName ()
                        val () = skipWs ()
                        val () = (case peek () of SOME #"=" => adv ()
                                                | _ => err "expected '=' in attribute")
                        val () = skipWs ()
                        val v = readAttrValue ()
                      in
                        loop ((k, v) :: acc)
                      end
                | NONE => err "unexpected end of input inside a tag"
            end
        in
          loop []
        end

      fun readComment () =
        let
          val () = pos := !pos + 4  (* "<!--" *)
          val start = !pos
          fun loop () =
            if looking "-->" then ()
            else if looking "--" then err "'--' inside a comment"
            else case peek () of SOME _ => (adv (); loop ()) | NONE => err "unterminated comment"
          val () = loop ()
          val raw = String.substring (input, start, !pos - start)
          val () = pos := !pos + 3
        in
          raw
        end

      fun parseComment () = Comment (readComment ())

      fun parseCData () =
        let
          val () = pos := !pos + 9  (* "<![CDATA[" *)
          val start = !pos
          fun loop () =
            if looking "]]>" then ()
            else case peek () of SOME _ => (adv (); loop ()) | NONE => err "unterminated CDATA section"
          val () = loop ()
          val raw = String.substring (input, start, !pos - start)
          val () = pos := !pos + 3
        in
          CData raw
        end

      (* Read `<? ... ?>` and return its target and its data. *)
      fun readPI () =
        let
          val () = pos := !pos + 2  (* "<?" *)
          val start = !pos
          fun loop () =
            if looking "?>" then ()
            else case peek () of SOME _ => (adv (); loop ())
                               | NONE => err "unterminated processing instruction"
          val () = loop ()
          val body = Substring.substring (input, start, !pos - start)
          val () = pos := !pos + 2
          val (target, rest) = Substring.splitl (not o isWs) body
        in
          (Substring.string target, Substring.string (Substring.dropl isWs rest))
        end

      (* The target `xml`, in any case, is reserved for the XML declaration. *)
      fun parsePI () =
        let val (target, data) = readPI () in
          if String.map Char.toLower target = "xml"
          then err "XML declaration not at the start of the document"
          else if isNCName target then (target, data)
          else err "malformed processing instruction target"
        end

      fun skipPI () = ignore (parsePI ())

      (* Skip <!DOCTYPE ...>, tracking [ ] depth so an internal subset
         containing '>' does not end it early. Brackets inside a literal, a
         comment or a processing instruction do not count. *)
      fun skipDoctype () =
        ( pos := !pos + 9  (* "<!DOCTYPE" *)
        ; let
            val start = !pos
            fun skipLiteral q =
              case peek () of
                  NONE => err "unterminated literal in DOCTYPE"
                | SOME c => (adv (); if c = q then () else skipLiteral q)
            fun loop depth =
              if looking "<!--" then (ignore (parseComment ()); loop depth)
              else if looking "<?" then (skipPI (); loop depth)
              else case peek () of
                  NONE => err "unterminated markup declaration"
                | SOME #"\"" => (adv (); skipLiteral #"\""; loop depth)
                | SOME #"'" => (adv (); skipLiteral #"'"; loop depth)
                | SOME #"[" => (adv (); loop (depth + 1))
                | SOME #"]" => (adv (); loop (depth - 1))
                | SOME #">" => if depth <= 0 then adv () else (adv (); loop depth)
                | SOME _ => (adv (); loop depth)
          in
            loop 0;
            Substring.string
              (Substring.dropl isWs (Substring.substring (input, start, !pos - 1 - start)))
          end )

      fun parseText () =
        let
          val start = !pos
          fun loop () =
            case peek () of SOME c => if c = #"<" then () else (adv (); loop ()) | NONE => ()
          val () = loop ()
          val raw = String.substring (input, start, !pos - start)
          val () = if String.isSubstring "]]>" raw then err "']]>' in text" else ()
        in
          Text (decodeEntities raw)
        end

      fun parseElement scope =
        ( adv ()  (* consume '<' *)
        ; let
            val rawname = readName ()
            val attrs = parseAttrs ()
            val scope' = addDecls (attrs, scope)
            val () = checkAttrs (attrs, scope')
            val () = if String.isPrefix "xmlns:" rawname
                     then err "the xmlns prefix cannot name an element" else ()
            val (loc, ns) = resolve (rawname, scope')
          in
            if looking "/>" then
              ( pos := !pos + 2
              ; Element { name = loc, ns = ns, attrs = attrs, children = [] } )
            else if looking ">" then
              ( adv ()
              ; Element { name = loc, ns = ns, attrs = attrs,
                          children = parseContent (rawname, scope') } )
            else err "malformed start tag"
          end )

      and parseContent (rawname, scope) =
        let
          fun loop acc =
            if looking "</" then
              ( pos := !pos + 2
              ; let
                  val closeName = readName ()
                  val () = skipWs ()
                in
                  if closeName <> rawname then
                    err ("mismatched closing tag </" ^ closeName ^ "> for <" ^ rawname ^ ">")
                  else case peek () of
                           SOME #">" => (adv (); List.rev acc)
                         | _ => err "malformed closing tag"
                end )
            else if looking "<!--" then loop (parseComment () :: acc)
            else if looking "<![CDATA[" then loop (parseCData () :: acc)
            else if looking "<?" then (skipPI (); loop acc)
            else if looking "<!" then err "markup declaration inside an element"
            else if looking "<" then loop (parseElement scope :: acc)
            else
              (case peek () of
                   NONE => err "unexpected end of input; missing closing tag"
                 | SOME _ => loop (parseText () :: acc))
        in
          loop []
        end

      (* `parseDocument` reads the declaration, so it refuses an encoding it
         cannot decode instead of reading the bytes as UTF-8. US-ASCII is
         UTF-8 without the bytes above 0x7F; the error points at the first. *)
      fun checkEncoding (decl as { encoding, ... } : { version : string
                                                     , encoding : string option
                                                     , standalone : bool option }) =
        case encoding of
            NONE => decl
          | SOME e =>
              (case encodingNamed e of
                   NONE => err ("unsupported encoding: " ^ e)
                 | SOME Ascii =>
                     let
                       fun firstHigh i =
                         if i >= n then NONE
                         else if ord (String.sub (input, i)) >= 0x80 then SOME i
                         else firstHigh (i + 1)
                     in
                       case firstHigh 0 of
                           NONE => decl
                         | SOME i => (pos := i; err "byte above 0x7F in US-ASCII input")
                     end
                 | SOME _ => decl)

      fun readXmlDecl () =
        if looking "<?xml" andalso !pos + 5 < n andalso isWs (String.sub (input, !pos + 5))
        then
          let val (_, body) = readPI ()
          in if strict then SOME (checkEncoding (parseDecl body)) else NONE end
        else NONE

      val doctype = ref (NONE : string option)

      (* Comments and processing instructions outside the root, newest first. *)
      fun readMisc acc =
        if looking "<!--" then SOME (MiscComment (readComment ()) :: acc)
        else if looking "<?" then SOME (MiscPI (parsePI ()) :: acc)
        else NONE

      fun readProlog acc =
        ( skipWs ()
        ; case readMisc acc of
              SOME acc' => readProlog acc'
            | NONE =>
                if looking "<!DOCTYPE" then
                  if Option.isSome (!doctype) then err "second DOCTYPE"
                  else (doctype := SOME (skipDoctype ()); readProlog acc)
                else List.rev acc )

      fun readEpilog acc =
        ( skipWs ()
        ; case readMisc acc of
              SOME acc' => readEpilog acc'
            | NONE => List.rev acc )

      fun document () =
        let
          val decl = readXmlDecl ()
          val pre = readProlog []
          val root =
            if not (looking "<") orelse looking "</" orelse looking "<!" orelse looking "<?"
            then err "missing root element"
            else parseElement emptyScope
          val post = readEpilog []
        in
          if eof ()
          then { decl = decl, doctype = !doctype, before = pre, root = root, after = post }
          else err "trailing content after root element"
        end
    in
      document () handle Xml m => raise At (locate (original, widened, true, !pos, m))
    end

  fun parse s = #root (parseCore false s) handle At e => raise Xml (#msg e)

  fun parseOpt s = SOME (parse s) handle _ => NONE

  fun parseResult s = Ok (#root (parseCore false s)) handle At e => Error e

  fun parseDocument s = parseCore true s handle At e => raise Xml (#msg e)

  fun parseDocumentResult s = Ok (parseCore true s) handle At e => Error e

  fun errorToString ({ line, col, msg, ... } : error) =
    Int.toString line ^ ":" ^ Int.toString col ^ ": " ^ msg

  (* ---- serializer -------------------------------------------------------- *)

  (* `]]>` cannot occur inside a CDATA section, so end the section after `]]`
     and put the `>` in a new one. A CR would be read back as LF; a section has
     no escapes, so it goes between two sections as a character reference. *)
  fun cdata s =
    let
      fun go (sub, acc) =
        let val (a, b) = Substring.position "]]>" sub
        in
          if Substring.isEmpty b then String.concat (List.rev (Substring.string a :: acc))
          else go (Substring.triml 2 b,
                   "]]]]><![CDATA[" :: Substring.string a :: acc)
        end
    in
      "<![CDATA["
      ^ String.translate (fn #"\r" => "]]>&#13;<![CDATA[" | c => String.str c)
          (go (Substring.full s, []))
      ^ "]]>"
    end

  fun commentMarkup s =
    if String.isSubstring "--" s orelse String.isSuffix "-" s
    then err "comment contains -- or ends in -"
    else "<!--" ^ s ^ "-->"

  fun isBlank s = CharVector.all isSpaceChar s

  (* May line breaks go between these children without changing what the
     document says? Only when there is no character data among them other
     than white space, and something besides that white space. *)
  fun isElementOnly children =
    List.all (fn Element _ => true | Comment _ => true | Text t => isBlank t | CData _ => false)
             children
    andalso List.exists (fn Text _ => false | _ => true) children

  (* The serializer behind `render` and `renderWith`. `indent` is the width of
     one level, or NONE to add no white space at all. The output is gathered
     as a list of pieces, newest first, and joined once: joining at every
     level would copy each subtree once per ancestor. *)
  fun renderNode (indent : int option) node =
    let
      fun pad depth =
        case indent of
            SOME w => "\n" ^ CharVector.tabulate (Int.max (w, 0) * depth, fn _ => #" ")
          | NONE => ""
      fun attr ((k, v), acc) = "\"" :: escapeAttr v :: "=\"" :: k :: " " :: acc
      (* `flat` is set inside mixed content and under xml:space="preserve",
         where white space is data. Nothing below turns it off again: the
         white space of a descendant of mixed content is inside that content
         whatever the descendant's own xml:space says. *)
      fun go (scope, added, depth, flat, node, acc) =
        case node of
            Text s => escapeText s :: acc
          | Comment s => commentMarkup s :: acc
          | CData s => cdata s :: acc
          | Element { name, ns, attrs, children } =>
              let
                val inner = addDecls (attrs, scope)
                val added = added andalso not (declaresDefault attrs)
                val (qname, decls) = qualify (name, ns, attrs, added, inner)
                val added = case decls of
                                [("xmlns", uri)] => uri <> ""
                              | _ => added
                val scope' = addDecls (decls, inner)
                val acc = List.foldl attr (List.foldl attr (qname :: "<" :: acc) decls) attrs
                val flat =
                  flat orelse (case List.find (fn (k, _) => k = "xml:space") attrs of
                                   SOME (_, "preserve") => true
                                 | _ => false)
              in
                case children of
                    [] => "/>" :: acc
                  | _ =>
                      if Option.isSome indent andalso not flat andalso isElementOnly children
                      then
                        let
                          val inside = pad (depth + 1)
                          fun one (Text _, acc) = acc
                            | one (c, acc) = go (scope', added, depth + 1, false, c, inside :: acc)
                        in
                          ">" :: qname :: "</" :: pad depth :: List.foldl one (">" :: acc) children
                        end
                      else
                        ">" :: qname :: "</"
                        :: List.foldl (fn (c, acc) => go (scope', added, depth + 1, true, c, acc))
                                      (">" :: acc) children
              end
    in
      String.concat (List.rev (go (emptyScope, false, 0, false, node, [])))
    end

  fun render node = renderNode NONE node

  val xmlDeclaration = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"

  fun renderWith { indent, declaration } node =
    (if declaration then xmlDeclaration ^ "\n" else "") ^ renderNode indent node

  (* Is the string UTF-8 with nothing in it that XML forbids? *)
  fun isXmlText s = (checkInput s; true) handle Xml _ => false

  fun hasCr s = CharVector.exists (fn c => c = #"\r") s
  fun startsWithSpace s = String.size s > 0 andalso isSpaceChar (String.sub (s, 0))

  (* Everything outside the root is checked so that what is written is well
     formed and reads back as the same item: no escape exists for any of it. *)
  fun renderDocument ({ decl, doctype, before = pre, root, after = post } : document) =
    let
      fun quoted v = "\"" ^ v ^ "\""
      (* The bytes written are UTF-8, so that is the encoding named, whatever
         the record says (which may be the label of the bytes once parsed). *)
      val declText =
        case decl of
            NONE => ""
          | SOME { version, encoding, standalone } =>
              if not (isVersionNum version) then err ("malformed XML version: " ^ version)
              else
                "<?xml version=" ^ quoted version
                ^ (case encoding of
                       NONE => ""
                     | SOME e => if isEncName e then " encoding=" ^ quoted "UTF-8"
                                 else err ("malformed encoding name: " ^ e))
                ^ (case standalone of
                       NONE => ""
                     | SOME b => " standalone=" ^ quoted (if b then "yes" else "no"))
                ^ "?>\n"
      fun checked (what, s) =
        if not (isXmlText s)
        then err (what ^ " contains invalid UTF-8 or a character XML forbids")
        else if hasCr s
        then err (what ^ " contains a carriage return, which is read back as a line feed")
        else ()
      fun misc (MiscComment c) = (checked ("comment", c); commentMarkup c)
        | misc (MiscPI (target, data)) =
            if not (isXmlText target andalso isNCName target)
               orelse String.map Char.toLower target = "xml"
            then err ("malformed processing instruction target: " ^ target)
            else if String.isSubstring "?>" data
            then err "processing instruction contains ?>"
            else if startsWithSpace data
            then err "processing instruction data starts with white space"
            else ( checked ("processing instruction", data)
                 ; "<?" ^ target ^ (if data = "" then "" else " " ^ data) ^ "?>" )
      (* The text of a document type declaration is not interpreted, so the
         test is the reader itself: written before an empty root, it must come
         back as that text and nothing else. That refuses text that closes
         the declaration early or leaves it open, as well as forbidden
         characters, CR and leading white space. *)
      fun doctypeMarkup d =
        let
          val markup = "<!DOCTYPE " ^ d ^ ">"
          val ok =
            (case parseCore true (markup ^ "<a/>") of
                 { decl = NONE, doctype = SOME d', before = [], after = []
                 , root = Element { name = "a", ns = NONE, attrs = [], children = [] } } =>
                   d' = d
               | _ => false)
            handle At _ => false
        in
          if ok then markup ^ "\n"
          else err "document type declaration cannot be written as given"
        end
    in
      String.concat
        ( declText
          :: (case doctype of NONE => "" | SOME d => doctypeMarkup d)
          :: List.map (fn m => misc m ^ "\n") pre
          @ (render root :: List.map (fn m => "\n" ^ misc m) post) )
    end

  (* ---- DOM helpers ------------------------------------------------------- *)

  (* Matches are gathered newest first and reversed once; appending the
     children's lists at every level would copy each match once per ancestor.
     The predicate is still called in document order. *)
  fun findAll pred node =
    let
      fun go (node, acc) =
        let val acc = if pred node then node :: acc else acc
        in
          case node of
              Element { children, ... } => List.foldl go acc children
            | _ => acc
        end
    in
      List.rev (go (node, []))
    end

  fun byName nm =
    findAll (fn Element { name, ... } => name = nm | _ => false)

  fun children node =
    case node of Element { children = cs, ... } => cs | _ => []

  fun getAttr node k =
    case node of
        Element { attrs, ... } =>
          (case List.find (fn (a, _) => a = k) attrs of
               SOME (_, v) => SOME v
             | NONE => NONE)
      | _ => NONE

  fun localName node =
    case node of Element { name, ... } => SOME name | _ => NONE

  fun nsOf node =
    case node of Element { ns, ... } => ns | _ => NONE

  fun textContent node =
    let
      fun go (node, acc) =
        case node of
            Text s => s :: acc
          | CData s => s :: acc
          | Comment _ => acc
          | Element { children, ... } => List.foldl go acc children
    in
      String.concat (List.rev (go (node, [])))
    end

  (* ---- navigation, editing and building ---------------------------------- *)

  fun isElement node = case node of Element _ => true | _ => false

  fun childElements node = List.filter isElement (children node)

  fun named nm node = case node of Element { name, ... } => name = nm | _ => false

  fun childrenNamed nm node = List.filter (named nm) (children node)

  fun child nm node = List.find (named nm) (children node)

  fun childText nm node = Option.map textContent (child nm node)

  fun attrs node = case node of Element { attrs = a, ... } => a | _ => []

  fun setAttr (k, v) node =
    case node of
        Element { name, ns, attrs, children } =>
          let
            val attrs' =
              if List.exists (fn (a, _) => a = k) attrs
              then List.map (fn (a, old) => if a = k then (a, v) else (a, old)) attrs
              else attrs @ [(k, v)]
          in
            Element { name = name, ns = ns, attrs = attrs', children = children }
          end
      | _ => node

  fun removeAttr k node =
    case node of
        Element { name, ns, attrs, children } =>
          Element { name = name, ns = ns, children = children
                  , attrs = List.filter (fn (a, _) => a <> k) attrs }
      | _ => node

  fun mapChildren f node =
    case node of
        Element { name, ns, attrs, children } =>
          Element { name = name, ns = ns, attrs = attrs, children = List.map f children }
      | _ => node

  fun fold f z node =
    List.foldl (fn (c, acc) => fold f acc c) (f (node, z)) (children node)

  fun elem name attrs children =
    Element { name = name, ns = NONE, attrs = attrs, children = children }

  fun elemNs uri name attrs children =
    Element { name = name, ns = SOME uri, attrs = attrs, children = children }

  fun text s = Text s

  (* A run of neighbouring text is gathered and joined once; joining pair by
     pair would copy the start of a long run once per piece. *)
  fun normalize node =
    let
      fun flush (run, acc) =
        case run of
            [] => acc
          | [s] => Text s :: acc
          | _ => Text (String.concat (List.rev run)) :: acc
      fun merge (nodes, run, acc) =
        case nodes of
            [] => List.rev (flush (run, acc))
          | Text "" :: rest => merge (rest, run, acc)
          | Text s :: rest => merge (rest, s :: run, acc)
          | x :: rest => merge (rest, [], normalize x :: flush (run, acc))
    in
      case node of
          Element { name, ns, attrs, children } =>
            Element { name = name, ns = ns, attrs = attrs
                    , children = merge (children, [], []) }
        | _ => node
    end

  val unescape = decodeEntities

  (* ---- namespace-aware lookups ------------------------------------------- *)

  fun enter scope node =
    case node of Element { attrs, ... } => addDecls (attrs, scope) | _ => scope

  fun defaultNs ({ dflt, ... } : scope) = dflt

  (* A tree built by hand may carry `xmlns:p=""`, which binds nothing. *)
  fun lookupPrefix ({ prefixes, ... } : scope) p =
    if p = "xml" then SOME xmlNsUri
    else if p = "xmlns" then SOME xmlnsNsUri
    else case List.find (fn (k, _) => k = p) prefixes of
             SOME (_, "") => NONE
           | SOME (_, uri) => SOME uri
           | NONE => NONE

  (* A raw name must be a QName (Namespaces in XML 1.0, production 7): an
     NCName, or two joined by one colon. *)
  fun isRawName raw =
    let
      (* Most names are ASCII letters, digits, `_`, `-` and `.` around at most
         one colon; those are settled here without building anything. *)
      val n = String.size raw
      fun letter c = (c >= #"a" andalso c <= #"z") orelse (c >= #"A" andalso c <= #"Z")
                     orelse c = #"_"
      fun plain (i, atStart, colons) =
        if i >= n then not atStart
        else
          let val c = String.sub (raw, i) in
            if c = #":" then not atStart andalso colons = 0 andalso plain (i + 1, true, 1)
            else if atStart then letter c andalso plain (i + 1, false, colons)
            else (letter c orelse (c >= #"0" andalso c <= #"9") orelse c = #"-" orelse c = #".")
                 andalso plain (i + 1, false, colons)
          end
    in
      plain (0, true, 0) orelse (isXmlText raw andalso isQName raw)
    end

  (* NONE for a name that is not a QName or whose prefix is not bound. *)
  fun expand (scope, useDefault, raw) =
    if not (isRawName raw) then NONE
    else
      case splitName raw of
          (NONE, loc) => SOME { ns = if useDefault then defaultNs scope else NONE, name = loc }
        | (SOME p, loc) =>
            Option.map (fn uri => { ns = SOME uri, name = loc }) (lookupPrefix scope p)

  fun expandOrRaise (scope, useDefault, raw) =
    case expand (scope, useDefault, raw) of
        SOME n => n
      | NONE =>
          if isRawName raw
          then err ("unbound namespace prefix: " ^ valOf (#1 (splitName raw)))
          else err ("malformed name: " ^ raw)

  fun attrName scope raw = expandOrRaise (scope, false, raw)

  fun elementName scope raw = expandOrRaise (scope, true, raw)

  fun attrsNs scope node =
    let val inner = enter scope node
    in List.map (fn (k, v) => (attrName inner k, v)) (attrs node) end

  fun getAttrNs scope node (ns, loc) =
    let
      val inner = enter scope node
      val wanted = SOME { ns = ns, name = loc }
    in
      Option.map #2 (List.find (fn (k, _) => expand (inner, false, k) = wanted) (attrs node))
    end

  fun findAllNs pred node =
    let
      fun go (scope, node, acc) =
        let
          val inner = enter scope node
          val acc = if pred (inner, node) then (inner, node) :: acc else acc
        in
          List.foldl (fn (c, a) => go (inner, c, a)) acc (children node)
        end
    in
      List.rev (go (emptyScope, node, []))
    end

  fun byNameNs (ns, loc) =
    findAll (fn Element { name, ns = n, ... } => name = loc andalso n = ns | _ => false)
end
