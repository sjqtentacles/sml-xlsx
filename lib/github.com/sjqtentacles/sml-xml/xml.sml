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

  fun parse source =
    let
      val source = toUtf8 source
      val () = checkInput source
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

      fun isWs c = c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"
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

      fun parseComment () =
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
          Comment raw
        end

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

      (* Skip `<? ... ?>` and return its target. *)
      fun skipMarkedPI () =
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
        in
          Substring.string (Substring.takel (not o isWs) body)
        end

      (* The target `xml`, in any case, is reserved for the XML declaration. *)
      fun skipPI () =
        let val target = skipMarkedPI () in
          if String.map Char.toLower target = "xml"
          then err "XML declaration not at the start of the document"
          else if isNCName target then ()
          else err "malformed processing instruction target"
        end

      (* Skip <!DOCTYPE ...>, tracking [ ] depth so an internal subset
         containing '>' does not end it early. Brackets inside a literal, a
         comment or a processing instruction do not count. *)
      fun skipDoctype () =
        ( pos := !pos + 9  (* "<!DOCTYPE" *)
        ; let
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
          in loop 0 end )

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

      fun skipXmlDecl () =
        if looking "<?xml" andalso !pos + 5 < n andalso isWs (String.sub (input, !pos + 5))
        then ignore (skipMarkedPI ()) else ()

      fun skipProlog seenDoctype =
        ( skipWs ()
        ; if looking "<?" then (skipPI (); skipProlog seenDoctype)
          else if looking "<!--" then (ignore (parseComment ()); skipProlog seenDoctype)
          else if looking "<!DOCTYPE" then
            if seenDoctype then err "second DOCTYPE"
            else (skipDoctype (); skipProlog true)
          else () )

      fun skipEpilog () =
        ( skipWs ()
        ; if looking "<!--" then (ignore (parseComment ()); skipEpilog ())
          else if looking "<?" then (skipPI (); skipEpilog ())
          else () )

      val () = skipXmlDecl ()
      val () = skipProlog false
      val root =
        if not (looking "<") orelse looking "</" orelse looking "<!" orelse looking "<?"
        then err "missing root element"
        else parseElement emptyScope
      val () = skipEpilog ()
    in
      if eof () then root else err "trailing content after root element"
    end

  fun parseOpt s = SOME (parse s) handle _ => NONE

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

  fun render node =
    let
      fun renderAttr (k, v) = " " ^ k ^ "=\"" ^ escapeAttr v ^ "\""
      fun go (scope, added, node) =
        case node of
            Text s => escapeText s
          | Comment s =>
              if String.isSubstring "--" s orelse String.isSuffix "-" s
              then err "comment contains -- or ends in -"
              else "<!--" ^ s ^ "-->"
          | CData s => cdata s
          | Element { name, ns, attrs, children } =>
              let
                val inner = addDecls (attrs, scope)
                val added = added andalso not (declaresDefault attrs)
                val (qname, decls) = qualify (name, ns, attrs, added, inner)
                val added = case decls of
                                [("xmlns", uri)] => uri <> ""
                              | _ => added
                val scope' = addDecls (decls, inner)
                val opening = "<" ^ qname
                              ^ String.concat (List.map renderAttr (decls @ attrs))
              in
                case children of
                    [] => opening ^ "/>"
                  | _ =>
                      opening ^ ">"
                      ^ String.concat (List.map (fn c => go (scope', added, c)) children)
                      ^ "</" ^ qname ^ ">"
              end
    in
      go (emptyScope, false, node)
    end

  (* ---- DOM helpers ------------------------------------------------------- *)

  fun findAll pred node =
    let
      val self = if pred node then [node] else []
      val kids =
        case node of
            Element { children, ... } => List.concat (List.map (findAll pred) children)
          | _ => []
    in
      self @ kids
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
    case node of
        Text s => s
      | CData s => s
      | Comment _ => ""
      | Element { children, ... } => String.concat (List.map textContent children)
end
