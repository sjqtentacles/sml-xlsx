(* xml.sig

   A small, pure-Standard-ML XML toolkit: a recursive-descent parser, an
   in-memory DOM, and a well-formed serializer, with XML-namespace support.

   The parser handles elements, attributes (single- or double-quoted), text,
   comments (`<!-- -->`), CDATA sections (`<![CDATA[ ]]>`), the five predefined
   entities (`&lt; &gt; &amp; &quot; &apos;`) and numeric character references
   (`&#nn;` / `&#xhh;`, encoded as UTF-8 via the vendored sml-unicode), empty /
   self-closing tags, and `xmlns` / `xmlns:prefix` namespace declarations with
   prefix resolution. A leading XML declaration (`<?xml ... ?>`), processing
   instructions, and DOCTYPE markup are skipped. Input is UTF-8, or
   ISO-8859-1 if the XML declaration says so (converted to UTF-8, unless it is
   valid UTF-8 already); line ends are read as LF and white space in attribute
   values as spaces, as XML 1.0 requires (2.11, 3.3.3).

   Namespaces are resolved during parsing: an element's `name` is its *local*
   name (the part after any `prefix:`), and `ns` is the resolved namespace URI
   (the default namespace for an unprefixed name, or the URI bound to its
   prefix). The originating `xmlns` / `xmlns:prefix` declarations are preserved
   verbatim in `attrs`, so serializing and re-parsing yields an equal DOM. *)

signature XML =
sig
  datatype node =
      Element of { name     : string                 (* local element name *)
                 , ns       : string option           (* resolved namespace URI *)
                 , attrs    : (string * string) list  (* raw name, unescaped value *)
                 , children : node list }
    | Text of string        (* character data, already unescaped *)
    | Comment of string     (* the text between <!-- and --> *)
    | CData of string       (* the text between <![CDATA[ and ]]> *)

  (* Raised by `parse` (and the lower-level helpers) on malformed input:
     mismatched / unclosed tags, bad entities, unbound namespace prefixes,
     duplicate attributes, malformed names, invalid UTF-8 or characters XML
     forbids, unterminated comments / CDATA, missing root element, etc. *)
  exception Xml of string

  (* Parse a document (a leading UTF-8 byte order mark is skipped) and return
     its root element. Raises `Xml` on malformed
     input or when there is no root element. *)
  val parse : string -> node

  (* Total variant of `parse`: `NONE` instead of raising. *)
  val parseOpt : string -> node option

  (* Serialize a node to a well-formed XML string. Text and attribute values
     are escaped; comments and CDATA are emitted verbatim, except that CDATA
     containing `]]>` is split into adjacent sections, and a CR in CDATA is
     written between two sections as `&#13;`; namespace prefixes are
     reconstructed from the in-scope `xmlns` declarations. An element whose
     `ns` is not declared in scope gets a declaration for it. An element with
     `ns = NONE` is written without a prefix, so under an `xmlns="..."` given
     in `attrs` it reads back in that namespace. Raises `Xml`
     for a comment that contains `--` or ends in `-`, which has no escape. *)
  val render : node -> string

  (* Pre-order collection of every node in the subtree (root included) for
     which the predicate holds. *)
  val findAll : (node -> bool) -> node -> node list

  (* --- DOM helpers --- *)

  (* All descendant elements (and the node itself) whose local name matches. *)
  val byName : string -> node -> node list

  (* The immediate children of an element ([] for non-elements). *)
  val children : node -> node list

  (* Attribute lookup by raw (qualified) attribute name. *)
  val getAttr : node -> string -> string option

  (* The local element name, if the node is an element. *)
  val localName : node -> string option

  (* The resolved namespace URI of an element, if any. *)
  val nsOf : node -> string option

  (* Concatenated character data (Text + CData) of the whole subtree. *)
  val textContent : node -> string

  (* --- Navigation --- *)

  (* The immediate children that are elements. *)
  val childElements : node -> node list

  (* The immediate child elements with the given local name. *)
  val childrenNamed : string -> node -> node list

  (* The first immediate child element with the given local name. *)
  val child : string -> node -> node option

  (* `textContent` of that child. *)
  val childText : string -> node -> string option

  (* The attributes of an element, in document order ([] for non-elements). *)
  val attrs : node -> (string * string) list

  (* Visit the node and then its descendants, in document order. *)
  val fold : (node * 'a -> 'a) -> 'a -> node -> 'a

  (* --- Editing and building --- *)

  (* Set an attribute by raw name: replaces the value in place if the element
     has it, otherwise adds it last. Non-elements are returned unchanged, as
     they are by `removeAttr` and `mapChildren`. *)
  val setAttr : string * string -> node -> node

  val removeAttr : string -> node -> node

  (* Apply a function to each immediate child. *)
  val mapChildren : (node -> node) -> node -> node

  (* `elem name attrs children` is an element in no namespace; `elemNs uri`
     makes one in the namespace `uri`, which `render` declares if nothing in
     scope does. `text` is the `Text` constructor. *)
  val elem   : string -> (string * string) list -> node list -> node
  val elemNs : string -> string -> (string * string) list -> node list -> node
  val text   : string -> node

  (* Join neighbouring `Text` nodes and drop empty ones, throughout the tree.
     `render` writes neighbouring text as one run, so a tree built by hand
     compares equal to its own `parse (render d)` only after this (given that
     it also carries its namespace declarations in `attrs`, and has no CDATA
     that `render` must split). `parse` itself returns two neighbouring
     `Text` nodes in one case, where a processing instruction stood between
     them; `normalize` joins those too. *)
  val normalize : node -> node

  (* --- Namespace-aware lookups ---

     `attrs` holds raw names such as `r:id`, and a node does not know its
     ancestors' declarations, so resolving a prefix takes the declarations in
     scope. A `scope` is that set. *)

  type scope

  (* No declarations: the scope outside the root element. *)
  val emptyScope : scope

  (* The scope inside an element: the given one plus the element's own `xmlns`
     and `xmlns:prefix` attributes. Other nodes leave it unchanged. Entering
     the same element twice changes nothing. `xmlns:p=""`, which only a tree
     built by hand can carry, leaves `p` unbound. *)
  val enter : scope -> node -> scope

  (* The default namespace, and the URI bound to a prefix. `xml` and `xmlns`
     are always bound, to the URIs the Namespaces recommendation reserves. *)
  val defaultNs    : scope -> string option
  val lookupPrefix : scope -> string -> string option

  (* Resolve a raw attribute name. One without a prefix is in no namespace:
     the default namespace does not apply to attributes (Namespaces in XML
     1.0, section 6.2). Raises `Xml` for a prefix that is not bound, and for
     a name that is not a QName as the parser would accept it: empty, with
     two colons, with nothing before or after the colon, or with a character
     a name cannot have (`"p:a:b"`, `"p:"`, `""`, `"1a"`). *)
  val attrName : scope -> string -> { ns : string option, name : string }

  (* The same for an element name, or for a qualified name found in content:
     here a name without a prefix takes the default namespace. *)
  val elementName : scope -> string -> { ns : string option, name : string }

  (* The element's attributes with resolved names. The scope is the one
     around the element or the one inside it. Raises `Xml` as `attrName`. *)
  val attrsNs : scope -> node -> ({ ns : string option, name : string } * string) list

  (* Attribute lookup by namespace URI and local name, whatever prefix the
     document used. The scope is as for `attrsNs`. This one does not raise:
     an attribute whose own name `attrName` would refuse matches nothing. *)
  val getAttrNs : scope -> node -> string option * string -> string option

  (* `findAll`, with each node paired with the scope in force inside it (for
     an element, its own declarations included). The node given is taken to
     be a root: the walk starts from `emptyScope`. *)
  val findAllNs : (scope * node -> bool) -> node -> (scope * node) list

  (* Descendant elements (and the node itself) with this namespace URI and
     local name. *)
  val byNameNs : string option * string -> node -> node list

  (* --- Errors with a position --- *)

  (* Where `parse` stopped: `line` and `col` count from 1, `col` in
     characters; `offset` is a byte offset from 0 into the string given.
     All three describe that string as it was given, not the text after line
     ends were normalised or ISO-8859-1 was converted: `line` is one more than
     the number of line ends before `offset`, where a CRLF pair, a CR on its
     own and an LF each end one line, and `col` is one more than the number of
     characters between the last of them and `offset` (UTF-8 sequences count
     once; in converted ISO-8859-1 input every byte is a character; a leading
     byte order mark is not counted).
     `msg` is the message `parse` raises in `Xml`. The position is that of the
     parser when it gave up, which for an error about a whole tag (a duplicate
     attribute, an unbound prefix) is the end of that tag, and for a bad
     entity reference the end of the text it is in. Invalid UTF-8 and
     characters XML forbids are found before parsing starts and reported at
     the first offending byte, even when something else is wrong earlier. *)
  type error = { line : int, col : int, offset : int, msg : string }

  datatype 'a result = Ok of 'a | Error of error

  (* `parse`, returning the failure instead of raising it. *)
  val parseResult : string -> node result

  (* "line:col: msg" *)
  val errorToString : error -> string

  (* --- Whole documents ---

     `parse` returns the root element and drops what surrounds it. A
     `document` keeps it: the XML declaration, the text of the document type
     declaration between `<!DOCTYPE` and its closing `>` (not interpreted),
     and the comments and processing instructions before and after the root.
     A processing instruction is (target, data). Those inside the root
     element are still dropped, since `node` has no constructor for them. *)

  datatype misc = MiscComment of string | MiscPI of string * string

  type document =
    { decl    : { version : string, encoding : string option
                , standalone : bool option } option
    , doctype : string option
    , before  : misc list
    , root    : node
    , after   : misc list }

  (* Unlike `parse`, which skips the XML declaration unread, this raises
     `Xml` for one that is malformed, and for one that names an encoding
     other than UTF-8, ISO-8859-1 or US-ASCII (in any case; no aliases):
     those are the ones it can decode, where `parse` reads the bytes of any
     other as UTF-8. US-ASCII input with a byte above 0x7F is refused too.
     `encoding` in the result is the name as the declaration spelled it. *)
  val parseDocument       : string -> document
  val parseDocumentResult : string -> document result

  (* One item per line: the declaration, the DOCTYPE, the `before` items
     (a document does not record which of them stood ahead of the DOCTYPE),
     the root as `render` writes it, the `after` items.

     The output is UTF-8, and the declaration says so: if `encoding` is
     `SOME` of any name, `encoding="UTF-8"` is written, and if it is `NONE`
     no encoding is written (UTF-8 being what a reader then assumes). The
     name in the record is not written; it is where `parseDocument` leaves
     the label the input carried.

     Nothing outside the root can be escaped, so what cannot be written so
     that it reads back unchanged raises `Xml`: a version that is not `1.`
     and digits; an encoding that is not a name; a processing instruction
     whose target is not a name without a colon or is `xml` in any case, or
     whose data contains `?>` or starts with white space; a comment that
     contains `--` or ends in `-`; a `doctype` that would not be read back
     as that one declaration (a `>` that ends it early, an open literal,
     subset, comment or processing instruction, leading white space); and,
     in any of the three, invalid UTF-8, a character XML forbids, or a CR
     (a reader turns it into LF).

     The round trip, for a document `d` that `parseDocument` returned (and
     for any other that this function does not refuse, if its root is a tree
     `parse (render root) = normalize root` holds for):

       parseDocument (renderDocument d)
         = { decl    = d's, with `SOME "UTF-8"` for the encoding if it had one
           , doctype = #doctype d, before = #before d, after = #after d
           , root    = normalize (#root d) }

     `normalize` comes in because `parse` returns two `Text` nodes where a
     processing instruction stood between them (`<a>x<?p?>y</a>`) and a
     reader of the output sees one. A second round trip is exact. *)
  val renderDocument : document -> string

  (* --- Serializer options --- *)

  (* `render` with options. `declaration` puts
     `<?xml version="1.0" encoding="UTF-8"?>` and a line break first.
     `indent = SOME n` breaks lines and indents by `n` spaces per level, but
     only inside an element whose children are elements, comments and
     white-space-only text (that text is replaced); an element with any other
     text or CDATA among its children is written exactly as `render` writes
     it, descendants included, and so is an element with
     `xml:space="preserve"`. Nothing inside either is indented, whatever
     `xml:space` it carries itself: `xml:space="default"` does not turn
     indenting back on. `indent = NONE` adds no white space.

     So the output always reads back as the same tree, apart from the
     white-space-only text that was replaced: take that text out of
     `normalize (parse (renderWith opts d))` and out of `normalize d` (for a
     `d` that `parse (render d) = normalize d` holds for) and the two are
     equal. White-space-only text counts as replaceable even if the document
     wrote it as character references (`&#32;`). The output grows with
     `n` times depth per line; the time taken is linear in its size. *)
  val renderWith : { indent : int option, declaration : bool } -> node -> string

  (* --- Escaping primitives --- *)

  (* Escape `&`, `<`, `>` and CR for a text context. *)
  val escapeText : string -> string

  (* Escape `&`, `<`, `>`, `"`, tab, LF and CR for a double-quoted attribute
     value. *)
  val escapeAttr : string -> string

  (* The inverse of both: expand the five predefined entities and character
     references. Raises `Xml` for any other entity, a character reference XML
     forbids, or an `&` with no `;` after it. *)
  val unescape : string -> string
end
