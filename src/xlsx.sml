(* xlsx.sml

   Office Open XML (`.xlsx`) reader/writer. The XML parts are built and parsed
   with the vendored `Xml`; the package is zipped/unzipped with the vendored
   `Zip`. Deterministic: ZIP mod-times are zeroed by `sml-zip` and numbers are
   formatted with a fixed, compiler-independent routine, so output is
   byte-identical across runs and across MLton / Poly/ML. *)

structure Xlsx :> XLSX =
struct
  datatype value =
      Num of real
    | Str of string
    | Bool of bool
    | Formula of string * value

  type cell = string * value
  type sheet = { name : string, cells : cell list }
  type workbook = { sheets : sheet list }

  exception Xlsx of string

  fun cell c = c
  fun sheet (name, cells) = { name = name, cells = cells }
  fun workbook sheets = { sheets = sheets }

  (* ---- namespace / content-type constants ------------------------------- *)

  val mainNs   = "http://schemas.openxmlformats.org/spreadsheetml/2006/main"
  val ctNs     = "http://schemas.openxmlformats.org/package/2006/content-types"
  val pkgRelNs = "http://schemas.openxmlformats.org/package/2006/relationships"
  val odRelNs  = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"

  val xmlDecl  = "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>"

  (* ---- small helpers ----------------------------------------------------- *)

  (* map a function over a list together with each element's 0-based index *)
  fun mapi f xs =
    let
      fun go (_, []) = []
        | go (i, x :: rest) = f (i, x) :: go (i + 1, rest)
    in go (0, xs) end

  (* The end of the run of characters satisfying `p` that starts at `i`. *)
  fun spanFrom (p, s, i) =
    let
      val n = String.size s
      fun loop j = if j < n andalso p (String.sub (s, j)) then loop (j + 1) else j
    in loop i end

  (* Column letters to a 1-based column number ("A" is 1, "AA" is 27). At most
     six letters are accepted, which keeps the number inside a 32-bit `int`. *)
  fun colNumber s =
    if s = "" orelse String.size s > 6 orelse not (CharVector.all Char.isAlpha s)
    then NONE
    else SOME (CharVector.foldl
                 (fn (c, n) => n * 26 + (ord (Char.toUpper c) - ord #"A" + 1)) 0 s)

  fun colName n =
    let
      fun go (0, cs) = String.implode cs
        | go (n, cs) =
            go ((n - 1) div 26, chr (ord #"A" + (n - 1) mod 26) :: cs)
    in go (n, []) end

  (* A 1-based row number. Parsed via `IntInf` and bounded to the portable
     signed-32-bit range, so a huge row in a malformed reference is rejected
     identically on MLton and Poly/ML. *)
  fun rowNumber s =
    if s = "" orelse not (CharVector.all Char.isDigit s) then NONE
    else
      case IntInf.fromString s of
          SOME n => if n >= 1 andalso n <= 2147483647 then SOME (IntInf.toInt n)
                    else NONE
        | NONE => NONE

  (* Parse an A1-style reference to (row, column). *)
  fun parseRef r =
    let val k = spanFrom (Char.isAlpha, r, 0) in
      case (rowNumber (String.extract (r, k, NONE)),
            colNumber (String.substring (r, 0, k))) of
          (SOME row, SOME col) => SOME (row, col)
        | _ => NONE
    end

  (* Whether the decimal `digits` * 10^k rounds to `a`, a finite positive real:
     it must lie within half a unit in the last place of `a` (a quarter below a
     power of two), ties going to an even mantissa. Computed exactly, because
     `Real.fromString` is not: on arm64, Poly/ML 5.9.2 reads the shortest form
     of many powers of two as half their value. *)
  fun readsAs (a, digits, k) =
    let
      val { man, exp } = Real.toManExp a
      (* a = m * 2^e; 2^~1074 is the unit of subnormal reals. The conversion is
         of a whole number; TO_NEAREST is off by one there on Poly/ML 5.9.2. *)
      val e = Int.max (exp - 53, ~1074)
      val m = Real.toLargeInt IEEEReal.TO_ZERO
                (Real.fromManExp { man = man, exp = exp - e })
      val four : LargeInt.int = 4
      val lo = four * m - (if m = 4503599627370496 andalso e > ~1074 then 1 else 2)
      val hi = four * m + 2
      fun scale (base, n) = if n > 0 then IntInf.pow (base, n) else 1
      val unit = scale (2, e) * scale (10, ~k)
      val v = four * valOf (LargeInt.fromString digits) * scale (10, k) * scale (2, ~e)
    in
      if m mod 2 = 0 then lo * unit <= v andalso v <= hi * unit
      else lo * unit < v andalso v < hi * unit
    end

  (* The shortest decimal that reads back as exactly `r`, written plainly for
     moderate exponents and as `1E-11` otherwise. `Real.fmt` with an explicit
     digit count is used because Real.toString differs between MLton and
     Poly/ML. 15 to 17 significant digits identify every normal real; subnormal
     reals carry fewer, so for them the search starts at one digit. Powers of
     two go from 15 digits to 17, which more readers get right (see above). *)
  fun fmtNum r =
    if not (Real.isFinite r) then raise Xlsx "number is not finite"
    else if Real.== (r, 0.0) then (if Real.signBit r then "-0" else "0")
    else
      let
        val a = Real.abs r
        (* the digits and exponent of `a` with n digits after the point *)
        fun sci n =
          let
            val s = Real.fmt (StringCvt.SCI (SOME n)) a
            val k = spanFrom (fn c => c <> #"E", s, 0)
          in
            (String.translate (fn #"." => "" | c => String.str c)
                              (String.substring (s, 0, k)),
             valOf (Int.fromString (String.extract (s, k + 1, NONE))))
          end
        val next = if Real.== (#man (Real.toManExp a), 0.5) then 2 else 1
        fun search n =
          let val (ds, ex) = sci n in
            if n >= 16 orelse readsAs (a, ds, ex - n) then (ds, ex)
            else search (if n = 14 then n + next else n + 1)
          end
        val (ds, ex) = search (if a < 2.3E~308 then 0 else 14)
        fun trim n = if n > 1 andalso String.sub (ds, n - 1) = #"0" then trim (n - 1) else n
        val ds = String.substring (ds, 0, trim (String.size ds))
        val n = String.size ds
        fun zeros k = CharVector.tabulate (k, fn _ => #"0")
        fun point i =
          if i >= n then ds
          else String.substring (ds, 0, i) ^ "." ^ String.extract (ds, i, NONE)
        val body =
          if ex < ~10 then point 1 ^ "E-" ^ Int.toString (~ ex)
          else if ex > 20 then point 1 ^ "E+" ^ Int.toString ex
          else if ex < 0 then "0." ^ zeros (~ ex - 1) ^ ds
          else if n <= ex + 1 then ds ^ zeros (ex + 1 - n)
          else point (ex + 1)
      in
        if r < 0.0 then "-" ^ body else body
      end

  (* ---- escaped characters (ST_Xstring) ------------------------------------ *)

  (* SpreadsheetML writes a character that XML 1.0 cannot hold as `_xHHHH_`
     (a UTF-16 code unit in hex), and the `_` of text that already looks like
     such an escape as `_x005F_`. *)

  fun hexVal c =
    if Char.isDigit c then ord c - ord #"0"
    else ord (Char.toLower c) - ord #"a" + 10

  (* the code unit of an escape starting at position i *)
  fun escapeAt (s, i) =
    if i + 7 <= String.size s
       andalso String.sub (s, i) = #"_" andalso String.sub (s, i + 1) = #"x"
       andalso String.sub (s, i + 6) = #"_"
    then
      let val h = String.substring (s, i + 2, 4) in
        if CharVector.all Char.isHexDigit h
        then SOME (CharVector.foldl (fn (c, n) => n * 16 + hexVal c) 0 h)
        else NONE
      end
    else NONE

  fun encodeText s =
    let
      val _ = Unicode.decodeUtf8 s
              handle Unicode.Malformed _ => raise Xlsx "text is not valid UTF-8"
      val n = String.size s
      fun ctrl c =
        "_x00" ^ StringCvt.padLeft #"0" 2 (Int.fmt StringCvt.HEX (ord c)) ^ "_"
      fun noncharacter i =
        i + 3 <= n andalso
        (case String.substring (s, i, 3) of
             "\239\191\190" => true
           | "\239\191\191" => true
           | _ => false)
      fun go (i, acc) =
        if i >= n then String.concat (List.rev acc)
        else
          let val c = String.sub (s, i) in
            if c < #" " andalso c <> #"\t" andalso c <> #"\n" then
              go (i + 1, ctrl c :: acc)
            else if c = #"_" andalso Option.isSome (escapeAt (s, i)) then
              go (i + 1, "_x005F_" :: acc)
            else if c = #"\239" andalso noncharacter i then
              go (i + 3, (if String.sub (s, i + 2) = #"\190" then "_xFFFE_"
                          else "_xFFFF_") :: acc)
            else go (i + 1, String.str c :: acc)
          end
    in go (0, []) end

  (* Undo `encodeText`. A surrogate pair of escapes is one character; a lone
     surrogate has no UTF-8 form and stays as the text it is. *)
  fun decodeText s =
    let
      val n = String.size s
      fun go (i, acc) =
        if i >= n then String.concat (List.rev acc)
        else
          case escapeAt (s, i) of
              NONE => go (i + 1, String.str (String.sub (s, i)) :: acc)
            | SOME u =>
                if u < 0xD800 orelse u > 0xDFFF then
                  go (i + 7, Unicode.encodeUtf8 [u] :: acc)
                else
                  (case escapeAt (s, i + 7) of
                       SOME v =>
                         if u < 0xDC00 andalso v >= 0xDC00 andalso v <= 0xDFFF then
                           go (i + 14,
                               Unicode.encodeUtf8
                                 [0x10000 + (u - 0xD800) * 1024 + (v - 0xDC00)] :: acc)
                         else go (i + 7, String.substring (s, i, 7) :: acc)
                     | NONE => go (i + 7, String.substring (s, i, 7) :: acc))
    in
      if String.isSubstring "_x" s then go (0, []) else s
    end

  (* ---- shared-string pool ------------------------------------------------ *)

  fun collectStrings (wb : workbook) =
    let
      fun fromCells cells =
        List.mapPartial (fn (_, Str s) => SOME s | _ => NONE) cells
      val all = List.concat (List.map (fn sh => fromCells (#cells sh)) (#sheets wb))
      fun dedup ([], acc) = List.rev acc
        | dedup (x :: xs, acc) =
            if List.exists (fn y => y = x) acc then dedup (xs, acc)
            else dedup (xs, x :: acc)
    in
      { uniq = dedup (all, []), total = List.length all }
    end

  fun poolIndex (uniq, s) =
    let
      fun loop (_, []) = raise Xlsx ("shared string not in pool: " ^ s)
        | loop (i, x :: xs) = if x = s then i else loop (i + 1, xs)
    in loop (0, uniq) end

  (* ---- XML node builders ------------------------------------------------- *)

  fun el (name, attrs, children) =
    Xml.Element { name = name, ns = NONE, attrs = attrs, children = children }
  fun text s = Xml.Text s

  fun vEl s = el ("v", [], [text s])
  fun fEl f = el ("f", [], [text (encodeText f)])

  fun cellNode uniq (cref, value) =
    let
      fun c (extra, children) = el ("c", ("r", cref) :: extra, children)
      fun base v =
        case v of
            Num r => ([], vEl (fmtNum r))
          | Str s => ([("t", "s")], vEl (Int.toString (poolIndex (uniq, s))))
          | Bool b => ([("t", "b")], vEl (if b then "1" else "0"))
          | Formula _ => raise Xlsx "nested formula is not supported"
    in
      case value of
          Formula (f, cached) =>
            let
              (* a formula's cached result uses an inline type, not the pool *)
              val (extra, vstr) =
                case cached of
                    Num r => ([], fmtNum r)
                  | Str s => ([("t", "str")], encodeText s)
                  | Bool b => ([("t", "b")], if b then "1" else "0")
                  | Formula _ => raise Xlsx "nested formula is not supported"
            in
              c (extra, [fEl f, vEl vstr])
            end
        | v => let val (extra, vnode) = base v in c (extra, [vnode]) end
    end

  (* Consumers require rows in ascending order and, within a row, cells in
     ascending column order, each at most once. *)
  fun sortCells (cells : cell list) =
    let
      fun place (c as (r, _)) =
        case parseRef r of
            SOME pos => (pos, c)
          | NONE => raise Xlsx ("malformed cell reference: " ^ r)
      fun cmp ((r1, c1), (r2, c2)) =
        case Int.compare (r1, r2) of EQUAL => Int.compare (c1, c2) | ord => ord
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (x :: xs, y :: ys, acc) =
            (case cmp (#1 x, #1 y) of
                 LESS => merge (xs, y :: ys, x :: acc)
               | GREATER => merge (x :: xs, ys, y :: acc)
               | EQUAL => raise Xlsx ("duplicate cell reference: " ^ #1 (#2 y)))
      fun sort [] = []
        | sort [x] = [x]
        | sort xs =
            let val k = List.length xs div 2
            in merge (sort (List.take (xs, k)), sort (List.drop (xs, k)), []) end
    in
      sort (List.map place cells)
    end

  (* Group sorted cells into (row number, cells) runs. *)
  fun groupRows cells =
    let
      fun go ([], acc) = List.rev acc
        | go (((r, _), c) :: rest, (r', cs) :: acc) =
            if r = r' then go (rest, (r', c :: cs) :: acc)
            else go (rest, (r, [c]) :: (r', cs) :: acc)
        | go (((r, _), c) :: rest, []) = go (rest, [(r, [c])])
    in
      List.map (fn (r, cs) => (r, List.rev cs)) (go (cells, []))
    end

  fun rowNode uniq (rn, cells) =
    el ("row", [("r", Int.toString rn)], List.map (cellNode uniq) cells)

  fun worksheetNode uniq (sh : sheet) =
    let
      val rows = List.map (rowNode uniq) (groupRows (sortCells (#cells sh)))
    in
      el ("worksheet", [("xmlns", mainNs)], [el ("sheetData", [], rows)])
    end

  fun siNode s0 =
    let
      val s = encodeText s0
      (* preserve significant leading/trailing whitespace per the spec *)
      val needPreserve =
        s <> "" andalso
        (Char.isSpace (String.sub (s, 0))
         orelse Char.isSpace (String.sub (s, String.size s - 1)))
      val attrs = if needPreserve then [("xml:space", "preserve")] else []
    in
      el ("si", [], [el ("t", attrs, [text s])])
    end

  fun sharedStringsNode {uniq, total} =
    el ("sst",
        [("xmlns", mainNs),
         ("count", Int.toString total),
         ("uniqueCount", Int.toString (List.length uniq))],
        List.map siNode uniq)

  fun contentTypesNode nSheets =
    let
      fun deflt (ext, ct) =
        el ("Default", [("Extension", ext), ("ContentType", ct)], [])
      fun override (part, ct) =
        el ("Override", [("PartName", part), ("ContentType", ct)], [])
      val sheetOverrides =
        List.tabulate
          (nSheets,
           fn i =>
             override
               ("/xl/worksheets/sheet" ^ Int.toString (i + 1) ^ ".xml",
                "application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"))
    in
      el ("Types", [("xmlns", ctNs)],
          [ deflt ("rels", "application/vnd.openxmlformats-package.relationships+xml"),
            deflt ("xml", "application/xml"),
            override ("/xl/workbook.xml",
                      "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml") ]
          @ sheetOverrides
          @ [ override ("/xl/sharedStrings.xml",
                        "application/vnd.openxmlformats-officedocument.spreadsheetml.sharedStrings+xml") ])
    end

  fun rootRelsNode () =
    el ("Relationships", [("xmlns", pkgRelNs)],
        [ el ("Relationship",
              [("Id", "rId1"),
               ("Type", odRelNs ^ "/officeDocument"),
               ("Target", "xl/workbook.xml")], []) ])

  fun workbookNode (sheets : sheet list) =
    let
      val sheetEls =
        mapi
          (fn (i, sh) =>
             el ("sheet",
                 [("name", #name sh),
                  ("sheetId", Int.toString (i + 1)),
                  ("r:id", "rId" ^ Int.toString (i + 1))], []))
          sheets
    in
      el ("workbook", [("xmlns", mainNs), ("xmlns:r", odRelNs)],
          [el ("sheets", [], sheetEls)])
    end

  fun workbookRelsNode nSheets =
    let
      val sheetRels =
        List.tabulate
          (nSheets,
           fn i =>
             el ("Relationship",
                 [("Id", "rId" ^ Int.toString (i + 1)),
                  ("Type", odRelNs ^ "/worksheet"),
                  ("Target", "worksheets/sheet" ^ Int.toString (i + 1) ^ ".xml")], []))
      val ssRel =
        el ("Relationship",
            [("Id", "rId" ^ Int.toString (nSheets + 1)),
             ("Type", odRelNs ^ "/sharedStrings"),
             ("Target", "sharedStrings.xml")], [])
    in
      el ("Relationships", [("xmlns", pkgRelNs)], sheetRels @ [ssRel])
    end

  fun renderPart node = xmlDecl ^ Xml.render node

  fun parts (wb : workbook) =
    let
      val sheets = #sheets wb
      val n = List.length sheets
      val pool = collectStrings wb
      val worksheetParts =
        mapi
          (fn (i, sh) =>
             ("xl/worksheets/sheet" ^ Int.toString (i + 1) ^ ".xml",
              renderPart (worksheetNode (#uniq pool) sh)))
          sheets
    in
      [ ("[Content_Types].xml", renderPart (contentTypesNode n)),
        ("_rels/.rels", renderPart (rootRelsNode ())),
        ("xl/workbook.xml", renderPart (workbookNode sheets)),
        ("xl/_rels/workbook.xml.rels", renderPart (workbookRelsNode n)) ]
      @ worksheetParts
      @ [ ("xl/sharedStrings.xml", renderPart (sharedStringsNode pool)) ]
    end

  (* ---- serialize --------------------------------------------------------- *)

  fun toBytes wb =
    let
      val entries =
        List.map
          (fn (name, xml) => Zip.deflated (name, Byte.stringToBytes xml))
          (parts wb)
    in
      Zip.write { entries = entries, level = 6 }
    end

  (* ---- parse ------------------------------------------------------------- *)

  fun parseDoc s = Xml.parse s

  fun childrenNamed (node, nm) =
    List.filter (fn c => Xml.localName c = SOME nm) (Xml.children node)

  fun firstChildNamed (node, nm) =
    case childrenNamed (node, nm) of x :: _ => SOME x | [] => NONE

  fun reqAttr (node, k) =
    case Xml.getAttr node k of
        SOME v => v
      | NONE => raise Xlsx ("missing attribute '" ^ k ^ "'")

  (* The text of an `<si>` or `<is>`: its own `<t>` and those of its rich-text
     runs `<r>`. Phonetic runs `<rPh>` are a reading aid, not part of it. *)
  fun richText node =
    decodeText
      (String.concat
         (List.map
            (fn c =>
               case Xml.localName c of
                   SOME "t" => Xml.textContent c
                 | SOME "r" => String.concat (List.map Xml.textContent (childrenNamed (c, "t")))
                 | _ => "")
            (Xml.children node)))

  fun parseSst s =
    let
      val root = parseDoc s
      val sis = Xml.byName "si" root
    in
      Vector.fromList (List.map richText sis)
    end

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  fun parseNum vs =
    case realFromString vs of
        SOME r => r
      | NONE => raise Xlsx ("malformed number: " ^ vs)

  (* Resolve a shared-string reference from an *untrusted* worksheet cell. The
     index text comes straight from the file, so it may be non-numeric, negative,
     larger than a 32-bit `int` can hold (which would overflow `Int.fromString`
     on MLton while succeeding on Poly/ML), or an in-range integer that points
     past the end of the table. Parse with `IntInf.fromString` (never overflows)
     and bounds-check against a fixed 32-bit literal -- `Int.maxInt` is `NONE`
     under Poly/ML -- before narrowing to `int`; then bounds-check the vector.
     Any malformed or out-of-range reference degrades to the documented
     empty-string fallback (matching the `NONE => Str ""` case above), so the
     reader never raises `Overflow` / `Option` / `Subscript` and behaves
     identically across compilers. *)
  fun sstLookup (sst, vs) =
    let
      val maxInt32 : IntInf.int = 2147483647
    in
      case IntInf.fromString vs of
          SOME i =>
            if i >= 0 andalso i <= maxInt32 then
              let val idx = IntInf.toInt i in
                if idx < Vector.length sst then Vector.sub (sst, idx) else ""
              end
            else ""
        | NONE => ""
    end

  (* ---- shared formulas --------------------------------------------------- *)

  (* The last column (XFD) and row a formula can refer to. *)
  val maxCol = 16384
  val maxRow = 1048576

  (* Rewrite a formula as if it were filled `dRow` rows down and `dCol` columns
     right: relative references move, `$`-anchored parts stay. Text literals,
     quoted sheet names, `[...]` parts, function names, sheet names and defined
     names are copied. A reference that would leave the sheet becomes #REF!. *)
  fun shiftFormula (dRow, dCol) f =
    let
      val n = String.size f
      fun at i = if i < n then String.sub (f, i) else #"\000"
      fun slice (i, j) = String.substring (f, i, j - i)
      fun isWord c =
        Char.isAlphaNum c orelse c = #"_" orelse c = #"." orelse c = #"$"
        orelse c = #"\\" orelse c = #"?" orelse c >= #"\128"
      fun wordEnd i = spanFrom (isWord, f, i)

      (* past the closing quote; a doubled quote is an escaped one *)
      fun quoted (q, i) =
        if i >= n then n
        else if at i <> q then quoted (q, i + 1)
        else if at (i + 1) = q then quoted (q, i + 2)
        else i + 1
      (* past the matching bracket; an apostrophe escapes the next character *)
      fun bracketed (depth, i) =
        if i >= n then n
        else case at i of
                 #"'" => bracketed (depth, i + 2)
               | #"[" => bracketed (depth + 1, i + 1)
               | #"]" => if depth = 1 then i + 1 else bracketed (depth - 1, i + 1)
               | _ => bracketed (depth, i + 1)

      fun shiftBy (parse, print, limit, delta) (anchored, s) =
        case parse s of
            NONE => NONE
          | SOME k =>
              if k > limit then NONE
              else if anchored then SOME (SOME ("$" ^ s))
              else if k + delta < 1 orelse k + delta > limit then SOME NONE
              else SOME (SOME (print (k + delta)))
      val shiftCol = shiftBy (colNumber, colName, maxCol, dCol)
      val shiftRow = shiftBy (rowNumber, Int.toString, maxRow, dRow)

      (* `$`-prefix flag and the rest of a word *)
      fun anchor w =
        if String.isPrefix "$" w then (true, String.extract (w, 1, NONE)) else (false, w)

      (* NONE: not a reference; SOME NONE: a reference off the sheet *)
      fun cellWord w =
        let
          val (ca, w1) = anchor w
          val k = spanFrom (Char.isAlpha, w1, 0)
        in
          case (shiftCol (ca, String.substring (w1, 0, k)),
                shiftRow (anchor (String.extract (w1, k, NONE)))) of
              (SOME (SOME c), SOME (SOME r)) => SOME (SOME (c ^ r))
            | (SOME _, SOME _) => SOME NONE
            | _ => NONE
        end

      (* a word followed by one of these names something else *)
      fun isPlain j = at j <> #"(" andalso at j <> #"!" andalso at j <> #"["

      (* whole columns `A:C` or whole rows `1:3` *)
      fun lineRange (w1, w2) =
        let
          fun both shift =
            case (shift (anchor w1), shift (anchor w2)) of
                (SOME (SOME a), SOME (SOME b)) => SOME (a ^ ":" ^ b)
              | (SOME _, SOME _) => SOME "#REF!"
              | _ => NONE
        in
          case both shiftCol of NONE => both shiftRow | r => r
        end

      fun word (i, acc) =
        let
          val j = wordEnd i
          val w = slice (i, j)
          fun single () =
            go (j, (case if isPlain j then cellWord w else NONE of
                        SOME (SOME w') => w'
                      | SOME NONE => "#REF!"
                      | NONE => w) :: acc)
        in
          if at j = #":" then
            let val k = wordEnd (j + 1) in
              case if isPlain k then lineRange (w, slice (j + 1, k)) else NONE of
                  SOME r => go (k, r :: acc)
                | NONE => single ()
            end
          else single ()
        end

      and go (i, acc) =
        if i >= n then String.concat (List.rev acc)
        else
          let
            val c = at i
            fun copyTo j = go (j, slice (i, j) :: acc)
          in
            if c = #"\"" orelse c = #"'" then copyTo (quoted (c, i + 1))
            else if c = #"[" then copyTo (Int.min (n, bracketed (0, i)))
            else if isWord c then word (i, acc)
            else copyTo (i + 1)
          end
    in
      if dRow = 0 andalso dCol = 0 then f else go (0, [])
    end

  (* Pair every `<c>` of a worksheet with its reference and position. The `r`
     attribute is optional on both `<row>` and `<c>`: without it a row follows
     the previous row, and a cell the previous cell of its row. *)
  fun placedCells root =
    let
      fun nextRow r =
        if r >= 2147483647 then raise Xlsx "cell row out of range" else r + 1
      fun inRow (_, _, [], acc) = acc
        | inRow (row, prev, c :: cs, acc) =
            let
              val attr = Xml.getAttr c "r"
              val pos as (_, col) =
                Option.getOpt (Option.mapPartial parseRef attr, (row, prev + 1))
              val cref = case attr of
                             SOME r => r
                           | NONE => colName col ^ Int.toString row
            in
              inRow (row, col, cs, (cref, pos, c) :: acc)
            end
      fun rows (_, [], acc) = List.rev acc
        | rows (prev, r :: rs, acc) =
            let
              val row = case Option.mapPartial rowNumber (Xml.getAttr r "r") of
                            SOME n => n
                          | NONE => nextRow prev
            in
              rows (row, rs, inRow (row, 0, childrenNamed (r, "c"), acc))
            end
    in
      rows (0, List.concat (List.map (fn d => childrenNamed (d, "row"))
                                     (childrenNamed (root, "sheetData"))), [])
    end

  fun parseWorksheet (sst, s) =
    let
      val cells = placedCells (parseDoc s)

      (* The cells that carry the text of a shared formula, latest first. *)
      fun master (_, pos, c) =
        case firstChildNamed (c, "f") of
            NONE => NONE
          | SOME f =>
              (case (Xml.getAttr f "t", Xml.getAttr f "si", Xml.textContent f) of
                   (_, _, "") => NONE
                 | (SOME "shared", SOME si, txt) => SOME (si, (pos, decodeText txt))
                 | _ => NONE)
      val allMasters = List.mapPartial master cells

      fun formulaText (masters, (row, col), f) =
        case (Xml.textContent f, Xml.getAttr f "t", Xml.getAttr f "si") of
            ("", SOME "shared", SOME si) =>
              let
                fun look ms = Option.map #2 (List.find (fn (k, _) => k = si) ms)
                val m = case look masters of NONE => look allMasters | m => m
              in
                case m of
                    SOME ((r0, c0), txt) => shiftFormula (row - r0, col - c0) txt
                  | NONE => ""
              end
          | (txt, _, _) => decodeText txt

      fun parseCell (masters, (cref, pos, el0)) =
        let
          val t = Xml.getAttr el0 "t"
          val fOpt = Option.map (fn f => formulaText (masters, pos, f))
                                (firstChildNamed (el0, "f"))
          val vOpt = Option.map Xml.textContent (firstChildNamed (el0, "v"))
          val isOpt = if t = SOME "inlineStr" then firstChildNamed (el0, "is") else NONE
          (* openpyxl writes a formula it has no result for with an empty <v> *)
          val noNumber = Option.getOpt (vOpt, "") = ""
                         andalso (t = NONE orelse t = SOME "n")
          fun number () = Num (if noNumber then 0.0 else parseNum (valOf vOpt))
          fun vText () = Str (decodeText (Option.getOpt (vOpt, "")))
          fun baseValue () =
            case t of
                SOME "s" =>
                  (case vOpt of
                       SOME vs => Str (sstLookup (sst, vs))
                     | NONE => Str "")
              | SOME "b" => Bool (vOpt = SOME "1")
              | SOME "str" => vText ()
              | SOME "inlineStr" =>
                  (case isOpt of SOME is => Str (richText is) | NONE => vText ())
              (* `value` has no error or date variant: both read as their text *)
              | SOME "e" => vText ()
              | SOME "d" => vText ()
              | SOME "n" => number ()
              | NONE => number ()
              | SOME other => raise Xlsx ("unsupported cell type: " ^ other)
        in
          (* skip structurally empty cells (no value, no formula) *)
          case fOpt of
              SOME f => SOME (cref, Formula (f, baseValue ()))
            | NONE =>
                if not noNumber andalso (Option.isSome vOpt orelse Option.isSome isOpt)
                then SOME (cref, baseValue ())
                else NONE
        end

      fun go (_, [], acc) = List.rev acc
        | go (masters, c :: cs, acc) =
            go ((case master c of SOME m => m :: masters | NONE => masters), cs,
                case parseCell (masters, c) of SOME x => x :: acc | NONE => acc)
    in
      go ([], cells, [])
    end

  (* ---- package relationships --------------------------------------------- *)

  (* The strict-conformance spelling of `odRelNs`. *)
  val strictRelNs = "http://purl.oclc.org/ooxml/officeDocument/relationships"
  fun isRelNs uri = uri = odRelNs orelse uri = strictRelNs

  (* Split a part name into its directory segments, innermost first, and its
     file name. *)
  fun splitPart name =
    case List.rev (String.tokens (fn c => c = #"/") name) of
        file :: dirs => (dirs, file)
      | [] => ([], "")

  (* Resolve a relationship target against the directory of its source part. *)
  fun resolveTarget (dirs, target) =
    let
      fun step (".", ds) = ds
        | step ("..", ds) = (case ds of _ :: up => up | [] => [])
        | step (seg, ds) = seg :: ds
      val base = if String.isPrefix "/" target then [] else dirs
    in
      String.concatWith "/"
        (List.rev (List.foldl step base (String.tokens (fn c => c = #"/") target)))
    end

  (* Every `<sheet>` of a workbook with its relationship id. The id attribute
     is `id` in the relationships namespace, whatever prefix the file binds. *)
  fun sheetEntries wbRoot =
    let
      fun attrsOf (Xml.Element { attrs, ... }) = attrs
        | attrsOf _ = []
      fun relId (sheetsEl, sheetEl) =
        let
          val scope = attrsOf sheetEl @ attrsOf sheetsEl @ attrsOf wbRoot
          fun isId (k, _) =
            String.isSuffix ":id" k andalso
            (case List.find
                    (fn (a, _) => a = "xmlns:" ^ String.substring (k, 0, String.size k - 3))
                    scope of
                 SOME (_, uri) => isRelNs uri
               | NONE => false)
        in
          case List.find isId (attrsOf sheetEl) of
              SOME (_, rid) => rid
            | NONE => reqAttr (sheetEl, "r:id")
        end
    in
      List.concat
        (List.map
           (fn ss => List.map (fn sh => (reqAttr (sh, "name"), relId (ss, sh)))
                              (childrenNamed (ss, "sheet")))
           (childrenNamed (wbRoot, "sheets")))
    end

  fun fromBytes bytes =
    let
      val arc = Zip.read bytes
      fun findPart name =
        Option.map (fn e => Byte.bytesToString (#contents e)) (Zip.find arc name)
      fun part name =
        case findPart name of
            SOME s => s
          | NONE => raise Xlsx ("missing package part: " ^ name)

      fun relationships s = Xml.byName "Relationship" (parseDoc s)
      (* the target of the first relationship of the given kind *)
      fun targetOfKind (rels, kind) =
        Option.map (fn e => reqAttr (e, "Target"))
          (List.find
             (fn e => case Xml.getAttr e "Type" of
                          SOME ty => ty = odRelNs ^ kind orelse ty = strictRelNs ^ kind
                        | NONE => false)
             rels)

      (* the conventional name, unless a relationship leads to a part *)
      fun locate (dirs, target, usual) =
        case Option.map (fn t => resolveTarget (dirs, t)) target of
            SOME name => if Option.isSome (Zip.find arc name) then name else usual
          | NONE => usual
      val wbName =
        locate ([], Option.mapPartial
                      (fn s => targetOfKind (relationships s, "/officeDocument"))
                      (findPart "_rels/.rels"),
                "xl/workbook.xml")
      val (wbDirs, wbFile) = splitPart wbName
      val relEls =
        relationships (part (resolveTarget (wbDirs, "_rels/" ^ wbFile ^ ".rels")))
      fun targetOf rid =
        case List.find (fn e => Xml.getAttr e "Id" = SOME rid) relEls of
            SOME e => reqAttr (e, "Target")
          | NONE => raise Xlsx ("no relationship with Id " ^ rid)

      val sstName =
        locate (wbDirs, targetOfKind (relEls, "/sharedStrings"), "xl/sharedStrings.xml")
      val sst =
        case findPart sstName of
            NONE => Vector.fromList []
          | SOME s => parseSst s

      fun readSheet (name, rid) =
        { name = name,
          cells = parseWorksheet (sst, part (resolveTarget (wbDirs, targetOf rid))) }
    in
      { sheets = List.map readSheet (sheetEntries (parseDoc (part wbName))) }
    end

  (* ---- accessors --------------------------------------------------------- *)

  fun sheetNames (wb : workbook) = List.map #name (#sheets wb)
  fun cellRefs (sh : sheet) = List.map #1 (#cells sh)
  fun getCell (sh : sheet) cref =
    Option.map #2 (List.find (fn (r, _) => r = cref) (#cells sh))
end
