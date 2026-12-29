(* test_interop.sml -- files laid out the way other writers lay them out are
   read in full, and what we write is what other readers accept: sorted cells,
   exact numbers, and text that is legal XML. *)

structure InteropTests =
struct
  open Support
  structure X = Xlsx

  val odRel =
    "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  val strictRel = "http://purl.oclc.org/ooxml/officeDocument/relationships"
  val pkgRel = "http://schemas.openxmlformats.org/package/2006/relationships"

  fun rel (id, ty, target) =
    "<Relationship Id=\"" ^ id ^ "\" Type=\"" ^ ty ^ "\" Target=\"" ^ target ^ "\"/>"
  fun rels rs =
    "<Relationships xmlns=\"" ^ pkgRel ^ "\">" ^ String.concat rs ^ "</Relationships>"

  val rootRels =
    ("_rels/.rels", rels [rel ("rId1", odRel ^ "/officeDocument", "xl/workbook.xml")])
  val wbXml =
    "<workbook xmlns=\"" ^ Sample.mainNs ^ "\" xmlns:r=\"" ^ odRel ^ "\">"
    ^ "<sheets><sheet name=\"S\" sheetId=\"1\" r:id=\"rId1\"/></sheets></workbook>"
  fun wbRels (sheetTarget, sstTarget) =
    rels [ rel ("rId1", odRel ^ "/worksheet", sheetTarget),
           rel ("rId2", odRel ^ "/sharedStrings", sstTarget) ]
  fun wsXml rows =
    "<worksheet xmlns=\"" ^ Sample.mainNs ^ "\"><sheetData>" ^ rows
    ^ "</sheetData></worksheet>"
  fun sstXml sis = "<sst xmlns=\"" ^ Sample.mainNs ^ "\">" ^ sis ^ "</sst>"

  fun package ps =
    Zip.write { entries = List.map (fn (n, s) => Zip.stored (n, vec s)) ps,
                level = 0 }

  (* A conventional package around the given `<row>`s and `<si>`s. *)
  fun book (rows, sis) =
    package [ rootRels, ("xl/workbook.xml", wbXml),
              ("xl/_rels/workbook.xml.rels",
               wbRels ("worksheets/sheet1.xml", "sharedStrings.xml")),
              ("xl/worksheets/sheet1.xml", wsXml rows),
              ("xl/sharedStrings.xml", sstXml sis) ]

  fun num r =
    let val s = Real.fmt (StringCvt.FIX (SOME 2)) r
    in String.map (fn #"~" => #"-" | c => c) s end
  fun show v =
    case v of
        X.Num r => num r
      | X.Str s => "'" ^ String.toString s ^ "'"
      | X.Bool b => Bool.toString b
      | X.Formula (f, c) => "=" ^ f ^ " -> " ^ show c

  (* Every cell of the first sheet, or the exception that reading raised. *)
  fun dump bytes =
    String.concatWith "; "
      (List.map (fn (r, v) => r ^ " " ^ show v)
                (#cells (hd (#sheets (X.fromBytes (bytes ()))))))
    handle X.Xlsx m => "Xlsx: " ^ m
         | e => "exception " ^ General.exnName e

  fun reads name (rows, expected) =
    Harness.checkString name (expected, dump (fn () => book (rows, "")))

  fun one cells = X.workbook [X.sheet ("S", cells)]
  fun partOf name wb =
    case List.find (fn (n, _) => n = name) (X.parts wb) of
        SOME (_, xml) => xml
      | NONE => "<<missing>>"
  fun rowsOf cells =
    let
      val xml = partOf "xl/worksheets/sheet1.xml" (one cells)
      val (_, b) = Substring.position "<sheetData>" (Substring.full xml)
      val (a, _) = Substring.position "</sheetData>" (Substring.triml 11 b)
    in Substring.string a end
    handle X.Xlsx _ => "Xlsx"
         | e => "exception " ^ General.exnName e
  fun written r =
    let
      val (_, b) = Substring.position "<v>" (Substring.full (rowsOf [("A1", X.Num r)]))
      val (a, _) = Substring.position "</v>" (Substring.triml 3 b)
    in if Substring.isEmpty b then "refused" else Substring.string a end
  fun raisesXlsx name thunk =
    Harness.check name
      ((ignore (thunk ()); false) handle X.Xlsx _ => true | _ => false)

  fun inlineStrings () =
    let
      val _ = Harness.section "reading: inline strings, errors and dates"
      val () = reads "inline string"
        ("<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>hi</t></is></c></row>",
         "A1 'hi'")
      val () = reads "inline rich text without its phonetic run"
        ("<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><r><rPr><b/></rPr><t>a </t></r>"
         ^ "<r><t>b</t></r><rPh sb=\"0\" eb=\"1\"><t>zz</t></rPh></is></c></row>",
         "A1 'a b'")
      val () = reads "empty inline cell is still skipped"
        ("<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"/><c r=\"B1\"><v>1</v></c></row>",
         "B1 1.00")
      val () = reads "error values read as their text"
        ("<row r=\"1\"><c r=\"A1\" t=\"e\"><f>1/0</f><v>#DIV/0!</v></c>"
         ^ "<c r=\"B1\" t=\"e\"><v>#N/A</v></c></row>",
         "A1 =1/0 -> '#DIV/0!'; B1 '#N/A'")
      val () = reads "ISO date reads as its text"
        ("<row r=\"1\"><c r=\"A1\" t=\"d\"><v>2024-01-31</v></c></row>",
         "A1 '2024-01-31'")
      (* openpyxl writes every formula this way *)
      val () = reads "formula with an empty value"
        ("<row r=\"1\"><c r=\"A1\"><f>1+1</f><v></v></c><c r=\"B1\" t=\"n\"><f>A1</f><v/></c></row>",
         "A1 =1+1 -> 0.00; B1 =A1 -> 0.00")
      val () = reads "a number cell with an empty value is skipped"
        ("<row r=\"1\"><c r=\"A1\" t=\"n\"><v/></c><c r=\"B1\"><v></v></c><c r=\"C1\" t=\"str\"><v></v></c></row>",
         "C1 ''")
      val () = reads "a value that is no number is still refused"
        ("<row r=\"1\"><c r=\"A1\"><v>x</v></c></row>", "Xlsx: malformed number: x")
      (* Poly/ML 5.9.2 reads these decimals as half their value *)
      val () = Harness.check "powers of two read exactly"
        (case #cells (hd (#sheets (X.fromBytes (book
                ("<row r=\"1\"><c r=\"A1\"><v>2.220446049250313E-16</v></c>"
                 ^ "<c r=\"B1\"><v>-9223372036854775808</v></c></row>", ""))))) of
             [(_, X.Num a), (_, X.Num b)] =>
               Real.== (a, Math.pow (2.0, ~52.0)) andalso Real.== (b, ~ (Math.pow (2.0, 63.0)))
           | _ => false)
      val () = reads "an undefined cell type is still refused"
        ("<row r=\"1\"><c r=\"A1\" t=\"q\"><v>1</v></c></row>",
         "Xlsx: unsupported cell type: q")
      val () = Harness.checkString "shared string without its phonetic run"
        ("A1 'AB'; B1 'cd'",
         dump (fn () => book
           ("<row r=\"1\"><c r=\"A1\" t=\"s\"><v>0</v></c><c r=\"B1\" t=\"s\"><v>1</v></c></row>",
            "<si><t>AB</t><rPh sb=\"0\" eb=\"2\"><t>xy</t></rPh><phoneticPr fontId=\"1\"/></si>"
            ^ "<si><r><t>c</t></r><r><t>d</t></r></si>")))
    in () end

  (* B2 holds `f` shared over B2:D4; the follower is at `at`. *)
  fun follower (f, at) =
    let
      val s = dump (fn () => book
        ("<row r=\"2\"><c r=\"B2\"><f t=\"shared\" ref=\"B2:D4\" si=\"0\">" ^ f
         ^ "</f><v>4</v></c></row><row r=\"3\"><c r=\"" ^ at
         ^ "\"><f t=\"shared\" si=\"0\"/><v>6</v></c></row>", ""))
      val (_, b) = Substring.position (at ^ " =") (Substring.full s)
      val (a, _) = Substring.position " -> 6.00" (Substring.triml (size at + 2) b)
    in if Substring.isEmpty b then s else Substring.string a end

  fun sharedFormulas () =
    let
      val _ = Harness.section "reading: shared formulas"
      val () = reads "filled-down formula"
        ("<row r=\"2\"><c r=\"B2\"><f t=\"shared\" ref=\"B2:B3\" si=\"0\">A2*2</f><v>4</v></c></row>"
         ^ "<row r=\"3\"><c r=\"B3\"><f t=\"shared\" si=\"0\"/><v>6</v></c></row>",
         "B2 =A2*2 -> 4.00; B3 =A3*2 -> 6.00")
      val () = reads "two groups, one filled right"
        ("<row r=\"1\"><c r=\"A1\"><f t=\"shared\" ref=\"A1:B1\" si=\"0\">Z9</f><v>1</v></c>"
         ^ "<c r=\"B1\"><f t=\"shared\" si=\"0\"/><v>1</v></c>"
         ^ "<c r=\"C1\"><f t=\"shared\" ref=\"C1:D1\" si=\"1\">C5</f><v>1</v></c>"
         ^ "<c r=\"D1\"><f t=\"shared\" si=\"1\"/><v>1</v></c></row>",
         "A1 =Z9 -> 1.00; B1 =AA9 -> 1.00; C1 =C5 -> 1.00; D1 =D5 -> 1.00")
      val () = reads "array formula master keeps its text"
        ("<row r=\"1\"><c r=\"A1\"><f t=\"array\" ref=\"A1:A2\">B1:B2*2</f><v>1</v></c></row>"
         ^ "<row r=\"2\"><c r=\"A2\"><v>2</v></c></row>",
         "A1 =B1:B2*2 -> 1.00; A2 2.00")
      fun shifts name (f, at, expected) =
        Harness.checkString name (expected, follower (f, at))
      val () = shifts "anchored parts stay"
        ("$A2+A$2+$A$2+A2", "C3", "$A3+B$2+$A$2+B3")
      val () = shifts "ranges, whole columns and whole rows"
        ("SUM(A1:B2)+SUM(A:$B)+SUM(1:$2)", "C3", "SUM(B2:C3)+SUM(B:$B)+SUM(2:$2)")
      val () = shifts "function names, literals and numbers stay"
        ("LOG10(A1)&amp;\"A1 \"\"B2\"\" A1\"&amp;1E5+1.5", "B3",
         "LOG10(A2)&\"A1 \"\"B2\"\" A1\"&1E5+1.5")
      val () = shifts "sheet names stay, their references move"
        ("'A1 it''s B2'!A1+Data1!A1+[1]Q1!A1", "B3",
         "'A1 it''s B2'!A2+Data1!A2+[1]Q1!A2")
      val () = shifts "names and table columns stay"
        ("tax_A1+Table1[A1]+ABCD1+XFE1+A1.b+TRUE", "B3",
         "tax_A1+Table1[A1]+ABCD1+XFE1+A1.b+TRUE")
      val () = shifts "column carry" ("Z1+AZ1+ZZ1", "C3", "AA2+BA2+AAA2")
      val () = shifts "a reference pushed off the sheet"
        ("XFD1+A1048576", "C3", "#REF!+#REF!")
      val () = shifts "a reference pushed off the left edge" ("A1+B1", "A3", "#REF!+A2")
    in () end

  fun positions () =
    let
      val _ = Harness.section "reading: cells without a reference"
      val () = reads "first cell of the first row"
        ("<row r=\"1\"><c><v>1</v></c></row>", "A1 1.00")
      val () = reads "rows and cells count on from the previous one"
        ("<row><c><v>1</v></c><c><v>2</v></c></row>"
         ^ "<row r=\"5\"><c r=\"Z5\"><v>3</v></c><c><v>4</v></c></row>"
         ^ "<row><c/><c><v>5</v></c></row>",
         "A1 1.00; B1 2.00; Z5 3.00; AA5 4.00; B6 5.00")
      val () = reads "a row number past the int range is refused"
        ("<row r=\"2147483647\"/><row><c><v>1</v></c></row>",
         "Xlsx: cell row out of range")
    in () end

  fun relationships () =
    let
      val _ = Harness.section "reading: parts are found through relationships"
      val rows = "<row r=\"1\"><c r=\"A1\" t=\"s\"><v>0</v></c></row>"
      val sis = "<si><t>hello</t></si>"
      fun located name ps =
        Harness.checkString name ("A1 'hello'", dump (fn () => package ps))
      val () = located "absolute targets"
        [ rootRels, ("xl/workbook.xml", wbXml),
          ("xl/_rels/workbook.xml.rels",
           wbRels ("/xl/worksheets/sheet1.xml", "/xl/sharedStrings.xml")),
          ("xl/worksheets/sheet1.xml", wsXml rows),
          ("xl/sharedStrings.xml", sstXml sis) ]
      val () = located "other part names, with . and .. segments"
        [ ("_rels/.rels", rels [rel ("x", odRel ^ "/officeDocument", "/book/main.xml")]),
          ("book/main.xml", wbXml),
          ("book/_rels/main.xml.rels", wbRels ("../data/./s.xml", "strings/all.xml")),
          ("data/s.xml", wsXml rows), ("book/strings/all.xml", sstXml sis) ]
      val () = located "workbook at the package root"
        [ ("_rels/.rels", rels [rel ("x", odRel ^ "/officeDocument", "wb.xml")]),
          ("wb.xml", wbXml), ("_rels/wb.xml.rels", wbRels ("s.xml", "t.xml")),
          ("s.xml", wsXml rows), ("t.xml", sstXml sis) ]
      val () = located "relationship namespace bound to another prefix"
        [ rootRels,
          ("xl/workbook.xml",
           "<x:workbook xmlns:x=\"" ^ Sample.mainNs ^ "\"><x:sheets xmlns:rel=\"" ^ odRel
           ^ "\"><x:sheet name=\"S\" sheetId=\"1\" rel:id=\"rId1\"/></x:sheets></x:workbook>"),
          ("xl/_rels/workbook.xml.rels", wbRels ("worksheets/sheet1.xml", "sharedStrings.xml")),
          ("xl/worksheets/sheet1.xml", wsXml rows),
          ("xl/sharedStrings.xml", sstXml sis) ]
      val () = located "strict-conformance relationship types"
        [ ("_rels/.rels", rels [rel ("x", strictRel ^ "/officeDocument", "wb.xml")]),
          ("wb.xml",
           "<workbook xmlns:r=\"" ^ strictRel
           ^ "\"><sheets><sheet name=\"S\" sheetId=\"1\" r:id=\"a\"/></sheets></workbook>"),
          ("_rels/wb.xml.rels",
           rels [ rel ("a", strictRel ^ "/worksheet", "s.xml"),
                  rel ("b", strictRel ^ "/sharedStrings", "t.xml") ]),
          ("s.xml", wsXml rows), ("t.xml", sstXml sis) ]
      val () = located "no package relationships: the usual names"
        [ ("xl/workbook.xml", wbXml),
          ("xl/_rels/workbook.xml.rels",
           rels [rel ("rId1", odRel ^ "/worksheet", "worksheets/sheet1.xml")]),
          ("xl/worksheets/sheet1.xml", wsXml rows),
          ("xl/sharedStrings.xml", sstXml sis) ]
      val () = located "relationships leading nowhere: the usual names"
        [ ("_rels/.rels", rels [rel ("x", odRel ^ "/officeDocument", "xl/Workbook.xml")]),
          ("xl/workbook.xml", wbXml),
          ("xl/_rels/workbook.xml.rels", wbRels ("worksheets/sheet1.xml", "SharedStrings.xml")),
          ("xl/worksheets/sheet1.xml", wsXml rows),
          ("xl/sharedStrings.xml", sstXml sis) ]
      val () = located "parts starting with a byte-order mark"
        [ rootRels, ("xl/workbook.xml", "\239\187\191<?xml version=\"1.0\"?>" ^ wbXml),
          ("xl/_rels/workbook.xml.rels", wbRels ("worksheets/sheet1.xml", "sharedStrings.xml")),
          ("xl/worksheets/sheet1.xml", "\239\187\191" ^ wsXml rows),
          ("xl/sharedStrings.xml", "\239\187\191" ^ sstXml sis) ]
      val () = Harness.checkString "a missing sheet part is still refused"
        ("Xlsx: missing package part: xl/worksheets/none.xml",
         dump (fn () => package
           [ rootRels, ("xl/workbook.xml", wbXml),
             ("xl/_rels/workbook.xml.rels",
              wbRels ("worksheets/none.xml", "sharedStrings.xml")) ]))
    in () end

  fun numbers () =
    let
      val _ = Harness.section "writing: numbers are exact"
      fun writes (r, s) = Harness.checkString ("writes " ^ s) (s, written r)
      val () = List.app writes
        [ (0.0, "0"), (3.0, "3"), (~3.25, "-3.25"), (0.1, "0.1"), (100.0, "100"),
          (0.1 + 0.2, "0.30000000000000004"), (1.0 / 3.0, "0.3333333333333333"),
          (2.0 / 3.0, "0.6666666666666666"), (0.00001, "0.00001"),
          (1E~11, "1E-11"), (~1.5E~11, "-1.5E-11"), (123456789012.5, "123456789012.5"),
          (1E20, "100000000000000000000"), (1E21, "1E+21"), (1E300, "1E+300"),
          (1.7976931348623157E308, "1.7976931348623157E+308") ]
      (* powers of two: the same digits from both compilers *)
      fun power e = Real.fromManExp { man = 1.0, exp = e }
      val () = List.app writes
        [ (power ~52, "2.2204460492503131E-16"), (power ~20, "0.00000095367431640625"),
          (power ~122, "1.88079096131566E-37"), (power 70, "1.1805916207174113E+21"),
          (power 1023, "8.98846567431158E+307"), (power ~1022, "2.2250738585072014E-308") ]
      val tiny = 1E~300 * 5E~24  (* rounds to the smallest positive real, 2^-1074 *)
      val () = writes (tiny * 5.0, "2.5E-323")
      val () = writes (tiny, "5E-324")
      fun exact r =
        case X.getCell (hd (#sheets (X.fromBytes (X.toBytes (one [("A1", X.Num r)]))))) "A1" of
            SOME (X.Num r') => Real.== (r, r')
          | _ => false
      (* reals with full 53-bit mantissas over a wide range of exponents *)
      fun walk (0, _, _) = true
        | walk (n, r, down) =
            exact r andalso exact (~ (1.0 / r))
            andalso walk (n - 1, r * (if down then 0.0137 else 71.9), down)
      val () = Harness.check "large reals read back equal" (walk (100, 1.0 / 7.0, false))
      val () = Harness.check "small reals read back equal" (walk (100, 1.0 / 7.0, true))
      val inf = Real.posInf
      val () = raisesXlsx "NaN is refused" (fn () => X.parts (one [("A1", X.Num (inf - inf))]))
      val () = raisesXlsx "infinity is refused" (fn () => X.parts (one [("A1", X.Num inf)]))
      val () = raisesXlsx "a non-finite cached value is refused"
        (fn () => X.parts (one [("A1", X.Formula ("1/0", X.Num (~inf)))]))
    in () end

  fun ordering () =
    let
      val _ = Harness.section "writing: rows and cells are sorted"
      fun c r = (r, X.Bool true)
      fun xml r = "<c r=\"" ^ r ^ "\" t=\"b\"><v>1</v></c>"
      fun row (n, rs) = "<row r=\"" ^ n ^ "\">" ^ String.concat (List.map xml rs) ^ "</row>"
      val () = Harness.checkString "rows ascending"
        (row ("1", ["A1", "B1"]) ^ row ("2", ["B2"]) ^ row ("10", ["A10"]),
         rowsOf [c "A10", c "B2", c "A1", c "B1"])
      val () = Harness.checkString "columns ascending, Z before AA"
        (row ("1", ["A1", "Z1", "AA1", "BA1"]),
         rowsOf [c "BA1", c "AA1", c "Z1", c "A1"])
      fun refused name cells =
        raisesXlsx name (fn () => X.parts (one (List.map c cells)))
      val () = refused "duplicate reference refused" ["A1", "B1", "A1"]
      val () = refused "duplicate differing in case refused" ["A1", "a1"]
      val () = refused "reference without a column refused" ["1"]
      val () = refused "reference without a row refused" ["A"]
      val () = refused "row zero refused" ["A0"]
      val () = refused "trailing characters refused" ["A1x"]
      val () = refused "huge row refused" ["A99999999999"]
    in () end

  fun textEscapes () =
    let
      val _ = Harness.section "text: characters XML cannot hold"
      fun si s =
        let
          val (_, b) = Substring.position "<si>"
            (Substring.full (partOf "xl/sharedStrings.xml" (one [("A1", X.Str s)])))
        in Substring.string b end
        handle X.Xlsx _ => "Xlsx"
      fun wrap t = "<si><t>" ^ t ^ "</t></si></sst>"
      val () = Harness.checkString "control character"
        (wrap "a_x0001_b", si "a\001b")
      val () = Harness.checkString "carriage return, but not tab or newline"
        (wrap "a_x000D_\n\tb", si "a\r\n\tb")
      val () = Harness.checkString "literal escape text"
        (wrap "_x005F_x0041_ _x41_ _xlfn", si "_x0041_ _x41_ _xlfn")
      val () = Harness.checkString "noncharacter U+FFFF"
        (wrap "_xFFFF_", si "\239\191\191")
      fun back v =
        case X.getCell (hd (#sheets (X.fromBytes (X.toBytes (one [("A1", v)]))))) "A1" of
            SOME v' => show v'
          | NONE => "none"
      fun trip name v = Harness.checkString (name ^ " round-trips") (show v, back v)
      val s = "\000\001\r\n_x0041__x005F_x0041_ \195\169\240\159\152\128_x_"
      val () = trip "shared string" (X.Str s)
      val () = trip "formula and cached string" (X.Formula ("\"" ^ s ^ "\"", X.Str s))
      val () = reads "escapes in an inline string"
        ("<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>a_x000d_b_x005F_x0041__xD83D__xDE00_</t></is></c>"
         ^ "<c r=\"B1\" t=\"inlineStr\"><is><t>_xD83D_x_x00g0_</t></is></c></row>",
         "A1 'a\\rb_x0041_\\240\\159\\152\\128'; B1 '_xD83D_x_x00g0_'")
      val () = raisesXlsx "text that is not UTF-8 is refused"
        (fn () => X.parts (one [("A1", X.Str "caf\233")]))
    in () end

  fun run () =
    ( inlineStrings (); sharedFormulas (); positions (); relationships ()
    ; numbers (); ordering (); textEscapes () )
end
