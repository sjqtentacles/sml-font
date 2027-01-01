(* test_more.sml -- behaviour the first suites did not pin down (layout,
   clipping, purity, fallback, CRLF) and wider malformed-input coverage. *)

structure MoreTests =
struct
  open Fixtures
  structure H = Harness

  val font = Support.font
  val oneGlyph = Support.oneGlyph

  fun render (w, h) (x, y, scale) f s =
    Support.imageRows (F.drawText (I.fill (w, h) black)
                         { x = x, y = y, scale = scale, color = white } f s)

  fun run () =
    let
      val () = H.section "layout and clipping, whole images"
      val () = H.checkStringList "two glyphs sit DWIDTH apart"
                 ([ ".###..####." , "#...#.#...#" , "#...#.#...#" , "#####.####."
                  , "#...#.#...#" , "#...#.#...#" , "#...#.####." ],
                  render (11, 7) (0, 0, 1) font "AB")
      val () = H.checkStringList "scale 2, whole image"
                 ([ "..######...." , "..######...." , "##......##.." , "##......##.."
                  , "##......##.." , "##......##.." , "##########.." , "##########.."
                  , "##......##.." , "##......##.." , "##......##.." , "##......##.."
                  , "##......##.." , "##......##.." ],
                  render (12, 14) (0, 0, 2) font "A")
      val () = H.checkStringList "newline, whole image"
                 ([ "#####......." , "..#........." , "..#........." , "..#........."
                  , "..#........." , "..#........." , "#####......."
                  , "#.....#####." , "#.......#..." , "#.......#..." , "#.......#..."
                  , "#.......#..." , "#.......#..." , "#####.#####." ],
                  render (12, 14) (0, 0, 1) font "I\nLI")
      val () = H.checkStringList "scale 0 draws as scale 1"
                 (render (12, 7) (0, 0, 1) font "AB", render (12, 7) (0, 0, 0) font "AB")
      val () = H.checkStringList "a negative scale draws as scale 1"
                 (render (12, 7) (0, 0, 1) font "AB", render (12, 7) (0, 0, ~3) font "AB")
      val () = H.checkStringList "clipped at the right and bottom edges"
                 ([ ".##" , "#.." , "#.." , "###" ], render (3, 4) (0, 0, 1) font "A")
      val () = H.checkStringList "clipped at the left and top edges"
                 ([ "###" , "..#" , "..#" , "..#" ], render (3, 4) (~2, ~3, 1) font "A")
      val () = H.checkStringList "clipped on every side at scale 3"
                 ([ "#.." , "###" ], render (3, 2) (~2, ~8, 3) font "A")
      val () = H.checkStringList "a second glyph half off the right edge"
                 ([ ".###..##" , "#...#.#." , "#...#.#." , "#####.##"
                  , "#...#.#." , "#...#.#." , "#...#.##" ],
                  render (8, 7) (0, 0, 1) font "AB")
      val () = H.checkStringList "a zero-width image" ([ "" , "" ], render (0, 2) (0, 0, 1) font "A")
      val () = H.checkStringList "a zero-height image" ([], render (4, 0) (0, 0, 1) font "A")

      val () = H.section "purity"
      val base = gradient (9, 9)
      val drawn = F.drawText base { x = 1, y = 1, scale = 1, color = white } font "A"
      val () = H.checkBool "drawText changed its copy" (false, sameImage (base, drawn))
      val () = H.checkBool "the drawn image is the pixel model's"
                 (true, sameImage (drawn, modelDraw base { x = 1, y = 1, scale = 1, color = white } font "A"))
      (* 'A' at (1, 1): top row " ### " is x 2..4 of y 1, so (2, 1) is ink and
         (1, 1), an off-bit inside the cell, keeps the input's bytes *)
      val () = H.checkBool "an on-bit is the colour" (true, I.getPixel drawn (2, 1) = white)
      val () = H.checkBool "an off-bit inside the cell keeps the input's pixel"
                 (true, I.getPixel drawn (1, 1) = I.getPixel base (1, 1)
                        andalso I.getPixel base (1, 1) <> white)
      val () = H.checkBool "off-screen text returns an equal image"
                 (true, sameImage (base, F.drawText base { x = 100, y = 100, scale = 1, color = white } font "A"))
      val () = H.checkBool "text above and left of the image returns an equal image"
                 (true, sameImage (base, F.drawText base { x = ~6, y = ~7, scale = 1, color = white } font "A"))
      val () = H.checkBool "the empty string returns an equal image"
                 (true, sameImage (base, F.drawText base { x = 0, y = 0, scale = 1, color = white } font ""))
      val () = H.checkBool "a blank glyph returns an equal image"
                 (true, sameImage (base, F.drawText base { x = 0, y = 0, scale = 1, color = white } font " "))
      val stored = F.drawText (I.fill (5, 7) black) { x = 0, y = 0, scale = 1, color = rgba (1, 2, 3, 4) } font "A"
      val () = H.checkBool "the alpha byte written is the colour's"
                 (true, I.getPixel stored (1, 0) = rgba (1, 2, 3, 4))
      val () = H.checkBool "... and an off-pixel keeps its own" (true, I.getPixel stored (0, 0) = black)
      val g = F.glyph font #"A"
      val () = Array.modify (fn b => not b) (#bits g)
      val () = H.checkStringList "mutating glyph's array leaves the font alone"
                 ([ ".###." , "#...#" , "#...#" , "#####" , "#...#" , "#...#" , "#...#" ],
                  bitsRows (F.glyph font #"A"))

      val () = H.section "fallback order"
      val head = "STARTFONT 2.1\nFONTBOUNDINGBOX 3 2 0 0\n"
      fun one (enc, row) = rcd ("g", enc, "DWIDTH 4 0\n", "3 1 0 0", [row])
      val glyphs = one ("97", "80") ^ one ("63", "40") ^ one ("42", "20")
      fun missing f = (bitsRows (F.glyph f #"z"), F.advance f #"z")
      val () = H.checkBool "DEFAULT_CHAR first"
                 (true, missing (F.parseBdf (head ^ "DEFAULT_CHAR 42\n" ^ glyphs)) = (["..#"], 4))
      val () = H.checkBool "then '?' when DEFAULT_CHAR has no glyph"
                 (true, missing (F.parseBdf (head ^ "DEFAULT_CHAR 200\n" ^ glyphs)) = ([".#."], 4))
      val () = H.checkBool "then '?' when there is no DEFAULT_CHAR"
                 (true, missing (F.parseBdf (head ^ glyphs)) = ([".#."], 4))
      val () = H.checkBool "then a blank bounding-box cell"
                 (true, missing (F.parseBdf (head ^ one ("97", "80"))) = (["...", "..."], 3))
      val () = H.checkBool "a blank cell with no bounding box is empty and advances 1"
                 (true, missing (F.parseBdf ("STARTFONT 2.1\n" ^ one ("97", "80"))) = ([], 1))
      val () = H.checkInt "height comes from FONTBOUNDINGBOX when FONT_ASCENT is absent"
                 (2, F.height (F.parseBdf (head ^ glyphs)))

      val () = H.section "measure: newlines"
      fun pair name (e, a) = H.checkString name (pairStr e, pairStr a)
      val () = pair "a lone newline is two empty lines" ((0, 14), F.measure font "\n")
      val () = pair "a trailing newline adds a line" ((6, 14), F.measure font "A\n")
      val () = pair "a leading newline adds a line" ((6, 14), F.measure font "\nA")
      val () = pair "blank lines count" ((12, 28), F.measure font "AB\n\n\nC")
      val () = pair "a missing character measures as the default glyph" ((6, 7), F.measure font "\127")
      val () = pair "proportional advances add up" ((12, 8), F.measure rich "aga")

      val () = H.section "CRLF input"
      val crlf = F.parseBdf (String.translate (fn #"\n" => "\r\n" | c => str c) Support.bdfText)
      val () = H.checkIntList "the same code points" (F.codePoints font, F.codePoints crlf)
      val () = H.checkBool "the same glyphs and metrics"
                 (true, List.all (fn c => Option.map bitsRows (F.glyphAt font c) = Option.map bitsRows (F.glyphAt crlf c)
                                          andalso F.glyphMetricsAt font c = F.glyphMetricsAt crlf c
                                          andalso F.glyphName font c = F.glyphName crlf c)
                                 (List.tabulate (256, fn c => c)))
      val () = H.checkIntList "the same height, ascent, default"
                 ([7, 7, 63], [F.height crlf, F.ascent crlf, getOpt (F.defaultChar crlf, ~1)])

      val () = H.section "malformed BDF raises Font and nothing else"
      fun rejects (name, src) = H.checkString name ("font", fontErr src)
      fun accepts (name, src) = H.checkString name ("no-exn", fontErr src)
      val h1 = "STARTFONT 2.1\nFONT_ASCENT 7\n"
      val body = "DWIDTH 6 0\nBBX 5 1 0 0\nBITMAP\n70\nENDCHAR\n"
      val okGlyph = "STARTCHAR a\nENCODING 97\n" ^ body
      val () = accepts ("the template parses", h1 ^ okGlyph)
      val () = List.app rejects
        [ ("the empty string", "")
        , ("only blank lines", "\n\n  \n")
        , ("STARTFONT alone", "STARTFONT 2.1\n")
        , ("a header with no glyphs", h1 ^ "CHARS 0\nENDFONT\n")
        , ("glyphs without STARTFONT", "FONT_ASCENT 7\n" ^ okGlyph)
        , ("BBX without values", h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH 6 0\nBBX\nBITMAP\nENDCHAR\n")
        , ("BBX with one value", h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH 6 0\nBBX 5\nBITMAP\nENDCHAR\n")
        , ("BBX that is not numeric", oneGlyph ("five 1 0 0", ["70"]))
        , ("BBX height that is not numeric", oneGlyph ("5 1.0 0 0", ["70"]))
        , ("BBX y offset that is not numeric", oneGlyph ("5 1 0 z", ["70"]))
        , ("BBX width past the cap", oneGlyph ("4097 1 0 0", [String.concat (List.tabulate (1026, fn _ => "0"))]))
        , ("BBX height past the cap", oneGlyph ("1 4097 0 0", []))
        , ("BBX y offset below the cap", oneGlyph ("5 1 0 -4097", ["70"]))
        , ("FONTBOUNDINGBOX without values", "STARTFONT 2.1\nFONTBOUNDINGBOX\n" ^ okGlyph)
        , ("FONTBOUNDINGBOX with one value", "STARTFONT 2.1\nFONTBOUNDINGBOX 5\n" ^ okGlyph)
        , ("FONTBOUNDINGBOX that is not numeric", "STARTFONT 2.1\nFONTBOUNDINGBOX a b 0 0\n" ^ okGlyph)
        , ("FONTBOUNDINGBOX with a negative width", "STARTFONT 2.1\nFONTBOUNDINGBOX -5 7 0 0\n" ^ okGlyph)
        , ("FONTBOUNDINGBOX with a negative height", "STARTFONT 2.1\nFONTBOUNDINGBOX 5 -7 0 0\n" ^ okGlyph)
        , ("FONTBOUNDINGBOX y offset past the cap", "STARTFONT 2.1\nFONTBOUNDINGBOX 5 7 0 5000\n" ^ okGlyph)
        , ("ENCODING that is not numeric", h1 ^ "STARTCHAR a\nENCODING U+0041\n" ^ body)
        , ("ENCODING with a decimal point", h1 ^ "STARTCHAR a\nENCODING 65.0\n" ^ body)
        , ("ENCODING that is only a sign", h1 ^ "STARTCHAR a\nENCODING -\n" ^ body)
        , ("DWIDTH that is not numeric", h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH six 0\nBBX 5 1 0 0\nBITMAP\n70\nENDCHAR\n")
        , ("DWIDTH below the cap", h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH -4097 0\nENDCHAR\n")
        , ("font-level DWIDTH without a value", h1 ^ "DWIDTH\n" ^ okGlyph)
        , ("font-level DWIDTH that is not numeric", h1 ^ "DWIDTH wide\n" ^ okGlyph)
        , ("CHARS without a value", h1 ^ "CHARS\n" ^ okGlyph)
        , ("CHARS that is not numeric", h1 ^ "CHARS one\n" ^ okGlyph)
        , ("CHARS that is negative", h1 ^ "CHARS -1\n" ^ okGlyph)
        , ("FONT_ASCENT that is not numeric", "STARTFONT 2.1\nFONT_ASCENT tall\n" ^ okGlyph)
        , ("FONT_ASCENT past the cap", "STARTFONT 2.1\nFONT_ASCENT 4097\n" ^ okGlyph)
        , ("FONT_DESCENT that is not numeric", h1 ^ "FONT_DESCENT 1.5\n" ^ okGlyph)
        , ("FONT_DESCENT below the cap", h1 ^ "FONT_DESCENT -4097\n" ^ okGlyph)
        , ("DEFAULT_CHAR that is not numeric", h1 ^ "DEFAULT_CHAR ?\n" ^ okGlyph)
        , ("DEFAULT_CHAR past 32 bits", h1 ^ "DEFAULT_CHAR 4294967296\n" ^ okGlyph)
        , ("too many bitmap rows", oneGlyph ("5 1 0 0", ["70", "70"]))
        , ("ENDFONT where ENDCHAR should be",
           h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH 6 0\nBBX 5 1 0 0\nBITMAP\n70\nENDFONT\n")
        , ("the next STARTCHAR where ENDCHAR should be",
           h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH 6 0\nBBX 5 1 0 0\nBITMAP\n70\n" ^ okGlyph)
        , ("text ends inside a glyph header", h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH 6 0\n")
        , ("text ends right after STARTCHAR", h1 ^ "STARTCHAR a")
        , ("a bitmap row with a blank in it", oneGlyph ("9 1 0 0", ["80 80"]))
        , ("a bitmap row of punctuation", oneGlyph ("5 1 0 0", ["--"]))
        , ("an empty bitmap where rows are due", oneGlyph ("5 1 0 0", [])) ]
      val () = List.app accepts
        [ ("a zero-size glyph", oneGlyph ("0 0 0 0", []))
        , ("a zero-width glyph with rows", oneGlyph ("0 2 0 0", ["00", "00"]))
        , ("a glyph at the size cap", oneGlyph ("4096 1 0 0", [String.concat (List.tabulate (1024, fn _ => "F"))]))
        , ("offsets at the cap", oneGlyph ("5 1 -4096 4096", ["70"]))
        , ("an explicit plus sign", oneGlyph ("+5 +1 +0 +0", ["70"]))
        , ("blank lines between bitmap rows", oneGlyph ("5 2 0 0", ["70", "", "70"]))
        , ("tabs between fields", h1 ^ "STARTCHAR a\nENCODING\t97\nDWIDTH\t6\t0\nBBX\t5 1 0 0\nBITMAP\n70\nENDCHAR\n")
        , ("no final newline", h1 ^ "STARTCHAR a\nENCODING 97\nDWIDTH 6 0\nBBX 5 1 0 0\nBITMAP\n70\nENDCHAR")
        , ("unknown keywords are ignored", h1 ^ "METRICSSET 0\nFOO bar\n" ^ okGlyph ^ "ENDFONT\nTRAILER\n")
        , ("junk in SIZE, SWIDTH and properties is tolerated",
           h1 ^ "SIZE x\nSWIDTH y\nSTARTPROPERTIES z\nFOO\n\"\nENDPROPERTIES\nSTARTCHAR a\nENCODING 97\nSWIDTH\n" ^ body) ]

      val () = H.section "every prefix and single-byte change parses or raises Font"
      fun outcomes f =
        let
          fun go (i, bad) = if i > String.size richBdf then bad
                            else go (i + 1, case f i of
                                                "font" => bad
                                              | "no-exn" => bad
                                              | other => (i, other) :: bad)
        in go (0, []) end
      fun report name bad =
        H.checkString name
          ("", String.concatWith " " (List.map (fn (i, e) => Int.toString i ^ ":" ^ e) bad))
      val n = String.size richBdf
      val crlfRich = String.translate (fn #"\n" => "\r\n" | c => str c) richBdf
      val () = report "every prefix" (outcomes (fn i => fontErr (String.substring (richBdf, 0, i))))
      val () = report "every prefix of the CRLF text"
                 (outcomes (fn i => fontErr (String.substring (crlfRich, 0, i))))
      val () = report "every suffix" (outcomes (fn i => fontErr (String.extract (richBdf, i, NONE))))
      val () = report "every single byte removed"
                 (outcomes (fn i => if i >= n then "font"
                                    else fontErr (String.substring (richBdf, 0, i)
                                                  ^ String.extract (richBdf, i + 1, NONE))))
      val () = List.app (fn c =>
                 report ("every single byte replaced by " ^ Char.toString c)
                   (outcomes (fn i => if i >= n then "font"
                                      else fontErr (String.substring (richBdf, 0, i) ^ str c
                                                    ^ String.extract (richBdf, i + 1, NONE)))))
                 [#"\n", #" ", #"-", #"9", #"x", #"\"", #"\000", #"\255"]
      val () = H.checkBool "the whole text parses" (true, fontErr richBdf = "no-exn")
      val () = H.checkBool "a prefix ending inside the last glyph does not"
                 (true, fontErr (String.substring (richBdf, 0, n - 20)) = "font")

      val () = H.section "wide glyphs: leftmost and rightmost bits"
      fun edges w =
        let
          val bytes = (w + 7) div 8
          val last = (w - 1) mod 8                 (* bit index in the last byte *)
          fun pow2 0 = 1 | pow2 k = 2 * pow2 (k - 1)
          fun hex2 v = StringCvt.padLeft #"0" 2 (Int.fmt StringCvt.HEX v)
          val row = String.concat (List.tabulate (bytes, fn i =>
                      hex2 ((if i = 0 then 128 else 0)
                            + (if i = bytes - 1 andalso w > 1 then pow2 (7 - last) else 0))))
          val f = F.parseBdf (oneGlyph (Int.toString w ^ " 1 0 0", [row]))
          val want = String.implode (List.tabulate (w, fn c => if c = 0 orelse c = w - 1 then #"#" else #"."))
        in
          H.checkStringList ("width " ^ Int.toString w ^ ": glyph") ([want], bitsRows (F.glyph f #"a"));
          H.checkStringList ("width " ^ Int.toString w ^ ": drawn")
            (List.tabulate (6, fn _ => String.implode (List.tabulate (w + 1, fn _ => #"."))) @ [want ^ "."],
             render (w + 1, 7) (0, 0, 1) f "a")
        end
      val () = List.app edges [1, 2, 7, 8, 9, 15, 16, 17, 24, 25, 31, 32, 33, 63, 64, 65, 100]
    in
      ()
    end
end
