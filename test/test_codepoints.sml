(* test_codepoints.sml -- glyphs by code point, UTF-8, unencoded glyphs. *)

structure CodePointTests =
struct
  open Fixtures
  structure H = Harness

  val font = Support.font

  fun rowsAt f code =
    case F.glyphAt f code of NONE => ["none"] | SOME g => bitsRows g

  fun run () =
    let
      val () = H.section "code points: lookup"
      val () = H.checkIntList "codePoints ascending"
                 ([0, 97, 103, 233, 937, 8364, 128512], F.codePoints rich)
      val () = H.checkInt "numGlyphs counts the unencoded glyph" (8, F.numGlyphs rich)
      (* the byte range and the higher codes are stored apart: both ends of
         each, and the codes on either side of the join *)
      val edge = F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\n"
                   ^ String.concat (List.map (fn c =>
                       rcd ("c" ^ Int.toString c, Int.toString c, "DWIDTH 1 0\n", "1 1 0 0", ["80"]))
                       [256, 255, 0, 254, 257, 1, 1114111]))
      val () = H.checkIntList "codePoints lists codes 0, 1, 254, 255, 256, 257"
                 ([0, 1, 254, 255, 256, 257, 1114111], F.codePoints edge)
      val () = H.checkIntList "a font whose only glyph is code 255"
                 ([255], F.codePoints (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\n"
                                                   ^ rcd ("y", "255", "DWIDTH 1 0\n", "1 1 0 0", ["80"]))))
      val () = H.checkIntList "a font whose only glyph is code 0"
                 ([0], F.codePoints (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\n"
                                                 ^ rcd ("n", "0", "DWIDTH 1 0\n", "1 1 0 0", ["80"]))))
      val () = H.checkBool "every listed code has a glyph, and 2, 253, 258 do not"
                 (true, List.all (F.hasGlyphAt edge) (F.codePoints edge)
                        andalso not (List.exists (F.hasGlyphAt edge) [2, 253, 258]))
      val () = H.checkInt "numGlyphs equals the length of codePoints here" (7, F.numGlyphs edge)
      val () = H.checkInt "numUnencoded" (1, F.numUnencoded rich)
      val () = H.checkInt "bundled font: 91 code points" (91, List.length (F.codePoints font))
      val () = H.checkInt "bundled font: first code point" (32, List.hd (F.codePoints font))
      val () = H.checkInt "bundled font: no unencoded glyphs" (0, F.numUnencoded font)
      val () = H.checkStringList "glyphAt 937" ([".##.", "#..#", ".##.", "####"], rowsAt rich 937)
      val () = H.checkStringList "glyphAt 8364"
                 ([".###", "#...", "###.", "#...", ".###"], rowsAt rich 8364)
      val () = H.checkStringList "glyphAt 128512" ([".#.#.", ".....", ".###."], rowsAt rich 128512)
      val () = H.checkStringList "glyphAt 233 (a byte-range code)"
                 (["..#", ".#.", "###", "#.#", "###"], rowsAt rich 233)
      val () = H.checkStringList "glyphAt of a missing code" (["none"], rowsAt rich 938)
      val () = H.checkStringList "glyphAt of a negative code" (["none"], rowsAt rich ~1)
      val () = H.checkStringList "glyphAt 12 (the unencoded glyph's second number)" (["none"], rowsAt rich 12)
      val () = H.checkStringList "glyphAt 65 is glyph A"
                 (Support.bitsToRows (F.glyph font #"A"), rowsAt font 65)
      val () = H.checkBool "hasGlyphAt" (true, F.hasGlyphAt rich 8364 andalso not (F.hasGlyphAt rich 8365)
                                               andalso not (F.hasGlyphAt rich ~7))
      val () = H.checkInt "advanceAt 937" (5, F.advanceAt rich 937)
      val () = H.checkInt "advanceAt of a missing code is the default's" (4, F.advanceAt rich 938)
      val () = H.checkInt "advanceAt of a negative code is the default's" (4, F.advanceAt rich ~5)
      val () = H.checkBool "advanceAt agrees with advance on every byte"
                 (true, List.all (fn c => F.advanceAt rich c = F.advance rich (Char.chr c))
                                 (List.tabulate (256, fn c => c)))
      (* the array handed out is a copy *)
      val () = (case F.glyphAt rich 937 of
                    SOME g => Array.modify (fn _ => true) (#bits g)
                  | NONE => ())
      val () = H.checkStringList "mutating glyphAt's array leaves the font alone"
                 ([".##.", "#..#", ".##.", "####"], rowsAt rich 937)

      val () = H.section "code points: repeated and unordered encodings"
      val head = "STARTFONT 2.1\nFONT_ASCENT 2\nFONT_DESCENT 0\n"
      fun one (enc, row) = rcd ("g", enc, "DWIDTH 3 0\n", "2 1 0 0", [row])
      val dup = F.parseBdf (head ^ one ("300", "80") ^ one ("5000", "C0") ^ one ("300", "40")
                            ^ one ("-1", "C0") ^ one ("-1", "C0") ^ one ("65", "80") ^ one ("65", "40"))
      val () = H.checkStringList "a repeated high encoding: the last record wins" ([".#"], rowsAt dup 300)
      val () = H.checkStringList "a repeated low encoding: the last record wins" ([".#"], rowsAt dup 65)
      val () = H.checkIntList "a repeated encoding is listed once" ([65, 300, 5000], F.codePoints dup)
      val () = H.checkInt "numGlyphs: 3 encoded + 2 unencoded" (5, F.numGlyphs dup)
      val () = H.checkInt "numUnencoded 2" (2, F.numUnencoded dup)
      (* 400 glyphs in scrambled order; advance identifies the glyph *)
      val codes = List.tabulate (400, fn k => 256 + (k * 7919) mod 10007)
      fun adv c = c mod 50 + 1
      val many = F.parseBdf (head ^ String.concat (List.map (fn c =>
                   rcd ("g", Int.toString c, "DWIDTH " ^ Int.toString (adv c) ^ " 0\n", "1 1 0 0", ["80"]))
                   codes))
      val listed = F.codePoints many
      fun ascending (a :: (rest as (b :: _))) = a < b andalso ascending rest
        | ascending _ = true
      val () = H.checkInt "400 scrambled encodings are all listed" (400, List.length listed)
      val () = H.checkBool "... in ascending order" (true, ascending listed)
      val () = H.checkBool "... and each finds its own glyph"
                 (true, List.all (fn c => F.hasGlyphAt many c andalso F.advanceAt many c = adv c) codes)
      val () = H.checkBool "... while the codes in between find none"
                 (true, List.all (fn c => List.exists (fn d => d = c) codes orelse not (F.hasGlyphAt many c))
                                 (List.tabulate (300, fn k => 256 + k * 33)))

      val () = H.section "code points: measure and draw"
      fun pair name (e, a) = H.checkString name (pairStr e, pairStr a)
      val () = pair "measureCodePoints []" ((0, 0), F.measureCodePoints rich [])
      val () = pair "measureCodePoints [a, Omega]" ((9, 8), F.measureCodePoints rich [97, 937])
      val () = pair "measureCodePoints over two lines" ((12, 16), F.measureCodePoints rich [937, 10, 97, 97, 97])
      val () = pair "measureCodePoints with a trailing newline" ((4, 16), F.measureCodePoints rich [97, 10])
      val () = pair "measureCodePoints [newline]" ((0, 16), F.measureCodePoints rich [10])
      val () = pair "measureCodePoints of a missing code" ((4, 8), F.measureCodePoints rich [~3])
      val () = H.checkBool "measureCodePoints agrees with measure on byte strings"
                 (true, List.all (fn s => F.measureCodePoints font (List.map Char.ord (String.explode s))
                                          = F.measure font s)
                                 ["", "A", "Hello", "A\nBC", "\n", "A\n", "\n\n", "ab\n\ncd\n"])
      fun draw (w, h) codes =
        rows3 (F.drawCodePoints (I.fill (w, h) black) { x = 0, y = 0, scale = 1, color = white } rich codes)
      val () = H.checkStringList "drawCodePoints [a, Omega]"
                 ([ "........." , "........." , ".....##.." , "###.#..#."
                  , "#.#..##.." , "###.####." , "........." , "........." ],
                  draw (9, 8) [97, 937])
      val () = H.checkStringList "drawCodePoints: descender, raised glyph, newline"
                 ([ ".........." , ".........." , ".....#.#.." , ".........."
                  , "###..###.." , "#.#......." , "###......." , "..#......."
                  , ".........." , ".###......" , "#........." , "###......."
                  , "#........." , ".###......" , ".........." , ".........." ],
                  draw (10, 16) [103, 128512, 10, 8364])
      val () = H.checkStringList "drawCodePoints: a missing code draws .notdef"
                 ([ "...." , "###." , "#.#." , "#.#." , "#.#." , "###." , "...." , "...." ],
                  draw (4, 8) [4242])
      val () = H.checkBool "drawCodePoints agrees with drawText on byte strings"
                 (true, List.all (fn s =>
                    sameImage (F.drawCodePoints (gradient (40, 20)) { x = 1, y = 2, scale = 2, color = blue }
                                 font (List.map Char.ord (String.explode s)),
                               F.drawText (gradient (40, 20)) { x = 1, y = 2, scale = 2, color = blue } font s))
                    ["", "Hi", "A\nB", "\127?\255"])

      val () = H.section "UTF-8 decoding (Unicode Standard, table 3-7)"
      fun dec name (expected, s) = H.checkIntList name (expected, F.decodeUtf8 s)
      val fffd = 65533
      val () = dec "empty" ([], "")
      val () = dec "ASCII" ([65, 0, 127], "A\000\127")
      val () = dec "U+0080, first 2-byte" ([128], "\194\128")
      val () = dec "U+00E9" ([233], "\195\169")
      val () = dec "U+07FF, last 2-byte" ([2047], "\223\191")
      val () = dec "U+0800, first 3-byte" ([2048], "\224\160\128")
      val () = dec "U+20AC" ([8364], "\226\130\172")
      val () = dec "U+D7FF, below the surrogates" ([55295], "\237\159\191")
      val () = dec "U+E000, above the surrogates" ([57344], "\238\128\128")
      val () = dec "U+FFFF, last 3-byte" ([65535], "\239\191\191")
      val () = dec "U+10000, first 4-byte" ([65536], "\240\144\128\128")
      val () = dec "U+1F600" ([128512], "\240\159\152\128")
      val () = dec "U+10FFFF, the last code point" ([1114111], "\244\143\191\191")
      val () = dec "mixed text" ([97, 937, 8364, 128512, 98], "a\206\169\226\130\172\240\159\152\128b")
      val () = dec "overlong 2-byte (C0 80)" ([fffd, fffd], "\192\128")
      val () = dec "overlong 3-byte (E0 80 80)" ([fffd, fffd, fffd], "\224\128\128")
      val () = dec "surrogate (ED A0 80)" ([fffd, fffd, fffd], "\237\160\128")
      val () = dec "above U+10FFFF (F4 90 80 80)" ([fffd, fffd, fffd, fffd], "\244\144\128\128")
      val () = dec "lead bytes F5..FF" ([fffd, fffd, fffd], "\245\254\255")
      val () = dec "stray continuation byte" ([fffd, 65], "\128A")
      val () = dec "truncated at the end (E2 82)" ([fffd], "\226\130")
      val () = dec "truncated before ASCII (E2 82 41)" ([fffd, 65], "\226\130A")
      val () = dec "truncated 4-byte at the end (F0 9F 98)" ([fffd], "\240\159\152")
      (* The worked examples of section 3.9, "U+FFFD Substitution of Maximal
         Subparts" (tables 3-8 to 3-11 in Unicode 15). *)
      val () = dec "3.9: non-shortest forms (C0 AF E0 80 BF F0 81 82 41)"
                 ([fffd, fffd, fffd, fffd, fffd, fffd, fffd, fffd, 65],
                  "\192\175\224\128\191\240\129\130A")
      val () = dec "3.9: ill-formed surrogates (ED A0 80 ED BF BF ED AF 41)"
                 ([fffd, fffd, fffd, fffd, fffd, fffd, fffd, fffd, 65],
                  "\237\160\128\237\191\191\237\175A")
      val () = dec "3.9: other ill-formed (F4 91 92 93 FF 41 80 BF 42)"
                 ([fffd, fffd, fffd, fffd, fffd, 65, fffd, fffd, 66],
                  "\244\145\146\147\255A\128\191B")
      val () = dec "3.9: truncated sequences (E1 80 E2 F0 91 92 F1 BF 41)"
                 ([fffd, fffd, fffd, fffd, 65], "\225\128\226\240\145\146\241\191A")
      val () = dec "3.9: 61 F1 80 80 E1 80 C2 62 80 63 80 BF 64"
                 ([97, fffd, fffd, fffd, 98, fffd, 99, fffd, fffd, 100],
                  "a\241\128\128\225\128\194b\128c\128\191d")
      (* every 1- and 2-byte string decodes, and to at most one code per byte *)
      val allBytes = List.tabulate (256, Char.chr)
      val () = H.checkBool "every two-byte string decodes to 1 or 2 code points in range"
                 (true, List.all (fn a => List.all (fn b =>
                    let val out = F.decodeUtf8 (String.implode [a, b])
                        val n = List.length out
                    in (n = 1 orelse n = 2)
                       andalso List.all (fn c => c >= 0 andalso c <= 1114111
                                                 andalso (c < 55296 orelse c > 57343)) out
                    end) allBytes) allBytes)
      val () = H.checkBool "two-byte strings: exactly C2..DF + 80..BF decode to one real code point"
                 (true, List.all (fn a => List.all (fn b =>
                    let val one = (case F.decodeUtf8 (String.implode [a, b]) of
                                       [c] => c <> fffd
                                     | _ => false)
                        val x = Char.ord a and y = Char.ord b
                    in one = (x >= 194 andalso x <= 223 andalso y >= 128 andalso y <= 191) end)
                    allBytes) allBytes)

      val () = H.section "UTF-8 drawing"
      val at = { x = 0, y = 0, scale = 1, color = white }
      val () = pair "measureUtf8 a + Omega" ((9, 8), F.measureUtf8 rich "a\206\169")
      val () = pair "measureUtf8 \"\"" ((0, 0), F.measureUtf8 rich "")
      val () = H.checkBool "drawUtf8 = drawCodePoints of the decoded text"
                 (true, sameImage (F.drawUtf8 (I.fill (24, 16) black) at rich "a\206\169\n\226\130\172\240\159\152\128",
                                   F.drawCodePoints (I.fill (24, 16) black) at rich [97, 937, 10, 8364, 128512]))
      val () = H.checkBool "an ill-formed byte draws the default glyph"
                 (true, sameImage (F.drawUtf8 (I.fill (12, 8) black) at rich "a\255a",
                                   F.drawCodePoints (I.fill (12, 8) black) at rich [97, 0, 97]))
      val () = H.checkBool "drawUtf8 of ASCII text is drawText"
                 (true, sameImage (F.drawUtf8 (I.fill (40, 8) black) at font "Hello!",
                                   F.drawText (I.fill (40, 8) black) at font "Hello!"))
      (* a font that has U+FFFD uses it for ill-formed input *)
      val withRepl = F.parseBdf (head ^ one ("65533", "C0") ^ one ("63", "80"))
      val () = H.checkStringList "ill-formed input draws U+FFFD when the font has it"
                 ([ "......" , "##.#.." ],
                  rows3 (F.drawUtf8 (I.fill (6, 2) black) at withRepl "\128?"))
    in
      ()
    end
end
