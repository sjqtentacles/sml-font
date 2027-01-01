(* test_metrics.sml -- ascent / descent / bounding box / per-glyph metrics. *)

structure MetricsTests =
struct
  open Fixtures
  structure H = Harness

  val font = Support.font

  fun run () =
    let
      val () = H.section "metrics: bundled font"
      val () = H.checkInt "ascent" (7, F.ascent font)
      val () = H.checkInt "descent" (0, F.descent font)
      val () = H.checkString "boundingBox" ("5 7 0 0", boxStr (F.boundingBox font))
      val () = H.checkString "defaultChar" ("63", intOptStr (F.defaultChar font))
      val () = H.checkBool "hasGlyph A" (true, F.hasGlyph font #"A")
      val () = H.checkBool "hasGlyph space" (true, F.hasGlyph font #" ")
      val () = H.checkBool "hasGlyph DEL" (false, F.hasGlyph font (Char.chr 127))
      val () = H.checkBool "hasGlyph byte 255" (false, F.hasGlyph font (Char.chr 255))
      val () = H.checkString "glyphMetrics A" ("5 7 0 0 6", metricsStr (F.glyphMetrics font #"A"))
      val () = H.checkString "glyphMetrics of a missing char is the default glyph's"
                 (metricsStr (F.glyphMetrics font #"?"),
                  metricsStr (F.glyphMetrics font (Char.chr 127)))
      val () = H.checkBool "hasGlyph agrees with codePoints for every byte"
                 (true,
                  List.filter (fn c => F.hasGlyph font (Char.chr c)) (List.tabulate (256, fn c => c))
                  = F.codePoints font)

      val () = H.section "metrics: proportional font"
      val () = H.checkInt "ascent" (6, F.ascent rich)
      val () = H.checkInt "descent" (2, F.descent rich)
      val () = H.checkInt "height = ascent + descent" (8, F.height rich)
      val () = H.checkString "boundingBox keeps its offsets" ("6 8 ~1 ~2", boxStr (F.boundingBox rich))
      val () = H.checkString "defaultChar" ("0", intOptStr (F.defaultChar rich))
      val () = H.checkString "glyphMetrics a" ("3 3 0 0 4", metricsStr (F.glyphMetrics rich #"a"))
      val () = H.checkString "glyphMetrics g (descender, font-level DWIDTH)"
                 ("3 4 0 ~2 4", metricsStr (F.glyphMetrics rich #"g"))
      val () = H.checkString "glyphMetrics of a missing char is .notdef's"
                 ("3 5 0 0 4", metricsStr (F.glyphMetrics rich #"z"))
      val () = H.checkString "glyphMetricsAt 128512" ("5 3 0 1 6", metricsOptStr (F.glyphMetricsAt rich 128512))
      val () = H.checkString "glyphMetricsAt of a missing code" ("none", metricsOptStr (F.glyphMetricsAt rich 122))

      val () = H.section "metrics: fonts with partial headers"
      val body = "DWIDTH 6 0\nBBX 5 1 0 0\nBITMAP\n70\nENDCHAR\n"
      val glyphs = rcd ("a", "97", "DWIDTH 3 0\n", "2 2 0 0", ["C0", "C0"])
                   ^ rcd ("g", "103", "DWIDTH 3 0\n", "2 3 0 -1", ["C0", "C0", "40"])
                   ^ rcd ("comma", "44", "DWIDTH 2 0\n", "2 1 -1 -1", ["C0"])
      val bboxOnly = F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 3 4 -1 -1\n" ^ glyphs)
      val () = H.checkIntList "bounding box only: ascent, descent, height"
                 ([3, 1, 4], [F.ascent bboxOnly, F.descent bboxOnly, F.height bboxOnly])
      val () = H.checkString "bounding box only: defaultChar" ("none", intOptStr (F.defaultChar bboxOnly))
      val ascentOnly = F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 3\nFONT_DESCENT 1\n" ^ glyphs)
      val () = H.checkIntList "FONT_ASCENT only: ascent, descent, height"
                 ([3, 1, 4], [F.ascent ascentOnly, F.descent ascentOnly, F.height ascentOnly])
      val () = H.checkString "no FONTBOUNDINGBOX: union of the glyph boxes"
                 ("3 3 ~1 ~1", boxStr (F.boundingBox ascentOnly))
      val bare = F.parseBdf ("STARTFONT 2.1\nSTARTCHAR a\nENCODING 97\n" ^ body)
      val () = H.checkIntList "no metrics at all: ascent is the tallest glyph top"
                 ([1, 0, 0], [F.ascent bare, F.descent bare, F.height bare])
      val () = H.checkString "no metrics at all: boundingBox" ("5 1 0 0", boxStr (F.boundingBox bare))
      val both = F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 9 9 0 -3\nFONT_ASCENT 5\nFONT_DESCENT 2\n" ^ glyphs)
      val () = H.checkIntList "FONT_ASCENT wins over the bounding box"
                 ([5, 2, 7], [F.ascent both, F.descent both, F.height both])
      val () = H.checkString "declared box is reported as declared" ("9 9 0 ~3", boxStr (F.boundingBox both))
      val twoArg = F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 4 6\n" ^ glyphs)
      val () = H.checkString "FONTBOUNDINGBOX without offsets" ("4 6 0 0", boxStr (F.boundingBox twoArg))
      val () = H.checkIntList "FONTBOUNDINGBOX without offsets: ascent, descent"
                 ([6, 0], [F.ascent twoArg, F.descent twoArg])
      (* where ascent + descent = height stops holding (font.sig, `descent`) *)
      val tall = rcd ("t", "116", "DWIDTH 3 0\n", "3 3 0 0", ["E0", "E0", "E0"])
      fun adh f = [F.ascent f, F.descent f, F.height f]
      val () = H.checkIntList "a FONTBOUNDINGBOX of height 0 counts as absent: ascent 3, descent 0, height 0"
                 ([3, 0, 0], adh (F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 5 0 0 0\n" ^ tall)))
      val () = H.checkIntList "a negative FONT_ASCENT counts as absent, and FONT_DESCENT with it"
                 ([3, 0, 0], adh (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT -1\nFONT_DESCENT 3\n" ^ tall)))
      val () = H.checkIntList "a negative FONT_ASCENT falls back to the bounding box"
                 ([5, 1, 6], adh (F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 3 6 0 -1\nFONT_ASCENT -1\nFONT_DESCENT 3\n" ^ tall)))
      val () = H.checkIntList "FONT_ASCENT 0 is a declared ascent"
                 ([0, 2, 2], adh (F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 3 6 0 -1\nFONT_ASCENT 0\nFONT_DESCENT 2\n" ^ tall)))
      val () = H.checkBool "the sum is the height for a usable FONT_ASCENT or a box of positive height"
                 (true, List.all (fn f => F.ascent f + F.descent f = F.height f)
                          [font, rich, bboxOnly, ascentOnly, both, twoArg])
      (* the x offset was never validated; it must not start rejecting fonts *)
      val () = H.checkString "unreadable bounding-box x offset still parses"
                 ("no-exn", fontErr ("STARTFONT 2.1\nFONTBOUNDINGBOX 4 6 junk -1\n" ^ glyphs))
      val () = H.checkString "unreadable bounding-box x offset reads as 0"
                 ("4 6 0 ~1", boxStr (F.boundingBox
                    (F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 4 6 junk -1\n" ^ glyphs))))
      val missingDefault = F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 3\nDEFAULT_CHAR 200\n" ^ glyphs)
      val () = H.checkString "DEFAULT_CHAR without a glyph is still reported"
                 ("200", intOptStr (F.defaultChar missingDefault))
      val () = H.checkBool "... and that code has no glyph" (false, F.hasGlyphAt missingDefault 200)
      val () = H.checkString "negative DEFAULT_CHAR reads as none"
                 ("none", intOptStr (F.defaultChar
                    (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 3\nDEFAULT_CHAR -1\n" ^ glyphs))))
    in
      ()
    end
end
