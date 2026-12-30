(* test_parse.sml -- BDF parsing: glyph counts, dimensions, metrics. *)

structure ParseTests =
struct
  open Support
  structure H = Harness

  fun run () =
    let
      val () = H.section "BDF parse / metadata"

      val () = H.checkInt "font defines 91 glyphs" (91, F.numGlyphs font)
      val () = H.checkInt "font height is 7" (7, F.height font)
      val () = H.checkInt "advance of 'A' is 6" (6, F.advance font #"A")
      val () = H.checkInt "advance of ' ' is 6" (6, F.advance font #" ")

      val gA = F.glyph font #"A"
      val () = H.checkInt "glyph 'A' width is 5" (5, #w gA)
      val () = H.checkInt "glyph 'A' height is 7" (7, #h gA)
      val () = H.checkInt "glyph 'A' bits length is 35" (35, Array.length (#bits gA))

      (* Missing glyph (DEL, 0x7f) falls back to DEFAULT_CHAR '?'. *)
      val gDel = F.glyph font (Char.chr 127)
      val gQ = F.glyph font #"?"
      val () = H.checkStringList "missing glyph falls back to '?'"
                 (bitsToRows gQ, bitsToRows gDel)

      val () = H.checkRaises "parseBdf rejects junk"
                 (fn () => F.parseBdf "not a bdf file at all")

      val () = H.section "oversized integer fields (cross-compiler bounded parse)"
      (* A BDF integer field past the fixed 32-bit range must raise `Font` (the
         documented failure), never a raw `Overflow`. MLton's default `int` is
         32-bit and `Int.fromString` raises `Overflow` past 2^31, while
         Poly/ML's 63-bit `int` silently accepts it -- so an unbounded parse
         both crashes MLton and diverges across compilers. `toInt` must reject
         out-of-range digits as `Font`. Real BDF metrics are all small. *)
      (* Minimal valid single-glyph BDF with the encoding / bounding-box fields
         substituted, so one field at a time can be pushed out of range. *)
      fun bdf (encoding, fbbx) =
        "STARTFONT 2.1\n\
        \FONTBOUNDINGBOX " ^ fbbx ^ "\n\
        \FONT_ASCENT 7\nFONT_DESCENT 0\nDEFAULT_CHAR 63\n\
        \STARTCHAR A\n\
        \ENCODING " ^ encoding ^ "\n\
        \DWIDTH 6 0\nBBX 5 7 0 0\n\
        \BITMAP\n00\n00\n00\n00\n00\n00\n00\nENDCHAR\nENDFONT\n"
      fun fontErr src =
        (ignore (F.parseBdf src); "no-exn")
        handle F.Font _ => "font"
             | Overflow  => "overflow"
             | _         => "other"
      (* sanity: the template with all-in-range fields parses cleanly *)
      val () = H.checkString "in-range template parses"
                 ("no-exn", fontErr (bdf ("65", "5 7 0 0")))
      val () = H.checkString "ENCODING 2147483648 -> Font, not Overflow"
                 ("font", fontErr (bdf ("2147483648", "5 7 0 0")))
      val () = H.checkString "ENCODING 999999999999 -> Font, not Overflow"
                 ("font", fontErr (bdf ("999999999999", "5 7 0 0")))
      val () = H.checkString "FONTBOUNDINGBOX 999999999999 -> Font, not Overflow"
                 ("font", fontErr (bdf ("65", "999999999999 7 0 0")))
      val () = H.checkString "ENCODING -2147483649 -> Font, not Overflow"
                 ("font", fontErr (bdf ("-2147483649", "5 7 0 0")))

      val () = H.section "malformed BDF raises Font"
      fun rejects (name, src) = H.checkString name ("font", fontErr src)
      fun accepts (name, src) = H.checkString name ("no-exn", fontErr src)
      val () = List.app rejects
        [ ("signed bitmap row", oneGlyph ("5 1 0 0", ["-1"]))
        , ("0x bitmap row", oneGlyph ("5 1 0 0", ["0x70"]))
        , ("non-hex digit in a bitmap row", oneGlyph ("5 1 0 0", ["7g"]))
        , ("short bitmap row", oneGlyph ("9 1 0 0", ["80"]))
        , ("too few bitmap rows", oneGlyph ("5 2 0 0", ["70"]))
        , ("negative BBX width", oneGlyph ("-1 5 0 0", ["00", "00", "00", "00", "00"]))
        , ("negative BBX height", oneGlyph ("5 -1 0 0", []))
        , ("trailing garbage after a number", oneGlyph ("5x 1 0 0", ["70"]))
        , ("BBX with one offset", oneGlyph ("5 1 0", ["70"]))
        , ("BBX offset out of range", oneGlyph ("5 1 4097 0", ["70"])) ]
      val head = "STARTFONT 2.1\nFONT_ASCENT 7\n"
      val body = "DWIDTH 6 0\nBBX 5 1 0 0\nBITMAP\n70\nENDCHAR\n"
      val () = List.app rejects
        [ ("ENCODING without a value", "STARTFONT 2.1\nSTARTCHAR a\nENCODING\n")
        , ("DWIDTH without a value", head ^ "STARTCHAR a\nENCODING 97\nDWIDTH\n")
        , ("FONT_ASCENT without a value", "STARTFONT 2.1\nFONT_ASCENT\n" ^ "STARTCHAR a\n" ^ body)
        , ("FONT_DESCENT without a value", head ^ "FONT_DESCENT\nSTARTCHAR a\n" ^ body)
        , ("DEFAULT_CHAR without a value", head ^ "DEFAULT_CHAR\nSTARTCHAR a\n" ^ body)
        , ("text ends at BITMAP", "STARTFONT 2.1\nSTARTCHAR a\nBITMAP")
        , ("text ends after the last bitmap row",
           head ^ "STARTCHAR a\nDWIDTH 6 0\nBBX 5 1 0 0\nBITMAP\n70")
        , ("STARTCHAR before ENDCHAR", head ^ "STARTCHAR a\nENCODING 97\nSTARTCHAR b\n" ^ body)
        , ("CHARS above the record count", head ^ "CHARS 2\nSTARTCHAR a\n" ^ body)
        , ("CHARS below the record count",
           head ^ "CHARS 1\nSTARTCHAR a\n" ^ body ^ "STARTCHAR b\n" ^ body)
        , ("no DWIDTH anywhere", head ^ "STARTCHAR a\nBBX 5 1 0 0\nBITMAP\n70\nENDCHAR\n")
        , ("bounding box whose area overflows",
           "STARTFONT 2.1\nFONTBOUNDINGBOX 46341 46341 0 0\nSTARTCHAR a\n" ^ body)
        , ("ascent + descent overflows",
           "STARTFONT 2.1\nFONT_ASCENT 2147483647\nFONT_DESCENT 1\nSTARTCHAR a\n" ^ body)
        , ("advance out of range", head ^ "STARTCHAR a\nDWIDTH 4097 0\nENDCHAR\n") ]
      val () = accepts ("CHARS equal to the record count", head ^ "CHARS 1\nSTARTCHAR a\n" ^ body)
      val () = accepts ("largest advance", head ^ "STARTCHAR a\nDWIDTH 4096 0\nENDCHAR\n")
      val () = H.checkInt "font-level DWIDTH is the default"
                 (9, F.advance (F.parseBdf (head ^ "DWIDTH 9 0\nSTARTCHAR a\nENCODING 97\n\
                                                  \BBX 5 1 0 0\nBITMAP\n70\nENDCHAR\n")) #"a")
      fun rcd e = "STARTCHAR g\nENCODING " ^ e ^ "\n" ^ body
      val () = H.checkInt "numGlyphs counts a repeated encoding once"
                 (4, F.numGlyphs (F.parseBdf (head ^ String.concat
                        (List.map rcd ["97", "97", "300", "1324", "300", "98"]))))
      val () = H.checkInt "numGlyphs counts each unencoded glyph"
                 (2, F.numGlyphs (F.parseBdf (head ^ rcd "-1" ^ rcd "-1")))
    in
      ()
    end
end
