(* test_props.sml -- FONT / SIZE / COMMENT, the properties block, glyph names
   and scalable widths, and the built-in Font5x7 module. *)

structure PropsTests =
struct
  open Fixtures
  structure H = Harness

  val font = Support.font

  fun propsStr f = List.map (fn (k, v) => k ^ "=" ^ propStr v) (F.properties f)

  fun sizeStr NONE = "none"
    | sizeStr (SOME { point, xres, yres }) =
        String.concatWith " " (List.map Int.toString [point, xres, yres])

  fun swStr NONE = "none"
    | swStr (SOME p) = pairStr p

  fun run () =
    let
      val () = H.section "header: FONT, SIZE, COMMENT"
      val () = H.checkString "name" ("-test-rich-medium-r-normal--8-80-75-75-p-40-iso10646-1", F.name rich)
      val () = H.checkString "size" ("8 75 100", sizeStr (F.size rich))
      val () = H.checkStringList "comments in file order" (["first comment", "second"], F.comments rich)
      val () = H.checkString "bundled font: name"
                 ("-sjqtentacles-font5x7-medium-r-normal--7-70-75-75-c-50-iso10646-1", F.name font)
      val () = H.checkString "bundled font: size" ("7 75 75", sizeStr (F.size font))
      val () = H.checkStringList "bundled font: no comments" ([], F.comments font)
      val glyph1 = rcd ("a", "97", "DWIDTH 3 0\n", "2 1 0 0", ["C0"])
      val plain = F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\n" ^ glyph1)
      val () = H.checkString "no FONT line: name is empty" ("", F.name plain)
      val () = H.checkString "no SIZE line" ("none", sizeStr (F.size plain))
      fun withHeader lines = F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\n" ^ lines ^ glyph1)
      val () = H.checkString "FONT name keeps inner spaces, drops outer ones"
                 ("My  Font 12", F.name (withHeader "FONT   My  Font 12  \n"))
      val () = H.checkString "FONT with nothing after it" ("", F.name (withHeader "FONT\n"))
      val () = H.checkString "SIZE with two numbers reads as none" ("none", sizeStr (F.size (withHeader "SIZE 8 75\n")))
      val () = H.checkString "SIZE that is not numeric reads as none" ("none", sizeStr (F.size (withHeader "SIZE big 75 75\n")))
      val () = H.checkString "SIZE with extra fields (BDF 2.3 bits per pixel)"
                 ("12 100 100", sizeStr (F.size (withHeader "SIZE 12 100 100 1\n")))
      val () = H.checkStringList "an empty COMMENT is kept"
                 (["", "x"], F.comments (withHeader "COMMENT\nCOMMENT x\n"))
      val () = H.checkStringList "COMMENT text may look like a keyword"
                 (["STARTCHAR no", "FONT_ASCENT 99"],
                  F.comments (withHeader "COMMENT STARTCHAR no\nCOMMENT FONT_ASCENT 99\n"))
      val () = H.checkInt "... and does not act as one" (1, F.ascent (withHeader "COMMENT FONT_ASCENT 99\n"))

      val () = H.section "properties"
      val () = H.checkStringList "every property, in file order"
                 ([ "FOUNDRY=Str[test]"
                  , "FAMILY_NAME=Str[Rich \"Quoted\" Font]"
                  , "FONT_ASCENT=Num[6]"
                  , "FONT_DESCENT=Num[2]"
                  , "DEFAULT_CHAR=Num[0]"
                  , "WEIGHT=Num[~5]"
                  , "COPYRIGHT=Str[unterminated]"
                  , "ODD=Str[bare words]"
                  , "BIG=Str[99999999999]"
                  , "EMPTY=Str[]" ],
                  propsStr rich)
      val () = H.checkString "property: a string" ("Str[test]", propOptStr (F.property rich "FOUNDRY"))
      val () = H.checkString "property: an integer" ("Num[~5]", propOptStr (F.property rich "WEIGHT"))
      val () = H.checkString "property: absent" ("none", propOptStr (F.property rich "SLANT"))
      val () = H.checkString "property: names are case-sensitive" ("none", propOptStr (F.property rich "foundry"))
      val () = H.checkBool "prop values compare with =" (true, F.property rich "WEIGHT" = SOME (F.Num ~5))
      val () = H.checkStringList "bundled font: properties"
                 ([ "FONT_ASCENT=Num[7]", "FONT_DESCENT=Num[0]", "DEFAULT_CHAR=Num[63]"
                  , "PIXEL_SIZE=Num[7]", "POINT_SIZE=Num[70]" ],
                  propsStr font)
      val () = H.checkStringList "no properties block" ([], propsStr plain)
      fun block lines = withHeader ("STARTPROPERTIES 1\n" ^ lines ^ "ENDPROPERTIES\n")
      fun value line = propOptStr (F.property (block (line ^ "\n")) "P")
      val () = H.checkString "empty quoted string" ("Str[]", value "P \"\"")
      val () = H.checkString "a quoted string that is only a quote" ("Str[\"]", value "P \"\"\"\"")
      val () = H.checkString "text after the closing quote is dropped" ("Str[a]", value "P \"a\" trailing")
      val () = H.checkString "blanks inside quotes are kept" ("Str[ a  b ]", value "P \" a  b \"")
      val () = H.checkString "a quoted number is a string" ("Str[12]", value "P \"12\"")
      val () = H.checkString "a signed integer" ("Num[12]", value "P +12")
      val () = H.checkString "the largest 32-bit integer" ("Num[2147483647]", value "P 2147483647")
      val () = H.checkString "the smallest 32-bit integer" ("Num[~2147483648]", value "P -2147483648")
      val () = H.checkString "an integer past 32 bits is kept as text" ("Str[2147483648]", value "P 2147483648")
      val () = H.checkString "leading blanks and tabs around the value" ("Num[7]", value "  P \t 7  ")
      val () = H.checkString "a repeated name: the last value" ("Num[2]", propOptStr
                 (F.property (block "P 1\nQ 5\nP 2\n") "P"))
      val () = H.checkStringList "a repeated name: both are listed" (["P=Num[1]", "Q=Num[5]", "P=Num[2]"],
                 propsStr (block "P 1\nQ 5\nP 2\n"))
      val () = H.checkStringList "a COMMENT inside the block is a comment, not a property"
                 (["P=Num[1]"], propsStr (block "COMMENT inside\nP 1\n"))
      val () = H.checkStringList "... and is listed by comments" (["inside"], F.comments (block "COMMENT inside\nP 1\n"))
      val () = H.checkStringList "blank lines in the block are skipped"
                 (["P=Num[1]"], propsStr (block "\n   \nP 1\n"))
      (* keywords outside the block keep working but are not properties *)
      val () = H.checkStringList "FONT_ASCENT outside the block is not a property" ([], propsStr plain)
      val () = H.checkInt "... but still sets the ascent" (1, F.ascent plain)
      val () = H.checkInt "FONT_ASCENT inside the block sets the ascent"
                 (5, F.ascent (F.parseBdf ("STARTFONT 2.1\nSTARTPROPERTIES 2\nFONT_ASCENT 5\nFONT_DESCENT 1\n\
                                           \ENDPROPERTIES\n" ^ glyph1)))
      val () = H.checkString "FONT inside the block is a property, not the name"
                 ("", F.name (block "FONT \"x\"\n"))
      (* BDF 2.2: SIZE is a global header keyword; a line inside
         STARTPROPERTIES..ENDPROPERTIES is a property of that name and nothing
         else, so it must not set or replace the font's size. *)
      val () = H.checkString "SIZE inside the block is a property, not the size"
                 ("none", sizeStr (F.size (block "SIZE 9 80 90\n")))
      val () = H.checkStringList "... and is listed as a property"
                 (["SIZE=Str[9 80 90]"], propsStr (block "SIZE 9 80 90\n"))
      val () = H.checkString "SIZE in the block does not replace the header's SIZE before it"
                 ("8 75 100", sizeStr (F.size (withHeader
                    "SIZE 8 75 100\nSTARTPROPERTIES 1\nSIZE 9 80 90\nENDPROPERTIES\n")))
      val () = H.checkString "a header SIZE after the block is still read"
                 ("8 75 100", sizeStr (F.size (withHeader
                    "STARTPROPERTIES 1\nSIZE 9 80 90\nENDPROPERTIES\nSIZE 8 75 100\n")))
      val () = H.checkString "SIZE in a block with no ENDPROPERTIES is still not the size"
                 ("none", sizeStr (F.size (F.parseBdf
                    ("STARTFONT 2.1\nFONT_ASCENT 1\nSTARTPROPERTIES 1\nSIZE 9 80 90\n" ^ glyph1))))
      val () = H.checkString "a block with no ENDPROPERTIES ends at the first glyph"
                 ("P=Num[1]", String.concatWith ";" (propsStr
                    (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\nSTARTPROPERTIES 1\nP 1\n" ^ glyph1 ^ "AFTER 2\n"))))
      val crlf = String.translate (fn #"\n" => "\r\n" | c => str c) richBdf
      val () = H.checkStringList "CRLF input: the same properties" (propsStr rich, propsStr (F.parseBdf crlf))
      val () = H.checkString "CRLF input: the same name" (F.name rich, F.name (F.parseBdf crlf))
      val () = H.checkStringList "CRLF input: the same comments" (F.comments rich, F.comments (F.parseBdf crlf))

      val () = H.section "glyph names and scalable widths"
      val () = H.checkString "glyphName 937" ("[Omega]", strOpt (F.glyphName rich 937))
      val () = H.checkString "glyphName 0" ("[.notdef]", strOpt (F.glyphName rich 0))
      val () = H.checkString "glyphName of a missing code" ("none", strOpt (F.glyphName rich 98))
      val () = H.checkString "bundled font: glyphName 32" ("[space]", strOpt (F.glyphName font 32))
      val () = H.checkString "bundled font: glyphName 65" ("[char65]", strOpt (F.glyphName font 65))
      val () = H.checkString "a name with blanks in it" ("[two  words]", strOpt (F.glyphName
                 (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\nSTARTCHAR  two  words \nENCODING 97\n\
                              \DWIDTH 3 0\nBBX 2 1 0 0\nBITMAP\nC0\nENDCHAR\n")) 97))
      val () = H.checkString "STARTCHAR with no name" ("[]", strOpt (F.glyphName
                 (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\nSTARTCHAR\nENCODING 97\n\
                              \DWIDTH 3 0\nBBX 2 1 0 0\nBITMAP\nC0\nENDCHAR\n")) 97))
      val () = H.checkString "scalableWidthAt: the glyph's own SWIDTH" ("600,0", swStr (F.scalableWidthAt rich 97))
      val () = H.checkString "scalableWidthAt: the font-level SWIDTH" ("500,0", swStr (F.scalableWidthAt rich 103))
      val () = H.checkString "scalableWidthAt of a missing code" ("none", swStr (F.scalableWidthAt rich 98))
      val () = H.checkString "bundled font: scalableWidthAt 65" ("480,0", swStr (F.scalableWidthAt font 65))
      val () = H.checkString "no SWIDTH anywhere" ("none", swStr (F.scalableWidthAt plain 97))
      val () = H.checkString "an unreadable SWIDTH reads as none" ("none", swStr (F.scalableWidthAt
                 (F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\n"
                              ^ rcd ("a", "97", "SWIDTH wide 0\nDWIDTH 3 0\n", "2 1 0 0", ["C0"]))) 97))

      val () = H.section "built-in Font5x7"
      val () = H.checkBool "Font5x7.bdf is data/font5x7.bdf byte for byte" (true, Font5x7.bdf = Support.bdfText)
      val () = H.checkInt "Font5x7.bdf length" (String.size Support.bdfText, String.size Font5x7.bdf)
      val () = H.checkInt "Font5x7.font: numGlyphs" (91, F.numGlyphs Font5x7.font)
      val () = H.checkIntList "Font5x7.font: the same code points" (F.codePoints font, F.codePoints Font5x7.font)
      val () = H.checkBool "Font5x7.font: the same glyphs"
                 (true, List.all (fn c => Option.map bitsRows (F.glyphAt font c)
                                          = Option.map bitsRows (F.glyphAt Font5x7.font c))
                                 (List.tabulate (256, fn c => c)))
      val at = { x = 2, y = 3, scale = 2, color = white }
      val () = H.checkBool "Font5x7.font draws as the parsed file does"
                 (true, sameImage (F.drawText (I.fill (80, 40) black) at Font5x7.font "Hello,\nworld! 0123",
                                   F.drawText (I.fill (80, 40) black) at font "Hello,\nworld! 0123"))
    in
      ()
    end
end
