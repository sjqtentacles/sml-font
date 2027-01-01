(* fixtures.sml -- fonts and helpers shared by the newer suites. *)

structure Fixtures =
struct
  structure F = Font
  structure I = Image

  (* Which exception, if any, parsing raises. *)
  fun fontErr src =
    (ignore (F.parseBdf src); "no-exn")
    handle F.Font _ => "font"
         | Overflow  => "overflow"
         | Subscript => "subscript"
         | Empty     => "empty"
         | Size      => "size"
         | _         => "other"

  (* One glyph record. `dw` and `sw` are whole lines or "". *)
  fun rcd (name, enc, extra, bbx, rows) =
    "STARTCHAR " ^ name ^ "\nENCODING " ^ enc ^ "\n" ^ extra ^ "BBX " ^ bbx ^ "\nBITMAP\n"
    ^ String.concat (List.map (fn r => r ^ "\n") rows) ^ "ENDCHAR\n"

  (* A proportional font with a full header: comments, FONT, SIZE, a bounding
     box with offsets, font-level SWIDTH and DWIDTH, a properties block with
     every kind of value, glyphs below and above code 255, and one unencoded
     glyph.  Ascent 6, descent 2. *)
  val richHeader =
    "STARTFONT 2.2\n\
    \COMMENT   first comment\n\
    \FONT -test-rich-medium-r-normal--8-80-75-75-p-40-iso10646-1\n\
    \SIZE 8 75 100\n\
    \FONTBOUNDINGBOX 6 8 -1 -2\n\
    \COMMENT second\n\
    \SWIDTH 500 0\n\
    \DWIDTH 4 0\n\
    \STARTPROPERTIES 10\n\
    \FOUNDRY \"test\"\n\
    \FAMILY_NAME \"Rich \"\"Quoted\"\" Font\"\n\
    \FONT_ASCENT 6\n\
    \FONT_DESCENT 2\n\
    \DEFAULT_CHAR 0\n\
    \WEIGHT -5\n\
    \COPYRIGHT \"unterminated\n\
    \ODD bare words\n\
    \BIG 99999999999\n\
    \EMPTY\n\
    \ENDPROPERTIES\n\
    \CHARS 8\n"

  val richGlyphs =
    rcd (".notdef", "0", "DWIDTH 4 0\n", "3 5 0 0", ["E0", "A0", "A0", "A0", "E0"])
    ^ rcd ("a", "97", "SWIDTH 600 0\nDWIDTH 4 0\n", "3 3 0 0", ["E0", "A0", "E0"])
    ^ rcd ("g", "103", "", "3 4 0 -2", ["E0", "A0", "E0", "20"])
    ^ rcd ("eacute", "233", "DWIDTH 4 0\n", "3 5 0 0", ["20", "40", "E0", "A0", "E0"])
    ^ rcd ("Omega", "937", "DWIDTH 5 0\n", "4 4 0 0", ["60", "90", "60", "F0"])
    ^ rcd ("euro", "8364", "DWIDTH 5 0\n", "4 5 0 0", ["70", "80", "E0", "80", "70"])
    ^ rcd ("smile", "128512", "DWIDTH 6 0\n", "5 3 0 1", ["50", "00", "70"])
    ^ rcd ("alt", "-1 12", "DWIDTH 4 0\n", "1 1 0 0", ["80"])

  val richBdf = richHeader ^ richGlyphs ^ "ENDFONT\n"
  val rich = F.parseBdf richBdf

  fun rgba (r, g, b, a) : I.rgba8 =
    { r = Word8.fromInt r, g = Word8.fromInt g, b = Word8.fromInt b, a = Word8.fromInt a }

  val white = rgba (255, 255, 255, 255)
  val black = rgba (0, 0, 0, 255)
  val blue = rgba (0, 0, 255, 255)

  (* A whole image as rows of '#' (red set, blue set: ink), 'b' (blue only:
     background) and '.' (anything else). *)
  fun rows3 (img : I.image) =
    List.tabulate (#height img, fn y =>
      String.implode (List.tabulate (#width img, fn x =>
        let val { r, b, ... } = I.getPixel img (x, y) in
          if r <> 0w0 andalso b <> 0w0 then #"#"
          else if b <> 0w0 then #"b" else #"."
        end)))

  fun bitsRows ({ w, h, bits } : { w : int, h : int, bits : bool array }) =
    List.tabulate (h, fn r =>
      String.implode (List.tabulate (w, fn c =>
        if Array.sub (bits, r * w + c) then #"#" else #".")))

  fun sameImage (a : I.image, b : I.image) =
    #width a = #width b andalso #height a = #height b andalso #data a = #data b

  (* An image whose pixels all differ, with every alpha from 0 to 255 when it
     has 256 pixels or more. *)
  fun gradient (w, h) : I.image =
    { width = w, height = h
    , data = Word8Vector.tabulate (4 * w * h, fn i =>
        let val p = i div 4 in
          case i mod 4 of
              0 => Word8.fromInt ((p * 37) mod 256)
            | 1 => Word8.fromInt ((p * 101 + 50) mod 256)
            | 2 => Word8.fromInt ((p * 7 + 200) mod 256)
            | _ => Word8.fromInt ((p * 13) mod 256)
        end) }

  (* What drawing `text` must give, worked out here one pixel at a time from
     the public accessors only (glyph, glyphMetrics, ascent, height) and
     Image.setPixel; it shares no code with the library's renderer.  Each
     on-bit is a scale x scale block whose top-left corner is
       (pen x + (xoff + column) * scale,
        line top + (ascent - yoff - h + row) * scale);
     a newline moves the pen back to x and down height * scale; a scale below
     1 draws as 1.  For small coordinates only (plain int arithmetic). *)
  fun modelDraw (img : I.image) { x, y, scale, color } f text =
    let
      val sc = if scale < 1 then 1 else scale
      val iw = #width img and ih = #height img
      fun dot (im, px, py) =
        if px >= 0 andalso px < iw andalso py >= 0 andalso py < ih
        then I.setPixel im (px, py) color else im
      fun block (im, left, top) =
        let
          fun go (k, im) =
            if k >= sc * sc then im
            else go (k + 1, dot (im, left + k mod sc, top + k div sc))
        in go (0, im) end
      fun glyphAt (im, penx, top, ch) =
        let
          val { w, h, bits } = F.glyph f ch
          val { xoff, yoff, ... } : F.metrics = F.glyphMetrics f ch
          fun go (i, im) =
            if i >= w * h then im
            else go (i + 1,
                     if Array.sub (bits, i)
                     then block (im, penx + (xoff + i mod w) * sc,
                                 top + (F.ascent f - yoff - h + i div w) * sc)
                     else im)
        in go (0, im) end
      fun walk ([], _, _, im) = im
        | walk (#"\n" :: rest, _, top, im) = walk (rest, x, top + F.height f * sc, im)
        | walk (ch :: rest, penx, top, im) =
            walk (rest, penx + #advance (F.glyphMetrics f ch) * sc, top, glyphAt (im, penx, top, ch))
    in
      walk (String.explode text, x, y, img)
    end

  fun metricsStr ({ w, h, xoff, yoff, advance } : F.metrics) =
    String.concatWith " " (List.map Int.toString [w, h, xoff, yoff, advance])

  fun metricsOptStr NONE = "none"
    | metricsOptStr (SOME m) = metricsStr m

  fun boxStr ({ w, h, xoff, yoff } : { w : int, h : int, xoff : int, yoff : int }) =
    String.concatWith " " (List.map Int.toString [w, h, xoff, yoff])

  fun intOptStr NONE = "none"
    | intOptStr (SOME n) = Int.toString n

  fun propStr (F.Str s) = "Str[" ^ s ^ "]"
    | propStr (F.Num n) = "Num[" ^ Int.toString n ^ "]"

  fun propOptStr NONE = "none"
    | propOptStr (SOME p) = propStr p

  fun pairStr (a, b) = Int.toString a ^ "," ^ Int.toString b

  fun strOpt NONE = "none"
    | strOpt (SOME s) = "[" ^ s ^ "]"
end
