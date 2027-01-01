(* sml-font demo 2: the parts of the API that are not `drawText`.

   Prints (the same bytes under MLton and Poly/ML):
     - the header, properties and metrics of the built-in Font5x7.font;
     - a small proportional font defined inline, with glyphs above code 255,
       rendered from UTF-8 text with a background behind each cell;
     - what alpha blending does to one pixel. *)

structure MetricsDemo =
struct
  fun line s = print (s ^ "\n")

  fun propText (Font.Str s) = "\"" ^ s ^ "\""
    | propText (Font.Num n) = Int.toString n

  (* An image as text: '#' where the red channel is set, '+' where only the
     blue one is, '.' elsewhere. *)
  fun show (img : Image.image) =
    List.app line
      (List.tabulate (#height img, fn y =>
         "  " ^ String.implode (List.tabulate (#width img, fn x =>
           let val { r, b, ... } = Image.getPixel img (x, y) in
             if r <> 0w0 then #"#" else if b <> 0w0 then #"+" else #"."
           end))))

  fun rgba (r, g, b, a) : Image.rgba8 =
    { r = Word8.fromInt r, g = Word8.fromInt g, b = Word8.fromInt b, a = Word8.fromInt a }

  val black = rgba (0, 0, 0, 255)
  val white = rgba (255, 255, 255, 255)
  val blue = rgba (0, 0, 255, 255)

  (* --- the built-in font --- *)
  val f = Font5x7.font

  val () = line "Font5x7.font"
  val () = line ("  name        " ^ Font.name f)
  val () = line ("  size        " ^ (case Font.size f of
                                         SOME { point, xres, yres } =>
                                           Int.toString point ^ " pt at " ^ Int.toString xres
                                           ^ "x" ^ Int.toString yres ^ " dpi"
                                       | NONE => "-"))
  val () = line ("  glyphs      " ^ Int.toString (Font.numGlyphs f))
  val () = line ("  ascent      " ^ Int.toString (Font.ascent f))
  val () = line ("  descent     " ^ Int.toString (Font.descent f))
  val () = line ("  height      " ^ Int.toString (Font.height f))
  val () = line ("  default     " ^ (case Font.defaultChar f of SOME c => Int.toString c | NONE => "-"))
  val () = List.app (fn (k, v) => line ("  property    " ^ k ^ " = " ^ propText v)) (Font.properties f)
  val missing = List.filter (fn c => not (Font.hasGlyphAt f c)) (List.tabulate (95, fn i => 32 + i))
  val () = line ("  printable ASCII without a glyph: "
                 ^ String.concatWith " " (List.map (str o Char.chr) missing))

  (* --- a proportional font with code points above 255 --- *)
  fun glyph (name, code, advance, bbx, rows) =
    "STARTCHAR " ^ name ^ "\nENCODING " ^ Int.toString code ^ "\nDWIDTH " ^ Int.toString advance
    ^ " 0\nBBX " ^ bbx ^ "\nBITMAP\n" ^ String.concat (List.map (fn r => r ^ "\n") rows) ^ "ENDCHAR\n"

  val tiny = Font.parseBdf
    ("STARTFONT 2.1\nFONT -demo-tiny-medium-r-normal--8-80-75-75-p-40-iso10646-1\n\
     \STARTPROPERTIES 3\nFONT_ASCENT 6\nFONT_DESCENT 2\nFAMILY_NAME \"Tiny \"\"demo\"\"\"\nENDPROPERTIES\n"
     ^ glyph ("a", 97, 4, "3 3 0 0", ["E0", "A0", "E0"])
     ^ glyph ("g", 103, 4, "3 4 0 -2", ["E0", "A0", "E0", "20"])
     ^ glyph ("Omega", 937, 5, "4 4 0 0", ["60", "90", "60", "F0"])
     ^ glyph ("euro", 8364, 5, "4 5 0 0", ["70", "80", "E0", "80", "70"])
     ^ glyph ("replacement", 65533, 4, "3 5 0 0", ["E0", "A0", "A0", "A0", "E0"]))

  val () = line ""
  val () = line "an inline proportional font"
  val () = line ("  family      " ^ (case Font.property tiny "FAMILY_NAME" of
                                         SOME p => propText p | NONE => "-"))
  val () = line ("  code points " ^ String.concatWith " " (List.map Int.toString (Font.codePoints tiny)))
  val () = List.app (fn c =>
             case (Font.glyphName tiny c, Font.glyphMetricsAt tiny c) of
                 (SOME n, SOME { w, h, xoff, yoff, advance }) =>
                   line ("  U+" ^ StringCvt.padLeft #"0" 4 (Int.fmt StringCvt.HEX c) ^ " "
                         ^ StringCvt.padRight #" " 12 n
                         ^ String.concatWith " " (List.map Int.toString [w, h, xoff, yoff])
                         ^ ", advance " ^ Int.toString advance)
               | _ => ())
             (Font.codePoints tiny)

  (* "ag" + Omega + euro + one ill-formed byte, as UTF-8 *)
  val text = "ag\206\169\226\130\172\255"
  val (tw, th) = Font.measureUtf8 tiny text
  val () = line ("  decodeUtf8  " ^ String.concatWith " " (List.map Int.toString (Font.decodeUtf8 text)))
  val () = line ("  measureUtf8 " ^ Int.toString tw ^ " x " ^ Int.toString th)
  val () = line "  drawUtf8 (the baseline is 6 rows down; g hangs below it):"
  val () = show (Font.drawUtf8 (Image.fill (tw + 1, th) black) { x = 0, y = 0, scale = 1, color = white } tiny text)
  val () = line "  drawCodePointsWith, background behind each cell:"
  val () = show (Font.drawCodePointsWith (Image.fill (tw + 3, th + 2) black)
                   { x = 1, y = 1, scale = 1, color = white, background = SOME blue, blend = false }
                   tiny (Font.decodeUtf8 text))

  (* --- blending --- *)
  val half = rgba (255, 0, 0, 128)
  fun pixel (img, p) =
    let val { r, g, b, a } = Image.getPixel img p in
      String.concatWith " " (List.map (Int.toString o Word8.toInt) [r, g, b, a])
    end
  val dst = Image.fill (5, 7) (rgba (0, 0, 255, 255))
  val () = line ""
  val () = line "half-transparent red (255 0 0 128) on opaque blue, pixel (1,0) of 'A'"
  val () = line ("  drawText (overwrite)       " ^ pixel (Font.drawText dst { x = 0, y = 0, scale = 1, color = half } f "A", (1, 0)))
  val () = line ("  drawTextWith, blend = true " ^ pixel (Font.drawTextWith dst
               { x = 0, y = 0, scale = 1, color = half, background = NONE, blend = true } f "A", (1, 0)))

  (* --- drawing in place --- *)
  val buf = Word8Array.array (4 * 12 * 7, 0w0)
  val () = Font.drawTextInto { width = 12, height = 7, data = buf } { x = 0, y = 0, scale = 1, color = white } f "Hi"
  val () = line ""
  val () = line "drawTextInto a 12 x 7 buffer:"
  val () = show { width = 12, height = 7, data = Word8Array.vector buf }
end
