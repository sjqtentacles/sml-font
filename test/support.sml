(* support.sml -- shared helpers and the vendored BDF font for the suite. *)

structure Support =
struct
  structure F = Font
  structure I = Image

  (* Read an entire file as a string (binary-safe). *)
  fun readFile path =
    let
      val ins = TextIO.openIn path
      val s = TextIO.inputAll ins
    in
      TextIO.closeIn ins; s
    end

  (* The font5x7 BDF vendored under data/ (relative to the repo root, which is
     the working directory for both `make test` and `make test-poly`). *)
  val bdfText = readFile "data/font5x7.bdf"
  val font = F.parseBdf bdfText

  val white : I.rgba8 = { r = 0w255, g = 0w255, b = 0w255, a = 0w255 }
  val black : I.rgba8 = { r = 0w0, g = 0w0, b = 0w0, a = 0w255 }

  fun isWhite ({ r, g, b, ... } : I.rgba8) =
    r = 0w255 andalso g = 0w255 andalso b = 0w255
  fun isBlack ({ r, g, b, ... } : I.rgba8) =
    r = 0w0 andalso g = 0w0 andalso b = 0w0

  (* A one-glyph font ('a', advance 6, 7-pixel ascent) with the given BBX values
     and bitmap rows. *)
  fun oneGlyph (bbx, rows) =
    "STARTFONT 2.1\nFONTBOUNDINGBOX 5 7 0 0\nFONT_ASCENT 7\nFONT_DESCENT 0\n\
    \STARTCHAR a\nENCODING 97\nDWIDTH 6 0\nBBX " ^ bbx ^ "\nBITMAP\n"
    ^ String.concat (List.map (fn r => r ^ "\n") rows) ^ "ENDCHAR\nENDFONT\n"

  (* A whole image as '#' (red channel set) / '.' rows. *)
  fun imageRows (img : I.image) =
    List.tabulate (#height img, fn y =>
      String.implode (List.tabulate (#width img, fn x =>
        if #r (I.getPixel img (x, y)) = 0w0 then #"." else #"#")))

  (* Render `bits` of a glyph as a list of '#'/'.' rows for readable asserts. *)
  fun bitsToRows ({ w, h, bits } : { w : int, h : int, bits : bool array }) =
    List.tabulate (h, fn r =>
      String.implode (List.tabulate (w, fn c =>
        if Array.sub (bits, r * w + c) then #"#" else #".")))
end
