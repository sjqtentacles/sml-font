(* test_compose.sml -- drawTexts, drawTextInto, drawTextWith (background and
   alpha blending), checked against drawText and sml-raster's blendPixel. *)

structure ComposeTests =
struct
  open Fixtures
  structure H = Harness

  val font = Support.font

  fun opts (x, y, scale, color, background, blend) =
    { x = x, y = y, scale = scale, color = color, background = background, blend = blend }

  (* What blending `color` over every on-pixel of `text`'s first glyph at
     (x, y), scale 1, must give, one Raster.blendPixel per pixel. *)
  fun blendByRaster (img, (x, y), color, ch) =
    let
      val { w, h, bits } = F.glyph font ch
      fun go (i, img) =
        if i >= w * h then img
        else go (i + 1, if Array.sub (bits, i)
                        then Raster.blendPixel img (x + i mod w, y + i div w) color
                        else img)
    in go (0, img) end

  fun pixelStr (img, (x, y)) =
    let val { r, g, b, a } = I.getPixel img (x, y) in
      String.concatWith " " (List.map (Int.toString o Word8.toInt) [r, g, b, a])
    end

  fun run () =
    let
      val () = H.section "drawTexts (one copy for a batch)"
      val base = gradient (40, 20)
      val red = rgba (255, 0, 0, 255)
      val items =
        [ { x = 0, y = 0, scale = 1, color = white, text = "Hi" }
        , { x = 3, y = 2, scale = 2, color = red, text = "A\nB" }       (* overlaps the first *)
        , { x = ~4, y = 15, scale = 1, color = blue, text = "clip" }
        , { x = 500, y = 500, scale = 1, color = white, text = "off" }
        , { x = 30, y = 1, scale = 0, color = rgba (1, 2, 3, 4), text = "" } ]
      val folded = List.foldl (fn ({ x, y, scale, color, text }, img) =>
                     F.drawText img { x = x, y = y, scale = scale, color = color } font text) base items
      val () = H.checkBool "equals folding drawText over the list" (true, sameImage (folded, F.drawTexts base items font))
      (* the same batch against the pixel-by-pixel model in fixtures.sml, which
         does not go through the library's renderer *)
      val modelled = List.foldl (fn ({ x, y, scale, color, text }, img) =>
                       modelDraw img { x = x, y = y, scale = scale, color = color } font text) base items
      val () = H.checkBool "equals the pixel model folded over the list" (true, sameImage (modelled, F.drawTexts base items font))
      val () = H.checkBool "the batch changes the image" (false, sameImage (base, F.drawTexts base items font))
      val () = H.checkBool "proportional font with offsets, against the pixel model"
                 (true, List.all (fn (x, y, sc, s) =>
                    let val at = { x = x, y = y, scale = sc, color = red } in
                      sameImage (modelDraw base at rich s,
                                 F.drawTexts base [{ x = x, y = y, scale = sc, color = red, text = s }] rich)
                    end)
                    [(0, 0, 1, "aga"), (2, 1, 2, "g\233\na"), (~5, ~3, 3, "ag?"), (36, 17, 1, "ga"), (1, 1, 0, "a")])
      val () = H.checkBool "the empty list returns an equal image" (true, sameImage (base, F.drawTexts base [] font))
      val () = H.checkBool "one item equals drawText"
                 (true, sameImage (F.drawText base { x = 1, y = 1, scale = 1, color = white } font "ok",
                                   F.drawTexts base [{ x = 1, y = 1, scale = 1, color = white, text = "ok" }] font))
      val () = H.checkBool "later items draw over earlier ones"
                 (true, pixelStr (F.drawTexts (I.fill (5, 7) black)
                                    [ { x = 0, y = 0, scale = 1, color = white, text = "A" }
                                    , { x = 0, y = 0, scale = 1, color = red, text = "A" } ] font, (1, 0))
                        = "255 0 0 255")
      (* 'H' at (0, 0): row 0 is "#   #", so (0, 0) is ink and (1, 0) is not *)
      val () = H.checkBool "an on-bit is the colour, an off-bit and a far pixel keep their bytes"
                 (true, I.getPixel (F.drawTexts base items font) (0, 0) = white
                        andalso I.getPixel (F.drawTexts base items font) (1, 0) = I.getPixel base (1, 0)
                        andalso I.getPixel (F.drawTexts base items font) (39, 0) = I.getPixel base (39, 0)
                        andalso I.getPixel base (1, 0) <> white)

      val () = H.section "drawTextInto (caller-owned buffer)"
      fun buffer (img : I.image) =
        let val arr = Word8Array.array (Word8Vector.length (#data img), 0w0)
        in Word8Array.copyVec { src = #data img, dst = arr, di = 0 }; arr end
      val buf = buffer base
      val at = { x = 2, y = 3, scale = 2, color = red }
      val () = F.drawTextInto { width = 40, height = 20, data = buf } at font "Ab\n?"
      val () = H.checkBool "writes the bytes drawText would"
                 (true, Word8Array.vector buf = #data (F.drawText base at font "Ab\n?"))
      val () = H.checkBool "writes the bytes the pixel model gives"
                 (true, Word8Array.vector buf = #data (modelDraw base at font "Ab\n?"))
      val () = H.checkBool "... which are not the bytes it started with"
                 (false, Word8Array.vector buf = #data base)
      val () = F.drawTextInto { width = 40, height = 20, data = buf }
                 { x = 0, y = 0, scale = 1, color = white } font "Z"
      val () = H.checkBool "a second call draws on top of the first"
                 (true, Word8Array.vector buf
                        = #data (F.drawText (F.drawText base at font "Ab\n?")
                                   { x = 0, y = 0, scale = 1, color = white } font "Z"))
      fun intoErr (w, h, len) =
        (F.drawTextInto { width = w, height = h, data = Word8Array.array (len, 0w0) }
           { x = 0, y = 0, scale = 1, color = white } font "A"; "no-exn")
        handle F.Font _ => "font" | _ => "other"
      val () = H.checkString "a buffer that is too short raises Font" ("font", intoErr (5, 7, 139))
      val () = H.checkString "a buffer that is too long raises Font" ("font", intoErr (5, 7, 141))
      val () = H.checkString "a negative width raises Font" ("font", intoErr (~1, 7, 0))
      val () = H.checkString "a negative height raises Font" ("font", intoErr (5, ~7, 140))
      val () = H.checkString "negative width and height raise Font" ("font", intoErr (~5, ~7, 140))
      val () = H.checkString "a width * height that overflows raises Font" ("font", intoErr (65536, 65536, 0))
      val () = H.checkString "an exact buffer is accepted" ("no-exn", intoErr (5, 7, 140))
      val () = H.checkString "a 0 x 0 buffer is accepted" ("no-exn", intoErr (0, 0, 0))
      val () = H.checkString "a 0 x 9 buffer is accepted" ("no-exn", intoErr (0, 9, 0))

      val () = H.section "drawTextWith: plain options are drawText"
      val () = H.checkBool "background NONE, blend false"
                 (true, List.all (fn (x, y, sc, s) =>
                    sameImage (F.drawTextWith base (opts (x, y, sc, red, NONE, false)) font s,
                               F.drawText base { x = x, y = y, scale = sc, color = red } font s))
                    [(0, 0, 1, "Hello"), (~3, ~2, 2, "A\nBC"), (35, 14, 3, "xyz"), (0, 0, 1, "")])
      val () = H.checkBool "background NONE, blend false, against the pixel model"
                 (true, List.all (fn (x, y, sc, s, f) =>
                    sameImage (F.drawTextWith base (opts (x, y, sc, red, NONE, false)) f s,
                               modelDraw base { x = x, y = y, scale = sc, color = red } f s))
                    [ (0, 0, 1, "Hello", font), (~3, ~2, 2, "A\nBC", font), (35, 14, 3, "xyz", font)
                    , (1, 2, 2, "ag\na", rich), (~2, 0, 1, "g~g", rich) ])
      (* glyphs with left and right bearings, above and below the baseline *)
      val offs = F.parseBdf ("STARTFONT 2.1\nFONTBOUNDINGBOX 4 5 -1 -2\n"
                             ^ rcd ("a", "97", "DWIDTH 4 0\n", "2 2 1 0", ["C0", "80"])
                             ^ rcd ("g", "103", "DWIDTH 3 0\n", "2 3 0 -2", ["C0", "40", "C0"])
                             ^ rcd ("comma", "44", "DWIDTH 2 0\n", "2 1 -1 -1", ["C0"])
                             ^ rcd ("hat", "94", "DWIDTH 3 0\n", "3 1 2 2", ["A0"]))
      val () = H.checkBool "glyph offsets: every drawing function against the pixel model"
                 (true, List.all (fn (x, y, sc, s) =>
                    let
                      val at = { x = x, y = y, scale = sc, color = red }
                      val want = modelDraw base at offs s
                      val buf = Word8Array.array (Word8Vector.length (#data base), 0w0)
                      val () = Word8Array.copyVec { src = #data base, dst = buf, di = 0 }
                      val () = F.drawTextInto { width = 40, height = 20, data = buf } at offs s
                    in
                      not (sameImage (want, base))
                      andalso sameImage (want, F.drawText base at offs s)
                      andalso sameImage (want, F.drawTextWith base (opts (x, y, sc, red, NONE, false)) offs s)
                      andalso sameImage (want, F.drawTexts base [{ x = x, y = y, scale = sc, color = red, text = s }] offs)
                      andalso sameImage (want, F.drawCodePoints base at offs (List.map Char.ord (String.explode s)))
                      andalso Word8Array.vector buf = #data want
                    end)
                    [(5, 5, 1, "ag,^"), (2, 1, 3, "^,\nga"), (~1, ~2, 2, ",a^g"), (33, 12, 2, "g^\n,")])
      val () = H.checkBool "drawCodePointsWith, plain options, against the pixel model"
                 (true, sameImage (F.drawCodePointsWith base (opts (3, 4, 2, red, NONE, false)) rich [97, 103, 10, 233],
                                   modelDraw base { x = 3, y = 4, scale = 2, color = red } rich "ag\n\233"))
      val half = rgba (255, 0, 0, 128)
      val () = H.checkString "overwrite stores the colour's alpha byte"
                 ("255 0 0 128", pixelStr (F.drawText (I.fill (5, 7) black)
                                             { x = 0, y = 0, scale = 1, color = half } font "A", (1, 0)))
      val () = H.checkString "... and leaves off-pixels alone"
                 ("0 0 0 255", pixelStr (F.drawText (I.fill (5, 7) black)
                                           { x = 0, y = 0, scale = 1, color = half } font "A", (0, 0)))

      val () = H.section "drawTextWith: blend"
      val () = H.checkString "half red over opaque black"
                 ("128 0 0 255", pixelStr (F.drawTextWith (I.fill (5, 7) black)
                                             (opts (0, 0, 1, half, NONE, true)) font "A", (1, 0)))
      val () = H.checkString "half red over opaque white"
                 ("255 127 127 255", pixelStr (F.drawTextWith (I.fill (5, 7) white)
                                                 (opts (0, 0, 1, half, NONE, true)) font "A", (1, 0)))
      val () = H.checkString "half red over fully transparent"
                 ("255 0 0 128", pixelStr (F.drawTextWith (I.fill (5, 7) (rgba (9, 9, 9, 0)))
                                             (opts (0, 0, 1, half, NONE, true)) font "A", (1, 0)))
      val () = H.checkString "half red over half-transparent blue"
                 ("170 0 85 192", pixelStr (F.drawTextWith (I.fill (5, 7) (rgba (0, 0, 255, 128)))
                                              (opts (0, 0, 1, half, NONE, true)) font "A", (1, 0)))
      val () = H.checkBool "an opaque colour blends to the same image as overwriting"
                 (true, sameImage (F.drawTextWith base (opts (1, 1, 2, red, NONE, true)) font "Hey",
                                   F.drawText base { x = 1, y = 1, scale = 2, color = red } font "Hey"))
      val () = H.checkBool "alpha 0 blends to an unchanged image"
                 (true, sameImage (base, F.drawTextWith base (opts (1, 1, 2, rgba (255, 0, 0, 0), NONE, true)) font "Hey"))
      (* every destination alpha 0..255 (17 x 16 = 272 pixels) x several source
         alphas, pixel by pixel against sml-raster *)
      val dst = gradient (17, 16)
      val () = List.app (fn a =>
                 List.app (fn ch =>
                   let val c = rgba (200, 100, 50, a) in
                     H.checkBool ("matches Raster.blendPixel, alpha " ^ Int.toString a ^ ", glyph " ^ str ch)
                       (true, sameImage (blendByRaster (dst, (3, 2), c, ch),
                                         F.drawTextWith dst (opts (3, 2, 1, c, NONE, true)) font (str ch)))
                   end) [#"#", #"8"])
                 [0, 1, 2, 127, 128, 254, 255]
      val wide = gradient (64, 14)
      val () = H.checkBool "scaled blocks blend each pixel exactly once"
                 (true,
                  let
                    val c = rgba (10, 250, 90, 77)
                    val got = F.drawTextWith wide (opts (~12, ~42, 14, c, NONE, true)) font "A"
                    (* row 3 of 'A' is "#####": it covers y 0..13 and x -12..57 *)
                    val want = List.foldl (fn (p, im) => Raster.blendPixel im p c) wide
                                 (List.concat (List.tabulate (14, fn y => List.tabulate (58, fn x => (x, y)))))
                  in sameImage (want, got) end)

      val () = H.section "drawTextWith: background"
      fun bgRows (w, h) (x, y, sc) f s =
        rows3 (F.drawTextWith (I.fill (w, h) black) (opts (x, y, sc, white, SOME blue, false)) f s)
      val () = H.checkStringList "one cell: advance wide, font height tall"
                 ([ "........" , ".b###bb." , ".#bbb#b." , ".#bbb#b." , ".#####b."
                  , ".#bbb#b." , ".#bbb#b." , ".#bbb#b." , "........" ],
                  bgRows (8, 9) (1, 1, 1) font "A")
      val () = H.checkStringList "two cells and a newline"
                 ([ "#bbb#bbbbbbb.." , "#bbb#bbbbbbb.." , "#bbb#bbbbbbb.." , "#####bbbbbbb.."
                  , "#bbb#bbbbbbb.." , "#bbb#bbbbbbb.." , "#bbb#bbbbbbb.."
                  , "bb#bbb........" , "bb#bbb........" , "bb#bbb........" , "bb#bbb........"
                  , "bb#bbb........" , "bbbbbb........" , "bb#bbb........" , ".............." ],
                  bgRows (14, 15) (0, 0, 1) font "H \n!")
      val () = H.checkStringList "cells follow the scale"
                 ([ "bb######bbbb." , "bb######bbbb." , "##bbbbbb##bb." , "##bbbbbb##bb." ],
                  bgRows (13, 4) (0, 0, 2) font "A")
      val () = H.checkStringList "cells are clipped to the image"
                 ([ "b#b." , "##b." , "b#b." ],
                  bgRows (4, 3) (~3, ~2, 1) font "A")
      val () = H.checkStringList "the cell uses each glyph's own advance and the line height"
                 ([ "bbbbbbbbb." , "bbbbbbbbb." , "bbbbb##bb." , "###b#bb#b."
                  , "#b#bb##bb." , "###b####b." , "bbbbbbbbb." , "bbbbbbbbb." , ".........." ],
                  rows3 (F.drawCodePointsWith (I.fill (10, 9) black)
                           (opts (0, 0, 1, white, SOME blue, false)) rich [97, 937]))
      (* A glyph wider than its advance keeps its ink: every cell is filled
         before any glyph is drawn. *)
      val overhang = F.parseBdf ("STARTFONT 2.1\nFONT_ASCENT 1\nFONT_DESCENT 0\n"
                                 ^ rcd ("w", "119", "DWIDTH 2 0\n", "4 1 0 0", ["F0"])
                                 ^ rcd ("x", "120", "DWIDTH 2 0\n", "1 1 0 0", ["80"])
                                 ^ rcd ("n", "110", "DWIDTH -2 0\n", "1 1 0 0", ["80"]))
      val () = H.checkStringList "overhanging ink is not painted over by the next cell"
                 (["####.."], bgRows (6, 1) (0, 0, 1) overhang "wx")
      val () = H.checkStringList "a negative advance has an empty cell"
                 (["..#..."], bgRows (6, 1) (2, 0, 1) overhang "n")
      val () = H.checkBool "no text, no background" (true,
                 sameImage (base, F.drawTextWith base (opts (0, 0, 1, white, SOME blue, false)) font ""))
      val () = H.checkBool "a newline alone has no cell" (true,
                 sameImage (base, F.drawTextWith base (opts (0, 0, 1, white, SOME blue, false)) font "\n\n"))
      val () = H.checkStringList "background at extreme positions does not raise"
                 (List.tabulate (7, fn _ => "....."),
                  bgRows (5, 7) (2147483647, 2147483647, 2147483647) font "AB\nC")
      val () = H.checkStringList "a cell at scale 2^31-1 covers the image"
                 (List.tabulate (7, fn _ => "bbbbb"),
                  bgRows (5, 7) (0, 0, 2147483647) font "A")

      val () = H.section "drawTextWith: background and blend together"
      val veil = rgba (0, 0, 255, 128)
      val both = F.drawTextWith (I.fill (6, 7) black) (opts (0, 0, 1, half, SOME veil, true)) font "A"
      val () = H.checkString "a background-only pixel is blended once" ("0 0 128 255", pixelStr (both, (0, 0)))
      val () = H.checkString "an ink pixel is background, then ink" ("128 0 64 255", pixelStr (both, (1, 0)))
      val () = H.checkBool "equals a cell of Raster.blendPixel calls, then the glyph"
                 (true,
                  let
                    val cell = List.foldl (fn (p, im) => Raster.blendPixel im p veil) dst
                                 (List.concat (List.tabulate (7, fn y => List.tabulate (6, fn x => (3 + x, 2 + y)))))
                  in
                    sameImage (blendByRaster (cell, (3, 2), half, #"A"),
                               F.drawTextWith dst (opts (3, 2, 1, half, SOME veil, true)) font "A")
                  end)
      val () = H.checkBool "drawCodePointsWith agrees with drawTextWith on byte strings"
                 (true, sameImage (F.drawCodePointsWith dst (opts (1, 1, 1, half, SOME veil, true)) font [72, 105, 10, 33],
                                   F.drawTextWith dst (opts (1, 1, 1, half, SOME veil, true)) font "Hi\n!"))
    in
      ()
    end
end
