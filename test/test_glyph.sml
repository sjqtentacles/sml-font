(* test_glyph.sml -- exact glyph bitmaps for known characters. *)

structure GlyphTests =
struct
  open Support
  structure H = Harness

  fun run () =
    let
      val () = H.section "glyph bitmaps"

      val () = H.checkStringList "glyph 'A' bitmap"
                 ([ ".###." , "#...#" , "#...#" , "#####"
                  , "#...#" , "#...#" , "#...#" ],
                  bitsToRows (F.glyph font #"A"))

      val () = H.checkStringList "glyph 'H' bitmap"
                 ([ "#...#" , "#...#" , "#...#" , "#####"
                  , "#...#" , "#...#" , "#...#" ],
                  bitsToRows (F.glyph font #"H"))

      val () = H.checkStringList "glyph '0' bitmap"
                 ([ ".###." , "#...#" , "#..##" , ".#.#."
                  , "##..#" , "#...#" , ".###." ],
                  bitsToRows (F.glyph font #"0"))

      val () = H.checkStringList "glyph ' ' bitmap is blank"
                 ([ "....." , "....." , "....." , "....."
                  , "....." , "....." , "....." ],
                  bitsToRows (F.glyph font #" "))

      val () = H.checkStringList "glyph '!' bitmap"
                 ([ "..#.." , "..#.." , "..#.." , "..#.."
                  , "..#.." , "....." , "..#.." ],
                  bitsToRows (F.glyph font #"!"))

      val () = H.section "bitmap row decoding"
      fun rowOf (bbx, row) = bitsToRows (F.glyph (F.parseBdf (oneGlyph (bbx, [row]))) #"a")
      fun blankRow n = String.implode (List.tabulate (n, fn _ => #"."))
      val () = H.checkStringList "width 24" (["#" ^ blankRow 22 ^ "#"], rowOf ("24 1 0 0", "800001"))
      val () = H.checkStringList "width 25, blank" ([blankRow 25], rowOf ("25 1 0 0", "00000000"))
      val () = H.checkStringList "width 32" (["#" ^ blankRow 30 ^ "#"], rowOf ("32 1 0 0", "80000001"))
      val () = H.checkStringList "width 64"
                 (["#" ^ blankRow 62 ^ "#"], rowOf ("64 1 0 0", "8000000000000001"))
      val () = H.checkStringList "lower-case digits" (["#.#.##.#"], rowOf ("8 1 0 0", "ad"))
      val () = H.checkStringList "surplus digits ignored" ([".###."], rowOf ("5 1 0 0", "7000"))
    in
      ()
    end
end
