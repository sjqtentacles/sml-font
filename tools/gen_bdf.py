#!/usr/bin/env python3
"""Generate data/font5x7.bdf and src/font5x7.sml from a 5x7 bitmap glyph table.

The glyph designs are the long-standing 5x7 bitmap font used by the
sjqtentacles text demos (sml-tui/sml-diff/sml-markdown examples/render.sml),
here productionised into a standard BDF file so sml-font can parse it like any
other bitmap font.  Each glyph is 5 columns wide, 7 rows tall, advance 6.

Origin and licence: the GLYPHS table below is this repository's own data.  It
was first published here, in this file and in data/font5x7.bdf, in the
repository's first commit, and is covered by the repository's MIT licence (see
LICENSE: "Copyright (c) 2026 sml-font contributors").  The same statement is
written into the header of the generated src/font5x7.sml, because other
repositories copy that file without LICENSE or this generator.

src/font5x7.sml holds the same BDF text, byte for byte, as an SML string
(structure Font5x7), so a program can use the font without reading a file.

Run from the repo root:  python3 tools/gen_bdf.py
"""

# (char, 7 rows of 5 columns; '#' is an on-pixel)
GLYPHS = [
    (" ", ["     ", "     ", "     ", "     ", "     ", "     ", "     "]),
    ("A", [" ### ", "#   #", "#   #", "#####", "#   #", "#   #", "#   #"]),
    ("B", ["#### ", "#   #", "#   #", "#### ", "#   #", "#   #", "#### "]),
    ("C", [" ### ", "#   #", "#    ", "#    ", "#    ", "#   #", " ### "]),
    ("D", ["#### ", "#   #", "#   #", "#   #", "#   #", "#   #", "#### "]),
    ("E", ["#####", "#    ", "#    ", "#### ", "#    ", "#    ", "#####"]),
    ("F", ["#####", "#    ", "#    ", "#### ", "#    ", "#    ", "#    "]),
    ("G", [" ### ", "#   #", "#    ", "# ###", "#   #", "#   #", " ### "]),
    ("H", ["#   #", "#   #", "#   #", "#####", "#   #", "#   #", "#   #"]),
    ("I", ["#####", "  #  ", "  #  ", "  #  ", "  #  ", "  #  ", "#####"]),
    ("J", ["  ###", "   # ", "   # ", "   # ", "   # ", "#  # ", " ##  "]),
    ("K", ["#   #", "#  # ", "# #  ", "##   ", "# #  ", "#  # ", "#   #"]),
    ("L", ["#    ", "#    ", "#    ", "#    ", "#    ", "#    ", "#####"]),
    ("M", ["#   #", "## ##", "# # #", "#   #", "#   #", "#   #", "#   #"]),
    ("N", ["#   #", "##  #", "# # #", "#  ##", "#   #", "#   #", "#   #"]),
    ("O", [" ### ", "#   #", "#   #", "#   #", "#   #", "#   #", " ### "]),
    ("P", ["#### ", "#   #", "#   #", "#### ", "#    ", "#    ", "#    "]),
    ("Q", [" ### ", "#   #", "#   #", "#   #", "# # #", "#  # ", " ## #"]),
    ("R", ["#### ", "#   #", "#   #", "#### ", "# #  ", "#  # ", "#   #"]),
    ("S", [" ####", "#    ", "#    ", " ### ", "    #", "    #", "#### "]),
    ("T", ["#####", "  #  ", "  #  ", "  #  ", "  #  ", "  #  ", "  #  "]),
    ("U", ["#   #", "#   #", "#   #", "#   #", "#   #", "#   #", " ### "]),
    ("V", ["#   #", "#   #", "#   #", "#   #", "#   #", " # # ", "  #  "]),
    ("W", ["#   #", "#   #", "#   #", "# # #", "# # #", "## ##", "#   #"]),
    ("X", ["#   #", "#   #", " # # ", "  #  ", " # # ", "#   #", "#   #"]),
    ("Y", ["#   #", "#   #", " # # ", "  #  ", "  #  ", "  #  ", "  #  "]),
    ("Z", ["#####", "    #", "   # ", "  #  ", " #   ", "#    ", "#####"]),
    ("a", ["     ", "     ", " ### ", "    #", " ####", "#   #", " ####"]),
    ("b", ["#    ", "#    ", "#### ", "#   #", "#   #", "#   #", "#### "]),
    ("c", ["     ", "     ", " ####", "#    ", "#    ", "#    ", " ####"]),
    ("d", ["    #", "    #", " ####", "#   #", "#   #", "#   #", " ####"]),
    ("e", ["     ", "     ", " ### ", "#   #", "#####", "#    ", " ####"]),
    ("f", ["  ## ", " #  #", " #   ", "###  ", " #   ", " #   ", " #   "]),
    ("g", ["     ", " ####", "#   #", "#   #", " ####", "    #", " ### "]),
    ("h", ["#    ", "#    ", "#### ", "#   #", "#   #", "#   #", "#   #"]),
    ("i", ["  #  ", "     ", " ##  ", "  #  ", "  #  ", "  #  ", " ### "]),
    ("j", ["   # ", "     ", "  ## ", "   # ", "   # ", "#  # ", " ##  "]),
    ("k", ["#    ", "#    ", "#  # ", "# #  ", "##   ", "# #  ", "#  # "]),
    ("l", [" ##  ", "  #  ", "  #  ", "  #  ", "  #  ", "  #  ", " ### "]),
    ("m", ["     ", "     ", "## # ", "# # #", "# # #", "#   #", "#   #"]),
    ("n", ["     ", "     ", "#### ", "#   #", "#   #", "#   #", "#   #"]),
    ("o", ["     ", "     ", " ### ", "#   #", "#   #", "#   #", " ### "]),
    ("p", ["     ", "#### ", "#   #", "#   #", "#### ", "#    ", "#    "]),
    ("q", ["     ", " ####", "#   #", "#   #", " ####", "    #", "    #"]),
    ("r", ["     ", "     ", "# ## ", "##  #", "#    ", "#    ", "#    "]),
    ("s", ["     ", "     ", " ####", "#    ", " ### ", "    #", "#### "]),
    ("t", [" #   ", " #   ", "###  ", " #   ", " #   ", " #  #", "  ## "]),
    ("u", ["     ", "     ", "#   #", "#   #", "#   #", "#  ##", " ## #"]),
    ("v", ["     ", "     ", "#   #", "#   #", "#   #", " # # ", "  #  "]),
    ("w", ["     ", "     ", "#   #", "#   #", "# # #", "# # #", " # # "]),
    ("x", ["     ", "     ", "#   #", " # # ", "  #  ", " # # ", "#   #"]),
    ("y", ["     ", "#   #", "#   #", "#   #", " ####", "    #", " ### "]),
    ("z", ["     ", "     ", "#####", "   # ", "  #  ", " #   ", "#####"]),
    ("0", [" ### ", "#   #", "#  ##", " # # ", "##  #", "#   #", " ### "]),
    ("1", ["  #  ", " ##  ", "  #  ", "  #  ", "  #  ", "  #  ", " ### "]),
    ("2", [" ### ", "#   #", "    #", "   # ", "  #  ", " #   ", "#####"]),
    ("3", ["#####", "   # ", "  #  ", "   # ", "    #", "#   #", " ### "]),
    ("4", ["   # ", "  ## ", " # # ", "#  # ", "#####", "   # ", "   # "]),
    ("5", ["#####", "#    ", "#### ", "    #", "    #", "#   #", " ### "]),
    ("6", ["  ## ", " #   ", "#    ", "#### ", "#   #", "#   #", " ### "]),
    ("7", ["#####", "    #", "   # ", "  #  ", " #   ", " #   ", " #   "]),
    ("8", [" ### ", "#   #", "#   #", " ### ", "#   #", "#   #", " ### "]),
    ("9", [" ### ", "#   #", "#   #", " ####", "    #", "   # ", " ##  "]),
    (".", ["     ", "     ", "     ", "     ", "     ", " ##  ", " ##  "]),
    (",", ["     ", "     ", "     ", "     ", " ##  ", "  #  ", " #   "]),
    (":", ["     ", " ##  ", " ##  ", "     ", " ##  ", " ##  ", "     "]),
    (";", ["     ", " ##  ", " ##  ", "     ", " ##  ", "  #  ", " #   "]),
    ("!", ["  #  ", "  #  ", "  #  ", "  #  ", "  #  ", "     ", "  #  "]),
    ("?", [" ### ", "#   #", "    #", "   # ", "  #  ", "     ", "  #  "]),
    ("-", ["     ", "     ", "     ", "#####", "     ", "     ", "     "]),
    ("+", ["     ", "  #  ", "  #  ", "#####", "  #  ", "  #  ", "     "]),
    ("=", ["     ", "     ", "#####", "     ", "#####", "     ", "     "]),
    ("*", ["     ", "#   #", " # # ", "#####", " # # ", "#   #", "     "]),
    ("/", ["    #", "    #", "   # ", "  #  ", " #   ", "#    ", "#    "]),
    ("\\", ["#    ", "#    ", " #   ", "  #  ", "   # ", "    #", "    #"]),
    ("_", ["     ", "     ", "     ", "     ", "     ", "     ", "#####"]),
    ("|", ["  #  ", "  #  ", "  #  ", "  #  ", "  #  ", "  #  ", "  #  "]),
    ("(", ["   # ", "  #  ", " #   ", " #   ", " #   ", "  #  ", "   # "]),
    (")", [" #   ", "  #  ", "   # ", "   # ", "   # ", "  #  ", " #   "]),
    ("[", [" ### ", " #   ", " #   ", " #   ", " #   ", " #   ", " ### "]),
    ("]", [" ### ", "   # ", "   # ", "   # ", "   # ", "   # ", " ### "]),
    ("{", ["   ##", "  #  ", "  #  ", " #   ", "  #  ", "  #  ", "   ##"]),
    ("}", ["##   ", "  #  ", "  #  ", "   # ", "  #  ", "  #  ", "##   "]),
    ("<", ["   # ", "  #  ", " #   ", "#    ", " #   ", "  #  ", "   # "]),
    (">", [" #   ", "  #  ", "   # ", "    #", "   # ", "  #  ", " #   "]),
    ("#", [" # # ", "#####", " # # ", "#####", " # # ", "     ", "     "]),
    ('"', [" # # ", " # # ", " # # ", "     ", "     ", "     ", "     "]),
    ("'", ["  #  ", "  #  ", "  #  ", "     ", "     ", "     ", "     "]),
    ("@", [" ### ", "#   #", "# ###", "# # #", "# ###", "#    ", " ### "]),
    ("%", ["##   ", "##  #", "   # ", "  #  ", " #   ", "#  ##", "   ##"]),
    ("&", [" ##  ", "#  # ", "#  # ", " ##  ", "#  ##", "#  # ", " ## #"]),
]

W, H, ADV = 5, 7, 6


def row_byte(row):
    """5-bit row -> 0..255 byte, leftmost column in the MSB (bit 7)."""
    v = 0
    for i, ch in enumerate(row):
        if ch == "#":
            v |= 1 << (7 - i)
    return v


def main():
    out = []
    out.append("STARTFONT 2.1")
    out.append("FONT -sjqtentacles-font5x7-medium-r-normal--7-70-75-75-c-50-iso10646-1")
    out.append("SIZE 7 75 75")
    out.append(f"FONTBOUNDINGBOX {W} {H} 0 0")
    out.append("STARTPROPERTIES 5")
    out.append("FONT_ASCENT 7")
    out.append("FONT_DESCENT 0")
    out.append("DEFAULT_CHAR 63")
    out.append(f"PIXEL_SIZE {H}")
    out.append("POINT_SIZE 70")
    out.append("ENDPROPERTIES")
    out.append(f"CHARS {len(GLYPHS)}")
    for ch, rows in GLYPHS:
        assert len(rows) == H and all(len(r) == W for r in rows), ch
        code = ord(ch)
        name = "space" if ch == " " else f"char{code}"
        out.append(f"STARTCHAR {name}")
        out.append(f"ENCODING {code}")
        out.append("SWIDTH 480 0")
        out.append(f"DWIDTH {ADV} 0")
        out.append(f"BBX {W} {H} 0 0")
        out.append("BITMAP")
        for r in rows:
            out.append(f"{row_byte(r):02X}")
        out.append("ENDCHAR")
    out.append("ENDFONT")
    text = "\n".join(out) + "\n"
    with open("data/font5x7.bdf", "w") as f:
        f.write(text)
    print(f"wrote data/font5x7.bdf ({len(GLYPHS)} glyphs)")
    write_sml(out)


def sml_string(lines):
    """BDF lines -> one SML string literal (each line newline-terminated)."""
    body = ""
    for line in lines:
        assert all(32 <= ord(c) < 127 and c not in '"\\' for c in line), line
        body += line + "\\n"
    return '"' + body + '"'


def write_sml(lines):
    """Emit src/font5x7.sml: the header as one string, then one per glyph."""
    first = next(i for i, l in enumerate(lines) if l.startswith("STARTCHAR"))
    chunks = [lines[:first]]
    for line in lines[first:]:
        if line.startswith("STARTCHAR") or line == "ENDFONT":
            chunks.append([])
        chunks[-1].append(line)
    sml = []
    sml.append("(* font5x7.sml -- GENERATED by tools/gen_bdf.py; do not edit.")
    sml.append("")
    sml.append("   The bundled 5x7 font as a value: `Font5x7.bdf` is the text of")
    sml.append("   data/font5x7.bdf, byte for byte (one string per glyph record below),")
    sml.append("   and `Font5x7.font` is that text parsed.")
    sml.append("")
    sml.append("   Origin and licence of the glyph data: the 5x7 glyph designs are the")
    sml.append("   sml-font repository's own data (github.com/sjqtentacles/sml-font),")
    sml.append("   first published in that repository as the table in tools/gen_bdf.py")
    sml.append("   and as data/font5x7.bdf, and they are under that repository's MIT")
    sml.append("   licence: Copyright (c) 2026 sml-font contributors.  This notice is")
    sml.append("   repeated here because this file is copied into other repositories")
    sml.append("   without the LICENSE file; keep it with the data. *)")
    sml.append("")
    sml.append("structure Font5x7 :> sig val bdf : string val font : Font.font end =")
    sml.append("struct")
    sml.append("  val bdf = String.concat")
    for i, chunk in enumerate(chunks):
        lead = "    [ " if i == 0 else "    , "
        sml.append(lead + sml_string(chunk))
    sml.append("    ]")
    sml.append("")
    sml.append("  val font = Font.parseBdf bdf")
    sml.append("end")
    with open("src/font5x7.sml", "w") as f:
        f.write("\n".join(sml) + "\n")
    print(f"wrote src/font5x7.sml ({len(chunks)} strings)")


if __name__ == "__main__":
    main()
