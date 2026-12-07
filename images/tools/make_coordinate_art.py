#!/usr/bin/env python3
"""Generate images/coordinate_art.ml: the board's coordinates as one-cell PNGs.

Run from the repository root:  python3 images/tools/make_coordinate_art.py

Needs Pillow (pip install pillow) and macOS, for the font. To change the
look, edit the settings below and run it again.

Each picture is one terminal cell, 40 by 80 pixels since a cell is twice
as tall as it is wide. A rank number is drawn MARGIN pixels from the
cell's top and left, for a square's top-left cell; a file letter MARGIN
from its bottom and right, for the bottom-right cell. So each sits the
same distance from both nearest edges of its square. Characters are drawn
as large as fits: the widest must leave MARGIN, the tallest 2 * MARGIN.
"""

import base64
import io

from PIL import Image, ImageDraw, ImageFont

# Settings.
FONT = "/System/Library/Fonts/Avenir Next Condensed.ttc"
FONT_INDEX = 2      # Demi Bold
MARGIN = 9          # pixels from the square's nearest edges
SQUEEZE = 0.88      # narrow the characters, so taller ones fit the width
COLOR = (0, 0, 0, 255)

W, H = 40, 80
SUPERSAMPLE = 4     # draw larger, then scale down, for clean edges
LABELS = "12345678abcdefgh"
OUTPUT = "images/coordinate_art.ml"


def glyph(c, size):
    font = ImageFont.truetype(FONT, size * SUPERSAMPLE, index=FONT_INDEX)
    left, top, right, bottom = font.getbbox(c)
    im = Image.new("RGBA", (right - left, bottom - top), (0, 0, 0, 0))
    ImageDraw.Draw(im).text((-left, -top), c, font=font, fill=COLOR)
    width = round((right - left) / SUPERSAMPLE * SQUEEZE)
    height = round((bottom - top) / SUPERSAMPLE)
    return im.resize((width, height), Image.LANCZOS)


def fits(size):
    glyphs = [glyph(c, size) for c in LABELS]
    return (max(g.width for g in glyphs) <= W - MARGIN
            and max(g.height for g in glyphs) <= H - 2 * MARGIN)


def png_base64(c, size):
    g = glyph(c, size)
    im = Image.new("RGBA", (W, H), (0, 0, 0, 0))
    if c.isdigit():
        position = (MARGIN, MARGIN)
    else:
        position = (W - MARGIN - g.width, H - MARGIN - g.height)
    im.paste(g, position, g)
    out = io.BytesIO()
    im.save(out, "PNG", optimize=True)
    return base64.b64encode(out.getvalue()).decode()


def name(c):
    return ("rank_" if c.isdigit() else "file_") + c


def main():
    size = max(s for s in range(20, 160) if fits(s))
    parts = ["""(* GENERATED FILE: do not edit by hand. Made by
   images/tools/make_coordinate_art.py; change that and run it again.

   Pictures of the board's coordinates, one terminal cell each (a 40 by 80
   pixel PNG, as a cell is twice as tall as it is wide), in black Avenir Next
   Condensed Demi Bold, narrowed a further 12%: a condensed face fits a
   taller character into a cell's width. See coordinate_art.mli. *)
"""]
    for c in LABELS:
        b64 = png_base64(c, size)
        chunks = [b64[i:i + 72] for i in range(0, len(b64), 72)]
        parts.append(f"let {name(c)} =\n  String.concat \"\"\n    [\n"
                     + "".join(f'      "{x}";\n' for x in chunks) + "    ]\n")
    parts.append("let png_base64 label =\n  match label with\n"
                 + "".join(f"  | '{c}' -> {name(c)}\n" for c in LABELS)
                 + '  | _ -> invalid_arg "Coordinate_art.png_base64: not a '
                 'coordinate"\n')
    with open(OUTPUT, "w") as f:
        f.write("\n".join(parts))
    print(f"wrote {OUTPUT} (font size {size})")


if __name__ == "__main__":
    main()
