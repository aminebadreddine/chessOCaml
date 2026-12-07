#!/usr/bin/env python3
"""Generate images/piece_pixels.ml: the pieces as small grids of dots.

Run from the repository root:  python3 images/tools/make_piece_pixels.py

Needs Pillow (pip install pillow). It reads the twelve PNG pictures in
images/piece_art.ml, so the dots are the same "cburnett" pieces the
terminal shows as pictures, and runs again whenever those change.

Each picture is shrunk to SIZE by SIZE dots by averaging. A dot stores two
numbers from 0 to 15: how much of it the piece covers, and how light the
piece is there (0 black, 15 white), averaged over the covered part only.
They are packed into one byte, coverage in the high half, and written as
two hex digits, row by row from the top.
"""

import base64
import io
import re

from PIL import Image

SIZE = 48
SOURCE = "images/piece_art.ml"
OUTPUT = "images/piece_pixels.ml"
NAMES = [
    f"{color}_{kind}"
    for color in ("white", "black")
    for kind in ("pawn", "knight", "bishop", "rook", "queen", "king")
]


def picture(source, name):
    match = re.search(rf'let {name} =\s*String.concat ""\s*\[(.*?)\]', source, re.S)
    b64 = "".join(re.findall(r'"([^"]*)"', match.group(1)))
    return Image.open(io.BytesIO(base64.b64decode(b64))).convert("LA")


def dots(im):
    width, height = im.size
    step = width // SIZE
    px = im.load()
    out = []
    for row in range(SIZE):
        for col in range(SIZE):
            alpha = light = 0
            for y in range(row * step, (row + 1) * step):
                for x in range(col * step, (col + 1) * step):
                    gray, a = px[x, y]
                    alpha += a
                    light += gray * a
            coverage = alpha / (step * step * 255)
            lightness = light / alpha / 255 if alpha else 0
            out.append((round(coverage * 15) << 4) | round(lightness * 15))
    return bytes(out).hex()


def ocaml_string(hex_text, width=72):
    lines = [hex_text[i : i + width] for i in range(0, len(hex_text), width)]
    return "\n".join(f'      "{line}";' for line in lines)


def main():
    source = open(SOURCE).read()
    parts = [
        "(* GENERATED FILE: do not edit by hand. Made by\n"
        "   images/tools/make_piece_pixels.py from the pictures in\n"
        "   piece_art.ml, so it is the same artwork, under the same license:\n"
        "   Colin M.L. Burnett's \"cburnett\" pieces, GNU GPL version 2 or\n"
        "   later. See piece_pixels.mli. *)\n",
        f"let size = {SIZE}\n",
    ]
    for name in NAMES:
        parts.append(
            f'let {name} =\n  String.concat ""\n    [\n'
            f"{ocaml_string(dots(picture(source, name)))}\n    ]\n"
        )
    parts.append(
        """let hex (p : Piece.t) =
  match (p.color, p.kind) with
  | White, Pawn -> white_pawn
  | White, Knight -> white_knight
  | White, Bishop -> white_bishop
  | White, Rook -> white_rook
  | White, Queen -> white_queen
  | White, King -> white_king
  | Black, Pawn -> black_pawn
  | Black, Knight -> black_knight
  | Black, Bishop -> black_bishop
  | Black, Rook -> black_rook
  | Black, Queen -> black_queen
  | Black, King -> black_king
"""
    )
    open(OUTPUT, "w").write("\n".join(parts))


if __name__ == "__main__":
    main()
