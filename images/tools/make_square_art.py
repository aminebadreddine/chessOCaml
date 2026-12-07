#!/usr/bin/env python3
"""Generate images/square_art.ml: the pictures, on each square color.

Run from the repository root:  python3 images/tools/make_square_art.py

Needs Pillow (pip install pillow). It reads the transparent pictures in
images/piece_art.ml and images/coordinate_art.ml and draws each one on every
color a square of the board can have, so the pictures the terminal shows
are opaque. Terminals such as iTerm2 show their own background through a
transparent picture, not the color of the cells under it, which left the
board's squares dark. Run it again whenever those pictures or the square
colors change.

The pictures are laid out for Piece_images, which never uses a picture
one column wide: iTerm2 wipes out the cell to the right of such a picture
when that cell is the edge of another picture. So a piece is drawn on a
canvas as wide as its whole square, with the side margins in the picture
(PIECE_CANVAS), and a coordinate on a canvas two cells wide: a rank number
in the left cell, a file letter in the right one.

Each picture is reduced to a palette of COLORS colors, which keeps the file
small: the pictures are black, white and gray over one flat color.
"""

import base64
import io
import re

from PIL import Image

# The square colors, from lib/render.ml, as 256-color palette numbers:
# the light and dark squares, then the highlights (last move, selected,
# a possible move, check). test_interface.ml checks this list against
# Render.square_colors.
BACKGROUNDS = [180, 137, 186, 75, 114, 203]
COLORS = 64
# A square of size 6 is 13 columns by 6 lines, and its piece filled the 11
# columns inside its outer ones: so the piece, 192 pixels square, is drawn
# 176 wide in the middle of a 208 by 192 canvas.
PIECE_CANVAS = (208, 192)
PIECE_WIDTH = 176
PIECES = "images/piece_art.ml"
COORDINATES = "images/coordinate_art.ml"
OUTPUT = "images/square_art.ml"
NAMES = [
    f"{color}_{kind}"
    for color in ("white", "black")
    for kind in ("pawn", "knight", "bishop", "rook", "queen", "king")
]
LABELS = "12345678abcdefgh"
LEVELS = [0, 95, 135, 175, 215, 255]


def rgb(ansi):
    """The color of a 256-color palette number from the 6 x 6 x 6 cube."""
    i = ansi - 16
    return (LEVELS[i // 36], LEVELS[i // 6 % 6], LEVELS[i % 6])


def png(source, pattern):
    match = re.search(pattern, source, re.S)
    b64 = "".join(re.findall(r'"([^"]*)"', match.group(1)))
    return Image.open(io.BytesIO(base64.b64decode(b64))).convert("RGBA")


def on(picture, background, canvas=None, at=(0, 0)):
    """[picture] drawn on a flat [background], as a small palette PNG: on a
    canvas of its own size, or of size [canvas] with it at [at]."""
    flat = Image.new("RGBA", canvas or picture.size, rgb(background) + (255,))
    flat.alpha_composite(picture, at)
    small = flat.convert("RGB").quantize(colors=COLORS)
    out = io.BytesIO()
    small.save(out, format="PNG", optimize=True)
    return base64.b64encode(out.getvalue()).decode()


def solid(background):
    out = io.BytesIO()
    Image.new("RGB", (1, 1), rgb(background)).save(out, format="PNG")
    return base64.b64encode(out.getvalue()).decode()


def ocaml_string(text, indent="      ", width=72):
    lines = [text[i : i + width] for i in range(0, len(text), width)]
    return "\n".join(f'{indent}"{line}";' for line in lines)


def concat(text):
    return f'String.concat ""\n    [\n{ocaml_string(text)}\n    ]'


def main():
    pieces = open(PIECES).read()
    coordinates = open(COORDINATES).read()
    parts = [
        "(* GENERATED FILE: do not edit by hand. Made by\n"
        "   images/tools/make_square_art.py from the pictures in piece_art.ml\n"
        "   and coordinate_art.ml, each drawn on every square color. The\n"
        "   pieces are Colin M.L. Burnett's \"cburnett\" set, under the GNU GPL\n"
        "   version 2 or later. See square_art.mli. *)\n",
        "let backgrounds = [ " + "; ".join(map(str, BACKGROUNDS)) + " ]\n",
    ]
    piece_cases, label_cases, solid_cases = [], [], []
    for bg in BACKGROUNDS:
        for name in NAMES:
            picture = png(pieces, rf'let {name} =\s*String.concat ""\s*\[(.*?)\]')
            picture = picture.resize((PIECE_WIDTH, picture.size[1]), Image.LANCZOS)
            at = ((PIECE_CANVAS[0] - PIECE_WIDTH) // 2, 0)
            parts.append(
                f"let {name}_{bg} =\n  {concat(on(picture, bg, PIECE_CANVAS, at))}\n"
            )
        for label in LABELS:
            name = ("rank_" if label.isdigit() else "file_") + label
            picture = png(coordinates, rf'let {name} =\s*String.concat ""\s*\[(.*?)\]')
            width, height = picture.size
            at = (0, 0) if label.isdigit() else (width, 0)
            parts.append(
                f"let label_{label}_{bg} =\n"
                f"  {concat(on(picture, bg, (2 * width, height), at))}\n"
            )
        parts.append(f'let solid_{bg} = "{solid(bg)}"\n')
        solid_cases.append(f"  | {bg} -> solid_{bg}")
    for name in NAMES:
        color, kind = name.split("_")
        cases = "\n".join(f"      | {bg} -> {name}_{bg}" for bg in BACKGROUNDS)
        piece_cases.append(
            f"  | {color.capitalize()}, {kind.capitalize()} -> (\n"
            f"      match background with\n{cases}\n"
            f'      | _ -> invalid_arg "Square_art.piece: not a square color")'
        )
    for label in LABELS:
        cases = "\n".join(f"      | {bg} -> label_{label}_{bg}" for bg in BACKGROUNDS)
        label_cases.append(
            f"  | '{label}' -> (\n"
            f"      match background with\n{cases}\n"
            f'      | _ -> invalid_arg "Square_art.coordinate: not a square color")'
        )
    parts.append(
        "let piece ~background (p : Piece.t) =\n"
        "  match (p.color, p.kind) with\n" + "\n".join(piece_cases) + "\n"
    )
    parts.append(
        "let coordinate ~background c =\n  match c with\n"
        + "\n".join(label_cases)
        + '\n  | _ -> invalid_arg "Square_art.coordinate: not a coordinate"\n'
    )
    parts.append(
        "let solid background =\n  match background with\n"
        + "\n".join(solid_cases)
        + '\n  | _ -> invalid_arg "Square_art.solid: not a square color"\n'
    )
    open(OUTPUT, "w").write("\n".join(parts))


if __name__ == "__main__":
    main()
