(** Pictures of the board's coordinates, with a transparent background:
    the source [images/tools/make_square_art.py] draws {!Square_art} from.

    A label drawn as text can only sit on the terminal's grid of character
    cells, and no cell is the same distance from a square's side and its
    top. Drawn as a picture of one cell, the label can sit anywhere in it,
    so it is placed exactly on the square's diagonal. Generated, not
    written by hand. *)

val png_base64 : char -> string
(** [png_base64 label] is a one-cell PNG of [label], ['1'] to ['8'] or
    ['a'] to ['h'], in black bold, encoded in base64, with a transparent
    background. A rank number is placed for the top-left cell of a square
    and a file letter for the bottom-right one, each the same distance from
    the square's side as from its top or bottom, and as large as the
    cell's width allows.

    @raise Invalid_argument for any other character. *)
