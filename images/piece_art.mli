(** Pictures of the pieces, with a transparent background: the source
    [images/tools/make_square_art.py] draws {!Square_art} from.

    The artwork is Colin M.L. Burnett's "cburnett" set, the pieces used on
    Wikipedia and lichess, licensed under the GNU GPL version 2 or later. It
    is generated from the SVG files rather than written by hand. *)

val png_base64 : Piece.t -> string
(** [png_base64 p] is a 192 by 192 pixel PNG image of [p], gray with a
    transparent background, encoded in base64. All twelve share one frame,
    so the pieces keep their sizes relative to each other: the widest fills
    the width, and every piece stands on the bottom edge. *)
