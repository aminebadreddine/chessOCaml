(** The pieces as pixel art, for {!Render.square_board} to draw with block
    characters in terminals that cannot show pictures. {b Owner: Amine.}

    Each piece is drawn by hand, dot by dot, at four widths: 5, 7, 9 and 11
    dots, each one dot taller than it is wide. Drawn for its size, a piece
    stays clean and readable where a shrunk picture turns to mush. The art
    is ours, so unlike the pictures in [images/] it is under the project's
    license. *)

(** One dot of a drawing. *)
type dot =
  | Empty  (** not part of the piece: the square shows through *)
  | Body  (** the piece's own color: white for White, black for Black *)
  | Detail  (** a line inside the piece, in the opposite color *)
  | Outline  (** the edge of the piece, black on both sides *)

val widths : int list
(** The widths each piece is drawn at, smallest first: [[5; 7; 9; 11]]. *)

val drawing : Piece.kind -> int -> dot array array
(** [drawing kind width] is the drawing of [kind] that is [width] dots
    wide, as rows from the top, [width + 1] of them. Raises
    [Invalid_argument] if [width] is not in {!widths}. *)

val fit : Piece.kind -> width:int -> height:int -> dot array array
(** [fit kind ~width ~height] is [kind] drawn in a box [width] dots wide
    and [height] tall: the widest drawing that fits, standing on the box's
    bottom edge and centered across it, and the rest [Empty]. Above 11 dots
    across, the 9- and 11-dot drawings are scaled up by a whole number, each
    dot becoming a square block of dots, so the edges stay sharp. A box too
    small for the smallest drawing is all [Empty]. *)
