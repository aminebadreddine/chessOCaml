(** Pictures of the pieces drawn over a {!ChessOCaml.Render.square_board},
    for terminals that show images.

    The pictures are the "cburnett" pieces in {!Piece_art}, which are under
    the GPL (see AUTHORS.md); that is why this is a library of its own,
    used only by the terminal program. *)

val draw :
  ?size:int -> ?perspective:Color.t -> ?top:int -> ?left:int -> Board.t ->
  string
(** [draw ?size ?perspective ?top ?left b] draws a picture of every piece of
    [b] over a [Render.square_board] of the same [size] and [perspective]
    whose top-left corner is at line [top] and column [left] of the
    terminal, both counted from 1 (the default). Each picture is as tall as
    its square and one column in from each side. The coordinates are
    pictures too ({!Coordinate_art}), in the free outer columns: the rank
    number in the top-left cell of each square in the left-hand column, the
    file letter in the bottom-right cell of each square in the bottom row,
    each placed exactly on the square's diagonal. Every empty square gets a
    blank, transparent picture, because a terminal keeps showing a picture until another
    replaces it: without one, a piece that moved away would still be drawn
    on its old square.

    The result is cursor movements and image escapes (iTerm2's inline image
    protocol), which iTerm2, WezTerm and VS Code's terminal show. Other
    terminals ignore them, so use it only when the terminal is known to
    show images. *)
