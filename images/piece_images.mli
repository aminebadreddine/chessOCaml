(** Pictures of the pieces drawn over a {!ChessOCaml.Render.square_board},
    for terminals that show images.

    The pictures are the "cburnett" pieces in {!Piece_art}, which are under
    the GPL (see AUTHORS.md); that is why this is a library of its own,
    used only by the terminal program. *)

val draw :
  ?size:int ->
  ?perspective:Color.t ->
  ?highlights:(Square.t * Render.highlight) list ->
  ?top:int ->
  ?left:int ->
  Board.t ->
  string
(** [draw ?size ?perspective ?highlights ?top ?left b] draws pictures over
    a [Render.square_board] of the same [size], [perspective] and
    [highlights] whose top-left corner is at line [top] and column [left]
    of the terminal, both counted from 1 (the default).

    Every picture is opaque, on its square's color
    ({!ChessOCaml.Render.square_background}), from {!Square_art}: terminals
    such as iTerm2 show their own background through a transparent
    picture, not the color of the cells under it.

    - Every square is first filled with a picture of its color. This also
      replaces whatever picture was there before, such as a piece that has
      moved away: a terminal keeps showing a picture until another covers
      it.
    - A piece is as tall as its square and one column in from each side.
    - The coordinates are one-cell pictures in the free outer columns: the
      rank number in the top-left cell of each square in the left-hand
      column, the file letter in the bottom-right cell of each square in
      the bottom row, each placed exactly on the square's diagonal.

    The result is cursor movements and image escapes (iTerm2's inline image
    protocol), which iTerm2, WezTerm and VS Code's terminal show. Other
    terminals ignore them, so use it only when the terminal is known to
    show images. *)
