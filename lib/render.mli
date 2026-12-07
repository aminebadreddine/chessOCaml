(** Drawing the board. {b Owner: Amine. Backup: Yedidia.}

    Every function returns a string rather than printing. Keeping rendering
    pure means it can be unit-tested and cram-tested, and it is what the course
    architecture asks for: [lib] returns values, [bin] does the I/O.

    Render knows {b only} the board. It does not know whose turn it is, which
    moves are legal, or whether a king is in check; the caller works those out
    and passes them in as {!highlight}s. That keeps this module at the bottom
    of the dependency graph, so it can be used and tested before the rules
    exist. *)

type style =
  | Plain
      (** FEN letters and ['.'] for empty squares, two characters per square,
          no escape codes. Deterministic and readable in a failing test or a
          terminal without color. *)
  | Fancy
      (** Unicode chess glyphs on light and dark squares drawn with ANSI
          colors, three characters per square. For actual play. *)

(** Why a square is drawn differently from its neighbours. *)
type highlight =
  | Last_move  (** origin or destination of the previous move *)
  | Check  (** the square of a king in check *)
  | Selected  (** the square the player asked about *)
  | Target  (** a square the selected piece can move to *)

val ascii :
  ?style:style ->
  ?perspective:Color.t ->
  ?highlights:(Square.t * highlight) list ->
  Board.t ->
  string
(** [ascii ?style ?perspective ?highlights b] is a terminal diagram of [b]:
    eight rank lines, each starting with its rank number, then a line of file
    letters. Every line ends in ['\n'].

    - [style] defaults to [Plain]. With the defaults, the output is exactly
      {!Board.to_ascii}[ b].
    - [perspective] is the player sitting at the bottom of the diagram, and
      defaults to [White]: rank 8 at the top, files a to h. From [Black], rank
      1 is at the top and the files run h to a.
    - [highlights] marks squares. In [Fancy] style each kind has its own
      background color; if a square is listed more than once, [Check] beats
      [Selected], which beats [Target], which beats [Last_move]. [Plain] style
      has no color, so it shows only [Target], as ['*'] on an empty square,
      and ignores the rest.

    In [Fancy] style every line ends with the ANSI reset sequence before the
    newline, so color never leaks past the diagram. *)

val min_square_size : int
(** The smallest square {!square_board} draws: 3 lines tall. *)

val max_square_size : int
(** The largest square {!square_board} draws: 12 lines tall. *)

type picture = Piece.t -> width:int -> height:int -> (float * float) array array
(** A way to draw a piece as a grid of dots, for {!square_board}.
    [draw p ~width ~height] is [height] rows of [width] dots, from the top
    left. Each dot is [(coverage, lightness)]: how much of the dot the piece
    covers and how light the piece is there, both from 0 to 1 (0 is black).
    The ["images"] library has one made from the pieces' pictures. *)

val square_board :
  ?size:int ->
  ?perspective:Color.t ->
  ?highlights:(Square.t * highlight) list ->
  ?glyphs:bool ->
  ?pictures:picture ->
  Board.t ->
  string
(** [square_board ?size ?perspective ?highlights ?glyphs ?pictures b] is a
    large,
    colored diagram of [b] laid out as chess sites do. Each square is [size]
    lines tall and [2 * size + 1] characters wide, which looks square in a
    terminal, so the board is [8 * size] lines by [8 * (2 * size + 1)]
    characters. [size] is clamped to [min_square_size] (3) through
    [max_square_size] (12), and defaults to the smallest.

    The coordinates are printed on the squares rather than beside the
    board, in bold: the rank number in the top line of each square in the
    left-hand column, one column in from the left, and the file letter in
    the bottom line of each square in the bottom row, one column in from
    the right.

    Each piece is its glyph in the middle of its square, unless [pictures]
    is given: then it is a picture that fills the square, drawn with ["▀"]
    characters, two dots to a character, colored from the 256-color palette.
    The picture is [2 * size - 1] dots on each side, one column in from each
    side of the square and standing on its bottom edge; the coordinates are
    printed over it. A text glyph is one character however big the square
    is, so pictures are what keep the pieces in proportion on a large board.

    With [~glyphs:false] the squares are left empty, coordinates included,
    for pictures of the pieces and coordinates to be drawn over them (see
    {!square_layout}); [pictures] is then ignored.

    [perspective] and [highlights] work as in {!ascii} with the [Fancy]
    style. Every line ends in a color reset and ['\n']. *)

val square_dimensions : int -> int * int
(** [square_dimensions size] is how many lines and columns one square takes
    in a {!square_board} of that [size], after clamping:
    [(size, 2 * size + 1)]. *)

val square_layout :
  ?size:int -> ?perspective:Color.t -> unit -> (Square.t * int * int) list
(** [square_layout ?size ?perspective ()] is every square with the line and
    column, counted from 0, of its top-left corner in the {!square_board}
    of the same [size] and [perspective]. It is for drawing over the board,
    as the terminal does with pictures of the pieces. *)

val svg :
  ?perspective:Color.t ->
  ?highlights:(Square.t * highlight) list ->
  Board.t ->
  string
(** [svg ?perspective ?highlights b] is a standalone SVG image of [b], for a
    web page or a file. It is the graphical counterpart of {!ascii} and takes
    the same options, with the same defaults.

    - The board is 8 × 8 squares of 100 units, with rank numbers down the
      left and file letters along the bottom, in a [viewBox] of
      ["0 0 840 840"]. [perspective] is the side at the bottom, as in
      {!ascii}.
    - Squares use the same colors as the [Fancy] style, and so do [Check]
      (red) and [Selected] (blue), with [Check] winning when a square has
      both. Two highlights are drawn differently from [Fancy], which can
      only color a square: [Last_move] is green, lighter on light squares
      and darker on dark ones; and [Target] is a dark gray dot on an empty
      square, or a dark gray ring around a piece that can be captured,
      drawn whatever the square's color. Each marker has the class
      [target].
    - A [Selected] square also gets a dark blue frame, drawn over its fill.
      So a king that is in check and selected shows both the red of
      [Check] and the frame, rather than only the red.
    - Pieces are drawn as our own shapes, all in one style: a thick
      near-black outline, a white or dark gray body, and a rounded base,
      standing on one baseline with heights in the usual order (pawn,
      rook, knight, bishop, queen, king). The knight is drawn as a camel;
      only its look changes, and it is still a knight everywhere else,
      including its label. Each piece's group has a class naming what is
      drawn, such as [piece queen] or [piece camel]. The image needs no
      fonts or other files. ([Fancy] keeps Unicode glyphs, since a
      terminal can only print text.)
    - Every square is a group with a [data-square] attribute naming it, such
      as [data-square="e2"], and an [aria-label] describing it, such as
      ["e2, white pawn"]. A page can therefore tell which square was clicked
      from the click's target, and a screen reader can read the board.

    Every number and name in the output is generated from the board, so
    nothing in it needs escaping. The result ends with a newline. *)

val piece_svg : Piece.t -> string
(** [piece_svg p] is a standalone SVG image of [p] alone, drawn exactly as
    {!svg} draws it on the board (a knight as a camel), in a [viewBox] of
    ["0 0 100 100"]. For buttons and other places that show a piece by
    itself, such as a promotion picker. *)
