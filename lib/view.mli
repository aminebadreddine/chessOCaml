(** What the player sees: a {!Session} drawn as text. {b Owner: Amine.
    Backup: Yedidia.}

    {!Session} decides what happens and this module decides how it looks, so
    either can change without the other. Every function returns a string;
    [bin/main.ml] prints it. *)

val highlights : Session.t -> (Square.t * Render.highlight) list
(** [highlights s] is the squares to mark on the board:

    - [Last_move] on the start and end squares of the last move;
    - [Check] on the king of the side to move, when it is in check or
      checkmated;
    - [Selected] on the square chosen with ["moves e2"], and [Target] on
      every square its piece can move to.

    The list may name a square more than once; {!Render.ascii} decides which
    highlight shows. *)

val status_line : Session.t -> string
(** [status_line s] is one line saying how the game stands, without a
    newline, such as ["Move 3. White to move. Last move: e7e5."],
    ["Move 3. White to move, in check. Last move: f8b4."],
    ["Checkmate: Black wins."] or ["Draw by stalemate."]. When the computer
    plays a side the line ends with which one, as in
    ["(The computer plays Black.)"]. *)

val move_list : ?max_rows:int -> Session.t -> string list
(** [move_list ?max_rows s] is the moves played so far as a numbered list in
    standard algebraic notation, one move number per line with White's move
    then Black's, as chess sites show it:

    {v
  1. e4       e5
  2. Nf3      Nc6
  3. Bb5
    v}

    The lines have no newlines, and there are none before the first move.
    A game that started with Black to move shows ["..."] in White's place.

    With [max_rows], at most that many lines are returned (at least 2), so
    the list never grows taller than the screen: when earlier moves are left
    out, the first line is ["  ..."] and the rest are the latest moves.
    Without it, every move is listed. *)

val describe_move : Position.t -> Move.t -> string
(** [describe_move pos move] is [move], played in [pos], in standard
    algebraic notation followed by what it does, for a message:
    ["Nf3: the knight moves from g1 to f3."],
    ["Bxf7+: the bishop on c4 takes the pawn on f7, check."],
    ["exd6: the pawn on e5 takes the pawn on d5 en passant."],
    ["O-O: castles kingside."],
    ["e8=Q: the pawn moves from e7 to e8 and becomes a queen."] or
    ["Qxf7#: the queen on h5 takes the pawn on f7, checkmate."]. [move]
    should be legal in [pos]. *)

val render : ?outline_pawn:bool -> Session.t -> string
(** [render ?outline_pawn s] is the whole screen for [s]: the board, drawn
    in the session's style from its perspective with {!highlights}, then
    {!status_line}. It ends with a newline. [outline_pawn] is passed to
    {!Render.ascii}, for terminals that show the filled pawn as an
    emoji. *)
