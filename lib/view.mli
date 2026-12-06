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

val move_list : Session.t -> string list
(** [move_list s] is the moves of the game so far, one line per move number
    in the usual numbered form, such as [["1. e2e4 e7e5"; "2. g1f3"]]. A
    game that started with Black to move, such as one loaded from a position,
    begins ["5... e7e5"]. It is empty before the first move. Moves are in
    long algebraic notation, as typed. *)

val render : Session.t -> string
(** [render s] is the whole screen for [s]: the board, drawn in the
    session's style from its perspective with {!highlights}, then
    {!status_line}. It ends with a newline. *)
