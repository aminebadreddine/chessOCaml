(** Saving and loading games. {b Owner: Amine. Backup: Yedidia.}

    A game is fully described by the position it started from and the moves
    played, so a save file is two lines: that position in FEN, then the moves
    in long algebraic notation separated by spaces.

    {v
    rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1
    e2e4 e7e5 g1f3
    v}

    Loading replays the moves. That is smaller and easier to read than
    writing out the board, and it rebuilds the history, so undo still works
    after a load. It also means a file edited into an impossible game is
    rejected at the move that breaks it, rather than loading a position that
    could not have arisen.

    {!save} and {!load} are the only functions in [lib] that touch the
    filesystem. *)

val to_string : Game.t -> string
(** [to_string g] is the save file for [g]: the FEN of
    {!Game.start_position}[ g], a newline, the moves of {!Game.moves}[ g]
    separated by single spaces, and a newline. A game with no moves has an
    empty second line. *)

val of_string : string -> (Game.t, string) result
(** [of_string s] is the game [s] describes, rebuilt by replaying its moves
    through {!Engine.play}. It reads back what {!to_string} writes, so
    [of_string (to_string g)] has the same start position, moves and
    current position as [g].

    It accepts a file edited by hand: blank lines are skipped, spaces around
    and between the moves do not matter, Windows line endings are fine, and
    the moves may run over several lines.

    [Error message] when [s] has no lines, the first line is not a FEN
    position, or a move cannot be read or cannot be played. A message about a
    move starts with its place in the file, counting from 1 across all the
    moves, as in ["move 3 (d2d9) is not in long algebraic notation"]. *)

val save : string -> Game.t -> (unit, string) result
(** [save path g] writes {!to_string}[ g] to the file [path], replacing it if
    it exists. [Error message] if the file cannot be written, such as when
    its folder does not exist. The file is written in place, so a failure
    partway through can leave it incomplete. *)

val load : string -> (Game.t, string) result
(** [load path] is {!of_string} of the contents of the file [path].
    [Error message] if the file cannot be read, such as when it does not
    exist or is a folder, or if {!of_string} rejects its contents. *)
