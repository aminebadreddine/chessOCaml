(** A game being played at the terminal: the game itself, how the board is
    shown, and whether the computer plays a side. {b Owner: Amine. Backup:
    Yedidia.}

    A session changes in response to a {!Command.t}. {!step} takes the
    current session and a command and returns the next session together with
    a {!reply}: messages for the player, and {!action}s for the program to
    carry out. The few changes that are not commands, such as a loaded game
    or a computer move asked for by the front end, have their own functions
    below and reply the same way.

    Nothing here reads input, prints, or touches a file. Saving, loading and
    quitting are returned as actions, and [bin/main.ml] performs them, so a
    whole game can be played and checked in a test with no terminal and no
    disk. What the screen looks like is {!View}'s job; this module decides
    only what happens.

    {b The invariant.} After {!create}, {!step}, {!handle}, {!computer_move}
    and {!load}, either the game is over or it is the human's turn: whenever
    it becomes the computer's turn, the computer moves before the function
    returns. *)

type t
(** A session. Immutable, like everything in [lib]: the same session given
    the same command always gives the same result, even when the computer
    moves, because the random state it uses is copied rather than advanced
    in place. *)

(** Something the program must do that this module cannot, because it is
    input or output. (Not called an effect: [effect] is a keyword from OCaml
    5.3.) *)
type action =
  | Save of string * Game.t  (** write the game to this file *)
  | Load of string
      (** read a game from this file, then hand it to {!load} *)
  | Quit  (** stop the program *)

type reply = {
  messages : string list;
      (** for the player, in order; a message may span several lines *)
  actions : action list;  (** to carry out, in order *)
}

val create :
  ?style:Render.style ->
  ?perspective:Color.t ->
  ?bot:Color.t ->
  ?level:Command.level ->
  ?rng:Random.State.t ->
  Game.t ->
  t * reply
(** [create ?style ?perspective ?bot ?rng game] is a session playing [game].

    - [style] is how the board is drawn, [Fancy] by default.
    - [bot] is the side the computer plays; by default it plays neither.
    - [level] is how well it plays, [Hard] by default: [Easy] plays any
      legal move, [Medium] takes the most material it can, and [Hard] also
      keeps its own pieces safe (Bot's [Random], [Greedy_capture] and
      [Avoid_threats] strategies).
    - [perspective] is the side shown at the bottom of the board. By default
      it is the human's side: [Black] when the computer plays [White], and
      [White] otherwise.
    - [rng] breaks ties between the computer's equally good moves. Pass a
      seeded state, such as [Random.State.make [| 0 |]], for a game that
      replays the same way; by default it is seeded from the system. The
      session works on a copy, so [rng] itself is never advanced.

    It returns a reply because the computer moves at once if it is its
    turn. *)

val step : t -> Command.t -> t * reply
(** [step s c] carries out [c].

    - [Move text] reads [text] with {!Notation.parse} and plays it. An
      unreadable or illegal move, or any move once the game is over, leaves
      the session unchanged and explains why.
    - [Undo] takes back the last move. When the computer plays a side, it
      takes back the computer's reply too, so it is the human's turn again.
    - [Moves None] lists every legal move. [Moves (Some sq)] lists the moves
      of the piece on [sq] and selects [sq] for {!View} to highlight. Any
      other command clears the selection, except [Flip] and [Style], which
      only change the view.
    - [Flip] and [Style] change how the board is shown.
    - [Bot side] makes the computer play [side] and turns the board so the
      human's side is at the bottom; [Bot None] stops it.
    - [Level level] sets how well the computer plays, from the next move it
      makes.
    - [New] starts a new game, keeping the settings.
    - [Fen] shows the current position in FEN, and [Help] the commands.
    - [Save], [Load] and [Quit] change nothing and return the matching
      {!action}. *)

val handle : t -> string -> t * reply
(** [handle s line] reads [line] with {!Command.parse} and carries it out
    with {!step}. A line {!Command.parse} rejects, such as a blank line or
    ["undo 2"], leaves [s] unchanged and replies with the reason. A line
    that is not a command name is a move, and is handled as one. *)

val computer_move : t -> t * reply
(** [computer_move s] has the computer play one move for the side to move,
    at [s]'s level, whichever side {!bot} names. If that hands the turn to
    the side the computer plays, it replies as usual, which keeps the
    invariant. The reply says which move was played, or that the game is
    over, in which case no move is played. Either way any selected square is
    cleared.

    This is how a front end lets the computer play both sides: it sets
    {!bot} to [None] and calls [computer_move] once per move, at whatever
    pace it likes. *)

val clear_selection : t -> t
(** [clear_selection s] is [s] with nothing selected. Every command except
    [Flip] and [Style] already clears the selection; this does it without a
    command, for a graphical board where clicking the selected square again
    deselects it. *)

val load : t -> Game.t -> t * reply
(** [load s game] is [s] playing [game] instead, keeping the settings. This
    is how the program finishes a {!Load} action. The computer moves at once
    if it is its turn. *)

(** {2 Reading a session} *)

val game : t -> Game.t
(** [game s] is the game [s] is playing. *)

val style : t -> Render.style
(** [style s] is how [s] draws the board. *)

val perspective : t -> Color.t
(** [perspective s] is the side shown at the bottom of the board. *)

val bot : t -> Color.t option
(** [bot s] is the side the computer plays, if any. *)

val level : t -> Command.level
(** [level s] is how well the computer plays. *)

val selected : t -> Square.t option
(** [selected s] is the square chosen with ["moves e2"], if it is still
    selected. *)
