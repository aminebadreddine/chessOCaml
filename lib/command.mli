(** What a player can type at the prompt. {b Owner: Amine. Backup: Yedidia.}

    [Command] turns one line of input into a {!t}, and does nothing else. It
    does not know the board, the position, or which moves are legal, so it
    can be tested without a game and sits below everything that acts on a
    command.

    That is why a move is kept as text. Whether ["e2e4"] or ["Nf3"] is a move
    depends on the position, which {!Notation.parse} has and this module does
    not. Any line whose first word is not a command name is therefore taken
    to be a move, and checked later by whoever holds the game.

    The command names, their arguments and their help text come from a single
    table inside this module, so {!parse} and {!help} cannot disagree. *)

(** How well the computer plays. Command only names the levels; {!Session}
    decides what each one means. *)
type level =
  | Easy
  | Medium
  | Hard

val level_to_string : level -> string
(** [level_to_string l] is ["easy"], ["medium"] or ["hard"]. *)

val level_of_string : string -> level option
(** [level_of_string s] is the level [s] names, in either case. Inverse of
    {!level_to_string}. *)

(** A request from the player. *)
type t =
  | Move of string
      (** a move, as typed and not yet checked: anything that is not a
          command *)
  | Moves of Square.t option
      (** list the legal moves, all of them or only those from a square *)
  | Undo  (** take back the last move *)
  | Flip  (** turn the board around *)
  | Style  (** switch between plain and fancy drawing *)
  | Bot of Color.t option
      (** let the computer play a side, or [None] to stop it playing *)
  | Level of level  (** how well the computer plays *)
  | Save of string
      (** save the game to a file; {!parse} fills in {!default_save_file}
          when none is given *)
  | Load of string  (** load a game from a file *)
  | New  (** start a new game *)
  | Fen  (** show the current position in FEN *)
  | Help  (** show the list of commands *)
  | Quit  (** leave the program *)

val default_save_file : string
(** [default_save_file] is the file ["save"] writes to when no file is named:
    ["game.chess"], in the current directory. *)

val parse : string -> (t, string) result
(** [parse line] is the command [line] asks for.

    The first word names the command and is matched in either case;
    surrounding whitespace is ignored. A file name is the rest of the line,
    so it may contain spaces; ["save"] on its own saves to
    {!default_save_file}. A line whose first word is not a command name
    is [Ok (Move text)], where [text] is the line with surrounding whitespace
    removed.

    [Error message] when the line is blank, or names a command with the wrong
    arguments, such as ["moves e9"] or ["undo 2"]. [message] is fit to show a
    player and says what the command expects. *)

val help : string
(** [help] is the list of commands, one per line, each with its arguments
    and what it does. It ends with a newline. *)

val to_string : t -> string
(** [to_string c] is text that {!parse} reads back as [c], such as
    ["moves e2"] or ["bot black"]. Useful in test output and messages. *)
