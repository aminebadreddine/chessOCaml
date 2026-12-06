(** What a player can type at the prompt. Owner: Amine. Backup: Yedidia.

    Every command is one {!entry} in {!table}: its name, its arguments, a
    line of help, and a function that reads its arguments. {!parse} looks the
    first word up in the table and {!help} prints the table, so a command is
    added by adding one entry, and its help cannot go missing. *)

type level =
  | Easy
  | Medium
  | Hard

let level_to_string = function
  | Easy -> "easy"
  | Medium -> "medium"
  | Hard -> "hard"

let level_of_string s =
  match String.lowercase_ascii s with
  | "easy" -> Some Easy
  | "medium" -> Some Medium
  | "hard" -> Some Hard
  | _ -> None

type t =
  | Move of string
  | Moves of Square.t option
  | Undo
  | Flip
  | Style
  | Bot of Color.t option
  | Level of level
  | Save of string
  | Load of string
  | New
  | Fen
  | Help
  | Quit

let default_save_file = "game.chess"

(* ------------------------------------------------------------------ *)
(* Reading arguments                                                   *)
(* ------------------------------------------------------------------ *)

(* Each reader takes the rest of the line after the command name, already
   trimmed, and is told the name so its error can use it. Messages put the
   name in quotes, so a sentence never starts with a bare lower-case word. *)

(* For a command that takes nothing after its name, such as "undo". *)
let no_argument command name rest =
  if rest = "" then Ok command
  else Error (Printf.sprintf "\"%s\" does not take anything after it." name)

let read_moves name rest =
  if rest = "" then Ok (Moves None)
  else
    match Square.of_string rest with
    | Some square -> Ok (Moves (Some square))
    | None ->
        Error
          (Printf.sprintf
             "\"%s\" takes a square, as in \"%s e2\", or nothing to list \
              every move."
             name name)

let read_bot name rest =
  match String.lowercase_ascii rest with
  | "white" -> Ok (Bot (Some Color.White))
  | "black" -> Ok (Bot (Some Color.Black))
  | "off" -> Ok (Bot None)
  | _ -> Error (Printf.sprintf "\"%s\" takes white, black or off." name)

let read_level name rest =
  match level_of_string rest with
  | Some level -> Ok (Level level)
  | None -> Error (Printf.sprintf "\"%s\" takes easy, medium or hard." name)

let read_save _name rest =
  Ok (Save (if rest = "" then default_save_file else rest))

let read_load name rest =
  if rest = "" then
    Error
      (Printf.sprintf "\"%s\" takes a file name, as in \"%s %s\"." name name
         default_save_file)
  else Ok (Load rest)

(* ------------------------------------------------------------------ *)
(* The table                                                           *)
(* ------------------------------------------------------------------ *)

(** One command. *)
type entry = {
  name : string;  (** lower case, as {!help} and {!to_string} write it *)
  aliases : string list;  (** other names that also work, lower case *)
  arguments : string;  (** shown in {!help}, such as ["[square]"] *)
  summary : string;  (** what the command does, for {!help} *)
  read : string -> string -> (t, string) result;
      (** [read name rest] reads the arguments in [rest], the trimmed text
          after the command name, which was typed as [name] *)
}

let table =
  [
    {
      name = "moves";
      aliases = [];
      arguments = "[square]";
      summary = "list the legal moves, or only those from a square";
      read = read_moves;
    };
    {
      name = "undo";
      aliases = [];
      arguments = "";
      summary = "take back the last move";
      read = no_argument Undo;
    };
    {
      name = "flip";
      aliases = [];
      arguments = "";
      summary = "turn the board around";
      read = no_argument Flip;
    };
    {
      name = "style";
      aliases = [];
      arguments = "";
      summary = "switch between plain and fancy drawing";
      read = no_argument Style;
    };
    {
      name = "bot";
      aliases = [];
      arguments = "white|black|off";
      summary = "let the computer play a side, or stop it";
      read = read_bot;
    };
    {
      name = "level";
      aliases = [];
      arguments = "easy|medium|hard";
      summary = "how well the computer plays";
      read = read_level;
    };
    {
      name = "save";
      aliases = [];
      arguments = "[file]";
      summary = "save the game (to " ^ default_save_file ^ " if no file)";
      read = read_save;
    };
    {
      name = "load";
      aliases = [];
      arguments = "file";
      summary = "load a saved game";
      read = read_load;
    };
    {
      name = "new";
      aliases = [];
      arguments = "";
      summary = "start a new game";
      read = no_argument New;
    };
    {
      name = "fen";
      aliases = [];
      arguments = "";
      summary = "show the position in FEN";
      read = no_argument Fen;
    };
    {
      name = "help";
      aliases = [ "?" ];
      arguments = "";
      summary = "show this list";
      read = no_argument Help;
    };
    {
      name = "quit";
      aliases = [ "exit" ];
      arguments = "";
      summary = "leave the game";
      read = no_argument Quit;
    };
  ]

(* The entry named [word], by its name or an alias, ignoring case. *)
let lookup word =
  let word = String.lowercase_ascii word in
  List.find_opt
    (fun entry -> entry.name = word || List.mem word entry.aliases)
    table

(* ------------------------------------------------------------------ *)
(* Parsing                                                             *)
(* ------------------------------------------------------------------ *)

let is_space c = c = ' ' || c = '\t'

(* [split_first_word s] is the first word of [s] and the trimmed rest of the
   line. [s] must already be trimmed. *)
let split_first_word s =
  let len = String.length s in
  let rec word_end i =
    if i < len && not (is_space s.[i]) then word_end (i + 1) else i
  in
  let i = word_end 0 in
  (String.sub s 0 i, String.trim (String.sub s i (len - i)))

let parse line =
  let line = String.trim line in
  if line = "" then
    Error "Type a move, such as e2e4, or help for the list of commands."
  else
    let word, rest = split_first_word line in
    match lookup word with
    | Some entry -> entry.read (String.lowercase_ascii word) rest
    | None -> Ok (Move line)

(* ------------------------------------------------------------------ *)
(* Help and printing                                                   *)
(* ------------------------------------------------------------------ *)

(* "moves [square]": the main name and its arguments, as help shows them. *)
let usage entry =
  if entry.arguments = "" then entry.name
  else entry.name ^ " " ^ entry.arguments

(* "leave the game (or exit)": the summary, naming any aliases. *)
let summary entry =
  match entry.aliases with
  | [] -> entry.summary
  | aliases -> entry.summary ^ " (or " ^ String.concat ", " aliases ^ ")"

let help =
  let width =
    List.fold_left (fun w entry -> max w (String.length (usage entry))) 0 table
  in
  let line entry =
    Printf.sprintf "  %-*s  %s\n" width (usage entry) (summary entry)
  in
  "Type a move as its two squares, such as e2e4, or one of these commands:\n"
  ^ String.concat "" (List.map line table)

let to_string = function
  | Move text -> text
  | Moves None -> "moves"
  | Moves (Some square) -> "moves " ^ Square.to_string square
  | Undo -> "undo"
  | Flip -> "flip"
  | Style -> "style"
  | Bot (Some color) -> "bot " ^ Color.to_string color
  | Bot None -> "bot off"
  | Level level -> "level " ^ level_to_string level
  | Save file -> "save " ^ file
  | Load file -> "load " ^ file
  | New -> "new"
  | Fen -> "fen"
  | Help -> "help"
  | Quit -> "quit"
