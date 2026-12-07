(** A game being played at the terminal. Owner: Amine. Backup: Yedidia.

    Each command is handled by one small function below, all with the same
    shape: take the session, return the next session and a reply. {!step}
    only chooses which one to call. The computer's moves are made in one
    place, {!settle}, which every function that can hand the turn to the
    computer ends with. *)

type t = {
  game : Game.t;
  style : Render.style;
  perspective : Color.t;
  bot : Color.t option;
  level : Command.level;
  selected : Square.t option;
  rng : Random.State.t;
      (** never advanced in place: see [settle], which works on a copy *)
}

type action =
  | Save of string * Game.t
  | Load of string
  | Quit

type reply = {
  messages : string list;
  actions : action list;
}

(* ------------------------------------------------------------------ *)
(* Replies                                                             *)
(* ------------------------------------------------------------------ *)

let say messages = { messages; actions = [] }
let nothing = say []
let act action = { messages = []; actions = [ action ] }

(* [followed_by (s, first) f] runs [f s] and puts [first]'s messages and
   actions before its own. This is how a command's reply is followed by the
   computer's. *)
let followed_by (s, first) f =
  let s, second = f s in
  ( s,
    {
      messages = first.messages @ second.messages;
      actions = first.actions @ second.actions;
    } )

(* ------------------------------------------------------------------ *)
(* Wording                                                             *)
(* ------------------------------------------------------------------ *)

(* "White" or "Black": [Color.to_string], capitalized, so the names come
   from one place. *)
let side color = String.capitalize_ascii (Color.to_string color)

(* "white knight" becomes "White knight". *)
let piece_name piece = String.capitalize_ascii (Piece.to_string piece)

(* Where a move lands, as a player reads it in a list of moves from one
   square: "e4", or "e8q" for a promotion. *)
let destination (move : Move.t) =
  let to_ = Square.to_string move.to_ in
  match move.promotion with
  | None -> to_
  | Some kind ->
      to_ ^ String.make 1 (Char.lowercase_ascii (Piece.kind_to_char kind))

(* The legal moves, in a fixed order: by start square, then by destination,
   so a list reads a1 to h8 rather than in move generation's order. *)
let sorted_legal_moves s = List.sort Move.compare (Engine.legal_moves s.game)

let game_over_message =
  "The game is over. Type undo to take back a move, or new to start again."

(* ------------------------------------------------------------------ *)
(* The computer                                                        *)
(* ------------------------------------------------------------------ *)

let is_over s = Status.is_over (Engine.status s.game)

let computer_to_move s =
  match s.bot with
  | Some color -> Color.equal color (Game.turn s.game) && not (is_over s)
  | None -> false

(* What each level means, using the strategies Bot offers. *)
let strategy : Command.level -> Bot.strategy = function
  | Easy -> Bot.Random
  | Medium -> Bot.Greedy_capture
  | Hard -> Bot.Avoid_threats

let level_description : Command.level -> string = function
  | Easy -> "easy level: it plays any legal move"
  | Medium -> "medium level: it takes the most material it can"
  | Hard -> "hard level: it takes material and keeps its pieces safe"

(* [computer_plays s] is the computer's move for the side to move, at
   [s]'s level, whichever side [s.bot] names; [None] when there is no legal
   move, which means the game is over.

   [Bot.choose] picks from the legal moves, so the move is legal and is
   played with [Game.apply_unchecked], as [Engine.play]'s documentation asks
   of code that already holds a legal move.

   [Bot.choose] advances the random state it is given. It is given a copy,
   and the copy goes into the new session, so the old session is untouched:
   the same session given the same command always gives the same result. *)
let computer_plays s =
  let rng = Random.State.copy s.rng in
  match Bot.choose ~strategy:(strategy s.level) ~rng s.game with
  | None -> None
  | Some move ->
      let mover = Game.turn s.game in
      (* web/main.ml recognises this exact wording ("White plays e2e4.")
         to replace it with a fuller description: change both together. *)
      Some
        ( { s with game = Game.apply_unchecked s.game move; rng },
          say [ side mover ^ " plays " ^ Move.to_string move ^ "." ] )

(* [settle s] lets the computer move until it is not its turn, which is at
   most once, since it plays one side. Every function that can make it the
   computer's turn ends here; that is what keeps the invariant in the .mli. *)
let rec settle s =
  if not (computer_to_move s) then (s, nothing)
  else
    match computer_plays s with
    | None -> (s, nothing) (* no legal moves: the game is over *)
    | Some moved -> followed_by moved settle

(* ------------------------------------------------------------------ *)
(* Commands                                                            *)
(* ------------------------------------------------------------------ *)

let play_move s text =
  if is_over s then (s, say [ game_over_message ])
  else
    match Notation.parse (Game.position s.game) text with
    | Error e -> (s, say [ Notation.error_to_string e ])
    | Ok move -> (
        match Engine.play s.game move with
        | Error e ->
            (* Not expected: Notation only returns legal moves, and a
               finished game was caught above. Reported rather than
               hidden. *)
            let reason = String.capitalize_ascii (Engine.error_to_string e) in
            (s, say [ reason ^ "." ])
        | Ok game -> settle { s with game })

(* [undo_until_human game human] takes back moves until one of [human]'s
   has been taken back, so it is [human]'s turn again. [None] when there is
   no such move. The side that made a move is the side to move once it is
   taken back. *)
let rec undo_until_human game human =
  match Game.undo game with
  | None -> None
  | Some earlier ->
      if Color.equal (Game.turn earlier) human then Some earlier
      else undo_until_human earlier human

let undo s =
  let earlier =
    match s.bot with
    | None -> Game.undo s.game
    | Some computer -> undo_until_human s.game (Color.opposite computer)
  in
  match earlier with
  | None -> (s, say [ "There is no move to take back." ])
  | Some game -> ({ s with game }, nothing)

(* Every legal move, one line per piece: "  g1: f3 h3". *)
let list_all_moves s =
  if is_over s then (s, say [ game_over_message ])
  else
    let moves = sorted_legal_moves s in
    let origins =
      List.sort_uniq Square.compare
        (List.map (fun (m : Move.t) -> m.from) moves)
    in
    let line origin =
      let from_here =
        List.filter (fun (m : Move.t) -> Square.equal m.from origin) moves
      in
      "  " ^ Square.to_string origin ^ ": "
      ^ String.concat " " (List.map destination from_here)
    in
    let title = "Legal moves for " ^ side (Game.turn s.game) ^ ":" in
    (s, say [ String.concat "\n" (title :: List.map line origins) ])

(* The moves of the piece on [square]. Only one of the mover's own pieces
   becomes selected, since only its moves can be shown. *)
let list_moves_from s square =
  let name = Square.to_string square in
  let turn = Game.turn s.game in
  match Position.piece_at (Game.position s.game) square with
  | _ when is_over s -> (s, say [ game_over_message ])
  | None -> (s, say [ "There is no piece on " ^ name ^ "." ])
  | Some piece when not (Color.equal piece.color turn) ->
      ( s,
        say
          [
            Printf.sprintf "The %s on %s is not yours: it is %s's turn."
              (Piece.to_string piece) name (side turn);
          ] )
  | Some piece ->
      let moves =
        List.filter
          (fun (m : Move.t) -> Square.equal m.from square)
          (sorted_legal_moves s)
      in
      let message =
        match moves with
        | [] ->
            Printf.sprintf "%s on %s has no legal moves." (piece_name piece)
              name
        | _ ->
            Printf.sprintf "%s on %s can move to %s." (piece_name piece) name
              (String.concat " " (List.map destination moves))
      in
      ({ s with selected = Some square }, say [ message ])

let flip s =
  let perspective = Color.opposite s.perspective in
  ({ s with perspective }, say [ side perspective ^ " is now at the bottom." ])

let switch_style s =
  match s.style with
  | Render.Fancy -> ({ s with style = Render.Plain }, say [ "Plain board." ])
  | Render.Plain -> ({ s with style = Render.Fancy }, say [ "Fancy board." ])

let set_bot s = function
  | None -> ({ s with bot = None }, say [ "The computer has stopped playing." ])
  | Some computer ->
      let human = Color.opposite computer in
      followed_by
        ( { s with bot = Some computer; perspective = human },
          say
            [
              Printf.sprintf "The computer plays %s; you play %s."
                (side computer) (side human);
            ] )
        settle

let set_level s level =
  ( { s with level },
    say [ "The computer now plays at " ^ level_description level ^ "." ] )

let new_game s =
  followed_by ({ s with game = Engine.new_game () }, say [ "New game." ]) settle

let show_fen s = (s, say [ Fen.of_position (Game.position s.game) ])

(* [Command.help] ends with a newline; a message does not. *)
let show_help s =
  let help = Command.help in
  let help =
    if String.ends_with ~suffix:"\n" help then
      String.sub help 0 (String.length help - 1)
    else help
  in
  (s, say [ help ])

(* ------------------------------------------------------------------ *)
(* Public                                                              *)
(* ------------------------------------------------------------------ *)

let create ?(style = Render.Fancy) ?perspective ?bot ?(level = Command.Hard)
    ?rng game =
  let perspective =
    match (perspective, bot) with
    | Some p, _ -> p
    | None, Some computer -> Color.opposite computer
    | None, None -> Color.White
  in
  (* A copy, so the caller's state is never advanced by this session. *)
  let rng =
    match rng with
    | Some rng -> Random.State.copy rng
    | None -> Random.State.make_self_init ()
  in
  settle { game; style; perspective; bot; level; selected = None; rng }

let step s command =
  (* The selection lasts until the next command, unless that command only
     changes how the board is shown. *)
  let cleared = { s with selected = None } in
  match (command : Command.t) with
  | Move text -> play_move cleared text
  | Undo -> undo cleared
  | Moves None -> list_all_moves cleared
  | Moves (Some square) -> list_moves_from cleared square
  | Flip -> flip s
  | Style -> switch_style s
  | Bot computer -> set_bot cleared computer
  | Level level -> set_level cleared level
  | New -> new_game cleared
  | Fen -> show_fen cleared
  | Help -> show_help cleared
  | Save file -> (cleared, act (Save (file, s.game)))
  | Load file -> (cleared, act (Load file))
  | Quit -> (cleared, act Quit)

let handle s line =
  match Command.parse line with
  | Ok command -> step s command
  | Error message -> (s, say [ message ])

let computer_move s =
  let s = { s with selected = None } in
  if is_over s then (s, say [ game_over_message ])
  else
    match computer_plays s with
    | None -> (s, say [ game_over_message ]) (* not expected: see is_over *)
    | Some moved -> followed_by moved settle

let clear_selection s = { s with selected = None }
let load s game = settle { s with game; selected = None }
let game s = s.game
let style s = s.style
let perspective s = s.perspective
let bot s = s.bot
let level s = s.level
let selected s = s.selected
