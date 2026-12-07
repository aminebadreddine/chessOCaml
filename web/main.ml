(** The browser version of the game, compiled to JavaScript by js_of_ocaml.

    The board is drawn by {!Render.svg} and played by clicking: a piece to
    see its moves, then a highlighted square to move there. A side panel has
    the status, buttons, the computer's side and level, the move list and
    messages, and a text box takes the same moves and commands as the
    terminal. The computer can also play both sides, pausing between moves,
    for watching it play itself.

    Like [bin/main.ml], this file decides nothing. {!Click} decides what a
    click means, {!Session} what a command does, and {!View} how the game
    reads. Every button is a command Session already understands. This file
    only listens to the page, shows the results, and keeps games in the
    browser's local storage, where the terminal version uses files. *)

open Js_of_ocaml
open ChessOCaml

(* ------------------------------------------------------------------ *)
(* The page                                                            *)
(* ------------------------------------------------------------------ *)

let element id =
  Js.Opt.get
    (Dom_html.document##getElementById (Js.string id))
    (fun () -> failwith ("index.html has no element with id " ^ id))

let board = element "board"
let panel = element "panel"
let status = element "status"
let moves = element "moves"
let log = element "log"
let promotion = element "promotion"
let load_button = element "load"

let command =
  Js.Opt.get
    (Dom_html.CoerceTo.input (element "command"))
    (fun () -> failwith "#command is not an input")

let select id =
  Js.Opt.get
    (Dom_html.CoerceTo.select (element id))
    (fun () -> failwith ("#" ^ id ^ " is not a select"))

let white_select = select "white-player"
let black_select = select "black-player"

let set_text el text = el##.textContent := Js.some (Js.string text)

let show el visible =
  el##.style##.display := Js.string (if visible then "" else "none")

(* The messages box shows what the latest action did, replacing what was
   there: the move list already keeps the game's history. An action with
   nothing to say, such as selecting a piece, leaves the last message. *)
let show_messages messages =
  if messages <> [] then set_text log (String.concat "\n" messages)

(* [attribute name node] is the value of attribute [name] on [node] or its
   nearest ancestor that has it. A click on the board lands on a square's
   <rect>, whose group carries data-square. *)
let rec attribute name (node : Dom.node Js.t) =
  match Js.Opt.to_option (Dom.CoerceTo.element node) with
  | None -> None
  | Some el -> (
      match Js.Opt.to_option (el##getAttribute (Js.string name)) with
      | Some value -> Some (Js.to_string value)
      | None -> Js.Opt.case node##.parentNode (fun () -> None) (attribute name))

let clicked_attribute name (event : Dom_html.mouseEvent Js.t) =
  match Js.Opt.to_option event##.target with
  | None -> None
  | Some target -> attribute name (target :> Dom.node Js.t)

(* ------------------------------------------------------------------ *)
(* Local storage                                                       *)
(* ------------------------------------------------------------------ *)

(* What the terminal keeps in files, the browser keeps in local storage:
   saved games under "chessOCaml.save.<name>", in the format Persist
   writes, and the game in progress with its settings, so a refresh does
   not lose it. Storage can be missing or refuse writes (private browsing,
   a full quota); the game then simply is not kept. *)
let storage = Js.Optdef.to_option Dom_html.window##.localStorage

let store key value =
  match storage with
  | None -> false
  | Some st -> (
      try
        st##setItem (Js.string key) (Js.string value);
        true
      with _ -> false)

let fetch key =
  match storage with
  | None -> None
  | Some st ->
      Option.map Js.to_string (Js.Opt.to_option (st##getItem (Js.string key)))

let saved_game_key name = "chessOCaml.save." ^ name
let current_game_key = "chessOCaml.current"
let white_key = "chessOCaml.white"
let black_key = "chessOCaml.black"
let perspective_key = "chessOCaml.perspective"

(* Before each side had its own dropdown, storage kept which side the
   computer played and one level. They are still read, so a page saved then
   opens with the same players. *)
let old_computer_key = "chessOCaml.computer"
let old_level_key = "chessOCaml.level"

let color_to_string = Color.to_string

let color_of_string = function
  | "white" -> Some Color.White
  | "black" -> Some Color.Black
  | _ -> None

(* ------------------------------------------------------------------ *)
(* Players                                                             *)
(* ------------------------------------------------------------------ *)

(* Who plays a side: you, clicking, or the computer at a level. The
   dropdowns' values are "manual" and the words "level" takes. *)
type player = Manual | Computer of Command.level

let player_to_string = function
  | Manual -> "manual"
  | Computer level -> Command.level_to_string level

let player_of_string = function
  | "manual" -> Some Manual
  | word -> Option.map (fun l -> Computer l) (Command.level_of_string word)

(* The players the last visit left, or a person on each side. *)
let stored_players () =
  match
    ( Option.bind (fetch white_key) player_of_string,
      Option.bind (fetch black_key) player_of_string )
  with
  | Some white, Some black -> (white, black)
  | _ -> (
      let level =
        Option.value ~default:Command.Hard
          (Option.bind (fetch old_level_key) Command.level_of_string)
      in
      match fetch old_computer_key with
      | Some "white" -> (Computer level, Manual)
      | Some "black" -> (Manual, Computer level)
      | Some "both" -> (Computer level, Computer level)
      | _ -> (Manual, Manual))

(* ------------------------------------------------------------------ *)
(* The game                                                            *)
(* ------------------------------------------------------------------ *)

(* What Session is told about the players: the side it plays and its level.
   With the computer on both sides Session plays neither, and this file
   asks it for each move. *)
let session_settings = function
  | Manual, Manual -> (None, None)
  | Computer level, Manual -> (Some Color.White, Some level)
  | Manual, Computer level -> (Some Color.Black, Some level)
  | Computer _, Computer _ -> (None, None)

(* The game in progress, as the last visit left it, or a new one. *)
let starting_session () =
  let bot, level = session_settings (stored_players ()) in
  let perspective = Option.bind (fetch perspective_key) color_of_string in
  let game, note =
    match fetch current_game_key with
    | None -> (Engine.new_game (), [])
    | Some text -> (
        match Persist.of_string text with
        | Ok game -> (game, [ "Restored the game from your last visit." ])
        | Error _ ->
            ( Engine.new_game (),
              [ "The game from your last visit could not be restored." ] ))
  in
  let s, reply =
    Session.create ~style:Render.Plain ?perspective ?bot ?level game
  in
  (s, note @ reply.messages)

(* The mutable state, all of it: the session being played, a promotion
   waiting for its piece, and whether the computer is playing both sides,
   with the timer for its next move. Session itself is a value; this is the
   browser's equivalent of the terminal loop's argument. *)
let session, opening_messages =
  let s, messages = starting_session () in
  (ref s, messages)

let pending_promotion : (Square.t * Square.t) option ref = ref None

(* While watching, the session's own computer is off ([Session.bot] is
   [None]) and this file asks for each move with [Session.computer_move],
   so there is time to see it. This holds the level each side plays at. *)
let watching : (Command.level * Command.level) option ref =
  ref
    (match stored_players () with
    | Computer white, Computer black -> Some (white, black)
    | _ -> None)

let next_move : Dom_html.timeout_id_safe option ref = ref None

(* The pause before each move while watching, the terminal's default. *)
let watch_delay_ms = 800.

(* Who plays each side now. Unless watching, Session knows: a typed "bot"
   or "level" command changes the dropdowns too. *)
let players s =
  match !watching with
  | Some (white, black) -> (Computer white, Computer black)
  | None -> (
      match Session.bot s with
      | Some Color.White -> (Computer (Session.level s), Manual)
      | Some Color.Black -> (Manual, Computer (Session.level s))
      | None -> (Manual, Manual))

(* Keep the game in progress and its settings, for the next visit. *)
let remember s =
  let white, black = players s in
  ignore (store current_game_key (Persist.to_string (Session.game s)));
  ignore (store white_key (player_to_string white));
  ignore (store black_key (player_to_string black));
  ignore (store perspective_key (color_to_string (Session.perspective s)))

(* The SVG comes from Render, which generates every name and number in it,
   so setting it as HTML cannot inject anything typed by the player. *)
let redraw () =
  let s = !session in
  board##.innerHTML
  := Js.string
       (Render.svg ~perspective:(Session.perspective s)
          ~highlights:(View.highlights s)
          (Game.board (Session.game s)));
  set_text status (View.status_line s);
  set_text moves (String.concat "\n" (View.move_list s));
  (* Keep the latest move in view. *)
  moves##.scrollTop := Js.number_of_float (float_of_int moves##.scrollHeight);
  let white, black = players s in
  white_select##.value := Js.string (player_to_string white);
  black_select##.value := Js.string (player_to_string black);
  show promotion (!pending_promotion <> None)

(* [perform s action] carries out what Session cannot, as bin/main.ml does,
   with local storage in place of files. *)
let perform s (action : Session.action) =
  match action with
  | Save (name, game) ->
      if store (saved_game_key name) (Persist.to_string game) then
        (s, [ "Saved in this browser as " ^ name ^ "." ])
      else (s, [ "This browser would not save the game." ])
  | Load name -> (
      match fetch (saved_game_key name) with
      | None -> (s, [ "No game is saved in this browser as " ^ name ^ "." ])
      | Some text -> (
          match Persist.of_string text with
          | Error reason -> (s, [ "Could not load " ^ name ^ ": " ^ reason ])
          | Ok game ->
              let s, reply = Session.load s game in
              (s, ("Loaded " ^ name ^ ".") :: reply.messages)))
  | Quit -> (s, [ "Close the tab to quit." ])

let game_over s = Status.is_over (Engine.status (Session.game s))

(* Who made a move by [color], for a message: "You" against the computer,
   the side's name between two people, and the side with its level for the
   computer. *)
let mover s color =
  let side = String.capitalize_ascii (Color.to_string color) in
  let white, black = players s in
  let player, other =
    match color with
    | Color.White -> (white, black)
    | Color.Black -> (black, white)
  in
  match (player, other) with
  | Computer level, _ ->
      Printf.sprintf "%s (%s)" side
        (String.capitalize_ascii (Command.level_to_string level))
  | Manual, Computer _ -> "You"
  | Manual, Manual -> side

let rec take n = function
  | x :: rest when n > 0 -> x :: take (n - 1) rest
  | _ -> []

let is_prefix shorter longer =
  List.length shorter <= List.length longer
  && List.for_all2 Move.equal shorter (take (List.length shorter) longer)

(* What changed between two sessions, as sentences: each move played, in
   order, or the moves taken back by an undo. A new or loaded game is
   neither, and Session's own message says what happened. *)
let move_messages before after =
  let old_moves = Game.moves (Session.game before)
  and new_moves = Game.moves (Session.game after) in
  let added = List.length new_moves - List.length old_moves in
  if added > 0 && is_prefix old_moves new_moves then
    List.rev_map
      (fun (pos, move) ->
        mover after (Position.turn pos) ^ " played "
        ^ View.describe_move pos move)
      (take added (Game.history (Session.game after)))
  else if added < 0 && is_prefix new_moves old_moves then
    let undone =
      List.rev_map
        (fun (pos, move) -> Notation.to_san pos move)
        (take (-added) (Game.history (Session.game before)))
    in
    [ "Took back " ^ String.concat ", " undone ^ "." ]
  else []

(* Session reports the computer's moves as "Black plays g8f6." (see
   [computer_plays] in session.ml, which points back here); the move
   descriptions say the same, better, so those lines are left out. *)
let is_move_report line =
  let ends_with_dot =
    String.length line > 0 && line.[String.length line - 1] = '.'
  in
  match String.split_on_char ' ' line with
  | [ ("White" | "Black"); "plays"; move ] when ends_with_dot ->
      Move.of_string (String.sub move 0 (String.length move - 1)) <> None
  | _ -> false

(* How the game ended, the moment it ends. *)
let ending_messages before after =
  if game_over after && not (game_over before) then
    [ View.status_line after ^ " Press New game to play again." ]
  else []

(* Every change to the game goes through here, the computer's moves while
   watching included. [~new_game] marks a new game: like a loaded one, it
   replaces the game rather than adding or taking back moves, even when the
   move lists happen to line up, and Session's own message says what
   happened, so the moves are not described. *)
let rec carry_out ?(new_game = false) (s, (reply : Session.reply)) =
  pending_promotion := None;
  let before = !session in
  let loaded =
    List.exists
      (function Session.Load _ -> true | _ -> false)
      reply.actions
  in
  let s, results =
    List.fold_left
      (fun (s, acc) action ->
        let s, more = perform s action in
        (s, acc @ more))
      (s, []) reply.actions
  in
  show_messages
    (List.filter (fun m -> not (is_move_report m)) reply.messages
    @ results
    @ (if new_game || loaded then [] else move_messages before s)
    @ ending_messages before s);
  session := s;
  remember s;
  redraw ();
  keep_watching ()

(* While watching, the computer's next move is one timer away. Every change
   starts the timer again, so after New game, Undo or Load the computer
   waits before playing on. When the game ends no timer is set; New game
   starts the next one. *)
and keep_watching () =
  Option.iter Dom_html.clearTimeout !next_move;
  next_move := None;
  match !watching with
  | Some (white, black) when not (game_over !session) ->
      next_move :=
        Some
          (Dom_html.setTimeout
             (fun () ->
               next_move := None;
               (* Each side plays at its own level: Session has one, so it
                  is set for the side to move, quietly, before each move. *)
               let level =
                 match Game.turn (Session.game !session) with
                 | Color.White -> white
                 | Color.Black -> black
               in
               let s, _ = Session.step !session (Command.Level level) in
               carry_out (Session.computer_move s))
             watch_delay_ms)
  | _ -> ()

(* A typed "bot" command says who the computer plays now, so it ends
   watching. Flipping says nothing: the board turning is message enough. *)
let step command =
  (match (command : Command.t) with
  | Bot _ -> watching := None
  | _ -> ());
  let s, reply = Session.step !session command in
  match command with
  | Flip -> carry_out (s, { reply with messages = [] })
  | New -> carry_out ~new_game:true (s, reply)
  | _ -> carry_out (s, reply)

(* A line that is not a command is left to Session, so its explanation of
   what is wrong is the same as in the terminal. *)
let run line =
  match Command.parse line with
  | Ok command -> step command
  | Error _ -> carry_out (Session.handle !session line)

let watching_message s =
  "The computer plays both sides. Set White or Black to Manual to take \
   over."
  ^ if game_over s then " This game is over: press New game to watch one."
    else ""

(* Set the players from the two dropdowns. With one computer side, Session
   plays it at its level and says so; with two, Session's own computer is
   turned off, so that only the timer moves. *)
let set_players white black =
  let quietly s command = fst (Session.step s command) in
  match (white, black) with
  | Computer w, Computer b ->
      let s = quietly !session (Command.Bot None) in
      watching := Some (w, b);
      carry_out (s, { messages = [ watching_message s ]; actions = [] })
  | players ->
      watching := None;
      let bot, level = session_settings players in
      let s =
        Option.fold ~none:!session
          ~some:(fun l -> quietly !session (Command.Level l))
          level
      in
      session := s;
      carry_out (Session.step s (Command.Bot bot))

(* When a click selects a piece that can move, the highlighted squares
   already show where, so Session's "can move to" message is left out of
   the log. Every other message is kept: why nothing was selected (an empty
   square, the other side's piece, a finished game), and that the selected
   piece has no legal moves, since then nothing lights up. *)
let select square =
  let s, reply = Session.step !session (Command.Moves (Some square)) in
  let has_targets =
    List.exists (fun (_, h) -> h = Render.Target) (View.highlights s)
  in
  if Option.equal Square.equal (Session.selected s) (Some square) && has_targets
  then carry_out (s, { reply with messages = [] })
  else carry_out (s, reply)

(* The picker's buttons show the pieces as the board draws them (the knight
   as a camel), in the color of the side promoting. *)
let draw_promotion_buttons color =
  List.iter
    (fun letter ->
      let button =
        Js.Opt.get
          (promotion##querySelector
             (Js.string (Printf.sprintf "[data-piece=\"%c\"]" letter)))
          (fun () -> failwith "a promotion button is missing")
      in
      Option.iter
        (fun kind ->
          button##.innerHTML
          := Js.string (Render.piece_svg (Piece.make color kind)))
        (Piece.kind_of_char letter))
    [ 'q'; 'r'; 'b'; 'n' ]

(* While watching, a click would at most select a piece, and the next
   computer move would clear it, so it only explains. *)
let on_square square =
  if !watching <> None then show_messages [ watching_message !session ]
  else
    match Click.on_square !session square with
    | Click.Do (Command.Moves (Some square)) -> select square
    | Click.Do command -> step command
    | Click.Deselect ->
        session := Session.clear_selection !session;
        redraw ()
    | Click.Choose_promotion (from, to_) ->
        pending_promotion := Some (from, to_);
        draw_promotion_buttons (Game.turn (Session.game !session));
        redraw ()

(* A promotion button carries data-piece="q", "r", "b" or "n". *)
let on_promotion piece =
  match !pending_promotion with
  | None -> ()
  | Some (from, to_) ->
      let move = Square.to_string from ^ Square.to_string to_ ^ piece in
      step (Command.Move move)

let on_players_change () =
  let chosen select =
    Option.value ~default:Manual
      (player_of_string (Js.to_string select##.value))
  in
  set_players (chosen white_select) (chosen black_select)

(* ------------------------------------------------------------------ *)
(* Start                                                               *)
(* ------------------------------------------------------------------ *)

let () =
  (* "load" needs a file name; the button loads the default one, the same
     file "save" writes when none is named. *)
  load_button##setAttribute (Js.string "data-command")
    (Js.string ("load " ^ Command.default_save_file));
  board##.onclick :=
    Dom_html.handler (fun event ->
        (match clicked_attribute "data-square" event with
        | Some name -> Option.iter on_square (Square.of_string name)
        | None -> ());
        Js._true);
  promotion##.onclick :=
    Dom_html.handler (fun event ->
        Option.iter on_promotion (clicked_attribute "data-piece" event);
        Js._true);
  panel##.onclick :=
    Dom_html.handler (fun event ->
        Option.iter run (clicked_attribute "data-command" event);
        Js._true);
  List.iter
    (fun select ->
      select##.onchange :=
        Dom_html.handler (fun _ ->
            on_players_change ();
            Js._true))
    [ white_select; black_select ];
  command##.onkeydown :=
    Dom_html.handler (fun event ->
        if event##.keyCode = 13 then (
          let line = Js.to_string command##.value in
          command##.value := Js.string "";
          run line);
        Js._true);
  show_messages
    ("Click a piece to see its moves, then a highlighted square to move \
      there."
    :: opening_messages
    @ if !watching <> None then [ watching_message !session ] else []);
  remember !session;
  redraw ();
  keep_watching ()
