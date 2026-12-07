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

let computer = select "computer"
let level = select "level"

let set_text el text = el##.textContent := Js.some (Js.string text)

let show el visible =
  el##.style##.display := Js.string (if visible then "" else "none")

(* Newest messages first, so the latest reply is at the top. *)
let add_to_log messages =
  if messages <> [] then
    let old = Js.Opt.case log##.textContent (fun () -> "") Js.to_string in
    set_text log (String.concat "\n" messages ^ "\n" ^ old)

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
let computer_key = "chessOCaml.computer"
let level_key = "chessOCaml.level"
let perspective_key = "chessOCaml.perspective"

let color_to_string = Color.to_string

let color_of_string = function
  | "white" -> Some Color.White
  | "black" -> Some Color.Black
  | _ -> None

(* ------------------------------------------------------------------ *)
(* The game                                                            *)
(* ------------------------------------------------------------------ *)

(* The game in progress, as the last visit left it, or a new one. *)
let starting_session () =
  let bot = Option.bind (fetch computer_key) color_of_string in
  let perspective = Option.bind (fetch perspective_key) color_of_string in
  let level = Option.bind (fetch level_key) Command.level_of_string in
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
   so there is time to see it. Storage keeps "both" under the computer's
   key, which [color_of_string] reads as no side. *)
let watching = ref (fetch computer_key = Some "both")
let next_move : Dom_html.timeout_id_safe option ref = ref None

(* The pause before each move while watching, the terminal's default. *)
let watch_delay_ms = 800.

(* What the "Computer plays" dropdown shows, and what storage keeps. *)
let computer_choice s =
  if !watching then "both"
  else
    match Session.bot s with
    | Some c -> color_to_string c
    | None -> "off"

(* Keep the game in progress and its settings, for the next visit. *)
let remember s =
  ignore (store current_game_key (Persist.to_string (Session.game s)));
  ignore (store computer_key (computer_choice s));
  ignore (store perspective_key (color_to_string (Session.perspective s)));
  ignore (store level_key (Command.level_to_string (Session.level s)))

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
  computer##.value := Js.string (computer_choice s);
  level##.value := Js.string (Command.level_to_string (Session.level s));
  show promotion (!pending_promotion <> None)

(* [perform s action] carries out what Session cannot, as bin/main.ml does,
   with local storage in place of files. *)
let perform s (action : Session.action) =
  match action with
  | Save (name, game) ->
      if store (saved_game_key name) (Persist.to_string game) then
        add_to_log [ "Saved in this browser as " ^ name ^ "." ]
      else add_to_log [ "This browser would not save the game." ];
      s
  | Load name -> (
      match fetch (saved_game_key name) with
      | None ->
          add_to_log [ "No game is saved in this browser as " ^ name ^ "." ];
          s
      | Some text -> (
          match Persist.of_string text with
          | Error reason ->
              add_to_log [ "Could not load " ^ name ^ ": " ^ reason ];
              s
          | Ok game ->
              let s, reply = Session.load s game in
              add_to_log (("Loaded " ^ name ^ ".") :: reply.messages);
              s))
  | Quit ->
      add_to_log [ "Close the tab to quit." ];
      s

let game_over s = Status.is_over (Engine.status (Session.game s))

(* Every change to the game goes through here, the computer's moves while
   watching included. *)
let rec carry_out (s, (reply : Session.reply)) =
  pending_promotion := None;
  add_to_log reply.messages;
  let s = List.fold_left perform s reply.actions in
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
  if !watching && not (game_over !session) then
    next_move :=
      Some
        (Dom_html.setTimeout
           (fun () ->
             next_move := None;
             carry_out (Session.computer_move !session))
           watch_delay_ms)

(* Any "bot" command, typed or chosen in the dropdown, says who the
   computer plays now, so it ends watching. *)
let step command =
  (match (command : Command.t) with
  | Bot _ -> watching := false
  | _ -> ());
  carry_out (Session.step !session command)

(* A line that is not a command is left to Session, so its explanation of
   what is wrong is the same as in the terminal. *)
let run line =
  match Command.parse line with
  | Ok command -> step command
  | Error _ -> carry_out (Session.handle !session line)

let watching_message s =
  "The computer plays both sides. Choose nobody, White or Black under \
   Computer plays to take over."
  ^ if game_over s then " This game is over: press New game to watch one."
    else ""

(* The computer's own side is turned off, so that only the timer moves. *)
let watch () =
  let s, _ = Session.step !session (Command.Bot None) in
  watching := true;
  carry_out (s, { messages = [ watching_message s ]; actions = [] })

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
  if !watching then add_to_log [ watching_message !session ]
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

(* The dropdown's values are the words "bot" takes, white, black and off,
   and "both", which only this page offers. *)
let on_computer_change () =
  match Js.to_string computer##.value with
  | "both" -> watch ()
  | side -> run ("bot " ^ side)

(* Likewise, the level dropdown's values are the words "level" takes. *)
let on_level_change () = run ("level " ^ Js.to_string level##.value)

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
  computer##.onchange :=
    Dom_html.handler (fun _ ->
        on_computer_change ();
        Js._true);
  level##.onchange :=
    Dom_html.handler (fun _ ->
        on_level_change ();
        Js._true);
  command##.onkeydown :=
    Dom_html.handler (fun event ->
        if event##.keyCode = 13 then (
          let line = Js.to_string command##.value in
          command##.value := Js.string "";
          run line);
        Js._true);
  add_to_log
    ("Click a piece to see its moves, then a highlighted square to move \
      there."
    :: opening_messages
    @ if !watching then [ watching_message !session ] else []);
  remember !session;
  redraw ();
  keep_watching ()
