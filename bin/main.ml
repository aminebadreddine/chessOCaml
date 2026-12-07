(** Terminal entry point: play chess at the prompt.

    This file reads the command line and the player's input, prints, touches
    files through {!Persist}, and chooses the exit status. It decides
    nothing: {!Session} decides what each line does and {!View} what the
    screen shows. See ARCHITECTURE.md.

    Run with no option saying who plays, at a terminal, it first asks who
    plays White and who plays Black: a person or one of the computer's
    strategies.

    {v
    chessOCaml [--plain] [--black] [--bot white|black]
               [--level easy|medium|hard] [--seed N] [--load FILE]
               [--images | --no-images]
    chessOCaml --watch [--white-bot S] [--black-bot S] [--delay SECONDS]
               [--plain] [--black] [--seed N] [--load FILE]
               [--images | --no-images]
    v}

    At a terminal the board is redrawn in place. Where the terminal can
    show pictures (iTerm2, WezTerm, VS Code with images turned on) it is
    drawn large, with pictures of the pieces from {!ChessOCaml_images};
    elsewhere it is the compact board of chess symbols, which the player
    makes bigger by zooming the terminal. [--images] and [--no-images]
    override that guess. *)

open ChessOCaml

(* ------------------------------------------------------------------ *)
(* Command line                                                        *)
(* ------------------------------------------------------------------ *)

type options = {
  style : Render.style;
  perspective : Color.t option;
  bot : Color.t option;
  level : Command.level option;
  seed : int option;
  load : string option;
  watch : bool;
  white_bot : Bot.strategy;
  black_bot : Bot.strategy;
  delay : float;
  images : bool;
}

(* Whether the VS Code user settings file turns on terminal images. It is
   read as text: finding the setting set to true is enough, and a settings
   file that cannot be read counts as off. A project's .vscode/settings.json
   is not read: VS Code only applies it when that folder is the one open,
   which a program cannot tell, and believing it wrongly would draw a board
   with no pieces. *)
let vscode_images_enabled () =
  let home = Option.value (Sys.getenv_opt "HOME") ~default:"" in
  let settings =
    [
      home ^ "/Library/Application Support/Code/User/settings.json";
      home ^ "/.config/Code/User/settings.json";
    ]
  in
  let squeeze s =
    String.concat "" (String.split_on_char ' ' s)
    |> String.split_on_char '\t' |> String.concat ""
  in
  let enabled file =
    match In_channel.with_open_text file In_channel.input_all with
    | exception Sys_error _ -> false
    | text ->
        let text = squeeze text
        and key = "\"terminal.integrated.enableImages\":true" in
        let n = String.length key in
        let rec scan i =
          i + n <= String.length text
          && (String.sub text i n = key || scan (i + 1))
        in
        scan 0
  in
  List.exists enabled settings

(* Terminals that show inline images (iTerm2's protocol): iTerm2 and
   WezTerm always, VS Code's when its settings turn images on. *)
let terminal_shows_images () =
  match Sys.getenv_opt "TERM_PROGRAM" with
  | Some ("iTerm.app" | "WezTerm") -> true
  | Some "vscode" -> vscode_images_enabled ()
  | _ -> false

(* Whether the terminal may draw the filled pawn as an emoji, so the board
   uses the outline pawn instead (see Render). Windows Terminal does: it
   sets WT_SESSION, though WSL does not always pass that on, so any WSL
   session counts too (WSL always sets WSL_DISTRO_NAME). *)
let outline_pawn =
  Sys.win32
  || Sys.getenv_opt "WT_SESSION" <> None
  || Sys.getenv_opt "WSL_DISTRO_NAME" <> None

(* The names --white-bot and --black-bot accept, with the strategy each
   means and how the screen describes it. *)
let strategies =
  [
    ("random", (Bot.Random, "random moves"));
    ("greedy", (Bot.Greedy_capture, "greedy capture"));
    ("avoid", (Bot.Avoid_threats, "avoid threats"));
  ]

let strategy_name strategy =
  List.find_map
    (fun (_, (s, name)) -> if s = strategy then Some name else None)
    strategies
  |> Option.value ~default:"?"

let usage = "Usage: chessOCaml [options]\nPlay chess in the terminal.\n"

(* [read_options ()] is the options on the command line. [Arg] prints the
   usage and exits with status 2 on an unknown or malformed option. *)
let read_options () =
  let plain = ref false in
  let black = ref false in
  let bot = ref None in
  let level = ref None in
  let seed = ref None in
  let load = ref None in
  let watch = ref false in
  let white_bot = ref Bot.Avoid_threats in
  let black_bot = ref Bot.Avoid_threats in
  let delay = ref 0.8 in
  let images = ref (terminal_shows_images ()) in
  (* Choosing a side's strategy only makes sense when watching, so it
     turns watching on. *)
  let strategy_option side =
    Arg.Symbol
      ( List.map fst strategies,
        fun name ->
          watch := true;
          side := fst (List.assoc name strategies) )
  in
  let spec =
    Arg.align
      [
        ("--plain", Arg.Set plain, " Draw the board without color or Unicode");
        ("--black", Arg.Set black, " Show the board from Black's side");
        ( "--bot",
          Arg.Symbol
            ( [ "white"; "black" ],
              fun side ->
                bot :=
                  Some (if side = "white" then Color.White else Color.Black)
            ),
          " Let the computer play this side" );
        ( "--level",
          Arg.Symbol
            ( [ "easy"; "medium"; "hard" ],
              fun name -> level := Command.level_of_string name ),
          " How well the computer plays (hard by default)" );
        ( "--seed",
          Arg.Int (fun n -> seed := Some n),
          "N Make the computer's moves the same on every run" );
        ( "--load",
          Arg.String (fun file -> load := Some file),
          "FILE Start from a saved game" );
        ("--watch", Arg.Set watch, " Watch the computer play both sides");
        ( "--white-bot",
          strategy_option white_bot,
          " How the computer plays White with --watch (default avoid)" );
        ( "--black-bot",
          strategy_option black_bot,
          " How the computer plays Black with --watch (default avoid)" );
        ( "--images",
          Arg.Set images,
          " Draw pieces as pictures (iTerm2, WezTerm, VS Code)" );
        ( "--no-images",
          Arg.Clear images,
          " Draw pieces as symbols, not pictures" );
        ( "--delay",
          Arg.Float (fun d -> delay := d),
          "SECONDS Pause between moves with --watch (default 0.8)" );
      ]
  in
  Arg.parse spec
    (fun extra -> raise (Arg.Bad ("unexpected argument " ^ extra)))
    usage;
  {
    style = (if !plain then Render.Plain else Render.Fancy);
    perspective = (if !black then Some Color.Black else None);
    bot = !bot;
    level = !level;
    seed = !seed;
    load = !load;
    watch = !watch;
    white_bot = !white_bot;
    black_bot = !black_bot;
    delay = !delay;
    images = !images;
  }

(* ------------------------------------------------------------------ *)
(* Output                                                              *)
(* ------------------------------------------------------------------ *)

let print_messages (reply : Session.reply) =
  List.iter print_endline reply.messages

let show s =
  print_newline ();
  print_string (View.render ~outline_pawn s)

(* ------------------------------------------------------------------ *)
(* Actions                                                             *)
(* ------------------------------------------------------------------ *)

(* [carry_out s action] carries out what [Session] cannot, returning the
   session and what to tell the player. *)
let carry_out s (action : Session.action) =
  match action with
  | Save (file, game) -> (
      match Persist.save file game with
      | Ok () -> (s, [ "Saved to " ^ file ^ "." ])
      | Error reason -> (s, [ "Could not save to " ^ file ^ ": " ^ reason ]))
  | Load file -> (
      match Persist.load file with
      | Error reason -> (s, [ "Could not load " ^ file ^ ": " ^ reason ])
      | Ok game ->
          let s, reply = Session.load s game in
          (s, ("Loaded " ^ file ^ ".") :: reply.messages))
  | Quit -> exit 0

(* [respond s line] does what the typed [line] asks: [Session] answers it,
   then the actions it asks for are carried out. The result is the new
   session and everything to tell the player, in order. ("quit" exits here;
   [Session] gives no messages with it, so nothing is lost.) *)
let respond s line =
  let s, reply = Session.handle s line in
  List.fold_left
    (fun (s, messages) action ->
      let s, more = carry_out s action in
      (s, messages @ more))
    (s, reply.messages) reply.actions

(* [lines_of texts] is [texts] with a newline after each. *)
let lines_of texts = String.concat "" (List.map (fun t -> t ^ "\n") texts)

(* ------------------------------------------------------------------ *)
(* The loop                                                            *)
(* ------------------------------------------------------------------ *)

(* Show the board, read a line, carry it out, repeat. The end of input
   (Ctrl-D, or the end of a file piped in) quits like "quit". *)
let rec loop s =
  show s;
  print_string "> ";
  flush stdout;
  match read_line () with
  | exception End_of_file ->
      print_newline ();
      exit 0
  | line ->
      let s, messages = respond s line in
      List.iter print_endline messages;
      loop s

(* Bot against bot. [Session] keeps the invariant that after every step it
   is the human's turn, so it cannot play both sides itself. Instead the
   session plays neither side, and each of the computer's moves is handed to
   it as if typed: it is checked and shown like any other move.

   The screen is redrawn in place, as in A3: each frame is built as one
   string and printed from the top-left corner, so the board stays at the
   top of the terminal. The move list under it has a fixed height, so the
   frame never scrolls. *)

(* Escape codes only make sense on a terminal. Piped into a file or a test,
   the frames are printed one after another instead. *)
let on_terminal = Unix.isatty Unix.stdout

(* A screen in three parts: the board as text, pictures of the pieces to
   draw over it (or [""]), and everything below the board. *)
type frame = { board : string; images : string; below : string }

(* [lines_in s] is how many lines [s] takes, counting its newlines. *)
let lines_in s =
  String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 s

(* Move the cursor home, draw the frame clearing the rest of each line, then
   clear anything left below it from the previous frame. Overwriting rather
   than clearing first keeps the redraw from flickering. The pictures go
   on before the text below the board, so that if that text runs past the
   bottom of the screen they scroll up with the board. *)
let draw { board; images; below } =
  if on_terminal then (
    let write text =
      print_string (String.concat "\027[K\n" (String.split_on_char '\n' text))
    in
    print_string "\027[H";
    (* Erasing each board line before rewriting it also clears any picture
       on it, in terminals that tie pictures to the cells they cover. *)
    print_string
      (String.concat "\n"
         (List.map (fun line -> "\027[2K" ^ line)
            (String.split_on_char '\n' board)));
    print_string images;
    Printf.printf "\027[%d;1H" (lines_in board + 1);
    write below;
    print_string "\027[J")
  else print_string (board ^ below ^ "\n");
  flush stdout

(* The terminal's height and width, or [None] when it cannot be asked,
   as when the output is not a terminal. *)
let terminal_size () =
  match Unix.open_process_in "stty size 2>/dev/null </dev/tty" with
  | exception Unix.Unix_error _ -> None
  | ic -> (
      let line = try Some (input_line ic) with End_of_file -> None in
      ignore (Unix.close_process_in ic);
      match Option.map (String.split_on_char ' ') line with
      | Some [ rows; cols ] -> (
          match (int_of_string_opt rows, int_of_string_opt cols) with
          | Some r, Some c -> Some (r, c)
          | _ -> None)
      | _ -> None)

(* Lines the frame needs besides the board and the move list: the status
   line, the line saying who plays how, the blank line after them, and one
   spare so the cursor never pushes the frame up. *)
let frame_extra = 4
let min_move_rows = 0

(* Lines the compact board takes: eight ranks and the file letters. *)
let compact_lines = 9

let zoom_tip =
  "Tip: Ctrl and + (Cmd and + on a Mac) make the board and pieces bigger."

(* The compact board, titled, with the zoom tip while the window has room
   for a board twice as tall; and the lines left after it and [reserve]
   in a window [rows] tall. [reserve] counts the title. *)
let compact_board ~reserve ~rows s =
  let tip = rows >= (2 * compact_lines) + reserve + 1 in
  let board =
    "chessOCaml\n"
    ^ Render.ascii ~style:(Session.style s)
        ~perspective:(Session.perspective s)
        ~highlights:(View.highlights s) ~outline_pawn
        (Game.board (Session.game s))
    ^ if tip then zoom_tip ^ "\n" else ""
  in
  (* The title is counted twice, as a line of [board] and in [reserve],
     so one of the two is taken back. [picture_board] counts the board as
     its [8 * size] lines alone, so it has no such correction. *)
  (board, "", rows - (lines_in board - 1) - reserve)

(* The large board with pictures of the pieces, as big as fits a window
   [rows] by [cols] leaving [reserve] lines, which count the title; or
   [None] if even the smallest does not fit. *)
let picture_board ~reserve ~rows ~cols s =
  let fits size =
    (8 * size) + reserve <= rows && 8 * ((2 * size) + 1) <= cols
  in
  let sizes =
    List.init
      (Render.max_square_size - Render.min_square_size + 1)
      (fun i -> Render.max_square_size - i)
  in
  match List.find_opt fits sizes with
  | None -> None
  | Some size ->
      let perspective = Session.perspective s
      and pieces = Game.board (Session.game s) in
      let board =
        "chessOCaml\n"
        ^ Render.square_board ~size ~perspective
            ~highlights:(View.highlights s) ~glyphs:false pieces
      and images =
        ChessOCaml_images.Piece_images.draw ~size ~perspective
          ~highlights:(View.highlights s) ~top:2 pieces
      in
      Some (board, images, rows - (8 * size) - reserve)

(* [board_frame ~reserve options s] is the board for [s] at a terminal,
   leaving [reserve] lines free below it, with its pictures; or [None]
   when there is no terminal, or with --plain. Also returns the lines left
   after the board and the reserve.

   With pictures, the board is as large as the window allows, since a
   picture fills its square at any size. Without them, or when even the
   smallest picture board does not fit, each piece is a chess symbol, one
   character, which a program cannot make bigger: in a large square it
   looks lost. So the board is the compact one, where each symbol fills
   its square, and the player zooms the terminal to make board and pieces
   bigger together. The zoom tip shows while the window has room for a
   board twice as tall, and goes once it has been zoomed.

   A title line goes above the board. Besides naming the program, it keeps
   the board off the terminal's first line, which VS Code covers with the
   command that started the program ("sticky scroll"). *)
let board_frame ~reserve (options : options) s =
  let dims = if on_terminal then terminal_size () else None in
  match dims with
  | Some (rows, cols) when Session.style s <> Render.Plain -> (
      let reserve = reserve + 1 (* the title *) in
      let pictures =
        if options.images then picture_board ~reserve ~rows ~cols s else None
      in
      match pictures with
      | Some frame -> Some frame
      | None -> Some (compact_board ~reserve ~rows s))
  | _ -> None

(* One screen: the board, then the status line, then as many moves as the
   rest of the terminal holds; see [board_frame] for which board. With
   --plain, or when the output is not a terminal, it is the small board
   without a title, and the list is 12 moves at most off a terminal. *)
let watch_frame ?(all_moves = false) options s =
  (* While the game is on, the moves that fit; once it is over, all of
     them, running on below the screen to be scrolled through. *)
  let moves rows =
    if all_moves then lines_of (View.move_list s)
    else if rows < 2 then ""
    else lines_of (View.move_list ~max_rows:rows s)
  in
  let matchup =
    Printf.sprintf "White: %s. Black: %s.\n"
      (strategy_name options.white_bot)
      (strategy_name options.black_bot)
  in
  let small rows =
    (* The small board is ten lines with its status line. *)
    let move_rows =
      match rows with Some rows -> rows - 10 - frame_extra | None -> 12
    in
    {
      board = View.render ~outline_pawn s;
      images = "";
      below = matchup ^ "\n" ^ moves move_rows;
    }
  in
  match board_frame ~reserve:(frame_extra + min_move_rows) options s with
  | Some (board, images, move_rows) ->
      {
        board;
        images;
        below = View.status_line s ^ "\n" ^ matchup ^ "\n" ^ moves move_rows;
      }
  | None ->
      let rows =
        if on_terminal then Option.map fst (terminal_size ()) else None
      in
      small rows

(* [with_screen run] clears the screen and hides the cursor while [run ()]
   executes, then shows the cursor again, even after Ctrl-C. *)
let with_screen run =
  if not on_terminal then run ()
  else (
    Sys.catch_break true;
    print_string "\027[2J\027[?25l";
    Fun.protect
      ~finally:(fun () ->
        print_string "\027[?25h";
        flush stdout)
      (fun () -> try run () with Sys.Break -> ()))

let rec watch options s rng =
  let game = Session.game s in
  let over = Status.is_over (Engine.status game) in
  draw (watch_frame ~all_moves:over options s);
  if not over then
    let strategy =
      match Game.turn game with
      | Color.White -> options.white_bot
      | Color.Black -> options.black_bot
    in
    match Bot.choose ~strategy ~rng game with
    | None -> ()
    | Some move ->
        let s', reply = Session.step s (Command.Move (Move.to_string move)) in
        if Game.ply (Session.game s') = Game.ply game then
          (* Not expected: [Bot.choose] returns a legal move. Stop rather
             than redraw the same board forever. *)
          print_endline
            (String.concat " " ("The game stopped:" :: reply.messages))
        else (
          Unix.sleepf (Float.max 0. options.delay);
          watch options s' rng)

(* A game at the prompt, for someone at a terminal: the same board as
   watching, redrawn in place after every command, with the moves, any
   messages and the prompt under it. *)
let rec play (options : options) s messages =
  (* status, blank, messages, prompt, and a spare line *)
  let reserve = 4 + List.length messages in
  let tail = lines_of messages in
  let frame =
    match board_frame ~reserve options s with
    | Some (board, images, move_rows) ->
        let moves =
          if move_rows < 2 then ""
          else lines_of (View.move_list ~max_rows:move_rows s)
        in
        { board; images; below = View.status_line s ^ "\n\n" ^ moves ^ tail }
    | None ->
        { board = View.render ~outline_pawn s; images = ""; below = "\n" ^ tail }
  in
  draw frame;
  print_string "> ";
  flush stdout;
  match read_line () with
  | exception End_of_file ->
      print_newline ();
      exit 0
  | line ->
      let s, messages = respond s line in
      play options s messages

let starting_game options =
  match options.load with
  | None -> Engine.new_game ()
  | Some file -> (
      match Persist.load file with
      | Ok game -> game
      | Error reason ->
          prerr_endline ("Could not load " ^ file ^ ": " ^ reason);
          exit 1)

(* ------------------------------------------------------------------ *)
(* Choosing the players                                                *)
(* ------------------------------------------------------------------ *)

type player = Human | Computer of Command.level

let player_choices =
  [
    ("You", Human);
    ("Computer, easy: random moves", Computer Command.Easy);
    ("Computer, medium: grabs material", Computer Command.Medium);
    ("Computer, hard: careful, safe captures", Computer Command.Hard);
  ]

(* How the computer plays at each level, matching [Session]'s levels, for
   watching two computers. *)
let strategy_of_level : Command.level -> Bot.strategy = function
  | Easy -> Bot.Random
  | Medium -> Bot.Greedy_capture
  | Hard -> Bot.Avoid_threats

(* [ask_player color] asks who plays [color] until the answer is one of the
   numbered choices. The end of input quits, as it does at the move
   prompt. *)
let rec ask_player color =
  Printf.printf "Who plays %s?\n"
    (String.capitalize_ascii (Color.to_string color));
  List.iteri
    (fun i (name, _) -> Printf.printf "  %d. %s\n" (i + 1) name)
    player_choices;
  print_string "> ";
  flush stdout;
  match read_line () with
  | exception End_of_file ->
      print_newline ();
      exit 0
  | answer -> (
      match int_of_string_opt (String.trim answer) with
      | Some n when n >= 1 && n <= List.length player_choices ->
          print_newline ();
          snd (List.nth player_choices (n - 1))
      | _ ->
          Printf.printf "Type a number from 1 to %d.\n\n"
            (List.length player_choices);
          ask_player color)

(* The questions are asked only of someone at a terminal who gave no
   option saying who plays, so scripts and piped input start at once. *)
let should_ask options =
  Unix.isatty Unix.stdin && on_terminal && (not options.watch)
  && options.bot = None && options.level = None

(* ------------------------------------------------------------------ *)
(* Starting                                                            *)
(* ------------------------------------------------------------------ *)

let seeded options =
  Option.map (fun n -> Random.State.make [| n |]) options.seed

(* A game at the prompt: two people, or one against the computer. *)
let play_game options ?bot ?level game =
  let s, reply =
    Session.create ~style:options.style ?perspective:options.perspective
      ?bot ?level ?rng:(seeded options) game
  in
  let welcome = "Type a move such as e2e4, or help for the commands." in
  if on_terminal && Unix.isatty Unix.stdin && options.style <> Render.Plain
  then (
    print_string "\027[2J";
    play options s (welcome :: reply.messages))
  else (
    print_endline welcome;
    print_messages reply;
    loop s)

(* The computer against itself, redrawn in place. *)
let watch_game options game =
  let s, _ =
    Session.create ~style:options.style ?perspective:options.perspective
      game
  in
  let rng =
    match seeded options with
    | Some rng -> rng
    | None -> Random.State.make_self_init ()
  in
  with_screen (fun () -> watch options s rng)

let () =
  let options = read_options () in
  if options.watch && options.bot <> None then (
    prerr_endline "--watch and --bot cannot be used together.";
    exit 2);
  let game = starting_game options in
  if should_ask options then
    let white = ask_player Color.White in
    let black = ask_player Color.Black in
    match (white, black) with
    | Human, Human -> play_game options game
    | Human, Computer level -> play_game options ~bot:Color.Black ~level game
    | Computer level, Human -> play_game options ~bot:Color.White ~level game
    | Computer w, Computer b ->
        watch_game
          {
            options with
            white_bot = strategy_of_level w;
            black_bot = strategy_of_level b;
          }
          game
  else if options.watch then watch_game options game
  else play_game options ?bot:options.bot ?level:options.level game
