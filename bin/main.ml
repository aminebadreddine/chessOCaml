(** Terminal entry point: play chess at the prompt.

    This file reads the command line and the player's input, prints, touches
    files through {!Persist}, and chooses the exit status. It decides
    nothing: {!Session} decides what each line does and {!View} what the
    screen shows. See ARCHITECTURE.md.

    {v
    chessOCaml [--plain] [--black] [--bot white|black]
               [--level easy|medium|hard] [--seed N] [--load FILE]
    v} *)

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
}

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
  }

(* ------------------------------------------------------------------ *)
(* Output                                                              *)
(* ------------------------------------------------------------------ *)

let print_messages (reply : Session.reply) =
  List.iter print_endline reply.messages

let show s =
  print_newline ();
  print_string (View.render s)

(* ------------------------------------------------------------------ *)
(* Actions                                                             *)
(* ------------------------------------------------------------------ *)

(* [perform s action] carries out what [Session] cannot. *)
let perform s (action : Session.action) =
  match action with
  | Save (file, game) ->
      (match Persist.save file game with
      | Ok () -> print_endline ("Saved to " ^ file ^ ".")
      | Error reason ->
          print_endline ("Could not save to " ^ file ^ ": " ^ reason));
      s
  | Load file -> (
      match Persist.load file with
      | Error reason ->
          print_endline ("Could not load " ^ file ^ ": " ^ reason);
          s
      | Ok game ->
          print_endline ("Loaded " ^ file ^ ".");
          let s, reply = Session.load s game in
          print_messages reply;
          s)
  | Quit -> exit 0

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
      let s, reply = Session.handle s line in
      print_messages reply;
      loop (List.fold_left perform s reply.actions)

let starting_game options =
  match options.load with
  | None -> Engine.new_game ()
  | Some file -> (
      match Persist.load file with
      | Ok game -> game
      | Error reason ->
          prerr_endline ("Could not load " ^ file ^ ": " ^ reason);
          exit 1)

let () =
  let options = read_options () in
  let game = starting_game options in
  let rng = Option.map (fun n -> Random.State.make [| n |]) options.seed in
  let s, reply =
    Session.create ~style:options.style ?perspective:options.perspective
      ?bot:options.bot ?level:options.level ?rng game
  in
  print_endline "Type a move such as e2e4, or help for the commands.";
  print_messages reply;
  loop s
