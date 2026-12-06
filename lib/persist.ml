(** Saving and loading games. Owner: Amine. Backup: Yedidia.

    Format: the starting position as FEN on the first line, then the moves in
    long algebraic notation, space-separated, on the second.

    {v
    rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1
    e2e4 e7e5 g1f3
    v}

    Storing the moves rather than the final board is what keeps undo working
    after a load, since replaying them rebuilds the history {!Game} needs. It
    also makes a save file readable, which matters more than compactness when
    something goes wrong and someone has to look at one. *)

(* Blank lines are dropped and each line is trimmed, so a file edited by hand
   or written on Windows still loads. *)
let significant_lines text =
  String.split_on_char '\n' text
  |> List.map String.trim
  |> List.filter (fun line -> line <> "")

let words line =
  String.split_on_char ' ' line |> List.filter (fun word -> word <> "")

let to_string game =
  let moves = List.map Move.to_string (Game.moves game) in
  Fen.of_position (Game.start_position game)
  ^ "\n"
  ^ String.concat " " moves
  ^ "\n"

(* Replaying through [Engine.play] rather than [Game.apply_unchecked] is the
   point of the format: a file that has been edited into an impossible game is
   rejected at the move that breaks, rather than loading into a position that
   could not have arisen. *)
let rec replay game ply = function
  | [] -> Ok game
  | word :: rest -> (
      match Move.of_string word with
      | None ->
          Error
            (Printf.sprintf "move %d (%S) is not in long algebraic notation"
               ply word)
      | Some move -> (
          match Engine.play game move with
          | Error reason ->
              Error
                (Printf.sprintf "move %d (%s) cannot be played: %s" ply word
                   (Engine.error_to_string reason))
          | Ok game -> replay game (ply + 1) rest))

let of_string text =
  match significant_lines text with
  | [] -> Error "the save is empty"
  | fen :: move_lines -> (
      match Fen.to_position fen with
      | Error reason ->
          Error ("the first line is not a position: " ^ reason)
      | Ok start ->
          replay (Game.of_position start) 1
            (List.concat_map words move_lines))

(* One handler for the whole operation rather than one per step. Writing and
   closing can in principle fail, but only on something like a full disk,
   which no test can produce, so a separate arm for each left branches that
   could never run. The explicit [flush] keeps a write error reportable:
   without it the failure would surface in [close_out] inside [finally],
   where it cannot be returned. *)
let save path game =
  match
    let channel = open_out path in
    Fun.protect
      ~finally:(fun () -> close_out_noerr channel)
      (fun () ->
        output_string channel (to_string game);
        flush channel)
  with
  | () -> Ok ()
  | exception Sys_error reason -> Error reason

let load path =
  match
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () -> really_input_string channel (in_channel_length channel))
  with
  | text -> of_string text
  | exception Sys_error reason -> Error reason
  | exception End_of_file -> Error ("could not read " ^ path)
