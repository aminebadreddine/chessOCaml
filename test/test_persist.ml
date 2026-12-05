(** Tests for saving and loading games. *)

open OUnit2
open ChessOCaml

(* The project's check helpers, written on top of OUnit2 so the tests below
   read as before while OUnit2 does the running and reporting. Each named
   section in the suite at the bottom becomes one OUnit2 test case; a failing
   check aborts that section and OUnit2 names it in the report. *)

let check name condition = assert_bool name condition

let check_string name ~expected ~actual =
  assert_equal ~msg:name ~printer:(Printf.sprintf "%S") expected actual

let check_int name ~expected ~actual =
  assert_equal ~msg:name ~printer:string_of_int expected actual

(* For the cases a [check] cannot express, such as an unexpected constructor. *)
let fail name detail = assert_failure (name ^ ": " ^ detail)

let checks = ref 0

let mv text =
  match Move.of_string text with
  | Some m -> m
  | None -> failwith ("test bug: cannot read move " ^ text)

let play_all texts =
  List.fold_left
    (fun g text ->
      match Engine.play g (mv text) with
      | Ok g -> g
      | Error e -> failwith ("test bug: " ^ Engine.error_to_string e))
    (Game.create ()) texts

let moves_of g = String.concat " " (List.map Move.to_string (Game.moves g))

let test_persist _ =

  (* A new game is one FEN line and an empty move line. *)
  let fresh = Persist.to_string (Game.create ()) in
  check_string "a new game writes the starting FEN"
    ~expected:"rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
    ~actual:(List.hd (String.split_on_char '\n' fresh));

  (* The round trip is the whole contract: save, load, same game. *)
  let played = play_all [ "e2e4"; "e7e5"; "g1f3"; "b8c6"; "f1c4" ] in
  let text = Persist.to_string played in
  check_string "the moves are written in order"
    ~expected:"e2e4 e7e5 g1f3 b8c6 f1c4"
    ~actual:(String.trim (List.nth (String.split_on_char '\n' text) 1));
  (match Persist.of_string text with
  | Error m -> fail "a saved game loads" m
  | Ok loaded ->
      check_string "the position round-trips"
        ~expected:(Fen.of_position (Game.position played))
        ~actual:(Fen.of_position (Game.position loaded));
      check_string "the move list round-trips" ~expected:(moves_of played)
        ~actual:(moves_of loaded);
      check_int "the ply count round-trips" ~expected:(Game.ply played)
        ~actual:(Game.ply loaded);
      (* The reason the format stores moves rather than a board. *)
      check "undo still works after loading" (Game.undo loaded <> None);
      check_string "writing the loaded game gives the same text"
        ~expected:text
        ~actual:(Persist.to_string loaded));

  (* A game that did not start from the opening position. *)
  let fen = "4k3/8/8/8/8/8/4P3/4K3 w - - 0 1" in
  (match Fen.to_position fen with
  | Error m -> fail "test setup" m
  | Ok start ->
      let g = Game.apply_unchecked (Game.of_position start) (mv "e2e4") in
      (match Persist.of_string (Persist.to_string g) with
      | Error m -> fail "a game from a custom position loads" m
      | Ok loaded ->
          check_string "the custom start position is preserved" ~expected:fen
            ~actual:(Fen.of_position (Game.start_position loaded))));

  (* Hand-edited files: blank lines, stray spaces, Windows line endings. *)
  (match
     Persist.of_string
       "\r\nrnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1\r\n\n  \
        e2e4   e7e5  \n\n"
   with
  | Error m -> fail "a hand-edited file loads" m
  | Ok g ->
      check_int "both moves were replayed" ~expected:2 ~actual:(Game.ply g));
  (match
     Persist.of_string "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
   with
  | Error m -> fail "a game with no moves loads" m
  | Ok g -> check_int "it has no plies" ~expected:0 ~actual:(Game.ply g));

  (* Corrupt files are rejected, and the message says where. *)
  let rejects name text =
    incr checks;
    match Persist.of_string text with
    | Ok _ -> fail name "it loaded, but should not have"
    | Error _ -> ()
  in
  rejects "an empty save" "";
  rejects "a bad FEN on the first line" "not a position\ne2e4";
  rejects "a malformed move"
    "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1\nz9z9";
  rejects "an illegal move"
    "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1\ne2e5";
  rejects "a move by the wrong side"
    "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1\ne2e4 e2e4";
  (match
     Persist.of_string
       "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1\ne2e4 e7e5 d2d9"
   with
  | Ok _ -> fail "a late bad move is rejected" "it loaded"
  | Error m ->
      check "the error names the ply that failed"
        (String.length m > 0
        && (String.length m >= 6 && String.sub m 0 6 = "move 3")));

  (* Round trip through an actual file. *)
  let path = Filename.temp_file "chess" ".save" in
  (match Persist.save path played with
  | Error m -> fail "saving to a file" m
  | Ok () -> (
      match Persist.load path with
      | Error m -> fail "loading from a file" m
      | Ok loaded ->
          check_string "the file round-trips" ~expected:(moves_of played)
            ~actual:(moves_of loaded)));
  (try Sys.remove path with Sys_error _ -> ());
  (match Persist.load (Filename.concat path "nope") with
  | Ok _ -> fail "loading a missing file" "it succeeded"
  | Error _ -> incr checks);

  ()

let suite = "persist" >::: [ "saving and loading" >:: test_persist ]
let () = run_test_tt_main suite
