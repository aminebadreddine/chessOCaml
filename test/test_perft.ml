(** Perft: move-generation correctness against published node counts.

    Perft ("performance test") walks the legal move tree to a fixed depth and
    counts the leaves. The counts below are not ours — they are the standard
    figures every chess engine is checked against, so this is one of the few
    tests in the project with an external ground truth rather than an expected
    value we wrote ourselves.

    That makes it a strong test: a single wrong rule anywhere in {!Movegen} or
    {!Rules} changes the total. It is also a blunt one — it tells you the count
    is wrong, not which move is missing. When a depth fails, drop to depth 1
    and compare the move list by hand; a wrong depth-1 count localises the bug
    immediately.

    The five positions are the standard set, chosen because each stresses the
    rules that are easiest to get wrong: pins, castling through attacked
    squares, en passant, and promotion.

    Current state: the starting position passes to depth 4, and the other four
    positions undercount, because {!Movegen} does not yet generate castling or
    en passant captures. Those are the only moves missing — {!Position} plays
    both correctly once they are generated. This test is expected to fail until
    that lands, and is the red bar to work against. *)

open ChessOCaml

let failures = ref 0
let checked = ref 0

(* Leaves of the legal move tree at [depth]. Uses [apply_unchecked] rather
   than [Engine.play] because every move here came from [legal_moves] and is
   known legal; re-checking it would regenerate the list once per node. *)
let rec perft pos depth =
  if depth = 0 then 1
  else
    List.fold_left
      (fun total move ->
        total + perft (Position.apply_unchecked pos move) (depth - 1))
      0
      (Rules.legal_moves pos)

let position_of_fen fen =
  match Fen.to_position fen with
  | Ok pos -> pos
  | Error message -> failwith ("test bug: bad FEN: " ^ message)

let run name fen expected =
  Printf.printf "%s\n  %s\n" name fen;
  List.iteri
    (fun index want ->
      let depth = index + 1 in
      incr checked;
      let got = perft (position_of_fen fen) depth in
      if got = want then Printf.printf "  depth %d: %9d  ok\n" depth got
      else (
        incr failures;
        Printf.printf "  depth %d: %9d  WRONG, expected %d (off by %+d)\n"
          depth got want (got - want)))
    expected

(* Depth 1 of each position, so a failure says which moves are missing rather
   than only that a total is wrong. *)
let report_missing name fen expected_count =
  let pos = position_of_fen fen in
  let moves =
    List.sort compare (List.map Move.to_string (Rules.legal_moves pos))
  in
  let got = List.length moves in
  if got <> expected_count then (
    Printf.printf "\n%s: %d legal moves, expected %d\n" name got expected_count;
    Printf.printf "  generated: %s\n" (String.concat " " moves))

let () =
  print_endline "=== perft ===\n";
  run "starting position"
    "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
    [ 20; 400; 8902; 197281 ];
  run "Kiwipete: castling, pins, en passant"
    "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"
    [ 48; 2039; 97862 ];
  run "en passant and promotion"
    "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1"
    [ 14; 191; 2812; 43238 ];
  run "promotion-heavy"
    "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1"
    [ 6; 264; 9467 ];
  run "position 5"
    "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8"
    [ 44; 1486; 62379 ];

  if !failures > 0 then (
    print_endline "\n--- depth 1 detail for the failing positions ---";
    report_missing "Kiwipete"
      "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1" 48;
    report_missing "position 5"
      "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8" 44;
    report_missing "black to castle" "r3k2r/8/8/8/8/8/8/4K3 b kq - 0 1" 26;
    report_missing "en passant available" "8/8/8/2pP4/8/8/8/4K2k w - c6 0 2" 7);

  Printf.printf "\n%d depths checked, %d wrong\n" !checked !failures;
  if !failures > 0 then exit 1 else print_endline "Move generation is correct."
