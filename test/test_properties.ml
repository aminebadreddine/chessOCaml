(** Property-based tests.

    The suites in the other files check named positions that someone thought
    to write down. These check statements that must hold for {b every}
    position, over positions QCheck generates. That is the difference that
    matters in a chess engine: the rules that break are the ones nobody
    thought to write a case for. Delete the call that generates Black's en
    passant captures and the mirror property below fails, while the
    hand-written castling and en passant tests still pass.

    {b The generator.} There is no sensible way to generate a legal chess
    position directly: almost every arrangement of pieces is unreachable. So
    a position is generated the only way positions actually arise, by playing
    legal moves from the start. A test input is a seed and a number of plies,
    which makes it reproducible and lets QCheck shrink a failure toward a
    shorter game.

    A counterexample prints as a save file, so it can be replayed with
    [dune exec chessOCaml -- --load that-file]. *)

open OUnit2
open ChessOCaml

(* Play [plies] legal moves, chosen by [rng], stopping early if the game
   ends. *)
let random_game seed plies =
  let rng = Random.State.make [| seed |] in
  let rec go game remaining =
    if remaining = 0 then game
    else
      match Rules.legal_moves (Game.position game) with
      | [] -> game
      | moves ->
          let move = List.nth moves (Random.State.int rng (List.length moves)) in
          go (Game.apply_unchecked game move) (remaining - 1)
  in
  go (Game.create ()) plies

let game_gen =
  QCheck.Gen.(
    pair (int_range 0 1_000_000) (int_range 0 60)
    >|= fun (seed, plies) -> random_game seed plies)

(* Printing a counterexample as a save file means it can be loaded and
   replayed, rather than only read. *)
let arb_game = QCheck.make ~print:Persist.to_string game_gen

let position_of game = Game.position game

(* Every position the game passed through, not only the one it ended on. A
   property checked on the last position alone samples one position per test;
   checked along the whole game it samples all of them, which is what makes a
   rare situation such as an available en passant capture show up at all. *)
let all_positions game =
  Game.position game :: List.map fst (Game.history game)

(* ------------------------------------------------------------------ *)

let fen_round_trips =
  QCheck.Test.make ~count:300 ~name:"a position survives FEN and back"
    arb_game (fun game ->
      let pos = position_of game in
      match Fen.to_position (Fen.of_position pos) with
      | Ok back -> Position.equal pos back
      | Error _ -> false)

let undo_restores =
  QCheck.Test.make ~count:300
    ~name:"undo after a move restores the previous position" arb_game
    (fun game ->
      match Rules.legal_moves (position_of game) with
      | [] -> true
      | move :: _ -> (
          let played = Game.apply_unchecked game move in
          match Game.undo played with
          | None -> false
          | Some back ->
              Position.equal (position_of back) (position_of game)
              && Game.ply back = Game.ply game))

let legal_moves_are_playable =
  QCheck.Test.make ~count:200
    ~name:"every move Rules offers is accepted by Engine" arb_game
    (fun game ->
      Status.is_over (Engine.status game)
      || List.for_all
           (fun move ->
             match Engine.play game move with Ok _ -> true | Error _ -> false)
           (Rules.legal_moves (position_of game)))

let no_move_leaves_own_king_in_check =
  QCheck.Test.make ~count:200
    ~name:"no legal move leaves the mover's own king attacked" arb_game
    (fun game ->
      let pos = position_of game in
      let mover = Position.turn pos in
      List.for_all
        (fun move ->
          not (Rules.is_in_check (Position.apply_unchecked pos move) mover))
        (Rules.legal_moves pos))

let saving_round_trips =
  QCheck.Test.make ~count:200 ~name:"a game survives saving and loading"
    arb_game (fun game ->
      match Persist.of_string (Persist.to_string game) with
      | Error _ -> false
      | Ok loaded ->
          Position.equal (position_of loaded) (position_of game)
          && List.length (Game.moves loaded) = List.length (Game.moves game)
          && List.for_all2 Move.equal (Game.moves loaded) (Game.moves game))

let moves_print_and_parse =
  QCheck.Test.make ~count:200
    ~name:"a move survives printing and reading back" arb_game (fun game ->
      List.for_all
        (fun move ->
          match Move.of_string (Move.to_string move) with
          | Some back -> Move.equal move back
          | None -> false)
        (Rules.legal_moves (position_of game)))

(* The halfmove clock is what the fifty-move rule counts, so it must reset on
   exactly the irreversible moves and advance on every other. *)
let clock_tracks_irreversible_moves =
  QCheck.Test.make ~count:200
    ~name:"the halfmove clock resets on a pawn move or a capture" arb_game
    (fun game ->
      let pos = position_of game in
      List.for_all
        (fun move ->
          let before = Position.halfmove_clock pos in
          let captures = Position.piece_at pos move.Move.to_ <> None in
          let is_pawn =
            match Position.piece_at pos move.Move.from with
            | Some p -> p.Piece.kind = Piece.Pawn
            | None -> false
          in
          let after =
            Position.halfmove_clock (Position.apply_unchecked pos move)
          in
          if is_pawn || captures then after = 0 else after = before + 1)
        (Rules.legal_moves pos))


(* ------------------------------------------------------------------ *)
(* Completeness, not just consistency                                   *)
(*                                                                      *)
(* The properties above all check that the moves offered are sound. A    *)
(* move that is never generated breaks none of them, which is exactly    *)
(* how Black's en passant capture stayed missing while they passed.      *)
(*                                                                      *)
(* Mirroring catches that class. Chess is symmetric under reflecting     *)
(* the board top to bottom and swapping the colors, so a position and    *)
(* its mirror must have the same number of legal moves. Any rule         *)
(* implemented for one color and not the other breaks this immediately,  *)
(* without anyone having to think of the position that exposes it.       *)
(* ------------------------------------------------------------------ *)

let mirror_square sq =
  match Square.make ~file:(Square.file sq) ~rank:(7 - Square.rank sq) with
  | Some s -> s
  | None -> assert false

let all_rights =
  [
    (Color.White, Castling.Kingside);
    (Color.White, Castling.Queenside);
    (Color.Black, Castling.Kingside);
    (Color.Black, Castling.Queenside);
  ]

let mirror_position pos =
  let board =
    List.fold_left
      (fun acc (sq, piece) ->
        Board.set acc (mirror_square sq)
          (Some
             (Piece.make (Color.opposite piece.Piece.color) piece.Piece.kind)))
      Board.empty
      (Board.to_list (Position.board pos))
  in
  let rights = Position.castling pos in
  let castling =
    List.fold_left
      (fun acc (color, side) ->
        if Castling.mem rights color side then
          Castling.add acc (Color.opposite color) side
        else acc)
      Castling.none all_rights
  in
  Position.make ~board
    ~turn:(Color.opposite (Position.turn pos))
    ~castling
    ~en_passant:(Option.map mirror_square (Position.en_passant pos))
    ~halfmove_clock:(Position.halfmove_clock pos)
    ~fullmove_number:(Position.fullmove_number pos)

let mirroring_preserves_the_move_count =
  QCheck.Test.make ~count:300
    ~name:"a mirrored position has the same number of legal moves" arb_game
    (fun game ->
      List.for_all
        (fun pos ->
          List.length (Rules.legal_moves pos)
          = List.length (Rules.legal_moves (mirror_position pos)))
        (all_positions game))

let suite =
  "properties"
  >::: List.map QCheck_ounit.to_ounit2_test
         [
           fen_round_trips;
           undo_restores;
           legal_moves_are_playable;
           no_move_leaves_own_king_in_check;
           saving_round_trips;
           moves_print_and_parse;
           clock_tracks_irreversible_moves;
           mirroring_preserves_the_move_count;
         ]

let () = run_test_tt_main suite
