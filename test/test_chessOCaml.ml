(** Test suite for the chess engine.

    Written with OUnit2. Each entry in {!tests} at the bottom is one OUnit2
    test case, and every one of them must stay green: a red check here means
    someone has broken something the rest of the project depends on.

    Property-based tests over generated positions live in
    [test_properties.ml]; the interface and save format have their own
    files. *)

open OUnit2
open ChessOCaml

(* ------------------------------------------------------------------ *)
(* Harness                                                             *)
(* ------------------------------------------------------------------ *)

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

(* Section headings were the old runner's; OUnit2 reports names itself. *)
let section (_ : string) = ()


(* Parsing helpers. A test that names a bad square is a broken test, so these
   raise rather than returning an option. *)
let sq name =
  match Square.of_string name with
  | Some s -> s
  | None -> failwith ("test bug: no square called " ^ name)

let mv text =
  match Move.of_string text with
  | Some m -> m
  | None -> failwith ("test bug: cannot read move " ^ text)

let play pos text = Position.apply_unchecked pos (mv text)
let play_all pos texts = List.fold_left play pos texts
let fen pos = Fen.of_position pos
let at pos name =
  match Position.piece_at pos (sq name) with
  | None -> "-"
  | Some p -> String.make 1 (Piece.to_char p)

(* ------------------------------------------------------------------ *)
(* Foundation: squares                                                 *)
(* ------------------------------------------------------------------ *)

let test_squares () =
  section "squares";
  check_int "e4 is on file 4" ~expected:4 ~actual:(Square.file (sq "e4"));
  check_int "e4 is on rank 3" ~expected:3 ~actual:(Square.rank (sq "e4"));
  check_string "a1 round-trips" ~expected:"a1"
    ~actual:(Square.to_string (sq "a1"));
  check_string "h8 round-trips" ~expected:"h8"
    ~actual:(Square.to_string (sq "h8"));
  check_int "a1 is index 0" ~expected:0 ~actual:(Square.to_index (sq "a1"));
  check_int "h8 is index 63" ~expected:63 ~actual:(Square.to_index (sq "h8"));
  check "there are 64 squares" (List.length Square.all = 64);
  check "index -1 is not a square" (Square.of_index (-1) = None);
  check "index 64 is not a square" (Square.of_index 64 = None);
  check "index 0 is a square" (Square.of_index 0 <> None);
  check "index 63 is a square" (Square.of_index 63 <> None);
  check "make rejects a file off the board"
    (Square.make ~file:8 ~rank:0 = None);
  check "make rejects a negative rank" (Square.make ~file:0 ~rank:(-1) = None);
  check "j9 is not a square" (Square.of_string "j9" = None);
  check "a short string is not a square" (Square.of_string "e" = None);
  check "shifting off the a-file fails"
    (Square.shift (sq "a1") ~df:(-1) ~dr:0 = None);
  check "shifting off the eighth rank fails"
    (Square.shift (sq "e8") ~df:0 ~dr:1 = None);
  match Square.shift (sq "e4") ~df:1 ~dr:2 with
  | Some s -> check_string "a knight hop from e4" ~expected:"f6"
                ~actual:(Square.to_string s)
  | None -> fail "a knight hop from e4" "went off the board"

(* ------------------------------------------------------------------ *)
(* Foundation: pieces, moves, castling rights                          *)
(* ------------------------------------------------------------------ *)

let test_pieces () =
  section "pieces";
  let all_kinds =
    [ Piece.Pawn; Piece.Knight; Piece.Bishop; Piece.Rook; Piece.Queen;
      Piece.King ]
  in
  List.iter
    (fun color ->
      List.iter
        (fun kind ->
          let p = Piece.make color kind in
          match Piece.of_char (Piece.to_char p) with
          | Some p' ->
              check ("round-trip " ^ Piece.to_string p) (Piece.equal p p')
          | None -> fail ("round-trip " ^ Piece.to_string p) "did not parse")
        all_kinds)
    [ Color.White; Color.Black ];
  check "a white knight is N" (Piece.to_char (Piece.make Color.White Piece.Knight) = 'N');
  check "a black pawn is p" (Piece.to_char (Piece.make Color.Black Piece.Pawn) = 'p');
  check "x is not a piece" (Piece.of_char 'x' = None)

let test_moves () =
  section "moves";
  check_string "a quiet move prints" ~expected:"e2e4"
    ~actual:(Move.to_string (mv "e2e4"));
  check_string "a promotion prints" ~expected:"e7e8q"
    ~actual:(Move.to_string (mv "e7e8q"));
  check "promoting to a king is not a move" (Move.of_string "e7e8k" = None);
  check "promoting to a pawn is not a move" (Move.of_string "e7e8p" = None);
  check "a three-character move is not a move" (Move.of_string "e2e" = None);
  check "four junk characters are not a move" (Move.of_string "zzzz" = None);
  check "a bad destination is not a move" (Move.of_string "e2z9" = None);
  check "moves compare by value" (Move.equal (mv "e2e4") (mv "e2e4"));
  check "compare agrees with equal" (Move.compare (mv "e2e4") (mv "e2e4") = 0);
  check "compare orders by origin first"
    (Move.compare (mv "a2a3") (mv "b2b3") < 0);
  check "compare orders by destination next"
    (Move.compare (mv "e2e3") (mv "e2e4") < 0);
  check "compare separates promotion choices"
    (Move.compare (mv "e7e8q") (mv "e7e8n") <> 0);
  (* A total order means sorting is stable and dedup works. *)
  let sorted = List.sort_uniq Move.compare [ mv "e2e4"; mv "a2a3"; mv "e2e4" ] in
  check_int "sort_uniq removes the duplicate" ~expected:2
    ~actual:(List.length sorted)

let test_castling_rights () =
  section "castling rights";
  check_string "all rights print as KQkq" ~expected:"KQkq"
    ~actual:(Castling.to_string Castling.all);
  check_string "no rights print as a dash" ~expected:"-"
    ~actual:(Castling.to_string Castling.none);
  let only_white_king =
    Castling.add Castling.none Color.White Castling.Kingside
  in
  check_string "one right prints alone" ~expected:"K"
    ~actual:(Castling.to_string only_white_king);
  check "white may castle kingside"
    (Castling.mem only_white_king Color.White Castling.Kingside);
  check "white may not castle queenside"
    (not (Castling.mem only_white_king Color.White Castling.Queenside));
  let after_king_move = Castling.remove_color Castling.all Color.White in
  check_string "a king move costs both white rights" ~expected:"kq"
    ~actual:(Castling.to_string after_king_move);
  (match Castling.of_string "KQkq" with
  | Some c -> check "KQkq parses" (Castling.equal c Castling.all)
  | None -> fail "KQkq parses" "returned None");
  (match Castling.of_string "-" with
  | Some c -> check "a dash parses" (Castling.equal c Castling.none)
  | None -> fail "a dash parses" "returned None");
  check "junk does not parse" (Castling.of_string "Kx" = None);
  check "an empty castling field does not parse" (Castling.of_string "" = None);
  check "granting a right twice changes nothing"
    (Castling.equal
       (Castling.add
          (Castling.add Castling.none Color.White Castling.Kingside)
          Color.White Castling.Kingside)
       (Castling.add Castling.none Color.White Castling.Kingside));
  check "withdrawing an absent right changes nothing"
    (Castling.equal
       (Castling.remove Castling.none Color.Black Castling.Queenside)
       Castling.none)

(* ------------------------------------------------------------------ *)
(* Foundation: the board                                               *)
(* ------------------------------------------------------------------ *)

let test_board () =
  section "board";
  let b = Board.initial in
  check_string "white king starts on e1" ~expected:"K"
    ~actual:
      (match Board.get b (sq "e1") with
      | Some p -> String.make 1 (Piece.to_char p)
      | None -> "-");
  check_string "black queen starts on d8" ~expected:"q"
    ~actual:
      (match Board.get b (sq "d8") with
      | Some p -> String.make 1 (Piece.to_char p)
      | None -> "-");
  check "e4 starts empty" (Board.is_empty b (sq "e4"));
  check_int "thirty-two pieces at the start" ~expected:32
    ~actual:(List.length (Board.to_list b));
  check_int "sixteen white pieces" ~expected:16
    ~actual:(List.length (Board.pieces_of b Color.White));
  check "e2 is white's" (Board.occupied_by b (sq "e2") Color.White);
  check "e2 is not black's" (not (Board.occupied_by b (sq "e2") Color.Black));
  (match Board.find_king b Color.Black with
  | Some s -> check_string "black's king is found" ~expected:"e8"
                ~actual:(Square.to_string s)
  | None -> fail "black's king is found" "no king on the board");
  check "an empty board has no king"
    (Board.find_king Board.empty Color.White = None);
  (* The invariant the whole design rests on. *)
  let b' = Board.set b (sq "e1") None in
  check "setting a square leaves the original alone"
    (Board.get b (sq "e1") <> None);
  check "setting a square changes the copy" (Board.get b' (sq "e1") = None);
  check "boards compare by contents" (Board.equal Board.initial b);
  check "a changed board is not equal" (not (Board.equal b b'));
  let moved = Board.move_piece b ~from:(sq "e2") ~to_:(sq "e4") in
  check "the origin empties" (Board.is_empty moved (sq "e2"));
  check "the destination fills" (not (Board.is_empty moved (sq "e4")))

(* ------------------------------------------------------------------ *)
(* Foundation: positions and ordinary moves                            *)
(* ------------------------------------------------------------------ *)

let initial_fen =
  "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

let test_position () =
  section "positions";
  check_string "the starting position has the standard FEN"
    ~expected:initial_fen ~actual:(fen Position.initial);
  check "white moves first"
    (Color.equal (Position.turn Position.initial) Color.White);
  check_int "the clock starts at zero" ~expected:0
    ~actual:(Position.halfmove_clock Position.initial);
  check_int "the move number starts at one" ~expected:1
    ~actual:(Position.fullmove_number Position.initial);
  check "there is no en passant target at the start"
    (Position.en_passant Position.initial = None)

let test_ordinary_moves () =
  section "ordinary moves";
  let after_e4 = play Position.initial "e2e4" in
  check_string "the pawn arrives on e4" ~expected:"P" ~actual:(at after_e4 "e4");
  check_string "e2 is left empty" ~expected:"-" ~actual:(at after_e4 "e2");
  check "the turn passes to black"
    (Color.equal (Position.turn after_e4) Color.Black);
  check_int "a pawn move resets the clock" ~expected:0
    ~actual:(Position.halfmove_clock after_e4);
  check_int "the move number waits for black" ~expected:1
    ~actual:(Position.fullmove_number after_e4);
  let after_e5 = play after_e4 "e7e5" in
  check_int "the move number advances after black" ~expected:2
    ~actual:(Position.fullmove_number after_e5);
  let after_nf3 = play after_e5 "g1f3" in
  check_int "a piece move advances the clock" ~expected:1
    ~actual:(Position.halfmove_clock after_nf3);
  let after_nxe5 = play after_nf3 "f3e5" in
  check_string "the knight takes the pawn" ~expected:"N"
    ~actual:(at after_nxe5 "e5");
  check_int "a capture resets the clock" ~expected:0
    ~actual:(Position.halfmove_clock after_nxe5);
  check_int "thirty-one pieces remain" ~expected:31
    ~actual:(List.length (Board.to_list (Position.board after_nxe5)));
  check "playing from an empty square is rejected"
    (match play Position.initial "e3e4" with
    | exception Invalid_argument _ -> true
    | _ -> false)

let has_move moves text =
  List.exists (fun m -> Move.equal m (mv text)) moves

(* ------------------------------------------------------------------ *)
(* Foundation: games and history                                       *)
(* ------------------------------------------------------------------ *)

let test_game () =
  section "games and history";
  let g = Game.create () in
  check_int "a new game is at ply zero" ~expected:0 ~actual:(Game.ply g);
  check "a new game cannot be undone" (Game.undo g = None);
  let g = Game.apply_unchecked g (mv "e2e4") in
  let g = Game.apply_unchecked g (mv "e7e5") in
  check_int "two moves make two plies" ~expected:2 ~actual:(Game.ply g);
  check_string "the moves are kept in order" ~expected:"e2e4 e7e5"
    ~actual:(String.concat " " (List.map Move.to_string (Game.moves g)));
  check_string "the game remembers where it began" ~expected:initial_fen
    ~actual:(fen (Game.start_position g));
  (match Game.undo g with
  | None -> fail "undo steps back" "nothing to undo"
  | Some g' ->
      check_int "undo drops a ply" ~expected:1 ~actual:(Game.ply g');
      check_string "undo restores the earlier position"
        ~expected:(fen (play Position.initial "e2e4"))
        ~actual:(fen (Game.position g'));
      check "undo does not disturb the newer game"
        (Game.ply g = 2));
  (* Knights out and back reaches the starting position a second time. *)
  let repeated =
    List.fold_left
      (fun g text -> Game.apply_unchecked g (mv text))
      (Game.create ())
      [ "g1f3"; "g8f6"; "f3g1"; "f6g8" ]
  in
  check_int "a repeated position is counted twice" ~expected:2
    ~actual:(Rules.repetition_count repeated);
  check_int "an unrepeated position is counted once" ~expected:1
    ~actual:(Rules.repetition_count (Game.create ()));
  check "fifty moves have not passed"
    (not (Game.is_fifty_move_draw (Game.create ())))

(* ------------------------------------------------------------------ *)
(* Foundation: FEN printing                                            *)
(* ------------------------------------------------------------------ *)

let test_fen_printing () =
  section "FEN printing";
  check_string "the starting FEN is the standard one" ~expected:initial_fen
    ~actual:Fen.initial;
  check_string "an empty board prints as eight eights"
    ~expected:"8/8/8/8/8/8/8/8" ~actual:(Fen.of_board Board.empty);
  let after = play_all Position.initial [ "e2e4"; "c7c5" ] in
  check_string "a played position prints"
    ~expected:"rnbqkbnr/pp1ppppp/8/2p5/4P3/8/PPPP1PPP/RNBQKBNR w KQkq c6 0 2"
    ~actual:(fen after)


(* ------------------------------------------------------------------ *)
(* Foundation: pseudo-legal move generation    (Xavier)                *)
(* ------------------------------------------------------------------ *)

let test_move_generation () =
  section "move generation";

  (* Starting position: each pawn has two moves, and each knight has
     two moves. No other pieces can move. *)
  let initial_moves = Movegen.pseudo_legal Position.initial in

  check_int "the starting position has twenty moves"
    ~expected:20 ~actual:(List.length initial_moves);

  check "e2 can move one square"
    (has_move initial_moves "e2e3");

  check "e2 can move two squares"
    (has_move initial_moves "e2e4");

  check "g1 can move to f3"
    (has_move initial_moves "g1f3");

  check "g1 can move to h3"
    (has_move initial_moves "g1h3");

  check "the blocked rook cannot move"
    (not (has_move initial_moves "a1a2"));

  (* Empty and opponent pieces do not generate moves. *)
  check "an empty square has no moves"
    (Movegen.pseudo_legal_from Position.initial (sq "e4") = []);

  let after_e4 = play Position.initial "e2e4" in

  check "the previous player cannot generate moves"
    (Movegen.pseudo_legal_from after_e4 (sq "e2") = []);

  (* Knight movement. *)
  let knight_board =
    Board.set
      (Board.set Board.empty (sq "e4")
         (Some (Piece.make Color.White Piece.Knight)))
      (sq "e1")
      (Some (Piece.make Color.White Piece.King))
  in

  let knight_pos =
    Position.make ~board:knight_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let knight_moves =
    Movegen.pseudo_legal_from knight_pos (sq "e4")
  in

  check_int "a knight in the center has eight moves"
    ~expected:8 ~actual:(List.length knight_moves);

  check "the knight can move in an L shape"
    (has_move knight_moves "e4f6");

  check "the knight cannot move like a rook"
    (not (has_move knight_moves "e4e5"));

  (* King movement. *)
  let king_board =
    Board.set Board.empty (sq "e4")
      (Some (Piece.make Color.White Piece.King))
  in

  let king_pos =
    Position.make ~board:king_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let king_moves =
    Movegen.pseudo_legal_from king_pos (sq "e4")
  in

  check_int "a king in the center has eight moves"
    ~expected:8 ~actual:(List.length king_moves);

  check "the king can move one square diagonally"
    (has_move king_moves "e4f5");

  check "the king cannot move two squares"
    (not (has_move king_moves "e4e6"));

  (* Pawn movement. *)
  let pawn_board =
    Board.set
      (Board.set Board.empty (sq "e2")
         (Some (Piece.make Color.White Piece.Pawn)))
      (sq "e1")
      (Some (Piece.make Color.White Piece.King))
  in

  let pawn_pos =
    Position.make ~board:pawn_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let pawn_moves =
    Movegen.pseudo_legal_from pawn_pos (sq "e2")
  in

  check "a pawn can move forward one square"
    (has_move pawn_moves "e2e3");

  check "a pawn can move forward two squares from its starting rank"
    (has_move pawn_moves "e2e4");

  check "a pawn cannot move sideways"
    (not (has_move pawn_moves "e2f2"));

  (* Pawn captures. *)
let capture_board =
  Board.set
    (Board.set
       (Board.set
          (Board.set Board.empty (sq "e4")
             (Some (Piece.make Color.White Piece.Pawn)))
          (sq "d5")
          (Some (Piece.make Color.Black Piece.Pawn)))
       (sq "f5")
       (Some (Piece.make Color.White Piece.Pawn)))
    (sq "e5")
    (Some (Piece.make Color.Black Piece.Pawn))
in

  let capture_pos =
    Position.make ~board:capture_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let capture_moves =
    Movegen.pseudo_legal_from capture_pos (sq "e4")
  in

  check "a pawn can capture diagonally"
    (has_move capture_moves "e4d5");

  check "a pawn cannot capture its own piece"
    (not (has_move capture_moves "e4f5"));

  check "a pawn cannot move forward into an occupied square"
    (not (has_move capture_moves "e4e5"));

  (* Rook movement and blockers. *)
  let rook_board =
    List.fold_left
      (fun b (name, piece) ->
        Board.set b (sq name) (Some piece))
      Board.empty
      [
        ("d4", Piece.make Color.White Piece.Rook);
        ("d6", Piece.make Color.White Piece.Pawn);
        ("f4", Piece.make Color.Black Piece.Pawn);
      ]
  in

  let rook_pos =
    Position.make ~board:rook_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let rook_moves =
    Movegen.pseudo_legal_from rook_pos (sq "d4")
  in

  check "a rook can move along a file"
    (has_move rook_moves "d4d5");

  check "a rook can move along a rank"
    (has_move rook_moves "d4e4");

  check "a rook can capture an enemy piece"
    (has_move rook_moves "d4f4");

  check "a rook cannot move through an enemy piece"
    (not (has_move rook_moves "d4g4"));

  check "a rook cannot capture its own piece"
    (not (has_move rook_moves "d4d6"));

  (* Bishop movement. *)
  let bishop_board =
    Board.set Board.empty (sq "d4")
      (Some (Piece.make Color.White Piece.Bishop))
  in

  let bishop_pos =
    Position.make ~board:bishop_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let bishop_moves =
    Movegen.pseudo_legal_from bishop_pos (sq "d4")
  in

  check "a bishop can move diagonally"
    (has_move bishop_moves "d4e5");

  check "a bishop cannot move horizontally"
    (not (has_move bishop_moves "d4e4"));

  (* Queen movement. *)
  let queen_board =
    Board.set Board.empty (sq "d4")
      (Some (Piece.make Color.White Piece.Queen))
  in

  let queen_pos =
    Position.make ~board:queen_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let queen_moves =
    Movegen.pseudo_legal_from queen_pos (sq "d4")
  in

  check "a queen can move like a rook"
    (has_move queen_moves "d4d5");

  check "a queen can move like a bishop"
    (has_move queen_moves "d4e5");

  (* Promotion. *)
  let promotion_board =
    Board.set Board.empty (sq "a7")
      (Some (Piece.make Color.White Piece.Pawn))
  in

  let promotion_pos =
    Position.make ~board:promotion_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let promotion_moves =
    Movegen.pseudo_legal_from promotion_pos (sq "a7")
  in

  check_int "a pawn promotes to four possible pieces"
    ~expected:4 ~actual:(List.length promotion_moves);

  check "a pawn can promote to a queen"
    (has_move promotion_moves "a7a8q");

  check "a pawn can promote to a rook"
    (has_move promotion_moves "a7a8r");

  check "a pawn can promote to a bishop"
    (has_move promotion_moves "a7a8b");

  check "a pawn can promote to a knight"
    (has_move promotion_moves "a7a8n");

    (* En passant move generation. *)
  let en_passant_pos =
    play_all Position.initial
      [ "e2e4"; "a7a6"; "e4e5"; "d7d5" ]
  in

  let en_passant_moves =
    Movegen.pseudo_legal_from en_passant_pos (sq "e5")
  in

  check "a pawn can capture en passant"
    (has_move en_passant_moves "e5d6");

  check "a pawn cannot capture en passant onto the wrong square"
    (not (has_move en_passant_moves "e5d4"));

    (* Castling move generation. *)
  let castling_board =
    List.fold_left
      (fun b (name, piece) ->
        Board.set b (sq name) (Some piece))
      Board.empty
      [
        ("e1", Piece.make Color.White Piece.King);
        ("h1", Piece.make Color.White Piece.Rook);
        ("a1", Piece.make Color.White Piece.Rook);
        ("e8", Piece.make Color.Black Piece.King);
        ("h8", Piece.make Color.Black Piece.Rook);
        ("a8", Piece.make Color.Black Piece.Rook);
      ]
  in

  let castling_pos =
    Position.make ~board:castling_board ~turn:Color.White
      ~castling:Castling.all ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let king_castling_moves =
    Movegen.pseudo_legal_from castling_pos (sq "e1")
  in

  check "the king can castle kingside"
    (has_move king_castling_moves "e1g1");

  check "the king can castle queenside"
    (has_move king_castling_moves "e1c1");

  (* Castling without the appropriate right. *)
  let no_castling_rights =
    Position.make ~board:castling_board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let no_rights_moves =
    Movegen.pseudo_legal_from no_castling_rights (sq "e1")
  in

  check "the king cannot castle without castling rights"
    (not (has_move no_rights_moves "e1g1"));

  (* Castling when the path is blocked. *)
  let blocked_board =
    Board.set castling_board (sq "f1")
      (Some (Piece.make Color.White Piece.Bishop))
  in

  let blocked_pos =
    Position.make ~board:blocked_board ~turn:Color.White
      ~castling:Castling.all ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  let blocked_moves =
    Movegen.pseudo_legal_from blocked_pos (sq "e1")
  in

  check "the king cannot castle through an occupied square"
    (not (has_move blocked_moves "e1g1"))


(* ------------------------------------------------------------------ *)
(* Foundation: pseudo-legal attackers generation                      *)
(* ------------------------------------------------------------------ *)


let test_attacks () =
  let position_with pieces =
    let board =
      List.fold_left
        (fun board (square, color, kind) ->
          Board.set board (sq square)
            (Some (Piece.make color kind)))
        Board.empty pieces
    in
    Position.make ~board ~turn:Color.White
      ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in

  (* Knight attacks *)
  let knight_pos =
    position_with
      [("f6", Color.White, Piece.Knight)]
  in

  check "knight attacks in an L shape"
    (Movegen.attacks knight_pos Color.White (sq "e4"));

  check "knight does not attack a non-L-shaped square"
    (not (Movegen.attacks knight_pos Color.White (sq "e5")));

  check "knight attackers returns the knight square"
    (List.mem (sq "f6")
       (Movegen.attackers knight_pos Color.White (sq "e4")));

  (* King attacks *)
  let king_pos =
    position_with
      [("e5", Color.White, Piece.King)]
  in

  check "king attacks adjacent squares"
    (Movegen.attacks king_pos Color.White (sq "e4"));

  check "king does not attack two squares away"
    (not (Movegen.attacks king_pos Color.White (sq "e3")));

  (* Pawn attacks *)
  let white_pawn_pos =
    position_with
      [("d5", Color.White, Piece.Pawn)]
  in

  check "white pawn attacks diagonally"
    (Movegen.attacks white_pawn_pos Color.White (sq "e6"));

  check "white pawn attacks empty diagonal square"
    (Movegen.attacks white_pawn_pos Color.White (sq "c6"));

  check "white pawn does not attack forward"
    (not (Movegen.attacks white_pawn_pos Color.White (sq "d6")));

  let black_pawn_pos =
    position_with
      [("d5", Color.Black, Piece.Pawn)]
  in

  check "black pawn attacks diagonally"
    (Movegen.attacks black_pawn_pos Color.Black (sq "e4"));

  check "black pawn does not attack forward"
    (not (Movegen.attacks black_pawn_pos Color.Black (sq "d4")));

  (* Rook attacks *)
  let rook_pos =
    position_with
      [("e1", Color.White, Piece.Rook)]
  in

  check "rook attacks along a file"
    (Movegen.attacks rook_pos Color.White (sq "e6"));

  check "rook attacks along a rank"
    (Movegen.attacks rook_pos Color.White (sq "h1"));

  check "rook does not attack diagonally"
    (not (Movegen.attacks rook_pos Color.White (sq "f2")));

  check "rook attackers returns the rook square"
    (List.mem (sq "e1")
       (Movegen.attackers rook_pos Color.White (sq "e6")));

  (* Rook blocking *)
  let blocked_rook_pos =
    position_with
      [("e1", Color.White, Piece.Rook);
       ("e3", Color.Black, Piece.Pawn)]
  in

  check "rook cannot attack beyond a blocking piece"
    (not (Movegen.attacks blocked_rook_pos Color.White (sq "e5")));

  check "rook attacks the first occupied square"
    (Movegen.attacks blocked_rook_pos Color.White (sq "e3"));

  (* Bishop attacks *)
  let bishop_pos =
    position_with
      [("b1", Color.White, Piece.Bishop)]
  in

  check "bishop attacks diagonally"
    (Movegen.attacks bishop_pos Color.White (sq "e4"));

  check "bishop does not attack horizontally"
    (not (Movegen.attacks bishop_pos Color.White (sq "b5")));

  (* Bishop blocking *)
  let blocked_bishop_pos =
    position_with
      [("b1", Color.White, Piece.Bishop);
       ("c2", Color.Black, Piece.Pawn)]
  in

  check "bishop cannot attack beyond a blocking piece"
    (not (Movegen.attacks blocked_bishop_pos Color.White (sq "d3")));

  check "bishop attacks the first occupied square"
    (Movegen.attacks blocked_bishop_pos Color.White (sq "c2"));

  (* Queen attacks *)
  let queen_pos =
    position_with
      [("e1", Color.White, Piece.Queen)]
  in

  check "queen attacks along a file"
    (Movegen.attacks queen_pos Color.White (sq "e6"));

  check "queen attacks diagonally"
    (Movegen.attacks queen_pos Color.White (sq "h4"));

  check "queen attackers returns the queen square"
    (List.mem (sq "e1")
       (Movegen.attackers queen_pos Color.White (sq "e6")));

  (* Color filtering *)
  check "attacks ignores pieces of the wrong color"
    (not (Movegen.attacks rook_pos Color.Black (sq "e6")));

  (* Empty attackers list *)
  check "attackers returns an empty list when nothing attacks"
    (Movegen.attackers knight_pos Color.Black (sq "e4") = [])






(* ------------------------------------------------------------------ *)
(* Staged: the special rules, not implemented yet                      *)
(* ------------------------------------------------------------------ *)

let test_en_passant () =
  section "en passant";
  let p = play_all Position.initial [ "e2e4"; "a7a6"; "e4e5"; "d7d5" ] in
  check_string "a double push sets the target square" ~expected:"d6"
    ~actual:
      (match Position.en_passant p with
      | Some s -> Square.to_string s
      | None -> "-");
  let p2 = play p "e5d6" in
  check_string "the capturing pawn lands behind" ~expected:"P"
    ~actual:(at p2 "d6");
  check_string "the captured pawn is removed from d5" ~expected:"-"
    ~actual:(at p2 "d5");
  let quiet = play_all Position.initial [ "e2e4"; "a7a6" ] in
  check "any other move clears the target"
    (Position.en_passant quiet = None)

let test_promotion () =
  section "promotion";
  let board =
    Board.set
      (Board.set
         (Board.set Board.empty (sq "a7") (Some (Piece.make Color.White Piece.Pawn)))
         (sq "e1")
         (Some (Piece.make Color.White Piece.King)))
      (sq "e8")
      (Some (Piece.make Color.Black Piece.King))
  in
  let pos =
    Position.make ~board ~turn:Color.White ~castling:Castling.none
      ~en_passant:None ~halfmove_clock:0 ~fullmove_number:1
  in
  let promoted = play pos "a7a8q" in
  check_string "the pawn becomes a queen" ~expected:"Q" ~actual:(at promoted "a8");
  check_string "the pawn leaves the seventh rank" ~expected:"-"
    ~actual:(at promoted "a7")

let test_castling () =
  section "castling";
  let board =
    List.fold_left
      (fun b (name, piece) -> Board.set b (sq name) (Some piece))
      Board.empty
      [
        ("e1", Piece.make Color.White Piece.King);
        ("h1", Piece.make Color.White Piece.Rook);
        ("a1", Piece.make Color.White Piece.Rook);
        ("e8", Piece.make Color.Black Piece.King);
        ("h8", Piece.make Color.Black Piece.Rook);
      ]
  in
  let pos =
    Position.make ~board ~turn:Color.White ~castling:Castling.all
      ~en_passant:None ~halfmove_clock:0 ~fullmove_number:1
  in
  let short = play pos "e1g1" in
  check_string "the king reaches g1" ~expected:"K" ~actual:(at short "g1");
  check_string "the rook jumps to f1" ~expected:"R" ~actual:(at short "f1");
  check_string "h1 is vacated" ~expected:"-" ~actual:(at short "h1");
  check_string "castling costs both rights" ~expected:"kq"
    ~actual:(Castling.to_string (Position.castling short));
  let long = play pos "e1c1" in
  check_string "the queenside rook reaches d1" ~expected:"R"
    ~actual:(at long "d1");
  let king_moved = play pos "e1e2" in
  check_string "a king move costs both rights" ~expected:"kq"
    ~actual:(Castling.to_string (Position.castling king_moved));
  let rook_moved = play pos "h1g1" in
  check_string "a rook move costs one right" ~expected:"Qkq"
    ~actual:(Castling.to_string (Position.castling rook_moved));
  let rook_taken = play_all pos [ "h1h8" ] in
  check_string "capturing a rook costs its owner the right" ~expected:"Qq"
    ~actual:(Castling.to_string (Position.castling rook_taken))

let test_fen_parsing () =
  section "FEN parsing";
  (match Fen.to_position initial_fen with
  | Ok p ->
      check "the starting FEN parses back" (Position.equal p Position.initial)
  | Error m -> fail "the starting FEN parses back" m);
  let played = play_all Position.initial [ "e2e4"; "c7c5"; "g1f3" ] in
  (match Fen.to_position (fen played) with
  | Ok p -> check_string "any position round-trips" ~expected:(fen played)
              ~actual:(fen p)
  | Error m -> fail "any position round-trips" m);
  check "a FEN with seven ranks is rejected"
    (match Fen.to_position "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP w KQkq - 0 1" with
    | Error _ -> true
    | Ok _ -> false);
  check "an empty string is rejected"
    (match Fen.to_position "" with Error _ -> true | Ok _ -> false)
(* ------------------------------------------------------------------ *)
(* Rules (Shehroze)                                                    *)
(* ------------------------------------------------------------------ *)


(* expected answers here were worked out by hand on a board, not by
   running the code *)
let test_rules () =
  let position_with ?(turn = Color.White) ?(halfmove = 0) pieces =
    let board =
      List.fold_left
        (fun board (square, color, kind) ->
          Board.set board (sq square) (Some (Piece.make color kind)))
        Board.empty pieces
    in
    Position.make ~board ~turn ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:halfmove ~fullmove_number:1
  in
  let play_game texts =
    List.fold_left
      (fun g t -> Game.apply_unchecked g (mv t))
      (Game.create ()) texts
  in
  let status_is name expected g =
    check_string name ~expected:(Status.to_string expected)
      ~actual:(Status.to_string (Rules.status g))
  in

  (* start position *)
  check_int "20 legal moves at the start" ~expected:20
    ~actual:(List.length (Rules.legal_moves Position.initial));
  check "nobody is in check at the start"
    ((not (Rules.is_in_check Position.initial Color.White))
    && not (Rules.is_in_check Position.initial Color.Black));
  status_is "a new game is ongoing" Status.Ongoing (Game.create ());
  check_int "the g1 knight has 2 legal moves" ~expected:2
    ~actual:(List.length (Rules.legal_moves_from Position.initial (sq "g1")));

  (* is_legal *)
  check "e2e4 is legal" (Rules.is_legal Position.initial (mv "e2e4"));
  check "a rook jumping its own pawn is illegal"
    (not (Rules.is_legal Position.initial (mv "a1a8")));
  check "moving from an empty square is illegal"
    (not (Rules.is_legal Position.initial (mv "e4e5")));
  check "moving the other side's piece is illegal"
    (not (Rules.is_legal Position.initial (mv "e7e5")));

  (* check *)
  let rook_check =
    position_with
      [ ("e1", Color.White, Piece.King); ("e8", Color.Black, Piece.Rook);
        ("a8", Color.Black, Piece.King) ]
  in
  check "a rook on the open file gives check"
    (Rules.is_in_check rook_check Color.White);
  status_is "status reports check" (Status.Check Color.White)
    (Game.of_position rook_check);
  check "the king cant stay on the checked file"
    (not (Rules.is_legal rook_check (mv "e1e2")));
  check "the king can step off the file" (Rules.is_legal rook_check (mv "e1d1"));

  (* pins *)
  let pinned =
    position_with
      [ ("e1", Color.White, Piece.King); ("e2", Color.White, Piece.Bishop);
        ("e8", Color.Black, Piece.Rook); ("a8", Color.Black, Piece.King) ]
  in
  check_int "a pinned bishop has no legal moves" ~expected:0
    ~actual:(List.length (Rules.legal_moves_from pinned (sq "e2")));
  check "but the bishop still has pseudo-legal moves"
    (Movegen.pseudo_legal_from pinned (sq "e2") <> []);

  (* checkmate: fool's mate *)
  let fools = play_game [ "f2f3"; "e7e5"; "g2g4"; "d8h4" ] in
  status_is "fool's mate is checkmate for white" (Status.Checkmate Color.White)
    fools;
  check "white has no legal moves after fool's mate"
    (Rules.legal_moves (Game.position fools) = []);
  check "engine refuses a move after mate"
    (match Engine.play fools (mv "e2e4") with Error _ -> true | Ok _ -> false);

  (* stalemate: black king a8, white queen c7, black to move, not in check *)
  let stale =
    position_with ~turn:Color.Black
      [ ("a8", Color.Black, Piece.King); ("c7", Color.White, Piece.Queen);
        ("e1", Color.White, Piece.King) ]
  in
  check "stalemated king is not in check"
    (not (Rules.is_in_check stale Color.Black));
  status_is "no moves and no check is stalemate" (Status.Draw Status.Stalemate)
    (Game.of_position stale);

  (* fifty move rule *)
  status_is "halfmove clock at 100 is a draw" (Status.Draw Status.Fifty_move)
    (Game.of_position
       (position_with ~halfmove:100
          [ ("e1", Color.White, Piece.King); ("a1", Color.White, Piece.Rook);
            ("e8", Color.Black, Piece.King) ]));

  (* threefold: both knights out and back twice *)
  let shuffle = [ "g1f3"; "g8f6"; "f3g1"; "f6g8" ] in
  status_is "start position three times is a draw"
    (Status.Draw Status.Threefold_repetition)
    (play_game (shuffle @ shuffle));
  status_is "twice is not enough" Status.Ongoing (play_game shuffle);

  (* insufficient material *)
  let kings = [ ("e1", Color.White, Piece.King); ("e8", Color.Black, Piece.King) ] in
  check "king vs king" (Rules.is_insufficient_material (position_with kings));
  check "king and knight vs king"
    (Rules.is_insufficient_material
       (position_with (("b1", Color.White, Piece.Knight) :: kings)));
  check "king and rook is enough to mate"
    (not
       (Rules.is_insufficient_material
          (position_with (("a1", Color.White, Piece.Rook) :: kings))));
  check "a pawn is enough to mate"
    (not
       (Rules.is_insufficient_material
          (position_with (("a2", Color.White, Piece.Pawn) :: kings))));
  status_is "king vs king status is a draw"
    (Status.Draw Status.Insufficient_material)
    (Game.of_position (position_with kings))

(* ------------------------------------------------------------------ *)
(* Bot (Jah)                                                           *)
(* ------------------------------------------------------------------ *)

let test_bot () =
  let position_with ?(turn = Color.White) pieces =
    let board =
      List.fold_left
        (fun board (square, color, kind) ->
          Board.set board (sq square) (Some (Piece.make color kind)))
        Board.empty pieces
    in
    Position.make ~board ~turn ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in
  let rng () = Random.State.make [| 3110 |] in
  let choice strategy g =
    match Bot.choose ~strategy ~rng:(rng ()) g with
    | Some m -> Move.to_string m
    | None -> "none"
  in
  let is_legal_choice strategy g =
    match Bot.choose ~strategy ~rng:(rng ()) g with
    | Some m -> List.exists (Move.equal m) (Engine.legal_moves g)
    | None -> false
  in

  (* evaluate *)
  check_int "the start position is level" ~expected:0
    ~actual:(Bot.evaluate Position.initial);
  let kings = [ ("e1", Color.White, Piece.King); ("e8", Color.Black, Piece.King) ] in
  check_int "an extra white queen is +900" ~expected:900
    ~actual:
      (Bot.evaluate (position_with (("d1", Color.White, Piece.Queen) :: kings)));
  check_int "an extra black rook is -500" ~expected:(-500)
    ~actual:
      (Bot.evaluate (position_with (("a8", Color.Black, Piece.Rook) :: kings)));

  (* every strategy plays a legal move *)
  List.iter
    (fun (name, strategy) ->
      check (name ^ " plays a legal move at the start")
        (is_legal_choice strategy (Game.create ())))
    [ ("random", Bot.Random); ("greedy", Bot.Greedy_capture);
      ("avoid threats", Bot.Avoid_threats) ];
  check "with no strategy or rng given it still plays a legal move"
    (match Bot.choose (Game.create ()) with
    | Some m -> List.exists (Move.equal m) (Engine.legal_moves (Game.create ()))
    | None -> false);

  (* no moves means no choice *)
  let fools =
    List.fold_left
      (fun g t -> Game.apply_unchecked g (mv t))
      (Game.create ())
      [ "f2f3"; "e7e5"; "g2g4"; "d8h4" ]
  in
  check_string "the bot has nothing to play when mated" ~expected:"none"
    ~actual:(choice Bot.Avoid_threats fools);

  (* greedy takes the biggest piece on offer *)
  let offer =
    Game.of_position
      (position_with
         [ ("e1", Color.White, Piece.King); ("d1", Color.White, Piece.Rook);
           ("d7", Color.Black, Piece.Queen); ("a1", Color.White, Piece.Rook);
           ("a6", Color.Black, Piece.Pawn); ("h8", Color.Black, Piece.King) ])
  in
  check_string "greedy takes the queen over the pawn" ~expected:"d1d7"
    ~actual:(choice Bot.Greedy_capture offer);

  (* the queen on d4 can grab d6, but the e7 pawn guards it *)
  let poisoned =
    Game.of_position
      (position_with
         [ ("e1", Color.White, Piece.King); ("d4", Color.White, Piece.Queen);
           ("d6", Color.Black, Piece.Pawn); ("e7", Color.Black, Piece.Pawn);
           ("a8", Color.Black, Piece.King) ])
  in
  check_string "greedy grabs the guarded pawn" ~expected:"d4d6"
    ~actual:(choice Bot.Greedy_capture poisoned);
  check "avoid threats leaves the guarded pawn alone"
    (choice Bot.Avoid_threats poisoned <> "d4d6");

  (* the b6 bishop already attacks the d4 rook; a king move would leave it *)
  let threatened =
    Game.of_position
      (position_with
         [ ("e1", Color.White, Piece.King); ("d4", Color.White, Piece.Rook);
           ("b6", Color.Black, Piece.Bishop); ("h8", Color.Black, Piece.King) ])
  in
  check "avoid threats moves an attacked rook out of the way"
    (String.sub (choice Bot.Avoid_threats threatened) 0 2 = "d4");

  (* the e7 knight seems to guard d5, but the e2 rook pins it to the king *)
  let pinned_guard =
    Game.of_position
      (position_with
         [ ("a1", Color.White, Piece.King); ("d1", Color.White, Piece.Queen);
           ("e2", Color.White, Piece.Rook); ("d5", Color.Black, Piece.Pawn);
           ("e7", Color.Black, Piece.Knight); ("e8", Color.Black, Piece.King) ])
  in
  check_string "a pinned knight does not scare off the queen" ~expected:"d1d5"
    ~actual:(choice Bot.Avoid_threats pinned_guard);

  (* a seeded bot is reproducible *)
  check "the same seed gives the same move"
    (choice Bot.Random (Game.create ()) = choice Bot.Random (Game.create ()));

  (* bot against bot: every move it picks must be accepted by the engine *)
  let rec self_play g plies =
    if plies = 0 || Status.is_over (Engine.status g) then true
    else
      match Bot.choose ~strategy:Bot.Avoid_threats ~rng:(rng ()) g with
      | None -> false
      | Some m -> (
          match Engine.play g m with
          | Ok g' -> self_play g' (plies - 1)
          | Error _ -> false)
  in
  check "bot vs bot plays 100 plies without an illegal move"
    (self_play (Game.create ()) 100)

(* ------------------------------------------------------------------ *)
(* Edge cases the special rules are prone to getting wrong              *)
(* ------------------------------------------------------------------ *)

let position_of_fen text =
  match Fen.to_position text with
  | Ok p -> p
  | Error m -> failwith ("test bug: " ^ text ^ " did not parse: " ^ m)

let test_edge_cases () =
  section "edge cases";
  (* A pawn may capture and promote in the same move. *)
  let p =
    position_of_fen "r3k3/1P6/8/8/8/8/8/4K3 w q - 0 1"
  in
  let after = play p "b7a8q" in
  check_string "a capturing promotion leaves a queen" ~expected:"Q"
    ~actual:(at after "a8");
  check_string "capturing the rook on a8 kills black's queenside right"
    ~expected:"-"
    ~actual:(Castling.to_string (Position.castling after));
  (* A bishop capturing a rook destroys the right just as a rook would. *)
  let p = position_of_fen "r3k2r/8/8/8/8/8/6B1/4K3 w kq - 0 1" in
  let after = play p "g2a8" in
  check_string "a bishop taking the a8 rook kills the queenside right"
    ~expected:"k" ~actual:(Castling.to_string (Position.castling after));
  (* Only a double push sets a target; a single push must clear it. *)
  let p = position_of_fen "4k3/8/8/8/8/8/4P3/4K3 w - - 0 1" in
  check "a single push sets no target"
    (Position.en_passant (play p "e2e3") = None);
  check_string "a double push sets the skipped square" ~expected:"e3"
    ~actual:
      (match Position.en_passant (play p "e2e4") with
      | Some sq -> Square.to_string sq
      | None -> "-");
  (* Black's en passant works the same way, one rank lower. *)
  let p = position_of_fen "4k3/8/8/8/3pP3/8/8/4K3 b - e3 0 1" in
  let after = play p "d4e3" in
  check_string "black captures en passant onto e3" ~expected:"p"
    ~actual:(at after "e3");
  check_string "the white pawn on e4 is removed" ~expected:"-"
    ~actual:(at after "e4");
  (* Queenside castling moves the rook three files, not two. *)
  let p = position_of_fen "4k3/8/8/8/8/8/8/R3K3 w Q - 0 1" in
  let after = play p "e1c1" in
  check_string "the king lands on c1" ~expected:"K" ~actual:(at after "c1");
  check_string "the rook lands on d1" ~expected:"R" ~actual:(at after "d1");
  check_string "a1 is vacated" ~expected:"-" ~actual:(at after "a1");
  (* The clock counts plies, and a capture resets it however deep it is. *)
  let p = position_of_fen "4k3/8/8/8/8/8/8/4K2R w K - 37 20" in
  check_int "a quiet move advances the clock" ~expected:38
    ~actual:(Position.halfmove_clock (play p "h1h2"))

let test_fen_errors () =
  section "FEN errors";
  let rejects name text =
    check name (match Fen.to_position text with Error _ -> true | Ok _ -> false)
  in
  rejects "too few fields" "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w";
  rejects "a rank that is too short" "8/8/8/8/8/8/8/7 w - - 0 1";
  rejects "a rank with nine pieces" "8/8/8/8/8/8/8/ppppppppp w - - 0 1";
  rejects "a rank whose digits overrun" "8/8/8/8/8/8/8/44p w - - 0 1";
  (* Non-maximal runs describe the right number of squares, so they parse.
     Standard FEN would write "8", but there is nothing ambiguous about "44"
     and rejecting it would only make hand-typed positions harder to use. *)
  check "a non-maximal run of empties is accepted"
    (match Fen.to_position "8/8/8/8/8/8/8/44 w - - 0 1" with
    | Ok _ -> true
    | Error _ -> false);
  rejects "an unknown piece letter" "8/8/8/8/8/8/8/7X w - - 0 1";
  rejects "a bad side to move" "8/8/8/8/8/8/8/8 x - - 0 1";
  rejects "a bad castling field" "8/8/8/8/8/8/8/8 w KZ - 0 1";
  rejects "a bad en passant square" "8/8/8/8/8/8/8/8 w - e9 0 1";
  rejects "a negative clock" "8/8/8/8/8/8/8/8 w - - -1 1";
  (* Extra spaces between fields are tolerated, since people hand-type these. *)
  check "extra spaces are tolerated"
    (match Fen.to_position "8/8/8/8/8/8/8/8  w - -  0 1" with
    | Ok _ -> true
    | Error _ -> false)
(* ------------------------------------------------------------------ *)
(* Rules: perft and special-move legality (Shehroze)                   *)
(* ------------------------------------------------------------------ *)

(* builds a position from FEN, a broken FEN is a broken test *)
let pos_of_fen fen =
  match Fen.to_position fen with
  | Ok p -> p
  | Error e -> failwith ("test bug: bad FEN " ^ fen ^ ": " ^ e)

(* perft = count every legal move sequence [depth] plies deep. one wrong
   rule anywhere makes the total wrong, so matching the published numbers
   is strong evidence movegen + rules are right together *)
let rec perft pos depth =
  if depth = 0 then 1
  else
    List.fold_left
      (fun total m -> total + perft (Position.apply_unchecked pos m) (depth - 1))
      0 (Rules.legal_moves pos)

let check_perft name fen expected =
  let pos = pos_of_fen fen in
  List.iteri
    (fun i n ->
      check_int
        (Printf.sprintf "perft %s depth %d" name (i + 1))
        ~expected:n ~actual:(perft pos (i + 1)))
    expected

(* the start position has no castling or en passant in 3 plies, so this
   one works without those features *)
let test_perft_start () =
  section "perft: start position";
  check_perft "start" "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
    [ 20; 400; 8902; 197281 ]

(* numbers are the published ones (chessprogramming.org perft results), not
   ours, so a single wrong rule anywhere changes a total *)
let test_perft_special () =
  section "perft: tricky positions";
  check_perft "kiwipete"
    "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"
    [ 48; 2039; 97862 ];
  check_perft "en passant" "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1"
    [ 14; 191; 2812; 43238 ];
  check_perft "promotions"
    "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1"
    [ 6; 264; 9467 ];
  check_perft "position 5"
    "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8"
    [ 44; 1486; 62379 ]

(* castling has extra rules on top of "dont end in check": you cant castle
   out of check or through an attacked square. the square the rook passes
   (b1 when castling long) is allowed to be attacked. positions worked out
   by hand *)
let test_rules_special () =
  section "rules: castling and en passant legality";
  let legal fen m = Rules.is_legal (pos_of_fen fen) (mv m) in
  let open_board = "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1" in
  check "castle short with a clear path" (legal open_board "e1g1");
  check "castle long with a clear path" (legal open_board "e1c1");
  let in_check = "4r1k1/8/8/8/8/8/8/R3K2R w KQ - 0 1" in
  check "cant castle short out of check" (not (legal in_check "e1g1"));
  check "cant castle long out of check" (not (legal in_check "e1c1"));
  let f1_attacked = "5rk1/8/8/8/8/8/8/R3K2R w KQ - 0 1" in
  check "cant castle through an attacked f1" (not (legal f1_attacked "e1g1"));
  check "the other side is still fine" (legal f1_attacked "e1c1");
  check "cant castle into check on g1"
    (not (legal "6rk/8/8/8/8/8/8/R3K2R w KQ - 0 1" "e1g1"));
  check "b1 attacked doesnt stop castling long"
    (legal "1r4k1/8/8/8/8/8/8/R3K2R w KQ - 0 1" "e1c1");
  check "no castling without the right"
    (not (legal "r3k2r/8/8/8/8/8/8/R3K2R w - - 0 1" "e1g1"));
  (* en passant: taking removes two pawns from the 5th rank at once, which
     can open the rank to a rook *)
  check "en passant is legal normally"
    (legal "8/8/8/K2pP3/8/8/8/7k w - d6 0 1" "e5d6");
  check "en passant cant expose your own king"
    (not (legal "8/8/8/K2pP2r/8/8/8/7k w - d6 0 1" "e5d6"))

(* more rules cases: double check, the three ways out of check, en passant
   out of check, and the black side getting mated / checked. positions
   worked out by hand *)
let test_rules_more () =
  section "rules: escaping check";
  let play_from fen moves =
    List.fold_left
      (fun g m ->
        match Engine.play g (mv m) with
        | Ok g -> g
        | Error e -> failwith ("test bug: " ^ Engine.error_to_string e))
      (Game.of_position (pos_of_fen fen))
      moves
  in
  let status_is name expected g =
    check_string name ~expected:(Status.to_string expected)
      ~actual:(Status.to_string (Rules.status g))
  in
  let start = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" in

  (* double check: rook on e8 and bishop on b4 both hit e1. blocking or
     taking one of them still leaves the other, so only the king can move *)
  let double = pos_of_fen "k3r3/8/8/R7/1b6/8/2N5/4K3 w - - 0 1" in
  check "in double check only the king moves"
    (List.for_all
       (fun (m : Move.t) -> Square.equal m.from (sq "e1"))
       (Rules.legal_moves double));
  check "taking one checker isnt enough"
    (not (Rules.is_legal double (mv "c2b4")));
  check "blocking one checker isnt enough"
    (not (Rules.is_legal double (mv "a5e5")));

  (* single check from the e8 rook: move the king, block, or capture *)
  let rook_check = pos_of_fen "k3r2R/8/8/8/R7/8/P7/4K3 w - - 0 1" in
  check "the king can step out of check" (Rules.is_legal rook_check (mv "e1d1"));
  check "the king cant stay on the file"
    (not (Rules.is_legal rook_check (mv "e1e2")));
  check "another piece can block" (Rules.is_legal rook_check (mv "a4e4"));
  check "the checker can be captured" (Rules.is_legal rook_check (mv "h8e8"));
  check "an unrelated move is illegal"
    (not (Rules.is_legal rook_check (mv "a2a3")));

  (* d7d5 gives check to the king on e4. taking it en passant removes the
     checker, so it's legal *)
  let ep = play_from "k7/3p4/8/4P3/4K3/8/8/8 b - - 0 1" [ "d7d5" ] in
  status_is "a double push can give check" (Status.Check Color.White) ep;
  check "en passant can capture the checking pawn"
    (Rules.is_legal (Game.position ep) (mv "e5d6"));
  check "pushing the other pawn doesnt help"
    (not (Rules.is_legal (Game.position ep) (mv "e5e6")));

  (* scholar's mate: this time black is the one mated *)
  let scholars =
    play_from start
      [ "e2e4"; "e7e5"; "f1c4"; "b8c6"; "d1h5"; "g8f6"; "h5f7" ]
  in
  status_is "scholar's mate is checkmate for black"
    (Status.Checkmate Color.Black) scholars;
  check "black has no legal moves" (Rules.legal_moves (Game.position scholars) = []);

  (* queen on h5 checks the black king through f7 *)
  let black_check = play_from start [ "e2e4"; "f7f6"; "d1h5" ] in
  status_is "black can be in check" (Status.Check Color.Black) black_check;
  check "black can block with g6"
    (Rules.is_legal (Game.position black_check) (mv "g7g6"));
  check "black cant ignore the check"
    (not (Rules.is_legal (Game.position black_check) (mv "a7a6")))

(* ------------------------------------------------------------------ *)
(* Coverage gaps found with Bisect (Jah)                               *)
(* ------------------------------------------------------------------ *)

(* Engine is the front door the interface uses, so its refusals matter as
   much as its successes. Expected answers come from engine.mli. *)
let test_engine () =
  section "engine";
  let start = Engine.new_game () in
  check "a new game starts at the start position"
    (Position.equal (Game.position start) Position.initial);
  check_int "a new game has 20 legal moves" ~expected:20
    ~actual:(List.length (Engine.legal_moves start));
  check_string "a new game is ongoing"
    ~expected:(Status.to_string Status.Ongoing)
    ~actual:(Status.to_string (Engine.status start));

  (* play *)
  (match Engine.play start (mv "e2e4") with
  | Ok g ->
      check_string "e2e4 moves the pawn" ~expected:"P"
        ~actual:(at (Game.position g) "e4")
  | Error _ -> check "e2e4 is accepted" false);
  check "e2e5 is refused as illegal"
    (match Engine.play start (mv "e2e5") with
    | Error (Engine.Illegal_move m) -> Move.equal m (mv "e2e5")
    | _ -> false);
  check "moving Black's piece on White's turn is refused"
    (match Engine.play start (mv "e7e5") with
    | Error (Engine.Illegal_move _) -> true
    | _ -> false);
  let mated =
    List.fold_left
      (fun g t -> Result.get_ok (Engine.play g (mv t)))
      start
      [ "f2f3"; "e7e5"; "g2g4"; "d8h4" ]
  in
  check "a move after mate reports the game as over"
    (match Engine.play mated (mv "e2e4") with
    | Error (Engine.Game_already_over (Status.Checkmate Color.White)) -> true
    | _ -> false);

  (* undo *)
  check "undo at the start has nothing to take back"
    (match Engine.undo start with
    | Error Engine.Nothing_to_undo -> true
    | _ -> false);
  check "undo after a move returns to the start"
    (match Engine.play start (mv "g1f3") with
    | Ok g -> (
        match Engine.undo g with
        | Ok g' -> Position.equal (Game.position g') Position.initial
        | Error _ -> false)
    | Error _ -> false);
  check "undo works after mate"
    (match Engine.undo mated with Ok _ -> true | Error _ -> false);

  (* messages: the .mli only promises something fit to show a player, so
     check they say something and tell the errors apart *)
  let illegal = Engine.error_to_string (Engine.Illegal_move (mv "e2e5")) in
  let over =
    Engine.error_to_string
      (Engine.Game_already_over (Status.Checkmate Color.White))
  in
  let nothing = Engine.error_to_string Engine.Nothing_to_undo in
  check "every error has a message"
    (illegal <> "" && over <> "" && nothing <> "");
  check "the three errors read differently"
    (illegal <> over && over <> nothing && illegal <> nothing)

let test_game_accessors () =
  section "game accessors";
  let g =
    List.fold_left
      (fun g t -> Game.apply_unchecked g (mv t))
      (Game.create ()) [ "e2e4"; "e7e5" ]
  in
  check "the board is the current position's board"
    (Board.equal (Game.board g) (Position.board (Game.position g)));
  check "after two plies it is White's turn"
    (Color.equal (Game.turn g) Color.White);
  check_int "history has one entry per ply" ~expected:2
    ~actual:(List.length (Game.history g));
  (match Game.history g with
  | (before, last) :: _ ->
      check "history is newest first" (Move.equal last (mv "e7e5"));
      check_string "and pairs a move with the position before it"
        ~expected:"p" ~actual:(at before "e7")
  | [] -> check "history is not empty" false);
  check "a new game has no history" (Game.history (Game.create ()) = [])

(* the rules tests cover king and knight; king and bishop is the other
   one-minor-piece case in rules.mli *)
let test_insufficient_bishop () =
  section "insufficient material: bishop";
  let pos =
    Position.make
      ~board:
        (List.fold_left
           (fun b (s, c, k) -> Board.set b (sq s) (Some (Piece.make c k)))
           Board.empty
           [ ("e1", Color.White, Piece.King); ("c8", Color.Black, Piece.Bishop);
             ("e8", Color.Black, Piece.King) ])
      ~turn:Color.White ~castling:Castling.none ~en_passant:None
      ~halfmove_clock:0 ~fullmove_number:1
  in
  check "king and bishop vs king is a dead draw"
    (Rules.is_insufficient_material pos)

(* Bot against bot until the game ends. The fifty-move and repetition rules
   mean every game must finish, so reaching the ply cap is itself a failure.
   Checks every move is accepted and that the final status is consistent
   with the final position. *)
let test_bot_full_games () =
  section "bot: full games";
  let play_out ~white ~black seed =
    let rng = Random.State.make [| seed |] in
    let rec go g plies =
      let status = Engine.status g in
      if Status.is_over status then Ok (g, status)
      else if plies = 0 then Error "hit the ply cap"
      else
        let strategy =
          if Color.equal (Game.turn g) Color.White then white else black
        in
        match Bot.choose ~strategy ~rng g with
        | None -> Error "no move offered while the game was still on"
        | Some m -> (
            match Engine.play g m with
            | Ok g' -> go g' (plies - 1)
            | Error e -> Error (Engine.error_to_string e))
    in
    go (Engine.new_game ()) 6000
  in
  let consistent g status =
    let pos = Game.position g in
    let no_moves = Rules.legal_moves pos = [] in
    match status with
    | Status.Checkmate c ->
        no_moves && Color.equal c (Game.turn g)
        && Rules.is_in_check pos c
    | Status.Draw Status.Stalemate ->
        no_moves && not (Rules.is_in_check pos (Game.turn g))
    | Status.Draw _ -> not no_moves
    | Status.Ongoing | Status.Check _ -> false
  in
  List.iter
    (fun (name, white, black) ->
      List.iter
        (fun seed ->
          let label = Printf.sprintf "%s, seed %d" name seed in
          match play_out ~white ~black seed with
          | Ok (g, status) ->
              check (label ^ ": ends in mate or a draw that fits the board")
                (consistent g status)
          | Error why ->
              check_string (label ^ ": plays to the end") ~expected:"finished"
                ~actual:why)
        [ 1; 2; 3 ])
    [ ("random vs random", Bot.Random, Bot.Random);
      ("greedy vs greedy", Bot.Greedy_capture, Bot.Greedy_capture);
      ("avoid threats vs avoid threats", Bot.Avoid_threats, Bot.Avoid_threats);
      ("avoid threats vs random", Bot.Avoid_threats, Bot.Random) ]

(* ------------------------------------------------------------------ *)
(* Rules of the game's end, checked against the rules of chess         *)
(* ------------------------------------------------------------------ *)

(* Square colors were checked on a board: a1, c1, b2, d4 and f4 are dark;
   c4 is light. *)
let test_rule_edge_cases () =
  let play_from fen moves =
    List.fold_left
      (fun g m ->
        match Engine.play g (mv m) with
        | Ok g -> g
        | Error e -> failwith ("test bug: " ^ Engine.error_to_string e))
      (Game.of_position (pos_of_fen fen))
      moves
  in
  let status_is name expected g =
    check_string name ~expected:(Status.to_string expected)
      ~actual:(Status.to_string (Engine.status g))
  in
  let start = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" in

  (* threefold repetition and en passant *)
  let g =
    play_from start
      [ "e2e4"; "g8f6"; "g1f3"; "f6g8"; "f3g1"; "g8f6"; "g1f3"; "f6g8"; "f3g1" ]
  in
  check_int "an en passant square nobody can use does not make a position \
             different" ~expected:3 ~actual:(Rules.repetition_count g);
  status_is "so the third time is a draw"
    (Status.Draw Status.Threefold_repetition) g;
  let shuffle = [ "e1e2"; "e8e7"; "e2e1"; "e7e8" ] in
  let g =
    play_from "4k3/3p4/8/4P3/8/8/8/4K3 b - - 0 1"
      ("d7d5" :: shuffle @ shuffle)
  in
  check_int "an en passant capture that could be made does" ~expected:2
    ~actual:(Rules.repetition_count g);
  status_is "so the same placement twice more is not yet a draw"
    Status.Ongoing g;

  (* positions where nobody can mate *)
  let dead fen = Rules.is_insufficient_material (pos_of_fen fen) in
  check "king and bishop against king and bishop, both on dark squares"
    (dead "4k3/8/8/8/5b2/8/8/2B1K3 w - - 0 1");
  check "any number of bishops, all on one color"
    (dead "4k3/8/8/8/5b2/8/1B6/2B1K3 w - - 0 1");
  check "bishops on both colors can still mate"
    (not (dead "4k3/8/8/8/2b5/8/8/2B1K3 w - - 0 1"));
  check "two knights can still mate"
    (not (dead "4k3/8/8/8/8/8/8/1N2KN2 w - - 0 1"));
  check "bishop and knight can still mate"
    (not (dead "4k3/8/8/8/8/8/8/1N2KB2 w - - 0 1"));
  check "a single pawn can still mate"
    (not (dead "4k3/8/8/8/8/8/4P3/4K3 w - - 0 1"));
  status_is "same-colored bishops are a draw at once"
    (Status.Draw Status.Insufficient_material)
    (Game.of_position (pos_of_fen "4k3/8/8/8/5b2/8/8/2B1K3 w - - 0 1"));

  (* the fifty-move rule *)
  status_is "a mate on the hundredth quiet move is still a mate"
    (Status.Checkmate Color.Black)
    (play_from "6k1/5ppp/8/8/8/8/8/R5K1 w - - 99 80" [ "a1a8" ]);
  status_is "a quiet move reaching the hundredth is a draw"
    (Status.Draw Status.Fifty_move)
    (play_from "6k1/5ppp/8/8/8/8/8/R5K1 w - - 99 80" [ "a1a2" ]);
  check_int "an en passant capture resets the count" ~expected:0
    ~actual:
      (Position.halfmove_clock
         (Game.position
            (play_from "4k3/8/8/3pP3/8/8/8/4K3 w - d6 40 60" [ "e5d6" ])));
  check_int "a promotion resets the count" ~expected:0
    ~actual:
      (Position.halfmove_clock
         (Game.position
            (play_from "8/P3k3/8/8/8/8/8/4K3 w - - 40 60" [ "a7a8q" ])))

(* ------------------------------------------------------------------ *)
(* Runner                                                              *)
(* ------------------------------------------------------------------ *)

let tests =
  [
    ("squares", test_squares);
    ("pieces", test_pieces);
    ("moves", test_moves);
    ("castling rights", test_castling_rights);
    ("board", test_board);
    ("positions", test_position);
    ("ordinary moves", test_ordinary_moves);
    ("games", test_game);
    ("FEN printing", test_fen_printing);
    ("move generation", test_move_generation);
    ("attacks", test_attacks);
    ("rules", test_rules);
    ("perft: start", test_perft_start);
    ("en passant", test_en_passant);
    ("promotion", test_promotion);
    ("castling", test_castling);
    ("FEN parsing", test_fen_parsing);
    ("FEN errors", test_fen_errors);
    ("edge cases", test_edge_cases);
    ("bot", test_bot);
    ("engine", test_engine);
    ("game accessors", test_game_accessors);
    ("insufficient material: bishop", test_insufficient_bishop);
    ("bot: full games", test_bot_full_games);
    ("rules: castling and en passant", test_rules_special);
    ("rules: castling and en passant", test_rules_special);
    ("rules: escaping check", test_rules_more);
    ("perft: tricky positions", test_perft_special);
    ("rules: repetition, dead positions, fifty moves", test_rule_edge_cases);
  ]

let suite =
  "chessOCaml" >::: List.map (fun (name, f) -> name >:: fun _ -> f ()) tests

let () = run_test_tt_main suite
