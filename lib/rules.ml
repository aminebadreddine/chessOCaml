(** Legality and game outcome. Owner: Shehroze. Backup: Jah. *)

(* is [color]'s king attacked rn. no king on the board (some test
   positions) just counts as not in check *)
let is_in_check (pos : Position.t) (color : Color.t) : bool =
  match Board.find_king (Position.board pos) color with
  | None -> false
  | Some king_sq -> Movegen.attacks pos (Color.opposite color) king_sq

(* castling is the one move where checking where the king lands isnt enough.
   you also cant castle out of check or through an attacked square.
   movegen doesnt make castling moves yet but once it does this catches them.
   a castle = the king moving two files *)
let castle_ok (pos : Position.t) (move : Move.t) : bool =
  let me = Position.turn pos in
  match Position.piece_at pos move.from with
  | Some { Piece.kind = Piece.King; _ }
    when abs (Square.file move.to_ - Square.file move.from) = 2 -> (
      let step = if Square.file move.to_ > Square.file move.from then 1 else -1 in
      match Square.shift move.from ~df:step ~dr:0 with
      | None -> false
      | Some middle ->
          (not (is_in_check pos me))
          && not (Movegen.attacks pos (Color.opposite me) middle))
  | _ -> true

(* the actual filter. play the move, and its legal if my king isnt attacked
   after. NOTE: turn has already flipped after apply_unchecked so we grab
   [me] before playing it *)
let keep_legal (pos : Position.t) (moves : Move.t list) : Move.t list =
  let me = Position.turn pos in
  List.filter
    (fun m ->
      castle_ok pos m && not (is_in_check (Position.apply_unchecked pos m) me))
    moves

let legal_moves (pos : Position.t) : Move.t list =
  keep_legal pos (Movegen.pseudo_legal pos)

let legal_moves_from (pos : Position.t) (sq : Square.t) : Move.t list =
  keep_legal pos (Movegen.pseudo_legal_from pos sq)

(* legal = shows up in the legal list. this also throws out junk like a1a8
   that isnt even pseudo legal. only gen moves from that one square so its
   not slow *)
let is_legal (pos : Position.t) (move : Move.t) : bool =
  List.exists (Move.equal move) (legal_moves_from pos move.from)

(* only kings left, or kings + one bishop/knight total *)
(* only kings left, kings + one knight, or kings + bishops that all stand on
   one color of square (any number, either side): a bishop never leaves its
   color, so none of them can ever cover the other color, and no mate is
   possible *)
let is_insufficient_material (pos : Position.t) : bool =
  let others =
    List.filter
      (fun (_, (p : Piece.t)) -> p.kind <> Piece.King)
      (Board.to_list (Position.board pos))
  in
  let square_color sq = (Square.file sq + Square.rank sq) mod 2 in
  match others with
  | [] -> true
  | [ (_, (p : Piece.t)) ] when p.kind = Piece.Knight -> true
  | (first, _) :: _ ->
      List.for_all
        (fun (sq, (p : Piece.t)) ->
          p.kind = Piece.Bishop && square_color sq = square_color first)
        others

(* the en passant square, only if a legal en passant capture onto it exists.
   a double push always sets the square, but by the rules two positions
   differ only if the en passant capture can actually be made *)
let usable_en_passant (pos : Position.t) : Square.t option =
  match Position.en_passant pos with
  | None -> None
  | Some target ->
      let is_pawn sq =
        match Position.piece_at pos sq with
        | Some { Piece.kind = Piece.Pawn; _ } -> true
        | _ -> false
      in
      if
        List.exists
          (fun (m : Move.t) -> Square.equal m.to_ target && is_pawn m.from)
          (legal_moves pos)
      then Some target
      else None

(* same pieces, same side to move, same castling rights, same en passant
   captures: the rule's meaning of "the same position". the cheap tests go
   first so legal moves are only worked out for real candidates *)
let same_for_repetition (a : Position.t) (b : Position.t) : bool =
  Board.equal (Position.board a) (Position.board b)
  && Color.equal (Position.turn a) (Position.turn b)
  && Castling.equal (Position.castling a) (Position.castling b)
  && Option.equal Square.equal (usable_en_passant a) (usable_en_passant b)

let repetition_count (g : Game.t) : int =
  let current = Game.position g in
  1
  + List.length
      (List.filter
         (fun (pos, _) -> same_for_repetition pos current)
         (Game.history g))

(* order matters: no moves left decides it first (mate or stalemate),
   then the draws, then check *)
let status (g : Game.t) : Status.t =
  let pos = Game.position g in
  let me = Position.turn pos in
  let in_check = is_in_check pos me in
  if legal_moves pos = [] then
    if in_check then Status.Checkmate me else Status.Draw Status.Stalemate
  else if Game.is_fifty_move_draw g then Status.Draw Status.Fifty_move
  else if repetition_count g >= 3 then
    Status.Draw Status.Threefold_repetition
  else if is_insufficient_material pos then
    Status.Draw Status.Insufficient_material
  else if in_check then Status.Check me
  else Status.Ongoing