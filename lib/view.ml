(** What the player sees. Owner: Amine. Backup: Yedidia. *)

(* "White" or "Black", from [Color.to_string] as in Session. *)
let side color = String.capitalize_ascii (Color.to_string color)

(* ------------------------------------------------------------------ *)
(* Highlights                                                          *)
(* ------------------------------------------------------------------ *)

let last_move_highlights game =
  match Game.history game with
  | [] -> []
  | (_, (move : Move.t)) :: _ ->
      [ (move.from, Render.Last_move); (move.to_, Render.Last_move) ]

let check_highlights game =
  let king_of color =
    match Board.find_king (Game.board game) color with
    | Some square -> [ (square, Render.Check) ]
    | None -> [] (* a test position may have no king *)
  in
  match Engine.status game with
  | Status.Check color | Status.Checkmate color -> king_of color
  | Status.Ongoing | Status.Draw _ -> []

let selection_highlights game = function
  | None -> []
  | Some square ->
      let targets =
        List.filter_map
          (fun (m : Move.t) ->
            if Square.equal m.from square then Some (m.to_, Render.Target)
            else None)
          (Engine.legal_moves game)
      in
      (square, Render.Selected) :: targets

let highlights s =
  let game = Session.game s in
  last_move_highlights game @ check_highlights game
  @ selection_highlights game (Session.selected s)

(* ------------------------------------------------------------------ *)
(* Status line                                                         *)
(* ------------------------------------------------------------------ *)

let outcome game =
  let turn = Game.turn game in
  let position = Game.position game in
  let last_move =
    match Game.history game with
    | [] -> ""
    | (_, move) :: _ -> " Last move: " ^ Move.to_string move ^ "."
  in
  let to_move check =
    Printf.sprintf "Move %d. %s to move%s.%s"
      (Position.fullmove_number position)
      (side turn) check last_move
  in
  match Engine.status game with
  | Status.Ongoing -> to_move ""
  | Status.Check _ -> to_move ", in check"
  | Status.Checkmate loser ->
      Printf.sprintf "Checkmate: %s wins." (side (Color.opposite loser))
  | Status.Draw _ as draw ->
      String.capitalize_ascii (Status.to_string draw) ^ "."

let status_line s =
  let game = outcome (Session.game s) in
  match Session.bot s with
  | None -> game
  | Some computer ->
      Printf.sprintf "%s (The computer plays %s.)" game (side computer)

(* ------------------------------------------------------------------ *)
(* The move list                                                       *)
(* ------------------------------------------------------------------ *)

(* One numbered row of the list: a move number with White's move and
   Black's. Either can be missing: Black's when White has just moved, and
   White's when the game started with Black to move. *)
type row = {
  number : int;
  white : string option;
  black : string option;
}

(* The rows, oldest first. Each move is written in standard algebraic
   notation from the position it was played in, which [Game.history]
   keeps. *)
let rows game =
  let add rows (pos, move) =
    let san = Some (Notation.to_san pos move) in
    let number = Position.fullmove_number pos in
    match (Position.turn pos, rows) with
    | Color.White, _ -> { number; white = san; black = None } :: rows
    | Color.Black, last :: rest when last.number = number && last.black = None
      ->
        { last with black = san } :: rest
    | Color.Black, _ -> { number; white = None; black = san } :: rows
  in
  List.rev (List.fold_left add [] (List.rev (Game.history game)))

let format_row r =
  let cell = function Some san -> san | None -> "..." in
  match r.black with
  | None -> Printf.sprintf "%3d. %s" r.number (cell r.white)
  | Some black ->
      Printf.sprintf "%3d. %-8s %s" r.number (cell r.white) black

(* [last n xs] is the final [n] elements of [xs]. *)
let last n xs =
  let extra = List.length xs - n in
  List.filteri (fun i _ -> i >= extra) xs

let move_list ?max_rows s =
  let all = List.map format_row (rows (Session.game s)) in
  match max_rows with
  | Some max_rows when List.length all > max 2 max_rows ->
      (* The "..." line counts toward [max_rows], so the list's height is
         fixed once it is full. *)
      "  ..." :: last (max 2 max_rows - 1) all
  | _ -> all

(* ------------------------------------------------------------------ *)
(* Describing a move                                                   *)
(* ------------------------------------------------------------------ *)

let kind_name : Piece.kind -> string = function
  | Pawn -> "pawn"
  | Knight -> "knight"
  | Bishop -> "bishop"
  | Rook -> "rook"
  | Queen -> "queen"
  | King -> "king"

let describe_move pos (move : Move.t) =
  let san = Notation.to_san pos move in
  let from = Square.to_string move.from and to_ = Square.to_string move.to_ in
  let body =
    match Position.piece_at pos move.from with
    | None -> "not a move in this position"
    | Some piece -> (
        let mover = kind_name piece.kind in
        let files = Square.file move.to_ - Square.file move.from in
        let target = Position.piece_at pos move.to_ in
        let promotion =
          match move.promotion with
          | Some kind -> " and becomes a " ^ kind_name kind
          | None -> ""
        in
        match (piece.kind, target) with
        | King, _ when abs files = 2 ->
            if files > 0 then "castles kingside" else "castles queenside"
        | Pawn, None when files <> 0 ->
            (* A pawn moving diagonally to an empty square takes en passant:
               the pawn it takes stands beside it, not on [to_]. *)
            Printf.sprintf "the pawn on %s takes the pawn on %c%c en passant"
              from to_.[0] from.[1]
        | _, Some victim ->
            Printf.sprintf "the %s on %s takes the %s on %s%s" mover from
              (kind_name victim.kind) to_ promotion
        | _, None ->
            Printf.sprintf "the %s moves from %s to %s%s" mover from to_
              promotion)
  in
  let after = Position.apply_unchecked pos move in
  let ending =
    if not (Rules.is_in_check after (Position.turn after)) then ""
    else if Rules.legal_moves after = [] then ", checkmate"
    else ", check"
  in
  san ^ ": " ^ body ^ ending ^ "."

(* ------------------------------------------------------------------ *)
(* The screen                                                          *)
(* ------------------------------------------------------------------ *)

let render ?outline_pawn s =
  Render.ascii ~style:(Session.style s) ~perspective:(Session.perspective s)
    ~highlights:(highlights s) ?outline_pawn
    (Game.board (Session.game s))
  ^ status_line s ^ "\n"

