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
(* The screen                                                          *)
(* ------------------------------------------------------------------ *)

let render s =
  Render.ascii ~style:(Session.style s) ~perspective:(Session.perspective s)
    ~highlights:(highlights s)
    (Game.board (Session.game s))
  ^ status_line s ^ "\n"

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

let move_list ?(max_rows = 10) s =
  let all = List.map format_row (rows (Session.game s)) in
  let max_rows = max 2 max_rows in
  (* The "..." line counts toward [max_rows], so the list's height is fixed
     once it is full. *)
  let lines =
    if List.length all <= max_rows then all
    else "  ..." :: last (max_rows - 1) all
  in
  String.concat "" (List.map (fun line -> line ^ "\n") lines)
