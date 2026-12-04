(** Pseudo-legal move generation. Owner: Xavier. Backup: Amine. *)



(* ------------------------------------------------------------------ *)
(* Psuedo legal helpers                                               *)
(* ------------------------------------------------------------------ *)



(** Creates a square.t list representing all psuedo-reachable squares from this knight *)
let knight_move_helper (_pos : Position.t) (_sq : Square.t) : Square.t list = 
  (
    let (sq_list : Square.t  option list) = [] in 
    let rank = Square.rank _sq in 
    let file = Square.file _sq in 

    let sq_list =  Square.make ~file:(file -2) ~rank:(rank -1 ) :: Square.make ~file:(file -2) ~rank:(rank + 1) :: Square.make ~file:(file + 2) ~rank:(rank -1 ) :: Square.make ~file:(file + 2) ~rank:(rank + 1) :: Square.make ~file:(file - 1) ~rank:(rank - 2) :: Square.make ~file:(file -1) ~rank:(rank + 2) :: Square.make ~file:(file + 1) ~rank:(rank - 2) :: Square.make ~file:(file + 1) ~rank:(rank + 2) :: sq_list in 

    let result = List.filter (fun a -> match a with | None -> false | Some _ -> true) sq_list in 
    let result = List.map (fun a -> match a with | Some square -> square | _ -> assert false) result in  
    result
  )


let king_castling_helper  (_pos : Position.t) (_sq : Square.t) : Square.t list = 

  let castle = Position.castling _pos in 
  let piece_op = Position.piece_at _pos _sq in 
  match piece_op with 
  | None -> []
  |Some piece -> match piece.color with 
    | Color.Black ->(
    if piece.kind <> Piece.King then []
    else
      match Square.make ~file:4 ~rank:7 with
      | None -> []
      | Some king_start ->
          if _sq <> king_start then []
          else
            let canKing =
              Castling.mem castle Color.Black Castling.Kingside
            in
            let canQueen =
              Castling.mem castle Color.Black Castling.Queenside
            in

            let empty file =
              match Square.make ~file ~rank:7 with
              | None -> false
              | Some sq -> Position.piece_at _pos sq = None
            in

            let has_black_rook file =
              match Square.make ~file ~rank:7 with
              | None -> false
              | Some sq ->
                  match Position.piece_at _pos sq with
                  | Some rook ->
                      rook.color = Color.Black && rook.kind = Piece.Rook
                  | None -> false
            in

            let king_side =
              canKing && has_black_rook 7 && empty 5 && empty 6
            in

            let queen_side =
              canQueen && has_black_rook 0
              && empty 1 && empty 2 && empty 3
            in

            let king_destination =
              if king_side then
                match Square.make ~file:6 ~rank:7 with
                | Some sq -> [sq]
                | None -> []
              else []
            in

            let queen_destination =
              if queen_side then
                match Square.make ~file:2 ~rank:7 with
                | Some sq -> [sq]
                | None -> []
              else []
            in

            king_destination @ queen_destination )
    | Color.White -> if piece.kind <> Piece.King then []
    else
      match Square.make ~file:4 ~rank:0 with
      | None -> []
      | Some king_start ->
          if _sq <> king_start then []
          else
            let canKing =
              Castling.mem castle Color.White Castling.Kingside
            in
            let canQueen =
              Castling.mem castle Color.White Castling.Queenside
            in

            let empty file =
              match Square.make ~file ~rank:0 with
              | None -> false
              | Some sq -> Position.piece_at _pos sq = None
            in

            let has_white_rook file =
              match Square.make ~file ~rank:0 with
              | None -> false
              | Some sq ->
                  match Position.piece_at _pos sq with
                  | Some rook ->
                      rook.color = Color.White && rook.kind = Piece.Rook
                  | None -> false
            in

            let king_side =
              canKing && has_white_rook 7 && empty 5 && empty 6
            in

            let queen_side =
              canQueen && has_white_rook 0
              && empty 1 && empty 2 && empty 3
            in

            let king_destination =
              if king_side then
                match Square.make ~file:6 ~rank:0 with
                | Some sq -> [sq]
                | None -> []
              else []
            in

            let queen_destination =
              if queen_side then
                match Square.make ~file:2 ~rank:0 with
                | Some sq -> [sq]
                | None -> []
              else []
            in

            king_destination @ queen_destination






(** Creates a square.t list representing all psuedo-reachable squares from this king*)
let king_move_helper (_pos : Position.t) (_sq : Square.t) : Square.t list = 
  (
    let (sq_list : Square.t  option list) = [] in 
    let rank = Square.rank _sq in 
    let file = Square.file _sq in 

    let sq_list =      Square.make ~file:(file -1) ~rank:(rank -1 ) :: Square.make ~file:(file -1) ~rank:(rank +1 ) :: Square.make ~file:(file +1) ~rank:(rank -1 ) :: Square.make ~file:(file + 1) ~rank:(rank +1  ) :: Square.make ~file:(file) ~rank:(rank +1 ) :: Square.make ~file:(file) ~rank:(rank -1 ) :: Square.make ~file:(file -1) ~rank:(rank) :: Square.make ~file:(file +1) ~rank:(rank) :: sq_list in 
    let result = List.filter (fun a -> match a with | None -> false | Some _ -> true) sq_list in 
    let result = List.map (fun a -> match a with | Some square -> square | _ -> assert false) result in 
    result @ king_castling_helper _pos _sq
)

let en_passant_helper (_pos : Position.t) (_sq : Square.t) : Square.t list =
  let rank = Square.rank _sq in
  let piece = Position.piece_at _pos _sq in

  match piece with
  | None -> assert false
  | Some pawn ->
      let color = pawn.color in

      match color with
      | Color.Black ->
          (if rank <> 3 then []
          else
            match Position.en_passant _pos with
            | None -> []
            | Some target ->
                let left = Square.shift _sq ~df:(-1) ~dr:(-1) in
                let right = Square.shift _sq ~df:1 ~dr:(-1) in

                let check_adjacent diagonal df =
                  match diagonal with
                  | Some sq when sq = target ->
                      let adjacent = Square.shift _sq ~df ~dr:0 in
                      (match adjacent with
                      | None -> []
                      | Some adj_sq ->
                          match Position.piece_at _pos adj_sq with
                          | Some p
                            when p.color = Color.White
                                 && p.kind = Piece.Pawn ->
                              [target]
                          | _ -> [])
                  | _ -> []
                in

                check_adjacent left (-1) @ check_adjacent right 1)

      | Color.White ->
          if rank <> 4 then []
          else
            match Position.en_passant _pos with
            | None -> []
            | Some target ->
                let left = Square.shift _sq ~df:(-1) ~dr:1 in
                let right = Square.shift _sq ~df:1 ~dr:1 in

                let check_adjacent diagonal df =
                  match diagonal with
                  | Some sq when sq = target ->
                      let adjacent = Square.shift _sq ~df ~dr:0 in
                      (match adjacent with
                      | None -> []
                      | Some adj_sq ->
                          match Position.piece_at _pos adj_sq with
                          | Some p
                            when p.color = Color.Black
                                 && p.kind = Piece.Pawn ->
                              [target]
                          | _ -> [])
                  | _ -> []
                in

                check_adjacent left (-1) @ check_adjacent right 1

(**Creates a square.t list representing all psuedo-reachable squares from this pawn*)
let pawn_move_helper (_pos : Position.t) (_sq : Square.t) : Square.t list =
(
  let rank = Square.rank _sq in
  let file = Square.file _sq in

  let piece = Position.piece_at _pos _sq in

  match piece with
  | None -> assert false

  | Some pawn ->
      let color = pawn.color in

      match color with

      | Color.Black ->

          let forward =
            match Square.make ~file ~rank:(rank - 1) with
            | None -> []
            | Some sq ->
                match Position.piece_at _pos sq with
                | None -> [sq]
                | Some _ -> []
          in

          let double_forward =
            if rank = 6 then
              match Square.make ~file ~rank:(rank - 2) with
              | None -> []
              | Some sq ->
                  match forward with
                  | [] -> []
                  | _ ->
                      match Position.piece_at _pos sq with
                      | None -> [sq]
                      | Some _ -> []
            else []
          in

          (* Diagonal captures *)
          let diagonal_capture f =
            match Square.make ~file:f ~rank:(rank - 1) with
            | None -> []
            | Some sq ->
                match Position.piece_at _pos sq with
                | None -> []
                | Some p ->
                    if p.color <> color then [sq]
                    else []
          in

          forward @ double_forward @
          diagonal_capture (file - 1) @
          diagonal_capture (file + 1)  @ en_passant_helper _pos _sq

      | Color.White -> (
        let forward =
            match Square.make ~file ~rank:(rank + 1) with
            | None -> []
            | Some sq ->
                match Position.piece_at _pos sq with
                | None -> [sq]
                | Some _ -> [] in 
        let double_forward =
            if rank = 1 then
              match Square.make ~file ~rank:(rank + 2) with
              | None -> []
              | Some sq ->
                  match forward with
                  | [] -> []
                  | _ ->
                      match Position.piece_at _pos sq with
                      | None -> [sq]
                      | Some _ -> []
            else []
          in
            (* Diagonal captures *)
          let diagonal_capture f =
            match Square.make ~file:f ~rank:(rank + 1) with
            | None -> []
            | Some sq ->
                match Position.piece_at _pos sq with
                | None -> []
                | Some p ->
                    if p.color <> color then [sq]
                    else []
          in

          forward @ double_forward @
          diagonal_capture (file - 1) @
          diagonal_capture (file + 1) @ en_passant_helper _pos _sq


      )
)


     
  let rec rook_direction_helper (_pos : Position.t) (_sq : Square.t) (direction : int * int) (squares : Square.t list) (count : int) : Square.t list =
  let rank = Square.rank _sq in
  let file = Square.file _sq in
  let next_file = file + (fst direction * count) in
  let next_rank = rank + (snd direction * count) in
  let square = Square.make ~file:next_file ~rank:next_rank in
  match square with
  | None -> squares
  | Some s ->
      match Position.piece_at _pos s with
      | None ->
          rook_direction_helper _pos _sq direction (s :: squares) (count + 1)
      | Some _ ->  s :: squares
              




(**Creates a square.t list representing all psuedo-reachable squares from this rook*)
let rook_move_helper (_pos : Position.t) (_sq : Square.t) : Square.t list = 

  rook_direction_helper _pos  _sq (0,1) [] 1 @ rook_direction_helper _pos  _sq (0,-1) [] 1 @ rook_direction_helper _pos  _sq (1,0) [] 1 @ rook_direction_helper _pos  _sq (-1,0) [] 1

(**Creates a square.t list representing all psuedo-reachable squares from this bishop*)
let bishop_move_helper (_pos : Position.t) (_sq : Square.t) : Square.t list = 

  rook_direction_helper _pos  _sq (1,1) [] 1 @ rook_direction_helper _pos  _sq (1,-1) [] 1 @ rook_direction_helper _pos  _sq (-1,-1) [] 1 @ rook_direction_helper _pos  _sq (-1,1) [] 1



(**Creates a square.t list representing all psuedo-reachable squares from this queen*)
let queen_move_helper (_pos : Position.t) (_sq : Square.t) : Square.t list =  
  rook_move_helper (_pos : Position.t) (_sq : Square.t) @ bishop_move_helper (_pos : Position.t) (_sq : Square.t) 



(**Returns the move promoting a pawn if it reaches the end of the board, otherwise returns the regular move*)
let promote (move : Move.t) = 
  
  let rank = Square.rank move.to_ in
  if (rank <> 7 && rank <> 0 ) then [move] else 
    Move.make ~promotion:Piece.Bishop move.from move.to_ :: Move.make ~promotion:Piece.Knight move.from move.to_ :: Move.make ~promotion:Piece.Queen move.from move.to_ :: [Move.make ~promotion:Piece.Rook move.from move.to_]


(* ------------------------------------------------------------------ *)
(* Psuedo legal functions                                             *)
(* ------------------------------------------------------------------ *)

let pseudo_legal_from (_pos : Position.t) (_sq : Square.t) : Move.t list =
  let piece_op = Position.piece_at _pos _sq in 
  let current_turn = Position.turn _pos in 
  match piece_op with 
  | None -> []
  | Some piece -> ( if current_turn <> piece.color then []  else 
     match piece.kind with 
     | Piece.Knight -> let squares = knight_move_helper _pos _sq in  let squares =  List.filter (fun a ->  match Position.piece_at _pos a  with | None -> true | Some piece -> piece.color <> Position.turn _pos ) squares in List.map (fun a -> Move.make _sq a) squares 
     | Piece.King -> let squares = king_move_helper _pos _sq in let squares = List.filter (fun a ->  match Position.piece_at _pos a  with | None -> true | Some piece -> piece.color <> Position.turn _pos ) squares in  List.map (fun a -> Move.make _sq a) squares 
     | Piece.Pawn -> let squares = pawn_move_helper _pos _sq in  let moves = List.map (fun a -> Move.make _sq a) squares in  List.concat (List.map promote moves)
     | Piece.Rook ->
      let squares = rook_move_helper _pos _sq in
      let squares =
      List.filter
        (fun a ->
          match Position.piece_at _pos a with
          | None -> true
          | Some piece -> piece.color <> Position.turn _pos)
        squares
      in
      List.map (fun a -> Move.make _sq a) squares 
     | Piece.Bishop -> let squares = bishop_move_helper _pos _sq in  let squares =
      List.filter
        (fun a ->
          match Position.piece_at _pos a with
          | None -> true
          | Some piece -> piece.color <> Position.turn _pos)
        squares
      in
      List.map (fun a -> Move.make _sq a) squares 
     | Piece.Queen -> let squares = queen_move_helper _pos _sq in  let squares =
      List.filter
        (fun a ->
          match Position.piece_at _pos a with
          | None -> true
          | Some piece -> piece.color <> Position.turn _pos)
        squares
      in
      List.map (fun a -> Move.make _sq a) squares 
     )

let pseudo_legal (_pos : Position.t) : Move.t list = 
  let turn = Position.turn _pos in let pieces = Board.pieces_of (Position.board _pos) turn in 
  List.concat (List.map (fun (s,_)-> pseudo_legal_from _pos s) pieces)



(* ------------------------------------------------------------------ *)
(* Attacking helpers                                                  *)
(* ------------------------------------------------------------------ *)


(**Returns the list of squares containing the knights attacking the given square*)
let knight_attackers_helper (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : Square.t list =
  let potential_knights = knight_move_helper _pos  _sq in 
  List.filter(fun a -> let op = Position.piece_at _pos a in match op with 
    | None -> false | Some piece -> piece.color = _color && piece.kind = Piece.Knight) potential_knights


let king_attackers_helper (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : Square.t list =
  let potential_kings = king_move_helper _pos  _sq in 
  List.filter(fun a -> let op = Position.piece_at _pos a in match op with 
    | None -> false | Some piece -> piece.color = _color && piece.kind = Piece.King) potential_kings


let rook_attackers_helper (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : Square.t list =
  let potential_rooks = rook_move_helper _pos  _sq in 
  List.filter(fun a -> let op = Position.piece_at _pos a in match op with 
    | None -> false | Some piece -> piece.color = _color && piece.kind = Piece.Rook) potential_rooks

let bishop_attackers_helper (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : Square.t list =
  let potential_bishops = bishop_move_helper _pos  _sq in 
  List.filter(fun a -> let op = Position.piece_at _pos a in match op with 
    | None -> false | Some piece -> piece.color = _color && piece.kind = Piece.Bishop) potential_bishops

let queen_attackers_helper (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : Square.t list =
  let potential_queens = queen_move_helper _pos  _sq in 
  List.filter(fun a -> let op = Position.piece_at _pos a in match op with 
    | None -> false | Some piece -> piece.color = _color && piece.kind = Piece.Queen) potential_queens


let pawn_attackers_helper (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : Square.t list =
  let rank = Square.rank _sq in
  let file = Square.file _sq in 

  match _color with 
  | Color.Black -> 
    let potential_pawns = Square.make ~file:(file+1) ~rank:(rank+1) :: [Square.make ~file:(file-1) ~rank:(rank+1)] in 
    List.filter(fun a -> let op = Position.piece_at _pos a in match op with 
    | None -> false | Some piece -> piece.color = _color && piece.kind = Piece.Pawn) (List.map (fun b -> match b with | Some c -> c | None -> assert false)(List.filter (fun a-> match a with |None -> false |Some _ -> true) potential_pawns))
  
  | Color.White -> (
    let potential_pawns = Square.make ~file:(file+1) ~rank:(rank-1) :: [Square.make ~file:(file-1) ~rank:(rank-1)] in 
    List.filter(fun a -> let op = Position.piece_at _pos a in match op with 
    | None -> false | Some piece -> piece.color = _color && piece.kind = Piece.Pawn) (List.map (fun b -> match b with | Some c -> c | None -> assert false)(List.filter (fun a-> match a with |None -> false |Some _ -> true) potential_pawns))
  )
(* ------------------------------------------------------------------ *)
(* Attacking functions                                                *)
(* ------------------------------------------------------------------ *)
  

let attackers (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : Square.t list = 
    (knight_attackers_helper _pos _color _sq) @ (king_attackers_helper _pos _color _sq)
    @ (bishop_attackers_helper _pos _color _sq) @ (rook_attackers_helper _pos _color _sq)
    @ (pawn_attackers_helper _pos _color _sq) @ (queen_attackers_helper _pos _color _sq)

let attacks (_pos : Position.t) (_color : Color.t) (_sq : Square.t) : bool =
  attackers _pos _color _sq <> []