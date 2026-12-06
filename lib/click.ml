(** What a click on a square means. Owner: Amine. Backup: Yedidia. *)

type outcome =
  | Do of Command.t
  | Choose_promotion of Square.t * Square.t
  | Deselect

(* The legal moves from [from] to [to_]: none, one, or one per promotion
   piece. Empty once the game is over, since there are no legal moves. *)
let moves_between s from to_ =
  List.filter
    (fun (m : Move.t) -> Square.equal m.from from && Square.equal m.to_ to_)
    (Engine.legal_moves (Session.game s))

let on_square s sq =
  match Session.selected s with
  | Some from when not (Square.equal from sq) -> (
      match moves_between s from sq with
      | [ move ] -> Do (Command.Move (Move.to_string move))
      | _ :: _ :: _ -> Choose_promotion (from, sq)
      | [] -> Do (Command.Moves (Some sq)))
  | Some _ -> Deselect
  | None -> Do (Command.Moves (Some sq))
