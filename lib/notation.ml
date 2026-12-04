(** Parsing and printing moves. Owner: Amine. Backup: Yedidia.

    Parsing happens in two steps, and keeping them apart is the point of this
    file:

    + {b Syntax.} The text is read into a {!spec}: a description of the move
      that may leave things out. Long algebraic ["e2e4"] describes everything;
      standard algebraic ["Nf3"] (not written yet) will leave the origin
      square out. This step never looks at the board.
    + {b Meaning.} {!resolve} keeps the legal moves that fit the description.
      No match means the move is illegal, one match is the answer, and several
      mean the input was ambiguous.

    Because the second step works from {!Rules.legal_moves}, the parser can
    never accept an illegal move, and adding a notation means writing only a
    new first step. *)

type error =
  | Malformed of string
  | No_such_move of string
  | Ambiguous of string * Move.t list

(* ------------------------------------------------------------------ *)
(* Error messages                                                      *)
(* ------------------------------------------------------------------ *)

(* [join_or ["a"; "b"; "c"]] is ["a, b or c"]. *)
let join_or = function
  | [] -> ""
  | [ only ] -> only
  | words ->
      let rev = List.rev words in
      String.concat ", " (List.rev (List.tl rev)) ^ " or " ^ List.hd rev

(* Whether every move goes from the same square to the same square, so the
   moves differ only in their promotion piece. *)
let differ_only_in_promotion = function
  | [] -> false
  | (first : Move.t) :: rest ->
      List.for_all
        (fun (m : Move.t) ->
          Square.equal m.from first.from && Square.equal m.to_ first.to_)
        rest

let error_to_string = function
  | Malformed s ->
      Printf.sprintf
        "I could not read %S as a move. Type the start and end squares, such \
         as e2e4, and add a letter to promote, such as e7e8q."
        s
  | No_such_move s -> Printf.sprintf "%S is not a legal move here." s
  | Ambiguous (s, candidates) ->
      let options = join_or (List.map Move.to_string candidates) in
      if differ_only_in_promotion candidates then
        Printf.sprintf "%S promotes a pawn: say which piece, as in %s." s
          options
      else Printf.sprintf "%S could mean %s." s options

(* ------------------------------------------------------------------ *)
(* Step 1: syntax                                                      *)
(* ------------------------------------------------------------------ *)

(** What the text says about a move. A [None] field means "the text did not
    say", and matches anything. *)
type spec = {
  kind : Piece.kind option;  (** the kind of piece that moves *)
  from_file : int option;  (** 0..7 for a..h *)
  from_rank : int option;  (** 0..7 for 1..8 *)
  to_ : Square.t;  (** always given: every notation names the destination *)
  promotion : Piece.kind option;
}

(* Long algebraic: origin, destination, and an optional promotion letter, as
   in "e2e4" and "e7e8q". [Move.of_string] already reads exactly this, in
   either case, so it is reused rather than parsed a second time. *)
let spec_of_long_algebraic text =
  match Move.of_string text with
  | None -> None
  | Some m ->
      Some
        {
          kind = None;
          from_file = Some (Square.file m.from);
          from_rank = Some (Square.rank m.from);
          to_ = m.to_;
          promotion = m.promotion;
        }

(* Each notation the parser understands, in the order they are tried. Standard
   algebraic will be added here. *)
let readers = [ spec_of_long_algebraic ]

(* The first reading any notation gives of [text]. *)
let read text = List.find_map (fun reader -> reader text) readers

(* ------------------------------------------------------------------ *)
(* Step 2: meaning                                                     *)
(* ------------------------------------------------------------------ *)

(* [fits field actual] is whether a field the text may have left out agrees
   with the real value. *)
let fits field actual =
  match field with
  | None -> true
  | Some wanted -> wanted = actual

(* Whether [move], legal in [pos], is one the text could mean.

   The promotion field is matched like the others: text with no promotion
   letter fits every promotion. So "e7e8" is ambiguous between four moves
   rather than illegal, and the error can list them. A move that does not
   promote has [promotion = None], which the text must then agree with, so
   "e2e4q" is rejected. *)
let matches pos spec (move : Move.t) =
  match Position.piece_at pos move.from with
  | None -> false (* a legal move always starts on an occupied square *)
  | Some piece -> (
      Square.equal move.to_ spec.to_
      && fits spec.kind piece.kind
      && fits spec.from_file (Square.file move.from)
      && fits spec.from_rank (Square.rank move.from)
      &&
      match spec.promotion with
      | None -> true
      | Some wanted -> move.promotion = Some wanted)

(* [resolve pos text spec] is the one legal move [spec] describes. [text] is
   only used in the error. *)
let resolve pos text spec =
  match List.filter (matches pos spec) (Rules.legal_moves pos) with
  | [] -> Error (No_such_move text)
  | [ move ] -> Ok move
  | candidates -> Error (Ambiguous (text, List.sort Move.compare candidates))

(* ------------------------------------------------------------------ *)
(* Public                                                              *)
(* ------------------------------------------------------------------ *)

let parse pos input =
  let text = String.trim input in
  match read text with
  | None -> Error (Malformed text)
  | Some spec -> resolve pos text spec

let to_san (_pos : Position.t) (_move : Move.t) : string =
  failwith "Notation.to_san: not implemented yet"
