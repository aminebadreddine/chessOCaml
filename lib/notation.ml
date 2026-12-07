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

(* [quote s] is [s] in double quotes, exactly as typed. [Printf]'s [%S] is
   not used because it escapes the text as an OCaml literal, which would show
   a player who typed "é4" the string "\195\1694". *)
let quote s = "\"" ^ s ^ "\""

(* Whether [s] looks like castling in standard algebraic notation: "O-O" or
   "O-O-O", with letter O or digit zero, in either case. *)
let looks_like_castling s =
  let normalized =
    String.map (fun c -> if c = '0' then 'O' else c) (String.uppercase_ascii s)
  in
  normalized = "O-O" || normalized = "O-O-O"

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
  | Malformed s when looks_like_castling s ->
      "To castle, type the king's move: e1g1 or e1c1 for White, e8g8 or e8c8 \
       for Black."
  | Malformed s ->
      "I could not read " ^ quote s
      ^ " as a move. Type the start and end squares, such as e2e4, and add a \
         letter to promote, such as e7e8q."
  | No_such_move s -> quote s ^ " is not a legal move here."
  | Ambiguous (s, candidates) ->
      let options = join_or (List.map Move.to_string candidates) in
      if differ_only_in_promotion candidates then
        quote s ^ " promotes a pawn: say which piece, as in " ^ options ^ "."
      else quote s ^ " could mean " ^ options ^ "."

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

(* [without_hyphen text] drops a hyphen between the two squares, so that
   "e2-e4" reads as "e2e4". Any other text is returned unchanged. *)
let without_hyphen text =
  if String.length text >= 5 && text.[2] = '-' then
    String.sub text 0 2 ^ String.sub text 3 (String.length text - 3)
  else text

(* Long algebraic: origin, destination, and an optional promotion letter, as
   in "e2e4", "e2-e4" and "e7e8q". [Move.of_string] already reads this, in
   either case, so it is reused rather than parsed a second time. *)
let spec_of_long_algebraic text =
  match Move.of_string (without_hyphen text) with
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

(* ------------------------------------------------------------------ *)
(* Printing standard algebraic notation                                *)
(* ------------------------------------------------------------------ *)

(* The file letter and rank digit of a square: "e4" gives 'e' and '4'. *)
let file_char sq = (Square.to_string sq).[0]
let rank_char sq = (Square.to_string sq).[1]

(* What must follow the piece letter so that only [move] fits: nothing, the
   origin's file, its rank, or both. File is preferred over rank, as the
   standard asks. [rivals] are the other legal moves of the same kind of
   piece to the same square. *)
let disambiguation (move : Move.t) (rivals : Move.t list) =
  let same_file (m : Move.t) = file_char m.from = file_char move.from in
  let same_rank (m : Move.t) = rank_char m.from = rank_char move.from in
  if rivals = [] then ""
  else if not (List.exists same_file rivals) then
    String.make 1 (file_char move.from)
  else if not (List.exists same_rank rivals) then
    String.make 1 (rank_char move.from)
  else Square.to_string move.from

(* "+" when [move] gives check, "#" when it mates. *)
let check_suffix pos move =
  let after = Position.apply_unchecked pos move in
  let opponent = Position.turn after in
  if not (Rules.is_in_check after opponent) then ""
  else if Rules.legal_moves after = [] then "#"
  else "+"

let to_san (pos : Position.t) (move : Move.t) : string =
  let body =
    match Position.piece_at pos move.from with
    | None -> Move.to_string move (* not a move in [pos]; say what it was *)
    | Some piece -> (
        let dest = Square.to_string move.to_ in
        let files_moved =
          Char.code (file_char move.to_) - Char.code (file_char move.from)
        in
        let captures = Position.piece_at pos move.to_ <> None in
        match piece.kind with
        | Piece.King when abs files_moved = 2 ->
            if files_moved > 0 then "O-O" else "O-O-O"
        | Piece.Pawn ->
            (* A pawn that changes file captures, en passant included. *)
            let prefix =
              if files_moved <> 0 then String.make 1 (file_char move.from) ^ "x"
              else ""
            in
            let promotion =
              match move.promotion with
              | Some kind -> "=" ^ String.make 1 (Piece.kind_to_char kind)
              | None -> ""
            in
            prefix ^ dest ^ promotion
        | kind ->
            let rivals =
              List.filter
                (fun (m : Move.t) ->
                  Square.equal m.to_ move.to_
                  && (not (Square.equal m.from move.from))
                  &&
                  match Position.piece_at pos m.from with
                  | Some p -> p.kind = kind
                  | None -> false)
                (Rules.legal_moves pos)
            in
            String.make 1 (Piece.kind_to_char kind)
            ^ disambiguation move rivals
            ^ (if captures then "x" else "")
            ^ dest)
  in
  body ^ check_suffix pos move
