(** Turning what a player types into a move, and moves into text.
    {b Owner: Amine. Backup: Yedidia.}

    Note the shape of {!parse}: it takes a position. It has to. ["Nf3"] names
    no origin square, and even ["e4"] is a different move depending on where
    the pawns are. The robust way to write this is to generate the legal moves
    first and then ask which of them the input could mean — then ambiguity and
    illegality fall out as ordinary cases instead of needing their own
    parsing logic. *)

type error =
  | Malformed of string  (** not move-shaped at all *)
  | No_such_move of string  (** well-formed, but not legal here *)
  | Ambiguous of string * Move.t list  (** matches more than one legal move *)

val error_to_string : error -> string
(** [error_to_string e] is a message fit to show a player. It quotes what they
    typed, as typed, and says what would have worked: for an [Ambiguous] error
    it lists the candidates, and when they differ only in the promotion piece
    it asks for one. Castling typed as ["O-O"] or ["O-O-O"] gets a message
    showing how to type it as the king's move. *)

val parse : Position.t -> string -> (Move.t, error) result
(** [parse pos s] is the legal move in [pos] that [s] describes.

    [s] is long algebraic notation: the origin and destination squares, as in
    ["e2e4"], and for a promotion a piece letter, as in ["e7e8q"]. A hyphen
    between the squares is allowed (["e2-e4"]), surrounding whitespace is
    ignored, and letters may be in either case. Castling is written as the
    king's move (["e1g1"]) and en passant as the capturing pawn's move, as in
    {!Move}.

    - [Error (Malformed s)] when [s] is not in that form at all.
    - [Error (No_such_move s)] when it is, but no legal move fits it. This
      includes moving into check and naming a promotion for a move that is
      not one (["e2e4q"]).
    - [Error (Ambiguous (s, moves))] when several legal moves fit, which
      happens when a pawn reaches the last rank and no piece is given
      (["e7e8"]). [moves] is sorted by {!Move.compare}.

    In every error the string is [s] with surrounding whitespace removed.
    Standard algebraic notation (["Nf3"], ["exd5"], ["O-O"]) is not accepted
    yet. *)

val to_san : Position.t -> Move.t -> string
(** [to_san pos move] is standard algebraic notation for [move], the format a
    move-history panel shows. Needs the position to know whether a capture is
    involved and whether the piece letter needs a disambiguating file or
    rank.

    Pieces use their letter (["Nf3"]), pawns only the square (["e4"]), and a
    capture adds ["x"] (["Bxe5"], ["exd6"], en passant included). A piece
    letter is followed by the origin's file, else its rank, else both, when
    another piece of that kind could also reach the square (["Nbd7"],
    ["R1a3"]). Castling is ["O-O"] or ["O-O-O"], promotion adds ["=Q"], and
    a move that gives check or mate ends in ["+"] or ["#"]. [move] should be
    legal in [pos]. *)
