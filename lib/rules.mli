(** Legality and game outcome. {b Owner: Shehroze. Backup: Jah.}

    This module is where "pseudo-legal" becomes "legal". The standard way, and
    the right one for this project, is generate-then-filter: take each
    pseudo-legal move, play it with {!Position.apply_unchecked}, and discard it
    if the mover's king is then attacked. That is slower than tracking pins
    directly and it is obviously correct, which is the trade a four-week
    project should make. *)

val is_in_check : Position.t -> Color.t -> bool
(** [is_in_check pos color] is whether [color]'s king is attacked in [pos]. *)

val is_legal : Position.t -> Move.t -> bool
(** [is_legal pos move] is whether [move] is pseudo-legal in [pos] and does not
    leave the mover's own king in check. A castle (the king moving two files)
    is also illegal if the king is in check now or passes over an attacked
    square; the square the rook passes over when castling long may be
    attacked. A move that is not pseudo-legal at all, such as one from an
    empty square, is not legal. *)

val legal_moves : Position.t -> Move.t list
(** [legal_moves pos] is every legal move for the side to move. An empty list
    means the game is over: checkmate if the player is in check, stalemate
    otherwise. *)

val legal_moves_from : Position.t -> Square.t -> Move.t list
(** [legal_moves_from pos sq] is the legal moves starting at [sq]. *)

val status : Game.t -> Status.t
(** [status g] is how [g] stands. Takes a game rather than a position because
    threefold repetition and the fifty-move rule need the history.

    Order matters: checkmate and stalemate are decided from [legal_moves]
    first, because a position with no legal moves is over whatever the clocks
    say. *)

val is_insufficient_material : Position.t -> bool
(** [is_insufficient_material pos] is whether neither side can possibly mate:
    king against king, king and knight against king, or kings and any
    number of bishops that all stand on squares of one color (king and
    bishop against king is the simplest). Positions where a mate is merely
    unlikely, such as two knights against a king, or bishops on both
    colors, are not draws. *)

val repetition_count : Game.t -> int
(** [repetition_count g] is how many times the current position has occurred
    in [g], counting the current one. Positions are the same when they have
    the same pieces on the same squares, the same side to move, the same
    castling rights and the same en passant captures available. An en
    passant square left by a double push counts only when a legal en
    passant capture onto it exists, so the position after 1.e4 repeats
    later positions with no en passant square at all. [status] declares a
    draw at three. *)