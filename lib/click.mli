(** What a click on a square of the board means. {b Owner: Amine. Backup:
    Yedidia.}

    A graphical board is played by clicking: a piece to see where it can go,
    then one of those squares to move there. This module turns one click into
    what to do next, given the session's current selection. It is the only
    decision the browser version makes beyond what typing already does, and
    it lives here rather than in [web/] so it is tested like the rest of the
    game, and the page stays as thin as [bin/main.ml].

    It reads the session and never changes it: the caller carries out the
    outcome. *)

type outcome =
  | Do of Command.t
      (** carry out this command with {!Session.step}: a move, or
          [Moves (Some sq)] to select a piece or explain why it cannot be *)
  | Choose_promotion of Square.t * Square.t
      (** a pawn is moving from the first square to the last rank: ask which
          piece it becomes, then carry out [Move] with that letter, as in
          ["e7e8q"] *)
  | Deselect  (** the selected square was clicked again: clear it *)

val on_square : Session.t -> Square.t -> outcome
(** [on_square s sq] is what a click on [sq] means in [s]:

    + If a square is selected and [sq] is one of its piece's legal
      destinations, it is that move: [Choose_promotion] when the move is a
      promotion, which has one legal move per piece, and otherwise
      [Do (Move "e2e4")].
    + If [sq] is the selected square, [Deselect].
    + Otherwise [Do (Moves (Some sq))]. {!Session.step} then selects [sq] if
      it holds a piece of the side to move, and otherwise explains: an empty
      square, the other side's piece, or a game that is over. So clicking a
      different piece of one's own switches the selection. *)
