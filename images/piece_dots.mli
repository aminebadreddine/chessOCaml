(** The pieces drawn as dots, for a {!ChessOCaml.Render.square_board} in a
    terminal that cannot show images.

    The dots come from {!Piece_pixels}, the same "cburnett" pieces as the
    pictures in {!Piece_art}, so a piece looks the same with or without
    images, only coarser. *)

val picture : Render.picture
(** [picture p ~width ~height] is [p] scaled to [height] rows of [width]
    dots, as {!ChessOCaml.Render.square_board} wants it: each dot is the
    average over the part of the piece's grid it covers. *)
