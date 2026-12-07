(* The number of bytes [b64] decodes to. *)
let decoded_length b64 =
  let n = String.length b64 in
  let padding =
    (if n > 0 && b64.[n - 1] = '=' then 1 else 0)
    + if n > 1 && b64.[n - 2] = '=' then 1 else 0
  in
  (n / 4 * 3) - padding

(* iTerm2's inline image escape, also understood by WezTerm and by VS
   Code's terminal: show the base64 image [b64] in a box [width] cells wide
   and [height] lines tall at the cursor. *)
let inline_image ~width ~height b64 =
  Printf.sprintf
    "\027]1337;File=inline=1;size=%d;width=%d;height=%d;preserveAspectRatio=0:%s\007"
    (decoded_length b64) width height b64

let draw ?(size = Render.min_square_size) ?perspective ?(highlights = [])
    ?(top = 1) ?(left = 1) b =
  let height, width = Render.square_dimensions size in
  let bottom_row = 7 * height in
  Render.square_layout ~size ?perspective ()
  |> List.map (fun (sq, line, column) ->
         (* A picture [w] columns by [h] lines with its top-left corner
            [dl] lines and [dc] columns into the square. *)
         let picture ~dl ~dc ~w ~h png =
           Printf.sprintf "\027[%d;%dH" (top + line + dl) (left + column + dc)
           ^ inline_image ~width:w ~height:h png
         in
         (* Every picture is opaque, on the square's own color: terminals
            such as iTerm2 show their own background through a transparent
            picture, not the color of the cells under it. *)
         let background = Render.square_background ~highlights sq in
         (* The whole square is one picture: its piece with the side
            margins in the picture, or just its color. Every frame covers
            every square again, which also replaces the picture of a piece
            that has moved away: a terminal keeps showing a picture until
            another covers it. *)
         let square =
           picture ~dl:0 ~dc:0 ~w:width ~h:height
             (match Board.get b sq with
             | Some p -> Square_art.piece ~background p
             | None -> Square_art.solid background)
         in
         (* The coordinates go over the square's corners, each a picture
            two cells wide with the character in the corner cell: the rank
            number in the top-left cell of each square in the left-hand
            column, the file letter in the bottom-right cell of each square
            in the bottom row, each placed exactly on the square's diagonal.
            Never one cell wide: iTerm2 wipes out the cell to the right of
            a one-column picture when that cell is the edge of another
            picture. *)
         let label c = Square_art.coordinate ~background c in
         let rank_label =
           if column = 0 then
             picture ~dl:0 ~dc:0 ~w:2 ~h:1
               (label (Char.chr (Char.code '1' + Square.rank sq)))
           else ""
         and file_label =
           if line = bottom_row then
             picture ~dl:(height - 1) ~dc:(width - 2) ~w:2 ~h:1
               (label (Char.chr (Char.code 'a' + Square.file sq)))
           else ""
         in
         square ^ rank_label ^ file_label)
  |> String.concat ""
