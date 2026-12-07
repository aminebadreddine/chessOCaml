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
         let at line column =
           Printf.sprintf "\027[%d;%dH" (top + line) (left + column)
         in
         (* Every picture is opaque, on the square's own color: terminals
            such as iTerm2 show their own background through a transparent
            picture, not the color of the cells under it. *)
         let background = Render.square_background ~highlights sq in
         (* First the whole square in its color. This also replaces
            whatever picture was there before, such as a piece that has
            moved away: a terminal keeps showing a picture until another
            covers it. *)
         let square =
           at line column
           ^ inline_image ~width ~height (Square_art.solid background)
         in
         let piece =
           match Board.get b sq with
           | Some p ->
               (* One column in from each side, as tall as the square: the
                  outer columns are left for the coordinates. *)
               at line (column + 1)
               ^ inline_image ~width:(width - 2) ~height
                   (Square_art.piece ~background p)
           | None -> ""
         in
         let label line column c =
           at line column
           ^ inline_image ~width:1 ~height:1
               (Square_art.coordinate ~background c)
         in
         let rank_label =
           if column = 0 then
             label line column (Char.chr (Char.code '1' + Square.rank sq))
           else ""
         and file_label =
           if line = bottom_row then
             label (line + height - 1) (column + width - 1)
               (Char.chr (Char.code 'a' + Square.file sq))
           else ""
         in
         square ^ piece ^ rank_label ^ file_label)
  |> String.concat ""
