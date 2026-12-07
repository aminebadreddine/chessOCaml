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

(* A 1 by 1 pixel PNG, fully transparent. *)
let blank_png =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNgYAAAAAMAASsJTYQAAAAASUVORK5CYII="

let draw ?(size = Render.min_square_size) ?perspective ?(top = 1) ?(left = 1)
    b =
  let height, width = Render.square_dimensions size in
  Render.square_layout ~size ?perspective ()
  |> List.map (fun (sq, line, column) ->
         (* The picture fills its square; the coordinates in the corners
            show through its transparent background. *)
         let png =
           match Board.get b sq with
           | Some p -> Piece_art.png_base64 p
           | None -> blank_png
         in
         Printf.sprintf "\027[%d;%dH" (top + line) (left + column)
         ^ inline_image ~width ~height png)
  |> String.concat ""
