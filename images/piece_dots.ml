(* [grid p] is [p]'s dots as [(coverage, lightness)] pairs from 0 to 1, row
   by row, read from the two hex digits each dot has in Piece_pixels. *)
let grid p =
  let hex = Piece_pixels.hex p and n = Piece_pixels.size in
  let digit i = float_of_int (int_of_string ("0x" ^ String.make 1 hex.[i])) in
  Array.init n (fun row ->
      Array.init n (fun col ->
          let i = 2 * ((row * n) + col) in
          (digit i /. 15., digit (i + 1) /. 15.)))

(* How much of the interval [lo, hi) the grid cell [k, k + 1) covers. *)
let overlap lo hi k =
  Float.max 0. (Float.min hi (float_of_int (k + 1)) -. Float.max lo (float_of_int k))

(* Averaging mixes a piece's thin black outline into the dots beside it,
   so a small white piece comes out gray. Lightening White's dots and
   darkening Black's keeps the two sides apart; a dot that is mostly
   outline stays dark. The coarser the dots, the more each one mixes, so
   [strength] goes from 0 when a dot covers 3 grid cells across or fewer
   (about size 8 and up, where the outline shows by itself) to 1 when it
   covers 7 (the smallest squares). *)
let lift ~cells_per_dot (p : Piece.t) lightness =
  let strength = Float.min 1. (Float.max 0. ((cells_per_dot -. 3.) /. 4.)) in
  match p.color with
  | White -> Float.min 1. (lightness *. (1. +. (0.6 *. strength)))
  | Black -> lightness *. (1. -. (0.3 *. strength))

let picture p ~width ~height =
  let source = grid p and n = Piece_pixels.size in
  let scale_x = float_of_int n /. float_of_int width
  and scale_y = float_of_int n /. float_of_int height in
  Array.init height (fun row ->
      Array.init width (fun col ->
          (* The part of the grid this dot covers, in grid cells. *)
          let y0 = float_of_int row *. scale_y
          and x0 = float_of_int col *. scale_x in
          let y1 = y0 +. scale_y and x1 = x0 +. scale_x in
          let area = ref 0. and covered = ref 0. and light = ref 0. in
          for y = int_of_float y0 to min (n - 1) (int_of_float (Float.ceil y1) - 1) do
            for x = int_of_float x0 to min (n - 1) (int_of_float (Float.ceil x1) - 1) do
              let w = overlap y0 y1 y *. overlap x0 x1 x in
              let coverage, lightness = source.(y).(x) in
              area := !area +. w;
              covered := !covered +. (w *. coverage);
              light := !light +. (w *. coverage *. lightness)
            done
          done;
          if !covered = 0. then (0., 0.)
          else (!covered /. !area, lift ~cells_per_dot:scale_x p (!light /. !covered))))
