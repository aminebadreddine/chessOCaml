type dot = Empty | Body | Detail | Outline

(* Each drawing is a list of rows, one character a dot: '.' empty, 'o' body,
   '-' detail, '#' outline. The two smaller sizes are silhouettes, since an
   outline would take most of their few dots; the two larger ones are
   outlined. Every piece stands on the bottom row. *)

let width_5 : Piece.kind -> string list = function
  | Pawn -> [ "....."; "....."; ".ooo."; ".ooo."; "..o.."; ".ooo." ]
  | Rook -> [ "....."; "o.o.o"; "ooooo"; ".ooo."; ".ooo."; "ooooo" ]
  | Knight -> [ "....."; ".oo.."; "oooo."; "o.oo."; "..oo."; ".ooo." ]
  | Bishop -> [ "..o.."; ".ooo."; ".o-o."; ".ooo."; "..o.."; ".ooo." ]
  | Queen -> [ "o.o.o"; ".ooo."; ".ooo."; "..o.."; ".ooo."; "ooooo" ]
  | King -> [ "..o.."; ".ooo."; "..o.."; "ooooo"; ".ooo."; "ooooo" ]

let width_7 : Piece.kind -> string list = function
  | Pawn ->
      [
        ".......";
        ".......";
        "..ooo..";
        "..ooo..";
        "...o...";
        "..ooo..";
        ".ooooo.";
        ".ooooo.";
      ]
  | Rook ->
      [
        ".......";
        "o.o.o.o";
        "ooooooo";
        ".ooooo.";
        "..ooo..";
        "..ooo..";
        ".ooooo.";
        "ooooooo";
      ]
  | Knight ->
      [
        ".......";
        "...oo..";
        "..oooo.";
        ".o-ooo.";
        "oooooo.";
        "...ooo.";
        "..oooo.";
        ".ooooo.";
      ]
  | Bishop ->
      [
        "...o...";
        "..ooo..";
        ".oo-oo.";
        ".o-ooo.";
        "..ooo..";
        "...o...";
        "..ooo..";
        ".ooooo.";
      ]
  | Queen ->
      [
        "o..o..o";
        ".o.o.o.";
        ".ooooo.";
        "..ooo..";
        "..ooo..";
        "..ooo..";
        ".ooooo.";
        "ooooooo";
      ]
  | King ->
      [
        "...o...";
        "..ooo..";
        "...o...";
        "oo.o.oo";
        "ooooooo";
        ".ooooo.";
        "..ooo..";
        "ooooooo";
      ]

let width_9 : Piece.kind -> string list = function
  | Pawn ->
      [
        ".........";
        ".........";
        "...###...";
        "..#ooo#..";
        "..#ooo#..";
        "...#o#...";
        "..#ooo#..";
        ".#ooooo#.";
        ".#ooooo#.";
        ".#######.";
      ]
  | Rook ->
      [
        ".........";
        "##.###.##";
        "#o##o##o#";
        "#ooooooo#";
        ".#-----#.";
        "..#ooo#..";
        "..#ooo#..";
        ".#-----#.";
        "#ooooooo#";
        "#########";
      ]
  | Knight ->
      [
        ".........";
        "...#.#...";
        "..#o#o##.";
        ".#oooooo#";
        "#o-ooooo#";
        "#oo##ooo#";
        ".##.#ooo#";
        "...#oooo#";
        "..#ooooo#";
        ".########";
      ]
  | Bishop ->
      [
        "....#....";
        "...#o#...";
        "..#ooo#..";
        ".#oo#oo#.";
        ".#o#ooo#.";
        "..#ooo#..";
        "...#-#...";
        "..#ooo#..";
        ".#ooooo#.";
        ".#######.";
      ]
  | Queen ->
      [
        "#...#...#";
        ".#.#o#.#.";
        ".#o#o#o#.";
        ".#ooooo#.";
        "..#---#..";
        "..#ooo#..";
        "..#ooo#..";
        ".#-----#.";
        "#ooooooo#";
        "#########";
      ]
  | King ->
      [
        "...#o#...";
        "..#ooo#..";
        "...#o#...";
        ".##ooo##.";
        "#ooooooo#";
        "#ooooooo#";
        ".#ooooo#.";
        "..#---#..";
        ".#ooooo#.";
        ".#######.";
      ]

let width_11 : Piece.kind -> string list = function
  | Pawn ->
      [
        "...........";
        "...........";
        "...........";
        "....###....";
        "...#ooo#...";
        "...#ooo#...";
        "....#o#....";
        "...#ooo#...";
        "...#ooo#...";
        "..#ooooo#..";
        ".#ooooooo#.";
        ".#########.";
      ]
  | Rook ->
      [
        "...........";
        ".##.###.##.";
        ".#o##o##o#.";
        ".#ooooooo#.";
        "..#-----#..";
        "...#ooo#...";
        "...#ooo#...";
        "...#ooo#...";
        "...#ooo#...";
        "..#-----#..";
        ".#ooooooo#.";
        ".#########.";
      ]
  | Knight ->
      [
        "...........";
        "....#.#....";
        "...#o#o##..";
        "..#oooooo#.";
        ".#o-ooooo#.";
        "#ooooooooo#";
        "#oo##ooooo#";
        ".##.#ooooo#";
        "...#ooooo#.";
        "..#ooooo#..";
        ".#ooooooo#.";
        ".#########.";
      ]
  | Bishop ->
      [
        ".....#.....";
        "....#o#....";
        "...#ooo#...";
        "..#oo#oo#..";
        "..#o#ooo#..";
        "..#ooooo#..";
        "...#ooo#...";
        "...#---#...";
        "....#o#....";
        "...#ooo#...";
        ".#ooooooo#.";
        ".#########.";
      ]
  | Queen ->
      [
        ".#...#...#.";
        "#o#.#o#.#o#";
        ".#o#ooo#o#.";
        ".#ooooooo#.";
        "..#ooooo#..";
        "..#-----#..";
        "...#ooo#...";
        "...#ooo#...";
        "...#ooo#...";
        "..#-----#..";
        ".#ooooooo#.";
        ".#########.";
      ]
  | King ->
      [
        ".....#.....";
        "....#o#....";
        "...#ooo#...";
        "....#o#....";
        ".###ooo###.";
        "#ooooooooo#";
        "#ooooooooo#";
        ".#ooooooo#.";
        "..#-----#..";
        "...#ooo#...";
        ".#ooooooo#.";
        ".#########.";
      ]

let widths = [ 5; 7; 9; 11 ]

let dot_of_char = function
  | '.' -> Empty
  | 'o' -> Body
  | '-' -> Detail
  | '#' -> Outline
  | c -> invalid_arg (Printf.sprintf "Pixel_art: unknown dot %C" c)

let drawing kind width =
  let rows =
    match width with
    | 5 -> width_5 kind
    | 7 -> width_7 kind
    | 9 -> width_9 kind
    | 11 -> width_11 kind
    | _ -> invalid_arg "Pixel_art.drawing: no drawing that wide"
  in
  Array.of_list
    (List.map (fun row -> Array.init width (fun i -> dot_of_char row.[i])) rows)

(* The drawing width and scale for a box: the largest drawn size, counting
   scaling, that fits. Only the two outlined drawings are scaled; a scaled-up
   silhouette would be just as coarse, only bigger. On a tie the finer
   drawing wins. *)
let choose ~width ~height =
  let fits (w, k) = w * k <= width && (w + 1) * k <= height in
  let candidates =
    List.concat_map
      (fun w ->
        let most = if w >= 9 then max 1 (width / w) else 1 in
        List.init most (fun i -> (w, i + 1)))
      widths
  in
  List.fold_left
    (fun best (w, k) ->
      if not (fits (w, k)) then best
      else
        match best with
        | Some (bw, bk) when bw * bk > w * k -> best
        | Some (bw, bk) when bw * bk = w * k && bw >= w -> best
        | _ -> Some (w, k))
    None candidates

let fit kind ~width ~height =
  let box = Array.make_matrix height width Empty in
  (match choose ~width ~height with
  | None -> ()
  | Some (w, k) ->
      let art = drawing kind w in
      let left = (width - (w * k)) / 2 and top = height - ((w + 1) * k) in
      Array.iteri
        (fun r row ->
          Array.iteri
            (fun c d ->
              for dy = 0 to k - 1 do
                for dx = 0 to k - 1 do
                  box.(top + (r * k) + dy).(left + (c * k) + dx) <- d
                done
              done)
            row)
        art);
  box
