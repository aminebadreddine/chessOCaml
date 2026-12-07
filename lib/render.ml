(** Drawing the board. Owner: Amine. Backup: Yedidia. *)

type style =
  | Plain
  | Fancy

type highlight =
  | Last_move
  | Check
  | Selected
  | Target

(* ------------------------------------------------------------------ *)
(* Layout: shared by every style                                       *)
(* ------------------------------------------------------------------ *)

(* Ranks top to bottom and files left to right, as seen by [perspective]. *)
let ranks_top_down = function
  | Color.White -> [ 7; 6; 5; 4; 3; 2; 1; 0 ]
  | Color.Black -> [ 0; 1; 2; 3; 4; 5; 6; 7 ]

let files_left_right = function
  | Color.White -> [ 0; 1; 2; 3; 4; 5; 6; 7 ]
  | Color.Black -> [ 7; 6; 5; 4; 3; 2; 1; 0 ]

let square ~file ~rank =
  match Square.make ~file ~rank with
  | Some sq -> sq
  | None -> invalid_arg "Render: coordinates outside the board"

let file_letter file = String.make 1 (Char.chr (Char.code 'a' + file))

(* The highlights listed for [sq], in the order they were given. *)
let highlights_on highlights sq =
  List.filter_map
    (fun (s, h) -> if Square.equal s sq then Some h else None)
    highlights

(** How one style draws the pieces of a diagram. [draw] handles the layout, so
    a style only decides what a single square, rank label and file label look
    like. *)
type painter = {
  cell : Square.t -> Piece.t option -> highlight list -> string;
      (** a square, given its piece and every highlight on it *)
  rank_label : int -> string;
  file_label : int -> string;
  footer_prefix : string;  (** what precedes the file labels *)
  line_end : string;
}

let draw painter perspective highlights board =
  let buf = Buffer.create 1024 in
  let files = files_left_right perspective in
  List.iter
    (fun rank ->
      Buffer.add_string buf (painter.rank_label rank);
      List.iter
        (fun file ->
          let sq = square ~file ~rank in
          Buffer.add_string buf
            (painter.cell sq (Board.get board sq)
               (highlights_on highlights sq)))
        files;
      Buffer.add_string buf painter.line_end)
    (ranks_top_down perspective);
  Buffer.add_string buf painter.footer_prefix;
  List.iter (fun file -> Buffer.add_string buf (painter.file_label file)) files;
  Buffer.add_string buf painter.line_end;
  Buffer.contents buf

(* ------------------------------------------------------------------ *)
(* Plain style                                                          *)
(* ------------------------------------------------------------------ *)

(* Matches [Board.to_ascii] character for character: every square is followed
   by a space, and the file labels are preceded by one. *)
let plain =
  {
    cell =
      (fun _sq piece hs ->
        let c =
          match piece with
          | Some p -> Piece.to_char p
          | None -> if List.mem Target hs then '*' else '.'
        in
        String.make 1 c ^ " ");
    rank_label = (fun rank -> string_of_int (rank + 1) ^ " ");
    file_label = (fun file -> " " ^ file_letter file);
    footer_prefix = " ";
    line_end = "\n";
  }

(* ------------------------------------------------------------------ *)
(* Fancy style                                                          *)
(* ------------------------------------------------------------------ *)

(* Both sides use the outline glyphs, told apart by the glyph's color.

   The filled glyphs would be easier to see on a dark square, but the
   filled pawn, U+265F, is the only chess symbol that Unicode also lists as
   an emoji. Windows Terminal draws it as a small purple emoji pawn that
   ignores our color, even when it is followed by U+FE0E, the selector that
   asks for plain text. The outline symbols are never emoji, so using them
   for every piece keeps all six the same size and color on every
   terminal. *)
let glyph = function
  | Piece.King -> "\u{2654}"
  | Piece.Queen -> "\u{2655}"
  | Piece.Rook -> "\u{2656}"
  | Piece.Bishop -> "\u{2657}"
  | Piece.Knight -> "\u{2658}"
  | Piece.Pawn -> "\u{2659}"

(* Colors from the 256-color ANSI palette. *)
let light_square = 180
let dark_square = 137
let white_piece = 231
let black_piece = 16

let highlight_color = function
  | Last_move -> 186 (* yellow *)
  | Selected -> 75 (* blue *)
  | Target -> 114 (* green *)
  | Check -> 203 (* red *)

let priority = function
  | Check -> 3
  | Selected -> 2
  | Target -> 1
  | Last_move -> 0

(* The highlight that wins on a square listed more than once. *)
let strongest hs =
  List.fold_left
    (fun best h ->
      match best with
      | Some b when priority b >= priority h -> best
      | _ -> Some h)
    None hs

let reset = "\027[0m"
let background n = Printf.sprintf "\027[48;5;%dm" n
let foreground n = Printf.sprintf "\027[38;5;%dm" n

(* a1 is a dark square, so a square is dark when file + rank is even. *)
let fancy_cell sq piece hs =
  let base =
    if (Square.file sq + Square.rank sq) mod 2 = 0 then dark_square
    else light_square
  in
  let bg =
    match strongest hs with Some h -> highlight_color h | None -> base
  in
  match piece with
  | None -> background bg ^ "   "
  | Some p ->
      let fg =
        match p.Piece.color with
        | Color.White -> white_piece
        | Color.Black -> black_piece
      in
      background bg ^ foreground fg ^ " " ^ glyph p.Piece.kind ^ " "

let fancy =
  {
    cell = fancy_cell;
    rank_label = (fun rank -> string_of_int (rank + 1) ^ " ");
    file_label = (fun file -> " " ^ file_letter file ^ " ");
    footer_prefix = "  ";
    line_end = reset ^ "\n";
  }

(* ------------------------------------------------------------------ *)
(* The 256-color palette                                               *)
(* ------------------------------------------------------------------ *)

(* Colors 16 to 231 are a 6 × 6 × 6 cube: [c - 16] in base 6 gives the red,
   green and blue steps, and each step is one of these levels. Colors 232
   to 255 are grays. Every color this module uses is one or the other. The
   SVG board converts the Fancy style's colors with these rather than
   choosing them again, so the terminal and the browser always show the
   same board; the square board's piece pictures pick their grays with them. *)
let cube_levels = [| 0; 95; 135; 175; 215; 255 |]

let rgb_of_ansi c =
  if c >= 16 && c <= 231 then
    let i = c - 16 in
    (cube_levels.(i / 36), cube_levels.(i / 6 mod 6), cube_levels.(i mod 6))
  else if c >= 232 && c <= 255 then
    (* The grayscale ramp: 24 grays from 8 to 238, 10 apart. *)
    let level = 8 + (10 * (c - 232)) in
    (level, level, level)
  else invalid_arg "Render.rgb_of_ansi: not a cube or gray color"

let hex_of_ansi c =
  let r, g, b = rgb_of_ansi c in
  Printf.sprintf "#%02x%02x%02x" r g b

(* The palette's grays: black, the 24-step ramp, and white. *)
let grays = 16 :: List.init 24 (fun i -> 232 + i) @ [ 231 ]

(* The gray in the palette closest to [(r, g, b)]. *)
let nearest_gray (r, g, b) =
  let distance c =
    let r', g', b' = rgb_of_ansi c in
    let d x y = (x -. float_of_int y) ** 2. in
    d r r' +. d g g' +. d b b'
  in
  List.fold_left
    (fun best c -> if distance c < distance best then c else best)
    16 grays

(* ------------------------------------------------------------------ *)
(* Square board: square cells, coordinates on the squares              *)
(* ------------------------------------------------------------------ *)

(* A terminal character is about twice as tall as it is wide, so a square
   [size] lines tall is [2 * size + 1] characters wide; the width is odd so
   that a glyph can sit exactly in the middle. The coordinates sit on the
   squares, as on chess sites: the rank number in the top-left corner of
   each square in the left-hand column, the file letter in the bottom-right
   corner of each square in the bottom row, in bold. Each is one column in
   from the side: half a line from the top or bottom edge and about as far
   from the side, so they sit in from the corner by the same amount both
   ways. Pictures of the pieces leave those cells free.

   Terminals that can show images draw the pieces as pictures instead of
   glyphs, over a board drawn without them: [square_layout] says where
   each square is so that the pictures line up. *)

let min_square_size = 3
let max_square_size = 12
let clamp_size size = max min_square_size (min max_square_size size)
let square_width size = (2 * size) + 1
let square_dimensions size = (clamp_size size, square_width (clamp_size size))

let square_color sq =
  if (Square.file sq + Square.rank sq) mod 2 = 0 then dark_square
  else light_square

(* Nearly black, which contrasts enough with both square colors that
   terminals enforcing a minimum contrast (VS Code does) show it as is. *)
let label_color = 234
let bold = "\027[1m"
let not_bold = "\027[22m"

let piece_color (p : Piece.t) =
  match p.color with Color.White -> white_piece | Color.Black -> black_piece

type picture = Piece.t -> width:int -> height:int -> (float * float) array array

(* A piece's picture covers a square [2 * size - 1] dots on each side: one
   column in from each side of its square, as the image pictures are, and
   one dot down from the top, so it stands on the square's bottom edge.
   A dot is half a line tall, about as tall as a column is wide. *)
let picture_side size = (2 * size) - 1

(* The color of a dot of a picture over the square's color [bg]: the
   square where the piece covers less than half of the dot, and otherwise
   the piece's own gray. Mixing the two and rounding to the palette would
   smooth the edges, but the nearest palette color to a mix of tan and gray
   is often pink or green, which shows as colored specks. *)
let mix bg (coverage, lightness) =
  if coverage < 0.5 then bg
  else
    let gray = 255. *. lightness in
    nearest_gray (gray, gray, gray)

(* One cell showing two dots: the top one as the foreground of "▀", the
   bottom one as the background. *)
let two_dots ~top ~bottom =
  if top = bottom then background bottom ^ " "
  else background bottom ^ foreground top ^ "\u{2580}"

(* The [size] lines of one square. [rank_label] and [file_label] are the
   coordinates to print on it, if any. *)
let square_lines ~size ~glyphs ?pictures sq piece hs ~rank_label ~file_label =
  let width = square_width size in
  let base = square_color sq in
  let bg =
    match strongest hs with Some h -> highlight_color h | None -> base
  in
  let label text =
    background bg ^ foreground label_color ^ bold ^ text ^ not_bold
  in
  (* Without glyphs, pictures are drawn over the board, coordinates
     included, so the text ones are left out. *)
  let side = picture_side size in
  let dots =
    match (pictures, piece) with
    | Some draw, Some p when glyphs -> Some (draw p ~width:side ~height:side)
    | _ -> None
  in
  (* The color of the dot [row] dots down and [col] columns across. *)
  let dot dots row col =
    let r = row - ((2 * size) - side) and c = col - 1 in
    if r < 0 || c < 0 || c >= side then bg else mix bg dots.(r).(c)
  in
  let char_at line col =
    match (rank_label, file_label, piece, dots) with
    | Some r, _, _, _ when glyphs && line = 0 && col = 1 -> label r
    | _, Some f, _, _ when glyphs && line = size - 1 && col = width - 2 ->
        label f
    | _, _, _, Some dots ->
        two_dots ~top:(dot dots (2 * line) col)
          ~bottom:(dot dots ((2 * line) + 1) col)
    | _, _, Some p, None when glyphs && line = size / 2 && col = width / 2 ->
        background bg ^ foreground (piece_color p) ^ glyph p.kind
    | _ -> background bg ^ " "
  in
  List.init size (fun line ->
      String.concat "" (List.init width (fun col -> char_at line col)))

(* Every square with its row and column in the diagram, counting from 0 at
   the top-left as [perspective] sees it. *)
let squares_in_view perspective =
  List.concat
    (List.mapi
       (fun row rank ->
         List.mapi
           (fun col file -> (row, col, square ~file ~rank))
           (files_left_right perspective))
       (ranks_top_down perspective))

let square_board ?(size = min_square_size) ?(perspective = Color.White)
    ?(highlights = []) ?(glyphs = true) ?pictures b =
  let size = clamp_size size in
  let buf = Buffer.create 16384 in
  let files = files_left_right perspective in
  let left_file = List.hd files in
  let ranks = ranks_top_down perspective in
  let bottom_rank = List.nth ranks 7 in
  List.iter
    (fun rank ->
      let cells =
        List.map
          (fun file ->
            let sq = square ~file ~rank in
            square_lines ~size ~glyphs ?pictures sq (Board.get b sq)
              (highlights_on highlights sq)
              ~rank_label:
                (if file = left_file then Some (string_of_int (rank + 1))
                 else None)
              ~file_label:
                (if rank = bottom_rank then Some (file_letter file) else None))
          files
      in
      for line = 0 to size - 1 do
        List.iter (fun c -> Buffer.add_string buf (List.nth c line)) cells;
        Buffer.add_string buf (reset ^ "\n")
      done)
    ranks;
  Buffer.contents buf

let square_layout ?(size = min_square_size) ?(perspective = Color.White) () =
  let size = clamp_size size in
  let width = square_width size in
  List.map
    (fun (row, col, sq) -> (sq, row * size, col * width))
    (squares_in_view perspective)

(* ------------------------------------------------------------------ *)
(* SVG                                                                  *)
(* ------------------------------------------------------------------ *)

let square_size = 100

(* Room around the squares for the rank and file labels. *)
let margin = 20
let board_size = (8 * square_size) + (2 * margin)

(* ------------------------------------------------------------------ *)
(* Pieces                                                               *)
(* ------------------------------------------------------------------ *)

(* Every piece is our own drawing, in one style: a thick near-black outline,
   a white or dark gray body, a rounded base, and a lighter band across the
   base. The knight is drawn as a camel (only its look changes: it moves,
   and is named, as a knight). The terminal keeps the Unicode glyphs above,
   since it can only print text.

   Pieces stand on one baseline, y = 90 in the square's 100 × 100 units,
   and their heights follow the usual order: pawn, rook, camel, bishop,
   queen, king. *)

(** One part of a piece's drawing. *)
type part =
  | Body of string  (** filled with the body color, outlined *)
  | Shade of string  (** filled with the shade color, not outlined *)
  | Lines of string  (** outlined only *)
  | Detail of string  (** filled with the outline color *)

type drawing = {
  space : string;  (** a transform into the square's units, or "" *)
  stroke_width : string;  (** in the drawing's own units *)
  parts : part list;  (** drawn in order, so later parts are on top *)
}

(* A circle as a path, so every part is a path. *)
let circle cx cy r =
  Printf.sprintf "M%g %g a%g %g 0 1 0 %g 0 a%g %g 0 1 0 %g 0 Z" (cx -. r) cy
    r r (2. *. r) r r (-2. *. r)

(* The base every piece but the camel stands on, with its band. *)
let base =
  [
    Body "M25 90 H75 V86 C75 82.5 72.5 80 69 80 H31 C27.5 80 25 82.5 25 86 Z";
    Shade "M28 84.6 C40 83.2 60 83.2 72 84.6 V87.4 C60 86.3 40 86.3 28 87.4 Z";
  ]

(* A collar: the ring between a piece's body and its top, [width] wide and
   centered, with its top at [y]. *)
let collar ?(width = 26.) y =
  let left = 50. -. (width /. 2.) and right = 50. +. (width /. 2.) in
  Body
    (Printf.sprintf "M%g %g H%g C%g %g %g %g %g %g H%g C%g %g %g %g %g %g Z"
       left (y +. 4.5) right (right +. 2.) (y +. 4.5) (right +. 2.) y right y
       left (left -. 2.) y (left -. 2.) (y +. 4.5) left (y +. 4.5))

let in_square parts = { space = ""; stroke_width = "2.6"; parts }

let pawn =
  in_square
    ([ Body "M36 80 C36 70 41 62 43 55 H57 C59 62 64 70 64 80 Z" ]
    @ base
    @ [ Body (circle 50. 40. 11.); collar ~width:24. 50.5 ])

let rook =
  in_square
    ([ Body "M34 80 L36.5 46 H63.5 L66 80 Z" ]
    @ base
    @ [
        Body
          "M30.5 46 V27 H38.5 V33 H45.5 V27 H54.5 V33 H61.5 V27 H69.5 V46 Z";
      ])

let bishop =
  in_square
    ([ Body "M36 80 C39.5 71 41.5 63 41.5 55 H58.5 C58.5 63 60.5 71 64 80 Z" ]
    @ base
    @ [
        Body
          "M50 18 C40 26 36.5 34 38 42 C39 48 44 51 50 51 C56 51 61 48 62 42 \
           C63.5 34 60 26 50 18 Z";
        Body (circle 50. 15. 3.6);
        Lines "M54.5 28 L45.5 39";
        collar ~width:28. 51.;
      ])

let queen =
  in_square
    ([ Body "M34 80 C37 67 39.5 57 39.5 50 H60.5 C60.5 57 63 67 66 80 Z" ]
    @ base
    @ [
        Body
          "M31 49 L27 23 L38.5 35 L44 17 L50 32 L56 17 L61.5 35 L73 23 L69 \
           49 Z";
        Body (circle 27. 21. 3.);
        Body (circle 44. 15. 3.);
        Body (circle 56. 15. 3.);
        Body (circle 73. 21. 3.);
        collar ~width:30. 47.5;
      ])

let king =
  in_square
    ([ Body "M34 80 C37 68 39.5 58 39.5 52 H60.5 C60.5 58 63 68 66 80 Z" ]
    @ base
    @ [
        Body "M47.5 30 V21 H43 V16 H47.5 V10 H52.5 V16 H57 V21 H52.5 V30 Z";
        Body
          "M33.5 51 C29 41 33 30 42 30 C46 30 48.5 32.5 50 35 C51.5 32.5 54 30 \
           58 30 C67 30 71 41 66.5 51 Z";
        collar ~width:30. 49.5;
      ])

(* The camel: a camel's head and neck on its own base, styled like a knight
   piece, with an ear, a half-closed eye, and nostril and lip lines. It is
   drawn in a larger space, about 1000 units across, where it spans x 222
   to 965 and y 410 to 1480, and scaled to sit with the other pieces: about
   64 units tall, the rook's height, since its wide head already makes it
   look bigger. The stroke width is in that space, so it matches the
   others' 2.6 after scaling. *)
let camel_shade = function
  | Color.White ->
      "M805 668 C835 740 838 900 822 1090 C824 1170 842 1225 862 1268 L842 \
       1270 C812 1205 800 1110 806 1000 C812 860 812 740 790 680 Z"
  | Color.Black ->
      "M600 1075 C615 1150 630 1210 645 1262 L560 1262 C575 1205 590 1140 600 \
       1075 Z M240 1335 C450 1310 750 1312 948 1338 L950 1378 C750 1355 450 \
       1352 228 1380 Z"

let camel color =
  {
    space = "translate(14.4 1.2) scale(0.06)";
    stroke_width = "43";
    parts =
      [
        Body
          "M222 1480 L965 1480 L965 1390 C965 1320 930 1290 895 1278 C860 1210 \
           835 1130 840 1000 C845 850 840 720 800 650 C840 600 875 540 875 465 \
           C820 445 740 455 690 470 C620 420 520 410 450 435 C330 470 250 500 \
           190 560 C120 620 50 680 45 750 C42 790 70 810 95 815 C90 880 130 \
           930 180 930 C215 930 230 900 260 885 C300 865 340 880 380 905 C420 \
           930 445 950 445 990 C445 1050 400 1090 360 1130 C310 1180 285 1230 \
           285 1275 C250 1290 225 1320 222 1380 Z";
        Shade (camel_shade color);
        Lines
          "M285 1272 C480 1250 700 1255 895 1278 M110 662 C140 670 175 665 195 \
           655 M65 795 C120 800 180 795 230 785 M315 850 C360 835 400 828 440 \
           828 M330 862 C400 920 500 940 590 943 M800 650 C780 660 765 665 750 \
           662";
        Detail
          "M732 520 L822 492 C812 522 792 552 772 572 Z M458 600 C480 585 530 \
           578 568 578 C570 610 545 632 515 632 C485 632 465 620 458 600 Z";
      ];
  }

let drawing_of (p : Piece.t) =
  match p.kind with
  | Piece.Pawn -> pawn
  | Piece.Rook -> rook
  | Piece.Knight -> camel p.color
  | Piece.Bishop -> bishop
  | Piece.Queen -> queen
  | Piece.King -> king

(* The class names the drawing, so a page or a test can tell pieces apart;
   the knight's says camel, which is what is drawn. *)
let class_of (k : Piece.kind) =
  match k with
  | Piece.Pawn -> "pawn"
  | Piece.Knight -> "camel"
  | Piece.Bishop -> "bishop"
  | Piece.Rook -> "rook"
  | Piece.Queen -> "queen"
  | Piece.King -> "king"

(* The pieces' grays, from the 256-color palette: a white or dark gray body
   with near-black lines, and a shade a step lighter than the body. *)
let piece_outline = 234
let piece_fill = function Color.White -> 231 | Color.Black -> 238
let piece_shade = function Color.White -> 252 | Color.Black -> 242

(* [svg_piece buf x y p] draws [p] in the square whose top left is (x, y). *)
let svg_piece buf x y (p : Piece.t) =
  let d = drawing_of p in
  let ink = hex_of_ansi piece_outline in
  let fill = hex_of_ansi (piece_fill p.color) in
  let shade = hex_of_ansi (piece_shade p.color) in
  Printf.bprintf buf
    "<g class=\"piece %s\" transform=\"translate(%d %d) %s\" stroke=\"%s\" \
     stroke-width=\"%s\" stroke-linejoin=\"round\" stroke-linecap=\"round\">"
    (class_of p.kind) x y d.space ink d.stroke_width;
  List.iter
    (function
      | Body path -> Printf.bprintf buf "<path d=\"%s\" fill=\"%s\"/>" path fill
      | Shade path ->
          Printf.bprintf buf "<path d=\"%s\" fill=\"%s\" stroke=\"none\"/>" path
            shade
      | Lines path -> Printf.bprintf buf "<path d=\"%s\" fill=\"none\"/>" path
      | Detail path ->
          Printf.bprintf buf "<path d=\"%s\" fill=\"%s\" stroke=\"none\"/>" path
            ink)
    d.parts;
  Buffer.add_string buf "</g>"

(* A selected square also gets a frame, drawn over its fill: otherwise a
   king that is in check and selected would show only the red of [Check],
   which outranks [Selected], and the player would get no sign that the
   click selected it. The frame is a darker blue than [Selected]'s fill, so
   it shows on that too, and every selection looks the same. *)
let selected_frame = 26
let frame_width = 8

let svg_frame buf x y =
  let inset = frame_width / 2 in
  Printf.bprintf buf
    "<rect x=\"%d\" y=\"%d\" width=\"%d\" height=\"%d\" fill=\"none\" \
     stroke=\"%s\" stroke-width=\"%d\" class=\"selected\"/>"
    (x + inset) (y + inset)
    (square_size - frame_width)
    (square_size - frame_width)
    (hex_of_ansi selected_frame)
    frame_width

(* The SVG board shows two highlights differently from Fancy, which can
   only color a square:

   - [Last_move] is green, a lighter green on light squares and a darker one
     on dark squares, so the checkerboard still shows through.
   - [Target] is not a color at all: an empty square the selected piece can
     move to gets a dark gray dot, and a piece it can capture gets a dark
     gray ring. So a target that is also the last move shows both. *)
let last_move_light = 150
let last_move_dark = 107
let marker_color = 234
let marker_opacity = "0.32"

let svg_dot buf x y =
  Printf.bprintf buf
    "<circle cx=\"%d\" cy=\"%d\" r=\"14\" fill=\"%s\" fill-opacity=\"%s\" \
     class=\"target\"/>"
    (x + (square_size / 2))
    (y + (square_size / 2))
    (hex_of_ansi marker_color) marker_opacity

let svg_ring buf x y =
  Printf.bprintf buf
    "<circle cx=\"%d\" cy=\"%d\" r=\"44\" fill=\"none\" stroke=\"%s\" \
     stroke-opacity=\"%s\" stroke-width=\"8\" class=\"target\"/>"
    (x + (square_size / 2))
    (y + (square_size / 2))
    (hex_of_ansi marker_color) marker_opacity

let svg_square buf ~column ~row sq piece hs =
  let x = margin + (column * square_size) in
  let y = margin + (row * square_size) in
  let dark = (Square.file sq + Square.rank sq) mod 2 = 0 in
  let base = if dark then dark_square else light_square in
  let fill_of = function
    | Last_move -> if dark then last_move_dark else last_move_light
    | h -> highlight_color h
  in
  (* Targets are markers, not fills, so they do not compete for the fill. *)
  let fill =
    hex_of_ansi
      (match strongest (List.filter (fun h -> h <> Target) hs) with
      | Some h -> fill_of h
      | None -> base)
  in
  let target = List.mem Target hs in
  let name = Square.to_string sq in
  let label =
    match piece with
    | None -> name
    | Some p -> name ^ ", " ^ Piece.to_string p
  in
  Printf.bprintf buf
    "<g data-square=\"%s\" aria-label=\"%s\"><rect x=\"%d\" y=\"%d\" \
     width=\"%d\" height=\"%d\" fill=\"%s\"/>"
    name label x y square_size square_size fill;
  if List.mem Selected hs then svg_frame buf x y;
  (* A ring goes under the piece it surrounds; a dot is on an empty square. *)
  if target && piece <> None then svg_ring buf x y;
  Option.iter (svg_piece buf x y) piece;
  if target && piece = None then svg_dot buf x y;
  Buffer.add_string buf "</g>\n"

(* Rank numbers centred in the left margin, file letters in the bottom one. *)
let svg_labels buf perspective =
  let label x y text =
    Printf.bprintf buf "<text x=\"%d\" y=\"%d\" class=\"label\">%s</text>\n" x
      y text
  in
  List.iteri
    (fun row rank ->
      label (margin / 2)
        (margin + (row * square_size) + (square_size / 2))
        (string_of_int (rank + 1)))
    (ranks_top_down perspective);
  List.iteri
    (fun column file ->
      label
        (margin + (column * square_size) + (square_size / 2))
        (board_size - (margin / 2))
        (file_letter file))
    (files_left_right perspective)

(* Text is centred on its position. The glyph font list favours fonts with
   chess symbols on each common system. *)
let svg_style =
  "<style>text{text-anchor:middle;dominant-baseline:central;\
   font-family:'Apple Symbols','Segoe UI Symbol','Noto Sans \
   Symbols 2','DejaVu Sans',sans-serif;user-select:none}\
   .piece{pointer-events:none}\
   .label{font-size:14px;fill:#555;font-family:sans-serif}</style>\n"

let draw_svg perspective highlights board =
  let buf = Buffer.create 16384 in
  Printf.bprintf buf
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\" \
     class=\"board\" role=\"img\" aria-label=\"Chess board\">\n"
    board_size board_size;
  Buffer.add_string buf svg_style;
  List.iteri
    (fun row rank ->
      List.iteri
        (fun column file ->
          let sq = square ~file ~rank in
          svg_square buf ~column ~row sq (Board.get board sq)
            (highlights_on highlights sq))
        (files_left_right perspective))
    (ranks_top_down perspective);
  svg_labels buf perspective;
  Buffer.add_string buf "</svg>\n";
  Buffer.contents buf

(* ------------------------------------------------------------------ *)
(* Public                                                               *)
(* ------------------------------------------------------------------ *)

let ascii ?(style = Plain) ?(perspective = Color.White) ?(highlights = []) b =
  match style with
  | Plain -> draw plain perspective highlights b
  | Fancy -> draw fancy perspective highlights b

let svg ?(perspective = Color.White) ?(highlights = []) b =
  draw_svg perspective highlights b

let piece_svg p =
  let buf = Buffer.create 1024 in
  Printf.bprintf buf
    "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 %d %d\" \
     role=\"img\" aria-label=\"%s\">"
    square_size square_size (Piece.to_string p);
  Buffer.add_string buf svg_style;
  svg_piece buf 0 0 p;
  Buffer.add_string buf "</svg>";
  Buffer.contents buf
