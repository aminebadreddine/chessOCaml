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

(* Both sides use the filled glyphs: the outline ones are hard to see on a
   dark square. The side is told apart by the glyph's color instead. *)
let glyph = function
  | Piece.King -> "\u{265A}"
  | Piece.Queen -> "\u{265B}"
  | Piece.Rook -> "\u{265C}"
  | Piece.Bishop -> "\u{265D}"
  | Piece.Knight -> "\u{265E}"
  | Piece.Pawn -> "\u{265F}"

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
(* Square board: square cells, coordinates on the squares              *)
(* ------------------------------------------------------------------ *)

(* A terminal character is about twice as tall as it is wide, so a square
   [size] lines tall is [2 * size + 1] characters wide; the width is odd so
   that a glyph can sit exactly in the middle. The coordinates sit on the
   squares, as on chess sites: the rank number in the top-left corner of
   each square in the left-hand column, the file letter in the bottom-right
   corner of each square in the bottom row, drawn in the other square color
   so they read on either.

   Terminals that can show images draw the pieces as pictures instead of
   glyphs: see [piece_images]. *)

let min_square_size = 3
let max_square_size = 12
let clamp_size size = max min_square_size (min max_square_size size)
let square_width size = (2 * size) + 1

let square_color sq =
  if (Square.file sq + Square.rank sq) mod 2 = 0 then dark_square
  else light_square

let piece_color (p : Piece.t) =
  match p.color with Color.White -> white_piece | Color.Black -> black_piece

(* The [size] lines of one square. [rank_label] and [file_label] are the
   coordinates to print on it, if any. *)
let square_lines ~size ~glyphs sq piece hs ~rank_label ~file_label =
  let width = square_width size in
  let base = square_color sq in
  let bg =
    match strongest hs with Some h -> highlight_color h | None -> base
  in
  let label_fg =
    foreground (if base = dark_square then light_square else dark_square)
  in
  let char_at line col =
    match (rank_label, file_label, piece) with
    | Some r, _, _ when line = 0 && col = 0 -> background bg ^ label_fg ^ r
    | _, Some f, _ when line = size - 1 && col = width - 1 ->
        background bg ^ label_fg ^ f
    | _, _, Some p when glyphs && line = size / 2 && col = width / 2 ->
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
    ?(highlights = []) ?(glyphs = true) b =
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
            square_lines ~size ~glyphs sq (Board.get b sq)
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

let piece_images ?(size = min_square_size) ?(perspective = Color.White)
    ?(top = 1) ?(left = 1) b =
  let size = clamp_size size in
  let width = square_width size in
  List.map
    (fun (row, col, sq) ->
      (* The picture fills its square; the coordinates in the corners show
         through its transparent background. An empty square gets a blank
         picture: terminals keep a picture until another replaces it, so
         without one a piece that moved away would stay drawn. *)
      let png =
        match Board.get b sq with
        | Some p -> Piece_art.png_base64 p
        | None -> blank_png
      in
      Printf.sprintf "\027[%d;%dH" (top + (row * size)) (left + (col * width))
      ^ inline_image ~width ~height:size png)
    (squares_in_view perspective)
  |> String.concat ""

(* ------------------------------------------------------------------ *)
(* Public                                                               *)
(* ------------------------------------------------------------------ *)

let ascii ?(style = Plain) ?(perspective = Color.White) ?(highlights = []) b =
  match style with
  | Plain -> draw plain perspective highlights b
  | Fancy -> draw fancy perspective highlights b

let svg ?last_move (_b : Board.t) : string =
  ignore last_move;
  failwith "Render.svg: not implemented yet"
