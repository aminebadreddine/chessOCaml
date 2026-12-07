(** Tests for the interface layer: {!Render}, {!Notation}, {!Command},
    {!Session} and {!View}. Owner: Amine.

    Kept apart from [test_chessOCaml.ml] so that interface work never has to
    edit the engine suite. The harness is a copy of that file's, so failures
    read the same way. Every check here is in the foundation group: the
    interface does not depend on any unimplemented rule. *)

open OUnit2
open ChessOCaml

(* ------------------------------------------------------------------ *)
(* Harness                                                             *)
(* ------------------------------------------------------------------ *)

(* The project's check helpers, written on top of OUnit2 so the tests below
   read as before while OUnit2 does the running and reporting. Each named
   section in the suite at the bottom becomes one OUnit2 test case; a failing
   check aborts that section and OUnit2 names it in the report. *)

let check name condition = assert_bool name condition

let check_string name ~expected ~actual =
  assert_equal ~msg:name ~printer:(Printf.sprintf "%S") expected actual

let check_int name ~expected ~actual =
  assert_equal ~msg:name ~printer:string_of_int expected actual

(* For the cases a [check] cannot express, such as an unexpected constructor. *)
let fail name detail = assert_failure (name ^ ": " ^ detail)


let sq name =
  match Square.of_string name with
  | Some s -> s
  | None -> failwith ("test bug: no square called " ^ name)

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* [strip_ansi s] is [s] with every escape sequence ESC [ ... m removed, so a
   fancy diagram can be compared by its visible text. *)
let strip_ansi s =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec go i =
    if i >= len then ()
    else if s.[i] = '\027' then
      match String.index_from_opt s i 'm' with
      | Some j -> go (j + 1)
      | None -> ()
    else (
      Buffer.add_char buf s.[i];
      go (i + 1))
  in
  go 0;
  Buffer.contents buf

let lines s = String.split_on_char '\n' s |> List.filter (( <> ) "")

let one_piece name piece =
  Board.set Board.empty (sq name) (Some piece)

(* ------------------------------------------------------------------ *)
(* Render: plain                                                       *)
(* ------------------------------------------------------------------ *)

let initial_white =
  "8 r n b q k b n r \n\
   7 p p p p p p p p \n\
   6 . . . . . . . . \n\
   5 . . . . . . . . \n\
   4 . . . . . . . . \n\
   3 . . . . . . . . \n\
   2 P P P P P P P P \n\
   1 R N B Q K B N R \n\
  \  a b c d e f g h\n"

let initial_black =
  "1 R N B K Q B N R \n\
   2 P P P P P P P P \n\
   3 . . . . . . . . \n\
   4 . . . . . . . . \n\
   5 . . . . . . . . \n\
   6 . . . . . . . . \n\
   7 p p p p p p p p \n\
   8 r n b k q b n r \n\
  \  h g f e d c b a\n"

let test_render_plain () =
  check_string "defaults draw the starting board" ~expected:initial_white
    ~actual:(Render.ascii Board.initial);
  check_string "defaults match Board.to_ascii"
    ~expected:(Board.to_ascii Board.initial)
    ~actual:(Render.ascii Board.initial);
  check_string "an explicit Plain from White is the default"
    ~expected:initial_white
    ~actual:
      (Render.ascii ~style:Render.Plain ~perspective:Color.White Board.initial);
  check_string "from Black, rank 1 is on top and files run h to a"
    ~expected:initial_black
    ~actual:(Render.ascii ~perspective:Color.Black Board.initial);
  let knight = one_piece "g1" (Piece.make Color.White Piece.Knight) in
  check_string "a lone piece lands on its square"
    ~expected:"1 . . . . . . N . "
    ~actual:(List.nth (lines (Render.ascii knight)) 7);
  check_string "from Black the same piece is mirrored"
    ~expected:"1 . N . . . . . . "
    ~actual:(List.hd (lines (Render.ascii ~perspective:Color.Black knight)));
  let targets =
    [ (sq "f3", Render.Target); (sq "h3", Render.Target); (sq "e2", Render.Target) ]
  in
  let board =
    Board.set knight (sq "e2") (Some (Piece.make Color.Black Piece.Pawn))
  in
  let drawn = lines (Render.ascii ~highlights:targets board) in
  check_string "empty targets show as *" ~expected:"3 . . . . . * . * "
    ~actual:(List.nth drawn 5);
  check_string "an occupied target keeps its piece letter"
    ~expected:"2 . . . . p . . . "
    ~actual:(List.nth drawn 6);
  let other =
    [
      (sq "f3", Render.Last_move);
      (sq "h3", Render.Selected);
      (sq "g1", Render.Check);
    ]
  in
  check_string "plain ignores every highlight but Target"
    ~expected:(Render.ascii board)
    ~actual:(Render.ascii ~highlights:other board);
  check_string "a target that also has a stronger highlight still shows *"
    ~expected:"3 . . . . . * . . "
    ~actual:
      (List.nth
         (lines
            (Render.ascii
               ~highlights:[ (sq "f3", Render.Selected); (sq "f3", Render.Target) ]
               Board.empty))
         5);
  check_int "an empty board has nine lines" ~expected:9
    ~actual:(List.length (lines (Render.ascii Board.empty)))

(* ------------------------------------------------------------------ *)
(* Render: fancy                                                       *)
(* ------------------------------------------------------------------ *)

let reset = "\027[0m"
let bg n = Printf.sprintf "\027[48;5;%dm" n

(* The escape-free text of a fancy diagram of the starting position. *)
let fancy_initial_text =
  "8  \u{2656}  \u{2658}  \u{2657}  \u{2655}  \u{2654}  \u{2657}  \u{2658}  \u{2656} \n\
   7  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659} \n\
   6                         \n\
   5                         \n\
   4                         \n\
   3                         \n\
   2  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659}  \u{2659} \n\
   1  \u{2656}  \u{2658}  \u{2657}  \u{2655}  \u{2654}  \u{2657}  \u{2658}  \u{2656} \n\
  \   a  b  c  d  e  f  g  h \n"

(* [fancy_cells line] is the raw text of each square in a fancy rank line, in
   display order, escapes included. Squares are told apart by the background
   escape that starts each of them; the reset ending the line stays attached
   to the last square. *)
let fancy_cells line =
  match String.split_on_char '\027' line with
  | [] -> []
  | _label :: rest ->
      (* Each square starts with a background escape "[48;5;Nm"; a piece
         adds a foreground escape after it. Group them back up. *)
      let rec group acc = function
        | [] -> List.rev acc
        | part :: more when String.length part > 1 && String.sub part 0 2 = "[4"
          ->
            group (("\027" ^ part) :: acc) more
        | part :: more -> (
            match acc with
            | last :: acc' -> group ((last ^ "\027" ^ part) :: acc') more
            | [] -> group acc more)
      in
      group [] rest

let test_render_fancy () =
  let drawn = Render.ascii ~style:Render.Fancy Board.initial in
  check_string "fancy shows glyphs on the right squares"
    ~expected:fancy_initial_text ~actual:(strip_ansi drawn);
  check "every fancy line ends with a reset"
    (List.for_all
       (fun l -> String.ends_with ~suffix:reset l)
       (lines drawn));
  check "fancy uses color" (contains ~sub:"\027[48;5;" drawn);
  check_string "fancy from Black mirrors the board"
    ~expected:"1  \u{2656}  \u{2658}  \u{2657}  \u{2654}  \u{2655}  \u{2657}  \u{2658}  \u{2656} "
    ~actual:
      (List.hd
         (lines
            (strip_ansi
               (Render.ascii ~style:Render.Fancy ~perspective:Color.Black
                  Board.initial))));
  let rank1 = List.nth (lines drawn) 7 in
  let cells = fancy_cells rank1 in
  check_int "a rank has eight squares" ~expected:8 ~actual:(List.length cells);
  check "a1 is a dark square" (String.starts_with ~prefix:(bg 137) (List.nth cells 0));
  check "b1 is a light square"
    (String.starts_with ~prefix:(bg 180) (List.nth cells 1));
  check "white pieces are drawn in white"
    (contains ~sub:"\027[38;5;231m" (List.nth cells 0));
  let rank8 = fancy_cells (List.hd (lines drawn)) in
  check "black pieces are drawn in black"
    (contains ~sub:"\027[38;5;16m" (List.nth rank8 0))

let test_render_highlights () =
  (* e1 is file 4 of rank 1, the eighth line from the top for White. It is a
     dark square, like a1. *)
  let e1_cell hs =
    let drawn = Render.ascii ~style:Render.Fancy ~highlights:hs Board.initial in
    List.nth (fancy_cells (List.nth (lines drawn) 7)) 4
  in
  let starts_with n hs = String.starts_with ~prefix:(bg n) (e1_cell hs) in
  check "Last_move is yellow" (starts_with 186 [ (sq "e1", Render.Last_move) ]);
  check "Selected is blue" (starts_with 75 [ (sq "e1", Render.Selected) ]);
  check "Target is green" (starts_with 114 [ (sq "e1", Render.Target) ]);
  check "Check is red" (starts_with 203 [ (sq "e1", Render.Check) ]);
  check "Check beats everything"
    (starts_with 203
       [
         (sq "e1", Render.Last_move);
         (sq "e1", Render.Selected);
         (sq "e1", Render.Check);
         (sq "e1", Render.Target);
       ]);
  check "Selected beats Target and Last_move"
    (starts_with 75
       [
         (sq "e1", Render.Target);
         (sq "e1", Render.Selected);
         (sq "e1", Render.Last_move);
       ]);
  check "Target beats Last_move"
    (starts_with 114 [ (sq "e1", Render.Last_move); (sq "e1", Render.Target) ]);
  check "a highlight elsewhere leaves e1 alone"
    (starts_with 137 [ (sq "e2", Render.Check) ]);
  check_string "highlights do not change the visible text"
    ~expected:fancy_initial_text
    ~actual:
      (strip_ansi
         (Render.ascii ~style:Render.Fancy
            ~highlights:[ (sq "e1", Render.Check); (sq "e4", Render.Target) ]
            Board.initial))

(* ------------------------------------------------------------------ *)
(* Render: SVG                                                         *)
(* ------------------------------------------------------------------ *)

(* [occurrences ~sub s] is how many times [sub] occurs in [s]. *)
let occurrences ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i count =
    if i + n > m then count
    else if String.sub s i n = sub then go (i + n) (count + 1)
    else go (i + 1) count
  in
  if n = 0 then 0 else go 0 0

(* The opening tag of a square's group and its rectangle, which is where the
   square is drawn and in what color: [square_tag svg "a8"] is the text from
   [<g data-square="a8"] up to the end of its [<rect .../>]. *)
let square_tag svg name =
  let start_tag = Printf.sprintf "<g data-square=\"%s\"" name in
  let len = String.length svg and n = String.length start_tag in
  let rec find i =
    if i + n > len then failwith ("no square " ^ name)
    else if String.sub svg i n = start_tag then i
    else find (i + 1)
  in
  let start = find 0 in
  let stop = String.index_from svg start '/' in
  String.sub svg start (stop - start)

(* [square_group svg name] is the whole group drawing square [name], from
   [<g data-square="..."] to its [</g>]: fill, frame and piece. *)
let square_group svg name =
  let start_tag = Printf.sprintf "<g data-square=\"%s\"" name in
  let len = String.length svg and n = String.length start_tag in
  let rec find i =
    if i + n > len then failwith ("no square " ^ name)
    else if String.sub svg i n = start_tag then i
    else find (i + 1)
  in
  let start = find 0 in
  let rec close i =
    if String.sub svg i 4 = "</g>" then i + 4 else close (i + 1)
  in
  String.sub svg start (close start - start)

(* Fancy's colors, as the SVG draws them. *)
let light = "#d7af87"
let dark = "#af875f"
let selected_blue = "#5fafff"
let check_red = "#ff5f5f"
let last_move_light_green = "#afd787"
let last_move_dark_green = "#87af5f"

let test_render_svg () =
  let start = Render.svg Board.initial in
  check "it is one SVG element"
    (String.starts_with ~prefix:"<svg xmlns=\"http://www.w3.org/2000/svg\""
       start
    && String.ends_with ~suffix:"</svg>\n" start
    && occurrences ~sub:"<svg" start = 1);
  check_int "64 squares" ~expected:64
    ~actual:(occurrences ~sub:"<g data-square=" start);
  check "each square is named exactly once"
    (List.for_all
       (fun s ->
         occurrences
           ~sub:(Printf.sprintf "data-square=\"%s\"" (Square.to_string s))
           start
         = 1)
       Square.all);
  (* A glyph is class="piece"; the knight's camel is class="piece camel". *)
  check_int "32 pieces at the start" ~expected:32
    ~actual:(occurrences ~sub:"class=\"piece" start);
  check_int "no pieces on an empty board" ~expected:0
    ~actual:(occurrences ~sub:"class=\"piece" (Render.svg Board.empty));
  check_int "the four knights are drawn as camels" ~expected:4
    ~actual:(occurrences ~sub:"class=\"piece camel\"" start);
  check "no knight glyph is drawn" (not (contains ~sub:"\u{2658}" start));
  (* Every piece is drawn in the same style, none as a font glyph. *)
  check "no piece is a text glyph"
    (not (contains ~sub:"<text class=\"piece" start));
  List.iter
    (fun (name, count) ->
      check_int
        (Printf.sprintf "%d %ss at the start" count name)
        ~expected:count
        ~actual:(occurrences ~sub:("class=\"piece " ^ name ^ "\"") start))
    [
      ("pawn", 16); ("rook", 4); ("camel", 4); ("bishop", 4); ("queen", 2);
      ("king", 2);
    ];
  check "white and black pieces share the outline color"
    (contains ~sub:"stroke=\"#1c1c1c\"" (square_group start "e1")
    && contains ~sub:"stroke=\"#1c1c1c\"" (square_group start "e8"));
  check "a camel is on b1" (contains ~sub:"camel" (square_group start "b1"));
  check "but it is still a knight to a screen reader"
    (contains ~sub:"aria-label=\"b1, white knight\"" start);
  check "a black camel is dark gray"
    (contains ~sub:"fill=\"#444444\"" (square_group start "g8"));
  check "a white camel is white"
    (contains ~sub:"fill=\"#ffffff\"" (square_group start "g1"));
  check "a square's label names its piece"
    (contains ~sub:"aria-label=\"e1, white king\"" start);
  check "an empty square's label is its name"
    (contains ~sub:"aria-label=\"e4\"" start);
  check_int "8 rank and 8 file labels" ~expected:16
    ~actual:(occurrences ~sub:"class=\"label\"" start);
  (* Where squares are drawn: the top-left square is at (20, 20). *)
  check "from White, a8 is top left"
    (contains ~sub:"x=\"20\" y=\"20\"" (square_tag start "a8"));
  check "from White, h1 is bottom right"
    (contains ~sub:"x=\"720\" y=\"720\"" (square_tag start "h1"));
  let from_black = Render.svg ~perspective:Color.Black Board.initial in
  check "from Black, h1 is top left"
    (contains ~sub:"x=\"20\" y=\"20\"" (square_tag from_black "h1"));
  check "from Black, a8 is bottom right"
    (contains ~sub:"x=\"720\" y=\"720\"" (square_tag from_black "a8"));
  (* Colors, shared with Fancy. *)
  check "a1 is a dark square" (contains ~sub:dark (square_tag start "a1"));
  check "h1 is a light square" (contains ~sub:light (square_tag start "h1"));
  let with_highlights hs = Render.svg ~highlights:hs Board.initial in
  (* Targets are dots or rings, not colors. *)
  let marker = "class=\"target\"" in
  let empty_target =
    square_group (with_highlights [ (sq "e4", Render.Target) ]) "e4"
  in
  check "an empty target gets a dot"
    (contains ~sub:"r=\"14\"" empty_target
    && contains ~sub:marker empty_target);
  check "and keeps its square's color" (contains ~sub:light empty_target);
  let capture =
    square_group (with_highlights [ (sq "e7", Render.Target) ]) "e7"
  in
  check "a piece that can be captured gets a ring"
    (contains ~sub:"r=\"44\"" capture && contains ~sub:marker capture);
  check "the ring is drawn under the piece"
    (let index sub =
       let n = String.length sub and len = String.length capture in
       let rec go i =
         if i + n > len then failwith ("test bug: no " ^ sub ^ " on e7")
         else if String.sub capture i n = sub then i
         else go (i + 1)
       in
       go 0
     in
     index marker < index "class=\"piece ");
  check_int "one marker per target" ~expected:2
    ~actual:
      (occurrences ~sub:marker
         (with_highlights
            [ (sq "e4", Render.Target); (sq "e7", Render.Target) ]));
  (* The last move is green, lighter on light squares. *)
  let last =
    with_highlights
      [ (sq "g1", Render.Last_move); (sq "f3", Render.Last_move) ]
  in
  check "the last move on a dark square is dark green"
    (contains ~sub:last_move_dark_green (square_tag last "g1"));
  check "the last move on a light square is light green"
    (contains ~sub:last_move_light_green (square_tag last "f3"));
  check "a target on the last move shows both"
    (let both =
       square_group
         (with_highlights
            [ (sq "e4", Render.Last_move); (sq "e4", Render.Target) ])
         "e4"
     in
     contains ~sub:last_move_light_green both && contains ~sub:marker both);
  check "Check beats Last_move on the same square"
    (contains ~sub:check_red
       (square_tag
          (with_highlights
             [ (sq "e1", Render.Last_move); (sq "e1", Render.Check) ])
          "e1"));
  check "Selected beats Target on the same square"
    (contains ~sub:selected_blue
       (square_tag
          (with_highlights
             [ (sq "g1", Render.Target); (sq "g1", Render.Selected) ])
          "g1"));
  (* The selection frame. *)
  let frame = "class=\"selected\"" in
  check_int "no frame when nothing is selected" ~expected:0
    ~actual:(occurrences ~sub:frame start);
  let g1 = with_highlights [ (sq "g1", Render.Selected) ] in
  check_int "one frame for one selected square" ~expected:1
    ~actual:(occurrences ~sub:frame g1);
  check "the frame is on the selected square"
    (contains ~sub:frame (square_group g1 "g1"));
  let king =
    square_group
      (with_highlights [ (sq "e1", Render.Check); (sq "e1", Render.Selected) ])
      "e1"
  in
  check "a selected king in check keeps the red of Check"
    (contains ~sub:check_red king);
  check "and gets the frame too, so the selection shows"
    (contains ~sub:frame king);
  check "the frame is drawn under the piece, so the piece stays on top"
    (let index sub =
       let n = String.length sub and len = String.length king in
       let rec go i =
         if i + n > len then failwith ("test bug: no " ^ sub ^ " on e1")
         else if String.sub king i n = sub then i
         else go (i + 1)
       in
       go 0
     in
     index frame < index "class=\"piece ");
  (* One piece on its own, for buttons. *)
  let icon kind color = Render.piece_svg (Piece.make color kind) in
  let knight = icon Piece.Knight Color.White in
  check "piece_svg is one SVG element"
    (String.starts_with ~prefix:"<svg" knight
    && String.ends_with ~suffix:"</svg>" knight
    && occurrences ~sub:"<svg" knight = 1);
  check "piece_svg draws the knight as a camel"
    (contains ~sub:"class=\"piece camel\"" knight);
  check "piece_svg names the piece"
    (contains ~sub:"aria-label=\"white knight\"" knight);
  check "piece_svg draws a queen as the board does"
    (contains ~sub:"class=\"piece queen\"" (icon Piece.Queen Color.Black));
  check "a highlight changes only its own square"
    (contains ~sub:light
       (square_tag (with_highlights [ (sq "e4", Render.Target) ]) "h1"))

(* ------------------------------------------------------------------ *)
(* Notation: long algebraic                                            *)
(* ------------------------------------------------------------------ *)

let position_of_fen fen =
  match Fen.to_position fen with
  | Ok pos -> pos
  | Error reason -> failwith ("test bug: bad FEN " ^ fen ^ ": " ^ reason)

(* A white pawn on a7 about to promote, with nothing on a8. *)
let promotion_position = position_of_fen "4k3/P7/8/8/8/8/8/4K3 w - - 0 1"

(* The white knight on e2 is pinned to its king by the rook on e7. *)
let pinned_position = position_of_fen "4k3/4r3/8/8/8/8/4N3/4K3 w - - 0 1"

(* The white king on e1 is in check from the rook on a1. *)
let check_position = position_of_fen "4k3/8/8/8/8/8/8/r3K3 w - - 0 1"

(* The position after 1. e4, with Black to move. *)
let black_to_move =
  position_of_fen
    "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1"

(* [describe r] is a parse result as one line of text, so that results can be
   compared with [check_string] and a failure shows the whole value. *)
let describe = function
  | Ok m -> "Ok " ^ Move.to_string m
  | Error (Notation.Malformed s) -> Printf.sprintf "Malformed %S" s
  | Error (Notation.No_such_move s) -> Printf.sprintf "No_such_move %S" s
  | Error (Notation.Ambiguous (s, moves)) ->
      Printf.sprintf "Ambiguous %S [%s]" s
        (String.concat " " (List.map Move.to_string moves))

let check_parse name pos text ~expected =
  check_string name ~expected ~actual:(describe (Notation.parse pos text))

let test_notation_long_algebraic () =
  let start = Position.initial in
  (* Legal moves are read. *)
  check_parse "a pawn push" start "e2e4" ~expected:"Ok e2e4";
  check_parse "a knight move" start "g1f3" ~expected:"Ok g1f3";
  check_parse "upper case and surrounding whitespace" start "  E2E4 \n"
    ~expected:"Ok e2e4";
  check_parse "a hyphen between the squares" start "e2-e4" ~expected:"Ok e2e4";
  check_parse "a move by Black" black_to_move "e7e5" ~expected:"Ok e7e5";
  check_parse "White cannot move when it is Black's turn" black_to_move "d2d4"
    ~expected:"No_such_move \"d2d4\"";
  (* Text that is not move-shaped. *)
  check_parse "empty input" start "" ~expected:"Malformed \"\"";
  check_parse "only whitespace" start "   " ~expected:"Malformed \"\"";
  check_parse "one square" start "e2" ~expected:"Malformed \"e2\"";
  check_parse "off the board" start "z9e4" ~expected:"Malformed \"z9e4\"";
  check_parse "too long" start "e2e4e5" ~expected:"Malformed \"e2e4e5\"";
  check_parse "a hyphen in the wrong place" start "e-2e4"
    ~expected:"Malformed \"e-2e4\"";
  check_parse "two hyphens" start "e2--e4" ~expected:"Malformed \"e2--e4\"";
  check_parse "castling in standard algebraic" start "O-O"
    ~expected:"Malformed \"O-O\"";
  check_parse "promotion to a king" promotion_position "a7a8k"
    ~expected:"Malformed \"a7a8k\"";
  (* Move-shaped, but not legal. *)
  check_parse "a pawn cannot move three squares" start "e2e5"
    ~expected:"No_such_move \"e2e5\"";
  check_parse "from an empty square" start "e4e5"
    ~expected:"No_such_move \"e4e5\"";
  check_parse "the other side's piece" start "e7e5"
    ~expected:"No_such_move \"e7e5\"";
  check_parse "a promotion letter on an ordinary move" start "e2e4q"
    ~expected:"No_such_move \"e2e4q\"";
  check_parse "a pinned piece cannot move" pinned_position "e2c3"
    ~expected:"No_such_move \"e2c3\"";
  check_parse "the king cannot stay in check" check_position "e1f1"
    ~expected:"No_such_move \"e1f1\"";
  check_parse "the king can step out of check" check_position "e1e2"
    ~expected:"Ok e1e2";
  (* Promotion. *)
  check_parse "promote to a queen" promotion_position "a7a8q"
    ~expected:"Ok a7a8q";
  check_parse "promote to a knight, upper case" promotion_position "a7a8N"
    ~expected:"Ok a7a8n";
  check_parse "a hyphen in a promotion" promotion_position "a7-a8r"
    ~expected:"Ok a7a8r";
  (* An ambiguous promotion: checked as a set, plus the order [parse]
     promises, so the test does not depend on how [Move.compare] happens to
     order promotion pieces. *)
  match Notation.parse promotion_position "a7a8" with
  | Error (Notation.Ambiguous (text, moves)) ->
      check_string "an ambiguous promotion keeps the input" ~expected:"a7a8"
        ~actual:text;
      check_string "an ambiguous promotion offers all four pieces"
        ~expected:"a7a8b a7a8n a7a8q a7a8r"
        ~actual:
          (String.concat " "
             (List.sort compare (List.map Move.to_string moves)));
      check "the candidates are sorted by Move.compare"
        (List.sort Move.compare moves = moves)
  | result ->
      fail "a promotion with no piece is ambiguous"
        ("expected Ambiguous but got " ^ describe result)

let test_notation_errors () =
  let message pos text =
    match Notation.parse pos text with
    | Ok _ -> failwith ("test bug: " ^ text ^ " parsed")
    | Error e -> Notation.error_to_string e
  in
  let malformed = message Position.initial "hello" in
  check "Malformed quotes the input" (contains ~sub:"\"hello\"" malformed);
  check "Malformed shows an example" (contains ~sub:"e2e4" malformed);
  check "No_such_move quotes the input"
    (contains ~sub:"\"e2e5\"" (message Position.initial "e2e5"));
  check "the input is quoted as typed, not escaped"
    (contains ~sub:"\"\xc3\xa94\"" (message Position.initial "\xc3\xa94"));
  List.iter
    (fun castle ->
      check
        (castle ^ " explains how to castle")
        (contains ~sub:"e1g1" (message Position.initial castle)))
    [ "O-O"; "o-o-o"; "0-0" ];
  let promotion = message promotion_position "a7a8" in
  check "an ambiguous promotion asks for a piece"
    (contains ~sub:"which piece" promotion);
  check "an ambiguous promotion lists the choices"
    (contains ~sub:"a7a8n, a7a8b, a7a8r or a7a8q" promotion);
  let knights =
    [ Move.make (sq "b1") (sq "d2"); Move.make (sq "f3") (sq "d2") ]
  in
  let other = Notation.error_to_string (Notation.Ambiguous ("Nd2", knights)) in
  check "any other ambiguity lists the moves without mentioning promotion"
    (contains ~sub:"b1d2 or f3d2" other
    && not (contains ~sub:"which piece" other))

(* Expected answers are standard algebraic notation worked out by hand for
   each position. *)
let test_notation_san () =
  let san name fen text ~expected =
    let move = Option.get (Move.of_string text) in
    check_string ("to_san: " ^ name) ~expected
      ~actual:(Notation.to_san (position_of_fen fen) move)
  in
  let start = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" in
  san "a pawn push is just the square" start "e2e4" ~expected:"e4";
  san "a piece move has its letter" start "g1f3" ~expected:"Nf3";
  san "a pawn capture names its file"
    "rnbqkbnr/ppp1pppp/8/3p4/4P3/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 2" "e4d5"
    ~expected:"exd5";
  san "en passant is written like any pawn capture"
    "4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1" "e5d6" ~expected:"exd6";
  san "a piece capture" "4k3/8/8/3p4/8/8/8/3QK3 w - - 0 1" "d1d5"
    ~expected:"Qxd5";
  san "two knights on different files: add the file"
    "4k3/8/8/8/8/5N2/8/1N2K3 w - - 0 1" "b1d2" ~expected:"Nbd2";
  san "two rooks on one file: add the rank" "4k3/8/8/R7/8/8/8/R3K3 w - - 0 1"
    "a1a3" ~expected:"R1a3";
  san "rivals on both the file and the rank: add both"
    "4k3/8/8/8/8/Q7/8/Q1Q1K3 w - - 0 1" "a1b2" ~expected:"Qa1b2";
  let castles = "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1" in
  san "castling short" castles "e1g1" ~expected:"O-O";
  san "castling long" castles "e1c1" ~expected:"O-O-O";
  san "promotion, giving check" "4k3/P7/8/8/8/8/8/4K3 w - - 0 1" "a7a8q"
    ~expected:"a8=Q+";
  san "check" "4k3/8/8/8/8/8/8/R3K3 w - - 0 1" "a1a8" ~expected:"Ra8+";
  san "mate"
    "rnbqkbnr/pppp1ppp/8/4p3/6P1/5P2/PPPPP2P/RNBQKBNR b KQkq g3 0 2" "d8h4"
    ~expected:"Qh4#"

(* ------------------------------------------------------------------ *)
(* Command                                                             *)
(* ------------------------------------------------------------------ *)

(* [describe_command r] is a parse result as one line of text, so results can
   be compared with [check_string] and a failure shows the whole value. *)
let describe_command = function
  | Ok c -> "Ok " ^ Command.to_string c
  | Error message -> "Error " ^ message

let check_command name line ~expected =
  check_string name ~expected ~actual:(describe_command (Command.parse line))

(* One of every command, with and without arguments. *)
let every_command =
  Command.
    [
      Move "e2e4";
      Moves None;
      Moves (Some (sq "e2"));
      Undo;
      Flip;
      Style;
      Bot (Some Color.White);
      Bot (Some Color.Black);
      Bot None;
      Level Easy;
      Level Medium;
      Level Hard;
      Save default_save_file;
      Save "my game.chess";
      Load "my game.chess";
      New;
      Fen;
      Help;
      Quit;
    ]

let test_command_parse () =
  (* Commands with no arguments. *)
  check_command "undo" "undo" ~expected:"Ok undo";
  check_command "flip" "flip" ~expected:"Ok flip";
  check_command "style" "style" ~expected:"Ok style";
  check_command "new" "new" ~expected:"Ok new";
  check_command "fen" "fen" ~expected:"Ok fen";
  check_command "help" "help" ~expected:"Ok help";
  check_command "quit" "quit" ~expected:"Ok quit";
  check_command "a name in upper case" "UNDO" ~expected:"Ok undo";
  check_command "surrounding whitespace" "  \tflip \n" ~expected:"Ok flip";
  check_command "? is help" "?" ~expected:"Ok help";
  check_command "exit is quit" "Exit" ~expected:"Ok quit";
  (* moves *)
  check_command "moves alone" "moves" ~expected:"Ok moves";
  check_command "moves from a square" "moves e2" ~expected:"Ok moves e2";
  check_command "a square in upper case" "MOVES E2" ~expected:"Ok moves e2";
  check_command "a tab between name and square" "moves\te2"
    ~expected:"Ok moves e2";
  (* bot *)
  check_command "bot white" "bot white" ~expected:"Ok bot white";
  check_command "bot black, mixed case" "Bot Black" ~expected:"Ok bot black";
  check_command "bot off" "bot off" ~expected:"Ok bot off";
  check_command "level easy" "level easy" ~expected:"Ok level easy";
  check_command "a level in upper case" "Level HARD" ~expected:"Ok level hard";
  (* save and load *)
  check_command "save with no file uses the default" "save"
    ~expected:("Ok save " ^ Command.default_save_file);
  check_command "save to a file whose name has spaces and capitals"
    "save  Games/My Game.chess " ~expected:"Ok save Games/My Game.chess";
  check_command "load a file" "load old.chess" ~expected:"Ok load old.chess";
  (* Anything else is a move, kept as typed for Notation to check. *)
  check_command "a move" "e2e4" ~expected:"Ok e2e4";
  check_command "a move keeps its case" " Nf3 " ~expected:"Ok Nf3";
  check_command "a line that is no command is a move" "hello there"
    ~expected:"Ok hello there";
  check_command "a command name inside a word is not the command" "undone"
    ~expected:"Ok undone"

let test_command_errors () =
  let error line =
    match Command.parse line with
    | Ok c -> "parsed as " ^ Command.to_string c
    | Error message -> message
  in
  let check_error name line ~mentions =
    check name (List.for_all (fun sub -> contains ~sub (error line)) mentions)
  in
  check_error "a blank line asks for a move" "" ~mentions:[ "e2e4"; "help" ];
  check_error "a line of spaces asks for a move" "   \t"
    ~mentions:[ "e2e4"; "help" ];
  check_error "undo takes nothing" "undo 2" ~mentions:[ "undo" ];
  check_error "quit takes nothing" "quit now" ~mentions:[ "quit" ];
  check_error "moves takes a real square" "moves e9"
    ~mentions:[ "moves"; "square" ];
  check_error "moves takes one square" "moves e2 e4" ~mentions:[ "moves" ];
  check_error "bot needs a side" "bot" ~mentions:[ "white"; "black"; "off" ];
  check_error "bot needs a real side" "bot green"
    ~mentions:[ "white"; "black"; "off" ];
  check_error "load needs a file" "load" ~mentions:[ "load"; "file" ];
  check_error "level needs a level" "level"
    ~mentions:[ "easy"; "medium"; "hard" ];
  check_error "level needs a real level" "level extreme"
    ~mentions:[ "easy"; "medium"; "hard" ]

let test_command_help () =
  let first_word c =
    match String.split_on_char ' ' (Command.to_string c) with
    | word :: _ -> word
    | [] -> ""
  in
  List.iter
    (fun c ->
      match c with
      | Command.Move _ -> ()
      | _ ->
          let name = first_word c in
          check ("help lists " ^ name)
            (contains ~sub:("  " ^ name) Command.help))
    every_command;
  check "help explains how to type a move" (contains ~sub:"e2e4" Command.help);
  check "help lists the aliases" (contains ~sub:"exit" Command.help);
  check "help ends with a newline"
    (String.ends_with ~suffix:"\n" Command.help);
  (* to_string is what parse reads back. *)
  List.iter
    (fun c ->
      let text = Command.to_string c in
      check ("parse reads back " ^ text) (Command.parse text = Ok c))
    every_command

(* ------------------------------------------------------------------ *)
(* Session                                                             *)
(* ------------------------------------------------------------------ *)

(* A session on [game], or a new game, drawn plainly, with a seeded random
   state so the computer's moves are the same on every run. *)
let new_session ?bot ?(seed = 0) ?(game = Game.create ()) () =
  let s, _ =
    Session.create ~style:Render.Plain ?bot
      ~rng:(Random.State.make [| seed |])
      game
  in
  s

(* [run s lines] types each line in turn. It is the final session, with every
   message and action replied along the way. *)
let run s lines =
  List.fold_left
    (fun (s, messages, actions) line ->
      let s, (reply : Session.reply) = Session.handle s line in
      (s, messages @ reply.messages, actions @ reply.actions))
    (s, [], []) lines

(* The moves of the session's game, as "e2e4 e7e5". *)
let played s =
  String.concat " " (List.map Move.to_string (Game.moves (Session.game s)))

let said ~sub messages = List.exists (contains ~sub) messages
let fools_mate = [ "f2f3"; "e7e5"; "g2g4"; "d8h4" ]

let test_session_moves () =
  let s, messages, _ = run (new_session ()) [ "e2e4"; "e7e5" ] in
  check_string "moves are played in turn" ~expected:"e2e4 e7e5"
    ~actual:(played s);
  check "a move by the human gets no message" (messages = []);
  let s, messages, _ = run s [ "e2e5" ] in
  check_string "an illegal move changes nothing" ~expected:"e2e4 e7e5"
    ~actual:(played s);
  check "an illegal move is explained" (said ~sub:"not a legal move" messages);
  let s, messages, _ = run s [ "undo 2" ] in
  check_string "a malformed command changes nothing" ~expected:"e2e4 e7e5"
    ~actual:(played s);
  check "a malformed command is explained"
    (said ~sub:"does not take anything" messages);
  (* After checkmate, a move is refused because the game is over, not
     because it is illegal. *)
  let s, _, _ = run (new_session ()) fools_mate in
  check "fool's mate is checkmate"
    (Engine.status (Session.game s) = Status.Checkmate Color.White);
  let s, messages, _ = run s [ "a2a3" ] in
  check "no move after checkmate" (Game.ply (Session.game s) = 4);
  check "the game is over, and the player is told so"
    (said ~sub:"The game is over" messages)

let test_session_undo () =
  let s, _, _ = run (new_session ()) [ "e2e4"; "e7e5"; "undo" ] in
  check_string "undo takes back one move" ~expected:"e2e4" ~actual:(played s);
  let s, messages, _ = run (new_session ()) [ "undo" ] in
  check "nothing to undo at the start"
    (said ~sub:"no move to take back" messages);
  check_string "and the game is unchanged" ~expected:"" ~actual:(played s);
  let s, _, _ = run (new_session ()) (fools_mate @ [ "undo" ]) in
  check "undo works after checkmate" (Game.ply (Session.game s) = 3);
  (* With the computer playing, undo takes back its reply as well. *)
  let s, _, _ = run (new_session ~bot:Color.Black ()) [ "e2e4"; "d2d4" ] in
  check_int "two moves each" ~expected:4 ~actual:(Game.ply (Session.game s));
  let s, _, _ = run s [ "undo" ] in
  check_int "undo takes back the human's move and the computer's"
    ~expected:2 ~actual:(Game.ply (Session.game s));
  check "and it is the human's turn" (Game.turn (Session.game s) = Color.White);
  (* The computer moved first, so the human has nothing to take back. *)
  let s, messages, _ = run (new_session ~bot:Color.White ()) [ "undo" ] in
  check "nothing to undo when only the computer has moved"
    (said ~sub:"no move to take back" messages);
  check_int "and its move stays" ~expected:1 ~actual:(Game.ply (Session.game s))

let test_session_bot () =
  let s = new_session ~bot:Color.White () in
  check_int "a computer playing White moves at once" ~expected:1
    ~actual:(Game.ply (Session.game s));
  check "and the human sees the board from Black's side"
    (Session.perspective s = Color.Black);
  let s, messages, _ = run (new_session ~bot:Color.Black ()) [ "e2e4" ] in
  check_int "the computer replies to a move" ~expected:2
    ~actual:(Game.ply (Session.game s));
  check "and says what it played" (said ~sub:"Black plays " messages);
  let moves_with seed =
    let s, _, _ =
      run (new_session ~bot:Color.Black ~seed ()) [ "e2e4"; "d2d4"; "g1f3" ]
    in
    played s
  in
  check_string "a seeded computer plays the same moves every time"
    ~expected:(moves_with 7) ~actual:(moves_with 7);
  (* Different seeds must be able to give different games, or the seed
     does nothing. Deterministic: the same ten seeds every run. *)
  let games = List.sort_uniq compare (List.init 10 moves_with) in
  check "different seeds can give different games" (List.length games > 1);
  (* A session is a value: using it twice gives the same result, even
     though the computer draws from a random state each time. *)
  let s = new_session ~bot:Color.Black ~seed:3 () in
  let first, _ = Session.handle s "e2e4" in
  let second, _ = Session.handle s "e2e4" in
  check_string "the same session and command give the same game twice"
    ~expected:(played first) ~actual:(played second);
  let rng = Random.State.make [| 5 |] in
  let expected_draw = Random.State.bits (Random.State.copy rng) in
  let s, _ = Session.create ~bot:Color.White ~rng (Game.create ()) in
  ignore (Session.handle s "e7e5");
  check_int "the caller's random state is never advanced"
    ~expected:expected_draw ~actual:(Random.State.bits rng);
  (* Turning the computer on when it is its turn makes it move. *)
  let s, messages, _ = run (new_session ()) [ "bot white" ] in
  check_int "bot white at the start moves at once" ~expected:1
    ~actual:(Game.ply (Session.game s));
  check "and says who plays what" (said ~sub:"you play Black" messages);
  let s, _, _ = run s [ "bot off"; "e7e5" ] in
  check_int "after bot off, nobody replies" ~expected:2
    ~actual:(Game.ply (Session.game s));
  check "the computer is off" (Session.bot s = None);
  (* The computer stops when the game ends. *)
  let s, _, _ = run (new_session ()) [ "f2f3"; "e7e5"; "g2g4" ] in
  let s, _, _ = run s [ "bot white"; "d8h4" ] in
  check "the computer does not move after it is mated"
    (Game.ply (Session.game s) = 4
    && Engine.status (Session.game s) = Status.Checkmate Color.White)

let test_session_moves_list () =
  let s, messages, _ = run (new_session ()) [ "moves g1" ] in
  check "moves g1 lists the knight's moves"
    (said ~sub:"White knight on g1 can move to f3 h3." messages);
  check "and selects g1" (Session.selected s = Some (sq "g1"));
  let kept, _, _ = run s [ "flip" ] in
  check "flip keeps the selection" (Session.selected kept = Some (sq "g1"));
  let cleared, _, _ = run s [ "fen" ] in
  check "any other command clears it" (Session.selected cleared = None);
  let s, messages, _ = run (new_session ()) [ "moves e7" ] in
  check "the other side's piece is not selected" (Session.selected s = None);
  check "and the player is told whose turn it is"
    (said ~sub:"it is White's turn" messages);
  let s, messages, _ = run (new_session ()) [ "moves e4" ] in
  check "an empty square is not selected" (Session.selected s = None);
  check "and is reported" (said ~sub:"There is no piece on e4." messages);
  let _, messages, _ = run (new_session ()) [ "moves d1" ] in
  check "a piece with no moves says so"
    (said ~sub:"White queen on d1 has no legal moves." messages);
  let _, messages, _ = run (new_session ()) [ "moves" ] in
  check "moves lists every piece that can move, a line each"
    (said ~sub:"Legal moves for White:
  b1: a3 c3
  g1: f3 h3
  a2: a3 a4"
       messages);
  let _, messages, _ = run (new_session ()) (fools_mate @ [ "moves" ]) in
  check "no moves to list once the game is over"
    (said ~sub:"The game is over" messages)

(* Black to move, and Black's queen can take White's undefended queen. *)
let free_queen =
  Game.of_position (position_of_fen "3qk3/8/8/8/3Q4/8/8/4K3 b - - 0 1")

let test_session_level () =
  check "hard is the default"
    (Session.level (new_session ()) = Command.Hard);
  let s, messages, _ = run (new_session ()) [ "level easy" ] in
  check "level sets it" (Session.level s = Command.Easy);
  check "and says what it means" (said ~sub:"any legal move" messages);
  let s, _, _ = run s [ "e2e4"; "new" ] in
  check "new keeps the level" (Session.level s = Command.Easy);
  check "create takes a level"
    (Session.level
       (fst (Session.create ~level:Command.Medium (Game.create ())))
    = Command.Medium);
  (* The level changes what the computer plays. Turning it on with Black to
     move makes it move at once. *)
  let first_move level seed =
    let s, _ =
      Session.create ~bot:Color.Black ~level
        ~rng:(Random.State.make [| seed |])
        free_queen
    in
    played s
  in
  check "medium always takes the free queen"
    (List.for_all
       (fun seed -> first_move Command.Medium seed = "d8d4")
       (List.init 10 Fun.id));
  check "easy plays any legal move, so not always the capture"
    (List.exists
       (fun seed -> first_move Command.Easy seed <> "d8d4")
       (List.init 10 Fun.id))

(* The computer playing both sides, one move at a time, as the browser
   does when watching. *)
let test_session_computer_move () =
  let s, reply = Session.computer_move (new_session ()) in
  check_int "computer_move plays one move" ~expected:1
    ~actual:(Game.ply (Session.game s));
  check "for White, and says so" (said ~sub:"White plays " reply.messages);
  check "no action" (reply.actions = []);
  let s, reply = Session.computer_move s in
  check_int "then one for Black" ~expected:2
    ~actual:(Game.ply (Session.game s));
  check "and says so" (said ~sub:"Black plays " reply.messages);
  check "with the computer off, it stays off" (Session.bot s = None);
  (* Each call plays exactly one legal move, until the game ends. *)
  let rec plays_legally s n =
    let before = Session.game s in
    n = 0
    || Status.is_over (Engine.status before)
    ||
    let s, _ = Session.computer_move s in
    match List.rev (Game.moves (Session.game s)) with
    | last :: earlier ->
        List.length earlier = Game.ply before
        && List.exists (Move.equal last) (Engine.legal_moves before)
        && plays_legally s (n - 1)
    | [] -> false
  in
  check "forty moves in a row are all legal"
    (plays_legally (new_session ()) 40);
  (* Like every command, it uses a copy of the random state. *)
  let s = new_session ~seed:4 () in
  check_string "the same session gives the same move twice"
    ~expected:(played (fst (Session.computer_move s)))
    ~actual:(played (fst (Session.computer_move s)));
  (* It plays at the session's level. *)
  let first_move level seed =
    let s, _ =
      Session.create ~level ~rng:(Random.State.make [| seed |]) free_queen
    in
    played (fst (Session.computer_move s))
  in
  check "at medium it takes the free queen"
    (List.for_all
       (fun seed -> first_move Command.Medium seed = "d8d4")
       (List.init 10 Fun.id));
  check "at easy not always"
    (List.exists
       (fun seed -> first_move Command.Easy seed <> "d8d4")
       (List.init 10 Fun.id));
  (* If the computer also plays the side that is then to move, it replies,
     as after any command. *)
  let s, _ = Session.computer_move (new_session ~bot:Color.Black ()) in
  check_int "with the computer playing Black, Black replies" ~expected:2
    ~actual:(Game.ply (Session.game s));
  let s, _, _ = run (new_session ()) [ "moves g1" ] in
  let s, _ = Session.computer_move s in
  check "the selection is cleared" (Session.selected s = None);
  let over, _, _ = run (new_session ()) fools_mate in
  let s, reply = Session.computer_move over in
  check "nothing is played once the game is over"
    (Session.game s == Session.game over);
  check "and the player is told so"
    (said ~sub:"The game is over" reply.messages)

let test_session_settings () =
  let s = new_session () in
  check "the board starts from White's side"
    (Session.perspective s = Color.White);
  let s, _, _ = run s [ "flip" ] in
  check "flip turns it" (Session.perspective s = Color.Black);
  check "a new session is fancy by default"
    (Session.style (fst (Session.create (Game.create ()))) = Render.Fancy);
  let s, _, _ = run s [ "style" ] in
  check "style switches plain to fancy" (Session.style s = Render.Fancy);
  let s, _, _ = run s [ "style" ] in
  check "and back" (Session.style s = Render.Plain);
  (* new keeps the settings. *)
  let s, _, _ =
    run (new_session ~bot:Color.Black ()) [ "flip"; "e2e4"; "new" ]
  in
  check_int "new starts again" ~expected:0 ~actual:(Game.ply (Session.game s));
  check "and keeps the computer" (Session.bot s = Some Color.Black);
  check "and the perspective" (Session.perspective s = Color.Black)

let test_session_actions () =
  let s, _, _ = run (new_session ()) [ "e2e4" ] in
  let after, _, actions = run s [ "save my game.chess" ] in
  check "save asks for the game to be written"
    (actions = [ Session.Save ("my game.chess", Session.game s) ]);
  check "and changes nothing" (Session.game after == Session.game s);
  let _, _, actions = run s [ "load old.chess" ] in
  check "load asks for a file to be read"
    (actions = [ Session.Load "old.chess" ]);
  let _, _, actions = run s [ "quit" ] in
  check "quit asks to stop" (actions = [ Session.Quit ]);
  let _, messages, _ = run (new_session ()) [ "fen" ] in
  check "fen shows the position" (messages = [ Fen.initial ]);
  (match run (new_session ()) [ "help" ] with
  | _, [ help ], _ ->
      check "help lists the commands"
        (contains ~sub:"moves [square]" help && contains ~sub:"quit" help);
      check "help has no trailing newline, as no message does"
        (not (String.ends_with ~suffix:"\n" help))
  | _, messages, _ ->
      fail "help is one message"
        (Printf.sprintf "got %d messages" (List.length messages)));
  (* Finishing a load: the game is replaced and the computer may move. *)
  let loaded =
    Game.apply_unchecked (Game.create ()) (Move.make (sq "e2") (sq "e4"))
  in
  let s, _ = Session.load (new_session ~bot:Color.Black ()) loaded in
  check_int "after a load the computer moves if it is its turn" ~expected:2
    ~actual:(Game.ply (Session.game s))

(* ------------------------------------------------------------------ *)
(* Click                                                               *)
(* ------------------------------------------------------------------ *)

(* [describe_click o] is a click's outcome as one line of text. *)
let describe_click = function
  | Click.Do c -> "Do " ^ Command.to_string c
  | Click.Choose_promotion (from, to_) ->
      "Choose_promotion " ^ Square.to_string from ^ Square.to_string to_
  | Click.Deselect -> "Deselect"

let check_click name s square ~expected =
  check_string name ~expected
    ~actual:(describe_click (Click.on_square s (sq square)))

(* [click s square] carries out a click the way the page does. *)
let click s square =
  match Click.on_square s (sq square) with
  | Click.Do command -> fst (Session.step s command)
  | Click.Deselect -> Session.clear_selection s
  | Click.Choose_promotion _ -> s

let test_click () =
  let start = new_session () in
  check_click "with nothing selected, a click selects" start "e2"
    ~expected:"Do moves e2";
  check_click "even an empty square, so Session can explain" start "e4"
    ~expected:"Do moves e4";
  let e2 = click start "e2" in
  check "the click selected e2" (Session.selected e2 = Some (sq "e2"));
  check_click "a target of the selection is a move" e2 "e4"
    ~expected:"Do e2e4";
  check_click "the selected square again deselects" e2 "e2"
    ~expected:"Deselect";
  check_click "another of one's own pieces switches the selection" e2 "g1"
    ~expected:"Do moves g1";
  check_click "a square that is not a target selects instead" e2 "e5"
    ~expected:"Do moves e5";
  (* Carried out, as the page does. *)
  let moved = click e2 "e4" in
  check_string "clicking e2 then e4 plays the move" ~expected:"e2e4"
    ~actual:(played moved);
  check "and leaves nothing selected" (Session.selected moved = None);
  check "deselecting clears the selection"
    (Session.selected (click e2 "e2") = None);
  check "clear_selection keeps the game"
    (Session.game (Session.clear_selection e2) == Session.game e2);
  (* Promotion: four legal moves from a7 to a8, one per piece. *)
  let a7 =
    click (new_session ~game:(Game.of_position promotion_position) ()) "a7"
  in
  check_click "a promotion asks which piece" a7 "a8"
    ~expected:"Choose_promotion a7a8";
  (* A pinned piece is selected but has no targets. *)
  let pinned =
    click (new_session ~game:(Game.of_position pinned_position) ()) "e2"
  in
  check_click "a pinned piece has no targets to click" pinned "c3"
    ~expected:"Do moves c3";
  (* After the game ends nothing can be selected, so Session explains. *)
  let mated, _, _ = run start fools_mate in
  check_click "after checkmate a click asks Session" mated "e2"
    ~expected:"Do moves e2";
  check "which says the game is over"
    (said ~sub:"The game is over"
       (snd (Session.step mated (Command.Moves (Some (sq "e2"))))).messages)

(* ------------------------------------------------------------------ *)
(* View                                                                *)
(* ------------------------------------------------------------------ *)

let has s highlight square = List.mem (sq square, highlight) (View.highlights s)

let test_view () =
  let start = new_session () in
  check "nothing is highlighted at the start" (View.highlights start = []);
  check_string "the status line at the start" ~expected:"Move 1. White to move."
    ~actual:(View.status_line start);
  check_string "a plain screen is the board and the status line"
    ~expected:(Board.to_ascii Board.initial ^ "Move 1. White to move.
")
    ~actual:(View.render start);
  let s, _, _ = run start [ "e2e4" ] in
  check "the last move is highlighted"
    (has s Render.Last_move "e2" && has s Render.Last_move "e4");
  check_string "and named on the status line"
    ~expected:"Move 1. Black to move. Last move: e2e4."
    ~actual:(View.status_line s);
  let s, _, _ = run start [ "moves g1" ] in
  check "the selected square and its targets are highlighted"
    (has s Render.Selected "g1" && has s Render.Target "f3"
    && has s Render.Target "h3");
  let mated, _, _ = run start fools_mate in
  check "a mated king is highlighted" (has mated Render.Check "e1");
  check_string "checkmate names the winner" ~expected:"Checkmate: Black wins."
    ~actual:(View.status_line mated);
  let checked = new_session ~game:(Game.of_position check_position) () in
  check "a king in check is highlighted" (has checked Render.Check "e1");
  check_string "check is on the status line"
    ~expected:"Move 1. White to move, in check."
    ~actual:(View.status_line checked);
  let stalemate =
    new_session
      ~game:
        (Game.of_position
           (position_of_fen "7k/5Q2/6K1/8/8/8/8/8 b - - 0 1"))
      ()
  in
  check_string "a draw gives its reason" ~expected:"Draw by stalemate."
    ~actual:(View.status_line stalemate);
  (* The computer's first move depends on the seed, so the expected line is
     built from the move it actually played. *)
  let computer_white = new_session ~bot:Color.White () in
  check_string "the computer's side is on the status line"
    ~expected:
      ("Move 1. Black to move. Last move: " ^ played computer_white
     ^ ". (The computer plays White.)")
    ~actual:(View.status_line computer_white)

(* Layout of the square board, read with the colors stripped. Expected
   positions come from render.mli: [size] lines and [2 * size + 1] columns
   per square, the rank number top-left in the left-hand column, the file
   letter bottom-right in the bottom row. *)
let test_render_square_board () =
  (* A line as a list of characters, counting a multi-byte one as one. *)
  let chars line =
    let rec go i acc =
      if i >= String.length line then List.rev acc
      else
        let n = Uchar.utf_decode_length (String.get_utf_8_uchar line i) in
        go (i + n) (String.sub line i n :: acc)
    in
    go 0 []
  in
  let board ?(perspective = Color.White) ?(b = Board.initial) size =
    lines (strip_ansi (Render.square_board ~size ~perspective b))
    |> List.map chars
  in
  let at rows line col = List.nth (List.nth rows line) col in

  (* size 3: glyphs *)
  let w3 = board 3 in
  check_int "size 3 is 24 lines" ~expected:24 ~actual:(List.length w3);
  check "every line of size 3 is 56 columns"
    (List.for_all (fun l -> List.length l = 56) w3);
  check_string "rank 8 is in a8's top line, one column in" ~expected:"8"
    ~actual:(at w3 0 1);
  check_string "not in the very corner" ~expected:" " ~actual:(at w3 0 0);
  check_string "only the top line of a square has the rank" ~expected:" "
    ~actual:(at w3 1 1);
  check_string "at size 3 the a8 rook is a glyph in the middle"
    ~expected:"\u{2656}" ~actual:(at w3 1 3);
  check_string "file a is in a1's bottom line, one column from the right"
    ~expected:"a" ~actual:(at w3 23 5);
  check_string "not in the very corner" ~expected:" " ~actual:(at w3 23 6);
  check_string "file h is one column from the board's edge" ~expected:"h"
    ~actual:(at w3 23 54);
  check_string "no file letter above the bottom row" ~expected:" "
    ~actual:(at w3 20 5);

  (* size 5, from Black's side *)
  let b5 = board ~perspective:Color.Black 5 in
  check_int "size 5 is 40 lines" ~expected:40 ~actual:(List.length b5);
  check "every line of size 5 is 88 columns"
    (List.for_all (fun l -> List.length l = 88) b5);
  check_string "from Black's side rank 1 is at the top, one column in"
    ~expected:"1" ~actual:(at b5 0 1);
  check_string "and file a is bottom-right, one column in" ~expected:"a"
    ~actual:(at b5 39 86);
  check "the coordinates are bold"
    (contains ~sub:"\027[1m1\027[22m"
       (Render.square_board ~size:5 ~perspective:Color.Black Board.initial));
  check_string "the h1 rook is a glyph in the middle of its square"
    ~expected:"\u{2656}" ~actual:(at b5 2 5);
  let bare =
    lines
      (strip_ansi
         (Render.square_board ~size:5 ~glyphs:false Board.initial))
    |> List.map chars
  in
  check "without glyphs the squares are empty, coordinates too, for \
         pictures to be drawn over them"
    (at bare 2 5 = " " && at bare 0 1 = " " && at bare 0 0 = " ");

  (* sizes are clamped *)
  check_int "a size below the minimum is drawn at the minimum" ~expected:24
    ~actual:(List.length (board 1));
  check_int "a size above the maximum is drawn at the maximum" ~expected:96
    ~actual:(List.length (board 20))

(* Expected sentences are worked out by hand from each position. *)
let test_view_describe_move () =
  let says name fen text ~expected =
    check_string ("describe: " ^ name) ~expected
      ~actual:
        (View.describe_move (position_of_fen fen)
           (Option.get (Move.of_string text)))
  in
  let start = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1" in
  says "a quiet move" start "g1f3"
    ~expected:"Nf3: the knight moves from g1 to f3.";
  says "a capture"
    "rnbqkbnr/ppp1pppp/8/3p4/4P3/8/PPPP1PPP/RNBQKBNR w KQkq d6 0 2" "e4d5"
    ~expected:"exd5: the pawn on e4 takes the pawn on d5.";
  says "a capture with check"
    "rnbqkbnr/pppp1ppp/8/4p3/2B1P3/8/PPPP1PPP/RNBQK1NR w KQkq - 0 3" "c4f7"
    ~expected:"Bxf7+: the bishop on c4 takes the pawn on f7, check.";
  says "en passant names the pawn beside it, not the empty square"
    "4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1" "e5d6"
    ~expected:"exd6: the pawn on e5 takes the pawn on d5 en passant.";
  let castles = "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1" in
  says "castling short" castles "e1g1" ~expected:"O-O: castles kingside.";
  says "castling long" castles "e1c1" ~expected:"O-O-O: castles queenside.";
  says "a promotion" "4k3/P7/8/8/8/8/8/4K3 w - - 0 1" "a7a8q"
    ~expected:
      "a8=Q+: the pawn moves from a7 to a8 and becomes a queen, check.";
  says "a promotion that captures" "1r2k3/P7/8/8/8/8/8/4K3 w - - 0 1" "a7b8q"
    ~expected:
      "axb8=Q+: the pawn on a7 takes the rook on b8 and becomes a queen, \
       check.";
  says "checkmate"
    "rnbqkbnr/pppp1ppp/8/4p3/6P1/5P2/PPPPP2P/RNBQKBNR b KQkq g3 0 2" "d8h4"
    ~expected:"Qh4#: the queen moves from d8 to h4, checkmate."

let test_view_move_list () =
  let played lines =
    let s, _, _ = run (new_session ()) lines in
    s
  in
  let joined lines = String.concat " | " lines in
  check_string "no moves, no lines" ~expected:""
    ~actual:(joined (View.move_list (new_session ())));
  check_string "White's move alone, then a full row"
    ~expected:"  1. e4       e5 |   2. Nf3"
    ~actual:(joined (View.move_list (played [ "e2e4"; "e7e5"; "g1f3" ])));
  let s, _, _ = run (played [ "e2e4"; "e7e5"; "g1f3" ]) [ "undo" ] in
  check_string "undo takes the move off the list" ~expected:"  1. e4       e5"
    ~actual:(joined (View.move_list s));
  (* A game loaded at move 5 with Black to move. *)
  let black_first =
    Game.of_position
      (position_of_fen
         "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 5")
  in
  let s, _, _ =
    run (new_session ~game:black_first ()) [ "e7e5"; "g1f3"; "b8c6" ]
  in
  check_string "a game starting with Black is numbered from its move"
    ~expected:"  5. ...      e5 |   6. Nf3      Nc6"
    ~actual:(joined (View.move_list s));
  (* knights out and back: eight moves, four rows *)
  let shuffle = [ "g1f3"; "g8f6"; "f3g1"; "f6g8" ] in
  let long = played (shuffle @ shuffle) in
  check_int "without max_rows every row is listed" ~expected:4
    ~actual:(List.length (View.move_list long));
  check_string "a full list keeps its height and ends with the latest moves"
    ~expected:"  ... |   4. Ng1      Ng8"
    ~actual:(joined (View.move_list ~max_rows:2 long));
  check_int "it is never taller than max_rows" ~expected:3
    ~actual:(List.length (View.move_list ~max_rows:3 long));
  check_int "a list that fits is left whole" ~expected:4
    ~actual:(List.length (View.move_list ~max_rows:4 long))

(* Pieces drawn with block characters on the square board. The pictures
   here are made up, so the expected colors can be worked out by hand: the
   square board's own colors are 180 (light) and 137 (dark), white is 231
   and black 16. *)
let test_render_square_pictures () =
  let one_square sq_name =
    (* A board with only a white rook, on [sq_name]. *)
    Board.set Board.empty
      (Option.get (Square.of_string sq_name))
      (Some { Piece.color = White; kind = Rook })
  in
  let solid_white : Render.picture =
   fun _ ~width ~height -> Array.make_matrix height width (1., 1.)
  in
  (* Covered black on even rows of dots, empty on odd ones. The picture
     starts one dot below the square's top, so every cell holds an odd row
     above an even one: the square's color over black. *)
  let stripes : Render.picture =
   fun _ ~width ~height ->
    Array.init height (fun row ->
        Array.make width (if row mod 2 = 0 then (1., 0.) else (0., 0.)))
  in
  let asked = ref [] in
  let recording : Render.picture =
   fun _ ~width ~height ->
    asked := (width, height) :: !asked;
    Array.make_matrix height width (0., 0.)
  in
  let a1 = one_square "a1" in
  let drawn = Render.square_board ~size:3 ~pictures:solid_white a1 in
  check "a solid white picture paints white cells"
    (contains ~sub:"\027[48;5;231m " drawn);
  check "pictures replace the glyph"
    (not (contains ~sub:"\u{2656}" drawn));
  check "the coordinates are still printed"
    (contains ~sub:"\027[1m1\027[22m" drawn
    && contains ~sub:"\027[1ma\027[22m" drawn);
  let striped = Render.square_board ~size:3 ~pictures:stripes a1 in
  check "two dots in one cell: the dark square above, black below"
    (contains ~sub:"\027[48;5;16m\027[38;5;137m\u{2580}" striped);
  ignore (Render.square_board ~size:5 ~pictures:recording a1);
  check "a size 5 square asks for a picture 9 dots on each side"
    (!asked = [ (9, 9) ]);
  asked := [];
  ignore (Render.square_board ~size:5 ~pictures:recording Board.empty);
  check "an empty board asks for no pictures" (!asked = []);
  ignore
    (Render.square_board ~size:5 ~glyphs:false ~pictures:recording a1);
  check "without glyphs, pictures are ignored too" (!asked = [])

(* The pieces' dots, scaled to a square. *)
let test_piece_dots () =
  let open ChessOCaml_images in
  let pawn color = { Piece.color; kind = Pawn } in
  let dots = Piece_dots.picture (pawn White) ~width:9 ~height:9 in
  check_int "as many rows as asked" ~expected:9 ~actual:(Array.length dots);
  check "and as many dots in each"
    (Array.for_all (fun row -> Array.length row = 9) dots);
  let coverage (c, _) = c and lightness (_, l) = l in
  check "a pawn leaves the top corners empty"
    (coverage dots.(0).(0) = 0. && coverage dots.(0).(8) = 0.);
  check "and covers the middle of its base" (coverage dots.(8).(4) > 0.5);
  check "a white pawn is light inside" (lightness dots.(6).(4) > 0.5);
  let black = Piece_dots.picture (pawn Black) ~width:9 ~height:9 in
  check "a black pawn is dark inside" (lightness black.(6).(4) < 0.5);
  check "every dot is between 0 and 1"
    (Array.for_all
       (Array.for_all (fun (c, l) -> c >= 0. && c <= 1. && l >= 0. && l <= 1.))
       dots)

(* Pictures of the pieces, drawn over the square board. *)
let test_piece_images () =
  let open ChessOCaml_images in
  let images = Piece_images.draw ~size:5 Board.initial in
  let count sub s =
    let n = String.length sub in
    let rec go i acc =
      match String.index_from_opt s i sub.[0] with
      | None -> acc
      | Some j ->
          if j + n <= String.length s && String.sub s j n = sub then
            go (j + 1) (acc + 1)
          else go (j + 1) acc
    in
    go 0 0
  in
  check_int "a picture per square, and one per coordinate" ~expected:(64 + 16)
    ~actual:(count "\027]1337;File=" images);
  let blank = "QVR42mNgYAAAAAMAASsJTYQAAAAASUVORK5CYII=" in
  check_int "of which 32 are blank, for the empty squares" ~expected:32
    ~actual:(count blank images);
  check "the a8 rook's picture starts one column into its square"
    (contains ~sub:"\027[1;2H\027]1337;File=" images);
  check "a piece is as tall as its square, leaving its outer columns free"
    (contains ~sub:"width=9;height=5" images);
  let coordinate c =
    "width=1;height=1;preserveAspectRatio=0:"
    ^ ChessOCaml_images.Coordinate_art.png_base64 c
  in
  check "rank 8 is a one-cell picture in a8's top-left cell"
    (contains ~sub:"\027[1;1H\027]1337;File=inline=1;size=" images
    && contains ~sub:(coordinate '8') images);
  check "file h is in h1's bottom-right cell"
    (contains ~sub:"\027[40;88H\027]1337;File=" images
    && contains ~sub:(coordinate 'h') images);
  check "the a1 rook from Black's side is at the top-right"
    (contains ~sub:"\027[1;79H"
       (Piece_images.draw ~size:5 ~perspective:Color.Black Board.initial));
  check_int "an empty board gets only blank pictures, which clear old ones"
    ~expected:64
    ~actual:(count blank (Piece_images.draw Board.empty))

(* ------------------------------------------------------------------ *)
(* Runner                                                              *)
(* ------------------------------------------------------------------ *)

let suite =
  "interface"
  >::: [
         "render: plain" >:: (fun _ -> test_render_plain ());
         "render: fancy" >:: (fun _ -> test_render_fancy ());
         "render: highlights" >:: (fun _ -> test_render_highlights ());
         "render: svg" >:: (fun _ -> test_render_svg ());
         "notation: long algebraic" >:: (fun _ -> test_notation_long_algebraic ());
         "notation: error messages" >:: (fun _ -> test_notation_errors ());
         "notation: standard algebraic" >:: (fun _ -> test_notation_san ());
         "command: parsing" >:: (fun _ -> test_command_parse ());
         "command: errors" >:: (fun _ -> test_command_errors ());
         "command: help and printing" >:: (fun _ -> test_command_help ());
         "session: moves" >:: (fun _ -> test_session_moves ());
         "session: undo" >:: (fun _ -> test_session_undo ());
         "session: the computer" >:: (fun _ -> test_session_bot ());
         "session: listing moves" >:: (fun _ -> test_session_moves_list ());
         "session: level" >:: (fun _ -> test_session_level ());
         "session: computer move" >:: (fun _ -> test_session_computer_move ());
         "session: settings" >:: (fun _ -> test_session_settings ());
         "session: actions" >:: (fun _ -> test_session_actions ());
         "view" >:: (fun _ -> test_view ());
         "view: move list" >:: (fun _ -> test_view_move_list ());
         "view: describing a move" >:: (fun _ -> test_view_describe_move ());
         "render: square board" >:: (fun _ -> test_render_square_board ());
         "images: pieces" >:: (fun _ -> test_piece_images ());
         "render: square board pictures"
         >:: (fun _ -> test_render_square_pictures ());
         "images: piece dots" >:: (fun _ -> test_piece_dots ());
         "click" >:: (fun _ -> test_click ());
       ]

let () = run_test_tt_main suite
