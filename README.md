# chessOCaml

A chess engine in OCaml. CS 3110, Fall 2026.

Amine Badreddine (ab3234), Yedidia Alebachew (ya287), Shehroze Kiani (szk7), Xavier Blake-Forbes (xb62), Jahan Kulkarni (jk2959). Areas of responsibility are in [AUTHORS.md](AUTHORS.md).

```
dune build        # must stay clean on main
dune test         # runs the suite
dune exec chessOCaml   # play chess in the terminal
```

Read [ARCHITECTURE.md](ARCHITECTURE.md) before writing code. The short version:
dependencies point downward only, everything is immutable, every module has an
`.mli`, and code outside `lib` calls `Engine` rather than `Position`.

## How to play

`dune exec chessOCaml` first asks who plays White and who plays Black: you,
or the computer at one of its three levels. If both are the computer, you
watch the game. The moves so far are shown in standard notation
(`1. e4 e5`) under the board.

Terminals that can show pictures (iTerm2, WezTerm, VS Code with
`terminal.integrated.enableImages` on) draw a large board, sized to the
window, with pictures of the pieces. Other terminals, such as macOS
Terminal and Windows Terminal, draw a compact board of chess symbols: a
program cannot make a symbol bigger, so the squares are sized to fit it.
To make that board bigger, zoom the terminal (Ctrl and +, or Cmd and + on
a Mac); a tip under the board says so while there is room. On Windows
(Windows Terminal or WSL) the pawns are outline symbols, because Windows
Terminal draws the filled pawn as a colored emoji.

`--bot`, `--level` and `--watch` skip the questions, and so does input that
is not typed at a terminal, such as a file piped in.

Type a move as its two squares, such as `e2e4`, with
a letter for a promotion, such as `e7e8q`. Castling is the king's move
(`e1g1`).

| Command | Does |
|---|---|
| `moves`, `moves e2` | list the legal moves, or one piece's moves, highlighted on the board |
| `undo` | take back the last move (and the computer's reply) |
| `flip`, `style` | turn the board around; switch between plain and fancy drawing |
| `bot white`, `bot black`, `bot off` | let the computer play a side, or stop it |
| `level easy`, `level medium`, `level hard` | how well the computer plays: any legal move; the most material; material while keeping its pieces safe (the default) |
| `save [file]`, `load file` | save the game (to `game.chess` by default), or load one |
| `new`, `fen`, `help`, `quit` | new game; show the position in FEN; list the commands; leave |

Options go after `--`, as in `dune exec chessOCaml -- --bot black`:

| Option | Does |
|---|---|
| `--plain` | draw without color or Unicode, for terminals that lack them |
| `--black` | show the board from Black's side |
| `--bot white\|black` | let the computer play that side |
| `--level easy\|medium\|hard` | how well the computer plays (hard by default) |
| `--seed N` | make the computer play the same moves on every run |
| `--load FILE` | start from a saved game |
| `--watch` | watch the computer play both sides |
| `--white-bot S`, `--black-bot S` | with `--watch`, how the computer plays that side: `random`, `greedy` or `avoid` (the default) |
| `--delay SECONDS` | with `--watch`, the pause between moves (0.8 by default) |
| `--images`, `--no-images` | draw the pieces as pictures, or as symbols, whatever the terminal seems to support |

### Pictures of the pieces

In iTerm2 and WezTerm the pieces are drawn as pictures with no setup. VS Code's
terminal can show them too, once two settings are on (Cmd/Ctrl+Shift+P, then
"Preferences: Open User Settings (JSON)"):

```json
"terminal.integrated.enableImages": true,
"terminal.integrated.gpuAcceleration": "on",
```

Open a new terminal afterwards. The program reads these settings and draws
pictures when they are on; elsewhere, or with `--no-images`, the board is the
compact one, with the pieces as chess symbols. `--images` forces pictures,
for a terminal that can show them but is not recognised, such as WezTerm
running WSL.

## Play in the browser

The same game also runs in a web page, compiled to JavaScript with
[js_of_ocaml](https://ocsigen.org/js_of_ocaml/). It needs two more packages,
which the terminal game and the tests do not:

```
opam install js_of_ocaml js_of_ocaml-ppx
dune build --profile web --build-dir _build_web @web/web
open _build_web/default/web/index.html
```

Click a piece to see its moves, then click a highlighted square to move
there. The White and Black dropdowns choose who plays each side: Manual
(you click its moves) or the computer at Easy, Medium or Hard. With the
computer on both sides you watch it play itself, a move every 0.8 seconds,
each side at its own level; set either side to Manual to take over. The
buttons and the text box (which takes any move or command from the table
above) do what they do in the terminal. Saved games and the players are
kept in the browser's local storage, so reloading the page keeps them.

The page is only built in the `web` profile, so a plain `dune build` or
`dune test` never needs js_of_ocaml. It has its own build directory because
a normal `dune build` deletes outputs that only exist in another profile.

## What works now

The foundation is complete and tested: squares, pieces, moves, castling
rights, the board, positions, game history with undo and repetition counting,
and FEN both ways. `dune test` runs 232 foundation checks, 201 interface
checks, and an end-to-end test that plays the program, all green.

Every chess rule that is a property of a *single move* is implemented —
ordinary moves and captures, en passant, promotion, castling including the
rook's jump, castling rights lost by moving or by having a rook captured, the
en passant target, both clocks, and the move number. `Position.apply_unchecked`
plays any of them correctly.

Move generation, legality and the bot are in place too, so a full legal game
can be played through `Engine`: illegal moves are rejected, and check,
checkmate, stalemate and the draw rules are detected, and the game can be
played in the terminal or the browser, against a person or the computer, or
watched with the computer playing both sides.

## What is left, and whose it is

| Owner | Module | State |
|---|---|---|
| Yedidia | `Board`, `Position`, `Game`, `Fen` | **done** |
| Xavier | `Movegen` | **done** |
| Shehroze | `Rules` | **done** |
| Amine | `Notation`, `Render`, `Persist`, game loop | **done**: `Render` (terminal and SVG), `Persist`, the game loop (`Command`, `Session`, `View`, `bin/main.ml`), `Notation` (typing moves in long algebraic notation, showing them in standard algebraic notation), and the browser version (`Click`, `web/`) |
| Jah | `Bot`, tests | **done**: three strategies, with tests |

The drafted interfaces exist so that everything compiles and nobody is blocked.
**They are drafts.** The owner should change their own `.mli` as they learn
what the module actually needs, and announce the change in the group chat.

`Fen.to_position` is the thing to reach for when writing tests: it builds any
position from one line of text, so a test case is a FEN string rather than a
dozen calls to `Board.set`.

## Testing

```
dune test        # all four suites and the end-to-end test
opam install ounit2 qcheck-core qcheck-ounit    # once, if you do not have them
```

Tests are written with **OUnit2**, as in lecture and the assignments. Four
suites, run by `dune test`:

| Suite | Covers |
|---|---|
| `test_chessOCaml.ml` | the engine: board, position, game, FEN, move generation, rules, bot, perft |
| `test_interface.ml` | render (terminal and SVG), notation, command, session, view, click |
| `test_persist.ml` | saving and loading |
| `test_properties.ml` | **QCheck** properties over generated games |
| `play.t` | a cram test driving the real executable end to end |

### Property-based tests

The example-based suites check positions someone thought to write down. The
QCheck suite checks statements that must hold for *every* position, over
games it generates itself by playing random legal moves from the start. A
test input is a seed and a number of plies, so a failure is reproducible and
QCheck can shrink it to a shorter game. A counterexample prints as a save
file, so it can be replayed with `dune exec chessOCaml -- --load <file>`.

The properties:

- a position survives FEN and back
- undo after a move restores the previous position
- every move `Rules` offers is accepted by `Engine`
- no legal move leaves the mover's own king attacked
- a game survives saving and loading
- a move survives printing and reading back
- the halfmove clock resets on exactly a pawn move or a capture
- **a mirrored position has the same number of legal moves**

That last one is the one that earns its place. The others check that the
moves offered are *sound*; a move that is never generated breaks none of
them. Chess is symmetric under flipping the board top to bottom and swapping
colors, so a position and its mirror must have the same number of legal
moves — and any rule implemented for one color but not the other breaks it
at once. We verified it by deliberately reintroducing a bug into the finished
generator: delete the call that produces Black's en passant captures, and the
mirror property fails and shrinks to a 26-move counterexample. Perft catches
it too, but the hand-written castling and en passant tests do not, and neither
do the other seven properties.

Properties are checked at every position a generated game passed through,
not only the last one. Checking only the final position samples one position
per test, and situations as rare as an available en passant capture never
show up.

### Perft

Move generation is also checked against published perft counts — the number
of leaf nodes in the move tree at a given depth. This is one of the few
tests with an external ground truth rather than an expected value we wrote
ourselves, and a single wrong rule anywhere changes the total. The suite
checks the standard five positions, which exist to stress pins, castling
through attacked squares, en passant and promotion.

### Coverage

Coverage uses [bisect_ppx](https://github.com/aantron/bisect_ppx)
(`opam install bisect_ppx`). Instrumentation is only switched on by the flag,
so a plain `dune test` does not need it installed.

```
rm -rf _coverage && mkdir _coverage
BISECT_FILE=$PWD/_coverage/bisect dune test --force --instrument-with bisect_ppx
bisect-ppx-report html --coverage-path _coverage -o _coverage/html
bisect-ppx-report summary --coverage-path _coverage --per-file
open _coverage/html/index.html   # uncovered lines are red
```

`BISECT_FILE` is needed because the tests run inside `_build`, where the
report would not find the coverage files. A module no test links against does
not appear in the report at all, so a missing file means untested, not fully
covered.

## License

The code is under the MIT license. The pictures of the pieces that the
terminal draws (`images/piece_art.ml`, and `images/square_art.ml` made
from them) are not ours: they are Colin M.L.
Burnett's "cburnett" set, under the GNU GPL version 2 or later (see
[AUTHORS.md](AUTHORS.md)). They live in their own library,
`chessOCaml_images`, which only the terminal program uses; the `chessOCaml`
library and the browser version do not include them.
