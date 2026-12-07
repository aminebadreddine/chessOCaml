# Installing and running chessOCaml

Play chess in the terminal, or in a web page. The terminal game is the main
program and needs nothing beyond OCaml and Dune; the browser page is optional
and needs two more packages.

## What you need

| | |
|---|---|
| Operating system | macOS or Linux. Not tested on Windows; WSL should work. |
| OCaml | 5.3.0, which is what we tested. Earlier versions from 4.14 may work but we have not checked. |
| Dune | 3.24 or later (`dune-project` declares `(lang dune 3.24)`). |
| opam | 2.1 or later. |

If you do not have opam, follow
<https://opam.ocaml.org/doc/Install.html>, then `opam init`.

## Install

From the directory this file is in:

```
opam switch create . ocaml-base-compiler.5.3.0
eval $(opam env)
opam install . --deps-only --with-test
```

The first command makes a switch for this project alone, so nothing else on
your machine changes. It takes a few minutes the first time, because it builds
the compiler.

`--with-test` is needed: it pulls in `ounit2`, `qcheck-core` and
`qcheck-ounit`, which the test suite uses. Without it `dune build` works but
`dune test` does not.

If you would rather use a switch you already have, skip the first command and
run `opam install . --deps-only --with-test` in it. We have only tested 5.3.0,
so a different version may need the switch above.

**`dune: command not found`** after installing means the switch is not active
in this shell. Run `eval $(opam env)` again. To avoid it in future, add that
line to your `~/.zshrc` or `~/.bashrc`.

## Build and test

```
dune build
dune test
```

`dune build` should print nothing. `dune test` should end with four `OK`
lines:

```
Ran: 23 tests in: 0.33 seconds.
OK
Ran: 1 tests in: 0.11 seconds.
OK
Ran: 26 tests in: 1.12 seconds.
OK
Ran: 8 tests in: 2.59 seconds.
OK
```

Those are the interface, save-format, engine and property-based suites. An
end-to-end test of the program itself also runs and prints nothing when it
passes. Dune caches results, so a second `dune test` prints nothing at all;
use `dune test --force` to see the output again.

## Run it

Run every command from the directory this file is in.

```
dune exec chessOCaml
```

It asks who plays White and who plays Black — you, or the computer at easy,
medium or hard — then draws the board and waits for a move. Type the square a
piece is on and the square it goes to, with no space:

```
e2e4
```

Add a letter to promote a pawn: `e7e8q` for a queen, `n`, `r` or `b` for the
others. Type `help` for the full list of commands, and `quit` to leave.

### A first game, start to finish

Passing an option skips the setup questions, so this is the quickest way to
see it work. `--plain` draws the board without color or Unicode, which is
easiest to compare against what is printed here.

```
$ dune exec chessOCaml -- --plain
Type a move such as e2e4, or help for the commands.

8 r n b q k b n r
7 p p p p p p p p
6 . . . . . . . .
5 . . . . . . . .
4 . . . . . . . .
3 . . . . . . . .
2 P P P P P P P P
1 R N B Q K B N R
  a b c d e f g h
Move 1. White to move.
> e2e4

8 r n b q k b n r
7 p p p p p p p p
6 . . . . . . . .
5 . . . . . . . .
4 . . . . P . . .
3 . . . . . . . .
2 P P P P . P P P
1 R N B Q K B N R
  a b c d e f g h
Move 1. Black to move. Last move: e2e4.
> quit
```

Play the computer instead, with its moves fixed so you get the same game
every time:

```
$ dune exec chessOCaml -- --plain --bot black --seed 1
...
Move 1. White to move. (The computer plays Black.)
> e2e4
Black plays d7d6.
```

`--seed` fixes the computer's moves for a given OCaml version. OCaml 5
replaced the random number generator, so the same seed gives a different
game on 4.x than on 5.x; the move above is what 5.3.0 plays.

Watch it play itself:

```
dune exec chessOCaml -- --watch --level easy
```

`dune exec chessOCaml -- --help` lists every option.

### Saving and loading

```
> save mygame.chess
Saved to mygame.chess.
> quit

$ dune exec chessOCaml -- --load mygame.chess
```

A save file is two lines of text: the position the game started from, then
the moves played. Because the moves are kept, `undo` still works after
loading.

## Play in the browser (optional)

Needs two packages the terminal game does not:

```
opam install js_of_ocaml js_of_ocaml-ppx
dune build --profile web --build-dir _build_web @web/web
open _build_web/default/web/index.html        # xdg-open on Linux
```

Click a piece to see its moves, then click a highlighted square. The buttons,
the dropdowns and the text box do what the terminal commands do. Choosing
"both sides" under "Computer plays" watches the computer play itself.

The page is built only in the `web` profile, so a plain `dune build` never
needs these packages. The separate build directory is needed because a normal
build removes outputs belonging to another profile.

## Coverage (optional)

```
opam install bisect_ppx
rm -rf _coverage && mkdir _coverage
BISECT_FILE=$PWD/_coverage/bisect dune test --force --instrument-with bisect_ppx
bisect-ppx-report summary --coverage-path _coverage --per-file
bisect-ppx-report html --coverage-path _coverage -o _coverage/html
```

`BISECT_FILE` is needed because the tests run inside `_build`, where the
report would not find the coverage files.

## If something goes wrong

| Symptom | Cause |
|---|---|
| `dune: command not found` | The switch is not active. `eval $(opam env)` |
| `Library "ounit2" not found` | Installed without `--with-test`. Re-run the install command. |
| `Library "js_of_ocaml" not found` | Only for the browser page. `opam install js_of_ocaml js_of_ocaml-ppx` |
| The browser page is blank | Built with a plain `dune build`. Use the `--profile web --build-dir _build_web` command above. |
| Pieces are boxes or question marks | Your terminal lacks the chess glyphs. Use `--plain`. |

## Verified by

These instructions were followed from scratch — new clone, new opam switch —
by someone other than their author:

- Name: Shehroze Kiani
- Operating system: macOS
- OCaml version: 5.3.0
- Date: 12/07/2026
- Result: Works successfully
