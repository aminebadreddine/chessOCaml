# chessOCaml — install and run

Play chess in your terminal, or in a browser. About five minutes to set up.

Run every command below from this directory.

## Quick start

```
opam switch create . ocaml-base-compiler.5.3.0   # a few minutes; builds the compiler
eval $(opam env)
opam install . --deps-only --with-test
dune build
dune test
dune exec chessOCaml
```

If `dune build` prints nothing and `dune test` ends with four `OK` lines,
you're set. If `dune` isn't found, run `eval $(opam env)` again.

Already have a switch you'd rather use? Skip the first line.

## What you need

| | |
|---|---|
| macOS or Linux | Windows untested; WSL should work |
| OCaml 5.3.0 | what we tested; 4.14 and later may work, unverified |
| Dune 3.24 or later | |
| opam 2.1 or later | [install guide](https://opam.ocaml.org/doc/Install.html) |

`--with-test` matters: it installs `ounit2`, `qcheck-core` and `qcheck-ounit`.
Without it `dune build` works but `dune test` doesn't.

## What the tests should print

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
end-to-end test of the program also runs and prints nothing when it passes.
Dune caches results, so a second `dune test` is silent — use `dune test --force`.

## Playing

`dune exec chessOCaml` asks who plays White and who plays Black — you, or the
computer at easy, medium or hard — then draws the board.

A move is the square a piece is on and the square it goes to, no space:

```
e2e4      move
e7e8q     promote to a queen (n, r, b for the others)
help      every command
quit      leave
```

Here's the start of a game. `--plain` drops color and Unicode, and skips the
setup questions:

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
```

A few options worth trying (`--help` lists them all):

```
--bot black --seed 1    play the computer, same game every run
--watch --level easy    watch it play itself
--load mygame.chess     resume a saved game
```

Type `save mygame.chess` to save. A save file is two lines — the starting
position, then the moves — so `undo` still works after loading one.

`--seed` fixes the computer's moves for a given OCaml version. OCaml 5
replaced the random number generator, so the same seed plays differently on
4.x than on 5.x.

## In a browser (optional)

```
opam install js_of_ocaml js_of_ocaml-ppx
dune build --profile web --build-dir _build_web @web/web
open _build_web/default/web/index.html        # xdg-open on Linux
```

Click a piece to see its moves, then click a highlighted square. The buttons
and the text box do what the terminal commands do. Under "Computer plays",
choosing "both sides" watches it play itself.

The page is built only in the `web` profile, so a plain `dune build` never
needs these packages.

## Coverage (optional)

```
opam install bisect_ppx
rm -rf _coverage && mkdir _coverage
BISECT_FILE=$PWD/_coverage/bisect dune test --force --instrument-with bisect_ppx
bisect-ppx-report summary --coverage-path _coverage --per-file
```

`BISECT_FILE` is required: the tests run inside `_build`, where the report
wouldn't find the data.

## If something goes wrong

| | |
|---|---|
| `dune: command not found` | the switch isn't active — `eval $(opam env)` |
| `Library "ounit2" not found` | installed without `--with-test`; run it again |
| `Library "js_of_ocaml" not found` | browser page only — install the two packages above |
| blank browser page | built with a plain `dune build`; use the `--profile web` command |
| pieces show as boxes | your terminal lacks the chess glyphs — use `--plain` |

## Verified by

Followed from scratch — new clone, new opam switch — by someone other than
the author.

Shehroze Kiani · macOS · OCaml 5.3.0 · 12/07/2026 · build, tests and a game
all worked as written above.
