# chessOCaml — install and run

Play chess in your terminal, or in a browser. About five minutes to set up on
macOS or Linux, plus ten the first time on Windows.

Run every command below from this directory.

## Before you start

**macOS and Linux** — you need opam.

```
brew install opam          # macOS
sudo apt install opam      # Debian/Ubuntu
opam init --bare           # once, if you have never used opam on this machine
```

`--bare` sets up opam without building a default switch, which the next section
does anyway.

**Windows** — everything runs inside WSL, not PowerShell and not Git Bash.
From an **administrator** PowerShell, once:

```
wsl --install -d Ubuntu
```

Reboot if it asks, then open the Ubuntu shell. If you don't already have opam
and a C toolchain there:

```
sudo apt update
sudo apt install -y opam build-essential m4 unzip
opam init --bare
```

Clone into your WSL home (`~/`), not `/mnt/c/...`. Builds on the Windows
filesystem are several times slower and opam's sandbox can fail there.

Everything from here is the same on all three systems.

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
| macOS, Linux, or Windows via WSL | native Windows is not supported |
| OCaml 5.3.0 | what we tested; 4.14 and later may work, unverified |
| Dune 3.24 or later | |
| opam 2.1 or later | [install guide](https://opam.ocaml.org/doc/Install.html) |

`--with-test` matters: it installs `ounit2`, `qcheck-core` and `qcheck-ounit`.
Without it `dune build` works but `dune test` doesn't.

## Which terminal to play in

| | |
|---|---|
| macOS | Terminal, iTerm2 or WezTerm — all fine |
| Linux | any terminal |
| Windows | **Windows Terminal** or the WSL shell |

Not Git Bash. Its pty isn't a Windows console, so the program sees no terminal,
skips the board that redraws in place, and scrolls a fresh board after every
move instead.

iTerm2, WezTerm, and VS Code's terminal with `terminal.integrated.enableImages`
turned on draw the pieces as pictures rather than text. `--no-images` forces
text everywhere; `--images` forces pictures.

On Windows Terminal the pawns come out the wrong color. The pawn is the one
chess character Unicode also defines as an emoji, so the terminal draws it from
its emoji font, which ignores the text color and makes both sides look alike.
`--plain` avoids it.

## What the tests should print

```
Ran: 1 tests in: 0.11 seconds.
OK
Ran: 24 tests in: 0.17 seconds.
OK
Ran: 28 tests in: 0.61 seconds.
OK
Ran: 8 tests in: 1.33 seconds.
OK
```

Those are the save-format, interface, engine and property-based suites; dune
may run them in parallel, so the blocks can come in any order. An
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

Options go after `--`, as above. A few worth trying (`--help` lists them all):

```
--bot black --seed 1    play the computer, same game every run
--watch --level easy    watch it play itself
--load mygame.chess     resume a saved game
--no-images             draw pieces as text, not pictures
```

Type `save mygame.chess` to save. A save file is two lines — the starting
position, then the moves — so `undo` still works after loading one.

`--seed` fixes the computer's moves for a given OCaml version. OCaml 5 replaced
the random number generator, so the same seed plays differently on 4.x than on
5.x.

## In a browser (optional)

```
opam install js_of_ocaml js_of_ocaml-ppx
dune build --profile web --build-dir _build_web @web/web
```

Then open the page:

```
open _build_web/default/web/index.html                           # macOS
xdg-open _build_web/default/web/index.html                       # Linux
explorer.exe "$(wslpath -w _build_web/default/web/index.html)"   # Windows (WSL)
```

Click a piece to see its moves, then click a highlighted square. The buttons and
the text box do what the terminal commands do. The White and Black menus choose
who plays each side: Manual (you click the moves) or the computer at Easy,
Medium or Hard. Set both to a computer level to watch it play itself.

The page is built only in the `web` profile, so a plain `dune build` never needs
these packages.

## Coverage (optional)

```
opam install bisect_ppx
rm -rf _coverage && mkdir _coverage
BISECT_FILE=$PWD/_coverage/bisect dune test --force --instrument-with bisect_ppx
bisect-ppx-report summary --coverage-path _coverage --per-file
```

`BISECT_FILE` is required: the tests run inside `_build`, where the report
wouldn't find the data. Clearing `_coverage` first is required too — leftover
data files from earlier runs are counted and the percentage comes out wrong.

## If something goes wrong

| | |
|---|---|
| `dune: command not found` | the switch isn't active — `eval $(opam env)` |
| `opam switch create` says opam isn't initialised | run `opam init --bare` once |
| `Library "ounit2" not found` | installed without `--with-test`; run it again |
| `Library "js_of_ocaml" not found` | browser page only — install the two packages above |
| blank browser page | built with a plain `dune build`; use the `--profile web` command |
| pieces show as boxes | your terminal lacks the chess glyphs — use `--plain` |
| pawns the wrong color on Windows | emoji-font fallback for the pawn — use `--plain` |
| board scrolls instead of redrawing | you're in Git Bash — use Windows Terminal or the WSL shell |
| `opam init` fails on sandboxing in WSL | `opam init --bare --disable-sandboxing` |
| very slow builds on Windows | the clone is under `/mnt/c/` — move it to your WSL home |

## Verified by

Followed from scratch by someone other than the author, on each supported
system.

Shehroze Kiani · macOS · OCaml 5.3.0 · 12/07/2026 · fresh clone and fresh opam
switch; build, tests and a game all worked as written above.

Xavier Blake-Forbes · Windows 10 + WSL (Ubuntu) · OCaml 5.3.0 · 12/07/2026 ·
fresh clone; build, tests and a game all worked as written above.
