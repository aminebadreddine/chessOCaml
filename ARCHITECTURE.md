# Architecture

How this project is put together, and where your code goes. Read it once
before you write anything.

## Start here

1. **Dependencies point downward only.** Use anything below you on the map.
   Never reach up.
2. **The `.mli` is the contract.** It is what your teammates read. Write it
   first.
3. **Nothing in `lib` prints or exits.** Library code returns values. Only
   `bin/main.ml` touches the terminal, and only `web/main.ml` the web page.

## The map

```
  bin/main.ml          reads stdin, prints, sets the exit code
  images/              pictures of the pieces for the terminal (own library, GPL art)
  web/main.ml          the same game in a web page (js_of_ocaml)
  ─────────────────────────────────────────────────────────── the shell
  Click                a click on a square  ->  a command  (browser)
  View                 what a session should look like on screen
  Session              one game being played: the game, the settings
  ─────────────────────────────────────────────────────────── playing
  Command              what a typed line asks for      ("undo", "save x")
  Notation             text  ->  a move                ("e2e4")
  Render               a board  ->  text to display
  Pixel_art            a piece  ->  a drawing in dots, for Render
  Persist              a game  <->  a save file
  Bot                  a position  ->  the computer's move
  ─────────────────────────────────────────────────────────── talking
  Engine               the checked front door: play, undo, status
  ─────────────────────────────────────────────────────────── the rules
  Rules                legality, check, checkmate, stalemate, draws
  Movegen              how each piece moves; what attacks what
  ─────────────────────────────────────────────────────────── the engine
  Fen                  a position  <->  one line of text
  Game                 a position plus every position before it
  Position             board + turn + castling rights + en passant + clocks
  Board                which piece sits on which of the 64 squares
  ─────────────────────────────────────────────────────────── the state
  Move      Castling      Status
  Square    Piece         Color
  ─────────────────────────────────────────────────────────── plain values
```

If you need something from a layer above you, the thing you need probably
belongs lower down. Say so in the group chat rather than adding an upward
edge: a cycle in OCaml is a compile error, not a style complaint, and
untangling one late costs a day.

## Where does my code go?

| You want to... | Change |
|---|---|
| add a command the player can type | `Command`, then `Session` |
| change what the board looks like | `Render` |
| change how the pieces look in a terminal without pictures | `Pixel_art` |
| accept a new way of writing a move | `Notation` |
| change what the screen shows around the board | `View` |
| change what clicking the board does in the browser | `Click` |
| change the browser page itself: buttons, layout, storage | `web/` |
| change the pictures of the pieces in the terminal | `images/` |
| make the computer play better | `Bot` |
| change the save file format | `Persist` |
| fix a piece moving wrongly | `Movegen` |
| fix check, mate, stalemate or a draw | `Rules` |
| add a chess rule that changes the board | `Position` |
| add something a position must remember | `Position`, then `Fen` |

## The one tricky part

Chess has an awkward circularity: **a move is legal if, after you play it,
your own king is not under attack.** So whatever *plays* a move cannot also be
what *checks* it, or the two call each other forever.

We break the loop in three steps:

1. `Position.apply_unchecked` plays **any** move, legal or not. The name is a
   warning — it does no checking at all.
2. `Movegen` lists **pseudo-legal** moves: correct for how the piece moves,
   ignoring whether the king ends up in check.
3. `Rules` plays each pseudo-legal move and throws away the ones that leave
   its own king attacked. *This* is where "legal" first exists.

`Engine` then wraps that up as the safe front door. **Outside `lib`, call
`Engine`, never `Position`.**

Checking legality by playing every move is slower than tracking pinned pieces
directly. It is also obviously correct, which is the better trade here.

## Two decisions worth knowing

**A move does not know what it does.** `Move.t` is only `{ from; to_;
promotion }` — no capture flag, no castle flag. That is deliberate: a player
typing `e2e4`, the parser, and the bot can all build a move without looking at
the board. What the move actually *does* is worked out by
`Position.apply_unchecked` from the position it is played in. One move type for
everyone, instead of a variant only `Movegen` could construct.

**A game does not know whether it is over.** `Game` holds the position and the
history, but working out checkmate needs `Rules`, which sits above it. Ask
`Engine.status`.

## House rules

**Everything is immutable.** Every function returns a new value and leaves its
argument alone. `Board` uses an array inside and copies on every write. Do not
break that: if two "different" positions ever share one array, the game history
corrupts silently, and undo appears to work while being wrong.

**Undo is free.** The old value was never destroyed, so there is no un-move
logic. Do not write any.

**Every module in `lib` has an `.mli`.** No exceptions.

**Only `bin/main.ml` does I/O** — plus `Persist`, which reads and writes save
files. `Session` keeps to this by *returning* the things it cannot do itself
(save, load, quit) as actions, which `bin/main.ml` then carries out. That is
why a whole game can be tested without a terminal, and why the browser
version, `web/main.ml`, is only a second front end: it carries out the same
actions with the browser's local storage instead of files, and decides
nothing else itself.

**Changing an `.mli` someone else uses? Say so in the group chat immediately.**
That is the only coordination this design asks of you.

## Adding a chess rule

Look at the bottom of `position.ml`. En passant, promotion and castling are
five small helpers, and each one returns its input unchanged when the move
isn't the kind it cares about:

```ocaml
let promote board piece move =
  match move.Move.promotion with
  | None -> board                      (* not my business *)
  | Some kind -> ...                   (* mine: do the work *)
```

`apply_unchecked` calls them in order, so it reads as a list of steps rather
than a nest of conditionals. It never had to change as the rules were filled
in one by one.

Keep that shape. A new rule is a new helper plus one line in
`apply_unchecked` — not another branch inside it.

**Write the test first.** `test_chessOCaml.ml` for engine behaviour,
`test_properties.ml` if the rule is something that should hold for *every*
position.
