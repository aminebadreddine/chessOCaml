Play chess at the terminal: the program as a player meets it. Every run uses
--plain, so the output has no color codes, and the computer is seeded, so it
plays the same moves every time.

Input is piped, so the player's lines do not appear, and each reply follows
the "> " prompt it answers. The prompt is removed with sed, because in this
file a line starting with "> " would be read as more input to the command.

A short game, with an illegal move.

  $ chessOCaml --plain <<EOF | sed 's/^> //'
  > e2e4
  > e7e5
  > e2e5
  > quit
  > EOF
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
  
  8 r n b q k b n r 
  7 p p p p . p p p 
  6 . . . . . . . . 
  5 . . . . p . . . 
  4 . . . . P . . . 
  3 . . . . . . . . 
  2 P P P P . P P P 
  1 R N B Q K B N R 
    a b c d e f g h
  Move 2. White to move. Last move: e7e5.
  "e2e5" is not a legal move here.
  
  8 r n b q k b n r 
  7 p p p p . p p p 
  6 . . . . . . . . 
  5 . . . . p . . . 
  4 . . . . P . . . 
  3 . . . . . . . . 
  2 P P P P . P P P 
  1 R N B Q K B N R 
    a b c d e f g h
  Move 2. White to move. Last move: e7e5.

Fool's mate. Once the game is over, a move is refused for that reason.

  $ chessOCaml --plain <<EOF | sed 's/^> //' | grep -E "Move|mate|over"
  > f2f3
  > e7e5
  > g2g4
  > d8h4
  > a2a3
  > EOF
  Move 1. White to move.
  Move 1. Black to move. Last move: f2f3.
  Move 2. White to move. Last move: e7e5.
  Move 2. Black to move. Last move: g2g4.
  Checkmate: Black wins.
  The game is over. Type undo to take back a move, or new to start again.
  Checkmate: Black wins.

The computer replies to each move. Which move it picks belongs to Bot (and
to the order Movegen generates moves in), not to the game loop, so its moves
are replaced with <move>: this checks that it replies, not what it plays.

  $ chessOCaml --plain --bot black --seed 0 <<EOF | sed 's/^> //' | grep -E "plays|Move" | sed -E 's/[a-h][1-8][a-h][1-8][qrbn]?/<move>/g'
  > e2e4
  > d2d4
  > EOF
  Move 1. White to move. (The computer plays Black.)
  Black plays <move>.
  Move 2. White to move. Last move: <move>. (The computer plays Black.)
  Black plays <move>.
  Move 3. White to move. Last move: <move>. (The computer plays Black.)

When the computer plays White it moves first, and the board is drawn from
Black's side: ranks from 1 at the top to 8 at the bottom, files from h to a.

  $ chessOCaml --plain --bot white --seed 0 </dev/null > game.txt
  $ grep plays game.txt | sed -E 's/[a-h][1-8][a-h][1-8][qrbn]?/<move>/g'
  White plays <move>.
  Move 1. Black to move. Last move: <move>. (The computer plays White.)
  $ grep -E "^[1-8] " game.txt | cut -c1 | tr -d '\n'; echo
  12345678
  $ grep -c "h g f e d c b a" game.txt
  1

Help lists the commands.

  $ echo help | chessOCaml --plain | sed 's/^> //' | grep -A 12 "one of these commands"
  Type a move as its two squares, such as e2e4, or one of these commands:
    moves [square]          list the legal moves, or only those from a square
    undo                    take back the last move
    flip                    turn the board around
    style                   switch between plain and fancy drawing
    bot white|black|off     let the computer play a side, or stop it
    level easy|medium|hard  how well the computer plays
    save [file]             save the game (to game.chess if no file)
    load file               load a saved game
    new                     start a new game
    fen                     show the position in FEN
    help                    show this list (or ?)
    quit                    leave the game (or exit)

A bad option is refused with status 2.

  $ chessOCaml --colour
  chessOCaml: unknown option '--colour'.
  Usage: chessOCaml [options]
  Play chess in the terminal.
  
    --plain         Draw the board without color or Unicode
    --black         Show the board from Black's side
    --bot {white|black}
                    Let the computer play this side
    --level {easy|medium|hard}
                    How well the computer plays (hard by default)
    --seed N        Make the computer's moves the same on every run
    --load FILE     Start from a saved game
    --watch         Watch the computer play both sides
    --white-bot {random|greedy|avoid}
                    How the computer plays White with --watch (default avoid)
    --black-bot {random|greedy|avoid}
                    How the computer plays Black with --watch (default avoid)
    --images        With --watch, draw pieces as pictures (iTerm2, WezTerm, VS Code)
    --no-images     With --watch, draw pieces as symbols, not pictures
    --delay SECONDS Pause between moves with --watch (default 0.8)
    -help           Display this list of options
    --help          Display this list of options
  [2]

  $ chessOCaml --bot purple 2>/dev/null
  [2]

The end of input quits like "quit", with status 0.

  $ chessOCaml --plain </dev/null >/dev/null

Saving and loading

"save" writes the file Persist describes: the starting position in FEN, then
the moves. With no file named it uses game.chess.

  $ chessOCaml --plain <<EOF | sed 's/^> //' | grep Saved
  > e2e4
  > e7e5
  > save
  > g1f3
  > save opening.chess
  > EOF
  Saved to game.chess.
  Saved to opening.chess.
  $ cat game.chess
  rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1
  e2e4 e7e5
  $ cat opening.chess
  rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1
  e2e4 e7e5 g1f3

--load starts from a saved game. The moves are replayed, so the history comes
back with them: undo takes back a move that was played before the save.

  $ chessOCaml --plain --load opening.chess <<EOF | sed 's/^> //' | grep -E "Move"
  > undo
  > EOF
  Move 2. Black to move. Last move: g1f3.
  Move 2. White to move. Last move: e7e5.

"load" replaces the game being played, and the computer moves at once if it
is its turn.

  $ chessOCaml --plain --bot black --seed 0 <<EOF | sed 's/^> //' | grep -E "Loaded|plays" | sed -E 's/[a-h][1-8][a-h][1-8][qrbn]?/<move>/g'
  > load opening.chess
  > EOF
  Move 1. White to move. (The computer plays Black.)
  Loaded opening.chess.
  Black plays <move>.
  Move 3. White to move. Last move: <move>. (The computer plays Black.)

A save that fails is reported, and the game goes on.

  $ chessOCaml --plain <<EOF | sed 's/^> //' | grep -E "Could not|Move 1"
  > save no/such/folder/game.chess
  > EOF
  Move 1. White to move.
  Could not save to no/such/folder/game.chess: no/such/folder/game.chess: No such file or directory
  Move 1. White to move.

A save file that cannot be loaded at startup is an error: the reason goes to
standard error and the status is 1.

  $ chessOCaml --load missing.chess
  Could not load missing.chess: missing.chess: No such file or directory
  [1]
  $ echo "not a position" > broken.chess
  $ chessOCaml --load broken.chess
  Could not load broken.chess: the first line is not a position: FEN has six space-separated fields, got 3
  [1]

The "load" command reports the same errors and keeps the current game.

  $ chessOCaml --plain <<EOF | sed 's/^> //' | grep -E "Could not|Move 1"
  > load broken.chess
  > EOF
  Move 1. White to move.
  Could not load broken.chess: the first line is not a position: FEN has six space-separated fields, got 3
  Move 1. White to move.

With --watch the computer plays both sides until the game ends, then exits
with status 0. Exactly one frame reports a result: the last. Which result
depends on the moves, so only its form is checked.

  $ chessOCaml --plain --watch --delay 0 --seed 1 > game.txt
  $ grep -cE "^(Checkmate: (White|Black) wins|Draw by .*)\.$" game.txt
  1

Under the board is the move list in standard algebraic notation, numbered
like a chess site's. The first frame has no moves; the second has White's
first move alone on line 1.

  $ grep -m1 -E "^  1\. " game.txt | grep -cE "^  1\. ([a-h][34]|N[a-h][36])$"
  1

While the game is on, the list keeps a fixed height off a terminal: twelve
lines at most, the first being "  ..." for the moves left out.

  $ awk '/^(Checkmate|Draw)/ { exit } /^$/ { n = 0; next } /^ *([0-9]+\.|\.\.\.)/ { n++; if (n > m) m = n } END { print m }' game.txt
  12

Once it is over, the last frame lists every move from the first, so the
whole game can be scrolled through.

  $ awk '/^(Checkmate|Draw)/ { over = 1 } over && /^ *([0-9]+\.|\.\.\.)/ { print; exit }' game.txt | grep -c "^  1\. "
  1

It never reads input, and the same seed plays the same game.

  $ chessOCaml --plain --watch --delay 0 --seed 2 </dev/null > first.txt
  $ chessOCaml --plain --watch --delay 0 --seed 2 </dev/null > second.txt
  $ cmp first.txt second.txt && echo same
  same

--watch with --bot is refused with status 2.

  $ chessOCaml --watch --bot white
  --watch and --bot cannot be used together.
  [2]

--white-bot and --black-bot choose how the computer plays each side, and
either one turns on --watch by itself. The screen says who plays how.

  $ chessOCaml --plain --white-bot random --black-bot greedy --delay 0 --seed 1 | grep -m1 "^White:"
  White: random moves. Black: greedy capture.
  $ chessOCaml --plain --black-bot random --delay 0 --seed 1 | grep -m1 "^White:"
  White: avoid threats. Black: random moves.

An unknown strategy is refused with status 2.

  $ chessOCaml --white-bot purple 2>/dev/null
  [2]
