# Mini Chess

A terminal Haskell chess simulator with four one-move objectives.

```text
cabal run mini-chess
```

Press Enter to start. Enter a source and destination as `x y`, with coordinates
from 1 to 8 matching the printed board. White starts at the bottom. `K` is a king
and `k` is a knight; letters otherwise use the piece's initial.

Complete each objective with a legal move to advance. Errors restart piece
selection without changing the board. After all four, choose 1 to restart or 2
to quit. End-of-input also exits cleanly.

Rules cover movement, blocked paths, and captures. The check objective detects
an attack on the opposing king. Own-king safety, checkmate, castling, promotion,
and en passant are outside this basic version.

Run `cabal test` for rule and objective checks.
