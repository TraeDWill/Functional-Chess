# Mini Chess

A Haskell learning project: four preset chess scenarios, each completed by one
valid move that meets its objective.

## Project structure

```text
functionalChess/
|-- app/
|   `-- Main.hs              Application entry point
|-- src/
|   |-- Chess/
|   |   |-- Types.hs         Colours, pieces, positions, and moves
|   |   |-- Board.hs         Board representation, lookup, and updates
|   |   |-- Rules.hs         Movement, blocked paths, and capture validation
|   |   `-- Scenarios.hs     Four presets and their objectives
|   |-- App/
|   |   `-- State.hs         Current screen, scenario, and feedback
|   `-- UI.hs               Threepenny interface and event handling
|-- static/
|   `-- style.css           Board layout and feedback colours
|-- cabal.project           Local Cabal project configuration
`-- mini-chess.cabal         Package and module configuration
```

The modules are placeholders. The entry point only prints a setup message;
no chess rules or interface have been implemented.

## Build and explore

Run these commands from the repository root with GHC and Cabal installed:

```text
cabal build
cabal run mini-chess
cabal repl lib:mini-chess
```

The REPL command loads the library modules for experiments in GHCi.

Only `base` is needed for the scaffold. The planned interface library is
`threepenny-gui`; add it to the library's `build-depends` when starting the UI.
The interface will run locally and display in a browser.

## Agreed scope

- An 8-by-8 board with all 32 pieces at the start of each scenario.
- Coordinates run from 1 to 8; (1,1) is White's bottom-left square.
- Each scenario specifies the moving colour and an objective.
- Source x/y and destination x/y text inputs, plus a Move button.
- Basic piece movement, blocked paths, and captures.
- Illegal moves leave the board unchanged and show red feedback.
- Valid moves that miss the objective leave the board unchanged and explain why.
- A successful objective updates the board, shows green feedback, and enables Next.
- Home, four scenarios, and a final "Thanks for playing!" screen with a Home button.
- Clicking squares and full chess rules are optional later additions.

## Suggested implementation order

1. Define the types in `Chess.Types`.
2. Represent a board and create the standard starting position in `Chess.Board`.
3. Validate and apply moves, trying accepted and rejected examples in GHCi.
4. Define the four presets and objectives in `Chess.Scenarios`.
5. Track screen, scenario, and feedback in `App.State`.
6. Connect one working scenario to `UI`, then add navigation and styling.

Keep the chess logic independent of the UI. Add automated rule tests once there
is behaviour to check.
