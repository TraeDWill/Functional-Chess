-- | Three fixed scenarios, separate from the normal starting board.
module Chess.Scenarios
    (scenario1, scenario2, scenario3, scenarios, Objective(..), Scenario(..), gameScenarios) where

import Chess.Board (initialBoard)
import Chess.Types

-- Positions below are zero-based (row, column), starting at the top-left.

-- | White keeps a king, queen, and rook; Black keeps a king, queen, and bishop.
scenario1 :: Board
scenario1 = boardFromPieces
    [ ((0, 3), Piece Black Queen)
    , ((0, 4), Piece Black King)
    , ((0, 5), Piece Black Bishop)
    , ((7, 0), Piece White Rook)
    , ((7, 3), Piece White Queen)
    , ((7, 4), Piece White King)
    ]

-- | Only four pawns have moved: White and Black's d- and e-pawns.
scenario2 :: Board
scenario2 = boardWithMovedPieces
    [ ((6, 4), (4, 4)) -- White: e2 to e4
    , ((1, 4), (3, 4)) -- Black: e7 to e5
    , ((6, 3), (5, 3)) -- White: d2 to d3
    , ((1, 3), (2, 3)) -- Black: d7 to d6
    ]

-- | A fixed, more developed position with pawns, knights, and bishops moved.
-- This is the "random" scenario: its layout is hard-coded for repeatable practice.
scenario3 :: Board
scenario3 = boardWithMovedPieces
    [ ((6, 4), (4, 4)) -- White pawn: e4
    , ((1, 4), (3, 4)) -- Black pawn: e5
    , ((7, 6), (5, 5)) -- White knight: f3
    , ((0, 1), (2, 2)) -- Black knight: c6
    , ((7, 5), (4, 2)) -- White bishop: c4
    , ((0, 6), (2, 5)) -- Black knight: f6
    , ((6, 3), (5, 3)) -- White pawn: d3
    , ((1, 3), (2, 3)) -- Black pawn: d6
    , ((7, 1), (5, 2)) -- White knight: c3
    , ((0, 5), (1, 4)) -- Black bishop: e7
    ]

-- | These three presets do not include initialBoard.
scenarios :: [Board]
scenarios = [scenario1, scenario2, scenario3]

data Objective = AnyLegalMove | MoveTo PieceType Position | GiveCheck | CapturePiece
    deriving (Eq, Show)

data Scenario = Scenario
    { scenarioName :: String
    , scenarioBoard :: Board
    , movingColor :: Color
    , objectiveText :: String
    , objective :: Objective
    } deriving (Eq, Show)

gameScenarios :: [Scenario]
gameScenarios =
    [ Scenario "Starting board" initialBoard White
        "Make any legal move." AnyLegalMove
    , Scenario "Kings, queens, rook and bishop" scenario1 White
        "Put Black's king in check. Try the queen from 4 1 to 1 4." GiveCheck
    , Scenario "A few pawns moved" scenario2 Black
        "Move the pawn from 1 7 to 1 6." (MoveTo Pawn (2, 0))
    , Scenario "Developed position" scenario3 White
        "Capture a Black piece. Try the bishop from 3 4 to 6 7." CapturePiece
    ]

-- Build every square; lookup returns Nothing for positions without a piece.
boardFromPieces :: [(Position, Piece)] -> Board
boardFromPieces pieces =
    [ [lookup (row, column) pieces | column <- [0 .. 7]]
    | row <- [0 .. 7]
    ]

-- Collect the occupied squares from the initial board.
initialPlacements :: [(Position, Piece)]
initialPlacements =
    [ ((row, column), piece)
    | (row, squares) <- zip [0 ..] initialBoard
    , (column, Just piece) <- zip [0 ..] squares
    ]

-- Construct a preset by changing selected starting positions.
-- This does not validate or play moves; the changes only describe the layout.
boardWithMovedPieces :: [Move] -> Board
boardWithMovedPieces positionChanges =
    boardFromPieces [(newPosition position, piece) | (position, piece) <- initialPlacements]
  where
    newPosition position =
        case lookup position positionChanges of
            Just destination -> destination
            Nothing -> position
