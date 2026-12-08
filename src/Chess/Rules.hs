-- | Basic move validation, independent of scenario objectives.
module Chess.Rules where

import Chess.Board (isOnBoard, movePiece, pieceAt)
import Chess.Types
import Data.Maybe (isNothing)

-- Coordinate Validation for both from and to positions. Validates color, piece being used and position the piece is going to.
coordinateValidation :: Position -> Position -> GameState -> Bool
coordinateValidation from to gameState =
    let chessBoard = board gameState
        fromRow = fst from
        fromCol = snd from
        toRow = fst to
        toCol = snd to
        destination = chessBoard !! toRow !! toCol
        pieceAtFrom = chessBoard !! fromRow !! fromCol
    in if not (isOnBoard from && isOnBoard to) || from == to
       then False
       else case pieceAtFrom of
            Just (Piece color _) ->
                color == currentPlayer gameState &&
                case destination of
                    Just (Piece _ King) -> False -- Check the king rather than capturing it.
                    Just (Piece destinationColor _) -> destinationColor /= currentPlayer gameState
                    Nothing -> True
            Nothing -> False -- No piece at the source position.

-- Movement Pattern Validation for all individual pieces

-- Pawn moves up to 2 on the first move, 1 on subsequent moves, and captures diagonally. Cannot move backwards.
validatePawnMove :: Color -> Position -> Position -> Board -> Bool
validatePawnMove color (fromRow, fromCol) (toRow, toCol) board
    | not (isOnBoard (fromRow, fromCol) && isOnBoard (toRow, toCol)) = False
    | otherwise =
        let isFirstMove = (color == White && fromRow == 6) || (color == Black && fromRow == 1)
            canCapture = case pieceAt board (toRow, toCol) of
                Just (Piece otherColor _) -> otherColor /= color
                Nothing -> False
        in if color == White
            then if isFirstMove
                 then (toRow == fromRow - 1 ||
                       (toRow == fromRow - 2 && isNothing (board !! (fromRow - 1) !! fromCol))) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                      (toRow == fromRow - 1) && abs (toCol - fromCol) == 1 && canCapture -- Capture diagonally
                 else (toRow == fromRow - 1) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                      (toRow == fromRow - 1) && abs (toCol - fromCol) == 1 && canCapture -- Capture diagonally
           else if color == Black
                then if isFirstMove
                     then (toRow == fromRow + 1 ||
                           (toRow == fromRow + 2 && isNothing (board !! (fromRow + 1) !! fromCol))) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                          (toRow == fromRow + 1) && abs (toCol - fromCol) == 1 && canCapture -- Capture diagonally
                     else (toRow == fromRow + 1) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                          (toRow == fromRow + 1) && abs (toCol - fromCol) == 1 && canCapture -- Capture diagonally
                else False

validateKnightMove :: Position -> Position -> Bool
validateKnightMove (fromRow, fromCol) (toRow, toCol) =
    let rowDiff = abs (toRow - fromRow)
        colDiff = abs (toCol - fromCol)
    in (rowDiff == 2 && colDiff == 1) || (rowDiff == 1 && colDiff == 2)

validateBishopMove :: Position -> Position -> Board -> Bool
validateBishopMove (fromRow, fromCol) (toRow, toCol) board
    | (fromRow, fromCol) == (toRow, toCol) = False
    | abs (toRow - fromRow) /= abs (toCol - fromCol) = False -- Not a diagonal move
    | otherwise =
        let rowStep = if toRow > fromRow then 1 else -1
            colStep = if toCol > fromCol then 1 else -1
            path = [(fromRow + i * rowStep, fromCol + i * colStep) | i <- [1..(abs (toRow - fromRow) - 1)]]
            result = filter not (map (\(row, col) -> isNothing (board !! row !! col)) path)
        in null result -- No blocked squares means the path is clear.

validateRookMove :: Position -> Position -> Board -> Bool
validateRookMove (fromRow, fromCol) (toRow, toCol) board
    | (fromRow, fromCol) == (toRow, toCol) = False
    | fromRow /= toRow && fromCol /= toCol = False -- Not a straight move
    | otherwise =
        let rowStep = signum (toRow - fromRow)
            colStep = signum (toCol - fromCol)
            path = [(fromRow + i * rowStep, fromCol + i * colStep) | i <- [1..(max (abs (toRow - fromRow)) (abs (toCol - fromCol)) - 1)]]
            result = filter not (map (\(row, col) -> isNothing (board !! row !! col)) path)
        in null result -- No blocked squares means the path is clear.

validateQueenMove :: Position -> Position -> Board -> Bool
validateQueenMove (fromRow, fromCol) (toRow, toCol) board =
    validateBishopMove (fromRow, fromCol) (toRow, toCol) board ||
    validateRookMove (fromRow, fromCol) (toRow, toCol) board

validateKingMove :: Position -> Position -> Bool
validateKingMove (fromRow, fromCol) (toRow, toCol) =
    let rowDiff = abs (toRow - fromRow)
        colDiff = abs (toCol - fromCol)
    in rowDiff <= 1 && colDiff <= 1 && (rowDiff /= 0 || colDiff /= 0)


-- Validate the movement pattern for a given move based on the game state.
movementPatternValidation :: Move -> GameState -> Bool
movementPatternValidation (from, to) gameState =
    let fromRow = fst from
        fromCol = snd from
        toRow = fst to
        toCol = snd to
        chessBoard = board gameState
        pieceAtFrom = chessBoard !! fromRow !! fromCol
    in if not (isOnBoard (fromRow, fromCol) && isOnBoard (toRow, toCol)) || from == to
       then False
       else case pieceAtFrom of
            Just (Piece color pieceType) ->
                case pieceType of
                    Pawn -> validatePawnMove color from to chessBoard
                    Knight -> validateKnightMove from to
                    Bishop -> validateBishopMove from to chessBoard
                    Rook -> validateRookMove from to chessBoard
                    Queen -> validateQueenMove from to chessBoard
                    King -> validateKingMove from to
            Nothing -> False

-- Additional helpers used by the terminal app and its check objective.

validateSelection :: GameState -> Position -> Either String ()
validateSelection gameState position
    | not (isOnBoard position) = Left "Cannot move there"
    | otherwise =
        case pieceAt (board gameState) position of
            Nothing -> Left "No piece here"
            Just (Piece color _)
                | color /= currentPlayer gameState -> Left "Wrong color"
                | otherwise -> Right ()

validateMove :: GameState -> Move -> Either String GameState
validateMove gameState move@(from, to) = do
    validateSelection gameState from
    if coordinateValidation from to gameState && movementPatternValidation move gameState
        then Right gameState
            { board = movePiece move (board gameState)
            , moveHistory = moveHistory gameState ++ [move]
            }
        else Left "Cannot move there"

-- Detect attacks for the objective, without enforcing full king-safety rules.
kingInCheck :: Color -> Board -> Bool
kingInCheck kingColor chessBoard = any attacked kingPositions
  where
    placements =
        [ ((row, column), piece)
        | (row, squares) <- zip [0 ..] chessBoard
        , (column, Just piece) <- zip [0 ..] squares
        ]
    kingPositions = [position | (position, Piece color King) <- placements, color == kingColor]
    attacked kingPosition = any (attacks kingPosition) placements
    attacks kingPosition (position@(row, column), Piece color pieceType)
        | color == kingColor = False
        | pieceType == Pawn =
            fst kingPosition == row + (if color == White then -1 else 1) &&
            abs (snd kingPosition - column) == 1
        | otherwise = movementPatternValidation (position, kingPosition)
            (GameState chessBoard color [])
