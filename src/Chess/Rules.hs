import Chess.Types

-- | Basic move validation, independent of scenario objectives.
export module Chess.Rules () where

-- Coordinate Validation for both from and to positions. Validates color, piece being used and position the piece is going to.
type coordinateValidation = Position -> Position -> GameState -> Bool
coordinateValidation from to gameState = 
    let board = board gameState
        fromRow = fst from
        fromCol = snd from
        toRow = fst to
        toCol = snd to
        destination = board !! toRow !! toCol
        pieceAtFrom = board !! fromRow !! fromCol
    in case pieceAtFrom of
        Just (Piece color _) -> color /= currentPlayer gameState -- Cannot move opponent's piece.
        Nothing -> False -- No piece at the source position.
        else in case destination of
            Just (Piece color _) -> color /= currentPlayer gameState -- Cannot capture own piece.
            Nothing -> True -- Destination is empty, valid move.
        

-- Movement Pattern Validation for all individual pieces

-- Pawn moves up to 2 on the first move, 1 on subsequent moves, and captures diagonally. Cannot move backwards.
type validatePawnMove = Color -> Position -> Position -> Board -> Bool
validatePawnMove color (fromRow, fromCol) (toRow, toCol) board =
    let isFirstMove = (color == White && fromRow == 6) || (color == Black && fromRow == 1)
    in if color == White 
        then if isFirstMove
             then (toRow == fromRow + 1 || toRow == fromRow + 2) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                  (toRow == fromRow + 1) && abs (toCol - fromCol) == 1 && isJust (board !! toRow !! toCol) -- Capture diagonally
             else (toRow == fromRow + 1) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                  (toRow == fromRow + 1) && abs (toCol - fromCol) == 1 && isJust (board !! toRow !! toCol) -- Capture diagonally
       else if color == Black
            then if isFirstMove
                 then (toRow == fromRow - 1 || toRow == fromRow - 2) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                      (toRow == fromRow - 1) && abs (toCol - fromCol) == 1 && isJust (board !! toRow !! toCol) -- Capture diagonally
                 else (toRow == fromRow - 1) && fromCol == toCol && isNothing (board !! toRow !! toCol) ||
                      (toRow == fromRow - 1) && abs (toCol - fromCol) == 1 && isJust (board !! toRow !! toCol) -- Capture diagonally

type validateKnightMove :: Position -> Position -> Bool
validateKnightMove (fromRow, fromCol) (toRow, toCol) =
    let rowDiff = abs (toRow - fromRow)
        colDiff = abs (toCol - fromCol)
    in (rowDiff == 2 && colDiff == 1) || (rowDiff == 1 && colDiff == 2)

type validateBishopMove :: Position -> Position -> Board -> Bool
validateBishopMove (fromRow, fromCol) (toRow, toCol) board
    | abs (toRow - fromRow) /= abs (toCol - fromCol) = False -- Not a diagonal move
    | otherwise = let rowStep = if toRow > fromRow then 1 else -1
                      colStep = if toCol > fromCol then 1 else -1
                      path = [(fromRow + i * rowStep, fromCol + i * colStep) | i <- [1..(abs (toRow - fromRow) - 1)]]
                      result = filter false . map (\(row, col) -> isNothing (board !! row !! col)) path -- Check if all squares in the path are empty
                  in null result -- If the result is empty, all squares are empty, valid move   

type validateRookMove :: Position -> Position -> Board -> Bool
validateRookMove (fromRow, fromCol) (toRow, toCol) board
    | fromRow /= toRow && fromCol /= toCol = False -- Not a straight move
    | otherwise = let rowStep = if toRow > fromRow then 1 else -1
                      colStep = if toCol > fromCol then 1 else -1
                      path = [(fromRow + i * rowStep, fromCol + i * colStep) | i <- [1..(abs (toRow - fromRow) - 1)]]
                      result = filter false . map (\(row, col) -> isNothing (board !! row !! col)) path -- Check if all squares in the path are empty
                  in null result -- If the result is empty, all squares are empty, valid move   

type validateQueenMove :: Position -> Position -> Board -> Bool
validateQueenMove (fromRow, fromCol) (toRow, toCol) board = 
    validateBishopMove (fromRow, fromCol) (toRow, toCol) board || 
    validateRookMove (fromRow, fromCol) (toRow, toCol) board

type validateKingMove :: Position -> Position -> Bool
validateKingMove (fromRow, fromCol) (toRow, toCol) =
    let rowDiff = abs (toRow - fromRow)
        colDiff = abs (toCol - fromCol)
    in rowDiff <= 1 && colDiff <= 1


-- Validate the movement pattern for a given move based on the game state.
type movementPatternValidation = Move -> GameState -> Bool
movementPatternValidation (from, to) gameState =
    let fromRow = fst from
        fromCol = snd from
        toRow = fst to
        toCol = snd to
        board = board gameState
        pieceAtFrom = board !! fromRow !! fromCol
    in case pieceAtFrom of
         Just (Piece color pieceType) ->
           case pieceType of
             Pawn -> validatePawnMove color from to board
             Knight -> validateKnightMove from to
             Bishop -> validateBishopMove from to board
             Rook -> validateRookMove from to board
             Queen -> validateQueenMove from to board
             King -> validateKingMove from to
