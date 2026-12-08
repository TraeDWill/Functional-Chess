-- | Board representation and operations, independent of the interface.
module Chess.Board (initialBoard, renderBoard, printBoard, isOnBoard, pieceAt, movePiece) where

import Chess.Types

-- | Rows run from top to bottom: Black starts at the top, White at the bottom.
initialBoard :: Board
initialBoard =
    [backRank Black, pawnRank Black]
    ++ replicate 4 (replicate 8 Nothing)
    ++ [pawnRank White, backRank White]
  where
    backRank color =
        map (\pieceType -> Just (Piece color pieceType))
            [Rook, Knight, Bishop, Queen, King, Bishop, Knight, Rook]
    pawnRank color = replicate 8 (Just (Piece color Pawn))

-- | Turn an 8-by-8 board into text without changing it.
-- Each square has five characters of space, including empty squares.
renderBoard :: Board -> String
renderBoard chessBoard =
    unlines ((header : border : concat (zipWith renderRow [8, 7 .. 1] chessBoard)) ++ [header])
  where
    header = "     1     2     3     4     5     6     7     8"
    border = "  +" ++ concat (replicate 8 "-----+")

    renderRow :: Int -> [Maybe Piece] -> [String]
    renderRow label squares =
        [show label ++ " |" ++ concatMap renderSquare squares ++ " " ++ show label, border]

renderSquare :: Maybe Piece -> String
renderSquare Nothing = "     |"
renderSquare square@(Just (Piece color _)) =
    " " ++ prefix ++ [pieceCharacter square] ++ " |"
  where
    prefix = if color == White then "W-" else "B-"

pieceCharacter :: Maybe Piece -> Char
pieceCharacter Nothing = ' '
pieceCharacter (Just (Piece _ pieceType)) =
    case pieceType of
        Pawn -> 'P'
        Knight -> 'k'
        Bishop -> 'B'
        Rook -> 'R'
        Queen -> 'Q'
        King -> 'K'

-- | Print the rendered board in the terminal.
printBoard :: Board -> IO ()
printBoard chessBoard = putStr (renderBoard chessBoard)

isOnBoard :: Position -> Bool
isOnBoard (row, column) = row >= 0 && row < 8 && column >= 0 && column < 8

pieceAt :: Board -> Position -> Maybe Piece
pieceAt chessBoard position@(row, column)
    | isOnBoard position = chessBoard !! row !! column
    | otherwise = Nothing

-- Call this after validation. Replacing the destination handles captures.
movePiece :: Move -> Board -> Board
movePiece (from, to) chessBoard
    | from == to || not (isOnBoard to) = chessBoard
    | otherwise =
        case pieceAt chessBoard from of
            Nothing -> chessBoard
            Just piece ->
                [ [newSquare (row, column) square | (column, square) <- zip [0 ..] squares]
                | (row, squares) <- zip [0 ..] chessBoard
                ]
              where
                newSquare position square
                    | position == from = Nothing
                    | position == to = Just piece
                    | otherwise = square
