-- | Board representation and operations, independent of the interface.
module Chess.Board (initialBoard, renderBoard, printBoard) where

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
-- Each square has three characters of space, including empty squares.
renderBoard :: Board -> String
renderBoard chessBoard =
    unlines (header : border : concat (zipWith renderRow [8, 7 .. 1] chessBoard))
  where
    header = "    1   2   3   4   5   6   7   8"
    border = "  +" ++ concat (replicate 8 "---+")

    renderRow :: Int -> [Maybe Piece] -> [String]
    renderRow label squares =
        [show label ++ " |" ++ concatMap renderSquare squares, border]

renderSquare :: Maybe Piece -> String
renderSquare square = " " ++ [pieceCharacter square] ++ " |"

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

-- TODO: Look up pieces by position and apply validated moves.
