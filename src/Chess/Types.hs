-- | Shared chess data types.
export module Chess.Types () where

-- TODO: Define colours, piece types, pieces, positions, and moves.
data Color = White | Black deriving (Eq, Show)
data PieceType = Pawn | Knight | Bishop | Rook | Queen | King deriving (Eq, Show)
data Piece = Piece Color PieceType deriving (Eq, Show)
type Position = (Int, Int) -- (row, column)
type Move = (Position, Position) -- (from, to)
type Board = [[Maybe Piece]] -- 8x8 board representation
data GameState = GameState
  { board :: Board
  , currentPlayer :: Color
  , moveHistory :: [Move]
  } deriving (Eq, Show)
