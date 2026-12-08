module Main (main) where

import App.State (attemptMove, startScenario)
import Chess.Board (initialBoard, pieceAt)
import Chess.Rules (validateMove)
import Chess.Scenarios (gameScenarios, scenario3)
import Chess.Types
import Data.Either (isLeft, isRight)
import System.Exit (die)
import UI (parsePosition)

check :: String -> Bool -> IO ()
check name passed =
    if passed then putStrLn ("PASS: " ++ name) else die ("FAIL: " ++ name)

main :: IO ()
main = do
    -- Rules use zero-based (row, column), unlike the terminal's x y inputs.
    let initial = GameState initialBoard White []
        captureState = GameState scenario3 White []
        starting = gameScenarios !! 0
        checking = gameScenarios !! 1
        pawns = gameScenarios !! 2
        capturing = gameScenarios !! 3

    check "Board is 8 by 8"
        (length initialBoard == 8 && all ((== 8) . length) initialBoard)
    check "Pawn moves one square" (isRight (validateMove initial ((6, 4), (5, 4))))
    check "Pawn moves two squares initially" (isRight (validateMove initial ((6, 4), (4, 4))))
    check "Knight jumps over pieces" (isRight (validateMove initial ((7, 1), (5, 2))))
    check "Rook cannot jump over pieces" (isLeft (validateMove initial ((7, 0), (4, 0))))
    check "Cannot land on an allied piece" (isLeft (validateMove initial ((7, 1), (6, 3))))
    check "Empty source gives an error"
        (validateMove initial ((4, 4), (3, 4)) == Left "No piece here")
    check "Wrong colour gives an error"
        (validateMove initial ((1, 0), (2, 0)) == Left "Wrong color")
    check "Coordinates convert correctly" (parsePosition "1 1" == Just (7, 0))
    check "Bad input is rejected" (parsePosition "hello" == Nothing)
    check "Outside board is rejected" (isLeft (validateMove initial ((6, 4), (8, 4))))

    check "Capture replaces the enemy and empties the source"
        (case validateMove captureState ((4, 2), (1, 5)) of
            Right next -> pieceAt (board next) (4, 2) == Nothing &&
                pieceAt (board next) (1, 5) == Just (Piece White Bishop)
            Left _ -> False)

    check "Starting objective succeeds"
        (isRight (attemptMove starting (startScenario starting) ((6, 4), (4, 4))))
    check "Check objective succeeds"
        (isRight (attemptMove checking (startScenario checking) ((7, 3), (4, 0))))
    check "Pawn objective succeeds"
        (isRight (attemptMove pawns (startScenario pawns) ((1, 0), (2, 0))))
    check "Capture objective succeeds"
        (isRight (attemptMove capturing (startScenario capturing) ((4, 2), (1, 5))))
    check "Legal move can miss the objective"
        (attemptMove checking (startScenario checking) ((7, 0), (6, 0)) ==
            Left "Wrong location (for the objective)")

    putStrLn "All basic tests passed."
