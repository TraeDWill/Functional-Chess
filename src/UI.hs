module UI (runApp, parsePosition) where

import App.State (attemptMove, startScenario)
import Chess.Board (printBoard)
import Chess.Rules (validateSelection)
import Chess.Scenarios
import Chess.Types
import System.IO (BufferMode(NoBuffering), hSetBuffering, isEOF, stdout)
import Text.Read (readMaybe)

runApp :: IO ()
runApp = do
    hSetBuffering stdout NoBuffering
    putStrLn "Welcome to the Chess Simulator(The early christmas present everyone asked for)!"
    putStrLn "Press Enter to start!"
    input <- readInput
    case input of
        Nothing -> pure ()
        Just _ -> do
            putStrLn "W- = White, B- = Black. For example: W-R is a White rook."
            putStrLn "P = Pawn, R = Rook, k = Knight, B = Bishop, Q = Queen, K = King."
            putStrLn "Enter coordinates as number space number (x y), for example: 5 2. Use board labels 1 to 8."
            completed <- runScenarios 1 gameScenarios
            if completed then finishMenu else pure ()

runScenarios :: Int -> [Scenario] -> IO Bool
runScenarios _ [] = pure True
runScenarios number (scenario : remaining) = do
    putStrLn ("\nScenario " ++ show number ++ ": " ++ scenarioName scenario)
    putStrLn ("Move as: " ++ show (movingColor scenario))
    completed <- playScenario scenario (startScenario scenario)
    if completed then runScenarios (number + 1) remaining else pure False

playScenario :: Scenario -> GameState -> IO Bool
playScenario scenario gameState = do
    printBoard (board gameState)
    putStrLn ("Objective: " ++ objectiveText scenario)
    putStr "Piece location (x y): "
    input <- readInput
    case input of
        Nothing -> pure False
        Just text ->
            case parsePosition text of
                Nothing -> retry "Cannot move there"
                Just from ->
                    case validateSelection gameState from of
                        Left message -> retry message
                        Right () -> chooseDestination from
  where
    retry message = do
        putStrLn message
        playScenario scenario gameState

    chooseDestination from = do
        putStr "Destination (x y): "
        input <- readInput
        case input of
            Nothing -> pure False
            Just text ->
                case parsePosition text of
                    Nothing -> retry "Cannot move there"
                    Just to ->
                        case attemptMove scenario gameState (from, to) of
                            Left message -> retry message
                            Right nextState -> do
                                putStrLn "Success!"
                                printBoard (board nextState)
                                pure True

finishMenu :: IO ()
finishMenu = do
    putStrLn "Thank you for playing!"
    chooseOption
  where
    chooseOption = do
        putStrLn "1: Back to the start menu"
        putStrLn "2: Quit"
        putStr "Choice: "
        input <- readInput
        case fmap words input of
            Nothing -> pure ()
            Just ["1"] -> runApp
            Just ["2"] -> pure ()
            _ -> putStrLn "Choose 1 or 2." >> chooseOption

-- Screen coordinates use bottom-left (1,1); lists use top-left (0,0).
parsePosition :: String -> Maybe Position
parsePosition text =
    case words text of
        [xText, yText] -> do
            x <- readMaybe xText :: Maybe Integer
            y <- readMaybe yText :: Maybe Integer
            if x >= 1 && x <= 8 && y >= 1 && y <= 8
                then Just (fromInteger (8 - y), fromInteger (x - 1))
                else Nothing
        _ -> Nothing

readInput :: IO (Maybe String)
readInput = do
    ended <- isEOF
    if ended then pure Nothing else Just <$> getLine
