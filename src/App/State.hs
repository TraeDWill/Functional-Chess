module App.State (startScenario, attemptMove) where

import Chess.Board (pieceAt)
import Chess.Rules (kingInCheck, validateMove)
import Chess.Scenarios
import Chess.Types

startScenario :: Scenario -> GameState
startScenario scenario = GameState (scenarioBoard scenario) (movingColor scenario) []

-- Rejecting an objective returns no new state, so the original board is retried.
attemptMove :: Scenario -> GameState -> Move -> Either String GameState
attemptMove scenario gameState move@(_, to) = do
    nextState <- validateMove gameState move
    if objectiveMet nextState
        then Right nextState
        else Left "Wrong location (for the objective)"
  where
    objectiveMet nextState =
        case objective scenario of
            AnyLegalMove -> True
            MoveTo pieceType destination ->
                to == destination &&
                pieceAt (board nextState) to == Just (Piece (currentPlayer gameState) pieceType)
            GiveCheck -> kingInCheck opponent (board nextState)
            CapturePiece ->
                case pieceAt (board gameState) to of
                    Just (Piece color _) -> color == opponent
                    Nothing -> False
    opponent = if currentPlayer gameState == White then Black else White
