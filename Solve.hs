module Solve where

import Mancala
import qualified Data.Map.Strict as Map

whoWillWin :: Game -> Either String Winner
whoWillWin g = do
    (outcome, _) <- whoWillWinWithCache Map.empty g
    Right outcome

whoWillWinWithCache :: Map.Map Game Winner -> Game -> Either String (Winner, Map.Map Game Winner)
whoWillWinWithCache cache g@(player, _) = do
    validate g
    case Map.lookup g cache of
        Just o -> Right (o, cache)
        Nothing -> do
            (o, newCache) <- case checkWinner g of
                Just w -> Right (w, cache)
                Nothing -> search (legalMoves g) (Won (otherPlayer player)) cache
            Right (o, Map.insert g o newCache)
    where
        search [] best currentCache = Right (best, currentCache)
        search (move:moves) best currentCache = do
            next <- makeMoveTester g move
            (o, updatedCache) <- whoWillWinWithCache currentCache next
            if o == Won player
                then Right (o, updatedCache)
                else search moves (if o == Draw then Draw else best) updatedCache

bestMove :: Game -> Either String (Maybe Move)
bestMove g = do
    (_, move) <- bestMoveWithOutcome g
    Right move

bestMoveWithOutcome :: Game -> Either String (Winner, Maybe Move)
bestMoveWithOutcome g = do
    (answer, _) <- bestMoveWithOutcomeWithCache Map.empty g
    Right answer

bestMoveWithOutcomeWithCache :: Map.Map Game (Winner, Maybe Move) -> Game -> Either String ((Winner, Maybe Move), Map.Map Game (Winner, Maybe Move))
bestMoveWithOutcomeWithCache cache g@(player, _) = do
    validate g
    case Map.lookup g cache of
        Just o -> Right (o, cache)
        Nothing -> do
            (answer, updatedCache) <- case checkWinner g of
                Just w -> Right ((w, Nothing), cache)
                Nothing -> search (legalMoves g) Nothing cache
            Right (answer, Map.insert g answer updatedCache)
    where
        search [] Nothing _ = Left "Nonterminal game has no legal moves."
        search [] (Just (o, move)) currentCache =
            Right ((o, Just move), currentCache)
        search (move:moves) best currentCache = do
            next <- makeMoveTester g move
            ((o, _), updatedCache) <- bestMoveWithOutcomeWithCache currentCache next
            if o == Won player
               then Right ((o, Just move), updatedCache)
               else case best of
                    Nothing -> search moves (Just (o, move)) updatedCache
                    Just (bestOutcome, _)
                        | o == Draw && bestOutcome /= Draw ->
                            search moves (Just (o, move)) updatedCache
                        | otherwise -> search moves best updatedCache

rateGame :: Game -> Either String Int
rateGame g@(_, board@(p1, p2)) = do
    validate g
    store1 <- maybe (Left "Missing Player One store.") Right (getTile (One, 6) board)
    store2 <- maybe (Left "Missing Player Two store.") Right (getTile (Two, 0) board)
    let result = sum (map toInteger p1) + toInteger store1 - sum (map toInteger p2) - toInteger store2
    if result > toInteger (maxBound :: Int) ||
       result < toInteger (minBound :: Int)
       then Left "Rating exceeds Int range."
       else Right (fromInteger result)

type Rating = Int

goodMoveEndedEval :: Winner -> (Rating, Maybe Winner, Maybe Move)
goodMoveEndedEval (Won One) = (96, Just (Won One), Nothing)
goodMoveEndedEval Draw = (0, Just Draw, Nothing)
goodMoveEndedEval (Won Two) = (-96, Just (Won Two), Nothing)

goodMove :: Game -> Int -> Either String (Rating, Maybe Winner, Maybe Move)
goodMove g@(player, _) depth = do
    validate g
    if depth < 0
    then Left "Search depth cannot be negative."
    else case checkWinner g of
        Just w -> Right (goodMoveEndedEval w)
        Nothing ->
            if depth == 0
            then do
                r <- rateGame g
                Right (r, Nothing, Nothing)
            else search (legalMoves g) Nothing
    where
        search [] Nothing = Left "No legal moves available."
        search [] (Just best) = Right best

        search (m:ms) best = do
            next <- makeMoveTester g m
            (r, w, _) <- goodMove next (depth - 1)

            let candidate = (r, w, Just m)
                chosen = case best of
                    Nothing -> candidate
                    Just old@(bestR, _, _) ->
                        if (player == One && r > bestR) ||
                           (player == Two && r < bestR)
                        then candidate
                        else old

            search ms (Just chosen)
