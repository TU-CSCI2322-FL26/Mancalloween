module Solve where

import Mancala
import Data.Maybe
import Debug.Trace
import qualified Data.Map.Strict as Map

whoWillWin :: Game -> Winner
whoWillWin g = fst $ whoWillWinWithCache Map.empty g

whoWillWinWithCache :: Map.Map Game Winner -> Game -> (Winner, Map.Map Game Winner)
whoWillWinWithCache cache g@(p, _) =
    case Map.lookup g cache of
        Just o -> (o, cache)
        Nothing -> -- trace ("whoWillWin evaluating: " ++ show g) $
            let (o, newCache) = case checkWinner g of
                    Just w -> (w, cache)
                    Nothing -> aux (map (fromJust) (map (makeMove g) (legalMoves g))) (Won $ otherPlayer p) cache
            in  (o, Map.insert g o newCache)
            where
                aux [] bestO cache = (bestO, cache)
                aux (g:gs) bestO cache =
                    let (o, newCache) = whoWillWinWithCache cache g
                    in  if o == Won p then (Won p, newCache)
                        else aux gs (if o == Draw then Draw else bestO) newCache

bestMove :: Game -> Maybe Move
bestMove g = snd $ bestMoveWithOutcome g

bestMoveWithOutcome :: Game -> (Winner, Maybe Move)
bestMoveWithOutcome g = fst $ bestMoveWithOutcomeWithCache Map.empty g

bestMoveWithOutcomeWithCache :: Map.Map Game (Winner, Maybe Move) -> Game -> ((Winner, Maybe Move), Map.Map Game (Winner, Maybe Move))
bestMoveWithOutcomeWithCache cache g@(p, _) =
    case Map.lookup g cache of
        Just o -> (o, cache)
        Nothing ->
            let (o, newCache) = case checkWinner g of
                    Just w -> ((w, Nothing), cache)
                    Nothing ->
                        let (bestO, bestM, updatedCache) =
                                aux (legalMoves g) (Won $ otherPlayer p) (-1) cache
                        in ((bestO, Just bestM), updatedCache)
            in (o, Map.insert g o newCache)
    where
        aux [] bestO bestM cache = (bestO, bestM, cache)
        aux (m:ms) bestO bestM cache =
            let ((o, _), newCache) =
                    bestMoveWithOutcomeWithCache cache (fromJust $ makeMove g m)
            in if o == Won p then (o, m, newCache)
                else if o == Draw then aux ms o m newCache
                else if bestM /= -1 then aux ms bestO bestM newCache
                else aux ms o m newCache

rateGame :: Game -> Int
rateGame (_,(p1,p2)) = (sum p1) + (head $ drop 6 p1) - (sum p2) - (head p2)