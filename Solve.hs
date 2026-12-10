module Solve where

import Mancala
import Data.Maybe
import Debug.Trace
import Data.HashSet as Set
import Data.Map as Map

type Rating = Int

whoWillWin :: Game -> Winner
whoWillWin g = fst $ whoWillWinWithCache Set.empty g

whoWillWinWithCache :: Set.HashSet Game -> Game -> (Winner, Set.HashSet Game)
whoWillWinWithCache cache g@(p, _)
    | Set.member g cache = (Won $ otherPlayer p, cache) -- use worst possible outcome to lose in comparison
    | otherwise =
        let (o, newCache) = case checkWinner g of
                Just w -> (w, cache)
                Nothing -> aux (Prelude.map (fromMaybe ((One, ([4,4,4,4,4,4,0], [0,4,4,4,4,4,0])))) (Prelude.map (makeMove g) (legalMoves g))) (Won $ otherPlayer p) cache
        in  (o, Set.insert g newCache)
        where
            aux [] bestO cache = (bestO, cache)
            aux (g:gs) bestO cache =
                let (o, newCache) = whoWillWinWithCache cache g
                in  if o == Won p then (Won p, newCache)
                    else aux gs (if o == Draw then Draw else bestO) newCache

bestMove :: Game -> Maybe Move
bestMove g = snd $ bestMoveWithOutcome g

bestMoveWithOutcome :: Game -> (Winner, Maybe Move)
bestMoveWithOutcome g@(p,_) = 
    case (checkWinner g) of
        Just w -> (w, Nothing)
        Nothing -> 
            let (o,m) = aux (legalMoves g) (Won $ otherPlayer p) (-1)
            in  (o, Just m)
        where aux [] bestO bestM = (bestO, bestM)
              aux (m:ms) bestO bestM =
                let (o,_) = bestMoveWithOutcome (fromMaybe ((One, ([4,4,4,4,4,4,0], [0,4,4,4,4,4,0]))) $ makeMove g m)
                in  if o == Won p then (o, m)
                    else if o == Draw then aux ms o m
                    else if bestM /= -1 then aux ms bestO bestM
                    else aux ms o m

-- Sprint 3: Ratings
rateGame :: Game -> Rating
rateGame g@(_,(p1,p2)) = 
    let o = checkWinner g
    in  case o of Nothing -> (sum p1) + (last p1) - (sum p2) - (head p2) 
                  Just (Won One) -> 96
                  Just Draw      -> 0
                  Just (Won Two) -> -96

goodMoveEndedEval :: Winner -> (Rating, Maybe Winner, Maybe Move) 
goodMoveEndedEval (Won One) = (96, Just $ Won One, Nothing)
goodMoveEndedEval Draw = (0, Just Draw, Nothing)
goodMoveEndedEval (Won Two) = (-96, Just $ Won Two, Nothing)

goodMove :: Game -> Int -> (Rating, Maybe Winner, Maybe Move)
goodMove g@(_,(p1,p2)) (-1) = 
    case checkWinner g of 
        Just w -> goodMoveEndedEval w
        Nothing -> (((sum p1) + (last p1) - (sum p2) - (head p2)), Nothing, Nothing)
goodMove g@(p, _) d =
    case checkWinner g of 
        Just w -> goodMoveEndedEval w
        Nothing -> 
            let (r,w,m) = aux (legalMoves g) (-100) (Just $ Won $ otherPlayer p) (-1)
            in  (r,w,Just m)
        where aux :: [Move] -> Rating -> Maybe Winner -> Move -> (Rating, Maybe Winner, Move)
              aux [] bestR bestW bestM = (bestR, bestW, bestM)
              aux (m:ms) bestR bestW bestM = 
                let (r, w, _) = goodMove (fromMaybe ((One, ([4,4,4,4,4,4,0], [0,4,4,4,4,4,0]))) (makeMove g m)) (d-1)
                in  case w of 
                    Just (Won p) -> (r, w, m)
                    _ ->  if p == One 
                            then (if r > bestR then aux ms r w m else aux ms bestR bestW bestM)
                            else (if r > bestR then aux ms r w m else aux ms bestR bestW bestM)

whoWillWinErrorChecked :: Game -> Either String Winner
whoWillWinErrorChecked game = do
    validateGame game
    Right (whoWillWin game)

bestMoveErrorChecked :: Game -> Either String (Maybe Move)
bestMoveErrorChecked game = do
    validateGame game
    Right (bestMove game)

bestMoveWithOutcomeErrorChecked :: Game -> Either String (Winner, Maybe Move)
bestMoveWithOutcomeErrorChecked game = do
    validateGame game
    Right (bestMoveWithOutcome game)

rateGameErrorChecked :: Game -> Either String Rating
rateGameErrorChecked game = do
    validateGame game
    Right (rateGame game)

goodMoveErrorChecked :: Game -> Int -> Either String (Rating, Maybe Winner, Maybe Move)
goodMoveErrorChecked game depth = do
    validateGame game
    if depth < 0
        then Left "Depth must be nonnegative."
        else Right (goodMove game depth)
