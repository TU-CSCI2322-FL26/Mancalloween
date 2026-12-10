module Mancala where

import Data.Maybe
import Data.Hashable (Hashable(..))

type Game = (Player, Board) --Player whose turn it is
type Board = ([Tile], [Tile])
--fst is Player 1's side, of form [Man,  ... , Cala]
--snd is Player 2's side, of form [Cala, ... , Man]
data Player = One | Two deriving (Show, Eq, Ord)
instance Hashable Player where
    hashWithSalt salt One = hashWithSalt salt (0 :: Int)
    hashWithSalt salt Two = hashWithSalt salt (1 :: Int)

data Winner = Won Player | Draw deriving (Show, Eq)
type Tile = Int -- # of marbles in tile
type Move = Int -- index of Man moved on

type Position = (Player, Int)

checkWinner :: Game -> Maybe Winner
checkWinner g = if gameIsOver g then Just $ evalScoresForWinner g else Nothing

--returns True if game is over
gameIsOver :: Game -> Bool
gameIsOver (One, (p,_)) = all (== 0) (take 6 p)
gameIsOver (Two, (_,p)) = all (== 0) (drop 1 p)

evalScoresForWinner :: Game -> Winner
evalScoresForWinner (_, (p1, p2)) = aux (sum p1) (sum p2)
  where
    aux s1 s2
      | s1 == s2 = Draw
      | s1 > s2 = Won One
      | otherwise = Won Two

-- Update tile at index
updateTile :: [Tile] -> Int -> Int -> [Tile]
updateTile [] _ _ = []
updateTile (x:xs) 0 value = value : xs
updateTile (x:xs) index value =
    x : updateTile xs (index - 1) value

-- Get num marbles at position
getTile :: Position -> Board -> Int
getTile (One, i) (p1, p2) = p1 !! i
getTile (Two, i) (p1, p2) = p2 !! i

-- Change num marbles at position
setTile :: Position -> Int -> Board -> Board
setTile (One, i) value (p1, p2) =
    (updateTile p1 i value, p2)
setTile (Two, i) value (p1, p2) =
    (p1, updateTile p2 i value)

otherPlayer :: Player -> Player
otherPlayer One = Two
otherPlayer Two = One

-- calas for each player
storeIndex :: Player -> Int
storeIndex One = 6
storeIndex Two = 0

-- Find the next position on board
nextPosition :: Position -> Position
nextPosition (One, 6) = (Two, 6)
nextPosition (One, i) = (One, i + 1)
nextPosition (Two, 0) = (One, 0)
nextPosition (Two, i) = (Two, i - 1)

-- Skip the opponent Cala and keep going
advance :: Player -> Position -> Position
advance One (Two, 1) = (One, 0)
advance Two (One, 5) = (Two, 6)
advance _ pos = nextPosition pos

incAt :: [Tile] -> Int -> [Tile]
incAt [] _ = []
incAt (x:xs) 0 = (x + 1) : xs
incAt (x:xs) index = x : incAt xs (index - 1)

incTile :: Position -> Board -> Board
incTile (One, i) (p1, p2) = (incAt p1 i, p2)
incTile (Two, i) (p1, p2) = (p1, incAt p2 i)

addMarble :: Position -> Board -> Board
addMarble = incTile

sow :: Player -> Position -> Int -> Board -> (Board, Position)
sow _ pos 0 board = (board, pos)
sow player pos marbles board =
    let next = advance player pos
        newBoard = incTile next board
    in sow player next (marbles - 1) newBoard

-- special move
capture :: Player -> Position -> Board -> Board 
capture player pos@(side, i) board 
     | (side /= player)
     || (i == storeIndex player)
     || (getTile pos board /= 1)
     || (getTile opposite board == 0) = board 
     | otherwise = 
        let amount = 1 + getTile opposite board
            cleared = setTile pos 0
                      (setTile opposite 0 board)
            store = (player, storeIndex player)
        in setTile store
             (getTile store cleared + amount) cleared
    where
        opposite = case player of
            One -> (Two, i + 1)
            Two -> (One, i - 1)

makeMove :: Game -> Move -> Maybe Game
makeMove (player, board) move
    | not $ move `elem` (legalMoves (player, board)) = Nothing
    | otherwise =
        let start = (player, move)
            -- pick up marbles
            marbles = getTile start board
            -- Eempty pit
            emptyBoard = setTile start 0 board
            -- move marbles
            (newBoard, lastPos) =
                sow player start marbles emptyBoard
            -- capture
            finalBoard = capture player lastPos newBoard
            -- next moveman
            nextPlayer =
                if lastPos == (player, storeIndex player)
                then player
                else otherPlayer player
        in Just (nextPlayer, finalBoard)

-- Returns the list containing the indices of legal moves.
-- Does not check whether a board configuration is valid.
-- Note that these indices correspond to the list of tiles that for a particular player's side,
-- not to the board in general. 
-- Examples: 
-- legalMoves (One, ([-5000, 003 ,0, 52000, 2, 8, 7432], [34322, 0, -01, 300, 8, 123, 3])) = [1, 3, 4, 5]
-- legalMoves (Two, ([-5000, 003 ,0, 52000, 2, 8, 7432], [34322, 0, -01, 300, 8, 123, 3])) = [3, 4, 5, 6]
legalMoves :: Game -> [Move]
legalMoves (One, (p1Tiles, _)) = indicesOfValid 0 (init p1Tiles)
legalMoves (Two, (_, p2Tiles)) = map (\i -> i+1) (indicesOfValid 0 (drop 1 p2Tiles)) -- The map fixes the offset cause by dropping the first element

indicesOfValid :: Int -> [Int] -> [Int]
indicesOfValid index [] = []
indicesOfValid index (x:xs) = if x > 0 then index:(indicesOfValid (index+1) xs) else (indicesOfValid (index+1) xs)

validateGame :: Game -> Either String ()
validateGame (_, (p1, p2))
    | length p1 /= 7 || length p2 /= 7 =
        Left "Each player needs exactly seven tiles."
    | any (< 0) (p1 ++ p2) =
        Left "Marble counts cannot be negative."
    | sum (map toInteger (p1 ++ p2)) > toInteger (maxBound :: Int) `div` 2 =
        Left "Too many marbles for safe Int arithmetic."
    | otherwise = Right ()

checkWinnerErrorChecked :: Game -> Either String (Maybe Winner)
checkWinnerErrorChecked game = do
    validateGame game
    Right (checkWinner game)

legalMovesErrorChecked :: Game -> Either String [Move]
legalMovesErrorChecked game = do
    validateGame game
    Right (legalMoves game)

getTileErrorChecked :: Position -> Game -> Either String Tile
getTileErrorChecked pos@(_, i) game@(_, board) = do
    validateGame game
    if i < 0 || i > 6
        then Left ("Tile index out of range: " ++ show i)
        else Right (getTile pos board)

makeMoveErrorChecked :: Game -> Move -> Either String Game
makeMoveErrorChecked game move = do
    validateGame game
    if gameIsOver game
        then Left "The game is already over."
        else case makeMove game move of
            Nothing -> Left ("Illegal move: " ++ show move)
            Just nextGame -> Right nextGame
