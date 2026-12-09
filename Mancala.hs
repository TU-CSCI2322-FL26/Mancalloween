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

-- Check board shape and tile values before using the game engine.
validate :: Game -> Either String ()
validate (_, (p1, p2))
    | length p1 /= 7 || length p2 /= 7 =
        Left "Each player must have exactly 7 tiles (6 pits and 1 store)."
    | any (< 0) (p1 ++ p2) = Left "Marble counts cannot be negative."
    | sum (map toInteger (p1 ++ p2)) > toInteger (maxBound :: Int) =
        Left "Too many marbles for Int arithmetic."
    | otherwise = Right ()

validGame :: Game -> Bool
validGame game = case validate game of
    Left _ -> False
    Right () -> True

checkWinner :: Game -> Maybe Winner
checkWinner game
    | not (validGame game) = Nothing
    | gameIsOver game = Just (evalScoresForWinner game)
    | otherwise = Nothing

-- Returns True if game is over
gameIsOver :: Game -> Bool
gameIsOver game@(One, (p, _)) =
    validGame game && all (== 0) (take 6 p)
gameIsOver game@(Two, (_, p)) =
    validGame game && all (== 0) (drop 1 p)

checkWinnerTester :: Game -> Either String (Maybe Winner)
checkWinnerTester game = do
    validate game
    Right (checkWinner game)

evalScoresForWinner :: Game -> Winner
evalScoresForWinner (_, (p1, p2)) = aux (sum p1) (sum p2)
  where
    aux s1 s2
      | s1 == s2 = Draw
      | s1 > s2 = Won One
      | otherwise = Won Two

evalScoresForWinnerTester :: Game -> Either String Winner
evalScoresForWinnerTester game = do
    validate game
    Right (evalScoresForWinner game)

indexSafe :: [a] -> Int -> Maybe a
indexSafe _ i | i < 0 = Nothing
indexSafe xs i = case drop i xs of
    x:_ -> Just x
    [] -> Nothing

-- Update tile at index
updateTile :: [Tile] -> Int -> Tile -> Maybe [Tile]
updateTile _ i value | i < 0 || value < 0 = Nothing
updateTile [] _ _ = Nothing
updateTile (_:xs) 0 value = Just (value : xs)
updateTile (x:xs) i value = do
    rest <- updateTile xs (i - 1) value
    Just (x : rest)

-- Get num marbles at position
getTile :: Position -> Board -> Maybe Tile
getTile (One, i) (p1, _) = indexSafe p1 i
getTile (Two, i) (_, p2) = indexSafe p2 i

-- Safe lookup for untrusted indices.
getTileSafe :: Position -> Board -> Maybe Tile
getTileSafe (One, i) (p1, _) = indexSafe p1 i
getTileSafe (Two, i) (_, p2) = indexSafe p2 i

-- Change num marbles at position
setTile :: Position -> Tile -> Board -> Maybe Board
setTile (One, i) value (p1, p2) = do
    updated <- updateTile p1 i value
    Just (updated, p2)
setTile (Two, i) value (p1, p2) = do
    updated <- updateTile p2 i value
    Just (p1, updated)

otherPlayer :: Player -> Player
otherPlayer One = Two
otherPlayer Two = One

-- calas for each player
storeIndex :: Player -> Int
storeIndex One = 6
storeIndex Two = 0

-- Find the next position on board
nextPosition :: Position -> Maybe Position
nextPosition (One, 6) = Just (Two, 6)
nextPosition (One, i) | i >= 0 && i < 6 = Just (One, i + 1)
nextPosition (Two, 0) = Just (One, 0)
nextPosition (Two, i) | i > 0 && i <= 6 = Just (Two, i - 1)
nextPosition _ = Nothing

-- Skip the opponent Cala and keep going
advance :: Player -> Position -> Maybe Position
advance One (Two, 1) = Just (One, 0)
advance Two (One, 5) = Just (Two, 6)
advance _ pos = nextPosition pos

incAt :: [Tile] -> Int -> Maybe [Tile]
incAt _ i | i < 0 = Nothing
incAt [] _ = Nothing
incAt (x:xs) 0
    | x < 0 || x == maxBound = Nothing
    | otherwise = Just ((x + 1) : xs)
incAt (x:xs) i = do
    rest <- incAt xs (i - 1)
    Just (x : rest)

incTile :: Position -> Board -> Maybe Board
incTile (One, i) (p1, p2) = do
    updated <- incAt p1 i
    Just (updated, p2)
incTile (Two, i) (p1, p2) = do
    updated <- incAt p2 i
    Just (p1, updated)

addMarble :: Position -> Board -> Maybe Board
addMarble = incTile

sow :: Player -> Position -> Int -> Board -> Maybe (Board, Position)
sow player pos marbles board
    | not (validGame (player, board)) || marbles < 0 = Nothing
    | sum (map toInteger (fst board ++ snd board)) + toInteger marbles
        > toInteger (maxBound :: Int) = Nothing
    | otherwise = do
        _ <- getTile pos board
        go pos marbles board
    where
        go position 0 current = Just (current, position)
        go position remaining current = do
            next <- advance player position
            updated <- incTile next current
            go next (remaining - 1) updated

-- special move
capture :: Player -> Position -> Board -> Maybe Board
capture player pos@(side, i) board
    | not (validGame (player, board)) = Nothing
    | otherwise = do
        count <- getTile pos board
        if side /= player || i == storeIndex player || count /= 1
           then Just board
           else do
               let opposite = case player of
                       One -> (Two, i + 1)
                       Two -> (One, i - 1)
               oppositeCount <- getTile opposite board
               if oppositeCount == 0
                  then Just board
                  else do
                      cleared1 <- setTile opposite 0 board
                      cleared2 <- setTile pos 0 cleared1
                      let store = (player, storeIndex player)
                      currentStore <- getTile store cleared2
                      setTile store (currentStore + count + oppositeCount) cleared2

makeMoveTester :: Game -> Move -> Either String Game
makeMoveTester game@(player, board) move = do
    validate game
    case checkWinner game of
        Just _ -> Left "The game is already over."
        Nothing ->
            if move `notElem` legalMoves game
            then Left ("Illegal move: " ++ show move)
            else do
                let start = (player, move)
                marbles <- require "Could not read starting pit." (getTile start board)
                emptyBoard <- require "Could not empty starting pit." (setTile start 0 board)
                (newBoard, lastPos) <- require "Could not sow marbles." (sow player start marbles emptyBoard)
                finalBoard <- require "Could not capture marbles." (capture player lastPos newBoard)
                let nextPlayer = if lastPos == (player, storeIndex player)
                                 then player else otherPlayer player
                Right (nextPlayer, finalBoard)
    where
        require msg = maybe (Left msg) Right

-- do a move wit all the things
makeMove :: Game -> Move -> Maybe Game
makeMove game move = case makeMoveTester game move of
    Right nextGame -> Just nextGame
    Left _ -> Nothing

legalMovesTester :: Game -> Either String [Move]
legalMovesTester game = do
    validate game
    Right (legalMoves game)

-- Returns the list containing the indices of legal moves.
-- Does not check whether a board configuration is valid.
-- Note that these indices correspond to the list of tiles that for a particular player's side,
-- not to the board in general. 
-- Examples: 
-- legalMoves (One, ([-5000, 003 ,0, 52000, 2, 8, 7432], [34322, 0, -01, 300, 8, 123, 3])) = [1, 3, 4, 5]
-- legalMoves (Two, ([-5000, 003 ,0, 52000, 2, 8, 7432], [34322, 0, -01, 300, 8, 123, 3])) = [3, 4, 5, 6]
legalMoves :: Game -> [Move]
legalMoves game@(One, (p1, _))
    | not (validGame game) || checkWinner game /= Nothing = []
    | otherwise = indicesOfValid 0 (take 6 p1)
legalMoves game@(Two, (_, p2))
    | not (validGame game) || checkWinner game /= Nothing = []
    | otherwise = map (+ 1) (indicesOfValid 0 (drop 1 p2))

indicesOfValid :: Int -> [Int] -> [Int]
indicesOfValid _ [] = []
indicesOfValid index (x:xs)
    | x > 0 = index : indicesOfValid (index + 1) xs
    | otherwise = indicesOfValid (index + 1) xs