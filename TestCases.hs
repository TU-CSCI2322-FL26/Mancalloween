module TestCases where

import Mancala
import GameIO
import Solve
import Data.Either (isLeft)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (openTempFile, hClose)

-- Normal starting game
game1 :: Game
game1 = (One, ([4,4,4,4,4,4,0], [0,4,4,4,4,4,4]))

-- Player 1 has some empty wells
game2 :: Game
game2 = (One, ([4,0,2,0,3,0,0], [0,4,4,4,4,4,4]))

-- Player 2 has some empty wells
game3 :: Game
game3 = (Two, ([4,4,4,4,4,4,0], [0,0,2,0,3,0,1]))

-- Player 1 has won
game4 :: Game
game4 = (One, ([0,0,0,0,0,0,30], [5,0,0,0,0,0,0]))

-- Player 2 has won
game5 :: Game
game5 = (Two, ([0,0,0,0,0,0,10], [25,0,0,0,0,0,0]))

-- Draw
game6 :: Game
game6 = (One, ([0,0,0,0,0,0,24], [24,0,0,0,0,0,0]))

-- Player 1 captures marbles
game7 :: Game
game7 = (One, ([1,0,0,0,2,0,0], [0,4,4,4,4,4,4]))

-- Player 1 gets an extra turn
game8 :: Game
game8 = (One, ([4,4,4,4,4,1,0], [0,4,4,4,4,4,4]))

-- Player 2 captures marbles
game9 :: Game
game9 = (Two, ([4,4,4,4,4,4,0], [0,0,0,0,0,1,1]))

-- p2 gets another turn
game10 :: Game
game10 = (Two, ([4,4,4,4,4,4,0], [0,1,4,4,4,4,4]))

-- p1 force win
game11 :: Game
game11 = (One, ([0,0,0,0,0,1,10], [0,1,0,0,0,0,1]))

-- p2 force win
game12 :: Game
game12 = (Two, ([1,0,0,0,0,0,1], [10,1,0,0,0,0,0]))

-- Regression case: opponent's wells are empty
game13 :: Game
game13 = (One, ([0,0,0,0,0,0,25], [20,1,2,3,4,5,6]))

game14 :: Game
game14 = (One, ([1,0,0,2,1,0,19], [22,0,0,0,1,0,2]))

-- Strings for testing readGame
string1 :: String
string1 = "One\n4,4,4,4,4,4,0\n0,4,4,4,4,4,4"

string2 :: String
string2 = "Two\n4,4,4,4,4,4,0\n0,0,2,0,3,0,1"

string3 :: String
string3 = "One\n0,0,0,0,0,0,30\n5,0,0,0,0,0,0"

-- Compare actual and expected results
checkTest :: (Eq a, Show a) => String -> a -> a -> IO ()
checkTest name actual expected =
    if actual == expected
    then putStrLn (name ++ ": PASS")
    else putStrLn (name ++ ": FAIL\n  Expected: " ++ show expected ++ "\n  Got: " ++ show actual)

-- Find winner after making a move
winnerAfter :: Game -> Move -> Maybe Winner
winnerAfter game move =
    case makeMove game move of
        Nothing -> Nothing
        Just newGame -> checkWinner newGame

-- Run all tests
testAll :: IO ()
testAll = do
    putStrLn "\n--- LEGAL MOVES ---"
    checkTest "Legal Moves 1" (legalMoves game1) [0,1,2,3,4,5]
    checkTest "Legal Moves 2" (legalMoves game2) [0,2,4]
    checkTest "Legal Moves 3" (legalMoves game3) [2,4,6]

    putStrLn "\n--- CHECK WINNER ---"
    checkTest "Ongoing Game" (checkWinner game1) Nothing
    checkTest "Player 1 Wins" (checkWinner game4) (Just (Won One))
    checkTest "Player 2 Wins" (checkWinner game5) (Just (Won Two))
    checkTest "Draw" (checkWinner game6) (Just Draw)
    checkTest "Current Player Empty" (checkWinner game13) (Just (Won Two))

    putStrLn "\n--- MAKE MOVE ---"
    checkTest "Normal Move" (makeMove game1 0)
        (Just (Two, ([0,5,5,5,5,4,0], [0,4,4,4,4,4,4])))

    checkTest "Illegal Move" (makeMove game2 1)
        Nothing

    checkTest "Player 1 Capture" (makeMove game7 0)
        (Just (Two, ([0,0,0,0,2,0,5], [0,4,0,4,4,4,4])))

    checkTest "Player 1 Extra Turn" (makeMove game8 5)
        (Just (One, ([4,4,4,4,4,0,1], [0,4,4,4,4,4,4])))

    checkTest "Player 2 Capture" (makeMove game9 5)
        (Just (One, ([4,4,4,0,4,4,0], [5,0,0,0,0,0,1])))

    checkTest "Player 2 Extra Turn" (makeMove game10 1)
        (Just (Two, ([4,4,4,4,4,4,0], [1,0,4,4,4,4,4])))

    putStrLn "\n--- FUTURE WINNERS ---"
    checkTest "Player 1 Forced Win" (winnerAfter game11 5)
        (Just (Won One))

    checkTest "Player 2 Forced Win" (winnerAfter game12 1)
        (Just (Won Two))

    putStrLn "\n--- BEST MOVE CANDIDATES ---"
    checkTest "Player 1 Only Move" (legalMoves game11) [5]
    checkTest "Player 2 Only Move" (legalMoves game12) [1]

    putStrLn "\n--- STRING CONVERSIONS ---"
    checkTest "Read Game 1" (readGame string1) (Right game1)
    checkTest "Read Game 2" (readGame string2) (Right game3)
    checkTest "Read Game 3" (readGame string3) (Right game4)

    checkTest "Show Game 1" (showGame game1) (Right string1)
    checkTest "Show Game 2" (showGame game3) (Right string2)

    checkTest "String Round Trip"
        (showGame game7 >>= readGame) (Right game7)

    putStrLn "\n--- WHO WILL WIN ---"
    checkTest "Player 1 Forced Win" (whoWillWin game11)
        (Right (Won One))

    checkTest "Player 2 Forced Win" (whoWillWin game12)
        (Right (Won Two))

    checkTest "Multiple Possible Outcomes" (whoWillWin game14)
        (Right (Won One))

    checkTest "Already Won" (whoWillWin game4)
        (Right (Won One))

    checkTest "Already Draw" (whoWillWin game6)
        (Right Draw)

    putStrLn "\n--- BEST MOVE ---"
    checkTest "Player 1 Best Move" (bestMove game11)
        (Right (Just 5))

    checkTest "Player 2 Best Move" (bestMove game12)
        (Right (Just 1))

    checkTest "Multiple Possible Moves" (bestMove game14)
        (Right (Just 4))

    checkTest "Game Already Finished" (bestMove game4)
        (Right Nothing)

    putStrLn "\n--- BEST MOVE WITH OUTCOME ---"
    checkTest "Player 1 Winning Move" (bestMoveWithOutcome game11)
        (Right (Won One, Just 5))

    checkTest "Player 2 Winning Move" (bestMoveWithOutcome game12)
        (Right (Won Two, Just 1))

    checkTest "Best Winning Strategy" (bestMoveWithOutcome game14)
        (Right (Won One, Just 4))

    checkTest "Finished Game Outcome" (bestMoveWithOutcome game4)
        (Right (Won One, Nothing))

    putStrLn "\n--- UPDATED FUNCTIONS ---"

    checkTest "Skip Player 2 Store"
        (advance One (Two, 1)) (Just (One, 0))

    checkTest "Skip Player 1 Store"
        (advance Two (One, 5)) (Just (Two, 6))

    checkTest "Increment Tile"
        (incAt [4,4,4,4,4,4,0] 2)
        (Just [4,4,5,4,4,4,0])


    putStrLn "\n--- BOARD VALIDATION ---"
    checkTest "Valid Board" (validate game1) (Right ())
    checkTest "Valid Game Boolean" (validGame game1) True
    checkTest "Short Board Rejected"
        (isLeft (validate (One, ([1,2], [0,4,4,4,4,4,4])))) True
    checkTest "Negative Marbles Rejected"
        (isLeft (validate (One, ([4,-1,4,4,4,4,0], [0,4,4,4,4,4,4])))) True
    checkTest "Total Overflow Rejected"
        (isLeft (validate (One, ([0,0,0,0,0,0,maxBound], [1,0,0,0,0,0,0])))) True
    checkTest "Invalid Game Boolean"
        (validGame (One, ([1,2], [0,4,4,4,4,4,4]))) False

    putStrLn "\n--- SAFE TILE OPERATIONS ---"
    checkTest "Read Valid Tile" (getTile (One, 2) (snd game1)) (Just 4)
    checkTest "Read Negative Index" (getTile (One, -1) (snd game1)) (Nothing :: Maybe Tile)
    checkTest "Read Too Large Index" (getTile (Two, 7) (snd game1)) (Nothing :: Maybe Tile)
    checkTest "Update Valid Index" (updateTile [4,4,4] 1 9) (Just [4,9,4])
    checkTest "Update Invalid Index" (updateTile [4,4,4] 5 9) (Nothing :: Maybe [Tile])
    checkTest "Reject Negative Replacement" (updateTile [4,4,4] 1 (-2)) (Nothing :: Maybe [Tile])
    checkTest "Set Tile" (setTile (One, 2) 7 (snd game1))
        (Just ([4,4,7,4,4,4,0], [0,4,4,4,4,4,4]))
    checkTest "Set Invalid Position" (setTile (One, 7) 4 (snd game1))
        (Nothing :: Maybe Board)
    checkTest "Next Position" (nextPosition (One, 6)) (Just (Two, 6))
    checkTest "Invalid Next Position" (nextPosition (Two, -1)) (Nothing :: Maybe Position)
    checkTest "Invalid Advance" (advance One (Two, 7)) (Nothing :: Maybe Position)
    checkTest "Increment Negative Index" (incAt [4,4,4] (-1)) (Nothing :: Maybe [Tile])
    checkTest "Increment Past End" (incAt [4,4,4] 3) (Nothing :: Maybe [Tile])
    checkTest "Increment Overflow" (incAt [maxBound] 0) (Nothing :: Maybe [Tile])
    checkTest "Add Marble" (addMarble (One, 0) (snd game1))
        (Just ([5,4,4,4,4,4,0], [0,4,4,4,4,4,4]))
    checkTest "Sow Zero Marbles" (sow One (One, 0) 0 (snd game1))
        (Just (snd game1, (One, 0)))
    checkTest "Reject Negative Sowing" (sow One (One, 0) (-1) (snd game1))
        (Nothing :: Maybe (Board, Position))
    checkTest "Reject Invalid Sow Position" (sow One (One, 8) 1 (snd game1))
        (Nothing :: Maybe (Board, Position))

    putStrLn "\n--- CHECKED WINNERS AND MOVES ---"
    checkTest "Checked Ongoing Game" (checkWinnerTester game1) (Right Nothing)
    checkTest "Checked Winner" (checkWinnerTester game4) (Right (Just (Won One)))
    checkTest "Checked Winner Invalid Board"
        (isLeft (checkWinnerTester (One, ([1,2], [0,4,4,4,4,4,4])))) True
    checkTest "Checked Score" (evalScoresForWinnerTester game6) (Right Draw)
    checkTest "Checked Score Invalid Board"
        (isLeft (evalScoresForWinnerTester (One, ([], [])))) True
    checkTest "Legal Moves Invalid Board"
        (isLeft (legalMovesTester (One, ([1,2], [0,4,4,4,4,4,4])))) True
    checkTest "No Moves After Game Over" (legalMoves game4) []
    checkTest "Move From Finished Game" (makeMove game4 0) Nothing
    checkTest "Move Negative Pit" (makeMove game1 (-1)) Nothing
    checkTest "Move Store" (makeMove game1 6) Nothing
    checkTest "Invalid Game Move"
        (makeMove (One, ([1], [0,4,4,4,4,4,4])) 0) Nothing
    checkTest "Checked Illegal Move" (makeMoveTester game2 1)
        (Left "Illegal move: 1")
    checkTest "Checked Finished Game" (makeMoveTester game4 0)
        (Left "The game is already over.")
    checkTest "Checked Move Invalid Board"
        (isLeft (makeMoveTester (One, ([1], [0,4,4,4,4,4,4])) 0)) True
    checkTest "Checked Normal Move" (makeMoveTester game1 0)
        (Right (Two, ([0,5,5,5,5,4,0], [0,4,4,4,4,4,4])))

    putStrLn "\n--- STRING AND DISPLAY ERRORS ---"
    checkTest "Reject Unknown Player"
        (isLeft (readGame "Three\n4,4,4,4,4,4,0\n0,4,4,4,4,4,4")) True
    checkTest "Reject Non-number"
        (isLeft (readGame "One\n4,x,4,4,4,4,0\n0,4,4,4,4,4,4")) True
    checkTest "Reject Missing Row" (isLeft (readGame "One\n4,4,4,4,4,4,0")) True
    checkTest "Reject Negative String Marble"
        (isLeft (readGame "One\n4,-1,4,4,4,4,0\n0,4,4,4,4,4,4")) True
    checkTest "Show Invalid Board"
        (isLeft (showGame (One, ([4], [0,4,4,4,4,4,4])))) True
    checkTest "Pretty Rows Empty" (prettyPrintRows [] []) (Right ("", ""))
    checkTest "Pretty Rows Mismatched"
        (prettyPrintRows [1,2] [3]) (Left "Inputs are of unequal length!")
    checkTest "Pretty Rows Padding"
        (prettyPrintRows [1,20] [10,2]) (Right (" 1, 20, ", "10,  2, "))
    checkTest "Pretty Print Valid"
        (either (const False) (\s -> length s > 0) (prettyPrint game1)) True
    checkTest "Pretty Print Invalid"
        (isLeft (prettyPrint (One, ([4], [0,4,4,4,4,4,4])))) True

    putStrLn "\n--- SOLVER AND RATING ERRORS ---"
    checkTest "Solver Rejects Invalid Board"
        (isLeft (whoWillWin (One, ([1], [0,4,4,4,4,4,4])))) True
    checkTest "Best Move Rejects Invalid Board"
        (isLeft (bestMove (One, ([1], [0,4,4,4,4,4,4])))) True
    checkTest "Outcome Rejects Invalid Board"
        (isLeft (bestMoveWithOutcome (One, ([1], [0,4,4,4,4,4,4])))) True
    checkTest "Rating Initial Game" (rateGame game1) (Right 0)
    checkTest "Rating Player One Victory" (rateGame game4) (Right 50)
    checkTest "Rating Player Two Victory" (rateGame game5) (Right (-30))
    checkTest "Rating Invalid Board"
        (isLeft (rateGame (One, ([1,2], [0,4,4,4,4,4,4])))) True

    putStrLn "\n--- FILE INPUT/OUTPUT ---"
    tempDir <- getTemporaryDirectory
    (tempPath, tempHandle) <- openTempFile tempDir "mancala-test.txt"
    hClose tempHandle
    writeResult <- writeGame game1 tempPath
    checkTest "Write Valid Game" writeResult (Right ())
    readResult <- loadGame tempPath
    checkTest "Load Written Game" readResult (Right game1)
    removeFile tempPath
    invalidWrite <- writeGame (One, ([1], [])) ""
    checkTest "Write Invalid Game" (isLeft invalidWrite) True
    missingRead <- loadGame ""
    checkTest "Load Missing File" (isLeft missingRead) True

    putStrLn "\n--- ALL TESTS COMPLETED ---"
