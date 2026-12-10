module Main where
import Mancala
import Solve
import GameIO hiding (main)
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Text.Read (readMaybe)
import Data.Maybe
import Debug.Trace
import System.Console.GetOpt
import System.Environment
import System.Exit

-- File
-- Winner
-- Depth
-- Help
-- InputMove
-- Verbose
-- Interactive

data Flag = Winner | Help | Verbose | Interactive | InputMove String | File String | Depth String deriving (Eq, Show)

options :: [OptDescr Flag]
options = 
    [ Option ['w'] ["winner"] (NoArg Winner) "Print the best move using exhaustive search with no cut off. (Overrides the depth flag)."
    , Option ['h'] ["help"] (NoArg Help) "Print usage information and exit."
    , Option ['v'] ["verbose"] (NoArg Verbose) "Enable verbose mode"
    , Option ['i'] ["interactive"] (NoArg Interactive) "Start a game against the computer, using an existing game file if provided."
    , Option ['m'] ["move"] (ReqArg InputMove "<num>") "Move and print the resulting board, using an existing game file if provided."
    , Option ['f'] ["file"] (ReqArg File "<fname>") "Get the file for default behavior"
    , Option ['d'] ["depth"] (ReqArg Depth "<depth>") "Specify cutoff depth for use with the move or interactive flag."
    ]

defaultDepth = 2

main :: IO ()
main = do
    args <- getArgs
    let (flags, inputs, errors) = getOpt Permute options args
    
    --putStrLn ("Opts Result: ")
    --putStrLn $ show $ flags
    --putStrLn ("Non Opts Result: ")
    --putStrLn $ show $ inputs
    --putStrLn ("Errors Result: ")
    --putStrLn $ show $ errors
    
    dispatch flags inputs errors

dispatch :: [Flag] -> [String] -> [String] -> IO ()
dispatch flags inputs errors
    | Help `elem` flags
    || not (null errors) = printHelp errors
    | Winner `elem` flags = printBestMove flags inputs
    | any isMove flags = doMove flags inputs 
    | Interactive `elem` flags = interactiveGame flags inputs -- Starts an interactive game, uses a game file if provided
    | otherwise = printGoodMove flags inputs -- Default behavior, outputs a "good" move using a reasonable cutoff depth
    where
        --hasMove = any isMove flags
        isMove (InputMove _) = True
        isMove _ = False

-- Handles behavior when the winner flag is provided
printBestMove :: [Flag] -> [String] -> IO ()
printBestMove flags inputs = do
    game <- getGame flags
    if Verbose `elem` flags then
        putBestMoveVerbose game
    else
        putBestMove game

-- Handles behavior when the move flag is provided
doMove :: [Flag] -> [String] -> IO ()
doMove flags inputs = do
    game <- getGame flags
    let move = getMove flags
    let modifiedGame = makeMoveErrorChecked game move
    case modifiedGame of
        Left msg -> putStrLn ("Invalid Input Move Provided! " ++ msg)
        Right modifiedGame ->
            if Verbose `elem` flags then 
                putStrLn $ showGame $ modifiedGame
            else
                putStrLn $ prettyPrint modifiedGame

printGoodMove :: [Flag] -> [String] -> IO () 
printGoodMove flags inputs = do
    game <- getGame flags
    let d = getDepth flags
    -- Adjust default depth here
    let (Just depth) = if d == Nothing then Just defaultDepth else d
    putStrLn ("Finding the best available move for depth: " ++ (show depth))
    putGoodMove game depth
    
interactiveGame :: [Flag] -> [String] -> IO ()
interactiveGame flags inputs = do 
    initialGame <- getGame flags
    let initialPlayer = fst initialGame

    doInteractiveStep flags initialGame (initialPlayer == Two)

doInteractiveStep :: [Flag] -> Game -> Bool -> IO ()
doInteractiveStep flags game isBotMove
    -- Print the winner if there is one. This also escapes the cycle of Samsara.
    | currentOutcome /= "No Winner Yet!" = do
        putStrLn $ prettyPrintMini $ game
        putStrLn currentOutcome
    | otherwise = do
        putStrLn $ prettyPrintMini game
        newMove <- getInteractiveMove flags game
        modifiedGame <- doInteractiveMove game newMove
        --putStrLn "Did one step!"
        -- Recurse and continue the game if there is no winner. Make sure that we switch whether it is the bot's turn next.
        doInteractiveStep flags modifiedGame (not isBotMove)
    where currentOutcome = checkWinnerInteractive game
    
-- Check that the game has not already been won
checkWinnerInteractive :: Game -> String
checkWinnerInteractive game = 
    case (checkWinner game) of
        Nothing -> "No Winner Yet!"
        Just (Won player) -> "Player " ++ (show player) ++ " has won!"
        Just Draw -> "It's a tie!"

askForMove :: Game -> IO Int
askForMove game = do
    let player = fst game
    putStrLn "Please enter a move: "
    input <- getLine
    let externalMove = readMaybe input
    case externalMove of 
        Nothing -> do
            putStrLn "Could not parse input. Choose a valid move 1-6 please!"
            askForMove game
        Just externalMove -> do
            let internalMove = (externalMove)-1 -- Move conversion for player One's side
            --return (internalMove)
            if (internalMove) `notElem` (legalMoves game) then do
                putStrLn "This move was not an option. Choose a valid move 1-6 please!"
                askForMove game
            else
                return internalMove

-- Get the next move to execute when it is the bot's turn
getInteractiveMove :: [Flag] -> Game -> IO Move
getInteractiveMove flags game@(Two, _)
    | getDepth flags /= Nothing = do
        let d = getDepth flags
        let (Just depth) = if d == Nothing then Just defaultDepth else d
        let (_, outcome, aGoodMove) = goodMove game (depth)
        case (aGoodMove) of 
            Nothing -> error "A good move could not be found"
            Just newMove -> do
                putStrLn ("The bot made the move: " ++ (show newMove))
                return newMove
    | otherwise = case (bestMove game) of
            Nothing -> error "No moves were possible"
            Just newMove -> do
                putStrLn ("The bot made the move: " ++ (show newMove))
                return newMove
-- Get the next next move to execute when it is the human's turn
getInteractiveMove flags game@(One, _) = do askForMove game

doInteractiveMove :: Game -> Move -> IO Game
doInteractiveMove game move = do
    let modifiedGame = makeMove game move
    case modifiedGame of
        Nothing -> error "An invalid move was made"
        Just modifiedGame -> return modifiedGame

-- Prints without telling which player's turn it is.
prettyPrintMini :: Game -> String
prettyPrintMini game = unlines $ tail $ lines $ prettyPrint $ game 
    


-- Allows us to set a default game when one isn't provided.
getGame :: [Flag] -> IO Game
getGame [] = loadChecked "testGames/defaultGame.txt"
getGame (File str:_) = loadChecked str
getGame (_:flags) = getGame flags

loadChecked :: FilePath -> IO Game
loadChecked path = do
    result <- loadGameErrorChecked path
    case result of
        Left msg -> die msg
        Right game -> return game

-- Dispatch guarantees that flags contains a move 
getMove :: [Flag] -> Int
getMove [] = error "No move found?"
getMove (InputMove str:_) = read str
getMove (_:flags) = getMove flags

getDepth :: [Flag] -> Maybe Int
getDepth [] = Nothing
getDepth (Depth str:_) 
    | (read str) >= 0 = Just (read str)
    | otherwise = error "Cannot evaluate with a depth less than 0."
getDepth (_:flags) = getDepth flags

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "Mancala [options] [file]" options)