module Main where
import Mancala
import Solve
import GameIO
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Debug.Trace
import System.Console.GetOpt
import System.Environment
import System.Exit

-- File
-- Winner
-- Depth
-- Help
-- Move
-- Verbose
-- Interactive

data Flag = Winner | Help | Verbose | Interactive | Move String | File String | Depth String deriving (Eq, Show)

options :: [OptDescr Flag]
options = 
    [ Option ['w'] ["winner"] (NoArg Winner) "Print out best move using exhaustive search with no cut off"
    , Option ['h'] ["help"] (NoArg Help) "Print usage information and exit."
    , Option ['v'] ["verbose"] (NoArg Verbose) "Verbosity"
    , Option ['i'] ["interactive"] (NoArg Interactive) "Start a game against the computer, may or may not use the file in progress"
    , Option ['m'] ["move"] (ReqArg Move "<num>") "Moves and prints the resulting board"
    , Option ['f'] ["file"] (ReqArg File "<fname>") "Gets the file for default behavior"
    , Option ['d'] ["depth"] (ReqArg Depth "<depth>") "Specify's non-default cutoff depth"
    ]
    
main :: IO ()
main = do
    args <- getArgs
    let (flags, inputs, errors) = getOpt Permute options args
    
    putStrLn ("Opts Result: ")
    putStrLn $ show $ flags
    --putStrLn ("Non Opts Result: ")
    --putStrLn $ show $ inputs
    --putStrLn ("Errors Result: ")
    --putStrLn $ show $ errors
    
    dispatch flags inputs errors

dispatch flags inputs errors
    | Help `elem` flags
    || not (null errors) = printHelp errors
    | Winner `elem` flags = printBestMove flags inputs
    | any isMove flags = doMove flags inputs 
    | Interactive `elem` flags = interactiveGame flags inputs -- Starts an interactive game, uses a game file if provided
    | otherwise = doGoodMove flags inputs -- Default behavior, outputs a "good" move using a reasonable cutoff depth
    where
        --hasMove = any isMove flags
        isMove (Move _) = True
        isMove _ = False


    
    --otherwise = printHelp errors
    --putStr "File Path?: "
    --filePath <- getLine
    --game <- loadGame filePath
    --putBestMove game 

-- Handles behavior when the winner flag is provided
printBestMove flags inputs = do
    game <- getGame flags
    putBestMove game

-- Handles behavior when the move flag is provided
doMove flags inputs = do
    putStrLn "I made a move"
    game <- getGame flags
    let move = getMove flags
    let modifiedGame = makeMove game move
    case modifiedGame of 
        Nothing -> putStrLn "Invalid Move Provided!"
        Just (modifiedGame) -> 
            if Verbose `elem` flags then 
                putStrLn $ showGame $ modifiedGame
            else
                putStrLn $ prettyPrint modifiedGame

doGoodMove flags inputs = 
    putStrLn "A pretty good move"
    

interactiveGame flags inputs = putStrLn "Game interacted with"

-- Allows us to set a default game when one isn't provided.
getGame :: [Flag] -> IO Game
getGame [] = loadGame "testGames/defaultGame.txt"
getGame (File str:_) = loadGame str
getGame (_:flags) = getGame flags

-- Dispatch guarantees that flags contains a move 
getMove :: [Flag] -> Int
getMove [] = error "No move found?"
getMove (Move str:_) = read str
getMove (_:flags) = getMove flags

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "Fortunes [options] [file]" options)