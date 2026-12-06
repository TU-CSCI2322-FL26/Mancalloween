module Main where
import Mancala
import Solve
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
    putStrLn ("Non Opts Result: ")
    putStrLn $ show $ inputs
    putStrLn ("Errors Result: ")
    putStrLn $ show $ errors
    
    dispatch flags inputs errors

dispatch flags input errors
    | Help `elem` flags
    || not (null errors) = printHelp errors
    | Winner `elem` flags = printBestMove
    | Move `elem` flags = makeMove flags inputs -- Moves and prints the result of the game to stdout
    | Interactive `elem` flags = interactiveGame flags inputs -- Starts an interactive game, uses a game file if provided
    | otherwise = printGoodMove -- Default behavior, outputs a "good" move using a reasonable cutoff depth


    
    --otherwise = printHelp errors
    --putStr "File Path?: "
    --filePath <- getLine
    --game <- loadGame filePath
    --putBestMove game 

printBestMove flags = putStrLn "This is the best move?"

makeMove flags inputs = putStrLn "I made a move"

interactiveGame flags inputs = putStrLn "Game interacted with"

printGoodMove = putStrLn "A pretty good move"

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "Fortunes [options] [file]" options)