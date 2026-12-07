module Main where
import Mancala
import Solve
import GameIO
import Data.List (intercalate)
import Data.List.Split (splitOn)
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
    [ Option ['w'] ["winner"] (NoArg Winner) "Print out best move using exhaustive search with no cut off"
    , Option ['h'] ["help"] (NoArg Help) "Print usage information and exit."
    , Option ['v'] ["verbose"] (NoArg Verbose) "Verbosity"
    , Option ['i'] ["interactive"] (NoArg Interactive) "Start a game against the computer, may or may not use the file in progress"
    , Option ['m'] ["move"] (ReqArg InputMove "<num>") "Moves and prints the resulting board"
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

dispatch :: [Flag] -> [String] -> [String] -> IO ()
dispatch flags inputs errors
    | Help `elem` flags
    || not (null errors) = printHelp errors
    | Winner `elem` flags = printBestMove flags inputs
    | any isMove flags = doMove flags inputs 
    | Interactive `elem` flags = interactiveGame flags inputs -- Starts an interactive game, uses a game file if provided
    | otherwise = doGoodMove flags inputs -- Default behavior, outputs a "good" move using a reasonable cutoff depth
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
    let modifiedGame = makeMove game move
    case modifiedGame of 
        Nothing -> putStrLn "Invalid Input Move Provided!"
        Just (modifiedGame) -> 
            if Verbose `elem` flags then 
                putStrLn $ showGame $ modifiedGame
            else
                putStrLn $ prettyPrint modifiedGame

doGoodMove :: [Flag] -> [String] -> IO ()
doGoodMove flags inputs = 
    putStrLn "A pretty good move"
    
interactiveGame :: [Flag] -> [String] -> IO ()
interactiveGame flags inputs = do 
    game <- getGame flags
    let depth = getDepth flags
    putStrLn "Game interacted with"
    case depth of
        Nothing -> do
            selectedMove <- (askForMove game)
            let yourMoveGame = makeMove game selectedMove
            case yourMoveGame of 
                Nothing -> putStrLn "Invalid move input"
                Just yourMoveGame ->
                    case checkWinner yourMoveGame of
                        Nothing -> do
                            -- Now the bot moves
                            case bestMove yourMoveGame of
                                Nothing -> putStrLn "No best move for bot"
                                Just botMove -> do
                                    putStrLn ("The bot chose to go on " ++ show botMove)
                                    case makeMove yourMoveGame botMove of
                                        Nothing -> putStrLn "Invalid bot move"
                                        Just botMoveGame -> do
                                            putStrLn ("The board is now" ++ prettyPrint botMoveGame)
                                            case checkWinner botMoveGame of
                                                Nothing -> interactiveGame flags inputs
                                                Just winner -> putStrLn ("Player" ++ (show winner) ++ " won with final board state" ++ prettyPrint yourMoveGame)
                                                    
                            
                        Just winner -> putStrLn ("Player" ++ (show winner) ++ " won with final board state" ++ prettyPrint yourMoveGame)
            putStrLn " "
        Just num -> do
            selectedMove <- askForMove game
            putStrLn " jfdskljfdskl "

askForMove :: Game -> IO Int
askForMove game = do
    putStrLn "The current game state is below."
    putStrLn $ prettyPrint $ game
    putStr "Please enter a move: "
    move <- getLine
    return (read move)
    --if ( move) `notElem` (legalMoves game) then
    --    askForMove game
    --else
    --    return move

-- Allows us to set a default game when one isn't provided.
getGame :: [Flag] -> IO Game
getGame [] = loadGame "testGames/defaultGame.txt"
getGame (File str:_) = loadGame str
getGame (_:flags) = getGame flags

-- Dispatch guarantees that flags contains a move 
getMove :: [Flag] -> Int
getMove [] = error "No move found?"
getMove (InputMove str:_) = read str
getMove (_:flags) = getMove flags

getDepth :: [Flag] -> Maybe Int
getDepth [] = Nothing
getDepth (Depth str:_) = read str
getDepth (_:flags) = getDepth flags

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "Fortunes [options] [file]" options)