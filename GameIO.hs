module GameIO where
import Mancala
import Solve
import Data.List (intercalate)
import Data.List.Split (splitOn)
import Debug.Trace
import Data.Char (toLower)
import Text.Read (readMaybe)
import Control.Exception (IOException, try, evaluate)

-- Prints a game
-- Example Usage:
-- putStrLn $ prettyPrint (One, ([-5000, 003 ,4, 52000, 2, 8, 7], [32, 0, -01, 300, 2, 1, 3]))
-- putStrLn $ prettyPrint (One, ([-5000, 003 ,0, 52000, 2, 8, 7432], [34322, 0, -01, 300, 8, 123, 3]))
prettyPrint :: Game -> String
prettyPrint (turn, board@(b:bs, t:ts))
    | length (b:bs) /= length (t:ts) = "Inputs are of unequal length!"
    | length (b:bs) == 1 || length (t:ts) == 1 = "This board is only made of Calas!"
    | otherwise = ("Player " ++ show turn ++ " to move!\n" ++ topRow ++ "\n" ++ centerRow ++ "\n" ++ bottomRow)
    where
        calaR = show $ last $ b:bs
        calaL = show $ t
        pad = [' ' | char <- calaL]

        bottomRow = pad ++ " |" ++ (init . init $ snd rows) ++ "| "
        topRow = pad ++ " |" ++ (init . init $ fst rows) ++ "| "

        rows = prettyPrintRows (drop 1 $ snd board) (init $ fst board)
        centerRow = 
            calaL ++ " |" ++ 
            [' ' | _ <- [1..((length $ fst $ rows)-2)]] ++ 
            "| " ++ calaR
prettyPrint (turn, (_, _)) = "Player " ++ show turn ++ " to move, but at least one row of the board is empty!"
-- Takes in two lists of tiles and returns the string representations of the bottom and top rows (in that order)
-- Ensures pretty printing works with multidigit numbers
prettyPrintRows :: [Tile] -> [Tile] -> (String, String)
prettyPrintRows [] [] = ("", "")
prettyPrintRows bottom@(b:bs) top@(t:ts)
    | length top /= length bottom = error "Inputs are of unequal length!"
    | otherwise = (bStr ++ ", " ++ fst recurse, tStr ++ ", " ++ snd recurse)
        where
            bStr = [' ' | _ <- [1..(maxIntLength - (length $ show b))]] ++ show b
            tStr = [' ' | _ <- [1..(maxIntLength - (length $ show t))]] ++ show t
            maxIntLength = max (length $ show b) (length $ show t)
            recurse = prettyPrintRows bs ts


-- Game file format example:
--One                   <- Player to move
--2,1,3,4,5,1,6           <- PLayer1 Rows [Man, ... , Cala]
--6,4,7,2,1,1,0           <- Player2 Rows [Cala, ..., Man]

readGame :: String -> Game
readGame gameStr = (player, (r1, r2))
    where 
        [p, p1Rows, p2Rows] = lines gameStr
        player = if p == "One" then One else Two
        r1 = map (\e -> read e) (splitOn "," p1Rows)
        r2 = map (\e -> read e) (splitOn "," p2Rows)

-- Corrected for Sprint 3
showGame :: Game -> String
showGame (player, (p1Rows, p2Rows)) = show player ++ "\n" ++ l1 ++ "\n" ++ l2
    where
        --Drops and inits used to remove "[" and "]".
        l1 = drop 1 $ init $ show p1Rows
        l2 = drop 1 $ init $ show p2Rows

writeGame :: Game -> FilePath -> IO ()
writeGame game filePath = do
    let gameStr = showGame game
    writeFile filePath gameStr

loadGame :: FilePath -> IO Game
loadGame filePath = do
    gameStr <- readFile filePath
    let game = readGame gameStr
    return game

-- Dummy/Placeholder function for goodMove to test compilation
--goodMove :: Game -> Int -> (Int, Maybe Winner, Maybe Move)
--goodMove game depth = (99, Just Draw, Just 99)

putGoodMove :: Game -> Int -> IO()
putGoodMove game@(player, _) depth =
    do 
        let opponent = otherPlayer player
        let (rating, outcome, aGoodMove) = goodMove game depth
        let printOutcome =
                case aGoodMove of
                    Just _ ->
                        case outcome of
                            Nothing -> ", which yields an optimal rating of " ++ show rating ++ ". The move doesn't lead to a definite winner or draw."
                            Just (Won winner)
                                | winner == player -> ", which forces a win!"
                                | winner == opponent -> ", but you'll lose anyways."
                            Just (Draw) -> ". This move forces a draw."
                    Nothing ->
                        case outcome of
                            Nothing -> "did something unexpected. This game should have an outcome, but we can't find one."
                            Just (Won winner)
                                | winner == player -> "won!"
                                | winner == opponent -> "lost. Sorry :("
                            Just (Draw) -> "drew."
        case aGoodMove of
            Nothing -> putStrLn ("No legal move found for the provided game, because you already " ++ printOutcome)
            Just move -> putStrLn ("The best move for player " ++ (map toLower (show player)) ++ " after evaluating the next " ++ show depth ++ " moves is " ++ show move ++ printOutcome)

putBestMove :: Game -> IO ()
putBestMove game = do
    let player = fst game
    let move = bestMove game
    case move of
        Nothing -> putStrLn "No best move found"
        Just move ->
            putStrLn ("Best move is player " ++ show player ++ " on " ++ (show move))

putBestMoveVerbose :: Game -> IO ()
putBestMoveVerbose game = do
    let player = fst game
    let (outcome, bestMove) = bestMoveWithOutcome game
    
    case bestMove of
        Nothing -> putStrLn "No best move found"
        Just move ->
            do   
                case outcome of
                    (Won winner) -> putStrLn ("Best move is player " ++ show player ++ " on " ++ (show move) ++ " to force a win for player " ++ (show winner))
                    (Draw) -> putStrLn ("Best move is player " ++ show player ++ " on " ++ (show move) ++ " to force a draw")

--
main :: IO ()
main = do
    putStr "File Path?: "
    filePath <- getLine
    game <- loadGame filePath
    putBestMove game 

readGameErrorChecked :: String -> Either String Game
readGameErrorChecked gameText =
    case lines gameText of
        [playerText, row1, row2] -> do
            player <- case playerText of
                "One" -> Right One
                "Two" -> Right Two
                _ -> Left "Player must be One or Two."
            p1 <- mapM parseTile (splitOn "," row1)
            p2 <- mapM parseTile (splitOn "," row2)
            let game = (player, (p1, p2))
            validateGame game
            Right game
        _ -> Left "Expected exactly three lines."
    where
        parseTile text =
            case readMaybe text :: Maybe Tile of
                Nothing -> Left ("Invalid marble count: " ++ text)
                Just count -> Right count

showGameErrorChecked :: Game -> Either String String
showGameErrorChecked game = do
    validateGame game
    Right (showGame game)

prettyPrintErrorChecked :: Game -> Either String String
prettyPrintErrorChecked game = do
    validateGame game
    Right (prettyPrint game)

loadGameErrorChecked :: FilePath -> IO (Either String Game)
loadGameErrorChecked path = do
    result <- try (do
        content <- readFile path
        _ <- evaluate (length content)
        return content) :: IO (Either IOException String)
    case result of
        Left err -> return (Left (show err))
        Right content -> return (readGameErrorChecked content)

writeGameErrorChecked :: Game -> FilePath -> IO (Either String ())
writeGameErrorChecked game path =
    case showGameErrorChecked game of
        Left message -> return (Left message)
        Right content -> do
            result <- try (writeFile path content) :: IO (Either IOException ())
            case result of
                Left err -> return (Left (show err))
                Right () -> return (Right ())
