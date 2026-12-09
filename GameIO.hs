module GameIO where
import Mancala
import Solve
import Data.List (intercalate)
import Text.Read (readMaybe)
import Control.Exception (try, evaluate, IOException, displayException)
import Data.List.Split (splitOn)

-- Prints a game
-- Example Usage:
-- putStrLn $ prettyPrint (One, ([-5000, 003 ,4, 52000, 2, 8, 7], [32, 0, -01, 300, 2, 1, 3]))
-- putStrLn $ prettyPrint (One, ([-5000, 003 ,0, 52000, 2, 8, 7432], [34322, 0, -01, 300, 8, 123, 3]))
prettyPrint :: Game -> Either String String
prettyPrint game@(turn, board@(b:bs, t:ts))
    | length (b:bs) /= length (t:ts) = Left "Inputs are of unequal length!"
    | length (b:bs) == 1 || length (t:ts) == 1 = Left "This board is only made of Calas!"
    | Left msg <- validate game = Left msg
    | otherwise = do
        rows <- prettyPrintRows (drop 1 $ snd board) (init $ fst board)

        let bottomRow = pad ++ " |" ++ (init . init $ snd rows) ++ "| "
            topRow = pad ++ " |" ++ (init . init $ fst rows) ++ "| "
            centerRow =
                calaL ++ " |" ++
                [' ' | _ <- [1..((length $ fst rows)-2)]] ++
                "| " ++ calaR

        Right ("Player " ++ show turn ++ " to move!\n" ++ topRow ++ "\n" ++ centerRow ++ "\n" ++ bottomRow)
    where
        calaR = show $ last $ b:bs
        calaL = show $ t
        pad = [' ' | char <- calaL]

prettyPrint (turn, (_, _)) =
    Left ("Player " ++ show turn ++ " to move, but at least one row of the board is empty!")

-- Takes in two lists of tiles and returns the string representations of the bottom and top rows (in that order)
-- Ensures pretty printing works with multidigit numbers
prettyPrintRows :: [Tile] -> [Tile] -> Either String (String, String)
prettyPrintRows [] [] = Right ("", "")
prettyPrintRows bottom@(b:bs) top@(t:ts)
    | length top /= length bottom = Left "Inputs are of unequal length!"
    | otherwise = do
        (bottomRest, topRest) <- prettyPrintRows bs ts
        Right (bStr ++ ", " ++ bottomRest, tStr ++ ", " ++ topRest)
        where
            bStr = [' ' | _ <- [1..(maxIntLength - (length $ show b))]] ++ show b
            tStr = [' ' | _ <- [1..(maxIntLength - (length $ show t))]] ++ show t
            maxIntLength = max (length $ show b) (length $ show t)
prettyPrintRows _ _ = Left "Inputs are of unequal length!"


-- Game file format example:
--One                   <- Player to move
--2,1,3,4,5,1,6           <- PLayer1 Rows [Man, ... , Cala]
--6,4,7,2,1,1,0           <- Player2 Rows [Cala, ..., Man]

readGame :: String -> Either String Game
readGame gameStr =
    case lines gameStr of
        [p, p1Rows, p2Rows] -> do
            player <- parsePlayer p
            r1 <- mapM parseTile (splitOn "," p1Rows)
            r2 <- mapM parseTile (splitOn "," p2Rows)
            let game = (player, (r1, r2))
            validate game
            Right game
        _ -> Left "Expected exactly 3 lines."
    where
        parsePlayer "One" = Right One
        parsePlayer "Two" = Right Two
        parsePlayer _ = Left "Invalid player."

        parseTile :: String -> Either String Tile
        parseTile e =
            case (readMaybe e :: Maybe Integer) of
                Nothing -> Left "Invalid marble count."
                Just n
                    | n < 0 -> Left "Negative marble count."
                    | n > toInteger (maxBound :: Int) ->
                        Left "Marble count exceeds Int range."
                    | otherwise -> Right (fromInteger n)

showGame :: Game -> Either String String
showGame game@(player, (p1Rows, p2Rows)) = do
    validate game
    Right (show player ++ "\n" ++ l1 ++ "\n" ++ l2)
    where
        --Drops and inits used to remove "[" and "]".
        l1 = drop 1 $ init $ show p1Rows
        l2 = drop 1 $ init $ show p2Rows

writeGame :: Game -> FilePath -> IO (Either String ())
writeGame game filePath = do
    case showGame game of
        Left msg -> return (Left msg)
        Right gameStr -> do
            result <- try (writeFile filePath gameStr) :: IO (Either IOException ())
            case result of
                Left e -> return (Left (displayException e))
                Right () -> return (Right ())

loadGame :: FilePath -> IO (Either String Game)
loadGame filePath = do
    result <- try (do
        gameStr <- readFile filePath
        _ <- evaluate (length gameStr)
        return gameStr) :: IO (Either IOException String)
    case result of
        Left e -> return (Left (displayException e))
        Right gameStr -> return (readGame gameStr)

-- Dummy/Placeholder function for goodMove to test compilation
--goodMove :: Game -> Int -> (Int, Maybe Winner, Maybe Move)
--goodMove game depth = (99, Just Draw, Just 99)

putGoodMove :: Game -> Int -> IO ()
putGoodMove game depth = do
    let player = fst game
    case goodMove game depth of
        Left msg -> putStrLn ("Invalid game: " ++ msg)
        Right (_, outcome, aGoodMove) ->
            case aGoodMove of
                Nothing -> putStrLn "No good move found"
                Just move ->
                    case outcome of
                        Just (Won winner) ->
                            putStrLn ("A good move is player " ++ show player ++ " on " ++ show move ++ " to force a win for player " ++ show winner)
                        Just Draw ->
                            putStrLn ("A good move is player " ++ show player ++ " on " ++ show move ++ " to force a draw")
                        Nothing ->
                            putStrLn ("A good move is player " ++ show player ++ " on " ++ show move)
                            
putBestMove :: Game -> IO ()
putBestMove game = do
    let player = fst game
    case bestMoveWithOutcome game of
        Left msg -> putStrLn ("Invalid game: " ++ msg)
        Right (outcome, Nothing) ->
            putStrLn ("Game finished: " ++ show outcome)
        Right (outcome, Just move) -> do
            let bestMoveStr = show move
            putStrLn ("Best move is player " ++ show player ++ " on " ++ bestMoveStr ++ " to force " ++ show outcome)

putBestMoveVerbose :: Game -> IO ()
putBestMoveVerbose game = do
    let player = fst game
    case bestMoveWithOutcome game of
        Left msg -> putStrLn ("Invalid game: " ++ msg)
        Right (outcome, Nothing) ->
            putStrLn ("Game finished: " ++ show outcome)
        Right (outcome, Just move) ->
            case outcome of
                Won winner ->
                    putStrLn ("Best move is player " ++ show player ++
                              " on " ++ show move ++
                              " to force a win for player " ++ show winner)
                Draw ->
                    putStrLn ("Best move is player " ++ show player ++
                              " on " ++ show move ++
                              " to force a draw")

main :: IO ()
main = do
    putStr "File Path?: "
    filePath <- getLine
    result <- loadGame filePath
    case result of
        Left msg -> putStrLn ("Unable to load game: " ++ msg)
        Right game -> putBestMove game
