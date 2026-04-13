{-# LANGUAGE LambdaCase #-}

module CLI
  ( runCLI,
  )
where

import AI
import Control.Monad (unless, void, when)
import qualified DB as DB
import Data.Maybe (fromMaybe, isJust)
import Database.SQLite.Simple (Connection, close)
import Game
import System.Directory (doesFileExist)
import System.Random (StdGen, newStdGen, randomRIO) -- 完整的导入
import Text.Read (readMaybe)

runCLI :: IO ()
runCLI = do
    putStrLn "====================================="
    putStrLn "   Welcome to Gomoku with AI!"
    putStrLn "====================================="
    dbExists <- doesFileExist "gomoku.db"
    conn <- DB.initDB "gomoku.db"
    if not dbExists
        then putStrLn "Database initialized."
        else return ()
    mainMenu conn
    close conn

mainMenu :: Connection -> IO ()
mainMenu conn = do
    putStrLn "\n=== Main Menu ==="
    putStrLn "1. New Game vs AI (You play Black first)"
    putStrLn "2. New Game vs AI (AI plays Black first)"
    putStrLn "3. Continue Last Game"
    putStrLn "4. View Game History"
    putStrLn "5. Exit"
    putStr "Choose: "
    getLine >>= \case
        "1" -> newGame conn PlayerVsAI
        "2" -> newGame conn AIVsPlayer
        "3" -> continueGame conn
        "4" -> viewHistory conn
        "5" -> putStrLn "Goodbye!"
        _   -> do putStrLn "Invalid option."; mainMenu conn

newGame :: Connection -> GameMode -> IO ()
newGame conn mode = do
    putStrLn "\nSelect AI difficulty:"
    putStrLn "1. Easy"
    putStrLn "2. Medium"
    putStrLn "3. Hard"
    putStr "Choose: "
    diffInput <- getLine
    let difficulty = case diffInput of
                        "1" -> Easy
                        "2" -> Medium
                        "3" -> Hard
                        _   -> Medium
    gid <- DB.saveNewGame conn mode
    putStrLn $ "\nNew game started (ID: " ++ show gid ++ ", Difficulty: " ++ show difficulty ++ ")"
    gen <- newStdGen
    gameLoop conn gid (initGameState mode) 1 difficulty gen

continueGame :: Connection -> IO ()
continueGame conn = do
    mData <- DB.getLatestActiveGame conn
    case mData of
        Nothing -> do
            putStrLn "No active game found."
            mainMenu conn
        Just (g, moves) -> do
            putStrLn $ "Resuming game #" ++ show (DB.gameId g) ++ " (Mode: " ++ show (DB.mode g) ++ ")"
            putStrLn "Select AI difficulty for this session:"
            putStrLn "1. Easy  2. Medium  3. Hard"
            putStr "Choose (default Medium): "
            diffInput <- getLine
            let difficulty = case diffInput of
                                "1" -> Easy
                                "3" -> Hard
                                _   -> Medium
            let gs = replayMoves (initGameState (DB.mode g)) moves
            let moveNum = length moves + 1
            gen <- newStdGen
            gameLoop conn (DB.gameId g) gs moveNum difficulty gen

replayMoves :: GameState -> [DB.MoveRecord] -> GameState
replayMoves gs [] = gs
replayMoves gs (m:ms) =
    case placeStone (DB.moveX m, DB.moveY m) gs of
        Valid gs' -> replayMoves gs' ms
        Win gs' _ -> gs'
        Draw gs'  -> gs'
        Invalid   -> error "Invalid move in database"

gameLoop :: Connection -> Int -> GameState -> Int -> AIDifficulty -> StdGen -> IO ()
gameLoop conn gid gs moveNum difficulty gen
    | gameOver gs = do
        let winMsg = case Game.winner gs of
                        Just p -> show p ++ " wins!"
                        Nothing -> "It's a draw!"
        putStrLn winMsg
        DB.finishGame conn gid (Game.winner gs)
        mainMenu conn
    | otherwise = do
        putStrLn $ "\n" ++ showBoard (board gs)
        let currentP = currentPlayer gs
            isAITurn = (mode gs == PlayerVsAI && currentP == White) ||
                       (mode gs == AIVsPlayer && currentP == Black)
        
        if isAITurn
            then do
                putStrLn $ "\n" ++ show currentP ++ " (AI) is thinking..."
                let (aiMove, newGen) = getAIMove difficulty gs gen
                processMove aiMove newGen
            else do
                putStrLn $ "\n" ++ show currentP ++ "'s turn (Enter coordinates like '7 7' or 'quit'):"
                input <- getLine
                case input of
                    "quit" -> do
                        putStrLn "Game saved. Goodbye!"
                        mainMenu conn
                    _ -> case parseCoord input of
                        Just coord -> processMove coord gen
                        Nothing -> do
                            putStrLn "Invalid input. Use format 'x y'."
                            gameLoop conn gid gs moveNum difficulty gen
  where
    processMove :: Coord -> StdGen -> IO ()
    processMove coord newGen =
        case placeStone coord gs of
            Valid gs' -> do
                DB.saveMove conn gid moveNum (currentPlayer gs) coord
                gameLoop conn gid gs' (moveNum+1) difficulty newGen
            Win gs' p -> do
                DB.saveMove conn gid moveNum (currentPlayer gs) coord
                putStrLn $ "\n" ++ showBoard (board gs')
                putStrLn $ "🎉 " ++ show p ++ " wins! 🎉"
                DB.finishGame conn gid (Just p)
                mainMenu conn
            Draw gs' -> do
                DB.saveMove conn gid moveNum (currentPlayer gs) coord
                putStrLn $ "\n" ++ showBoard (board gs')
                putStrLn "It's a draw!"
                DB.finishGame conn gid Nothing
                mainMenu conn
            Invalid -> do
                putStrLn "Invalid move. Try again."
                gameLoop conn gid gs moveNum difficulty newGen

parseCoord :: String -> Maybe (Int, Int)
parseCoord s = case words s of
    [xs, ys] -> do
        x <- readMaybe xs
        y <- readMaybe ys
        if x >= 1 && x <= boardSize && y >= 1 && y <= boardSize
            then Just (x, y)
            else Nothing
    _        -> Nothing

viewHistory :: Connection -> IO ()
viewHistory conn = do
    games <- DB.getFinishedGames conn
    if null games
        then do
            putStrLn "\nNo finished games yet."
            mainMenu conn
        else do
            putStrLn "\n=== Finished Games ==="
            mapM_ printGameRecord games
            putStr "\nEnter game ID to replay (or 0 to return): "
            input <- getLine
            case readMaybe input of
                Just 0 -> mainMenu conn
                Just gid -> do
                    mgame <- DB.getGameById conn gid
                    case mgame of
                        Just _ -> replayGame conn gid
                        Nothing -> do
                            putStrLn "Invalid ID."
                            viewHistory conn
                Nothing -> do
                    putStrLn "Invalid input."
                    viewHistory conn

printGameRecord :: DB.GameRecord -> IO ()
printGameRecord g = do
    let winnerStr = maybe "Draw" show (DB.winner g)
        modeStr = show (DB.mode g)
    putStrLn $ show (DB.gameId g) ++ ". " ++ show (DB.startTime g) ++ 
               " - Mode: " ++ modeStr ++ " - Winner: " ++ winnerStr

replayGame :: Connection -> Int -> IO ()
replayGame conn gid = do
    moves <- DB.getGameMoves conn gid
    putStrLn $ "\nReplaying game #" ++ show gid ++ " (press Enter for each move, 'q' to quit)"
    replayLoop (initGameState PlayerVsPlayer) moves
    mainMenu conn

replayLoop :: GameState -> [DB.MoveRecord] -> IO ()
replayLoop gs [] = putStrLn "End of game."
replayLoop gs (m:ms) = do
    let coord = (DB.moveX m, DB.moveY m)
        player = DB.movePlayer m
    putStrLn $ "\nMove " ++ show (DB.moveNumber m) ++ ": " ++ show player ++ " at " ++ show coord
    let newGs = case placeStone coord gs of
                    Valid gs' -> gs'
                    Win gs' _ -> gs'
                    Draw gs'  -> gs'
                    Invalid   -> error "Invalid move in replay"
    putStrLn $ showBoard (board newGs)
    putStr "> "
    input <- getLine
    if input == "q"
        then return ()
        else replayLoop newGs ms