{-# LANGUAGE LambdaCase #-}

module CLI (runCLI) where

import Control.Monad (when)
import qualified DB as DB
import Database.SQLite.Simple (Connection, close)
import Game
import System.Directory (doesFileExist)
import qualified TDAI as AI
import Text.Read (readMaybe)

runCLI :: IO ()
runCLI = do
  putStrLn "====================================="
  putStrLn "   Welcome to Gomoku with TD-Learning AI!"
  putStrLn "====================================="
  dbExists <- doesFileExist "gomoku.db"
  conn <- DB.initDB "gomoku.db"
  if not dbExists
    then putStrLn "Database initialized."
    else return ()

  -- 初始化 AI（15x15 棋盘，5子连珠）
  aiState <- AI.initTDAI (15, 15) 5 "theta.txt"

  mainMenu conn aiState
  close conn

mainMenu :: Connection -> AI.TDAIState -> IO ()
mainMenu conn aiState = do
  putStrLn "\n=== Main Menu ==="
  putStrLn "1. New Game vs AI (You play Black first)"
  putStrLn "2. New Game vs AI (AI plays Black first)"
  putStrLn "3. Continue Last Game"
  putStrLn "4. Exit"
  putStr "Choose: "
  getLine >>= \case
    "1" -> newGame conn aiState PlayerVsAI
    "2" -> newGame conn aiState AIVsPlayer
    "3" -> continueGame conn aiState
    "4" -> putStrLn "Goodbye!"
    _ -> do putStrLn "Invalid option."; mainMenu conn aiState

newGame :: Connection -> AI.TDAIState -> GameMode -> IO ()
newGame conn aiState mode = do
  gid <- DB.saveNewGame conn mode
  putStrLn $ "\nNew game started (ID: " ++ show gid ++ ")"
  gameLoop conn gid (initGameState mode) aiState 1

continueGame :: Connection -> AI.TDAIState -> IO ()
continueGame conn aiState = do
  mData <- DB.getLatestActiveGame conn
  case mData of
    Nothing -> do
      putStrLn "No active game found."
      mainMenu conn aiState
    Just (g, moves) -> do
      putStrLn $ "Resuming game #" ++ show (DB.gameId g)
      let gs = replayMoves (initGameState (DB.mode g)) moves
          moveNum = length moves + 1
      gameLoop conn (DB.gameId g) gs aiState moveNum

replayMoves :: GameState -> [DB.MoveRecord] -> GameState
replayMoves gs [] = gs
replayMoves gs (m : ms) =
  case placeStone (DB.moveX m, DB.moveY m) gs of
    Valid gs' -> replayMoves gs' ms
    Win gs' _ -> gs'
    Draw gs' -> gs'
    Invalid -> error "Invalid move in database"

gameLoop :: Connection -> Int -> GameState -> AI.TDAIState -> Int -> IO ()
gameLoop conn gid gs aiState moveNum
  | gameOver gs = do
      let winMsg = case Game.winner gs of
            Just p -> show p ++ " wins!"
            Nothing -> "It's a draw!"
      putStrLn winMsg

      -- 让 AI 学习
      let result = case Game.winner gs of
            Just Black -> if mode gs == PlayerVsAI then AI.GameLoss else AI.GameWin
            Just White -> if mode gs == PlayerVsAI then AI.GameWin else AI.GameLoss
            Nothing -> AI.GameTie
      AI.finishTDGame result aiState

      DB.finishGame conn gid (Game.winner gs)
      mainMenu conn aiState
  | otherwise = do
      putStrLn $ "\n" ++ showBoard (board gs)
      let currentP = currentPlayer gs
          isAITurn =
            (mode gs == PlayerVsAI && currentP == White)
              || (mode gs == AIVsPlayer && currentP == Black)

      if isAITurn
        then do
          putStrLn $ "\n" ++ show currentP ++ " (AI) is thinking..."
          aiMove <- AI.getTDMove 0.1 aiState
          let coord = fromAIPos aiMove
          processMove conn gid gs aiState moveNum coord
        else do
          putStrLn $ "\n" ++ show currentP ++ "'s turn (Enter coordinates like '7 7' or 'quit'):"
          input <- getLine
          case input of
            "quit" -> do
              putStrLn "Game saved. Goodbye!"
              mainMenu conn aiState
            _ -> case parseCoord input of
              Just coord -> processMove conn gid gs aiState moveNum coord
              Nothing -> do
                putStrLn "Invalid input. Use format 'x y'."
                gameLoop conn gid gs aiState moveNum

processMove :: Connection -> Int -> GameState -> AI.TDAIState -> Int -> Coord -> IO ()
processMove conn gid gs aiState moveNum coord =
  case placeStone coord gs of
    Valid gs' -> do
      DB.saveMove conn gid moveNum (currentPlayer gs) coord
      let aiPos = toAIPos coord
      aiState' <- AI.updateTDState aiPos aiState
      gameLoop conn gid gs' aiState' (moveNum + 1)
    Win gs' p -> do
      DB.saveMove conn gid moveNum (currentPlayer gs) coord
      putStrLn $ "\n" ++ showBoard (board gs')
      putStrLn $ "🎉 " ++ show p ++ " wins! 🎉"

      let aiPos = toAIPos coord
      aiState' <- AI.updateTDState aiPos aiState
      let result = case p of
            Black -> if mode gs == PlayerVsAI then AI.GameLoss else AI.GameWin
            White -> if mode gs == PlayerVsAI then AI.GameWin else AI.GameLoss
      AI.finishTDGame result aiState'

      DB.finishGame conn gid (Just p)
      mainMenu conn aiState'
    Draw gs' -> do
      DB.saveMove conn gid moveNum (currentPlayer gs) coord
      putStrLn $ "\n" ++ showBoard (board gs')
      putStrLn "It's a draw!"

      let aiPos = toAIPos coord
      aiState' <- AI.updateTDState aiPos aiState
      AI.finishTDGame AI.GameTie aiState'
      DB.finishGame conn gid Nothing
      mainMenu conn aiState'
    Invalid -> do
      putStrLn "Invalid move. Try again."
      gameLoop conn gid gs aiState moveNum

-- 坐标转换函数（游戏使用 1-based，AI 使用 0-based）
toAIPos :: Coord -> AI.Pos
toAIPos (x, y) = (x - 1, y - 1)

fromAIPos :: AI.Pos -> Coord
fromAIPos (x, y) = (x + 1, y + 1)

parseCoord :: String -> Maybe Coord
parseCoord s = case words s of
  [xs, ys] -> do
    x <- readMaybe xs
    y <- readMaybe ys
    if x >= 1 && x <= boardSize && y >= 1 && y <= boardSize
      then Just (x, y)
      else Nothing
  _ -> Nothing