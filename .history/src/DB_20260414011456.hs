{-# LANGUAGE OverloadedStrings #-}
module DB (
    initDB,
    saveNewGame,
    saveMove,
    finishGame,
    getLatestActiveGame,
    getGameMoves,
    getFinishedGames,
    getGameById,
    GameRecord(..),
    MoveRecord(..),
    GameStatus(..)
) where

import Database.SQLite.Simple
import Database.SQLite.Simple.FromRow
import Data.Text (Text)
import qualified Data.Text as T
import Game (Player(..), Coord, GameMode(..))

data GameStatus = Active | Finished deriving (Eq, Show, Read)

data GameRecord = GameRecord
    { gameId :: Int
    , startTime :: Text
    , endTime :: Maybe Text
    , winner :: Maybe Player
    , status :: GameStatus
    , mode :: GameMode
    } deriving (Show)

instance FromRow GameRecord where
    fromRow = do
        gid <- field
        st <- field
        et <- field
        winText <- field
        statusText <- field
        modeText <- field
        let winner' = case (winText :: Maybe Text) of
                        Just "Black" -> Just Black
                        Just "White" -> Just White
                        _ -> Nothing
        let status' = case (statusText :: Text) of
                        "active" -> Active
                        "finished" -> Finished
                        _ -> Active
        let mode' = case (modeText :: Text) of
                        "PlayerVsAI" -> PlayerVsAI
                        "AIVsPlayer" -> AIVsPlayer
                        _ -> PlayerVsPlayer
        return $ GameRecord gid st et winner' status' mode'

data MoveRecord = MoveRecord
    { moveGameId :: Int
    , moveNumber :: Int
    , movePlayer :: Player
    , moveX :: Int
    , moveY :: Int
    } deriving (Show)

instance FromRow MoveRecord where
    fromRow = do
        gid <- field
        num <- field
        playerText <- field
        x <- field
        y <- field
        let player' = case (playerText :: Text) of
                        "Black" -> Black
                        "White" -> White
                        _ -> Black
        return $ MoveRecord gid num player' x y

playerToText :: Player -> Text
playerToText Black = "Black"
playerToText White = "White"

gameStatusToText :: GameStatus -> Text
gameStatusToText Active = "active"
gameStatusToText Finished = "finished"

gameModeToText :: GameMode -> Text
gameModeToText PlayerVsAI = "PlayerVsAI"
gameModeToText AIVsPlayer = "AIVsPlayer"
gameModeToText PlayerVsPlayer = "PlayerVsPlayer"

initDB :: FilePath -> IO Connection
initDB dbPath = do
    conn <- open dbPath
    execute_ conn "PRAGMA foreign_keys = ON"
    execute_ conn "CREATE TABLE IF NOT EXISTS games (\
        \  id INTEGER PRIMARY KEY AUTOINCREMENT,\
        \  start_time TEXT DEFAULT (datetime('now','localtime')),\
        \  end_time TEXT,\
        \  winner TEXT,\
        \  status TEXT DEFAULT 'active',\
        \  mode TEXT DEFAULT 'PlayerVsAI'\
        \)"
    execute_ conn "CREATE TABLE IF NOT EXISTS moves (\
        \  id INTEGER PRIMARY KEY AUTOINCREMENT,\
        \  game_id INTEGER NOT NULL,\
        \  move_number INTEGER NOT NULL,\
        \  player TEXT NOT NULL,\
        \  x INTEGER NOT NULL,\
        \  y INTEGER NOT NULL,\
        \  FOREIGN KEY (game_id) REFERENCES games(id)\
        \)"
    return conn

saveNewGame :: Connection -> GameMode -> IO Int
saveNewGame conn mode = do
    execute conn "INSERT INTO games (status, mode) VALUES (?, ?)" 
        (gameStatusToText Active, gameModeToText mode)
    fromIntegral <$> lastInsertRowId conn

saveMove :: Connection -> Int -> Int -> Player -> Coord -> IO ()
saveMove conn gameId moveNum player (x, y) =
    execute conn
        "INSERT INTO moves (game_id, move_number, player, x, y) VALUES (?, ?, ?, ?, ?)"
        (gameId, moveNum, playerToText player, x, y)

finishGame :: Connection -> Int -> Maybe Player -> IO ()
finishGame conn gameId mWinner = do
    let winnerText = fmap playerToText mWinner
    execute conn
        "UPDATE games SET status = ?, end_time = datetime('now','localtime'), winner = ? WHERE id = ?"
        (gameStatusToText Finished, winnerText, gameId)

getLatestActiveGame :: Connection -> IO (Maybe (GameRecord, [MoveRecord]))
getLatestActiveGame conn = do
    mgame <- query_ conn
        "SELECT id, start_time, end_time, winner, status, mode FROM games WHERE status = 'active' ORDER BY id DESC LIMIT 1" :: IO [GameRecord]
    case mgame of
        [] -> return Nothing
        (g:_) -> do
            moves <- query conn
                "SELECT game_id, move_number, player, x, y FROM moves WHERE game_id = ? ORDER BY move_number"
                (Only (gameId g))
            return $ Just (g, moves)

getFinishedGames :: Connection -> IO [GameRecord]
getFinishedGames conn =
    query_ conn "SELECT id, start_time, end_time, winner, status, mode FROM games WHERE status = 'finished' ORDER BY id DESC"

getGameMoves :: Connection -> Int -> IO [MoveRecord]
getGameMoves conn gameId =
    query conn
        "SELECT game_id, move_number, player, x, y FROM moves WHERE game_id = ? ORDER BY move_number"
        (Only gameId)

getGameById :: Connection -> Int -> IO (Maybe GameRecord)
getGameById conn gid = do
    res <- query conn
        "SELECT id, start_time, end_time, winner, status, mode FROM games WHERE id = ?"
        (Only gid)
    return $ case res of
        [g] -> Just g
        _   -> Nothing