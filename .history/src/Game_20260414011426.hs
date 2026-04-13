module Game (
    Player(..),
    Board,
    Coord,
    GameState(..),
    GameMode(..),
    MoveResult(..),
    boardSize,
    initBoard,
    initGameState,
    placeStone,
    isValidMove,
    isBoardFull,
    checkWin,
    oppositePlayer,
    getEmptyPositions,
    showBoard,
    showBoardSimple,
    coordToString
) where

import Data.List (intercalate)
import qualified Data.Map as Map

boardSize :: Int
boardSize = 15

data Player = Black | White deriving (Eq, Show, Read)

data GameMode = PlayerVsAI | AIVsPlayer | PlayerVsPlayer deriving (Eq, Show)

oppositePlayer :: Player -> Player
oppositePlayer Black = White
oppositePlayer White = Black

type Coord = (Int, Int)
type Board = Map.Map Coord Player

data GameState = GameState
    { board :: Board
    , currentPlayer :: Player
    , winner :: Maybe Player
    , gameOver :: Bool
    , mode :: GameMode
    } deriving (Show, Eq)

data MoveResult = Valid GameState | Invalid | Win GameState Player | Draw GameState

initBoard :: Board
initBoard = Map.empty

initGameState :: GameMode -> GameState
initGameState m = GameState
    { board = initBoard
    , currentPlayer = Black
    , winner = Nothing
    , gameOver = False
    , mode = m
    }

isValidMove :: Coord -> GameState -> Bool
isValidMove (x, y) gs =
    not (gameOver gs) &&
    x >= 1 && x <= boardSize &&
    y >= 1 && y <= boardSize &&
    not (Map.member (x, y) (board gs))

placeStone :: Coord -> GameState -> MoveResult
placeStone coord gs
    | not (isValidMove coord gs) = Invalid
    | otherwise =
        let newBoard = Map.insert coord (currentPlayer gs) (board gs)
            newGs = gs { board = newBoard }
        in if checkWin coord (currentPlayer gs) newBoard
           then Win (newGs { gameOver = True, winner = Just (currentPlayer gs) }) (currentPlayer gs)
           else if isBoardFull newBoard
                then Draw (newGs { gameOver = True })
                else Valid (newGs { currentPlayer = oppositePlayer (currentPlayer gs) })

isBoardFull :: Board -> Bool
isBoardFull b = Map.size b == boardSize * boardSize

checkWin :: Coord -> Player -> Board -> Bool
checkWin (x, y) p b =
    any (>= 5) $ map (countDirection (x, y) p b) directions
  where
    directions = [ (1,0), (0,1), (1,1), (1,-1) ]

countDirection :: Coord -> Player -> Board -> (Int, Int) -> Int
countDirection (x, y) p b (dx, dy) =
    1 + countLine (x+dx, y+dy) (dx, dy) + countLine (x-dx, y-dy) (-dx, -dy)
  where
    countLine (cx, cy) (dx', dy')
        | cx < 1 || cx > boardSize || cy < 1 || cy > boardSize = 0
        | Map.lookup (cx, cy) b == Just p = 1 + countLine (cx+dx', cy+dy') (dx', dy')
        | otherwise = 0

getEmptyPositions :: Board -> [Coord]
getEmptyPositions b = [(x, y) | x <- [1..boardSize], y <- [1..boardSize], not (Map.member (x, y) b)]

showBoard :: Board -> String
showBoard b =
    let header = "   " ++ unwords [if i < 10 then " " ++ show i else show i | i <- [1..boardSize]]
        rows = [ showRow y | y <- [1..boardSize] ]
    in unlines $ header : rows
  where
    showRow y =
        let prefix = if y < 10 then " " ++ show y ++ " " else show y ++ " "
            cells = [ cellChar (Map.lookup (x, y) b) | x <- [1..boardSize] ]
        in prefix ++ unwords cells
    cellChar (Just Black) = "●"
    cellChar (Just White) = "○"
    cellChar Nothing      = "·"

showBoardSimple :: Board -> String
showBoardSimple = showBoard

coordToString :: Coord -> String
coordToString (x, y) = show x ++ "," ++ show y