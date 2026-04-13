module AI
  ( AIDifficulty (..),
    getAIMove,
    evaluatePosition,
  )
where

import Data.List (maximumBy, sortBy) -- 导入必要的函数
import qualified Data.Map as Map
import Data.Ord (comparing)
import Game
import System.Random (RandomGen, randomR)

-- 方向向量
directions :: [(Int, Int)]
directions = [(1, 0), (0, 1), (1, 1), (1, -1)]

-- 其余代码保持不变...

data AIDifficulty = Easy | Medium | Hard deriving (Eq, Show, Read)

-- 方向向量
directions :: [(Int, Int)]
directions = [(1, 0), (0, 1), (1, 1), (1, -1)]

-- 获取 AI 的最佳落子
getAIMove :: (RandomGen g) => AIDifficulty -> GameState -> g -> (Coord, g)
getAIMove difficulty gs gen =
  let emptyPositions = getEmptyPositions (board gs)
      aiPlayer = currentPlayer gs
   in case difficulty of
        Easy -> getRandomMove emptyPositions gen
        Medium -> (getGreedyMove aiPlayer gs, gen)
        Hard -> getMinimaxMove aiPlayer gs gen

-- 随机移动（简单难度）
getRandomMove :: (RandomGen g) => [Coord] -> g -> (Coord, g)
getRandomMove [] gen = ((1, 1), gen) -- 不应该发生
getRandomMove moves gen =
  let (idx, newGen) = randomR (0, length moves - 1) gen
   in (moves !! idx, newGen)

-- 贪心算法（中等难度）
getGreedyMove :: Player -> GameState -> Coord
getGreedyMove player gs =
  let emptyPositions = getEmptyPositions (board gs)
      scoredMoves = map (\pos -> (pos, evaluateMove player pos gs)) emptyPositions
      bestMove = fst $ maximumBy (\(_, s1) (_, s2) -> compare s1 s2) scoredMoves
   in bestMove

-- 评估某个位置的得分
evaluateMove :: Player -> Coord -> GameState -> Int
evaluateMove player (x, y) gs =
  let currentBoard = board gs
      -- 进攻得分（AI 自己）
      attackScore = evaluatePositionForPlayer player (x, y) currentBoard
      -- 防守得分（对手）
      opponent = oppositePlayer player
      defenseScore = evaluatePositionForPlayer opponent (x, y) currentBoard
   in attackScore * 2 + defenseScore -- 进攻权重更高

-- 评估某个位置对特定玩家的价值
evaluatePositionForPlayer :: Player -> Coord -> Board -> Int
evaluatePositionForPlayer player (x, y) b =
  sum $ map (evaluateDirection player (x, y) b) directions

-- 评估单个方向上的价值
evaluateDirection :: Player -> Coord -> Board -> (Int, Int) -> Int
evaluateDirection player (x, y) b (dx, dy) =
  let consecutive = countConsecutive player (x, y) b (dx, dy)
      openEnds = countOpenEnds player (x, y) b (dx, dy)
   in scorePattern consecutive openEnds

-- 计算某个方向上的连续棋子数
countConsecutive :: Player -> Coord -> Board -> (Int, Int) -> Int
countConsecutive player (x, y) b (dx, dy) =
  1 + countLine (x + dx, y + dy) (dx, dy) + countLine (x - dx, y - dy) (-dx, -dy)
  where
    countLine (cx, cy) (dx', dy')
      | cx < 1 || cx > boardSize || cy < 1 || cy > boardSize = 0
      | Map.lookup (cx, cy) b == Just player = 1 + countLine (cx + dx', cy + dy') (dx', dy')
      | Map.lookup (cx, cy) b == Nothing = 0
      | otherwise = 0

-- 计算开放端数量
countOpenEnds :: Player -> Coord -> Board -> (Int, Int) -> Int
countOpenEnds player (x, y) b (dx, dy) =
  checkEnd (x + dx, y + dy) (dx, dy) + checkEnd (x - dx, y - dy) (-dx, -dy)
  where
    checkEnd (cx, cy) (dx', dy')
      | cx < 1 || cx > boardSize || cy < 1 || cy > boardSize = 0
      | Map.lookup (cx, cy) b == Just player = checkEnd (cx + dx', cy + dy') (dx', dy')
      | Map.lookup (cx, cy) b == Nothing = 1
      | otherwise = 0

-- 根据连续数和开放端评分
scorePattern :: Int -> Int -> Int
scorePattern consecutive openEnds
  | consecutive >= 5 = 100000 -- 必胜
  | consecutive == 4 && openEnds >= 1 = 10000 -- 活四或死四
  | consecutive == 3 && openEnds >= 2 = 5000 -- 活三
  | consecutive == 3 && openEnds == 1 = 1000 -- 死三
  | consecutive == 2 && openEnds >= 2 = 500 -- 活二
  | consecutive == 2 && openEnds == 1 = 100 -- 死二
  | consecutive == 1 && openEnds >= 2 = 10 -- 活一
  | otherwise = 1

-- 简单极小极大算法（困难难度，深度为 2）
getMinimaxMove :: (RandomGen g) => Player -> GameState -> g -> (Coord, g)
getMinimaxMove player gs gen =
  let emptyPositions = getEmptyPositions (board gs)
      -- 先评估所有位置，取前10个最好的作为候选
      scored = map (\pos -> (pos, evaluateMove player pos gs)) emptyPositions
      sortedMoves = sortBy (\(_, s1) (_, s2) -> compare s2 s1) scored
      candidates = take 10 $ map fst sortedMoves
      -- 对候选位置进行 minimax 搜索
      scoredMoves = map (\pos -> (pos, minimax player pos gs 2 False)) candidates
      bestScore = maximum $ map snd scoredMoves
      bestMoves = map fst $ filter (\(_, s) -> s == bestScore) scoredMoves
   in if null bestMoves
        then getRandomMove emptyPositions gen
        else getRandomMove bestMoves gen

-- 极小极大递归
minimax :: Player -> Coord -> GameState -> Int -> Bool -> Int
minimax player move gs depth isMax
  | depth == 0 = evaluateMove player move gs
  | otherwise =
      case placeStone move gs of
        Valid newGs ->
          let nextMoves = take 8 $ getEmptyPositions (board newGs)
              scores = map (\pos -> minimax player pos newGs (depth - 1) (not isMax)) nextMoves
           in if null scores
                then 0
                else
                  if isMax
                    then maximum scores
                    else minimum scores
        Win _ _ -> if isMax then 1000000 else -1000000
        Draw _ -> 0
        Invalid -> 0

-- 评估整个棋盘局势（用于调试）
evaluatePosition :: Player -> GameState -> Int
evaluatePosition player gs =
  let emptyPositions = getEmptyPositions (board gs)
   in sum $ map (\pos -> evaluatePositionForPlayer player pos (board gs)) emptyPositions