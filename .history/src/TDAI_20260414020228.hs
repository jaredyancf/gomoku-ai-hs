{-# LANGUAGE OverloadedStrings #-}

module TDAI
  ( TDAIState,
    initTDAI,
    getTDMove,
    updateTDState,
    finishTDGame,
    GameResult (..),
  )
where

import Control.Exception (SomeException, try)
import Control.Monad (replicateM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy
import Data.Bits
import Data.List (foldl', lookup, nub)
import qualified Data.Matrix as M
import Data.Maybe (fromJust, isJust)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Vector ((!))
import qualified Data.Vector as V
import System.Directory (copyFile)
import System.IO (IOMode (..))
import System.Random (randomIO, randomRIO)
import Text.Read (readMaybe)
import Prelude hiding (lookup)

type Pos = (Int, Int)

type Dimension = (Int, Int)

type ThetaType =
  ( M.Matrix Double,
    M.Matrix Double,
    M.Matrix Double,
    M.Matrix Double
  )

type IntSet = S.Set Int

data TDAIState = TDAIState
  { dimension :: Dimension,
    winCond :: Int,
    players :: (IntSet, IntSet),
    emptySlot :: Set Pos,
    scan :: [Scan],
    featureMap :: (V.Vector Int, Int),
    theta :: ThetaType,
    firstMove :: Bool,
    dataset :: M.Matrix Double,
    thetaFname :: FilePath
  }

data GameResult = GameWin | GameLoss | GameTie deriving (Eq, Show)

data Scan = Scan
  { scanList :: V.Vector (V.Vector Int),
    getLine :: Int -> Int
  }

wi :: Dimension -> Int
wi d = fst d * 3

pos2Int :: Dimension -> Pos -> Int
pos2Int d (x, y) = y * wi d + x + fst d

int2Pos :: Dimension -> Int -> Pos
int2Pos d p = (p `mod` wi d - fst d, p `div` wi d)

generateScanList :: Dimension -> [Scan]
generateScanList d =
  zipWith
    build
    [hScan, vScan, diagRScan, diagLScan]
    [hIdx, vIdx, diagRIdx, diagLIdx]
  where
    build x y = Scan (V.fromList $ map V.fromList x) y
    (h', w', w) = (snd d, fst d, wi d)
    hScan = map (\x -> take w' $ iterate (+ 1) $ x * w + w') [0 .. h' - 1]
    vScan = map (\x -> take h' $ iterate (+ w) $ x + w') [0 .. w' - 1]
    diagRScan = genDscan diagRClip (+ 1) (+ (w + 1))
    diagLScan = genDscan diagLClip (+ w') (+ (w - 1))

    drophead f = map drop (f [0 .. w' - 1])
    droptail f = map take (f [1 .. w' - 1])
    diagRClip = drophead reverse ++ droptail reverse
    diagLClip = droptail id ++ drophead id

    genDscan clip offset stride = zipWith id clip $ map genDiag [0 .. w' + w' - 1]
      where
        genDiag = take w' . iterate stride . offset

    hIdx = (`div` w)
    vIdx = (\x -> x `mod` w - w')
    diagRIdx x = x `mod` (w + 1) - 1
    diagLIdx x = x `mod` (w - 1) - w'

inputSize :: Int -> Int
inputSize m = m - 1

hidSize :: Int -> Int
hidSize m = inputSize m `div` 4

readParametersOne :: Int -> FilePath -> IO (Maybe [Double])
readParametersOne m file = do
  result <-
    try
      ( do
          contents <- readFile file
          let wLen = inputSize m * hidSize m + hidSize m
              bLen = hidSize m + 1
              expLen = wLen + bLen
              doubles = map read (words contents) :: [Double]
          if length doubles /= expLen
            then return Nothing
            else return $ Just doubles
      ) ::
      IO (Either SomeException (Maybe [Double]))
  case result of
    Left _ -> return Nothing
    Right val -> return val

readParameters :: Int -> FilePath -> IO [Double]
readParameters m file = do
  let altfiles = [file, file ++ ".bak"] :: [FilePath]
      wLen = inputSize m * hidSize m + hidSize m
      bLen = hidSize m + 1
  wInit <- replicateM wLen $ ((-) 0.5) <$> randomIO :: IO [Double]
  bInit <- return $ replicate bLen 0.0
  randTheta <- return $ Just $ wInit ++ bInit
  tryRead <- mapM (readParametersOne m) altfiles
  let readOrRand = tryRead ++ [randTheta]
  return $ fromJust $ head $ filter isJust readOrRand

initTDAI :: Dimension -> Int -> FilePath -> IO TDAIState
initTDAI boardGeom winningStones thetaFile = do
  parameters <- readParameters m thetaFile
  let initialTheta = unpackTheta m parameters
  return $
    TDAIState
      { dimension = boardGeom,
        winCond = winningStones,
        players = (S.empty, S.empty),
        emptySlot = emptyBoard,
        scan = generateScanList boardGeom,
        featureMap = (V.fromList featureMapping, m + 1),
        theta = initialTheta,
        firstMove = True,
        dataset = M.matrix m 0 $ const 0,
        thetaFname = thetaFile
      }
  where
    emptyBoard =
      S.fromList
        [ (x, y) | x <- [0 .. fst boardGeom - 1], y <- [0 .. snd boardGeom - 1]
        ]
    reverseBit i = snd $ foldr reverseBit' (i, 0) [0 .. winningStones - 1]
    reverseBit' b (a, v) = (a `shiftR` 1, (bset `shiftL` b) .|. v)
      where
        bset = 1 .&. a
    allPatterns = [0 .. (2 ^ winningStones - 1)] :: [Int]
    mappings = map filterFeatures allPatterns
    popCount x = length $ filter (== 1) $ map (\i -> if x .&. (1 `shiftL` i) /= 0 then 1 else 0) [0 .. winningStones - 1]
    filterFeatures x | popCount x < 2 = 0
    filterFeatures x | reverseBit x < x = reverseBit x
    filterFeatures x | otherwise = x
    compressed = zip (nub mappings) [0 ..]
    featureMapping = map fromJust $ map (`lookup` compressed) mappings
    m = maximum featureMapping

unpackTheta :: Int -> [Double] -> ThetaType
unpackTheta m theta =
  ( M.fromList h i w1,
    M.fromList 1 h w2,
    M.fromList h 1 b1,
    M.fromList 1 1 b2
  )
  where
    i = inputSize m
    h = hidSize m
    w1 = take (i * h) theta
    w2 = take h $ drop (i * h) theta
    b1 = take h $ drop (i * h + h) theta
    b2 = drop (i * h + h + h) theta

packTheta :: Int -> ThetaType -> V.Vector Double
packTheta m (w1, w2, b1, b2) =
  packT w1 [1 .. h]
    V.++ packT w2 [1 .. 1]
    V.++ packT b1 [1 .. h]
    V.++ packT b2 [1 .. 1]
  where
    h = hidSize m
    packT w idxs = V.concat $ map (\idx -> M.getRow idx w) idxs

getTDMove :: Float -> TDAIState -> IO Pos
getTDMove epsilon state = evalStateT (aiMove epsilon) state

aiMove :: Float -> StateT TDAIState IO Pos
aiMove epsilon = do
  st@(TDAIState dim@(dx, dy) winCond (black, white) slot scans fmap _ first _ _) <- get
  if (not first) || (not $ S.null black)
    then do
      rdm <-
        if epsilon >= 0.000001
          then liftIO $ randomRIO (0, floor (1 / epsilon) :: Int)
          else return 0
      if rdm == 1
        then do
          let slotList = S.toList slot
          size <- liftIO $ randomRIO (0, length slotList - 1)
          return (slotList !! size)
        else do
          let ext = extractFeatures fmap scans white winCond
              bestMoves = evaluate ext (theta st) black dim slot
          randIdx <- liftIO $ randomRIO (0, V.length bestMoves - 1)
          return $ fst $ bestMoves V.! randIdx
    else return (dx `div` 2, dy `div` 2)

extractFeatures :: (V.Vector Int, Int) -> [Scan] -> IntSet -> Int -> IntSet -> Int -> V.Vector Double
extractFeatures fmap scans white win black pos =
  V.zipWith (+) (V.map (\x -> if x /= 0 then x + 0.2 else x) a) b
  where
    a = V.zipWith (-) (g black' white pos) (g black white pos)
    b = V.zipWith (-) (g white' black pos) (g white black pos)
    black' = S.insert pos black
    white' = S.insert pos white
    g black white pos = getDelta fmap pos scans black white win

getDelta :: (V.Vector Int, Int) -> Int -> [Scan] -> IntSet -> IntSet -> Int -> V.Vector Double
getDelta (mapping, size) pos scans black white win =
  V.map fromIntegral $ V.drop 1 $ compress $ getInputs pos scans black white initialValues win
  where
    initialValues = V.fromList $ replicate (2 ^ win) 0
    compress v = V.foldl' f (V.replicate size 0) (V.zip mapping v)
      where
        f values (i, val) = values V.// [(i, val + (values V.! i))]

getInputs :: Int -> [Scan] -> IntSet -> IntSet -> V.Vector Int -> Int -> V.Vector Int
getInputs pos scans black white values win = foldl' getInput values scans
  where
    getInput value (Scan sl ln) = fst $ V.foldl' getone (value, (0, 0)) line
      where
        line = sl V.! ln pos

    getone (values, (acc, depth)) pos'
      | S.member pos' white = (values, (0, 0))
      | S.member pos' black =
          let acc' = acc + (1 `shiftL` depth)
           in check (values, (acc', depth + 1))
      | otherwise = check (values, (acc, depth + 1))

    check (values, (acc, depth))
      | depth == win = (values V.// [(acc, (values V.! acc) + 1)], (acc `shiftR` 1, depth - 1))
      | otherwise = (values, (acc, depth))

evaluate ::
  (IntSet -> Int -> V.Vector Double) ->
  ThetaType ->
  IntSet ->
  Dimension ->
  Set Pos ->
  V.Vector (Pos, Int)
evaluate extract theta black dim positions =
  V.map snd $ V.fromList candidates
  where
    e = eval extract theta black dim (S.toList positions)
    emax = fst $ maximumBy (\(s1, _) (s2, _) -> compare s1 s2) (V.toList e)
    candidates = filter (\(s, _) -> s == emax) (V.toList e)

maximumBy :: (a -> a -> Ordering) -> [a] -> a
maximumBy _ [] = error "empty list"
maximumBy cmp xs = foldl1 max' xs
  where
    max' x y = case cmp x y of GT -> x; _ -> y

eval ::
  (IntSet -> Int -> V.Vector Double) ->
  ThetaType ->
  IntSet ->
  Dimension ->
  [Pos] ->
  V.Vector (Double, (Pos, Int))
eval _ _ _ _ [] = V.empty
eval extract theta black dim (x : xs) =
  V.cons (score, (x, pos2Int dim x)) rest
  where
    score = evalOne extract theta black dim x
    rest = eval extract theta black dim xs

evalOne ::
  (IntSet -> Int -> V.Vector Double) ->
  ThetaType ->
  IntSet ->
  Dimension ->
  Pos ->
  Double
evalOne extract theta black dim pos = value feature theta
  where
    i = pos2Int dim pos
    feature = extract black i

sigmoid :: Double -> Double
sigmoid t = 1 / (1 + exp (-t))

values :: V.Vector Double -> ThetaType -> (Double, V.Vector Double)
values input (w1, w2, b1, b2)
  | V.last input > 0.1 = (V.last input * 10, V.replicate (M.nrows b1) 0.0)
  | otherwise = (out, hid)
  where
    initInput = V.init input
    w1x = M.getCol 1 $ w1 `M.multStd` M.colVector initInput
    hid = V.zipWith (\x y -> sigmoid (x + y)) (M.getCol 1 b1) w1x
    w2h = M.getElem 1 1 $ w2 `M.multStd` M.colVector hid
    out = sigmoid (w2h + M.getElem 1 1 b2)

value :: V.Vector Double -> ThetaType -> Double
value input theta = fst $ values input theta

updateTDState :: Pos -> TDAIState -> IO TDAIState
updateTDState pos state = execStateT (stateChange pos) state

stateChange :: Pos -> StateT TDAIState IO ()
stateChange pos = do
  st@(TDAIState dim winCond (black, white) slot scans fmap _ first dset _) <- get
  let pInt = pos2Int dim pos
      black' = S.insert pInt black
      allInput = extractFeatures fmap scans white winCond black pInt
      dset' = dset M.<|> M.colVector allInput
  put $
    st
      { emptySlot = S.delete pos slot,
        players = (white, black'),
        firstMove = not first,
        dataset = dset'
      }

finishTDGame :: GameResult -> TDAIState -> IO ()
finishTDGame r state = evalStateT (gameFinish r) state

gameFinish :: GameResult -> StateT TDAIState IO ()
gameFinish r = do
  first <- gets firstMove
  (_, m') <- gets featureMap
  let m = m' - 1
  t <- gets theta
  tF <- gets thetaFname
  dset <- gets dataset
  let final = case r of
        GameTie -> 0.5
        _ -> 1.0
      newTheta = trainNetwork final t dset
  liftIO $ do
    result1 <-
      try
        ( do
            let packed = packTheta m newTheta
            writeFile tF $ unlines $ map show (V.toList packed)
        ) ::
        IO (Either SomeException ())
    case result1 of
      Left _ -> return ()
      Right _ -> return ()
    result2 <- try (copyFile tF (tF ++ ".bak")) :: IO (Either SomeException ())
    case result2 of
      Left _ -> return ()
      Right _ -> return ()

trainNetwork :: Double -> ThetaType -> M.Matrix Double -> ThetaType
trainNetwork v' theta dataset = fst $ foldl' trainOne (theta, v') vdata
  where
    vdata = map (flip M.getCol dataset) (V.toList reverseOrder)
    reverseOrder = V.fromList $ reverse [1 .. M.ncols dataset]

trainOne :: (ThetaType, Double) -> V.Vector Double -> (ThetaType, Double)
trainOne (theta, v') step = (newTheta, prev)
  where
    (v'', h'') = values step theta
    (v, h) = if v'' > 1.0 then (v', h'') else (v'', h'')
    target = v' - v
    lambda = 0.8
    prev = 1 - (v + lambda * target)
    newTheta = foldr (\_ th -> optim th h step v target) theta [1 .. 50]

optim ::
  ThetaType ->
  V.Vector Double ->
  V.Vector Double ->
  Double ->
  Double ->
  ThetaType
optim old hidden input output target = (wh', wo', bh', bo')
  where
    (wh, wo, bh, bo) = old
    woV = M.getRow 1 wo
    bhV = M.getCol 1 bh
    boV = M.getElem 1 1 bo
    deltaO = -target * deriv output
    deltaH = V.zipWith (\a w -> deriv a * w * deltaO) hidden woV
    wo' = M.rowVector $ V.zipWith (\o h -> o - alpha * deltaO * h) woV hidden
    bo' = M.matrix 1 1 (\_ -> boV - alpha * deltaO)
    temp = M.colVector deltaH `M.multStd` M.rowVector input
    wh' =
      M.matrix
        (M.nrows wh)
        (M.ncols wh)
        (\(r, c) -> M.getElem r c wh - M.getElem r c temp)
    bh' = M.colVector $ V.zipWith (-) bhV (V.map (alpha *) deltaH)
    deriv a = a * (1 - a)
    alpha = 0.01