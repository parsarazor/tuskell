module TM
  ( TMDir(..)
  , TMTrans(..)
  , TM(..)
  , TMVerdict(..)
  , TMStep(..)
  , TMRunResult(..)
  , tmStateCount
  , tmAllStates
  , runTM
  , renderTape
  ) where

import Data.List (foldl')
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data TMDir = TML | TMR | TMS
  deriving (Eq, Ord, Show)

data TMTrans = TMTrans
  { tmtWrite :: Char
  , tmtDir   :: TMDir
  , tmtNext  :: Int
  } deriving (Eq, Ord, Show)

data TM = TM
  { tmAlpha   :: S.Set Char
  , tmStart   :: Int
  , tmAccept  :: S.Set Int
  , tmReject  :: S.Set Int
  , tmTrans   :: M.Map (Int, Char) [TMTrans]
  , tmNames   :: M.Map Int String
  } deriving (Eq, Show)

data TMVerdict = TMAccept | TMReject | TMTimeout Int
  deriving (Eq, Show)

data TMStep = TMStep
  { tmsIdx    :: Int
  , tmsState  :: Int
  , tmsNext   :: Int
  , tmsRead   :: Char
  , tmsWrite  :: Char
  , tmsDir    :: TMDir
  , tmsHead   :: Int
  , tmsTape   :: String
  } deriving (Eq, Show)

data TMRunResult = TMRunResult
  { tmrVerdict      :: TMVerdict
  , tmrSteps        :: Int
  , tmrCellsUsed    :: Int
  , tmrFinalTape    :: String
  , tmrTrace        :: [TMStep]
  , tmrVisitedNodes :: S.Set Int
  , tmrVisitedEdges :: S.Set (Int, Int)
  } deriving (Eq, Show)

tmStateCount :: TM -> Int
tmStateCount = M.size . tmNames

tmAllStates :: TM -> S.Set Int
tmAllStates = S.fromList . M.keys . tmNames

blankChar :: Char
blankChar = '_'

renderTape :: M.Map Int Char -> Int -> String
renderTape tape hd =
  let keys = hd : M.keys (M.filter (/= blankChar) tape)
      lo   = minimum keys
      hi   = maximum keys
      cell i =
        let c = M.findWithDefault blankChar i tape
        in if i == hd then "[" ++ [c] ++ "]" else " " ++ [c] ++ " "
  in concatMap cell [lo .. hi]

extractCleanTape :: M.Map Int Char -> String
extractCleanTape tape =
  let nonBlank = M.filter (/= blankChar) tape
  in if M.null nonBlank
       then ""
       else
         let lo = fst (M.findMin nonBlank)
             hi = fst (M.findMax nonBlank)
         in [ M.findWithDefault blankChar i tape | i <- [lo .. hi] ]

moveHead :: Int -> TMDir -> Int
moveHead hd TML = hd - 1
moveHead hd TMR = hd + 1
moveHead hd TMS = hd

isDeterministicTM :: TM -> Bool
isDeterministicTM tm = all (\ts -> length ts <= 1) (M.elems (tmTrans tm))

runTM :: Int -> TM -> String -> TMRunResult
runTM stepLimit tm inp
  | isDeterministicTM tm = runDetTM stepLimit tm inp
  | otherwise            = runNondetTM stepLimit tm inp

runDetTM :: Int -> TM -> String -> TMRunResult
runDetTM stepLimit tm inp =
  let initTape = M.fromList (zip [0..] inp)
  in go 0 (tmStart tm) 0 initTape (S.singleton 0) [] (S.singleton (tmStart tm)) S.empty
  where
    maxRecorded = 400

    go steps q hd tape cells revLog visN visE
      | S.member q (tmAccept tm) =
          TMRunResult TMAccept steps (S.size cells) (extractCleanTape tape) (reverse revLog) visN visE
      | S.member q (tmReject tm) =
          TMRunResult TMReject steps (S.size cells) (extractCleanTape tape) (reverse revLog) visN visE
      | steps >= stepLimit =
          TMRunResult (TMTimeout stepLimit) steps (S.size cells) (extractCleanTape tape) (reverse revLog) visN visE
      | otherwise =
          let ch = M.findWithDefault blankChar hd tape
          in case M.lookup (q, ch) (tmTrans tm) of
               Just (tr : _) ->
                 let tape'   = M.insert hd (tmtWrite tr) tape
                     hd'     = moveHead hd (tmtDir tr)
                     nxt     = tmtNext tr
                     cells'  = S.insert hd' cells
                     visN'   = S.insert nxt visN
                     visE'   = S.insert (q, nxt) visE
                     step    = TMStep (steps + 1) q nxt ch (tmtWrite tr) (tmtDir tr) hd' (renderTape tape' hd')
                     revLog' = if steps < maxRecorded then step : revLog else revLog
                 in go (steps + 1) nxt hd' tape' cells' revLog' visN' visE'
               _ ->
                 TMRunResult TMReject steps (S.size cells) (extractCleanTape tape) (reverse revLog) visN visE

runNondetTM :: Int -> TM -> String -> TMRunResult
runNondetTM maxConfigs tm inp =
  let initTape = M.fromList (zip [0..] inp)
      initCfg  = (tmStart tm, 0, initTape)
  in bfs [(initCfg, 0, S.singleton 0, [])] (S.singleton initCfg) 0 Nothing
  where
    bfs [] _ _ Nothing =
      TMRunResult TMReject 0 1 "" [] (S.singleton (tmStart tm)) S.empty
    bfs [] _ _ (Just lastRes) = lastRes
    bfs ((cfg@(q, hd, tape), depth, cells, path) : queue) vis explored mBest
      | explored >= maxConfigs =
          TMRunResult (TMTimeout maxConfigs) depth (S.size cells) (extractCleanTape tape)
            (reverse path) (nodesOf path) (edgesOf path)
      | S.member q (tmAccept tm) =
          TMRunResult TMAccept depth (S.size cells) (extractCleanTape tape)
            (reverse path) (nodesOf path) (edgesOf path)
      | S.member q (tmReject tm) =
          let curRes = TMRunResult TMReject depth (S.size cells) (extractCleanTape tape)
                         (reverse path) (nodesOf path) (edgesOf path)
          in bfs queue vis (explored + 1) (Just curRes)
      | otherwise =
          let ch  = M.findWithDefault blankChar hd tape
              trs = M.findWithDefault [] (q, ch) (tmTrans tm)
              moves =
                [ (nxtCfg, depth + 1, S.insert hd' cells, step : path)
                | tr <- trs
                , let tape'  = M.insert hd (tmtWrite tr) tape
                , let hd'    = moveHead hd (tmtDir tr)
                , let nxt    = tmtNext tr
                , let nxtCfg = (nxt, hd', tape')
                , S.notMember nxtCfg vis
                , let step = TMStep (depth + 1) q nxt ch (tmtWrite tr) (tmtDir tr) hd' (renderTape tape' hd')
                ]
              vis' = foldl' (\s (c, _, _, _) -> S.insert c s) vis moves
              fallback = if null moves
                           then Just (TMRunResult TMReject depth (S.size cells) (extractCleanTape tape)
                                        (reverse path) (nodesOf path) (edgesOf path))
                           else mBest
          in bfs (queue ++ moves) vis' (explored + 1) fallback

    nodesOf path = S.fromList (tmStart tm : concat [ [tmsState s, tmsNext s] | s <- path ])
    edgesOf path = S.fromList [ (tmsState s, tmsNext s) | s <- path ]
