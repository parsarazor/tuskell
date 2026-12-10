module TM
  ( TMDir(..)
  , TMTrans(..)
  , TM(..)
  , TMVerdict(..)
  , TMStep(..)
  , TMRunResult(..)
  , tmStateCount
  , tmAllStates
  , isDeterministicTM
  , runTM
  , runTMProfile
  , renderTape
  ) where

import Data.List (foldl')
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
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
moveHead hd TML = max 0 (hd - 1)
moveHead hd TMR = hd + 1
moveHead hd TMS = hd

isDeterministicTM :: TM -> Bool
isDeterministicTM tm = all (\ts -> length ts <= 1) (M.elems (tmTrans tm))

runTM :: Int -> TM -> String -> TMRunResult
runTM stepLimit tm inp
  | isDeterministicTM tm = runDetTM stepLimit tm inp
  | otherwise            = runNondetTM False stepLimit tm inp

runTMProfile :: Int -> TM -> String -> TMRunResult
runTMProfile stepLimit tm inp
  | isDeterministicTM tm = runDetTM stepLimit tm inp
  | otherwise            = runNondetTM True stepLimit tm inp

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

runNondetTM :: Bool -> Int -> TM -> String -> TMRunResult
runNondetTM worstCase stepLimit tm inp =
  let initTape = M.fromList (zip [0..] inp)
      initCfg  = (tmStart tm, 0, initTape)
      initAnc  = S.singleton initCfg
  in bfs (Seq.singleton (initCfg, 0, S.singleton 0, [], initAnc))
         (S.singleton initCfg) M.empty 0 0 1 Nothing M.empty Nothing Nothing
  where
    maxConfigs = max 50000 (stepLimit * 100)

    mkTimeoutRes depth cells tape path =
      TMRunResult (TMTimeout stepLimit) depth (S.size cells) (extractCleanTape tape)
        (reverse path) (nodesOf path) (edgesOf path)

    -- 3-color DFS cycle detection over the discovered configuration graph;
    -- returns the configurations on a detected cycle so the timeout trace
    -- can be attributed to an actual cycling branch.
    findGraphCycle adj = goAll (M.keys adj) S.empty S.empty
      where
        goAll [] _ _ = Nothing
        goAll (u : us) visiting done
          | S.member u done = goAll us visiting done
          | otherwise =
              case dfs u [] visiting done of
                (Just cyc, _, _)      -> Just cyc
                (Nothing, vis', done') -> goAll us vis' done'

        dfs u stack visiting done =
          let visiting1 = S.insert u visiting
              stack1    = u : stack
              nbrs      = M.findWithDefault [] u adj
          in case stepNbrs nbrs stack1 visiting1 done of
               (Just cyc, v', d') -> (Just cyc, v', d')
               (Nothing, v', d')  -> (Nothing, S.delete u v', S.insert u d')

        stepNbrs [] _ visiting done = (Nothing, visiting, done)
        stepNbrs (v : vs) stack visiting done
          | S.member v visiting =
              let cyc = v : takeWhile (/= v) stack
              in (Just cyc, visiting, done)
          | S.member v done     = stepNbrs vs stack visiting done
          | otherwise =
              case dfs v stack visiting done of
                (Just cyc, v', d') -> (Just cyc, v', d')
                (Nothing, v', d')  -> stepNbrs vs stack v' d'

    firstCycleRes [] _ = Nothing
    firstCycleRes (c : cs) cands =
      case M.lookup c cands of
        Just r  -> Just r
        Nothing -> firstCycleRes cs cands

    bfs queue vis adj explored maxDepth maxCells mTimeout cycleCands mAcc mLast = case Seq.viewl queue of
      Seq.EmptyL ->
        let effectiveTimeout =
              case mTimeout of
                Just tRes -> Just tRes
                Nothing ->
                  case findGraphCycle adj of
                    Just cyc ->
                      Just $ case firstCycleRes cyc cycleCands of
                        Just cRes -> cRes
                        Nothing   -> TMRunResult (TMTimeout stepLimit) maxDepth maxCells "" [] (S.singleton (tmStart tm)) S.empty
                    Nothing -> Nothing
        in case (worstCase, effectiveTimeout, mAcc) of
             (True, Just tRes, _) ->
               tRes { tmrSteps = max maxDepth (tmrSteps tRes)
                    , tmrCellsUsed = max maxCells (tmrCellsUsed tRes)
                    }
             (_, _, Just accRes) ->
               if worstCase
                 then accRes { tmrSteps = max maxDepth (tmrSteps accRes)
                             , tmrCellsUsed = max maxCells (tmrCellsUsed accRes)
                             }
                 else accRes
             (_, Just tRes, Nothing) ->
               tRes { tmrSteps = max maxDepth (tmrSteps tRes)
                    , tmrCellsUsed = max maxCells (tmrCellsUsed tRes)
                    }
             (_, Nothing, Nothing) ->
               case mLast of
                 Just lastRes ->
                   if worstCase
                     then lastRes { tmrSteps = max maxDepth (tmrSteps lastRes)
                                  , tmrCellsUsed = max maxCells (tmrCellsUsed lastRes)
                                  }
                     else lastRes
                 Nothing ->
                   TMRunResult TMReject maxDepth maxCells "" [] (S.singleton (tmStart tm)) S.empty
      (cfg@(q, hd, tape), depth, cells, path, anc) Seq.:< rest
        | explored >= maxConfigs ->
            let tRes = maybe (mkTimeoutRes depth cells tape path) id mTimeout
            in tRes { tmrSteps = max maxDepth (tmrSteps tRes)
                    , tmrCellsUsed = max maxCells (tmrCellsUsed tRes)
                    }
        | S.member q (tmAccept tm) ->
            let accRes = TMRunResult TMAccept depth (S.size cells) (extractCleanTape tape)
                           (reverse path) (nodesOf path) (edgesOf path)
                maxD'  = max maxDepth depth
                maxC'  = max maxCells (S.size cells)
            in if worstCase
                 then bfs rest vis adj (explored + 1) maxD' maxC' mTimeout cycleCands (Just (maybe accRes id mAcc)) mLast
                 else accRes
        | S.member q (tmReject tm) ->
            let curRes = TMRunResult TMReject depth (S.size cells) (extractCleanTape tape)
                           (reverse path) (nodesOf path) (edgesOf path)
            in bfs rest vis adj (explored + 1) (max maxDepth depth) (max maxCells (S.size cells)) mTimeout cycleCands mAcc (Just curRes)
        | depth >= stepLimit ->
            let tRes = Just (maybe (mkTimeoutRes depth cells tape path) id mTimeout)
            in bfs rest vis adj (explored + 1) (max maxDepth depth) (max maxCells (S.size cells)) tRes cycleCands mAcc mLast
        | otherwise ->
            let ch  = M.findWithDefault blankChar hd tape
                trs = M.findWithDefault [] (q, ch) (tmTrans tm)
                allNext =
                  [ (nxtCfg, depth + 1, S.insert hd' cells, step : path, S.insert nxtCfg anc)
                  | tr <- trs
                  , let tape'  = M.insert hd (tmtWrite tr) tape
                  , let hd'    = moveHead hd (tmtDir tr)
                  , let nxt    = tmtNext tr
                  , let nxtCfg = (nxt, hd', tape')
                  , let step   = TMStep (depth + 1) q nxt ch (tmtWrite tr) (tmtDir tr) hd' (renderTape tape' hd')
                  ]
                nextCfgs = [ c | (c, _, _, _, _) <- allNext ]
                adj'     = if null nextCfgs then adj else M.insertWith (++) cfg nextCfgs adj
                sawCycle = any (\(c, _, _, _, _) -> S.member c anc) allNext
                sawVis   = any (\(c, _, _, _, _) -> S.member c vis) allNext
                moves    = filter (\(c, _, _, _, _) ->
                                    S.notMember c anc && (worstCase || S.notMember c vis)) allNext
                vis'     = if worstCase
                             then vis
                             else foldl' (\s (c, _, _, _, _) -> S.insert c s) vis moves
                mTimeout' = if sawCycle
                              then Just (maybe (mkTimeoutRes depth cells tape path) id mTimeout)
                              else mTimeout
                cycleCands' = if sawVis
                                then M.insertWith (\_ old -> old) cfg (mkTimeoutRes depth cells tape path) cycleCands
                                else cycleCands
                fallback = if null trs
                             then Just (TMRunResult TMReject depth (S.size cells) (extractCleanTape tape)
                                          (reverse path) (nodesOf path) (edgesOf path))
                             else mLast
            in bfs (rest Seq.>< Seq.fromList moves) vis' adj' (explored + 1)
                 (max maxDepth depth) (max maxCells (S.size cells))
                 mTimeout' cycleCands' mAcc fallback

    nodesOf path = S.fromList (tmStart tm : concat [ [tmsState s, tmsNext s] | s <- path ])
    edgesOf path = S.fromList [ (tmsState s, tmsNext s) | s <- path ]
