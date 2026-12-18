module PDA
  ( PDATrans(..)
  , PDA(..)
  , PDAStep(..)
  , PDARunResult(..)
  , pdaStateCount
  , pdaAllStates
  , runPDA
  ) where

import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import qualified Data.Set as S

data PDATrans = PDATrans
  { ptIn   :: Maybe Char
  , ptPop  :: Maybe String
  , ptPush :: [String]
  , ptNext :: Int
  } deriving (Eq, Ord, Show)

data PDA = PDA
  { pAlpha  :: S.Set Char
  , pStart  :: Int
  , pAccept :: S.Set Int
  , pTrans  :: M.Map Int [PDATrans]
  , pNames  :: M.Map Int String
  } deriving (Eq, Show)

data PDAStep = PDAStep
  { psIdx    :: Int
  , psFrom   :: Int
  , psTo     :: Int
  , psRead   :: Maybe Char
  , psPop    :: Maybe String
  , psPush   :: [String]
  , psPos    :: Int
  , psStack  :: [String]
  } deriving (Eq, Show)

data PDARunResult = PDARunResult
  { pdaAccepted     :: Bool
  , pdaTimedOut     :: Bool
  , pdaSteps        :: [PDAStep]
  , pdaConfigsUsed  :: Int
  , pdaMaxStack     :: Int
  , pdaVisitedNodes :: S.Set Int
  , pdaVisitedEdges :: S.Set (Int, Int)
  } deriving (Eq, Show)

pdaStateCount :: PDA -> Int
pdaStateCount = M.size . pNames

pdaAllStates :: PDA -> S.Set Int
pdaAllStates = S.fromList . M.keys . pNames

runPDA :: Int -> PDA -> String -> PDARunResult
runPDA maxConfigs pda inp =
  let initCfg = (pStart pda, 0, [])
      initVis = S.singleton initCfg
  in bfs (Seq.singleton (initCfg, [])) initVis 0 0 []
  where
    nLen = length inp

    bfs queue vis explored maxSt bestPath = case Seq.viewl queue of
      Seq.EmptyL ->
        mkResult False False (reverse bestPath) explored maxSt
      ((q, pos, stk), path) Seq.:< rest
        | explored >= maxConfigs ->
            mkResult False True (reverse bestPath) explored maxSt
        | pos == nLen && S.member q (pAccept pda) ->
            mkResult True False (reverse path) (explored + 1) (max maxSt (length stk))
        | otherwise ->
            let nextBest = if length path > length bestPath then path else bestPath
                curMax   = max maxSt (length stk)
                trs      = M.findWithDefault [] q (pTrans pda)
                curChar  = if pos < nLen then Just (inp !! pos) else Nothing
                moves    = [ (nxtCfg, step : path)
                           | tr <- trs
                           , Just (nxtPos, nxtStk) <- [applyTrans pos curChar stk tr]
                           , let nxtCfg = (ptNext tr, nxtPos, nxtStk)
                           , S.notMember nxtCfg vis
                           , let step = PDAStep (length path + 1) q (ptNext tr)
                                          (ptIn tr) (ptPop tr) (ptPush tr) nxtPos nxtStk
                           ]
                vis'     = L.foldl' (\s (c, _) -> S.insert c s) vis moves
            in bfs (rest Seq.>< Seq.fromList moves) vis' (explored + 1) curMax nextBest

    applyTrans pos mCur stk tr = do
      nxtPos <- case ptIn tr of
                  Nothing -> Just pos
                  Just c  -> if mCur == Just c then Just (pos + 1) else Nothing
      restStk <- case ptPop tr of
                   Nothing -> Just stk
                   Just p  -> case stk of
                                (top : xs) | top == p -> Just xs
                                _                     -> Nothing
      Just (nxtPos, ptPush tr ++ restStk)

    mkResult acc tout steps explored maxSt =
      let visN = S.fromList (pStart pda : concat [ [psFrom s, psTo s] | s <- steps ])
          visE = S.fromList [ (psFrom s, psTo s) | s <- steps ]
      in PDARunResult
           { pdaAccepted     = acc
           , pdaTimedOut     = tout
           , pdaSteps        = steps
           , pdaConfigsUsed  = explored
           , pdaMaxStack     = maxSt
           , pdaVisitedNodes = visN
           , pdaVisitedEdges = visE
           }
