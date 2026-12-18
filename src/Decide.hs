module Decide
  ( PCP(..)
  , PCPSolution(..)
  , PCPResult(..)
  , solvePCP
  , Lit(..)
  , Clause
  , SAT(..)
  , SATResult(..)
  , solveSAT
  , verifySAT
  , CliqueNode(..)
  , CliqueReduction(..)
  , reduceSATToClique
  ) where

import Data.List (isPrefixOf, nub, sort)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import qualified Data.Set as S

data PCP = PCP
  { pcpName  :: String
  , pcpTiles :: [(String, String)]
  } deriving (Eq, Show)

data PCPSolution = PCPSolution
  { pcpIndices  :: [Int]
  , pcpMatched  :: String
  , pcpExplored :: Int
  } deriving (Eq, Show)

data PCPResult
  = PCPMatch PCPSolution
  | PCPNoMatch Int
  | PCPLimitReached Int
  deriving (Eq, Show)

data PCPSide = TopExtra | BotExtra
  deriving (Eq, Ord, Show)

solvePCP :: Int -> PCP -> PCPResult
solvePCP maxDepth pcp
  | maxDepth <= 0 = PCPNoMatch 0
  | otherwise =
      let indexed = zip [1..] (pcpTiles pcp)
          initQ   = [ (st, [idx])
                    | (idx, (t, b)) <- indexed
                    , Just st <- [comparePair t b]
                    ]
          direct  = [ (idx, t) | (idx, (t, b)) <- indexed, t == b ]
      in case direct of
           ((idx, s) : _) -> PCPMatch (PCPSolution [idx] s 1)
           [] ->
             let initVis = S.fromList (map fst initQ)
             in bfs indexed (Seq.fromList initQ) initVis 0
  where
    maxExplored = 60000

    comparePair t b
      | t == b           = Nothing
      | b `isPrefixOf` t = Just (TopExtra, drop (length b) t)
      | t `isPrefixOf` b = Just (BotExtra, drop (length t) b)
      | otherwise        = Nothing

    bfs indexed queue vis explored = case Seq.viewl queue of
      Seq.EmptyL -> PCPNoMatch explored
      ((side, remStr), path) Seq.:< rest
        | explored >= maxExplored -> PCPLimitReached explored
        | length path >= maxDepth -> bfs indexed rest vis (explored + 1)
        | otherwise ->
            case stepTiles indexed side remStr path vis [] of
              Right sol -> PCPMatch (sol { pcpExplored = explored + 1 })
              Left (vis', nexts) -> bfs indexed (rest Seq.>< Seq.fromList nexts) vis' (explored + 1)

    stepTiles [] _ _ _ vis acc = Left (vis, reverse acc)
    stepTiles ((idx, (t, b)) : rest) side remStr path vis acc =
      let nt = case side of TopExtra -> remStr ++ t; BotExtra -> t
          nb = case side of BotExtra -> remStr ++ b; TopExtra -> b
          path' = path ++ [idx]
      in if nt == nb
           then
             let fullStr = concat [ fst (pcpTiles pcp !! (i - 1)) | i <- path' ]
             in Right (PCPSolution path' fullStr 0)
           else case comparePair nt nb of
             Just st | S.notMember st vis ->
               stepTiles rest side remStr path (S.insert st vis) ((st, path') : acc)
             _ ->
               stepTiles rest side remStr path vis acc

data Lit
  = Pos String
  | Neg String
  deriving (Eq, Ord, Show)

type Clause = [Lit]

data SAT = SAT
  { satName    :: String
  , satClauses :: [Clause]
  } deriving (Eq, Show)

data SATResult
  = SATModel (M.Map String Bool)
  | SATUnsat
  deriving (Eq, Show)

litVar :: Lit -> String
litVar (Pos v) = v
litVar (Neg v) = v

litSign :: Lit -> Bool
litSign (Pos _) = True
litSign (Neg _) = False

negateLit :: Lit -> Lit
negateLit (Pos v) = Neg v
negateLit (Neg v) = Pos v

satVars :: SAT -> [String]
satVars s = sort (nub [ litVar l | c <- satClauses s, l <- c ])

verifySAT :: SAT -> M.Map String Bool -> Bool
verifySAT sat env = all clauseTrue (satClauses sat)
  where
    clauseTrue = any litTrue
    litTrue (Pos v) = M.findWithDefault False v env
    litTrue (Neg v) = not (M.findWithDefault False v env)

solveSAT :: SAT -> SATResult
solveSAT sat =
  case dpll (satClauses sat) M.empty of
    Nothing -> SATUnsat
    Just env ->
      let fullEnv = L.foldl' (\m v -> M.insertWith (\_ old -> old) v False m) env (satVars sat)
      in SATModel fullEnv
  where
    dpll cs env
      | null cs     = Just env
      | any null cs = Nothing
      | otherwise   =
          case findUnit cs of
            Just lit ->
              let v = litVar lit
                  b = litSign lit
              in dpll (simplify v b cs) (M.insert v b env)
            Nothing ->
              case pickVar cs of
                Nothing -> Just env
                Just v  ->
                  case dpll (simplify v True cs) (M.insert v True env) of
                    Just sol -> Just sol
                    Nothing  -> dpll (simplify v False cs) (M.insert v False env)

    findUnit []         = Nothing
    findUnit ([l] : _)  = Just l
    findUnit (_ : rest) = findUnit rest

    pickVar []            = Nothing
    pickVar ((l : _) : _) = Just (litVar l)
    pickVar ([] : rest)   = pickVar rest

    simplify v b = foldr step []
      where
        satLit  = if b then Pos v else Neg v
        deadLit = if b then Neg v else Pos v
        step c acc
          | satLit `elem` c = acc
          | otherwise       = filter (/= deadLit) c : acc

data CliqueNode = CliqueNode
  { clqId     :: Int
  , clqClause :: Int
  , clqLit    :: Lit
  } deriving (Eq, Ord, Show)

data CliqueReduction = CliqueReduction
  { crSatName        :: String
  , crK              :: Int
  , crNodes          :: [CliqueNode]
  , crEdges          :: [(Int, Int)]
  , crModel          :: Maybe (M.Map String Bool)
  , crClique         :: [Int]
  , crWitnessSkipped :: Bool
  } deriving (Eq, Show)

reduceSATToClique :: SAT -> CliqueReduction
reduceSATToClique sat =
  let indexedNodes =
        zipWith (\nid (cIdx, lit) -> CliqueNode nid cIdx lit) [0..]
          [ (ci, l)
          | (ci, cl) <- zip [1..] (satClauses sat)
          , l <- cl
          ]
      edges =
        [ (clqId u, clqId v)
        | u <- indexedNodes
        , v <- indexedNodes
        , clqId u < clqId v
        , clqClause u /= clqClause v
        , clqLit u /= negateLit (clqLit v)
        ]
      k = length (satClauses sat)
      numVars = length (satVars sat)
      (mModel, cliqueIds, skipped)
        | numVars > 20 = (Nothing, [], True)
        | otherwise = case solveSAT sat of
            SATUnsat     -> (Nothing, [], False)
            SATModel env ->
              let chosen =
                    [ clqId nd
                    | ci <- [1 .. k]
                    , let cands = [ n | n <- indexedNodes, clqClause n == ci, evalLit env (clqLit n) ]
                    , nd : _ <- [cands]
                    ]
              in (Just env, chosen, False)
  in CliqueReduction (satName sat) k indexedNodes edges mModel cliqueIds skipped
  where
    evalLit env (Pos v) = M.findWithDefault False v env
    evalLit env (Neg v) = not (M.findWithDefault False v env)
