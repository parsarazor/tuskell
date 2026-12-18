module Automata
  ( DFA(..)
  , NFA(..)
  , Mealy(..)
  , dfaAllStates
  , nfaAllStates
  , mealyAllStates
  , dfaStateCount
  , nfaStateCount
  , mealyStateCount
  , dfaComplete
  , dfaReachable
  , nfaReachable
  , mealyReachable
  , dfaPruneUnreachable
  , mealyPruneUnreachable
  , dfaAccepts
  , nfaAccepts
  , mealyRun
  , epsClosure
  , epsClosureWithEdges
  , nfaMove
  , determinize
  , determinizeWithLimit
  , defaultDeterminizeStateCap
  , determinizeLimitMessage
  , minimize
  , minimizeMealy
  , complementDFA
  , productDFA
  , concatNFA
  , starNFA
  , composeMealy
  , dfaEquivalent
  , mealyEquivalent
  , dfaIsEmpty
  , dfaSubset
  , dfaIsInfinite
  , dfaToNFA
  , detectDeadState
  ) where

import Data.List (intercalate)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq
import qualified Data.Set as S

freshStateName :: String -> M.Map Int String -> String
freshStateName base existing =
  let used = S.fromList (M.elems existing)
      go k =
        let cand = base ++ "_" ++ show k
        in if S.notMember cand used then cand else go (k + 1)
  in if S.notMember base used
       then base
       else go (1 :: Int)

data DFA = DFA
  { dAlpha  :: S.Set Char
  , dStart  :: Int
  , dAccept :: S.Set Int
  , dTrans  :: M.Map (Int, Char) Int
  , dNames  :: M.Map Int String
  , dDead   :: Maybe Int
  } deriving (Eq, Show)

data NFA = NFA
  { nAlpha  :: S.Set Char
  , nStart  :: Int
  , nAccept :: S.Set Int
  , nTrans  :: M.Map (Int, Maybe Char) (S.Set Int)
  , nNames  :: M.Map Int String
  } deriving (Eq, Show)

data Mealy = Mealy
  { mInAlpha  :: S.Set Char
  , mOutAlpha :: S.Set Char
  , mStart    :: Int
  , mTrans    :: M.Map (Int, Char) (String, Int)
  , mNames    :: M.Map Int String
  } deriving (Eq, Show)

dfaAllStates :: DFA -> S.Set Int
dfaAllStates d = S.fromList (M.keys (dNames d))

nfaAllStates :: NFA -> S.Set Int
nfaAllStates n = S.fromList (M.keys (nNames n))

mealyAllStates :: Mealy -> S.Set Int
mealyAllStates m = S.fromList (M.keys (mNames m))

dfaStateCount :: DFA -> Int
dfaStateCount = M.size . dNames

nfaStateCount :: NFA -> Int
nfaStateCount = M.size . nNames

mealyStateCount :: Mealy -> Int
mealyStateCount = M.size . mNames

detectDeadState :: DFA -> Maybe Int
detectDeadState d =
  let qs = S.toList (dfaAllStates d)
      as = S.toList (dAlpha d)
      isDead q =
        q /= dStart d
        && S.notMember q (dAccept d)
        && not (null as)
        && all (\a -> M.lookup (q, a) (dTrans d) == Just q) as
  in case filter isDead qs of
       (q : _) -> Just q
       []      -> Nothing

dfaComplete :: DFA -> DFA
dfaComplete d =
  let qs = S.toList (dfaAllStates d)
      as = S.toList (dAlpha d)
      missing = [ (q, a) | q <- qs, a <- as, M.notMember (q, a) (dTrans d) ]
  in if null missing
       then d { dDead = detectDeadState d }
       else
         let deadId = case dDead d of
                        Just k  -> k
                        Nothing -> 1 + L.foldl' max (-1) qs
             names' = M.insertWith (\_ old -> old) deadId (freshStateName "DEAD" (dNames d)) (dNames d)
             trans1 = L.foldl' (\m (q, a) -> M.insert (q, a) deadId m) (dTrans d) missing
             trans2 = L.foldl' (\m a -> M.insert (deadId, a) deadId m) trans1 as
         in d { dTrans = trans2, dNames = names', dDead = Just deadId }

dfaReachable :: DFA -> S.Set Int
dfaReachable d = bfs (Seq.singleton (dStart d)) (S.singleton (dStart d))
  where
    as = S.toList (dAlpha d)
    bfs queue vis = case Seq.viewl queue of
      Seq.EmptyL -> vis
      q Seq.:< qs ->
        let nexts = [ t | a <- as, Just t <- [M.lookup (q, a) (dTrans d)], S.notMember t vis ]
            vis'  = L.foldl' (flip S.insert) vis nexts
        in bfs (qs Seq.>< Seq.fromList nexts) vis'

nfaReachable :: NFA -> S.Set Int
nfaReachable n = bfs (Seq.singleton (nStart n)) (S.singleton (nStart n))
  where
    syms = Nothing : map Just (S.toList (nAlpha n))
    bfs queue vis = case Seq.viewl queue of
      Seq.EmptyL -> vis
      q Seq.:< qs ->
        let nexts = [ t
                    | sym <- syms
                    , t <- S.toList (M.findWithDefault S.empty (q, sym) (nTrans n))
                    , S.notMember t vis
                    ]
            vis'  = L.foldl' (flip S.insert) vis nexts
        in bfs (qs Seq.>< Seq.fromList nexts) vis'

mealyReachable :: Mealy -> S.Set Int
mealyReachable m = bfs (Seq.singleton (mStart m)) (S.singleton (mStart m))
  where
    as = S.toList (mInAlpha m)
    bfs queue vis = case Seq.viewl queue of
      Seq.EmptyL -> vis
      q Seq.:< qs ->
        let nexts = [ t | a <- as, Just (_, t) <- [M.lookup (q, a) (mTrans m)], S.notMember t vis ]
            vis'  = L.foldl' (flip S.insert) vis nexts
        in bfs (qs Seq.>< Seq.fromList nexts) vis'

dfaPruneUnreachable :: DFA -> DFA
dfaPruneUnreachable d =
  let reach   = dfaReachable d
      accept' = S.intersection reach (dAccept d)
      trans'  = M.filterWithKey (\(q, _) t -> S.member q reach && S.member t reach) (dTrans d)
      names'  = M.filterWithKey (\q _ -> S.member q reach) (dNames d)
      d'      = d { dAccept = accept', dTrans = trans', dNames = names' }
  in d' { dDead = detectDeadState d' }

mealyPruneUnreachable :: Mealy -> Mealy
mealyPruneUnreachable m =
  let reach  = mealyReachable m
      trans' = M.filterWithKey (\(q, _) (_, t) -> S.member q reach && S.member t reach) (mTrans m)
      names' = M.filterWithKey (\q _ -> S.member q reach) (mNames m)
  in m { mTrans = trans', mNames = names' }

dfaAccepts :: DFA -> String -> Bool
dfaAccepts d = go (dStart d)
  where
    go q [] = S.member q (dAccept d)
    go q (c : cs) = case M.lookup (q, c) (dTrans d) of
      Just nxt -> go nxt cs
      Nothing  -> False

epsClosureWithEdges :: NFA -> S.Set Int -> (S.Set Int, [(Int, Int)])
epsClosureWithEdges n initSet = bfs (Seq.fromList (S.toList initSet)) initSet []
  where
    bfs queue vis edges = case Seq.viewl queue of
      Seq.EmptyL -> (vis, reverse edges)
      q Seq.:< qs ->
        let targets  = S.toList (M.findWithDefault S.empty (q, Nothing) (nTrans n))
            newEdges = [ (q, t) | t <- targets ]
            newNodes = [ t | t <- targets, S.notMember t vis ]
            vis'     = L.foldl' (flip S.insert) vis newNodes
        in bfs (qs Seq.>< Seq.fromList newNodes) vis' (reverse newEdges ++ edges)

epsClosure :: NFA -> S.Set Int -> S.Set Int
epsClosure n = fst . epsClosureWithEdges n

nfaMove :: NFA -> S.Set Int -> Char -> S.Set Int
nfaMove n qs a =
  S.unions [ M.findWithDefault S.empty (q, Just a) (nTrans n) | q <- S.toList qs ]

nfaAccepts :: NFA -> String -> Bool
nfaAccepts n str =
  let startSet = epsClosure n (S.singleton (nStart n))
      finalSet = L.foldl' (\cur c -> epsClosure n (nfaMove n cur c)) startSet str
  in not (S.null (S.intersection finalSet (nAccept n)))

mealyRun :: Mealy -> String -> Either String String
mealyRun m = go (mStart m) []
  where
    sname q = M.findWithDefault ("q" ++ show q) q (mNames m)
    go _ acc [] = Right (concat (reverse acc))
    go q acc (c : cs) =
      case M.lookup (q, c) (mTrans m) of
        Just (outStr, nxt) -> go nxt (outStr : acc) cs
        Nothing -> Left $ "Halted: no transition from state '" ++ sname q ++ "' on '" ++ [c] ++ "'"

defaultDeterminizeStateCap :: Int
defaultDeterminizeStateCap = 200000

determinizeLimitMessage :: String -> Int -> String
determinizeLimitMessage operation cap =
  operation ++ " exceeded " ++ show cap
  ++ " DFA states (subset construction is exponential in the worst case)"

determinize :: NFA -> DFA
determinize n = either error id (determinizeWithLimit defaultDeterminizeStateCap n)

determinizeWithLimit :: Int -> NFA -> Either String DFA
determinizeWithLimit cap n
  | cap < 1   = Left (determinizeLimitMessage "determinize" cap)
  | otherwise =
      case bfs (Seq.singleton (startSet, 0)) initMap 1 M.empty of
        Left () -> Left (determinizeLimitMessage "determinize" cap)
        Right (idMap, transMap) ->
          let subsetName ss
                | S.null ss = "DEAD"
                | otherwise =
                    "{" ++ intercalate "," [ M.findWithDefault ("q" ++ show q) q (nNames n)
                                           | q <- S.toList ss ] ++ "}"

              namesMap = M.fromList [ (sid, subsetName ss) | (ss, sid) <- M.toList idMap ]
              accSet   = S.fromList [ sid | (ss, sid) <- M.toList idMap
                                          , not (S.null (S.intersection ss (nAccept n))) ]
              rawDFA   = DFA alpha 0 accSet transMap namesMap Nothing
          in Right (rawDFA { dDead = detectDeadState rawDFA })
  where
    alpha    = nAlpha n
    as       = S.toList alpha
    startSet = epsClosure n (S.singleton (nStart n))
    initMap  = M.singleton startSet 0

    bfs queue seen nextId tr = case Seq.viewl queue of
      Seq.EmptyL -> Right (seen, tr)
      (ss, sid) Seq.:< rest ->
        case L.foldl' (step sid ss) (Right (rest, seen, nextId, tr)) as of
          Left () -> Left ()
          Right (queue', seen', nextId', tr') -> bfs queue' seen' nextId' tr'

    step sid ss acc a = case acc of
      Left () -> Left ()
      Right (qAcc, seen, nextId, tr) ->
        let nxtSet = epsClosure n (nfaMove n ss a)
        in case M.lookup nxtSet seen of
             Just tid ->
               Right (qAcc, seen, nextId, M.insert (sid, a) tid tr)
             Nothing
               | nextId >= cap -> Left ()
               | otherwise ->
                   let tid = nextId
                   in Right ( qAcc Seq.|> (nxtSet, tid)
                            , M.insert nxtSet tid seen
                            , nextId + 1
                            , M.insert (sid, a) tid tr
                            )

minimize :: DFA -> DFA
minimize dInput =
  let d        = dfaPruneUnreachable (dfaComplete dInput)
      qs       = S.toList (dfaAllStates d)
      as       = S.toList (dAlpha d)
      initCls  = M.fromList [ (q, if S.member q (dAccept d) then (1 :: Int) else 0) | q <- qs ]
      finalCls = refine initCls

      refine cls =
        let sig q   = (cls M.! q, [ cls M.! (dTrans d M.! (q, a)) | a <- as ])
            grouped = M.fromListWith (++) [ (sig q, [q]) | q <- qs ]
            groups  = M.elems grouped
            newCls  = M.fromList [ (q, cid) | (cid, members) <- zip [0..] groups, q <- members ]
        in if length groups == M.size (M.fromList [ (c, ()) | c <- M.elems cls ])
             then newCls
             else refine newCls

      startOrigCid = finalCls M.! dStart d
      allCids      = S.toList (S.fromList (M.elems finalCls))
      orderedCids  = startOrigCid : filter (/= startOrigCid) allCids
      remap        = M.fromList (zip orderedCids [0..])
      cidOf q      = remap M.! (finalCls M.! q)

      membersByCid :: M.Map Int [Int]
      membersByCid = M.fromListWith (++) [ (cidOf q, [q]) | q <- qs ]

      newStart  = cidOf (dStart d)
      newAccept = S.fromList [ cidOf q | q <- S.toList (dAccept d) ]
      newTrans  = M.fromList
        [ ((cid, a), cidOf (dTrans d M.! (rep, a)))
        | (cid, rep : _) <- M.toList membersByCid
        , a <- as
        ]

      className cid members =
        let origNames = [ M.findWithDefault ("q" ++ show q) q (dNames d) | q <- members ]
            joined    = intercalate "/" origNames
        in case origNames of
             [single] -> single
             _ | length joined <= 18 -> joined
               | otherwise           -> "S" ++ show cid

      newNames   = M.mapWithKey className membersByCid
      res        = DFA (dAlpha d) newStart newAccept newTrans newNames Nothing
      deadSt     = detectDeadState res
      finalNames = case deadSt of
                     Just dk -> M.insert dk "DEAD" newNames
                     Nothing -> newNames
  in res { dNames = finalNames, dDead = deadSt }

minimizeMealy :: Mealy -> Mealy
minimizeMealy mInput =
  let m        = mealyPruneUnreachable mInput
      qs       = S.toList (mealyAllStates m)
      as       = S.toList (mInAlpha m)
      outSig q = [ fmap fst (M.lookup (q, a) (mTrans m)) | a <- as ]
      initGrps = M.elems $ M.fromListWith (++) [ (outSig q, [q]) | q <- qs ]
      initCls  = M.fromList [ (q, cid) | (cid, grp) <- zip [(0 :: Int)..] initGrps, q <- grp ]
      finalCls = refine initCls

      refine cls =
        let sig q =
              ( cls M.! q
              , [ fmap (\(o, t) -> (o, cls M.! t)) (M.lookup (q, a) (mTrans m)) | a <- as ]
              )
            groups = M.elems $ M.fromListWith (++) [ (sig q, [q]) | q <- qs ]
            newCls = M.fromList [ (q, cid) | (cid, grp) <- zip [0..] groups, q <- grp ]
        in if length groups == M.size (M.fromList [ (c, ()) | c <- M.elems cls ])
             then newCls
             else refine newCls

      startOrigCid = finalCls M.! mStart m
      allCids      = S.toList (S.fromList (M.elems finalCls))
      orderedCids  = startOrigCid : filter (/= startOrigCid) allCids
      remap        = M.fromList (zip orderedCids [0..])
      cidOf q      = remap M.! (finalCls M.! q)

      membersByCid :: M.Map Int [Int]
      membersByCid = M.fromListWith (++) [ (cidOf q, [q]) | q <- qs ]

      newStart = cidOf (mStart m)
      newTrans = M.fromList
        [ ((cid, a), (o, cidOf t))
        | (cid, rep : _) <- M.toList membersByCid
        , a <- as
        , Just (o, t) <- [M.lookup (rep, a) (mTrans m)]
        ]

      className cid members =
        let origNames = [ M.findWithDefault ("q" ++ show q) q (mNames m) | q <- members ]
            joined    = intercalate "/" origNames
        in case origNames of
             [single] -> single
             _ | length joined <= 18 -> joined
               | otherwise           -> "S" ++ show cid

      newNames = M.mapWithKey className membersByCid
  in Mealy (mInAlpha m) (mOutAlpha m) newStart newTrans newNames

complementDFA :: DFA -> DFA
complementDFA dInput =
  let d   = dfaComplete dInput
      acc = S.difference (dfaAllStates d) (dAccept d)
      res = d { dAccept = acc, dDead = Nothing }
  in res { dDead = detectDeadState res }

productDFA :: (Bool -> Bool -> Bool) -> DFA -> DFA -> DFA
productDFA op d1Raw d2Raw =
  let alpha = S.union (dAlpha d1Raw) (dAlpha d2Raw)
      d1    = dfaComplete (d1Raw { dAlpha = alpha })
      d2    = dfaComplete (d2Raw { dAlpha = alpha })
      as    = S.toList alpha
      startPair = (dStart d1, dStart d2)
      initMap   = M.singleton startPair 0
      (idMap, transMap) = bfs (Seq.singleton (startPair, 0)) initMap 1 M.empty

      bfs queue seen nextId tr = case Seq.viewl queue of
        Seq.EmptyL -> (seen, tr)
        (pair, pid) Seq.:< rest ->
          let (queue', seen', nextId', tr') =
                L.foldl' (step pid pair) (rest, seen, nextId, tr) as
          in bfs queue' seen' nextId' tr'

      step pid (q1, q2) (qAcc, seen, nextId, tr) a =
        let nxt = (dTrans d1 M.! (q1, a), dTrans d2 M.! (q2, a))
        in case M.lookup nxt seen of
             Just tid ->
               (qAcc, seen, nextId, M.insert (pid, a) tid tr)
             Nothing ->
               let tid = nextId
               in ( qAcc Seq.|> (nxt, tid)
                  , M.insert nxt tid seen
                  , nextId + 1
                  , M.insert (pid, a) tid tr
                  )

      pairName (q1, q2) =
        "(" ++ M.findWithDefault (show q1) q1 (dNames d1)
        ++ "," ++ M.findWithDefault (show q2) q2 (dNames d2) ++ ")"

      namesMap = M.fromList [ (pid, pairName p) | (p, pid) <- M.toList idMap ]
      accSet   = S.fromList
        [ pid
        | ((q1, q2), pid) <- M.toList idMap
        , op (S.member q1 (dAccept d1)) (S.member q2 (dAccept d2))
        ]
      raw = DFA alpha 0 accSet transMap namesMap Nothing
  in raw { dDead = detectDeadState raw }

concatNFA :: NFA -> NFA -> NFA
concatNFA n1 n2 =
  let offset = 1 + L.foldl' max (-1) (M.keys (nNames n1))
      shift q = q + offset
      names1 = M.map (\s -> "L_" ++ s) (nNames n1)
      names2 = M.fromList [ (shift q, "R_" ++ s) | (q, s) <- M.toList (nNames n2) ]
      trans2 = M.fromList [ ((shift q, sym), S.map shift ts) | ((q, sym), ts) <- M.toList (nTrans n2) ]
      bridge = M.fromListWith S.union
                 [ ((acc1, Nothing), S.singleton (shift (nStart n2)))
                 | acc1 <- S.toList (nAccept n1)
                 ]
      allTrans = M.unionWith S.union (nTrans n1) (M.unionWith S.union trans2 bridge)
  in NFA
       { nAlpha  = S.union (nAlpha n1) (nAlpha n2)
       , nStart  = nStart n1
       , nAccept = S.map shift (nAccept n2)
       , nTrans  = allTrans
       , nNames  = M.union names1 names2
       }

starNFA :: NFA -> NFA
starNFA n =
  let newStart = 1 + L.foldl' max (-1) (M.keys (nNames n))
      names'   = M.insert newStart (freshStateName "S_star" (nNames n)) (nNames n)
      startEps = M.singleton (newStart, Nothing) (S.singleton (nStart n))
      loopBack = M.fromListWith S.union
                   [ ((acc, Nothing), S.singleton (nStart n))
                   | acc <- S.toList (nAccept n)
                   ]
      trans'   = M.unionWith S.union (nTrans n) (M.unionWith S.union startEps loopBack)
  in NFA
       { nAlpha  = nAlpha n
       , nStart  = newStart
       , nAccept = S.insert newStart (nAccept n)
       , nTrans  = trans'
       , nNames  = names'
       }

composeMealy :: Mealy -> Mealy -> Mealy
composeMealy m1 m2 =
  let as        = S.toList (mInAlpha m1)
      startPair = (mStart m1, mStart m2)
      initMap   = M.singleton startPair 0
      (idMap, transMap) = bfs (Seq.singleton (startPair, 0)) initMap 1 M.empty

      feedM2 q2 [] = Just ("", q2)
      feedM2 q2 (c : cs) = do
        (o1, q2')   <- M.lookup (q2, c) (mTrans m2)
        (oRest, qf) <- feedM2 q2' cs
        Just (o1 ++ oRest, qf)

      bfs queue seen nextId tr = case Seq.viewl queue of
        Seq.EmptyL -> (seen, tr)
        (pair, pid) Seq.:< rest ->
          let (queue', seen', nextId', tr') =
                L.foldl' (step pid pair) (rest, seen, nextId, tr) as
          in bfs queue' seen' nextId' tr'

      step pid (q1, q2) acc@(qAcc, seen, nextId, tr) a =
        case M.lookup (q1, a) (mTrans m1) of
          Nothing -> acc
          Just (out1, q1') ->
            case feedM2 q2 out1 of
              Nothing -> acc
              Just (out2, q2') ->
                let nxt = (q1', q2')
                in case M.lookup nxt seen of
                     Just tid ->
                       (qAcc, seen, nextId, M.insert (pid, a) (out2, tid) tr)
                     Nothing ->
                       let tid = nextId
                       in ( qAcc Seq.|> (nxt, tid)
                          , M.insert nxt tid seen
                          , nextId + 1
                          , M.insert (pid, a) (out2, tid) tr
                          )

      pairName (q1, q2) =
        "(" ++ M.findWithDefault (show q1) q1 (mNames m1)
        ++ "," ++ M.findWithDefault (show q2) q2 (mNames m2) ++ ")"

      namesMap = M.fromList [ (pid, pairName p) | (p, pid) <- M.toList idMap ]
  in Mealy (mInAlpha m1) (mOutAlpha m2) 0 transMap namesMap

dfaIsEmpty :: DFA -> Maybe String
dfaIsEmpty d = bfs (Seq.singleton (dStart d, "")) (S.singleton (dStart d))
  where
    as = S.toList (dAlpha d)
    bfs queue vis = case Seq.viewl queue of
      Seq.EmptyL -> Nothing
      (q, w) Seq.:< qs
        | S.member q (dAccept d) -> Just w
        | otherwise ->
            let nexts = [ (t, w ++ [a])
                        | a <- as
                        , Just t <- [M.lookup (q, a) (dTrans d)]
                        , S.notMember t vis
                        ]
                vis' = L.foldl' (\s (t, _) -> S.insert t s) vis nexts
            in bfs (qs Seq.>< Seq.fromList nexts) vis'

dfaEquivalent :: DFA -> DFA -> Either String ()
dfaEquivalent d1Raw d2Raw =
  bfs (Seq.singleton (startPair, "")) (S.singleton startPair)
  where
    alpha = S.union (dAlpha d1Raw) (dAlpha d2Raw)
    d1 = dfaComplete (d1Raw { dAlpha = alpha })
    d2 = dfaComplete (d2Raw { dAlpha = alpha })
    as = S.toList alpha
    startPair = (dStart d1, dStart d2)
    bfs queue vis =
      case Seq.viewl queue of
        Seq.EmptyL -> Right ()
        ((q1, q2), witness) Seq.:< qs
          | S.member q1 (dAccept d1) /= S.member q2 (dAccept d2) -> Left witness
          | otherwise ->
              let nexts = [ ((t1, t2), witness ++ [a])
                          | a <- as
                          , let t1 = dTrans d1 M.! (q1, a)
                          , let t2 = dTrans d2 M.! (q2, a)
                          , S.notMember (t1, t2) vis
                          ]
                  vis' = L.foldl' (\s (p, _) -> S.insert p s) vis nexts
              in bfs (qs Seq.>< Seq.fromList nexts) vis'

dfaSubset :: DFA -> DFA -> Either String ()
dfaSubset d1 d2 =
  case dfaIsEmpty (productDFA (\inLeft inRight -> inLeft && not inRight) d1 d2) of
    Nothing      -> Right ()
    Just witness -> Left witness

dfaIsInfinite :: DFA -> Bool
dfaIsInfinite d =
  let reach   = dfaReachable d
      revAdj  = M.fromListWith (++) [ (t, [q]) | ((q, _), t) <- M.toList (dTrans d) ]
      coReach = revBfs (Seq.fromList (S.toList (dAccept d))) (dAccept d) revAdj
      useful  = S.intersection reach coReach
      adj     = M.fromListWith (++)
                  [ (q, [t])
                  | ((q, _), t) <- M.toList (dTrans d)
                  , S.member q useful
                  , S.member t useful
                  ]
  in hasCycle (S.toList useful) adj
  where
    revBfs queue vis radj =
      case Seq.viewl queue of
        Seq.EmptyL -> vis
        q Seq.:< qs ->
          let prevs = filter (`S.notMember` vis) (M.findWithDefault [] q radj)
              vis'  = L.foldl' (flip S.insert) vis prevs
          in revBfs (qs Seq.>< Seq.fromList prevs) vis' radj

    hasCycle nodes adj = go nodes S.empty S.empty
      where
        go [] _ _ = False
        go (u : us) done visiting
          | S.member u done = go us done visiting
          | otherwise =
              case dfs u done visiting of
                Nothing    -> True
                Just done' -> go us done' visiting

        dfs u done visiting =
          let v' = S.insert u visiting
              nbrs = M.findWithDefault [] u adj
          in visitNbrs u nbrs done v'

        visitNbrs u [] done _ = Just (S.insert u done)
        visitNbrs u (w : ws) done visiting
          | S.member w visiting = Nothing
          | S.member w done     = visitNbrs u ws done visiting
          | otherwise =
              case dfs w done visiting of
                Nothing    -> Nothing
                Just done' -> visitNbrs u ws done' visiting

mealyEquivalent :: Mealy -> Mealy -> Either String ()
mealyEquivalent m1 m2 =
  bfs (Seq.singleton (startPair, "")) (S.singleton startPair)
  where
    as = S.toList (S.union (mInAlpha m1) (mInAlpha m2))
    startPair = (mStart m1, mStart m2)

    bfs queue vis =
      case Seq.viewl queue of
        Seq.EmptyL -> Right ()
        ((q1, q2), witness) Seq.:< qs ->
          case checkSyms q1 q2 witness as vis [] of
            Left counter -> Left counter
            Right (vis', nexts) -> bfs (qs Seq.>< Seq.fromList nexts) vis'

    checkSyms _ _ _ [] vis acc = Right (vis, reverse acc)
    checkSyms q1 q2 witness (a : rest) vis acc =
      case (M.lookup (q1, a) (mTrans m1), M.lookup (q2, a) (mTrans m2)) of
        (Nothing, Nothing) ->
          checkSyms q1 q2 witness rest vis acc
        (Just (o1, t1), Just (o2, t2))
          | o1 /= o2 -> Left (witness ++ [a])
          | S.member (t1, t2) vis -> checkSyms q1 q2 witness rest vis acc
          | otherwise ->
              checkSyms q1 q2 witness rest (S.insert (t1, t2) vis) (((t1, t2), witness ++ [a]) : acc)
        _ -> Left (witness ++ [a])

dfaToNFA :: DFA -> NFA
dfaToNFA d = NFA
  { nAlpha  = dAlpha d
  , nStart  = dStart d
  , nAccept = dAccept d
  , nTrans  = M.fromList [ ((q, Just a), S.singleton t) | ((q, a), t) <- M.toList (dTrans d) ]
  , nNames  = dNames d
  }
