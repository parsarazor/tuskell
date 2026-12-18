module CFG
  ( GSym(..)
  , CFG(..)
  , ParseTree(..)
  , cfgRuleCount
  , cfgIsEmpty
  , toCNF
  , cykParse
  , cfgToPDA
  , formatCFG
  , formatParseTree
  ) where

import PDA
import Data.List (intercalate)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data GSym
  = GNT String
  | GTM Char
  deriving (Eq, Ord, Show)

data CFG = CFG
  { cfgAlpha    :: S.Set Char
  , cfgStart    :: String
  , cfgNonTerms :: S.Set String
  , cfgRules    :: [(String, [GSym])]
  } deriving (Eq, Show)

data ParseTree
  = PTLeaf String Char
  | PTEps String
  | PTNode String ParseTree ParseTree
  deriving (Eq, Show)

cfgRuleCount :: CFG -> Int
cfgRuleCount = length . cfgRules

cfgIsEmpty :: CFG -> Bool
cfgIsEmpty g = S.notMember (cfgStart g) (fixGen S.empty)
  where
    fixGen gen =
      let gen' = L.foldl' (\s (lhs, rhs) ->
                   if all isGen rhs then S.insert lhs s else s)
                 gen (cfgRules g)
      in if S.size gen' == S.size gen then gen else fixGen gen'
      where
        isGen (GTM _) = True
        isGen (GNT x) = S.member x gen

toCNF :: CFG -> CFG
toCNF g =
  let s0     = freshName (cfgNonTerms g) "S0"
      nts1   = S.insert s0 (cfgNonTerms g)
      rules1 = (s0, [GNT (cfgStart g)]) : cfgRules g

      nulls  = findNullables rules1
      rules2 = dedup $
        [ (lhs, rhs')
        | (lhs, rhs) <- rules1
        , rhs' <- omitNullables nulls rhs
        , not (null rhs')
        ] ++ [ (s0, []) | S.member (cfgStart g) nulls ]

      unitMap  = buildUnitClosures nts1 rules2
      nonUnits = filter (not . isUnitRule) rules2
      rules3   = dedup
        [ (a, rhs)
        | a <- S.toList nts1
        , b <- S.toList (M.findWithDefault (S.singleton a) a unitMap)
        , (lhs, rhs) <- nonUnits
        , lhs == b
        ]

      (rules4, nts4, termRules) = isolateTerms nts1 rules3
      rules4All = dedup (rules4 ++ termRules)

      (rules5, nts5) = binarizeRules nts4 rules4All
  in CFG (cfgAlpha g) s0 nts5 (dedup rules5)
  where
    dedup :: Ord a => [a] -> [a]
    dedup = S.toList . S.fromList

    freshName used base
      | S.notMember base used = base
      | otherwise = go (1 :: Int)
      where
        go k = let cand = base ++ "_" ++ show k
               in if S.notMember cand used then cand else go (k + 1)

    findNullables rs = go S.empty
      where
        go cur =
          let nxt = L.foldl' (\s (lhs, rhs) ->
                      if all (\sym -> case sym of GNT x -> S.member x cur; GTM _ -> False) rhs
                        then S.insert lhs s else s)
                    cur rs
          in if S.size nxt == S.size cur then cur else go nxt

    omitNullables _ [] = [[]]
    omitNullables nulls (sym : xs) =
      let tails = omitNullables nulls xs
      in case sym of
           GNT x | S.member x nulls -> map (sym :) tails ++ tails
           _                        -> map (sym :) tails

    isUnitRule (_, [GNT _]) = True
    isUnitRule _            = False

    buildUnitClosures nts rs =
      let direct = M.fromListWith S.union
                     [ (a, S.singleton b) | (a, [GNT b]) <- rs ]
          closure a = bfs [a] (S.singleton a)
          bfs [] vis = vis
          bfs (x : xs) vis =
            let nexts = filter (`S.notMember` vis) (S.toList (M.findWithDefault S.empty x direct))
            in bfs (xs ++ nexts) (L.foldl' (flip S.insert) vis nexts)
      in M.fromList [ (a, closure a) | a <- S.toList nts ]

    isolateTerms nts rs =
      let (revRs, finalNts, tMap) = L.foldl' procRule ([], nts, M.empty) rs
          tRules = [ (ntName, [GTM c]) | (c, ntName) <- M.toList tMap ]
      in (reverse revRs, finalNts, tRules)
      where
        procRule (acc, curNts, tm) r@(_, rhs)
          | length rhs < 2 = (r : acc, curNts, tm)
          | otherwise =
              let (lhs, _) = r
                  (revRhs, curNts', tm') = L.foldl' replaceSym ([], curNts, tm) rhs
              in ((lhs, reverse revRhs) : acc, curNts', tm')

        replaceSym (acc, curNts, tm) sym = case sym of
          GNT _ -> (sym : acc, curNts, tm)
          GTM c -> case M.lookup c tm of
            Just ntName -> (GNT ntName : acc, curNts, tm)
            Nothing ->
              let ntName = freshName curNts ("T_" ++ [c])
              in (GNT ntName : acc, S.insert ntName curNts, M.insert c ntName tm)

    binarizeRules nts rs =
      let (revRs, finalNts, _) = L.foldl' binOne ([], nts, (1 :: Int)) rs
      in (reverse revRs, finalNts)
      where
        binOne (acc, curNts, cnt) (lhs, rhs)
          | length rhs <= 2 = ((lhs, rhs) : acc, curNts, cnt)
          | otherwise       = splitChain lhs rhs acc curNts cnt

        splitChain lhs [x, y] acc curNts cnt =
          ((lhs, [x, y]) : acc, curNts, cnt)
        splitChain lhs (x : rest) acc curNts cnt =
          let aux = freshName curNts ("B" ++ show cnt)
          in splitChain aux rest ((lhs, [x, GNT aux]) : acc) (S.insert aux curNts) (cnt + 1)
        splitChain lhs rhs acc curNts cnt =
          ((lhs, rhs) : acc, curNts, cnt)

cfgStartNullable :: CFG -> Bool
cfgStartNullable g = S.member (cfgStart g) (fixNullables S.empty)
  where
    fixNullables cur =
      let nxt = L.foldl' (\s (lhs, rhs) ->
                  if all nullable rhs then S.insert lhs s else s)
                cur (cfgRules g)
      in if S.size nxt == S.size cur then cur else fixNullables nxt
      where
        nullable (GNT x) = S.member x cur
        nullable (GTM _) = False

cykParse :: CFG -> String -> Maybe ParseTree
cykParse g inp =
  if null inp
    then if cfgStartNullable g then Just (PTEps (cfgStart g)) else Nothing
    else
      let cnf = toCNF g
          s0  = cfgStart cnf
          rs  = cfgRules cnf
      in
         let n = length inp
             termRules = [ (lhs, c) | (lhs, [GTM c]) <- rs ]
             binRules  = [ (lhs, b, c) | (lhs, [GNT b, GNT c]) <- rs ]

             tbl1 = M.fromList
               [ ((i, 1), M.fromList [ (lhs, PTLeaf lhs ch) | (lhs, c) <- termRules, c == ch ])
               | (i, ch) <- zip [0..] inp
               ]

             finalTbl = L.foldl' (fillLen n binRules) tbl1 [2 .. n]
         in M.lookup s0 (M.findWithDefault M.empty (0, n) finalTbl)
  where
    fillLen n binRules tbl len =
      L.foldl' (fillCell binRules len) tbl [0 .. n - len]

    fillCell binRules len tbl i =
      let cellMap = L.foldl' (trySplit binRules tbl i len) M.empty [1 .. len - 1]
      in M.insert (i, len) cellMap tbl

    trySplit binRules tbl i len acc k =
      let leftM  = M.findWithDefault M.empty (i, k) tbl
          rightM = M.findWithDefault M.empty (i + k, len - k) tbl
      in L.foldl' (\m (lhs, b, c) ->
           case (M.lookup b leftM, M.lookup c rightM) of
             (Just tL, Just tR) -> M.insertWith (\_ old -> old) lhs (PTNode lhs tL tR) m
             _                  -> m)
         acc binRules

cfgToPDA :: CFG -> PDA
cfgToPDA g =
  let qStart  = 0
      qLoop   = 1
      qAccept = 2
      names   = M.fromList [(qStart, "q_start"), (qLoop, "q_loop"), (qAccept, "q_accept")]
      initTr  = [PDATrans Nothing Nothing [ntSym (cfgStart g), botSym] qLoop]
      ruleTrs =
        [ PDATrans Nothing (Just (ntSym lhs)) (map symStr rhs) qLoop
        | (lhs, rhs) <- cfgRules g
        ]
      termTrs =
        [ PDATrans (Just a) (Just (tmSym a)) [] qLoop
        | a <- S.toList (cfgAlpha g)
        ]
      finTr   = [PDATrans Nothing (Just botSym) [] qAccept]
      trans   = M.fromList [(qStart, initTr), (qLoop, ruleTrs ++ termTrs ++ finTr)]
  in PDA
       { pAlpha  = cfgAlpha g
       , pStart  = qStart
       , pAccept = S.singleton qAccept
       , pTrans  = trans
       , pNames  = names
       }
  where
    botSym        = "$BOT"
    ntSym x       = "NT:" ++ x
    tmSym c       = "T:" ++ [c]
    symStr (GNT x) = ntSym x
    symStr (GTM c) = tmSym c

formatCFG :: CFG -> String
formatCFG g = unlines $
  [ "Start: " ++ cfgStart g ] ++
  [ "  " ++ lhs ++ " -> " ++ intercalate " | " (map fmtRhs rhss)
  | (lhs, rhss) <- M.toList grouped
  ]
  where
    grouped = M.fromListWith (++) [ (lhs, [rhs]) | (lhs, rhs) <- cfgRules g ]
    fmtRhs []  = "ε"
    fmtRhs xs  = unwords (map fmtSym xs)
    fmtSym (GNT x) = x
    fmtSym (GTM c) = [c]

formatParseTree :: ParseTree -> String
formatParseTree = unlines . go ""
  where
    go ind (PTEps nt)        = [ind ++ nt ++ " -> ε"]
    go ind (PTLeaf nt ch)    = [ind ++ nt ++ " -> '" ++ [ch] ++ "'"]
    go ind (PTNode nt l r)   =
      (ind ++ nt) : go (ind ++ "  ├─ ") l ++ go (ind ++ "  └─ ") r
