module Regex
  ( RegAST(..)
  , parseRegex
  , regexLiterals
  , regexToNFA
  , dfaToRegex
  ) where

import Automata
import Data.List (nub)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data RegAST
  = REmpty
  | REps
  | RLit Char
  | RAlt RegAST RegAST
  | RSeq RegAST RegAST
  | RStar RegAST
  | RPlus RegAST
  | ROpt RegAST
  deriving (Eq, Show)

parseRegex :: String -> Either String RegAST
parseRegex src = do
  (ast, rest) <- parseAlt src
  if null rest
    then Right ast
    else Left $ "Regex syntax error: unexpected trailing '" ++ rest ++ "'"

parseAlt :: String -> Either String (RegAST, String)
parseAlt s = do
  (lhs, rest) <- parseSeq s
  go lhs rest
  where
    go lhs ('|' : cs) = do
      (rhs, rest') <- parseSeq cs
      go (RAlt lhs rhs) rest'
    go lhs rest = Right (lhs, rest)

parseSeq :: String -> Either String (RegAST, String)
parseSeq s = do
  (items, rest) <- go s []
  case reverse items of
    []       -> Right (REps, rest)
    (x : xs) -> Right (L.foldl' RSeq x xs, rest)
  where
    go "" acc           = Right (acc, "")
    go cs@(')' : _) acc = Right (acc, cs)
    go cs@('|' : _) acc = Right (acc, cs)
    go cs acc = do
      (r, rest') <- parseRep cs
      go rest' (r : acc)

parseRep :: String -> Either String (RegAST, String)
parseRep s = do
  (atom, rest) <- parseAtom s
  Right (go atom rest)
  where
    go e ('*' : cs) = go (RStar e) cs
    go e ('+' : cs) = go (RPlus e) cs
    go e ('?' : cs) = go (ROpt e) cs
    go e cs         = (e, cs)

parseAtom :: String -> Either String (RegAST, String)
parseAtom ('(' : cs) = do
  (inner, rest) <- parseAlt cs
  case rest of
    (')' : rest') -> Right (inner, rest')
    _             -> Left "Regex syntax error: unclosed '('"
parseAtom ('\\' : c : cs) = Right (RLit c, cs)
parseAtom ['\\']          = Left "Regex syntax error: trailing '\\'"
parseAtom ('\949' : cs)   = Right (REps, cs)
parseAtom ('\8709' : cs)  = Right (REmpty, cs)
parseAtom ('*' : _)       = Left "Regex syntax error: unexpected '*'"
parseAtom ('+' : _)       = Left "Regex syntax error: unexpected '+'"
parseAtom ('?' : _)       = Left "Regex syntax error: unexpected '?'"
parseAtom (c : cs)        = Right (RLit c, cs)
parseAtom ""              = Left "Regex syntax error: unexpected end of pattern"

regexLiterals :: String -> Either String [Char]
regexLiterals pat = nub . collect <$> parseRegex pat
  where
    collect REmpty       = []
    collect REps         = []
    collect (RLit c)     = [c]
    collect (RAlt a b)   = collect a ++ collect b
    collect (RSeq a b)   = collect a ++ collect b
    collect (RStar a)    = collect a
    collect (RPlus a)    = collect a
    collect (ROpt a)     = collect a

regexToNFA :: S.Set Char -> String -> Either String NFA
regexToNFA alpha pat = do
  ast <- parseRegex pat
  let (st, ac, edges, nextId) = build ast 0
      transMap = L.foldl' (\m (u, sym, v) -> M.insertWith S.union (u, sym) (S.singleton v) m)
                        M.empty edges
      namesMap = M.fromList [ (i, "r" ++ show i) | i <- [0 .. nextId - 1] ]
  Right NFA
    { nAlpha  = alpha
    , nStart  = st
    , nAccept = S.singleton ac
    , nTrans  = transMap
    , nNames  = namesMap
    }
  where
    build REmpty nxt =
      (nxt, nxt + 1, [], nxt + 2)
    build REps nxt =
      (nxt, nxt + 1, [(nxt, Nothing, nxt + 1)], nxt + 2)
    build (RLit c) nxt =
      (nxt, nxt + 1, [(nxt, Just c, nxt + 1)], nxt + 2)
    build (RSeq a b) nxt =
      let (s1, a1, e1, n1) = build a nxt
          (s2, a2, e2, n2) = build b n1
      in (s1, a2, (a1, Nothing, s2) : e1 ++ e2, n2)
    build (RAlt a b) nxt =
      let (s1, a1, e1, n1) = build a (nxt + 1)
          (s2, a2, e2, n2) = build b n1
          s = nxt
          f = n2
      in (s, f, [(s, Nothing, s1), (s, Nothing, s2), (a1, Nothing, f), (a2, Nothing, f)] ++ e1 ++ e2, f + 1)
    build (RStar a) nxt =
      let (s1, a1, e1, n1) = build a (nxt + 1)
          s = nxt
          f = n1
      in (s, f, [(s, Nothing, s1), (s, Nothing, f), (a1, Nothing, s1), (a1, Nothing, f)] ++ e1, f + 1)
    build (RPlus a) nxt =
      let (s1, a1, e1, n1) = build a (nxt + 1)
          s = nxt
          f = n1
      in (s, f, [(s, Nothing, s1), (a1, Nothing, s1), (a1, Nothing, f)] ++ e1, f + 1)
    build (ROpt a) nxt =
      let (s1, a1, e1, n1) = build a (nxt + 1)
          s = nxt
          f = n1
      in (s, f, [(s, Nothing, s1), (s, Nothing, f), (a1, Nothing, f)] ++ e1, f + 1)

rAlt :: RegAST -> RegAST -> RegAST
rAlt REmpty y = y
rAlt x REmpty = x
rAlt x y
  | x == y    = x
  | otherwise = RAlt x y

rSeq :: RegAST -> RegAST -> RegAST
rSeq REmpty _ = REmpty
rSeq _ REmpty = REmpty
rSeq REps y   = y
rSeq x REps   = x
rSeq x y      = RSeq x y

rStar :: RegAST -> RegAST
rStar REmpty    = REps
rStar REps      = REps
rStar (RStar x) = RStar x
rStar x         = RStar x

dfaToRegex :: DFA -> String
dfaToRegex dRaw =
  let d       = dfaPruneUnreachable dRaw
      qs      = S.toList (dfaAllStates d)
      gStart  = -1
      gAccept = -2
      e0      = M.singleton (gStart, dStart d) REps
      e1      = L.foldl' (\m q -> M.insertWith rAlt (q, gAccept) REps m) e0 (S.toList (dAccept d))
      e2      = L.foldl' (\m ((u, a), v) -> M.insertWith rAlt (u, v) (RLit a) m) e1 (M.toList (dTrans d))
      finalG  = L.foldl' eliminate e2 qs
      resAst  = M.findWithDefault REmpty (gStart, gAccept) finalG
  in prettyReg 0 resAst
  where
    eliminate g rip =
      let loopR   = rStar (M.findWithDefault REmpty (rip, rip) g)
          inNbrs  = [ (i, r) | ((i, j), r) <- M.toList g, j == rip, i /= rip, r /= REmpty ]
          outNbrs = [ (j, r) | ((i, j), r) <- M.toList g, i == rip, j /= rip, r /= REmpty ]
          updates = [ ((i, j), rSeq ri (rSeq loopR rj)) | (i, ri) <- inNbrs, (j, rj) <- outNbrs ]
          cleaned = M.filterWithKey (\(i, j) _ -> i /= rip && j /= rip) g
      in L.foldl' (\m (k, r) -> M.insertWith rAlt k r m) cleaned updates

    escapeLit :: Char -> String
    escapeLit c
      | c `elem` ("()|*+?\\\949\8709" :: String) = ['\\', c]
      | otherwise                                = [c]

    prettyReg :: Int -> RegAST -> String
    prettyReg _ REmpty     = "∅"
    prettyReg _ REps       = "ε"
    prettyReg _ (RLit c)   = escapeLit c
    prettyReg p (RAlt a b) =
      let s = prettyReg 1 a ++ "|" ++ prettyReg 1 b
      in if p > 1 then "(" ++ s ++ ")" else s
    prettyReg p (RSeq a b) =
      let s = prettyReg 2 a ++ prettyReg 2 b
      in if p > 2 then "(" ++ s ++ ")" else s
    prettyReg _ (RStar a)  =
      case a of
        RLit c -> escapeLit c ++ "*"
        _      -> "(" ++ prettyReg 0 a ++ ")*"
    prettyReg _ (RPlus a)  = "(" ++ prettyReg 0 a ++ ")+"
    prettyReg _ (ROpt a)   = "(" ++ prettyReg 0 a ++ ")?"
