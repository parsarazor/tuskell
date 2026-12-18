module Dot
  ( dfaToDot
  , nfaToDot
  , mealyToDot
  , pdaToDot
  , tmToDot
  , parseTreeToDot
  , cliqueToDot
  , exportGraph
  , writeFileStrict
  ) where

import Automata
import CFG
import PDA
import TM
import Decide
import Control.Exception (evaluate, try, IOException)
import Data.List (intercalate, sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)

esc :: String -> String
esc = concatMap f
  where
    f '"'  = "\\\""
    f '\\' = "\\\\"
    f c    = [c]

quote :: String -> String
quote s = "\"" ++ esc s ++ "\""

dfaToDot :: String -> S.Set Int -> S.Set (Int, Int) -> DFA -> String
dfaToDot title hiNodes hiEdges d = unlines $
  [ "digraph " ++ quote title ++ " {"
  , "  rankdir=LR;"
  , "  bgcolor=\"white\";"
  , "  node [shape=circle, fontname=\"Helvetica\", fontsize=11];"
  , "  edge [fontname=\"Helvetica\", fontsize=10];"
  , "  __start [shape=point, width=0.1];"
  ] ++ map nodeLine states ++
  [ "  __start -> " ++ nodeId (dStart d) ++ ";" ] ++
  map edgeLine grouped ++
  [ "}" ]
  where
    sname s  = M.findWithDefault ("q" ++ show s) s (dNames d)
    nodeId s = "s" ++ show s
    states   = S.toList (dfaAllStates d)

    nodeLine s =
      let lblAttr   = "label=" ++ quote (sname s)
          shapeAttr = if S.member s (dAccept d) then ["shape=doublecircle"] else ["shape=circle"]
          hiAttr
            | S.member s hiNodes =
                ["style=filled", "fillcolor=\"#fee2e2\"", "color=\"#dc2626\"", "penwidth=2.2"]
            | dDead d == Just s =
                ["style=dashed", "color=\"#888888\"", "fontcolor=\"#888888\""]
            | otherwise = []
      in "  " ++ nodeId s ++ " [" ++ intercalate ", " (lblAttr : shapeAttr ++ hiAttr) ++ "];"

    grouped = M.toList $ M.fromListWith (flip (++))
      [ ((s, t), [[a]]) | ((s, a), t) <- M.toList (dTrans d) ]

    edgeLine ((s, t), syms) =
      let lbl = "label=" ++ quote (intercalate "," (sort syms))
          hi  = if S.member (s, t) hiEdges
                  then ["color=\"#dc2626\"", "fontcolor=\"#dc2626\"", "penwidth=2.2"]
                  else if dDead d == Just t
                    then ["style=dashed", "color=\"#888888\"", "fontcolor=\"#888888\""]
                    else []
      in "  " ++ nodeId s ++ " -> " ++ nodeId t ++ " [" ++ intercalate ", " (lbl : hi) ++ "];"

nfaToDot :: String -> S.Set Int -> S.Set (Int, Int) -> NFA -> String
nfaToDot title hiNodes hiEdges n = unlines $
  [ "digraph " ++ quote title ++ " {"
  , "  rankdir=LR;"
  , "  bgcolor=\"white\";"
  , "  node [shape=circle, fontname=\"Helvetica\", fontsize=11];"
  , "  edge [fontname=\"Helvetica\", fontsize=10];"
  , "  __start [shape=point, width=0.1];"
  ] ++ map nodeLine states ++
  [ "  __start -> " ++ nodeId (nStart n) ++ ";" ] ++
  map edgeLine grouped ++
  [ "}" ]
  where
    sname s  = M.findWithDefault ("q" ++ show s) s (nNames n)
    nodeId s = "s" ++ show s
    states   = S.toList (nfaAllStates n)

    nodeLine s =
      let lblAttr   = "label=" ++ quote (sname s)
          shapeAttr = if S.member s (nAccept n) then ["shape=doublecircle"] else ["shape=circle"]
          hiAttr = if S.member s hiNodes
                     then ["style=filled", "fillcolor=\"#fee2e2\"", "color=\"#dc2626\"", "penwidth=2.2"]
                     else []
      in "  " ++ nodeId s ++ " [" ++ intercalate ", " (lblAttr : shapeAttr ++ hiAttr) ++ "];"

    targets =
      [ (s, t, mSym)
      | ((s, mSym), ts) <- M.toList (nTrans n)
      , t <- S.toList ts
      ]
    grouped = M.toList $ M.fromListWith (flip (++))
      [ ((s, t), [maybe "ε" (:[]) mSym]) | (s, t, mSym) <- targets ]

    edgeLine ((s, t), syms) =
      let lbl = "label=" ++ quote (intercalate "," (sort syms))
          hi  = if S.member (s, t) hiEdges
                  then ["color=\"#dc2626\"", "fontcolor=\"#dc2626\"", "penwidth=2.2"]
                  else []
      in "  " ++ nodeId s ++ " -> " ++ nodeId t ++ " [" ++ intercalate ", " (lbl : hi) ++ "];"

mealyToDot :: String -> S.Set Int -> S.Set (Int, Int) -> Mealy -> String
mealyToDot title hiNodes hiEdges m = unlines $
  [ "digraph " ++ quote title ++ " {"
  , "  rankdir=LR;"
  , "  bgcolor=\"white\";"
  , "  node [shape=circle, fontname=\"Helvetica\", fontsize=11];"
  , "  edge [fontname=\"Helvetica\", fontsize=10];"
  , "  __start [shape=point, width=0.1];"
  ] ++ map nodeLine states ++
  [ "  __start -> " ++ nodeId (mStart m) ++ ";" ] ++
  map edgeLine grouped ++
  [ "}" ]
  where
    sname s  = M.findWithDefault ("q" ++ show s) s (mNames m)
    nodeId s = "s" ++ show s
    states   = S.toList (mealyAllStates m)

    nodeLine s =
      let lblAttr = "label=" ++ quote (sname s)
          hiAttr  = if S.member s hiNodes
                      then ["style=filled", "fillcolor=\"#fee2e2\"", "color=\"#dc2626\"", "penwidth=2.2"]
                      else []
      in "  " ++ nodeId s ++ " [" ++ intercalate ", " (lblAttr : "shape=circle" : hiAttr) ++ "];"

    fmtIO a outStr = [a] ++ "/" ++ (if null outStr then "ε" else outStr)
    grouped = M.toList $ M.fromListWith (flip (++))
      [ ((s, t), [fmtIO a o]) | ((s, a), (o, t)) <- M.toList (mTrans m) ]

    edgeLine ((s, t), labels) =
      let lbl = "label=" ++ quote (intercalate ", " (sort labels))
          hi  = if S.member (s, t) hiEdges
                  then ["color=\"#dc2626\"", "fontcolor=\"#dc2626\"", "penwidth=2.2"]
                  else []
      in "  " ++ nodeId s ++ " -> " ++ nodeId t ++ " [" ++ intercalate ", " (lbl : hi) ++ "];"

pdaToDot :: String -> S.Set Int -> S.Set (Int, Int) -> PDA -> String
pdaToDot title hiNodes hiEdges pda = unlines $
  [ "digraph " ++ quote title ++ " {"
  , "  rankdir=LR;"
  , "  bgcolor=\"white\";"
  , "  node [shape=circle, fontname=\"Helvetica\", fontsize=11];"
  , "  edge [fontname=\"Helvetica\", fontsize=9];"
  , "  __start [shape=point, width=0.1];"
  ] ++ map nodeLine states ++
  [ "  __start -> " ++ nodeId (pStart pda) ++ ";" ] ++
  map edgeLine grouped ++
  [ "}" ]
  where
    sname s  = M.findWithDefault ("q" ++ show s) s (pNames pda)
    nodeId s = "s" ++ show s
    states   = S.toList (pdaAllStates pda)

    nodeLine s =
      let lbl = "label=" ++ quote (sname s)
          sh  = if S.member s (pAccept pda) then ["shape=doublecircle"] else ["shape=circle"]
          hi  = if S.member s hiNodes
                  then ["style=filled", "fillcolor=\"#fee2e2\"", "color=\"#dc2626\"", "penwidth=2.2"]
                  else []
      in "  " ++ nodeId s ++ " [" ++ intercalate ", " (lbl : sh ++ hi) ++ "];"

    fmtTr tr =
      maybe "ε" (:[]) (ptIn tr) ++ ", "
      ++ maybe "ε" id (ptPop tr) ++ " → "
      ++ (if null (ptPush tr) then "ε" else concat (ptPush tr))

    grouped = M.toList $ M.fromListWith (flip (++))
      [ ((s, ptNext tr), [fmtTr tr])
      | (s, trs) <- M.toList (pTrans pda)
      , tr <- trs
      ]

    edgeLine ((s, t), labels) =
      let lbl = "label=" ++ quote (intercalate "\\n" (sort labels))
          hi  = if S.member (s, t) hiEdges
                  then ["color=\"#dc2626\"", "fontcolor=\"#dc2626\"", "penwidth=2.2"]
                  else []
      in "  " ++ nodeId s ++ " -> " ++ nodeId t ++ " [" ++ intercalate ", " (lbl : hi) ++ "];"

tmToDot :: String -> S.Set Int -> S.Set (Int, Int) -> TM -> String
tmToDot title hiNodes hiEdges tm = unlines $
  [ "digraph " ++ quote title ++ " {"
  , "  rankdir=LR;"
  , "  bgcolor=\"white\";"
  , "  node [shape=circle, fontname=\"Helvetica\", fontsize=11];"
  , "  edge [fontname=\"Helvetica\", fontsize=9];"
  , "  __start [shape=point, width=0.1];"
  ] ++ map nodeLine states ++
  [ "  __start -> " ++ nodeId (tmStart tm) ++ ";" ] ++
  map edgeLine grouped ++
  [ "}" ]
  where
    sname s  = M.findWithDefault ("q" ++ show s) s (tmNames tm)
    nodeId s = "s" ++ show s
    states   = S.toList (tmAllStates tm)

    nodeLine s =
      let lbl = "label=" ++ quote (sname s)
          sh
            | S.member s (tmAccept tm) = ["shape=doublecircle"]
            | S.member s (tmReject tm) = ["shape=box", "style=dashed"]
            | otherwise                = ["shape=circle"]
          hi = if S.member s hiNodes
                 then ["style=filled", "fillcolor=\"#fee2e2\"", "color=\"#dc2626\"", "penwidth=2.2"]
                 else []
      in "  " ++ nodeId s ++ " [" ++ intercalate ", " (lbl : sh ++ hi) ++ "];"

    fmtDir TML = "L"
    fmtDir TMR = "R"
    fmtDir TMS = "S"
    fmtSym '_' = "␣"
    fmtSym c   = [c]

    grouped = M.toList $ M.fromListWith (flip (++))
      [ ((s, tmtNext tr), [fmtSym rd ++ " → " ++ fmtSym (tmtWrite tr) ++ "," ++ fmtDir (tmtDir tr)])
      | ((s, rd), trs) <- M.toList (tmTrans tm)
      , tr <- trs
      ]

    edgeLine ((s, t), labels) =
      let lbl = "label=" ++ quote (intercalate "\\n" (sort labels))
          hi  = if S.member (s, t) hiEdges
                  then ["color=\"#dc2626\"", "fontcolor=\"#dc2626\"", "penwidth=2.2"]
                  else []
      in "  " ++ nodeId s ++ " -> " ++ nodeId t ++ " [" ++ intercalate ", " (lbl : hi) ++ "];"

parseTreeToDot :: String -> ParseTree -> String
parseTreeToDot title tree = unlines $
  [ "digraph " ++ quote title ++ " {"
  , "  rankdir=TB;"
  , "  bgcolor=\"white\";"
  , "  node [fontname=\"Helvetica\", fontsize=11];"
  ] ++ ls ++
  [ "}" ]
  where
    (_, ls) = build (0 :: Int) tree
    build nid (PTEps nt) =
      let c = nid + 1
      in ( c + 1
         , [ "  n" ++ show nid ++ " [label=" ++ quote nt ++ ", shape=circle];"
           , "  n" ++ show c   ++ " [label=\"ε\", shape=box, style=filled, fillcolor=\"#f3f4f6\"];"
           , "  n" ++ show nid ++ " -> n" ++ show c ++ ";"
           ]
         )
    build nid (PTLeaf nt ch) =
      let c = nid + 1
      in ( c + 1
         , [ "  n" ++ show nid ++ " [label=" ++ quote nt ++ ", shape=circle];"
           , "  n" ++ show c   ++ " [label=" ++ quote [ch] ++ ", shape=box, style=filled, fillcolor=\"#dcfce7\", color=\"#16a34a\"];"
           , "  n" ++ show nid ++ " -> n" ++ show c ++ ";"
           ]
         )
    build nid (PTNode nt l r) =
      let (nid1, ls1) = build (nid + 1) l
          (nid2, ls2) = build nid1 r
      in ( nid2
         , [ "  n" ++ show nid ++ " [label=" ++ quote nt ++ ", shape=circle];"
           , "  n" ++ show nid ++ " -> n" ++ show (nid + 1) ++ ";"
           , "  n" ++ show nid ++ " -> n" ++ show nid1 ++ ";"
           ] ++ ls1 ++ ls2
         )

cliqueToDot :: CliqueReduction -> String
cliqueToDot red = unlines $
  [ "graph " ++ quote (crSatName red ++ "_CLIQUE_k" ++ show (crK red)) ++ " {"
  , "  bgcolor=\"white\";"
  , "  layout=circo;"
  , "  node [shape=ellipse, fontname=\"Helvetica\", fontsize=10];"
  ] ++ map nodeLine (crNodes red) ++
  map edgeLine (crEdges red) ++
  [ "}" ]
  where
    clqSet = S.fromList (crClique red)
    fmtLit (Pos v) = v
    fmtLit (Neg v) = "¬" ++ v

    nodeLine nd =
      let lbl = "C" ++ show (clqClause nd) ++ ":" ++ fmtLit (clqLit nd)
          hi  = if S.member (clqId nd) clqSet
                  then ", style=filled, fillcolor=\"#fee2e2\", color=\"#dc2626\", penwidth=2.4"
                  else ""
      in "  v" ++ show (clqId nd) ++ " [label=" ++ quote lbl ++ hi ++ "];"

    edgeLine (u, v) =
      let hi = if S.member u clqSet && S.member v clqSet
                 then " [color=\"#dc2626\", penwidth=2.4]"
                 else " [color=\"#9ca3af\"]"
      in "  v" ++ show u ++ " -- v" ++ show v ++ hi ++ ";"

writeFileStrict :: FilePath -> String -> IO ()
writeFileStrict path contents = do
  _ <- evaluate (forceString contents)
  writeFile path contents
  where
    forceString [] = ()
    forceString (c : cs) = c `seq` forceString cs

exportGraph :: FilePath -> String -> IO (Either String FilePath)
exportGraph base dotSrc = do
  let dotFile = base ++ ".dot"
      pngFile = base ++ ".png"
  writeFileStrict dotFile dotSrc
  res <- try (readProcessWithExitCode "dot" ["-Tpng", dotFile, "-o", pngFile] "") :: IO (Either IOException (ExitCode, String, String))
  case res of
    Right (ExitSuccess, _, _) -> return (Right pngFile)
    Right (ExitFailure code, _, err) ->
      return (Left ("wrote " ++ dotFile ++ " (Graphviz 'dot' exited with code " ++ show code ++ (if null err then "" else ": " ++ take 120 err) ++ ")"))
    Left _ -> return (Left ("wrote " ++ dotFile ++ " (install Graphviz 'dot' to render PNG)"))
