module Trace
  ( TraceStep(..)
  , TraceResult(..)
  , traceDFA
  , traceNFA
  , traceMealy
  , formatTraceLog
  , formatPDATraceLog
  , formatTMTraceLog
  , formatCFGTraceLog
  , formatPCPLog
  , formatSATLog
  , formatCliqueLog
  , formatProfileLog
  ) where

import Automata
import CFG
import PDA
import TM
import Decide
import Data.List (intercalate)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data TraceStep = TraceStep
  { trSIndex    :: Int
  , trSSymbol   :: Maybe Char
  , trSEmit     :: Maybe String
  , trSBuffer   :: Maybe String
  , trSFrom     :: [Int]
  , trSTo       :: [Int]
  , trSEdges    :: [(Int, Maybe Char, Maybe String, Int)]
  , trSEpsEdges :: [(Int, Int)]
  , trSNote     :: String
  } deriving (Eq, Show)

data TraceResult = TraceResult
  { trMachineName  :: String
  , trKind         :: String
  , trInput        :: String
  , trNames        :: M.Map Int String
  , trAcceptSet    :: S.Set Int
  , trSteps        :: [TraceStep]
  , trFinalStates  :: [Int]
  , trAccepted     :: Bool
  , trOutput       :: Maybe String
  , trVisitedNodes :: S.Set Int
  , trVisitedEdges :: S.Set (Int, Int)
  } deriving (Eq, Show)

traceDFA :: String -> DFA -> String -> TraceResult
traceDFA name d inp =
  let s0    = dStart d
      step0 = TraceStep 0 Nothing Nothing Nothing [] [s0] [] [] "Initial start state"
      (revSteps, finalSt, visN, visE) =
        L.foldl' go ([step0], Just s0, S.singleton s0, S.empty) (zip [1..] inp)
      go (acc, Nothing, vn, ve) (idx, ch) =
        let st = TraceStep idx (Just ch) Nothing Nothing [] [] [] [] "Stuck in implicit DEAD state"
        in (st : acc, Nothing, vn, ve)
      go (acc, Just q, vn, ve) (idx, ch) =
        case M.lookup (q, ch) (dTrans d) of
          Just nxt ->
            let note = if dDead d == Just nxt then "Entered DEAD sink state" else ""
                st   = TraceStep idx (Just ch) Nothing Nothing [q] [nxt] [(q, Just ch, Nothing, nxt)] [] note
            in (st : acc, Just nxt, S.insert nxt vn, S.insert (q, nxt) ve)
          Nothing ->
            let st = TraceStep idx (Just ch) Nothing Nothing [q] [] [] [] "No transition (implicit DEAD)"
            in (st : acc, Nothing, vn, ve)
      accepted = case finalSt of
                   Just q  -> S.member q (dAccept d)
                   Nothing -> False
      finals = maybe [] (:[]) finalSt
  in TraceResult name "DFA" inp (dNames d) (dAccept d) (reverse revSteps) finals accepted Nothing visN visE

traceNFA :: String -> NFA -> String -> TraceResult
traceNFA name n inp =
  let s0 = nStart n
      (initSet, initEps) = epsClosureWithEdges n (S.singleton s0)
      step0 = TraceStep 0 Nothing Nothing Nothing [s0] (S.toList initSet) [] initEps
                (if null initEps then "Initial start state" else "Initial ε-closure")
      (revSteps, finalSet, visN, visE) =
        L.foldl' go ([step0], initSet, initSet, S.fromList initEps) (zip [1..] inp)

      go (acc, curSet, vn, ve) (idx, ch) =
        let directEdges =
              [ (q, Just ch, Nothing, t)
              | q <- S.toList curSet
              , t <- S.toList (M.findWithDefault S.empty (q, Just ch) (nTrans n))
              ]
            movedSet = S.fromList [ t | (_, _, _, t) <- directEdges ]
            (closedSet, epsEs) = epsClosureWithEdges n movedSet
            note
              | S.null closedSet = "Active state set became empty (∅)"
              | not (null epsEs) = "Symbol move + ε-closure"
              | otherwise        = ""
            st  = TraceStep idx (Just ch) Nothing Nothing (S.toList curSet) (S.toList closedSet) directEdges epsEs note
            vn' = S.union vn closedSet
            ve' = S.union ve (S.fromList ([ (u, v) | (u, _, _, v) <- directEdges ] ++ epsEs))
        in (st : acc, closedSet, vn', ve')

      accepted = not (S.null (S.intersection finalSet (nAccept n)))
  in TraceResult name "NFA" inp (nNames n) (nAccept n) (reverse revSteps) (S.toList finalSet) accepted Nothing visN visE

traceMealy :: String -> Mealy -> String -> TraceResult
traceMealy name m inp =
  let s0    = mStart m
      step0 = TraceStep 0 Nothing Nothing (Just "") [] [s0] [] [] "Initial start state"
      (revSteps, finalSt, revOut, ok, visN, visE) =
        L.foldl' go ([step0], Just s0, [], True, S.singleton s0, S.empty) (zip [1..] inp)

      go (acc, Nothing, outAcc, _, vn, ve) (idx, ch) =
        let st = TraceStep idx (Just ch) Nothing (Just (concat (reverse outAcc))) [] [] [] [] "Halted (no transition)"
        in (st : acc, Nothing, outAcc, False, vn, ve)
      go (acc, Just q, outAcc, curOk, vn, ve) (idx, ch) =
        case M.lookup (q, ch) (mTrans m) of
          Just (outStr, nxt) ->
            let outAcc' = outStr : outAcc
                buf     = concat (reverse outAcc')
                st      = TraceStep idx (Just ch) (Just outStr) (Just buf) [q] [nxt]
                            [(q, Just ch, Just outStr, nxt)] [] ""
            in (st : acc, Just nxt, outAcc', curOk, S.insert nxt vn, S.insert (q, nxt) ve)
          Nothing ->
            let buf = concat (reverse outAcc)
                st  = TraceStep idx (Just ch) Nothing (Just buf) [q] [] [] [] "Halted: missing transition"
            in (st : acc, Nothing, outAcc, False, vn, ve)

      finalOut = concat (reverse revOut)
      finals   = maybe [] (:[]) finalSt
  in TraceResult name "Mealy" inp (mNames m) S.empty (reverse revSteps) finals ok (Just finalOut) visN visE

formatTraceLog :: TraceResult -> String
formatTraceLog tr = unlines $
  [ "============================================================"
  , "TUSKELL EXECUTION TRACE LOG"
  , "============================================================"
  , "Machine : " ++ trMachineName tr ++ " (" ++ trKind tr ++ ")"
  , "Input   : " ++ show (trInput tr) ++ " (length " ++ show (length (trInput tr)) ++ ")"
  ] ++ headerResult ++
  [ "------------------------------------------------------------"
  ] ++ concatMap fmtStep (trSteps tr) ++
  [ "------------------------------------------------------------"
  , "Final State(s)   : " ++ fmtSet (trFinalStates tr)
  ] ++ footerResult ++
  [ "============================================================"
  ]
  where
    sname q = M.findWithDefault ("q" ++ show q) q (trNames tr)
    fmtSet [] = "∅"
    fmtSet [q] | trKind tr /= "NFA" = sname q
    fmtSet qs = "{" ++ intercalate ", " (map sname qs) ++ "}"

    headerResult = case trOutput tr of
      Just outStr ->
        [ "Output  : " ++ show outStr
        , "Status  : " ++ if trAccepted tr then "COMPLETE" else "HALTED"
        ]
      Nothing ->
        [ "Verdict : " ++ if trAccepted tr then "ACCEPT" else "REJECT" ]

    footerResult = case trOutput tr of
      Just outStr ->
        [ "Final Output     : " ++ show outStr
        , "Status           : " ++ if trAccepted tr then "COMPLETE" else "HALTED"
        ]
      Nothing ->
        [ "Accepting Reached: " ++ fmtSet (filter (`S.member` trAcceptSet tr) (trFinalStates tr))
        , "Result           : " ++ if trAccepted tr then "ACCEPT" else "REJECT"
        ]

    fmtEdge (u, mSym, mOut, v) =
      let symLbl = maybe "ε" (:[]) mSym
          lbl = case mOut of
                  Just "" -> symLbl ++ "/ε"
                  Just o  -> symLbl ++ "/" ++ o
                  Nothing -> symLbl
      in sname u ++ " --" ++ lbl ++ "--> " ++ sname v

    fmtEps (u, v) = sname u ++ " --ε--> " ++ sname v

    fmtStep st =
      let hdr = case trSSymbol st of
                  Nothing -> "[Step 0] INIT"
                  Just c  -> "[Step " ++ show (trSIndex st) ++ "] Read '" ++ [c] ++ "'"
          trLine = case trSEdges st of
                     [] -> []
                     es -> ["  Transition  : " ++ intercalate ", " (map fmtEdge es)]
          emLine = case (trSEmit st, trSBuffer st) of
                     (Just o, Just buf) ->
                       ["  Emitted     : " ++ show o ++ "  (output so far: " ++ show buf ++ ")"]
                     _ -> []
          epLine = case trSEpsEdges st of
                     [] -> []
                     es -> ["  ε-closure   : " ++ intercalate ", " (map fmtEps es)]
          stLine = ["  Current     : " ++ fmtSet (trSTo st)]
          ntLine = if null (trSNote st) then [] else ["  Note        : " ++ trSNote st]
      in hdr : trLine ++ emLine ++ epLine ++ stLine ++ ntLine

formatPDATraceLog :: String -> PDA -> String -> PDARunResult -> String
formatPDATraceLog name pda inp res = unlines $
  [ "============================================================"
  , "TUSKELL PUSHDOWN AUTOMATON (PDA) TRACE LOG"
  , "============================================================"
  , "Machine : " ++ name ++ " (PDA)"
  , "Input   : " ++ show inp ++ " (length " ++ show (length inp) ++ ")"
  , "Verdict : " ++ (if pdaTimedOut res then "TIMEOUT" else if pdaAccepted res then "ACCEPT" else "REJECT")
  , "Metrics : configs_explored=" ++ show (pdaConfigsUsed res) ++ ", max_stack_depth=" ++ show (pdaMaxStack res)
  , "------------------------------------------------------------"
  , "[Step 0] INIT  state=" ++ sname (pStart pda) ++ "  remaining=" ++ show inp ++ "  stack=[]"
  ] ++ map fmtStep (pdaSteps res) ++
  [ "============================================================" ]
  where
    sname q = M.findWithDefault ("q" ++ show q) q (pNames pda)
    fmtStep st =
      let rd  = maybe "ε" (:[]) (psRead st)
          pp  = maybe "ε" id (psPop st)
          psh = if null (psPush st) then "ε" else concat (psPush st)
          remStr = drop (psPos st) inp
      in "[Step " ++ show (psIdx st) ++ "] " ++ sname (psFrom st)
         ++ " --(" ++ rd ++ ", " ++ pp ++ " -> " ++ psh ++ ")--> " ++ sname (psTo st)
         ++ " | rem=" ++ show remStr ++ " | stack=" ++ show (psStack st)

formatTMTraceLog :: String -> TM -> String -> TMRunResult -> String
formatTMTraceLog name tm inp res = unlines $
  [ "============================================================"
  , "TUSKELL TURING MACHINE (TM) TRACE LOG"
  , "============================================================"
  , "Machine : " ++ name ++ " (TM)"
  , "Input   : " ++ show inp ++ " (length " ++ show (length inp) ++ ")"
  , "Verdict : " ++ fmtVerdict (tmrVerdict res)
  , "Time(n) : " ++ show (tmrSteps res) ++ " steps"
  , "Space(n): " ++ show (tmrCellsUsed res) ++ " tape cells"
  , "Final   : " ++ show (tmrFinalTape res)
  , "------------------------------------------------------------"
  ] ++ map fmtStep (tmrTrace res) ++
  [ "============================================================" ]
  where
    sname q = M.findWithDefault ("q" ++ show q) q (tmNames tm)
    fmtVerdict TMAccept       = "ACCEPT"
    fmtVerdict TMReject       = "REJECT"
    fmtVerdict (TMTimeout k)  = "TIMEOUT (step limit " ++ show k ++ " reached)"
    fmtDir TML = "L"
    fmtDir TMR = "R"
    fmtDir TMS = "S"
    fmtStep st =
      "[Step " ++ show (tmsIdx st) ++ "] "
      ++ sname (tmsState st) ++ " --(" ++ [tmsRead st] ++ "/" ++ [tmsWrite st] ++ "," ++ fmtDir (tmsDir st) ++ ")--> "
      ++ sname (tmsNext st) ++ "  | tape: " ++ tmsTape st

formatCFGTraceLog :: String -> CFG -> String -> Maybe ParseTree -> String
formatCFGTraceLog name g inp mTree = unlines $
  [ "============================================================"
  , "TUSKELL CFG / CYK PARSE TRACE LOG"
  , "============================================================"
  , "Grammar : " ++ name ++ " (CFG)"
  , "Input   : " ++ show inp ++ " (length " ++ show (length inp) ++ ")"
  , "Verdict : " ++ maybe "REJECT" (const "ACCEPT") mTree
  , "------------------------------------------------------------"
  , "Chomsky Normal Form (CNF) used by CYK:"
  , formatCFG (toCNF g)
  , "------------------------------------------------------------"
  ] ++ (case mTree of
          Nothing -> ["No valid derivation exists for " ++ show inp]
          Just pt -> ["CYK Parse Tree:", formatParseTree pt]) ++
  [ "============================================================" ]

formatPCPLog :: PCP -> Int -> PCPResult -> String
formatPCPLog pcp lim res = unlines $
  [ "============================================================"
  , "TUSKELL POST CORRESPONDENCE PROBLEM (PCP) SOLVER LOG"
  , "============================================================"
  , "Instance : " ++ pcpName pcp ++ " (depth limit " ++ show lim ++ ")"
  , "Tiles    : " ++ intercalate "  " [ show i ++ ":[" ++ t ++ "/" ++ b ++ "]"
                                      | (i, (t, b)) <- zip [(1 :: Int)..] (pcpTiles pcp) ]
  , "------------------------------------------------------------"
  ] ++ body ++
  [ "============================================================" ]
  where
    body = case res of
      PCPNoMatch ex ->
        [ "Status   : NO MATCH FOUND within depth " ++ show lim ++ " (explored " ++ show ex ++ " states)" ]
      PCPLimitReached ex ->
        [ "Status   : SEARCH LIMIT REACHED (explored " ++ show ex ++ " states before exhausting depth " ++ show lim ++ "; satisfiability unknown)" ]
      PCPMatch sol ->
        [ "Status   : MATCH FOUND!"
        , "Sequence : " ++ show (pcpIndices sol)
        , "Top      : " ++ intercalate " | " [ fst (pcpTiles pcp !! (i - 1)) | i <- pcpIndices sol ]
        , "Bottom   : " ++ intercalate " | " [ snd (pcpTiles pcp !! (i - 1)) | i <- pcpIndices sol ]
        , "Aligned  : " ++ pcpMatched sol
        , "Explored : " ++ show (pcpExplored sol) ++ " BFS states"
        ]

formatSATLog :: SAT -> SATResult -> String
formatSATLog sat res = unlines $
  [ "============================================================"
  , "TUSKELL SAT / 3SAT DPLL SOLVER & POLY-TIME VERIFIER LOG"
  , "============================================================"
  , "Formula  : " ++ satName sat ++ " (" ++ show (length (satClauses sat)) ++ " clauses)"
  , "------------------------------------------------------------"
  ] ++ body ++
  [ "============================================================" ]
  where
    body = case res of
      SATUnsat -> ["Result   : UNSATISFIABLE"]
      SATModel env ->
        [ "Result   : SATISFIABLE"
        , "Witness  : " ++ intercalate ", " [ k ++ "=" ++ show v | (k, v) <- M.toList env ]
        , "Verified : " ++ show (verifySAT sat env) ++ " (polynomial-time verifier, Sipser Def 7.18)"
        ]

formatCliqueLog :: CliqueReduction -> String
formatCliqueLog red = unlines $
  [ "============================================================"
  , "TUSKELL POLYNOMIAL REDUCTION LOG: 3SAT <=_P CLIQUE (Sipser Thm 7.32)"
  , "============================================================"
  , "Formula  : " ++ crSatName red
  , "Target k : " ++ show (crK red) ++ "-CLIQUE"
  , "Vertices : " ++ show (length (crNodes red))
  , "Edges    : " ++ show (length (crEdges red))
  , "------------------------------------------------------------"
  ] ++ (if crWitnessSkipped red
          then ["SAT Status : SKIPPED (>20 vars; polynomial-time graph reduction constructed without exponential SAT solve)"]
          else case crModel red of
            Nothing -> ["SAT Status : UNSATISFIABLE -> Graph has NO " ++ show (crK red) ++ "-clique"]
            Just _  ->
              [ "SAT Status : SATISFIABLE -> Verified " ++ show (crK red) ++ "-clique found!"
              , "Clique IDs : " ++ show (crClique red)
              , "Vertices   : " ++ intercalate ", "
                  [ "C" ++ show (clqClause nd) ++ ":" ++ fmtLit (clqLit nd)
                  | nd <- crNodes red, clqId nd `elem` crClique red ]
              ]) ++
  [ "============================================================" ]
  where
    fmtLit (Pos v) = v
    fmtLit (Neg v) = "¬" ++ v

formatProfileLog :: String -> String -> [(String, Int, String, Int, Int)] -> String
formatProfileLog name kind rows = unlines $
  [ "============================================================"
  , "TUSKELL EMPIRICAL TIME & SPACE COMPLEXITY PROFILE (Sipser Ch. 7-8)"
  , "============================================================"
  , "Machine : " ++ name ++ " (" ++ kind ++ ")"
  , "------------------------------------------------------------"
  , "Input                |  n  | Verdict  | Time(steps) | Space(cells/stack)"
  , "---------------------+-----+----------+-------------+-------------------"
  ] ++ map fmtRow rows ++
  [ "============================================================" ]
  where
    pad k s = take k (s ++ repeat ' ')
    fmtRow (inp, n, verd, t, sp) =
      pad 20 (show inp) ++ " | " ++ pad 3 (show n) ++ " | "
      ++ pad 8 verd ++ " | " ++ pad 11 (show t) ++ " | " ++ show sp
