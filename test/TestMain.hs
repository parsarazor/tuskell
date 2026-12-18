module Main (main) where

import AST
import Automata
import CFG
import Decide
import Eval
import Lexer
import PDA
import Parser
import Project
import Regex
import Repl
import Semantic
import TM
import Control.Exception (IOException, bracket, evaluate, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Control.Monad (unless)
import Data.List (isInfixOf, isSuffixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding, utf8)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.CPUTime (getCPUTime)
import System.Directory (canonicalizePath, createDirectory, createDirectoryLink, createFileLink, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (IOMode(WriteMode), hClose, hFlush, hPutStrLn, stderr, withFile)

type TestResult = Either String ()

assertBool :: String -> Bool -> TestResult
assertBool _ True  = Right ()
assertBool msg False = Left msg

assertEq :: (Eq a, Show a) => String -> a -> a -> TestResult
assertEq msg expected actual
  | expected == actual = Right ()
  | otherwise = Left (msg ++ ": expected " ++ show expected ++ ", got " ++ show actual)

checkSource :: String -> Either String [Diagnostic]
checkSource src = do
  toks <- tokenize src
  ast  <- parseProgram toks
  Right (checkProgram ast)

runTests :: [(String, IO TestResult)] -> IO ()
runTests tests = go tests (0 :: Int) (0 :: Int)
  where
    go [] passed failed = do
      putStrLn $ "\nResults: " ++ show passed ++ " passed, " ++ show failed ++ " failed."
      if failed > 0 then exitFailure else exitSuccess
    go ((name, act) : rest) passed failed = do
      r <- act
      case r of
        Right () -> do
          putStrLn $ "  [PASS] " ++ name
          go rest (passed + 1) failed
        Left err -> do
          hPutStrLn stderr $ "  [FAIL] " ++ name ++ " -- " ++ err
          go rest passed (failed + 1)

main :: IO ()
main = do
  setLocaleEncoding utf8
  setFileSystemEncoding utf8
  putStrLn "=== Tuskell Regression & Theory Test Suite ==="
  runTests
    [ ("Semantic: CFG undefined terminal cites alphabet name", testCFGAlphaError)
    , ("Semantic: alphabet redefinition is an error", testAlphaRedefError)
    , ("Semantic: TM input alphabet rejects blank '_'", testTMBlankAlphaError)
    , ("Semantic: state cannot be both accept and reject", testAcceptAndRejectError)
    , ("Semantic: run/trace on PCP and SAT fail at compile time", testRunTracePcpSatError)
    , ("Semantic: inclusion direction and mixed-language closure", testMixedLanguages)
    , ("Automata: dfaEquivalent handles differing alphabets in both orders", testDFAEquivDiffAlpha)
    , ("Automata: productDFA handles differing alphabets without Map.! crash", testProductDiffAlpha)
    , ("Automata: dfaSubset handles differing alphabets in both orders", testDFASubsetDiffAlpha)
    , ("Automata: mealyEquivalent uses union inputs and replayable witnesses", testMealyEquivDiffAlpha)
    , ("Lexer/Parser: PCP preserves exact unquoted digit lexemes", testPCPDigitLexemes)
    , ("Parser: step limits are decoded with Int bounds checking", testLimitBounds)
    , ("Regex: dfaToRegex escapes metacharacters and round-trips", testRegexMetaEscape)
    , ("Regex: empty-set symbol '∅' parses and round-trips", testRegexEmptySet)
    , ("CFG/PDA: to_pda isolates terminals, nonterminals, and '$' sentinel", testCfgToPdaNoCollision)
    , ("PDA: stack deeper than 64 symbols does not falsely reject", testPdaDeepStack)
    , ("Parser: PDA rejects multi-character pop symbol", testPdaMultiCharPopError)
    , ("TM: deterministic left move at cell 0 stays at 0 (Sipser)", testTMLeftBoundary)
    , ("TM: deterministic trace records all steps beyond 400", testTMDetTraceFullLog)
    , ("TM: nondeterministic looping branch times out instead of rejecting", testNTMLoopTimeout)
    , ("TM: nondeterministic cross-branch cycle times out instead of rejecting", testNTMCrossBranchCycleTimeout)
    , ("TM: nondeterministic converging halting branches reject (no false timeout)", testNTMConvergingReject)
    , ("TM: nondeterministic profile counts merged branches accurately", testNTMProfileMergedBranch)
    , ("TM: maximum step limit does not shrink the configuration budget", testNTMProfileMaxLimit)
    , ("TM: nondeterministic profile reports timeout if any branch does not halt", testNTMProfileIncompleteTimeout)
    , ("TM: nondeterministic timeout preserves tape and trace", testNTMTimeoutPreservesTrace)
    , ("TM: nondeterministic profile reports worst-case branch depth", testNTMProfileWorstCase)
    , ("PCP: limit 0 does not return a 1-tile match", testPCPLimitZero)
    , ("PCP: hitting internal state budget reports PCPLimitReached", testPCPStateBudget)
    , ("SAT/CLIQUE: >20 vars skips exponential witness in polynomial time", testCliquePolyTimeGuard)
    , ("Eval: assert accepts/rejects checks membership and fails on mismatch", testAssertAcceptsRejects)
    , ("Eval/Dot: distinct draw filenames and no S_star/DEAD state collisions", testDrawAndStateNameCollisions)
    , ("Eval: trace path traversal is rejected and nested relative path succeeds", testTracePaths)
    , ("Eval: trace path through symlinked parent directory is rejected", testTraceSymlinkReject)
    , ("Eval: trace path through dangling symlink is rejected", testTraceDanglingSymlinkReject)
    , ("Project: new/run/check/test separates logs and images cleanly", testProjectWorkflow)
    , ("Project: static errors reject test on PCP/SAT and unsupported profile targets", testProjectStaticCommandErrors)
    , ("Project: empty and purely exploratory test suites are not successful", testProjectEmptyAndExploratorySuites)
    , ("Project: timed-out exploratory test/run is inconclusive even with passing assertions", testProjectTimeoutInconclusive)
    , ("Project: PDA and TM timeouts are tracked across commands", testBoundedCommands)
    , ("Project: timed-out membership assertion is inconclusive rather than a true failure", testProjectAssertionTimeoutInconclusive)
    , ("Project: Mealy expected output alone is a verifiable passing check", testProjectMealyExpectedOutputPasses)
    , ("Project: true assertion failure remains a failing test suite", testProjectTrueFailureStillFails)
    , ("Project: tuskell.toml parses single/double quotes and inline comments", testProjectTomlParsing)
    , ("Project: import resolves definitions, deduplicates diamonds, skips side effects, detects cycles", testImportsAndCycles)
    , ("Diagnostics: point to source tokens across nested imports", testSourceLocations)
    , ("REPL: persistent multi-step state, redefinition, and error recovery", testReplSession)
    , ("Watch: observer tracks real transitive deps incl missing, no-whitespace and escaped imports", testWatchObserverDeps)
    , ("Parser: multi-digit state names and transition targets use exact digits", testMultiDigitStateNames)
    , ("Parser/PDA: multi-digit push strings preserve digits and execute on the stack", testPdaMultiDigitPush)
    , ("Parser: TM definitions accept multi-digit state names", testTMMultiDigitStateNames)
    , ("Parser: uint64-overflow step limit keeps the bounded Int error", testExactLimitOverflow)
    , ("Semantic: failed let definitions do not cascade undefined identifier errors", testFailedLetNoCascade)
    , ("Semantic: incomplete DFA emits one consolidated warning", testIncompleteDfaSingleWarning)
    , ("Semantic: failed let rebinding discards the stale type", testFailedRebindingPoisonsStaleType)
    , ("PDA: to_pda membership uses CYK provenance without timeouts", testToPdaCykMembership)
    , ("PDA: hand-written looping PDA still reports TIMEOUT", testHandwrittenPdaLoopTimeout)
    , ("Automata: determinize cap permits k=17 and small-cap failure is reported", testDeterminizeStateCap)
    , ("Runtime: determinize cap makes project execution fail as an error", testDeterminizeRuntimeErrorHandling)
    , ("CFG: CYK decides nullable empty input without enumerating omissions", testCykNullableEmptyFast)
    , ("Runtime: failed determinize draw preserves the previous artifact", testDeterminizeFailurePreservesArtifact)
    , ("REPL: internal ErrorCall is reported and prior environment survives", testReplInternalErrorRecovery)
    ]

testMixedLanguages :: IO TestResult
testMixedLanguages = return $ do
  mapM_ checkPair [(g, d) | g <- ["G", "P"], d <- ["D", "N"]]
  check "assert subset(G, P)" "Undecidable operation"
  check "let Both = G & P" "Closure error"
  check "let EitherLang = G | P" "Not implemented"
  check "assert equiv(G, D)" "Undecidable operation"
  check "assert subset(G, M)" "Type error"
  check "assert equiv(M, G)" "Type mismatch"
  ds <- checkSource (defs ++ "assert subset(N, D)\n")
  assertBool "regular inclusion should remain supported" (not (hasErrors ds))
  where
    defs = unlines
      [ "alphabet AB = a b"
      , "dfa D : AB"
      , "  start accept state q a->q b->q"
      , "nfa N : AB"
      , "  start accept state q a->q b->q"
      , "cfg G : AB"
      , "  S -> a S b | eps"
      , "let P = to_pda(G)"
      , "mealy M : AB -> AB"
      , "  start state q a/a->q b/b->q"
      ]
    checkPair (g, d) = do
      check ("assert subset(" ++ g ++ ", " ++ d ++ ")") "is decidable"
      check ("assert subset(" ++ d ++ ", " ++ g ++ ")") "Undecidable operation"
      check ("let Both = " ++ g ++ " & " ++ d) "Not implemented"
      check ("let Both = " ++ d ++ " & " ++ g) "Not implemented"
    check stmt msg = do
      ds <- checkSource (defs ++ stmt ++ "\n")
      case filter ((== DError) . diagLevel) ds of
        [d] | msg `isInfixOf` diagMsg d -> Right ()
        _ -> Left (stmt ++ ": expected " ++ msg ++ ", got " ++ show ds)

testCFGAlphaError :: IO TestResult
testCFGAlphaError = return $ case checkSource src of
  Left err -> Left ("unexpected parse error: " ++ err)
  Right ds -> assertBool "expected error mentioning alphabet 'AB'" $
    hasErrors ds && any (\d -> "AB" `isInfixOf` diagMsg d) ds
  where
    src = unlines
      [ "alphabet AB = a b"
      , "cfg G : AB"
      , "  S -> c"
      ]

testAlphaRedefError :: IO TestResult
testAlphaRedefError = return $ case checkSource src of
  Left err -> Left ("unexpected parse error: " ++ err)
  Right ds -> assertBool "redefining alphabet must be a compile error" (hasErrors ds)
  where
    src = unlines
      [ "alphabet A = a"
      , "dfa D1 : A"
      , "  start accept q0 a->q0"
      , "alphabet A = a b"
      , "dfa D2 : A"
      , "  start accept q0 a->q0 b->q0"
      , "assert equiv(D1, D2)"
      ]

testTMBlankAlphaError :: IO TestResult
testTMBlankAlphaError = return $ case checkSource src of
  Left err -> Left ("unexpected parse error: " ++ err)
  Right ds -> assertBool "blank '_' in TM input alphabet must be an error" (hasErrors ds)
  where
    src = unlines
      [ "alphabet A = a _"
      , "tm T : A"
      , "  start state q0 _/_,R->qacc"
      , "  accept state qacc"
      , "  reject state qrej"
      ]

testAcceptAndRejectError :: IO TestResult
testAcceptAndRejectError = return $ case checkSource src of
  Left err -> Left ("unexpected parse error: " ++ err)
  Right ds -> assertBool "accept+reject state must be an error" (hasErrors ds)
  where
    src = unlines
      [ "alphabet A = a"
      , "tm T : A"
      , "  start accept reject state q0"
      ]

testRunTracePcpSatError :: IO TestResult
testRunTracePcpSatError = return $ case checkSource src of
  Left err -> Left ("unexpected parse error: " ++ err)
  Right ds -> do
    let errs = filter (\d -> diagLevel d == DError) ds
    assertEq "all 4 invalid run/trace statements produce errors" 4 (length errs)
  where
    src = unlines
      [ "pcp P"
      , "  tile a/a"
      , "sat F"
      , "  clause x1 | !x1"
      , "run P \"a\""
      , "trace P \"a\" to \"p.log\""
      , "run F \"a\""
      , "trace F \"a\" to \"f.log\""
      ]

testDFAEquivDiffAlpha :: IO TestResult
testDFAEquivDiffAlpha = return $ do
  let d1 = DFA (S.fromList "a") 0 (S.singleton 0) (M.fromList [((0, 'a'), 0)]) (M.singleton 0 "q0") Nothing
      d2 = DFA (S.fromList "ab") 0 (S.singleton 0) (M.fromList [((0, 'a'), 0), ((0, 'b'), 0)]) (M.singleton 0 "q0") Nothing
  assertBool "dfaEquivalent d1 d2 must find witness" (isLeft (dfaEquivalent d1 d2))
  assertBool "dfaEquivalent d2 d1 must find witness" (isLeft (dfaEquivalent d2 d1))
  where
    isLeft (Left _) = True
    isLeft _        = False

testProductDiffAlpha :: IO TestResult
testProductDiffAlpha = return $ do
  let d1 = DFA (S.fromList "a") 0 (S.singleton 0) (M.fromList [((0, 'a'), 0)]) (M.singleton 0 "q0") Nothing
      d2 = DFA (S.fromList "ab") 0 (S.singleton 0) (M.fromList [((0, 'a'), 0), ((0, 'b'), 0)]) (M.singleton 0 "q0") Nothing
      p  = productDFA (&&) d1 d2
  assertBool "intersection accepts \"aa\"" (dfaAccepts p "aa")
  assertBool "intersection rejects \"ab\"" (not (dfaAccepts p "ab"))

testDFASubsetDiffAlpha :: IO TestResult
testDFASubsetDiffAlpha = return $ do
  let dA = DFA (S.singleton 'a') 0 (S.singleton 0) (M.singleton (0, 'a') 0) (M.singleton 0 "qa") Nothing
      dAB = dA { dAlpha = S.fromList "ab", dTrans = M.insert (0, 'b') 0 (dTrans dA) }
  assertEq "a* is a subset of (a|b)*" (Right ()) (dfaSubset dA dAB)
  case dfaSubset dAB dA of
    Right () -> Left "expected a subset counterexample"
    Left witness -> do
      assertEq "shortest witness" "b" witness
      assertBool "left accepts" (dfaAccepts dAB witness)
      assertBool "right rejects" (not (dfaAccepts dA witness))

testMealyEquivDiffAlpha :: IO TestResult
testMealyEquivDiffAlpha = return $ do
  let names = M.singleton 0 "q0"
      mA = Mealy (S.singleton 'a') (S.singleton 'x') 0 (M.singleton (0, 'a') ("x", 0)) names
      mAB = mA { mInAlpha = S.fromList "ab", mTrans = M.insert (0, 'b') ("x", 0) (mTrans mA) }
      mY = Mealy (S.singleton 'a') (S.singleton 'y') 0 (M.singleton (0, 'a') ("y", 0)) names
      checkWitness label left right = case mealyEquivalent left right of
        Right () -> Left (label ++ ": expected an inequivalence witness")
        Left witness -> do
          assertBool (label ++ ": witness must be non-empty") (not (null witness))
          assertBool (label ++ ": replayed witness must expose different behavior")
            (mealyRun left witness /= mealyRun right witness)
  checkWitness "differing input alphabets forward" mA mAB
  checkWitness "differing input alphabets reversed" mAB mA
  checkWitness "different outputs forward" mA mY
  checkWitness "different outputs reversed" mY mA

testPCPDigitLexemes :: IO TestResult
testPCPDigitLexemes = return $
  case tokenize src >>= parseProgram of
    Left err -> Left ("unexpected PCP parse error: " ++ err)
    Right [DPCP _ _ tiles] ->
      assertEq "unquoted digit tile lexemes must be preserved exactly" expected tiles
    Right decls -> Left ("expected one PCP declaration, got " ++ show decls)
  where
    long = replicate 100 '9'
    expected = [("01", "1"), ("01", "1"), (long, long)]
    src = unlines
      [ "pcp Digits"
      , "  tile 01/1"
      , "  tile \"01\"/\"1\""
      , "  tile " ++ long ++ "/" ++ long
      ]

testLimitBounds :: IO TestResult
testLimitBounds = return $ do
  let maxText = show (maxBound :: Int)
      overflowText = show (toInteger (maxBound :: Int) + 1)
      source lim = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept q0 a->q0"
        , "run D \"\" limit " ++ lim
        ]
      parseLimit lim = tokenize (source lim) >>= parseProgram
  case parseLimit maxText of
    Left err -> Left ("maxBound limit must parse: " ++ err)
    Right decls ->
      case [ n | DRun _ _ _ (Just n) <- decls ] of
        [n] -> assertEq "maxBound limit round-trips" (maxBound :: Int) n
        _   -> Left "expected one limited run declaration"
  case parseLimit overflowText of
    Left err -> assertBool "overflowing limit must mention supported Int range"
      ("supported Int range" `isInfixOf` err)
    Right _ -> Left "overflowing limit must be rejected"

testRegexMetaEscape :: IO TestResult
testRegexMetaEscape = return $ do
  let alpha = S.fromList "|a"
      d = DFA alpha 0 (S.singleton 1) (M.fromList [((0, '|'), 1)]) (M.fromList [(0, "q0"), (1, "q1")]) Nothing
      pat = dfaToRegex d
  case regexToNFA alpha pat of
    Left err -> Left ("failed to reparse escaped regex '" ++ pat ++ "': " ++ err)
    Right n  -> do
      assertBool ("regex '" ++ pat ++ "' must accept \"|\"") (nfaAccepts n "|")
      assertBool ("regex '" ++ pat ++ "' must reject \"\"") (not (nfaAccepts n ""))

testRegexEmptySet :: IO TestResult
testRegexEmptySet = return $ do
  let alpha = S.fromList "ab"
      emptyDFA = DFA alpha 0 S.empty M.empty (M.singleton 0 "q0") Nothing
      pat = dfaToRegex emptyDFA
  assertEq "empty DFA prints ∅" "∅" pat
  case regexToNFA alpha pat of
    Left err -> Left ("failed to parse '∅': " ++ err)
    Right n  -> do
      assertBool "∅ rejects \"\"" (not (nfaAccepts n ""))
      assertBool "∅ rejects \"a\"" (not (nfaAccepts n "a"))

testCfgToPdaNoCollision :: IO TestResult
testCfgToPdaNoCollision = return $ do
  -- Terminal 'S' collides with nonterminal "S"
  let g1 = CFG (S.fromList "aS") "S" (S.singleton "S") [("S", [GTM 'a'])]
      p1 = cfgToPDA g1
  assertBool "CYK rejects \"S\"" (cykParse g1 "S" == Nothing)
  assertBool "to_pda rejects \"S\"" (not (pdaAccepted (runPDA 1000 p1 "S")))
  assertBool "to_pda accepts \"a\"" (pdaAccepted (runPDA 1000 p1 "a"))
  -- Nonterminal "$" collides with bottom-of-stack sentinel
  let g2 = CFG (S.fromList "a") "$" (S.singleton "$") [("$", [GTM 'a'])]
      p2 = cfgToPDA g2
  assertBool "to_pda with NT '$' rejects \"\"" (not (pdaAccepted (runPDA 1000 p2 "")))
  assertBool "to_pda with NT '$' accepts \"a\"" (pdaAccepted (runPDA 1000 p2 "a"))

testPdaDeepStack :: IO TestResult
testPdaDeepStack = return $ do
  let rhs70 = replicate 70 (GTM 'a')
      g     = CFG (S.singleton 'a') "S" (S.singleton "S") [("S", rhs70)]
      p     = cfgToPDA g
      res   = runPDA 5000 p (replicate 70 'a')
  assertBool "70-symbol RHS must be accepted by to_pda" (pdaAccepted res && not (pdaTimedOut res))

testPdaMultiCharPopError :: IO TestResult
testPdaMultiCharPopError = return $ case checkSource src of
  Left err -> assertBool "error mentions single character" ("single character" `isInfixOf` err)
  Right _  -> Left "multi-character PDA pop symbol 'Z0' must be rejected by parser"
  where
    src = unlines
      [ "alphabet A = a"
      , "pda P : A"
      , "  start state q0 eps,eps/Z0->q1"
      , "  accept state q1 a,Z0/eps->q1"
      ]

testTMLeftBoundary :: IO TestResult
testTMLeftBoundary = return $ do
  -- At cell 0 reading 'a', write 'b' and move L (stays at 0); then reading 'b' accept.
  let tm = TM (S.singleton 'a') 0 (S.singleton 1) (S.singleton 2)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'b' TML 0])
               , ((0, 'b'), [TMTrans 'b' TMS 1])
               ])
             (M.fromList [(0, "q0"), (1, "qacc"), (2, "qrej")])
      res = runTM 20 tm "a"
  assertEq "head moving L from cell 0 stays at 0" TMAccept (tmrVerdict res)
  assertEq "accepts in 2 steps" 2 (tmrSteps res)

testTMDetTraceFullLog :: IO TestResult
testTMDetTraceFullLog = return $ do
  -- Deterministic TM scans 600 'a's then accepts on blank (601 steps total).
  let tm = TM (S.singleton 'a') 0 (S.singleton 1) (S.singleton 2)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMR 0])
               , ((0, '_'), [TMTrans '_' TMS 1])
               ])
             (M.fromList [(0,"q0"),(1,"qacc"),(2,"qrej")])
      res = runTM 1000 tm (replicate 600 'a')
  assertEq "verdict is TMAccept" TMAccept (tmrVerdict res)
  assertEq "step count is 601" 601 (tmrSteps res)
  assertEq "trace records all 601 steps without 400-step cap" 601 (length (tmrTrace res))

testNTMLoopTimeout :: IO TestResult
testNTMLoopTimeout = return $ do
  -- Nondeterministic TM: branch 1 rejects immediately, branch 2 loops forever on cell 0.
  let tm = TM (S.singleton 'a') 0 (S.singleton 2) (S.singleton 1)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMS 1, TMTrans 'a' TMS 0])
               ])
             (M.fromList [(0, "q0"), (1, "qrej"), (2, "qacc")])
      res = runTM 50 tm "a"
  case tmrVerdict res of
    TMTimeout _ -> Right ()
    other       -> Left ("expected TMTimeout for looping NTM, got " ++ show other)

testNTMConvergingReject :: IO TestResult
testNTMConvergingReject = return $ do
  -- Two branches converge on q3 and then both reject: no cycle, must return TMReject.
  let tm = TM (S.singleton 'a') 0 (S.singleton 4) (S.singleton 5)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMS 1, TMTrans 'a' TMS 2])
               , ((1, 'a'), [TMTrans 'a' TMS 3])
               , ((2, 'a'), [TMTrans 'a' TMS 3])
               , ((3, 'a'), [TMTrans 'a' TMS 5])
               ])
             (M.fromList [(0,"q0"),(1,"q1"),(2,"q2"),(3,"q3"),(4,"qacc"),(5,"qrej")])
      res = runTM 50 tm "a"
  assertEq "converging halting branches must reject" TMReject (tmrVerdict res)

testNTMProfileMergedBranch :: IO TestResult
testNTMProfileMergedBranch = return $ do
  -- Branch A reaches q3 in 1 step; Branch B reaches q3 in 3 steps; q3 takes 2 more steps to accept.
  -- Worst-case depth is 5 (not 3).
  let tm = TM (S.singleton 'a') 0 (S.singleton 5) (S.singleton 6)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMS 3, TMTrans 'a' TMS 1])
               , ((1, 'a'), [TMTrans 'a' TMS 2])
               , ((2, 'a'), [TMTrans 'a' TMS 3])
               , ((3, 'a'), [TMTrans 'a' TMS 4])
               , ((4, 'a'), [TMTrans 'a' TMS 5])
               ])
             (M.fromList [(0,"q0"),(1,"q1"),(2,"q2"),(3,"q3"),(4,"q4"),(5,"qacc"),(6,"qrej")])
      res = runTMProfile 50 tm "a"
  assertEq "merged-branch profile verdict" TMAccept (tmrVerdict res)
  assertEq "merged-branch worst-case depth" 5 (tmrSteps res)

testNTMProfileMaxLimit :: IO TestResult
testNTMProfileMaxLimit = return $ do
  -- All branches accept, but profiling visits 65,535 nodes (above the 50,000 minimum).
  let tm = TM S.empty 0 (S.singleton 15) S.empty
             (M.fromList [ ((q, '_'), [TMTrans '_' dir (q+1) | dir <- [TMS, TMR]])
                         | q <- [0..14] ]) M.empty
  assertEq "profile at maxBound" TMAccept (tmrVerdict (runTMProfile maxBound tm ""))

testNTMProfileIncompleteTimeout :: IO TestResult
testNTMProfileIncompleteTimeout = return $ do
  -- Branch 1 accepts in 1 step; Branch 2 loops forever. Profile must report TMTimeout.
  let tm = TM (S.singleton 'a') 0 (S.singleton 1) (S.singleton 2)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMS 1, TMTrans 'a' TMS 0])
               ])
             (M.fromList [(0,"q0"),(1,"qacc"),(2,"qrej")])
      res = runTMProfile 50 tm "a"
  case tmrVerdict res of
    TMTimeout _ -> Right ()
    other       -> Left ("expected TMTimeout for non-halting NTM profile, got " ++ show other)

testNTMTimeoutPreservesTrace :: IO TestResult
testNTMTimeoutPreservesTrace = return $ do
  -- Branch 1 rejects immediately; Branch 2 writes 'b' and moves right forever past stepLimit=3.
  let tm = TM (S.singleton 'a') 0 (S.singleton 2) (S.singleton 1)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMS 1, TMTrans 'b' TMR 3])
               , ((3, '_'), [TMTrans 'b' TMR 3])
               ])
             (M.fromList [(0,"q0"),(1,"qrej"),(2,"qacc"),(3,"qloop")])
      res = runTM 3 tm "a"
  assertEq "verdict is TMTimeout 3" (TMTimeout 3) (tmrVerdict res)
  assertBool "timed-out trace must be non-empty" (not (null (tmrTrace res)))
  assertBool "timed-out tape must be preserved" ("b" `isInfixOf` tmrFinalTape res)

testNTMProfileWorstCase :: IO TestResult
testNTMProfileWorstCase = return $ do
  -- Branch 1 accepts in 1 step; Branch 2 takes 4 steps to reject.
  let tm = TM (S.singleton 'a') 0 (S.singleton 1) (S.singleton 5)
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMS 1, TMTrans 'a' TMR 2])
               , ((2, '_'), [TMTrans '_' TMR 3])
               , ((3, '_'), [TMTrans '_' TMR 4])
               , ((4, '_'), [TMTrans '_' TMS 5])
               ])
             (M.fromList [(0,"q0"),(1,"qacc"),(2,"q2"),(3,"q3"),(4,"q4"),(5,"qrej")])
      res = runTMProfile 50 tm "a"
  assertEq "NTM profile verdict" TMAccept (tmrVerdict res)
  assertEq "NTM profile worst-case depth" 4 (tmrSteps res)

testPCPLimitZero :: IO TestResult
testPCPLimitZero = return $ do
  let p = PCP "Direct" [("a", "a")]
  assertEq "PCP limit 0 must not match" (PCPNoMatch 0) (solvePCP 0 p)

testPCPStateBudget :: IO TestResult
testPCPStateBudget = return $ do
  -- High-branching unsolvable instance that exceeds 60,000 states before depth 25
  let p = PCP "Blowup" [("a", "aa"), ("b", "ba"), ("a", "ab"), ("b", "bb")]
  case solvePCP 25 p of
    PCPLimitReached n -> assertBool "explored should be >= 60000" (n >= 60000)
    other             -> Left ("expected PCPLimitReached, got " ++ show other)

testCliquePolyTimeGuard :: IO TestResult
testCliquePolyTimeGuard = return $ do
  let vars = [ "x" ++ show i | i <- [(1 :: Int) .. 25] ]
      cls  = [ [Pos v, Neg v, Pos "x1"] | v <- vars ]
      sat  = SAT "Large25" cls
      red  = reduceSATToClique sat
  assertBool "witness should be skipped for >20 vars" (crWitnessSkipped red)
  assertEq "k equals number of clauses" 25 (crK red)
  assertEq "node count is 3*25" 75 (length (crNodes red))

createUniqueTempDir :: IO FilePath
createUniqueTempDir = do
  tmp <- getTemporaryDirectory
  go tmp (0 :: Int)
  where
    go tmp n = do
      t <- getCPUTime
      let dir = tmp </> ("tuskell-test-" ++ show t ++ "-" ++ show n)
      res <- try (createDirectory dir) :: IO (Either IOException ())
      case res of
        Right () -> return dir
        Left _   -> go tmp (n + 1)

testTraceSymlinkReject :: IO TestResult
testTraceSymlinkReject = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let outDir    = baseDir </> "out"
      outside   = baseDir </> "outside"
      linkDir   = outDir </> "linked"
      linkSrc   = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept q0 a->q0"
        , "trace D \"a\" to \"linked/sub/escape.log\""
        ]
  createDirectory outDir
  createDirectory outside
  createDirectoryLink outside linkDir
  res <- case tokenize linkSrc >>= parseProgram of
    Left err  -> error ("test parse error: " ++ err)
    Right ast -> evalProgram outDir ast
  escapedExists <- doesFileExist (outside </> "sub" </> "escape.log")
  return $ do
    assertBool "symlink trace must fail" (erFailed res)
    assertBool "file must not be created outside outDir" (not escapedExists)

testTracePaths :: IO TestResult
testTracePaths = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let outDir = baseDir </> "out"
      badSrc = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept q0 a->q0"
        , "trace D \"a\" to \"../escape.log\""
        ]
      okSrc = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept q0 a->q0"
        , "trace D \"a\" to \"nested/ok.log\""
        ]
  r1 <- evalSrc outDir badSrc
  r2 <- evalSrc outDir okSrc
  existsNested <- doesFileExist (outDir </> "nested" </> "ok.log")
  existsEscape <- doesFileExist (baseDir </> "escape.log")
  return $ do
    assertBool "traversal trace must fail" (erFailed r1)
    assertEq "traversal is an execution error" ExecutionError (erStatus r1)
    assertBool "escaped file must not exist" (not existsEscape)
    assertBool "nested relative trace must succeed" (not (erFailed r2) && existsNested)
  where
    evalSrc dir src = case tokenize src >>= parseProgram of
      Left err  -> error ("test parse error: " ++ err)
      Right ast -> do
        let ds = checkProgram ast
        unless (not (hasErrors ds)) (error "unexpected semantic error in test")
        evalProgram dir ast

testProjectWorkflow :: IO TestResult
testProjectWorkflow = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let projDir = baseDir </> "demo"
  initRes <- initProject projDir
  case initRes of
    Left err -> return (Left ("initProject failed: " ++ err))
    Right () -> do
      checkOk <- runProject projDir True
      runOk   <- runProject projDir False
      testOk  <- testProject projDir
      hasSessionLog <- doesFileExist (projDir </> "out" </> "logs" </> "session.log")
      hasTraceLog   <- doesFileExist (projDir </> "out" </> "logs" </> "even_ones.log")
      hasDrawDot    <- doesFileExist (projDir </> "out" </> "images" </> "EvenOnes.dot")
      hasTraceDot   <- doesFileExist (projDir </> "out" </> "images" </> "even_ones_trace.dot")
      hasNoDotInLog <- fmap not (doesFileExist (projDir </> "out" </> "logs" </> "EvenOnes.dot"))
      hasNoTestDraw <- fmap not (doesFileExist (projDir </> "out" </> "images" </> "tests" </> "basic" </> "EvenOnes.dot"))
      return $ do
        assertBool "tuskell check must succeed" checkOk
        assertBool "tuskell run must succeed" runOk
        assertBool "tuskell test must succeed" testOk
        assertBool "session.log in out/logs/" hasSessionLog
        assertBool "trace log in out/logs/" hasTraceLog
        assertBool "diagram .dot in out/images/" hasDrawDot
        assertBool "trace graph .dot in out/images/" hasTraceDot
        assertBool "diagram .dot must not be in out/logs/" hasNoDotInLog
        assertBool "imported main.tsk draw must not run during tests" hasNoTestDraw

testProjectStaticCommandErrors :: IO TestResult
testProjectStaticCommandErrors = return $ do
  unsupported <- checkSource unsupportedSrc
  let errs = filter ((== DError) . diagLevel) unsupported
  assertEq "PCP/SAT test and unsupported profiles produce six static errors" 6 (length errs)
  assertBool "test on PCP is rejected statically" (any (("Type error: 'test' is not supported on PCP instances" `isInfixOf`) . diagMsg) errs)
  assertBool "test on SAT is rejected statically" (any (("Type error: 'test' is not supported on SAT formulas" `isInfixOf`) . diagMsg) errs)
  assertBool "unsupported profile targets are rejected statically" (any (("Type error: 'profile' supports only DFA, NFA, TM, or PDA" `isInfixOf`) . diagMsg) errs)
  supported <- checkSource supportedProfileSrc
  assertBool ("DFA/NFA/TM/PDA profiles must remain supported: " ++ show supported) (not (hasErrors supported))
  where
    unsupportedSrc = unlines
      [ "alphabet A = a"
      , "mealy M : A -> A"
      , "  start state q a/a->q"
      , "cfg G : A"
      , "  S -> a"
      , "pcp P"
      , "  tile a/a"
      , "sat F"
      , "  clause x"
      , "test P \"a\""
      , "test F \"a\""
      , "profile M \"a\""
      , "profile G \"a\""
      , "profile P \"a\""
      , "profile F \"a\""
      ]
    supportedProfileSrc = unlines
      [ "alphabet A = a"
      , "dfa D : A"
      , "  start accept state q a->q"
      , "nfa N : A"
      , "  start accept state q"
      , "tm T : A"
      , "  start state q"
      , "pda P : A"
      , "  start accept state q"
      , "profile D \"a\""
      , "profile N \"a\""
      , "profile T \"a\""
      , "profile P \"a\""
      ]

writeStarterProjectTest :: FilePath -> String -> IO (Either String ())
writeStarterProjectTest projDir testSrc = do
  initRes <- initProject projDir
  case initRes of
    Left err -> return (Left err)
    Right () -> do
      writeFile (projDir </> "tests" </> "basic.tsk") testSrc
      return (Right ())

testProjectEmptyAndExploratorySuites :: IO TestResult
testProjectEmptyAndExploratorySuites = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let projDir = baseDir </> "demo"
      exploratorySrc = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept state q a->q"
        , "test D \"a\""
        ]
  initRes <- initProject projDir
  case initRes of
    Left err -> return (Left ("initProject failed: " ++ err))
    Right () -> do
      removeFile (projDir </> "tests" </> "basic.tsk")
      emptyOk <- testProject projDir
      writeFile (projDir </> "tests" </> "basic.tsk") exploratorySrc
      exploratoryOk <- testProject projDir
      return $ do
        assertBool "zero .tsk test files must not succeed" (not emptyOk)
        assertBool "purely exploratory tests must not be reported as verified" (not exploratoryOk)

testProjectTimeoutInconclusive :: IO TestResult
testProjectTimeoutInconclusive = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let machineSrc = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept state q a->q"
        , "tm Loop : A"
        , "  start state q0 a/a,S->q0"
        , "  accept state qa"
        , "  reject state qr"
        , "assert accepts(D, \"a\")"
        ]
      testProjDir = baseDir </> "demo-test"
      runProjDir  = baseDir </> "demo-run"
  testInit <- writeStarterProjectTest testProjDir (machineSrc ++ "test Loop \"a\" limit 2\n")
  runInit  <- writeStarterProjectTest runProjDir (machineSrc ++ "run Loop \"a\" limit 2\n")
  case (testInit, runInit) of
    (Right (), Right ()) -> do
      testOk <- testProject testProjDir
      runOk  <- testProject runProjDir
      return $ do
        assertBool "a timed-out exploratory test must make the suite non-zero even with a passing assertion" (not testOk)
        assertBool "a timed-out exploratory run must make the suite non-zero even with a passing assertion" (not runOk)
    (Left err, _) -> return (Left ("test project setup failed: " ++ err))
    (_, Left err) -> return (Left ("run project setup failed: " ++ err))

testBoundedCommands :: IO TestResult
testBoundedCommands = bracket createUniqueTempDir removeDirectoryRecursive $ \dir -> do
  let src = unlines
        [ "alphabet A = a"
        , "pda Push : A"
        , "  start state p eps,eps/X->p"
        , "tm Loop : A"
        , "  start state q a/a,R->q _/_,R->q"
        , "test Push \"\" limit 3"
        , "trace Push \"\" limit 3"
        , "trace Loop \"a\" limit 2"
        , "profile Push \"\" limit 3"
        , "profile Loop \"a\" \"aa\" limit 2"
        ]
  case tokenize src >>= parseProgram of
    Left err -> return (Left err)
    Right ast -> do
      res <- evalProgram dir ast
      return $ do
        assertBool "bounded commands type-check" (not (hasErrors (checkProgram ast)))
        assertBool "standalone exploration remains successful" (not (erFailed res))
        assertEq "exploration does not verify" 0 (erCheckCount res)
        assertEq "one timeout per input" 6 (erTimeoutCount res)

testProjectAssertionTimeoutInconclusive :: IO TestResult
testProjectAssertionTimeoutInconclusive = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let projDir = baseDir </> "demo-assert"
      src = unlines
        [ "alphabet A = a"
        , "tm Loop : A"
        , "  start state q0 a/a,S->q0"
        , "  accept state qa"
        , "  reject state qr"
        , "assert rejects(Loop, \"a\") limit 2"
        ]
  initRes <- writeStarterProjectTest projDir src
  case (initRes, tokenize src >>= parseProgram) of
    (Left err, _) -> return (Left ("project setup failed: " ++ err))
    (_, Left err) -> return (Left ("parse error: " ++ err))
    (Right (), Right ast) -> do
      evalRes <- evalProgram (baseDir </> "eval-out") ast
      projectOk <- testProject projDir
      return $ do
        assertBool "source has no semantic errors" (not (hasErrors (checkProgram ast)))
        assertBool "assertion timeout is unsuccessful but not a true failure" (erFailed evalRes && erStatus evalRes == AssertionTimeout)
        assertEq "assertion timeout is counted structurally" 1 (erTimeoutCount evalRes)
        assertBool "project suite must not succeed on an assertion timeout" (not projectOk)

testProjectMealyExpectedOutputPasses :: IO TestResult
testProjectMealyExpectedOutputPasses = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let projDir = baseDir </> "demo"
      src = unlines
        [ "alphabet Bin = 0 1"
        , "mealy Identity : Bin -> Bin"
        , "  start state q 0/0->q 1/1->q"
        , "test Identity \"01\" -> \"01\""
        ]
  initRes <- writeStarterProjectTest projDir src
  case initRes of
    Left err -> return (Left ("project setup failed: " ++ err))
    Right () -> do
      ok <- testProject projDir
      return (assertBool "a passing Mealy expected-output test is a verifiable check" ok)

testProjectTrueFailureStillFails :: IO TestResult
testProjectTrueFailureStillFails = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let projDir = baseDir </> "demo"
      src = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept state q a->q"
        , "assert rejects(D, \"a\")"
        ]
  initRes <- writeStarterProjectTest projDir src
  case initRes of
    Left err -> return (Left ("project setup failed: " ++ err))
    Right () -> do
      ok <- testProject projDir
      return (assertBool "a real assertion mismatch must remain a failure" (not ok))

testProjectTomlParsing :: IO TestResult
testProjectTomlParsing = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let toml = unlines
        [ "name = \"my_proj\" # project name"
        , "entry = 'src/custom.tsk' # literal single-quoted path"
        , "logs_dir = \"out/my_logs\" # inline comment"
        , "images_dir = 'out/my_imgs'"
        ]
  writeFile (baseDir </> "tuskell.toml") toml
  res <- loadProjectConfig baseDir
  writeFile (baseDir </> "tuskell.toml") "entry = \"src\\q.tsk\"\n"
  badEsc <- loadProjectConfig baseDir
  writeFile (baseDir </> "tuskell.toml") "entry = src/lesson#2.tsk # trailing comment\n"
  hashPath <- loadProjectConfig baseDir
  writeFile (baseDir </> "tuskell.toml") "entyr = \"src/main.tsk\"\n"
  unknownKey <- loadProjectConfig baseDir
  let nonAsciiDir = baseDir </> "caf\233"
  nonAsciiInit <- initProject nonAsciiDir
  nonAsciiCfg  <- loadProjectConfig nonAsciiDir
  return $ do
    case res of
      Left err  -> Left ("unexpected config error: " ++ err)
      Right cfg -> do
        assertEq "pcName" "my_proj" (pcName cfg)
        assertEq "pcEntry" "src/custom.tsk" (pcEntry cfg)
        assertEq "pcLogsDir" "out/my_logs" (pcLogsDir cfg)
        assertEq "pcImagesDir" "out/my_imgs" (pcImagesDir cfg)
    case badEsc of
      Left _  -> Right ()
      Right _ -> Left "unsupported escape in tuskell.toml must fail"
    case hashPath of
      Left err  -> Left ("unexpected hash path error: " ++ err)
      Right cfg -> assertEq "unquoted hash path" "src/lesson#2.tsk" (pcEntry cfg)
    case unknownKey of
      Left err -> assertBool "unknown key error mentions 'entyr'" ("entyr" `isInfixOf` err)
      Right _  -> Left "unknown key 'entyr' in tuskell.toml must fail"
    case nonAsciiInit of
      Left err -> Left ("non-ASCII initProject failed: " ++ err)
      Right () -> case nonAsciiCfg of
        Left err  -> Left ("non-ASCII loadProjectConfig failed: " ++ err)
        Right cfg -> assertEq "non-ASCII pcName" "caf\233" (pcName cfg)

testReplSession :: IO TestResult
testReplSession = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let st0 = newReplState (projectOutputPaths (baseDir </> "out"))
  (st1, ok1) <- evalReplSnippet st0 "alphabet Bin = 0 1"
  (st2, ok2) <- evalReplSnippet st1 $ unlines
    [ "dfa Even : Bin"
    , "  start accept state q0 0->q0 1->q1"
    , "  state q1 0->q1 1->q0"
    ]
  -- Invalid snippet (undefined machine) must fail and preserve previous environment
  (st3, ok3) <- evalReplSnippet st2 "test Missing \"01\""
  -- Failed assertion in a multi-declaration snippet must fail and not commit new definitions
  (st3b, ok3b) <- evalReplSnippet st3 $ unlines
    [ "let Temp = minimize(Even)"
    , "assert empty(Temp)"
    ]
  (st4, ok4) <- evalReplSnippet st3b "test Even \"1010\""
  -- Redefining an existing machine in REPL succeeds without :reset
  (st5, ok5) <- evalReplSnippet st4 $ unlines
    [ "dfa Even : Bin"
    , "  start state q0 0->q0 1->q1"
    , "  accept state q1 0->q1 1->q0"
    ]
  (st6, ok6) <- evalReplSnippet st5 "assert accepts(Even, \"1\")"
  let envLines = describeRTEnv (rsRT st6)
  return $ do
    assertBool "alphabet snippet succeeds" ok1
    assertBool "multi-line dfa snippet succeeds" ok2
    assertBool "invalid snippet fails" (not ok3)
    assertBool "failed assertion snippet returns False" (not ok3b)
    assertBool "failed assertion snippet does not commit Temp" (not (any ("Temp" `isInfixOf`) envLines))
    assertBool "subsequent valid snippet still sees Even" ok4
    assertBool "redefining machine in REPL succeeds" ok5
    assertBool "redefined machine takes effect in REPL" ok6
    assertBool "describeRTEnv lists Even" (any ("Even" `isInfixOf`) envLines)

testNTMCrossBranchCycleTimeout :: IO TestResult
testNTMCrossBranchCycleTimeout = return $ do
  -- q0 branches to both q1 and q2; q1 -> q2 and q2 -> q1 form a cross-branch cycle.
  let tm = TM (S.singleton 'a') 0 (S.singleton 3) S.empty
             (M.fromList
               [ ((0, 'a'), [TMTrans 'a' TMS 1, TMTrans 'a' TMS 2])
               , ((1, 'a'), [TMTrans 'a' TMS 2])
               , ((2, 'a'), [TMTrans 'a' TMS 1])
               ])
             (M.fromList [(0,"q0"),(1,"q1"),(2,"q2"),(3,"qacc")])
      res = runTM 50 tm "a"
      -- Halting diamond (writes 'h', merges at qh) explored before a separate cycle (writes 'c').
      -- Timeout trace must attribute the timeout to the cycling branch ('c'), not the halting diamond ('h').
      tm2 = TM (S.singleton 'a') 0 (S.singleton 7) (S.singleton 6)
              (M.fromList
                [ ((0, 'a'), [TMTrans 'h' TMS 1, TMTrans 'h' TMS 2, TMTrans 'c' TMS 3, TMTrans 'c' TMS 4])
                , ((1, 'h'), [TMTrans 'h' TMS 5])
                , ((2, 'h'), [TMTrans 'h' TMS 5])
                , ((5, 'h'), [TMTrans 'h' TMS 6])
                , ((3, 'c'), [TMTrans 'c' TMS 4])
                , ((4, 'c'), [TMTrans 'c' TMS 3])
                ])
              (M.fromList [(0,"q0"),(1,"h1"),(2,"h2"),(3,"c1"),(4,"c2"),(5,"hm"),(6,"qrej"),(7,"qacc")])
      res2 = runTM 50 tm2 "a"
  case tmrVerdict res of
    TMTimeout _ -> Right ()
    other       -> Left ("expected TMTimeout for cross-branch cycle, got " ++ show other)
  case tmrVerdict res2 of
    TMTimeout _ -> assertEq "timeout tape must come from cycling branch" "c" (tmrFinalTape res2)
    other       -> Left ("expected TMTimeout for halting-diamond + cycle, got " ++ show other)

testAssertAcceptsRejects :: IO TestResult
testAssertAcceptsRejects = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let outDir = baseDir </> "out"
      passSrc = unlines
        [ "alphabet Bin = 0 1"
        , "dfa Even : Bin"
        , "  start accept state q0 0->q0 1->q1"
        , "  state q1 0->q1 1->q0"
        , "cfg AnBn : Bin"
        , "  S -> 0 S 1 | eps"
        , "assert accepts(Even, \"1010\")"
        , "assert rejects(Even, \"100\")"
        , "assert accepts(AnBn, \"0011\")"
        , "assert rejects(AnBn, \"001\")"
        ]
      failSrc = unlines
        [ "alphabet Bin = 0 1"
        , "dfa Even : Bin"
        , "  start accept state q0 0->q0 1->q1"
        , "  state q1 0->q1 1->q0"
        , "assert accepts(Even, \"1\")"
        ]
  case (tokenize passSrc >>= parseProgram, tokenize failSrc >>= parseProgram) of
    (Right passAst, Right failAst) -> do
      let passDiags = checkProgram passAst
          failDiags = checkProgram failAst
      passRes <- evalProgram outDir passAst
      failRes <- evalProgram outDir failAst
      return $ do
        assertBool "passSrc has no semantic errors" (not (hasErrors passDiags))
        assertBool "failSrc has no semantic errors" (not (hasErrors failDiags))
        assertBool "matching assert accepts/rejects must pass" (not (erFailed passRes))
        assertBool "mismatched assert accepts must fail" (erFailed failRes)
    _ -> return (Left "failed to parse assert accepts/rejects test sources")

testDrawAndStateNameCollisions :: IO TestResult
testDrawAndStateNameCollisions = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let outDir = baseDir </> "out"
      src = unlines
        [ "alphabet AB = a b"
        , "dfa A : AB"
        , "  start accept state DEAD a->DEAD"
        , "dfa B : AB"
        , "  start state q0 b->q1"
        , "  accept state q1 a->q1 b->q1"
        , "draw A & B"
        , "draw A | B"
        ]
  case tokenize src >>= parseProgram of
    Left err -> return (Left ("parse error: " ++ err))
    Right ast -> do
      _ <- evalProgram outDir ast
      hasAnd <- doesFileExist (outDir </> "_A__and__B_.dot")
      hasOr  <- doesFileExist (outDir </> "_A__or__B_.dot")
      let dUserDead = DFA (S.fromList "ab") 0 (S.singleton 0) (M.singleton (0, 'a') 0) (M.singleton 0 "DEAD") Nothing
          dComp     = dfaComplete dUserDead
          nBase     = NFA (S.singleton 'a') 0 (S.singleton 0) (M.singleton (0, Just 'a') (S.singleton 0)) (M.singleton 0 "q0")
          nStar2    = starNFA (starNFA nBase)
          starNames = M.elems (nNames nStar2)
      return $ do
        assertBool "draw A & B writes distinct .dot file" hasAnd
        assertBool "draw A | B writes distinct .dot file" hasOr
        assertEq "dfaComplete preserves user DEAD and creates distinct sink name"
          2 (S.size (S.fromList (M.elems (dNames dComp))))
        assertEq "double starNFA creates distinct S_star state names"
          (length starNames) (S.size (S.fromList starNames))

testTraceDanglingSymlinkReject :: IO TestResult
testTraceDanglingSymlinkReject = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let outDir    = baseDir </> "out"
      outside   = baseDir </> "escaped_dangling.log"
      dangling  = outDir </> "dangling.log"
      src       = unlines
        [ "alphabet A = a"
        , "dfa D : A"
        , "  start accept state q0 a->q0"
        , "trace D \"a\" to \"dangling.log\""
        ]
  createDirectory outDir
  linkRes <- try (createFileLink outside dangling) :: IO (Either IOException ())
  case linkRes of
    Left _ -> return (Right ())
    Right () -> case tokenize src >>= parseProgram of
      Left err -> return (Left ("parse error: " ++ err))
      Right ast -> do
        res <- evalProgram outDir ast
        escapedExists <- doesFileExist outside
        return $ do
          assertBool "dangling symlink trace must fail" (erFailed res)
          assertBool "dangling symlink target must not be created outside outDir" (not escapedExists)

testSourceLocations :: IO TestResult
testSourceLocations = bracket createUniqueTempDir removeDirectoryRecursive $ \dir -> do
  let mainFile = dir </> "main.tsk"
      libFile = dir </> "nested.tsk"
      parse = tokenizeFile mainFile "import \"lib.tsk\"\nlet Y = Unknown\n" >>= parseProgram
      resolve = either (return . Left) (resolveImports mainFile) parse
      expectError needle result = case result of
        Left err -> assertBool ("expected " ++ needle ++ ", got " ++ err) (needle `isInfixOf` err)
        Right _ -> Left ("expected failure: " ++ needle)
  writeFile (dir </> "lib.tsk") "import \"nested.tsk\"\n"
  writeFile libFile "// comment\r\n  let X = minimize(Missing)\r\n"
  semantic <- resolve
  writeFile libFile "let X = minimize(,)\n"
  syntax <- resolve
  writeFile libFile "import \"absent.tsk\"\n"
  missing <- resolve
  return $ do
    ast <- semantic
    case map formatDiagnostic (checkProgram ast) of
      [inner, outer] -> do
        assertBool inner ("nested.tsk:2:20: [ERROR]" `isInfixOf` inner)
        assertBool inner (("  let X = minimize(Missing)\n  " ++ replicate 19 ' ' ++ "^") `isInfixOf` inner)
        assertBool outer ((mainFile ++ ":2:9: [ERROR]") `isInfixOf` outer)
      ds -> Left ("expected two diagnostics, got " ++ show ds)
    expectError "nested.tsk:1:18: Syntax error" syntax
    expectError "nested.tsk:1:1: Import error" missing
    expectError "<repl>:1:10: Lexer error" (tokenizeFile "<repl>" "\"a\\\"b\"   @")
    expectError "<repl>:2:3: Lexer error" (tokenizeFile "<repl>" "# comment\nε @")
    expectError "<input>:1:12: Lexer error" (tokenize "run A \"\x1f600\" @")
    expectError "<input>:1:20: Syntax error" (tokenize "let X = // trailing\r\n" >>= parseProgram)
    expectError "<input>:2:11: Syntax error: empty CFG alternative" (tokenize "cfg G\n  S -> a |\n" >>= parseProgram)
    let joined = "ماشین\x200cحساب\x200d.tsk"
    expectError (joined ++ ":1:1: Lexer error") (tokenizeFile joined "@")
    case tokenizeFile "bad\ESC.tsk" "let X = , // \ESC\BEL" >>= parseProgram of
      Left err -> assertBool "diagnostics must not print raw terminal controls"
        (not (any (`elem` "\ESC\BEL") err) && "bad?.tsk:1:9:" `isInfixOf` err)
      Right _ -> Left "expected a syntax error"

testImportsAndCycles :: IO TestResult
testImportsAndCycles = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let libDir  = baseDir </> "lib"
      outDir  = baseDir </> "out"
      commonF = libDir </> "common.tsk"
      bF      = libDir </> "b.tsk"
      cF      = libDir </> "c.tsk"
      mainF   = baseDir </> "main.tsk"
      cycAF   = baseDir </> "cyc_a.tsk"
      cycBF   = baseDir </> "cyc_b.tsk"
      missF   = baseDir </> "missing_imp.tsk"
  createDirectory libDir
  writeFile commonF $ unlines
    [ "alphabet Bin = 0 1"
    , "dfa Base : Bin"
    , "  start accept state q0 0->q0 1->q1"
    , "  state q1 0->q1 1->q0"
    , "draw Base"
    ]
  writeFile bF $ unlines
    [ "import \"common.tsk\""
    , "let B = minimize(Base)"
    ]
  writeFile cF $ unlines
    [ "import \"common.tsk\""
    , "let C = !Base"
    ]
  writeFile mainF $ unlines
    [ "import \"lib/b.tsk\""
    , "import \"lib/c.tsk\""
    , "assert accepts(B, \"1010\")"
    , "assert accepts(C, \"100\")"
    ]
  writeFile cycAF "import \"cyc_b.tsk\"\n"
  writeFile cycBF "import \"cyc_a.tsk\"\n"
  writeFile missF "import \"does_not_exist.tsk\"\n"

  diamondOk <- compileAndRunFile mainF (flatOutputPaths outDir) False False False
  sideEffectDraw <- doesFileExist (outDir </> "Base.dot")

  cycRes <- case tokenize "import \"cyc_b.tsk\"\n" >>= parseProgram of
    Left err  -> return (Left err)
    Right ast -> resolveImports cycAF ast
  missRes <- case tokenize "import \"does_not_exist.tsk\"\n" >>= parseProgram of
    Left err  -> return (Left err)
    Right ast -> resolveImports missF ast

  let st0 = newReplState (flatOutputPaths outDir)
  (st1, okB) <- evalReplSnippet st0 ("import " ++ show bF)
  (st2, okC) <- evalReplSnippet st1 ("import " ++ show cF)
  -- Modify common.tsk on disk and re-import to ensure REPL picks up updated definitions
  writeFile commonF $ unlines
    [ "alphabet Bin = 0 1"
    , "dfa Base : Bin"
    , "  start state q0 0->q0 1->q1"
    , "  accept state q1 0->q1 1->q0"
    ]
  (st3, okReload) <- evalReplSnippet st2 ("import " ++ show commonF)
  (_, okUpdated)  <- evalReplSnippet st3 "assert accepts(Base, \"1\")"
  let identParseOk = case tokenize "alphabet A = a\ndfa import : A\n  start accept state import a->import\n" >>= parseProgram of
        Right _ -> True
        Left _  -> False

  return $ do
    assertBool "diamond import must succeed" diamondOk
    assertBool "imported file's draw statement must be skipped" (not sideEffectDraw)
    assertBool "REPL first import with shared dependency succeeds" okB
    assertBool "REPL second import sharing dependency deduplicates alphabet" okC
    assertBool "REPL reload after editing imported file succeeds" okReload
    assertBool "REPL uses updated definition after re-import" okUpdated
    assertBool "'import' remains valid as an identifier outside statement position" identParseOk
    case cycRes of
      Left err -> assertBool "cycle error mentions cycle" ("cycle" `isInfixOf` err)
      Right _  -> Left "import cycle must be rejected"
    case missRes of
      Left err -> assertBool "missing import mentions file not found" ("not found" `isInfixOf` err)
      Right _  -> Left "missing import file must be rejected"

testWatchObserverDeps :: IO TestResult
testWatchObserverDeps = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let mainF = baseDir </> "main.tsk"
      subD  = baseDir </> "sub dir"
      libF  = subD </> "lib.tsk"
      escF  = baseDir </> "esc name.tsk"
      deepF = baseDir </> "deep.tsk"
      missF = baseDir </> "missing.tsk"
      outD  = baseDir </> "out"
  createDirectory subD
  writeFile deepF "alphabet Bin = 0 1\ndfa D : Bin\n  start accept state q0 0->q0 1->q1\n  state q1 0->q1 1->q0\n"
  writeFile libF "import\"../deep.tsk\"\n"
  writeFile escF "alphabet A2 = a\n"
  -- main imports: a spaced path, an escaped-space path, and a missing file
  writeFile mainF $ unlines
    [ "import \"sub dir/lib.tsk\""
    , "import\"esc\\ name.tsk\""
    , "import \"missing.tsk\""
    ]
  observedRef <- newIORef []
  let observe p = modifyIORef' observedRef (p :)
  okBefore <- compileAndRunFileWithObserver observe mainF (flatOutputPaths outD) False False True
  observed <- readIORef observedRef
  canonLib  <- canonicalizePath libF
  canonEsc  <- canonicalizePath escF
  canonDeep <- canonicalizePath deepF
  canonObserved <- fmap concat $ mapM (\p -> do
    e <- doesFileExist p
    if e then do
      r <- try (canonicalizePath p) :: IO (Either IOException FilePath)
      return (either (const []) (:[]) r)
    else return []) observed
  -- recovery: create the missing file and re-check with a fresh observer
  writeFile missF "alphabet A3 = b\n"
  observed2Ref <- newIORef []
  okAfter <- compileAndRunFileWithObserver (modifyIORef' observed2Ref . (:)) mainF (flatOutputPaths outD) False False True
  observed2 <- readIORef observed2Ref
  return $ do
    assertBool "check fails while import missing" (not okBefore)
    assertBool ("exactly one observation per import edge (4 expected): " ++ show observed)
      (length observed == 4)
    assertBool ("spaced-path import observed: " ++ show observed) (canonLib `elem` canonObserved)
    assertBool "escaped-space import observed" (canonEsc `elem` canonObserved)
    assertBool "transitive no-whitespace import observed" (canonDeep `elem` canonObserved)
    assertBool "missing import observed for recovery" (any ("missing.tsk" `isSuffixOf`) observed)
    assertBool "check succeeds after missing file created" okAfter
    assertBool "recheck observes all four imports" (length observed2 == 4)

captureStderr :: IO a -> IO (a, String)
captureStderr action = bracket createUniqueTempDir removeDirectoryRecursive $ \dir -> do
  let path = dir </> "stderr.txt"
  result <- withFile path WriteMode $ \tmpH ->
    bracket (hDuplicate stderr)
      (\old -> do
        hFlush stderr
        hDuplicateTo old stderr
        hClose old)
      (\_ -> do
        hFlush stderr
        hDuplicateTo tmpH stderr
        r <- action
        hFlush stderr
        return r)
  captured <- readFile path
  _ <- evaluate (length captured)
  return (result, captured)

testReplInternalErrorRecovery :: IO TestResult
testReplInternalErrorRecovery = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let st0 = newReplState (projectOutputPaths (baseDir </> "out"))
  (st1, ok1) <- evalReplSnippet st0 $ unlines
    [ "alphabet Bin = 0 1"
    , "dfa Even : Bin"
    , "  start accept state q0 0->q0 1->q1"
    , "  state q1 0->q1 1->q0"
    ]
  let line = SourcePos "<test>" 1 1 "let Boom = Missing"
      invalidInternalDecls = [DLet line "Boom" (EVar line "Missing")]
  ((st2, ok2), errOut) <- captureStderr (evalReplStep st1 (rsSem st1) invalidInternalDecls)
  (st3, ok3) <- evalReplSnippet st2 "test Even \"1010\""
  return $ do
    assertBool "initial REPL definition succeeds" ok1
    assertBool "internal ErrorCall fails only the guarded step" (not ok2)
    assertBool "internal error is reported" ("Internal error:" `isInfixOf` errOut)
    assertBool "report identifies a Tuskell bug" ("Tuskell bug" `isInfixOf` errOut)
    assertEq "previous runtime environment is preserved"
      (describeRTEnv (rsRT st1)) (describeRTEnv (rsRT st2))
    assertBool "prior machine remains usable after internal error" ok3
    assertEq "environment remains stable through the follow-up command"
      (describeRTEnv (rsRT st2)) (describeRTEnv (rsRT st3))

testMultiDigitStateNames :: IO TestResult
testMultiDigitStateNames = return $
  case tokenize src >>= parseProgram of
    Left err -> Left ("unexpected multi-digit state parse error: " ++ err)
    Right decls -> do
      let states = concat [ss | DMachine _ _ _ _ _ ss <- decls]
          names = map sdName states
          targets = concatMap (concatMap tdTargets . sdTrans) states
      assertBool "state name '10' must be preserved" ("10" `elem` names)
      assertBool "transition target '10' must be preserved" ("10" `elem` targets)
      assertBool "multi-digit state machine must pass semantic checking" (not (hasErrors (checkProgram decls)))
  where
    src = unlines
      [ "alphabet A = a"
      , "dfa D : A"
      , "  start state q0 a->10"
      , "  accept state 10 a->10"
      ]

testPdaMultiDigitPush :: IO TestResult
testPdaMultiDigitPush = return $
  case tokenize src >>= parseProgram of
    Left err -> Left ("unexpected multi-digit PDA push parse error: " ++ err)
    Right decls ->
      case [states | DMachine _ KPDA _ _ _ states <- decls] of
        [states] -> do
          let idMap = M.fromList (zip (map sdName states) [0..])
              names = M.fromList [ (sid, sname) | (sname, sid) <- M.toList idMap ]
              startId = case filter sdStart states of
                          (s0 : _) -> idMap M.! sdName s0
                          []       -> 0
              accSet = S.fromList [ idMap M.! sdName st | st <- states, sdAccept st ]
              splitPush s = map (:[]) s
              trans = M.fromListWith (++)
                [ (idMap M.! sdName st, [PDATrans (tdSym td) (tdPop td) (splitPush (maybe "" id (tdOut td))) (idMap M.! tgt)])
                | st <- states, td <- sdTrans st, tgt <- tdTargets td
                ]
              pda = PDA (S.singleton 'a') startId accSet trans names
              res = runPDA 100 pda ""
              pushTexts = [ out | st <- states, td <- sdTrans st, Just out <- [tdOut td] ]
          assertBool "push text must preserve exact digits" ("00" `elem` pushTexts)
          case pdaSteps res of
            (step : _) -> assertEq "first executed step pushes two zero stack symbols" ["0", "0"] (psStack step)
            []         -> Left "expected at least one executed PDA step"
          assertBool "PDA must pop both pushed zero symbols and accept" (pdaAccepted res && not (pdaTimedOut res))
        _ -> Left "expected exactly one parsed PDA declaration"
  where
    src = unlines
      [ "alphabet A = a"
      , "pda P : A"
      , "  start state p0 eps,eps/00->p1"
      , "  state p1 eps,0/eps->p2"
      , "  state p2 eps,0/eps->p3"
      , "  accept state p3"
      ]

testTMMultiDigitStateNames :: IO TestResult
testTMMultiDigitStateNames = return $
  case tokenize src >>= parseProgram of
    Left err -> Left ("unexpected multi-digit TM parse error: " ++ err)
    Right decls -> do
      let states = concat [ss | DMachine _ KTM _ _ _ ss <- decls]
          names = map sdName states
          targets = concatMap (concatMap tdTargets . sdTrans) states
      assertBool "TM start state '10' must be preserved" ("10" `elem` names)
      assertBool "TM transition target '11' must be preserved" ("11" `elem` targets)
      assertBool "multi-digit TM machine must pass semantic checking" (not (hasErrors (checkProgram decls)))
  where
    src = unlines
      [ "alphabet A = a"
      , "tm T : A"
      , "  start state 10 a/a,R->11"
      , "  accept state 11"
      ]

testExactLimitOverflow :: IO TestResult
testExactLimitOverflow = return $
  case tokenize src >>= parseProgram of
    Left err -> assertBool "uint64-overflow limit must keep the bounded Int range error"
      ("supported Int range" `isInfixOf` err)
    Right _ -> Left "limit 18446744073709551616 must be rejected as outside the Int range"
  where
    src = unlines
      [ "alphabet A = a"
      , "dfa D : A"
      , "  start accept state q0 a->q0"
      , "run D \"\" limit 18446744073709551616"
      ]

testFailedLetNoCascade :: IO TestResult
testFailedLetNoCascade = return $ do
  ds1 <- checkSource cascadeSrc
  let errs1 = filter ((== DError) . diagLevel) ds1
  assertEq "failed definition chain must produce exactly one semantic error" 1 (length errs1)
  assertBool "the sole error must name the genuinely undefined identifier"
    (any (\d -> "Nope" `isInfixOf` diagMsg d) errs1)
  ds2 <- checkSource (cascadeSrc ++ "run Later \"ab\"\n")
  let errs2 = filter ((== DError) . diagLevel) ds2
  assertEq "a later genuinely undefined identifier must still be reported" 2 (length errs2)
  assertBool "later error still names Nope" (any (\d -> "Nope" `isInfixOf` diagMsg d) errs2)
  assertBool "later error names the genuinely undefined identifier" (any (\d -> "Later" `isInfixOf` diagMsg d) errs2)
  where
    cascadeSrc = unlines
      [ "let X = minimize(Nope)"
      , "let Y = minimize(X)"
      , "assert equiv(X, Y)"
      , "draw X"
      , "run X \"ab\""
      , "test Y \"a\""
      ]

testIncompleteDfaSingleWarning :: IO TestResult
testIncompleteDfaSingleWarning = return $ do
  ds <- checkSource src
  let incomplete = filter (\d -> diagLevel d == DWarning && "Incomplete DFA" `isInfixOf` diagMsg d) ds
  case incomplete of
    [w] -> do
      assertBool "warning includes the total missing transition count"
        ("24 missing transitions" `isInfixOf` diagMsg w)
      assertBool "warning groups missing symbols per state"
        ("s0 on b,c,d,e" `isInfixOf` diagMsg w)
      assertBool "warning keeps the file:line:col [WARN] diagnostic prefix"
        ("<input>:2:1: [WARN]" `isInfixOf` formatDiagnostic w)
    _ -> Left ("expected exactly one incomplete-DFA warning, got " ++ show (length incomplete) ++ ": " ++ show incomplete)
  where
    src = unlines
      [ "alphabet A = a b c d e"
      , "dfa D : A"
      , "  start state s0 a->s0"
      , "  state s1"
      , "  state s2"
      , "  state s3"
      , "  accept state s4"
      ]

testFailedRebindingPoisonsStaleType :: IO TestResult
testFailedRebindingPoisonsStaleType = return $ do
  ds <- checkSource src
  let errs = filter ((== DError) . diagLevel) ds
  assertEq "failed rebinding must leave only the root undefined-identifier error" 1 (length errs)
  assertBool "the sole rebinding error must name Nope"
    (any (\d -> "Nope" `isInfixOf` diagMsg d) errs)
  where
    src = unlines
      [ "alphabet A = a"
      , "dfa D : A"
      , "  start accept state q0 a->q0"
      , "let X = D"
      , "let X = minimize(Nope)"
      , "let Y = cnf(X)"
      ]

testToPdaCykMembership :: IO TestResult
testToPdaCykMembership = bracket createUniqueTempDir removeDirectoryRecursive $ \dir -> do
  let src = unlines
        [ "alphabet AB = a b"
        , "cfg E : AB"
        , "  S -> S a | b"
        , "let P = to_pda(E)"
        , "test P \"baaaaaaaaaaaaaaa\""
        , "test P \"a\""
        , "run P \"a\""
        , "assert rejects(P, \"a\")"
        ]
  case tokenize src >>= parseProgram of
    Left err -> return (Left ("parse error: " ++ err))
    Right ast -> do
      res <- evalProgram dir ast
      initRes <- writeStarterProjectTest (dir </> "cyk-pda-project") src
      projectOk <- case initRes of
        Left _   -> return False
        Right () -> testProject (dir </> "cyk-pda-project")
      let lg = erSessionLog res
          note = "(decided by CYK on source grammar E)"
      return $ do
        assertBool "source has no semantic errors" (not (hasErrors (checkProgram ast)))
        assertBool "to_pda membership checks must pass" (not (erFailed res))
        assertBool "project suite is PASS rather than INCONCLUSIVE" projectOk
        assertEq "CYK-decided PDA membership never counts a timeout" 0 (erTimeoutCount res)
        assertEq "assert rejects is a completed verified check" 1 (erCheckCount res)
        assertBool "long accepted input is accepted by CYK"
          (("on \"baaaaaaaaaaaaaaa\" => ACCEPT " ++ note) `isInfixOf` lg)
        assertBool "left-recursive nonmember is rejected by CYK"
          (("on \"a\" => REJECT " ++ note) `isInfixOf` lg)
        assertBool "assertion carries the CYK provenance note"
          (("rejects(P, \"a\") => REJECT " ++ note) `isInfixOf` lg)

testHandwrittenPdaLoopTimeout :: IO TestResult
testHandwrittenPdaLoopTimeout = bracket createUniqueTempDir removeDirectoryRecursive $ \dir -> do
  let src = unlines
        [ "alphabet A = a"
        , "pda Push : A"
        , "  start state p eps,eps/X->p"
        , "test Push \"\" limit 4"
        ]
  case tokenize src >>= parseProgram of
    Left err -> return (Left ("parse error: " ++ err))
    Right ast -> do
      res <- evalProgram dir ast
      return $ do
        assertBool "hand-written PDA test type-checks" (not (hasErrors (checkProgram ast)))
        assertEq "hand-written looping PDA still counts a timeout" 1 (erTimeoutCount res)
        assertBool "hand-written looping PDA still prints TIMEOUT"
          ("=> TIMEOUT (configs=" `isInfixOf` erSessionLog res)
        assertBool "exploratory timeout is not rewritten to rejection"
          (not ("=> REJECT" `isInfixOf` erSessionLog res))

kthFromEndNFA :: Int -> NFA
kthFromEndNFA k =
  let states = [0 .. k]
      names  = M.fromList [ (q, "q" ++ show q) | q <- states ]
      trans  = M.fromListWith S.union
        ( [ ((0, Just '0'), S.singleton 0)
          , ((0, Just '1'), S.fromList [0, 1])
          ] ++
          [ ((i, Just c), S.singleton (i + 1))
          | i <- [1 .. k - 1]
          , c <- "01"
          ] )
  in NFA (S.fromList "01") 0 (S.singleton k) trans names

kthFromEndNFASource :: Int -> String
kthFromEndNFASource k = unlines $
  [ "alphabet Bin = 0 1"
  , "nfa N : Bin"
  , "  start state q0 0->q0 1->q0 1->q1"
  ] ++
  [ "  state q" ++ show i ++ " 0->q" ++ show (i + 1) ++ " 1->q" ++ show (i + 1)
  | i <- [1 .. k - 1]
  ] ++
  [ "  accept state q" ++ show k ]

kthFromEndSource :: Int -> String
kthFromEndSource k = kthFromEndNFASource k ++ "let D = determinize(N)\n"

testDeterminizeStateCap :: IO TestResult
testDeterminizeStateCap = return $ do
  case determinizeWithLimit defaultDeterminizeStateCap (kthFromEndNFA 17) of
    Left err -> Left ("k=17 subset construction must fit the default cap: " ++ err)
    Right d  -> assertEq "k=17 yields exactly 2^17 reachable subsets" 131072 (dfaStateCount d)
  case determinizeWithLimit 32 (kthFromEndNFA 5) of
    Left err -> Left ("k=5 must fit an exact 32-state cap: " ++ err)
    Right d  -> assertEq "exact cap boundary is allowed" 32 (dfaStateCount d)
  case determinizeWithLimit 16 (kthFromEndNFA 5) of
    Right d -> Left ("small cap must fail before producing " ++ show (dfaStateCount d) ++ " states")
    Left err -> do
      assertBool "small-cap error names the configured cap" ("exceeded 16 DFA states" `isInfixOf` err)
      assertBool "small-cap error explains the exponential construction" ("exponential" `isInfixOf` err)

testDeterminizeRuntimeErrorHandling :: IO TestResult
testDeterminizeRuntimeErrorHandling = bracket createUniqueTempDir removeDirectoryRecursive $ \baseDir -> do
  let projDir = baseDir </> "det-cap-project"
      src     = kthFromEndSource 19
  initRes <- writeStarterProjectTest projDir src
  case initRes of
    Left err -> return (Left ("project setup failed: " ++ err))
    Right () -> do
      projectOk <- testProject projDir
      return (assertBool "determinize cap overflow must make project tests ERROR/nonzero" (not projectOk))

testCykNullableEmptyFast :: IO TestResult
testCykNullableEmptyFast = return $
  case cykParse nullableGrammar "" of
    Just (PTEps "S") -> Right ()
    other -> Left ("nullable grammar must accept the empty string without CNF subset enumeration, got " ++ show other)
  where
    nullableNames = [ "A" ++ show i | i <- [1 .. 40 :: Int] ]
    nullableGrammar = CFG
      { cfgAlpha = S.singleton 'a'
      , cfgStart = "S"
      , cfgNonTerms = S.fromList ("S" : nullableNames)
      , cfgRules = ("S", map GNT nullableNames) : [ (nt, []) | nt <- nullableNames ]
      }

testDeterminizeFailurePreservesArtifact :: IO TestResult
testDeterminizeFailurePreservesArtifact = bracket createUniqueTempDir removeDirectoryRecursive $ \dir -> do
  let src = kthFromEndNFASource 19 ++ unlines
        [ "draw N \"Same\""
        , "draw determinize(N) \"Same\""
        ]
  case tokenize src >>= parseProgram of
    Left err -> return (Left ("parse error: " ++ err))
    Right ast -> do
      res <- evalProgram dir ast
      let dotPath = dir </> "Same.dot"
      exists <- doesFileExist dotPath
      contents <- if exists then readFile dotPath else return ""
      length contents `seq` return $ do
        assertEq "failed determinize draw stops execution as a runtime error" ExecutionError (erStatus res)
        assertBool "runtime error names the determinize state cap"
          ("determinize(N) exceeded 200000 DFA states" `isInfixOf` erSessionLog res)
        assertBool "the first draw artifact still exists" exists
        assertBool "failed overwrite preserves the original graph"
          ("digraph \"N\"" `isInfixOf` contents)
