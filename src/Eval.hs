{-# LANGUAGE ScopedTypeVariables #-}

module Eval
  ( EvalResult(..)
  , EvalStatus(..)
  , OutputPaths(..)
  , RTEnv
  , flatOutputPaths
  , projectOutputPaths
  , emptyRTEnv
  , rtEnvFailed
  , forceRTEnvForDecls
  , describeRTEnv
  , evalProgram
  , evalProgramWithPaths
  , evalDeclsFrom
  , TuskellRuntimeError(..)
  , tryEval
  ) where

import AST
import Automata
import Regex
import CFG
import PDA
import TM
import Decide
import Dot
import Trace
import Control.Exception (Exception, SomeAsyncException, SomeException, displayException, fromException, throw, throwIO, try)
import Control.Monad (foldM)
import Data.Char (isAlphaNum)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Directory (createDirectoryIfMissing, pathIsSymbolicLink)
import System.FilePath ((</>), dropExtension, isAbsolute, splitDirectories, takeDirectory)
import System.IO.Error (isDoesNotExistError)

data Value
  = VDFA   DFA
  | VNFA   NFA
  | VMealy Mealy
  | VCFG   CFG
  | VPDA   PDA (Maybe (String, CFG))
  | VTM    TM
  | VPCP   PCP
  | VSAT   SAT
  deriving (Eq, Show)

-- Keep the most severe outcome when evaluation continues after a failed check.
data EvalStatus = Completed | AssertionTimeout | CheckFailed | ExecutionError
  deriving (Eq, Ord, Show)

newtype TuskellRuntimeError = TuskellRuntimeError String
  deriving (Eq, Show)

instance Exception TuskellRuntimeError

tryEval :: forall a. IO a -> IO (Either String a)
tryEval action = do
  res <- try action :: IO (Either SomeException a)
  case res of
    Right x -> return (Right x)
    Left ex
      | isJust (fromException ex :: Maybe SomeAsyncException) -> throwIO ex
      | otherwise -> return $ case fromException ex of
          Just (TuskellRuntimeError msg) -> Left msg
          Nothing -> Left ("Internal error: " ++ displayException ex
                           ++ "\nThis is a Tuskell bug; please report it.")

runtimeErrorAt :: Line -> String -> a
runtimeErrorAt ln msg = throw (TuskellRuntimeError (formatAt ln ("[RUNTIME ERROR] " ++ msg)))

data RTEnv = RTEnv
  { rtAlphas       :: M.Map String (S.Set Char)
  , rtVars         :: M.Map String Value
  , rtLogs         :: [String]
  , rtStatus       :: !EvalStatus
  , rtCheckCount   :: !Int
  , rtTimeoutCount :: !Int
  }

data EvalResult = EvalResult
  { erSessionLog   :: String
  , erFailed       :: Bool
  , erStatus       :: EvalStatus
  , erCheckCount   :: Int
  , erTimeoutCount :: Int
  }

data OutputPaths = OutputPaths
  { opLogDir   :: FilePath
  , opImageDir :: FilePath
  } deriving (Eq, Show)

flatOutputPaths :: FilePath -> OutputPaths
flatOutputPaths dir = OutputPaths dir dir

projectOutputPaths :: FilePath -> OutputPaths
projectOutputPaths outDir = OutputPaths (outDir </> "logs") (outDir </> "images")

emptyRTEnv :: RTEnv
emptyRTEnv = RTEnv M.empty M.empty [] Completed 0 0

rtEnvFailed :: RTEnv -> Bool
rtEnvFailed env = rtStatus env /= Completed

-- Fully evaluate definitions introduced by one REPL step without depending on
-- deepseq. Rendering those values with Show reaches every lazily constructed
-- field. Earlier session bindings and log entries are not rendered again.
forceRTEnvForDecls :: Program -> RTEnv -> RTEnv
forceRTEnvForDecls decls env =
  forceString (concatMap show alphaEntries) `seq`
  forceString (concatMap show varEntries) `seq`
  rtStatus env `seq`
  rtCheckCount env `seq`
  rtTimeoutCount env `seq`
  env
  where
    alphaKeys = S.toList (S.fromList [ fromMaybe defaultAlphaKey mName | DAlphabet _ mName _ <- decls ])
    alphaEntries = [ (key, v) | key <- alphaKeys, Just v <- [M.lookup key (rtAlphas env)] ]
    varNames = S.toList (S.fromList (concatMap boundName decls))
    varEntries = [ (name, v) | name <- varNames, Just v <- [M.lookup name (rtVars env)] ]

    boundName (DMachine _ _ name _ _ _) = [name]
    boundName (DCFG _ name _ _)          = [name]
    boundName (DPCP _ name _)            = [name]
    boundName (DSAT _ name _)            = [name]
    boundName (DLet _ name _)            = [name]
    boundName _                          = []

forceString :: String -> ()
forceString [] = ()
forceString (c : cs) = c `seq` forceString cs

describeRTEnv :: RTEnv -> [String]
describeRTEnv env =
  let alphaLines =
        [ "  alphabet " ++ k ++ " = " ++ unwords (map (:[]) (S.toList s))
        | (k, s) <- M.toList (rtAlphas env)
        ]
      varLines =
        [ "  " ++ k ++ " : " ++ describeVal v
        | (k, v) <- M.toList (rtVars env)
        ]
  in if null alphaLines && null varLines
       then ["(environment is empty)"]
       else alphaLines ++ varLines

defaultAlphaKey :: String
defaultAlphaKey = "<default>"

defaultStepLimit :: Int
defaultStepLimit = 5000

defaultPCPLimit :: Int
defaultPCPLimit = 12

sanitize :: String -> String
sanitize = concatMap clean
  where
    clean '&' = "_and_"
    clean '|' = "_or_"
    clean '!' = "not_"
    clean '*' = "_star"
    clean '.' = "_dot_"
    clean '>' = "_gt_"
    clean c
      | isAlphaNum c || c == '_' || c == '-' = [c]
      | otherwise = "_"

toDir :: MoveDir -> TMDir
toDir MLeft  = TML
toDir MRight = TMR
toDir MStay  = TMS

buildMachine :: AutoKind -> S.Set Char -> S.Set Char -> [StateDecl] -> Value
buildMachine kind inAlpha outAlpha states =
  let idMap   = M.fromList (zip (map sdName states) [0..])
      names   = M.fromList [ (sid, sname) | (sname, sid) <- M.toList idMap ]
      startId = case filter sdStart states of
                  (s0 : _) -> idMap M.! sdName s0
                  []       -> 0
      accSet  = S.fromList [ idMap M.! sdName st | st <- states, sdAccept st ]
      rejSet  = S.fromList [ idMap M.! sdName st | st <- states, sdReject st ]
  in case kind of
       KDFA ->
         let trans = M.fromList
               [ ((idMap M.! sdName st, c), idMap M.! tgt)
               | st <- states, td <- sdTrans st
               , Just c <- [tdSym td], tgt : _ <- [tdTargets td]
               ]
             raw = DFA inAlpha startId accSet trans names Nothing
         in VDFA (raw { dDead = detectDeadState raw })
       KNFA ->
         let trans = M.fromListWith S.union
               [ ((idMap M.! sdName st, tdSym td), S.singleton (idMap M.! tgt))
               | st <- states, td <- sdTrans st, tgt <- tdTargets td
               ]
         in VNFA (NFA inAlpha startId accSet trans names)
       KMealy ->
         let trans = M.fromList
               [ ((idMap M.! sdName st, c), (outStr, idMap M.! tgt))
               | st <- states, td <- sdTrans st
               , Just c <- [tdSym td], Just outStr <- [tdOut td], tgt : _ <- [tdTargets td]
               ]
         in VMealy (Mealy inAlpha outAlpha startId trans names)
       KPDA ->
         let trans = M.fromListWith (++)
               [ (idMap M.! sdName st, [PDATrans (tdSym td) (tdPop td) (splitPush (fromMaybe "" (tdOut td))) (idMap M.! tgt)])
               | st <- states, td <- sdTrans st, tgt <- tdTargets td
               ]
         in VPDA (PDA inAlpha startId accSet trans names) Nothing
       KTM ->
         let trans = M.fromListWith (++)
               [ ((idMap M.! sdName st, c), [TMTrans wCh (toDir d) (idMap M.! tgt)])
               | st <- states, td <- sdTrans st
               , Just c <- [tdSym td]
               , Just (wCh : _) <- [tdOut td]
               , Just d <- [tdDir td]
               , tgt <- tdTargets td
               ]
         in VTM (TM inAlpha startId accSet rejSet trans names)
  where
    splitPush "" = []
    splitPush s  = map (:[]) s

buildCFG :: S.Set Char -> [CFGRuleDecl] -> CFG
buildCFG alpha decls =
  let lhsSet  = S.fromList (map crLhs decls)
      startNT = case decls of
                  (r : _) -> crLhs r
                  []      -> "S"
      toGSym s
        | S.member s lhsSet = GNT s
        | otherwise = case s of
                        [c] -> GTM c
                        _   -> GNT s
      rules = [ (crLhs r, map toGSym alt) | r <- decls, alt <- crAlts r ]
  in CFG alpha startNT lhsSet rules

valueAsDFAAt :: Line -> String -> Value -> DFA
valueAsDFAAt _ _ (VDFA d) = d
valueAsDFAAt ln operation (VNFA n) =
  case determinizeWithLimit defaultDeterminizeStateCap n of
    Right d  -> d
    Left _   -> runtimeErrorAt ln (determinizeLimitMessage operation defaultDeterminizeStateCap)
valueAsDFAAt _ _ _        = error "Internal type error: expected DFA/NFA"

valueAsNFA :: Value -> NFA
valueAsNFA (VNFA n) = n
valueAsNFA (VDFA d) = dfaToNFA d
valueAsNFA _        = error "Internal type error: expected DFA/NFA"

evalExpr :: RTEnv -> Expr -> Value
evalExpr env (EVar _ name) = rtVars env M.! name
evalExpr env (ERegex _ mAlpha pat) =
  let aKey  = fromMaybe defaultAlphaKey mAlpha
      alpha = rtAlphas env M.! aKey
  in case regexToNFA alpha pat of
       Right n  -> VNFA n
       Left err -> error ("Internal regex error: " ++ err)
evalExpr env (EDeterminize ln e) =
  case evalExpr env e of
    VDFA d -> VDFA d
    v@VNFA{} -> VDFA (valueAsDFAAt ln ("determinize(" ++ exprLabel e ++ ")") v)
    v      -> v
evalExpr env (EMinimize ln e) =
  case evalExpr env e of
    VMealy m -> VMealy (minimizeMealy m)
    other    -> VDFA (minimize (valueAsDFAAt ln ("determinize required by minimize(" ++ exprLabel e ++ ")") other))
evalExpr env (ECNF _ e) =
  case evalExpr env e of
    VCFG g -> VCFG (toCNF g)
    _      -> error "Internal type error: cnf() requires CFG"
evalExpr env (EToPDA _ e) =
  case evalExpr env e of
    VCFG g -> VPDA (cfgToPDA g) (Just (exprLabel e, g))
    _      -> error "Internal type error: to_pda() requires CFG"
evalExpr env (EComplement ln e) =
  VDFA (complementDFA (valueAsDFAAt ln ("determinize required by complement") (evalExpr env e)))
evalExpr env (EStar _ e) =
  VNFA (starNFA (valueAsNFA (evalExpr env e)))
evalExpr env (EConcat _ e1 e2) =
  VNFA (concatNFA (valueAsNFA (evalExpr env e1)) (valueAsNFA (evalExpr env e2)))
evalExpr env (EIntersect ln e1 e2) =
  VDFA (productDFA (&&)
         (valueAsDFAAt ln "determinize required by intersection" (evalExpr env e1))
         (valueAsDFAAt ln "determinize required by intersection" (evalExpr env e2)))
evalExpr env (EUnion ln e1 e2) =
  VDFA (productDFA (||)
         (valueAsDFAAt ln "determinize required by union" (evalExpr env e1))
         (valueAsDFAAt ln "determinize required by union" (evalExpr env e2)))
evalExpr env (ECompose _ e1 e2) =
  case (evalExpr env e1, evalExpr env e2) of
    (VMealy m1, VMealy m2) -> VMealy (composeMealy m1 m2)
    _ -> error "Internal type error: composition '>>' requires Mealy"

logLine :: String -> RTEnv -> RTEnv
logLine s env = env { rtLogs = s : rtLogs env }

markCheck :: RTEnv -> RTEnv
markCheck env = env { rtCheckCount = rtCheckCount env + 1 }

markTimeout :: RTEnv -> RTEnv
markTimeout env = env { rtTimeoutCount = rtTimeoutCount env + 1 }

tmTimedOut :: TMRunResult -> Bool
tmTimedOut r = case tmrVerdict r of
  TMTimeout _ -> True
  _           -> False

recordTM :: TMRunResult -> RTEnv -> RTEnv
recordTM res env = if tmTimedOut res then markTimeout env else env

describeVal :: Value -> String
describeVal (VDFA d)   = "DFA (" ++ show (dfaStateCount d) ++ " states)"
describeVal (VNFA n)   = "NFA (" ++ show (nfaStateCount n) ++ " states)"
describeVal (VMealy m) = "Mealy (" ++ show (mealyStateCount m) ++ " states)"
describeVal (VCFG g)   = "CFG (" ++ show (cfgRuleCount g) ++ " rules)"
describeVal (VPDA p _) = "PDA (" ++ show (pdaStateCount p) ++ " states)"
describeVal (VTM t)    = "TM (" ++ show (tmStateCount t) ++ " states)"
describeVal (VPCP p)   = "PCP (" ++ show (length (pcpTiles p)) ++ " tiles)"
describeVal (VSAT s)   = "SAT (" ++ show (length (satClauses s)) ++ " clauses)"

evalProgram :: FilePath -> Program -> IO EvalResult
evalProgram outDir = evalProgramWithPaths (flatOutputPaths outDir)

evalProgramWithPaths :: OutputPaths -> Program -> IO EvalResult
evalProgramWithPaths paths decls = do
  createDirectoryIfMissing True (opLogDir paths)
  createDirectoryIfMissing True (opImageDir paths)
  finalEnv <- evalDeclsCatchingRuntime paths emptyRTEnv decls
  let sessionText = unlines (reverse (rtLogs finalEnv))
      sessionPath = opLogDir paths </> "session.log"
  writeFile sessionPath sessionText
  putStrLn $ "[LOG] Combined session log saved to " ++ sessionPath
  return EvalResult
    { erSessionLog = sessionText
    , erFailed = rtEnvFailed finalEnv
    , erStatus = rtStatus finalEnv
    , erCheckCount = rtCheckCount finalEnv
    , erTimeoutCount = rtTimeoutCount finalEnv
    }

evalDeclsFrom :: OutputPaths -> RTEnv -> Program -> IO RTEnv
evalDeclsFrom paths env decls = do
  createDirectoryIfMissing True (opLogDir paths)
  createDirectoryIfMissing True (opImageDir paths)
  evalDeclsCatchingRuntime paths (env { rtStatus = Completed, rtCheckCount = 0, rtTimeoutCount = 0 }) decls

evalDeclsCatchingRuntime :: OutputPaths -> RTEnv -> Program -> IO RTEnv
evalDeclsCatchingRuntime paths env decls = fst <$> foldM step (env, False) decls
  where
    step (acc, stopped) decl
      | stopped = return (acc, True)
      | otherwise = do
          res <- try (stepDecl paths acc decl)
          case res of
            Right acc' -> return (acc', False)
            Left (TuskellRuntimeError err) -> do
              acc' <- emitLine err (acc { rtStatus = ExecutionError })
              return (acc', True)

stepDecl :: OutputPaths -> RTEnv -> Decl -> IO RTEnv
stepDecl _ env (DImport _ _) = return env
stepDecl _ env (DAlphabet _ mName syms) = do
  let key = fromMaybe defaultAlphaKey mName
  return env { rtAlphas = M.insert key (S.fromList syms) (rtAlphas env) }

stepDecl _ env (DMachine _ kind mname mInA mOutA states) = do
  let inKey    = fromMaybe defaultAlphaKey mInA
      outKey   = fromMaybe inKey mOutA
      inAlpha  = rtAlphas env M.! inKey
      outAlpha = rtAlphas env M.! outKey
      v        = buildMachine kind inAlpha outAlpha states
      info     = "[DEF]  " ++ mname ++ " : " ++ describeVal v
  putStrLn info
  return $ logLine info (env { rtVars = M.insert mname v (rtVars env) })

stepDecl _ env (DCFG _ gname mAlpha rules) = do
  let key   = fromMaybe defaultAlphaKey mAlpha
      alpha = rtAlphas env M.! key
      g     = buildCFG alpha rules
      v     = VCFG g
      info  = "[DEF]  " ++ gname ++ " : " ++ describeVal v
  putStrLn info
  return $ logLine info (env { rtVars = M.insert gname v (rtVars env) })

stepDecl _ env (DPCP _ name tiles) = do
  let v    = VPCP (PCP name tiles)
      info = "[DEF]  " ++ name ++ " : " ++ describeVal v
  putStrLn info
  return $ logLine info (env { rtVars = M.insert name v (rtVars env) })

stepDecl _ env (DSAT _ name clauses) = do
  let toLit (LPos x) = Pos x
      toLit (LNeg x) = Neg x
      v    = VSAT (SAT name (map (map toLit) clauses))
      info = "[DEF]  " ++ name ++ " : " ++ describeVal v
  putStrLn info
  return $ logLine info (env { rtVars = M.insert name v (rtVars env) })

stepDecl _ env (DLet _ vname expr) = do
  let v    = evalExpr env expr
      info = "[LET]  " ++ vname ++ " = " ++ exprLabel expr ++ "  -> " ++ describeVal v
  putStrLn info
  return $ logLine info (env { rtVars = M.insert vname v (rtVars env) })

stepDecl paths env (DRun ln expr inp mLim) = do
  let v   = evalExpr env expr
      lim = fromMaybe defaultStepLimit mLim
      lbl = exprLabel expr
  case v of
    VMealy m -> case mealyRun m inp of
      Right o -> emitLine ("[RUN]  line " ++ show ln ++ ": " ++ lbl ++ "(" ++ show inp ++ ") => " ++ show o) env
      Left e  -> emitError ln ("[RUN ERROR] " ++ lbl ++ "(" ++ show inp ++ ") => " ++ e) env
    VTM tm ->
      let res = runTM lim tm inp
      in emitLine ("[RUN]  line " ++ show ln ++ ": " ++ lbl ++ "(" ++ show inp ++ ") => "
                   ++ show (tmrVerdict res) ++ " | tape=" ++ show (tmrFinalTape res)
                   ++ " (steps=" ++ show (tmrSteps res) ++ ", cells=" ++ show (tmrCellsUsed res) ++ ")")
                   (recordTM res env)
    _ -> stepDecl paths env (DTest ln expr inp Nothing mLim)

stepDecl _ env0 (DTest ln expr inp mExp mLim) = do
  let env = case mExp of
              Just _  -> markCheck env0
              Nothing -> env0
      v   = evalExpr env expr
      lim = fromMaybe defaultStepLimit mLim
      lbl = exprLabel expr
  case v of
    VDFA d ->
      emitLine ("[TEST] line " ++ show ln ++ ": " ++ lbl ++ " on " ++ show inp
                ++ " => " ++ if dfaAccepts d inp then "ACCEPT" else "REJECT") env
    VNFA n ->
      emitLine ("[TEST] line " ++ show ln ++ ": " ++ lbl ++ " on " ++ show inp
                ++ " => " ++ if nfaAccepts n inp then "ACCEPT" else "REJECT") env
    VMealy m ->
      case mealyRun m inp of
        Left err -> emitError ln ("[TEST ERROR] " ++ lbl ++ " => " ++ err) env
        Right o  -> case mExp of
          Nothing -> emitLine ("[TEST] line " ++ show ln ++ ": " ++ lbl ++ "(" ++ show inp ++ ") => " ++ show o) env
          Just ex | o == ex   -> emitLine ("[TEST PASS] line " ++ show ln ++ ": " ++ lbl ++ "(" ++ show inp ++ ") == " ++ show ex) env
                  | otherwise -> emitFail ln ("[TEST FAIL] " ++ lbl ++ "(" ++ show inp ++ ") => got " ++ show o ++ ", expected " ++ show ex) env
    VCFG g ->
      let ok = case cykParse g inp of Just _ -> True; Nothing -> False
      in emitLine ("[TEST] line " ++ show ln ++ ": " ++ lbl ++ " (CYK) on " ++ show inp
                   ++ " => " ++ if ok then "ACCEPT" else "REJECT") env
    VPDA p prov ->
      case prov of
        Just (sourceName, g) ->
          let ok = case cykParse g inp of Just _ -> True; Nothing -> False
              verdict = if ok then "ACCEPT" else "REJECT"
          in emitLine ("[TEST] line " ++ show ln ++ ": " ++ lbl ++ " (PDA) on " ++ show inp
                       ++ " => " ++ verdict
                       ++ " (decided by CYK on source grammar " ++ sourceName ++ ")") env
        Nothing ->
          let res = runPDA lim p inp
              verdict = if pdaTimedOut res then "TIMEOUT" else if pdaAccepted res then "ACCEPT" else "REJECT"
          in emitLine ("[TEST] line " ++ show ln ++ ": " ++ lbl ++ " (PDA) on " ++ show inp
                       ++ " => " ++ verdict ++ " (configs=" ++ show (pdaConfigsUsed res)
                       ++ ", max_stack=" ++ show (pdaMaxStack res) ++ ")")
                       (if pdaTimedOut res then markTimeout env else env)
    VTM tm ->
      let res = runTM lim tm inp
          verdict = case tmrVerdict res of
                      TMAccept    -> "ACCEPT"
                      TMReject    -> "REJECT"
                      TMTimeout k -> "TIMEOUT(" ++ show k ++ ")"
      in emitLine ("[TEST] line " ++ show ln ++ ": " ++ lbl ++ " (TM) on " ++ show inp
                   ++ " => " ++ verdict ++ " (steps=" ++ show (tmrSteps res)
                   ++ ", cells=" ++ show (tmrCellsUsed res) ++ ")")
                   (recordTM res env)
    _ -> emitError ln ("[TEST ERROR] cannot run 'test' on " ++ describeVal v) env

stepDecl _ env0 (DAssert ln akind) =
  let env = markCheck env0
  in case akind of
  AEquiv e1 e2 ->
    case (evalExpr env e1, evalExpr env e2) of
      (VMealy m1, VMealy m2) ->
        case mealyEquivalent m1 m2 of
          Right () -> emitLine ("[ASSERT PASS] line " ++ show ln ++ ": equiv(" ++ exprLabel e1 ++ ", " ++ exprLabel e2 ++ ") => EQUIVALENT") env
          Left w   -> emitFail ln ("[ASSERT FAIL] equiv(" ++ exprLabel e1 ++ ", " ++ exprLabel e2 ++ ") => NOT EQUIVALENT (witness: " ++ show w ++ ")") env
      (v1, v2) ->
        case dfaEquivalent
               (valueAsDFAAt ln "determinize required by equiv" v1)
               (valueAsDFAAt ln "determinize required by equiv" v2) of
          Right () -> emitLine ("[ASSERT PASS] line " ++ show ln ++ ": equiv(" ++ exprLabel e1 ++ ", " ++ exprLabel e2 ++ ") => EQUIVALENT") env
          Left w   -> emitFail ln ("[ASSERT FAIL] equiv(" ++ exprLabel e1 ++ ", " ++ exprLabel e2 ++ ") => NOT EQUIVALENT (witness: " ++ show w ++ ")") env

  AEmpty e ->
    case evalExpr env e of
      VCFG g ->
        if cfgIsEmpty g
          then emitLine ("[ASSERT PASS] line " ++ show ln ++ ": empty(" ++ exprLabel e ++ ") => EMPTY (E_CFG)") env
          else emitFail ln ("[ASSERT FAIL] empty(" ++ exprLabel e ++ ") => NON-EMPTY (E_CFG)") env
      v ->
        case dfaIsEmpty (valueAsDFAAt ln "determinize required by empty" v) of
          Nothing -> emitLine ("[ASSERT PASS] line " ++ show ln ++ ": empty(" ++ exprLabel e ++ ") => EMPTY (E_DFA)") env
          Just w  -> emitFail ln ("[ASSERT FAIL] empty(" ++ exprLabel e ++ ") => NON-EMPTY (witness: " ++ show w ++ ")") env

  ANonEmpty e ->
    case evalExpr env e of
      VCFG g ->
        if not (cfgIsEmpty g)
          then emitLine ("[ASSERT PASS] line " ++ show ln ++ ": nonempty(" ++ exprLabel e ++ ") => NON-EMPTY (E_CFG)") env
          else emitFail ln ("[ASSERT FAIL] nonempty(" ++ exprLabel e ++ ") => EMPTY (E_CFG)") env
      v ->
        case dfaIsEmpty (valueAsDFAAt ln "determinize required by nonempty" v) of
          Just w  -> emitLine ("[ASSERT PASS] line " ++ show ln ++ ": nonempty(" ++ exprLabel e ++ ") => NON-EMPTY (witness: " ++ show w ++ ")") env
          Nothing -> emitFail ln ("[ASSERT FAIL] nonempty(" ++ exprLabel e ++ ") => EMPTY") env

  ASubset e1 e2 ->
    case dfaSubset
           (valueAsDFAAt ln "determinize required by subset" (evalExpr env e1))
           (valueAsDFAAt ln "determinize required by subset" (evalExpr env e2)) of
      Right () -> emitLine ("[ASSERT PASS] line " ++ show ln ++ ": subset(" ++ exprLabel e1 ++ ", " ++ exprLabel e2 ++ ") => TRUE") env
      Left w   -> emitFail ln ("[ASSERT FAIL] subset(" ++ exprLabel e1 ++ ", " ++ exprLabel e2 ++ ") => FALSE (counterexample: " ++ show w ++ ")") env

  AInfinite e ->
    if dfaIsInfinite (valueAsDFAAt ln "determinize required by infinite" (evalExpr env e))
      then emitLine ("[ASSERT PASS] line " ++ show ln ++ ": infinite(" ++ exprLabel e ++ ") => INFINITE") env
      else emitFail ln ("[ASSERT FAIL] infinite(" ++ exprLabel e ++ ") => FINITE") env

  AAccepts e inp mLim ->
    evalMembershipAssert ln True e inp mLim env

  ARejects e inp mLim ->
    evalMembershipAssert ln False e inp mLim env

stepDecl paths env (DDraw _ expr mCustom) = do
  let v        = evalExpr env expr
      lbl      = exprLabel expr
      baseName = sanitize (fromMaybe lbl mCustom)
      imgBase   = opImageDir paths </> baseName
      logPrefix = opLogDir paths </> baseName
  case v of
    VDFA d   -> drawDot lbl imgBase (dfaToDot lbl S.empty S.empty d) env
    VNFA n   -> drawDot lbl imgBase (nfaToDot lbl S.empty S.empty n) env
    VMealy m -> drawDot lbl imgBase (mealyToDot lbl S.empty S.empty m) env
    VPDA p _ -> drawDot lbl imgBase (pdaToDot lbl S.empty S.empty p) env
    VTM tm   -> drawDot lbl imgBase (tmToDot lbl S.empty S.empty tm) env
    VCFG g   -> do
      let txtPath = logPrefix ++ "_cfg.txt"
      writeFileStrict txtPath (formatCFG g ++ "\n--- CNF ---\n" ++ formatCFG (toCNF g))
      emitLine ("[DRAW] " ++ lbl ++ " (CFG) -> wrote grammar & CNF to " ++ txtPath) env
    _        -> emitLine ("[DRAW] skipped unsupported type for " ++ lbl) env

stepDecl paths env (DTrace ln expr inp mLogPath mLim) =
  case mLogPath of
    Just p | isAbsolute p || ".." `elem` splitDirectories p ->
      emitError ln ("[TRACE ERROR] trace path " ++ show p ++ " must stay within output directory") env
    _ -> do
      let v          = evalExpr env expr
          lbl        = exprLabel expr
          lim        = fromMaybe defaultStepLimit mLim
          defaultLog = sanitize lbl ++ "_trace.log"
          relPath    = fromMaybe defaultLog mLogPath
          relParts   = splitDirectories relPath
          logFile    = opLogDir paths </> relPath
          imgRel     = dropExtension relPath
          graphBase  = opImageDir paths </> (imgRel ++ "_trace")
          parseBase  = opImageDir paths </> (imgRel ++ "_parsetree")
      hasLogSymlink <- anySymlinkPrefix (opLogDir paths) relParts
      hasImgSymlink <- anySymlinkPrefix (opImageDir paths) relParts
      if hasLogSymlink || hasImgSymlink
        then emitError ln ("[TRACE ERROR] trace path " ++ show relPath ++ " traverses a symbolic link") env
        else do
          createDirectoryIfMissing True (takeDirectory logFile)
          createDirectoryIfMissing True (takeDirectory graphBase)
          case v of
            VDFA d -> do
              let tr = traceDFA lbl d inp
                  lt = formatTraceLog tr
              writeFileStrict logFile lt
              gRes <- exportGraph graphBase (dfaToDot (lbl ++ " [trace: " ++ inp ++ "]") (trVisitedNodes tr) (trVisitedEdges tr) d)
              finishTrace lbl inp (if trAccepted tr then "ACCEPT" else "REJECT") logFile gRes lt env
            VNFA n -> do
              let tr = traceNFA lbl n inp
                  lt = formatTraceLog tr
              writeFileStrict logFile lt
              gRes <- exportGraph graphBase (nfaToDot (lbl ++ " [trace: " ++ inp ++ "]") (trVisitedNodes tr) (trVisitedEdges tr) n)
              finishTrace lbl inp (if trAccepted tr then "ACCEPT" else "REJECT") logFile gRes lt env
            VMealy m -> do
              let tr = traceMealy lbl m inp
                  lt = formatTraceLog tr
              writeFileStrict logFile lt
              gRes <- exportGraph graphBase (mealyToDot (lbl ++ " [trace: " ++ inp ++ "]") (trVisitedNodes tr) (trVisitedEdges tr) m)
              finishTrace lbl inp ("OUT=" ++ show (fromMaybe "" (trOutput tr))) logFile gRes lt env
            VCFG g -> do
              let mTree = cykParse g inp
                  lt    = formatCFGTraceLog lbl g inp mTree
              writeFileStrict logFile lt
              gRes <- case mTree of
                Just pt -> exportGraph parseBase (parseTreeToDot (lbl ++ " parse(" ++ inp ++ ")") pt)
                Nothing -> return (Left "no parse tree (rejected)")
              finishTrace lbl inp (maybe "REJECT" (const "ACCEPT") mTree) logFile gRes lt env
            VPDA p _ -> do
              let res = runPDA lim p inp
                  lt  = formatPDATraceLog lbl p inp res
                  verd = if pdaTimedOut res then "TIMEOUT" else if pdaAccepted res then "ACCEPT" else "REJECT"
              writeFileStrict logFile lt
              gRes <- exportGraph graphBase (pdaToDot (lbl ++ " [trace: " ++ inp ++ "]") (pdaVisitedNodes res) (pdaVisitedEdges res) p)
              finishTrace lbl inp verd logFile gRes lt (if pdaTimedOut res then markTimeout env else env)
            VTM tm -> do
              let res  = runTM lim tm inp
                  lt   = formatTMTraceLog lbl tm inp res
                  verd = show (tmrVerdict res)
              writeFileStrict logFile lt
              gRes <- exportGraph graphBase (tmToDot (lbl ++ " [trace: " ++ inp ++ "]") (tmrVisitedNodes res) (tmrVisitedEdges res) tm)
              finishTrace lbl inp verd logFile gRes lt (recordTM res env)
            _ -> emitLine ("[TRACE] unsupported type for " ++ lbl) env

stepDecl _ env (DToRegex ln expr) = do
  let d   = minimize (valueAsDFAAt ln "determinize required by to_regex" (evalExpr env expr))
      reg = dfaToRegex d
  emitLine ("[REGEX] line " ++ show ln ++ ": to_regex(" ++ exprLabel expr ++ ") => " ++ reg) env

stepDecl paths env (DSolve _ name mLim) =
  case rtVars env M.! name of
    VPCP pcp -> do
      let lim = fromMaybe defaultPCPLimit mLim
          res = solvePCP lim pcp
          lt  = formatPCPLog pcp lim res
          lf  = opLogDir paths </> (sanitize name ++ "_pcp.log")
      writeFileStrict lf lt
      let summary = case res of
            PCPMatch sol -> "[SOLVE PCP] " ++ name ++ " => MATCH " ++ show (pcpIndices sol)
                         ++ " (" ++ pcpMatched sol ++ ") [saved " ++ lf ++ "]"
            PCPNoMatch ex -> "[SOLVE PCP] " ++ name ++ " => NO MATCH within depth " ++ show lim
                         ++ " (explored " ++ show ex ++ ") [saved " ++ lf ++ "]"
            PCPLimitReached ex -> "[SOLVE PCP] " ++ name ++ " => LIMIT REACHED before exhausting depth " ++ show lim
                         ++ " (explored " ++ show ex ++ " states) [saved " ++ lf ++ "]"
      putStrLn summary
      return (logLine (summary ++ "\n" ++ lt) env)
    VSAT sat -> do
      let res = solveSAT sat
          lt  = formatSATLog sat res
          lf  = opLogDir paths </> (sanitize name ++ "_sat.log")
      writeFileStrict lf lt
      let summary = case res of
            SATUnsat -> "[SOLVE SAT] " ++ name ++ " => UNSATISFIABLE [saved " ++ lf ++ "]"
            SATModel envM ->
              "[SOLVE SAT] " ++ name ++ " => SATISFIABLE " ++ show (M.toList envM)
              ++ " (verified=" ++ show (verifySAT sat envM) ++ ") [saved " ++ lf ++ "]"
      putStrLn summary
      return (logLine (summary ++ "\n" ++ lt) env)
    _ -> emitLine ("[SOLVE] unsupported target " ++ name) env

stepDecl paths env (DReduce _ name _ mCustom) =
  case rtVars env M.! name of
    VSAT sat -> do
      let red      = reduceSATToClique sat
          baseName = sanitize (fromMaybe (name ++ "_clique") mCustom)
          imgBase  = opImageDir paths </> baseName
          lf       = opLogDir paths </> (baseName ++ ".log")
          lt       = formatCliqueLog red
      writeFileStrict lf lt
      gRes <- if length (crNodes red) > 60 || length (crEdges red) > 400
                then do
                  let dotFile = imgBase ++ ".dot"
                  writeFileStrict dotFile (cliqueToDot red)
                  return (Left ("wrote " ++ dotFile ++ " (skipped PNG rendering for large dense graph)"))
                else exportGraph imgBase (cliqueToDot red)
      let gInfo = case gRes of Right p -> p; Left s -> s
          msg   = "[REDUCE 3SAT->CLIQUE] " ++ name ++ " -> k=" ++ show (crK red)
                  ++ ", |V|=" ++ show (length (crNodes red))
                  ++ ", |E|=" ++ show (length (crEdges red))
                  ++ ", clique=" ++ show (crClique red)
                  ++ " (" ++ gInfo ++ ", " ++ lf ++ ")"
      putStrLn msg
      return (logLine (msg ++ "\n" ++ lt) env)
    _ -> emitLine ("[REDUCE] unsupported source " ++ name) env

stepDecl paths env (DProfile _ expr inputs mLim) = do
  let v    = evalExpr env expr
      lbl  = exprLabel expr
      lim  = fromMaybe defaultStepLimit mLim
      -- A lazy timeout flag would retain each full trace until the final tally.
      sample timedOut row = timedOut `seq` (timedOut, row)
      (kind, samples) = case v of
        VTM tm ->
          ( "TM"
          , [ let r = runTMProfile lim tm s
                  vd = case tmrVerdict r of TMAccept -> "ACCEPT"; TMReject -> "REJECT"; TMTimeout _ -> "TIMEOUT"
              in sample (tmTimedOut r) (s, length s, vd, tmrSteps r, tmrCellsUsed r)
            | s <- inputs ]
          )
        VPDA p _ ->
          ( "PDA"
          , [ let r = runPDA lim p s
                  vd = if pdaTimedOut r then "TIMEOUT" else if pdaAccepted r then "ACCEPT" else "REJECT"
              in sample (pdaTimedOut r) (s, length s, vd, pdaConfigsUsed r, pdaMaxStack r)
            | s <- inputs ]
          )
        VDFA d ->
          ( "DFA"
          , [ (False, (s, length s, if dfaAccepts d s then "ACCEPT" else "REJECT", length s, 1))
            | s <- inputs ]
          )
        VNFA n ->
          ( "NFA"
          , [ (False, (s, length s, if nfaAccepts n s then "ACCEPT" else "REJECT", length s, nfaStateCount n))
            | s <- inputs ]
          )
        _ -> ("OTHER", [])
      lt = formatProfileLog lbl kind (map snd samples)
      timeouts = length (filter fst samples)
      lf = opLogDir paths </> (sanitize lbl ++ "_profile.log")
  writeFileStrict lf lt
  putStrLn $ "[PROFILE] " ++ lbl ++ " (" ++ kind ++ ") saved to " ++ lf
  putStr lt
  return (logLine lt env { rtTimeoutCount = rtTimeoutCount env + timeouts })

emitLine :: String -> RTEnv -> IO RTEnv
emitLine msg env = putStrLn msg >> return (logLine msg env)

emitStatus :: EvalStatus -> Line -> String -> RTEnv -> IO RTEnv
emitStatus status pos msg env =
  emitLine (formatAt pos msg) (env { rtStatus = max status (rtStatus env) })

emitFail, emitError, emitInconclusive :: Line -> String -> RTEnv -> IO RTEnv
emitFail = emitStatus CheckFailed
emitError = emitStatus ExecutionError
emitInconclusive pos msg = emitStatus AssertionTimeout pos msg . markTimeout

drawDot :: String -> FilePath -> String -> RTEnv -> IO RTEnv
drawDot lbl basePath dotSrc env = do
  res <- exportGraph basePath dotSrc
  let msg = case res of
              Right png -> "[DRAW] " ++ lbl ++ " -> " ++ basePath ++ ".dot, " ++ png
              Left note -> "[DRAW] " ++ lbl ++ " -> " ++ note
  emitLine msg env

finishTrace :: String -> String -> String -> FilePath -> Either String FilePath -> String -> RTEnv -> IO RTEnv
finishTrace lbl inp outcome logFile gRes logText env = do
  let gInfo = case gRes of
                Right png -> " + graph " ++ png
                Left note -> " (" ++ note ++ ")"
      summary = "[TRACE] " ++ lbl ++ " on " ++ show inp ++ " => " ++ outcome
                ++ " (saved " ++ logFile ++ gInfo ++ ")"
  putStrLn summary
  return (logLine (summary ++ "\n" ++ logText) env)

anySymlinkPrefix :: FilePath -> [FilePath] -> IO Bool
anySymlinkPrefix _    []     = return False
anySymlinkPrefix base (p:ps) = do
  let cur = base </> p
  res <- try (pathIsSymbolicLink cur) :: IO (Either IOError Bool)
  case res of
    Left err
      | isDoesNotExistError err -> return False
      | otherwise               -> return True
    Right True  -> return True
    Right False -> anySymlinkPrefix cur ps

evalMembershipAssert :: Line -> Bool -> Expr -> String -> Maybe Int -> RTEnv -> IO RTEnv
evalMembershipAssert ln expectAccept expr inp mLim env = do
  let v    = evalExpr env expr
      lim  = fromMaybe defaultStepLimit mLim
      lbl  = exprLabel expr
      name = if expectAccept then "accepts" else "rejects"
      hdr  = name ++ "(" ++ lbl ++ ", " ++ show inp ++ ")"
      checkBool actual note =
        if actual == expectAccept
          then emitLine ("[ASSERT PASS] line " ++ show ln ++ ": " ++ hdr ++ " => " ++ (if actual then "ACCEPT" else "REJECT") ++ note) env
          else emitFail ln ("[ASSERT FAIL] " ++ hdr ++ " => " ++ (if actual then "ACCEPT" else "REJECT") ++ note) env
  case v of
    VDFA d -> checkBool (dfaAccepts d inp) ""
    VNFA n -> checkBool (nfaAccepts n inp) ""
    VCFG g -> checkBool (case cykParse g inp of Just _ -> True; Nothing -> False) ""
    VPDA p prov ->
      case prov of
        Just (sourceName, g) ->
          let ok = case cykParse g inp of Just _ -> True; Nothing -> False
          in checkBool ok (" (decided by CYK on source grammar " ++ sourceName ++ ")")
        Nothing ->
          let res = runPDA lim p inp
          in if pdaTimedOut res
               then emitInconclusive ln ("[ASSERT INCONCLUSIVE] " ++ hdr ++ " => TIMEOUT(" ++ show lim ++ ")") env
               else checkBool (pdaAccepted res) ""
    VTM tm ->
      let res = runTM lim tm inp
      in case tmrVerdict res of
           TMAccept    -> checkBool True ""
           TMReject    -> checkBool False ""
           TMTimeout k -> emitInconclusive ln ("[ASSERT INCONCLUSIVE] " ++ hdr ++ " => TIMEOUT(" ++ show k ++ ")") env
    _ -> emitFail ln ("[ASSERT FAIL] cannot run '" ++ name ++ "' on " ++ describeVal v) env
