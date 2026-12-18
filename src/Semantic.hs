module Semantic
  ( DiagLevel(..)
  , Diagnostic(..)
  , SemEnv
  , emptySemEnv
  , emptyReplSemEnv
  , formatDiagnostic
  , hasErrors
  , checkProgram
  , checkProgramFrom
  ) where

import AST
import Regex (regexLiterals)
import Data.List (intercalate, nub)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data DiagLevel = DError | DWarning
  deriving (Eq, Show)

data Diagnostic = Diagnostic
  { diagLine  :: Line
  , diagLevel :: DiagLevel
  , diagMsg   :: String
  } deriving (Eq, Show)

formatDiagnostic :: Diagnostic -> String
formatDiagnostic d =
  let tag = case diagLevel d of
              DError   -> "[ERROR]"
              DWarning -> "[WARN] "
  in formatAt (diagLine d) (tag ++ " " ++ diagMsg d)

hasErrors :: [Diagnostic] -> Bool
hasErrors = any (\d -> diagLevel d == DError)

data StaticType
  = TDFA_T   String
  | TNFA_T   String
  | TMealy_T String String
  | TCFG_T   String
  | TPDA_T   String
  | TTM_T    String
  | TPCP_T
  | TSAT_T
  deriving (Eq, Show)

data SemEnv = SemEnv
  { seAlphas    :: M.Map String (S.Set Char)
  , seVars      :: M.Map String StaticType
  , sePoisoned  :: S.Set String
  , seDiags     :: [Diagnostic]
  , seAllowRedef :: Bool
  }

emptyEnv :: SemEnv
emptyEnv = SemEnv M.empty M.empty S.empty [] False

addDiag :: Line -> DiagLevel -> String -> SemEnv -> SemEnv
addDiag ln lvl msg env = env { seDiags = seDiags env ++ [Diagnostic ln lvl msg] }

defaultAlphaKey :: String
defaultAlphaKey = "<default>"

typeLabel :: StaticType -> String
typeLabel (TDFA_T a)     = "dfa<" ++ a ++ ">"
typeLabel (TNFA_T a)     = "nfa<" ++ a ++ ">"
typeLabel (TMealy_T i o) = "mealy<" ++ i ++ " -> " ++ o ++ ">"
typeLabel (TCFG_T a)     = "cfg<" ++ a ++ ">"
typeLabel (TPDA_T a)     = "pda<" ++ a ++ ">"
typeLabel (TTM_T a)      = "tm<" ++ a ++ ">"
typeLabel TPCP_T         = "pcp"
typeLabel TSAT_T         = "sat"

inputAlphaOf :: StaticType -> Maybe String
inputAlphaOf (TDFA_T a)     = Just a
inputAlphaOf (TNFA_T a)     = Just a
inputAlphaOf (TMealy_T a _) = Just a
inputAlphaOf (TCFG_T a)     = Just a
inputAlphaOf (TPDA_T a)     = Just a
inputAlphaOf (TTM_T a)      = Just a
inputAlphaOf TPCP_T         = Nothing
inputAlphaOf TSAT_T         = Nothing

emptySemEnv :: SemEnv
emptySemEnv = emptyEnv

emptyReplSemEnv :: SemEnv
emptyReplSemEnv = emptyEnv { seAllowRedef = True }

checkProgram :: Program -> [Diagnostic]
checkProgram decls = snd (checkProgramFrom emptySemEnv decls)

checkProgramFrom :: SemEnv -> Program -> (SemEnv, [Diagnostic])
checkProgramFrom env decls =
  let res = L.foldl' checkDecl (env { seDiags = [] }) decls
  in (res { seDiags = [] }, seDiags res)

checkDecl :: SemEnv -> Decl -> SemEnv
checkDecl env (DImport _ _) = env
checkDecl env (DAlphabet ln mName syms) =
  let key    = maybe defaultAlphaKey id mName
      symSet = S.fromList syms
      env1   = if length (nub syms) /= length syms
                 then addDiag ln DWarning ("Duplicate symbols in alphabet '" ++ key ++ "'") env
                 else env
      env2   = case M.lookup key (seAlphas env1) of
                 Just prev | seAllowRedef env1 && prev == symSet -> env1
                 Just _    -> addDiag ln DError ("Redefinition of alphabet '" ++ key ++ "'") env1
                 Nothing   -> env1
  in env2 { seAlphas = M.insert key symSet (seAlphas env2) }

checkDecl env (DMachine ln kind mname mInAlpha mOutAlpha states) =
  let inKey  = maybe defaultAlphaKey id mInAlpha
      outKey = maybe inKey id mOutAlpha
      env0 = if not (seAllowRedef env) && M.member mname (seVars env)
               then addDiag ln DError ("Redefinition of machine '" ++ mname ++ "'") env
               else env
      (mInSet, env1) = case M.lookup inKey (seAlphas env0) of
        Just aSet ->
          let eBlank = if kind == KTM && S.member '_' aSet
                         then addDiag ln DError ("Turing Machine input alphabet '" ++ inKey ++ "' must not contain the blank symbol '_'") env0
                         else env0
          in (Just aSet, eBlank)
        Nothing   -> (Nothing, addDiag ln DError ("Undefined input alphabet '" ++ inKey ++ "' for machine '" ++ mname ++ "'") env0)

      (mOutSet, env1b) = case kind of
        KMealy -> case M.lookup outKey (seAlphas env1) of
          Just oSet -> (Just oSet, env1)
          Nothing   -> (Nothing, addDiag ln DError ("Undefined output alphabet '" ++ outKey ++ "' for Mealy machine '" ++ mname ++ "'") env1)
        _ -> (Nothing, env1)

      (declaredSet, env2) = L.foldl' checkStateName (S.empty, env1b) states
      checkStateName (seen, e) st =
        let eDup = if S.member (sdName st) seen
                     then addDiag (sdLine st) DError ("Duplicate state '" ++ sdName st ++ "' in machine '" ++ mname ++ "'") e
                     else e
            eAcc = if kind == KMealy && sdAccept st
                     then addDiag (sdLine st) DWarning ("Mealy machine '" ++ mname ++ "' is a transducer; 'accept' on state '" ++ sdName st ++ "' is ignored") eDup
                     else eDup
            eRej = if kind /= KTM && sdReject st
                     then addDiag (sdLine st) DWarning ("'reject' state flag is specific to Turing Machines ('tm')") eAcc
                     else eAcc
            eBoth = if sdAccept st && sdReject st
                      then addDiag (sdLine st) DError ("State '" ++ sdName st ++ "' in machine '" ++ mname ++ "' cannot be both accept and reject") eRej
                      else eRej
        in (S.insert (sdName st) seen, eBoth)

      starts = filter sdStart states
      env3 = case starts of
        []      -> addDiag ln DError ("Machine '" ++ mname ++ "' has no start state") env2
        [_]     -> env2
        (_:_:_) -> addDiag ln DError ("Machine '" ++ mname ++ "' has multiple start states") env2

      (seenDetPairs, env4) =
        L.foldl' (checkStateTrans kind mname inKey outKey mInSet mOutSet declaredSet) (S.empty, env3) states

      env5 = case (kind, mInSet) of
        (KDFA, Just aSet) ->
          let missing = [ (sdName st, c)
                        | st <- states, c <- S.toList aSet
                        , S.notMember (sdName st, c) seenDetPairs
                        ]
          in case missing of
               [] -> env4
               _  -> addDiag ln DWarning
                       ("Incomplete DFA '" ++ mname ++ "': " ++ show (length missing)
                        ++ " missing transitions will go to an implicit DEAD state: "
                        ++ summarizeMissing missing) env4
        (KMealy, Just aSet) ->
          let missing = [ (sdName st, c)
                        | st <- states, c <- S.toList aSet
                        , S.notMember (sdName st, c) seenDetPairs
                        ]
          in L.foldl' (\e (sn, c) ->
               addDiag ln DWarning
                 ("Incomplete Mealy '" ++ mname ++ "': state '" ++ sn
                  ++ "' has no transition on '" ++ [c] ++ "'") e)
             env4 missing
        _ -> env4

      env6 = case starts of
        (s0 : _) ->
          let adj     = M.fromListWith (++) [ (sdName st, concatMap tdTargets (sdTrans st)) | st <- states ]
              reach   = bfsNames [sdName s0] (S.singleton (sdName s0)) adj
              unreach = filter (\st -> S.notMember (sdName st) reach && not (sdReject st)) states
          in L.foldl' (\e st ->
               addDiag (sdLine st) DWarning
                 ("Unreachable state '" ++ sdName st ++ "' in machine '" ++ mname ++ "'") e)
             env5 unreach
        [] -> env5

      staticTy = case kind of
        KDFA   -> TDFA_T inKey
        KNFA   -> TNFA_T inKey
        KMealy -> TMealy_T inKey outKey
        KPDA   -> TPDA_T inKey
        KTM    -> TTM_T inKey

  in env6 { seVars = M.insert mname staticTy (seVars env6) }

checkDecl env (DCFG ln gname mAlpha rules) =
  let env0 = if not (seAllowRedef env) && M.member gname (seVars env)
               then addDiag ln DError ("Redefinition of '" ++ gname ++ "'") env
               else env
      (mAlphaSet, env1) = case M.lookup aKey (seAlphas env0) of
        Just aSet -> (Just aSet, env0)
        Nothing   -> (Nothing, addDiag ln DError ("Undefined alphabet '" ++ aKey ++ "' for CFG '" ++ gname ++ "'") env0)
      lhsSet = S.fromList (map crLhs rules)
      env2 = L.foldl' (checkRule lhsSet mAlphaSet) env1 rules
  in env2 { seVars = M.insert gname (TCFG_T aKey) (seVars env2) }
  where
    aKey = maybe defaultAlphaKey id mAlpha
    checkRule lhsSet mAlphaSet e rule =
      L.foldl' (\eAcc sym ->
        if S.member sym lhsSet
          then eAcc
          else case sym of
            [c] -> case mAlphaSet of
                     Just aSet | S.member c aSet -> eAcc
                     _ -> addDiag (crLine rule) DError
                            ("Symbol '" ++ sym ++ "' in CFG '" ++ gname
                             ++ "' is neither a declared nonterminal nor in alphabet '" ++ aKey ++ "'") eAcc
            _   -> addDiag (crLine rule) DError
                     ("Undefined nonterminal '" ++ sym ++ "' in CFG '" ++ gname ++ "'") eAcc)
        e (concat (crAlts rule))

checkDecl env (DPCP ln name _) =
  let env0 = if not (seAllowRedef env) && M.member name (seVars env)
               then addDiag ln DError ("Redefinition of '" ++ name ++ "'") env
               else env
  in env0 { seVars = M.insert name TPCP_T (seVars env0) }

checkDecl env (DSAT ln name _) =
  let env0 = if not (seAllowRedef env) && M.member name (seVars env)
               then addDiag ln DError ("Redefinition of '" ++ name ++ "'") env
               else env
  in env0 { seVars = M.insert name TSAT_T (seVars env0) }

checkDecl env (DLet _ vname expr) =
  let (mTy, env1) = checkExpr env expr
  in case mTy of
       Just ty -> env1 { seVars = M.insert vname ty (seVars env1)
                       , sePoisoned = S.delete vname (sePoisoned env1)
                       }
       Nothing -> env1 { seVars = M.delete vname (seVars env1)
                       , sePoisoned = S.insert vname (sePoisoned env1)
                       }

checkDecl env (DTest ln expr inp mExp _) =
  let (mTy, env1) = checkExpr env expr
      env2        = checkInputChars ln mTy inp env1
  in case (mTy, mExp) of
       (Just TPCP_T, _) ->
         addDiag ln DError "Type error: 'test' is not supported on PCP instances (use 'solve')" env2
       (Just TSAT_T, _) ->
         addDiag ln DError "Type error: 'test' is not supported on SAT formulas (use 'solve' or 'reduce')" env2
       (Just (TMealy_T _ outKey), Just expStr) ->
         checkOutputChars ln outKey expStr env2
       (Just _, Just _) ->
         addDiag ln DError "Expected output '-> \"...\"' in 'test' is only valid for Mealy machines" env2
       _ -> env2

checkDecl env (DRun ln expr inp _) =
  let (mTy, env1) = checkExpr env expr
  in case mTy of
       Just TPCP_T -> addDiag ln DError "Type error: 'run' is not supported on PCP instances (use 'solve')" env1
       Just TSAT_T -> addDiag ln DError "Type error: 'run' is not supported on SAT formulas (use 'solve' or 'reduce')" env1
       _           -> checkInputChars ln mTy inp env1

checkDecl env (DAssert ln akind) = case akind of
  AEquiv e1 e2 ->
    let (mTy1, env1) = checkExpr env e1
        (mTy2, env2) = checkExpr env1 e2
    in case (mTy1, mTy2) of
         (Just t1, Just t2) -> checkEquivTypes ln t1 t2 env2
         _                  -> env2
  AEmpty e ->
    let (mTy, env1) = checkExpr env e
    in checkEmptyType ln "empty()" mTy env1
  ANonEmpty e ->
    let (mTy, env1) = checkExpr env e
    in checkEmptyType ln "nonempty()" mTy env1
  ASubset e1 e2 ->
    let (mTy1, env1) = checkExpr env e1
        (mTy2, env2) = checkExpr env1 e2
    in case (mTy1, mTy2) of
         (Just t1, Just t2) -> checkSubsetTypes ln t1 t2 env2
         _                  -> env2
  AInfinite e ->
    let (mTy, env1) = checkExpr env e
    in case mTy of
         Just (TDFA_T _) -> env1
         Just (TNFA_T _) -> env1
         Just (TTM_T _)  ->
           addDiag ln DError
             "Undecidable operation (Sipser Rice's Theorem, Ch. 5): INFINITE_TM is undecidable for Turing Machines" env1
         Just ty ->
           addDiag ln DError
             ("Type error: infinite() currently supports DFA/NFA, got " ++ typeLabel ty) env1
         Nothing -> env1
  AAccepts e inp _ -> checkMembershipAssert ln "accepts()" e inp env
  ARejects e inp _ -> checkMembershipAssert ln "rejects()" e inp env

checkDecl env (DDraw _ expr _) =
  snd (checkExpr env expr)

checkDecl env (DTrace ln expr inp _ _) =
  let (mTy, env1) = checkExpr env expr
  in case mTy of
       Just TPCP_T -> addDiag ln DError "Type error: 'trace' is not supported on PCP instances (use 'solve')" env1
       Just TSAT_T -> addDiag ln DError "Type error: 'trace' is not supported on SAT formulas (use 'solve' or 'reduce')" env1
       _           -> checkInputChars ln mTy inp env1

checkDecl env (DToRegex ln expr) =
  let (mTy, env1) = checkExpr env expr
  in case mTy of
       Just (TDFA_T _) -> env1
       Just (TNFA_T _) -> env1
       Just ty ->
         addDiag ln DError
           ("Type error (Sipser Lemma 1.60): to_regex requires a regular DFA/NFA, got " ++ typeLabel ty) env1
       Nothing -> env1

checkDecl env (DSolve ln name _) =
  case M.lookup name (seVars env) of
    Just TPCP_T -> env
    Just TSAT_T -> env
    Just ty     -> addDiag ln DError ("Type error: solve requires a PCP or SAT instance, got " ++ typeLabel ty) env
    Nothing
      | S.member name (sePoisoned env) -> env
      | otherwise -> addDiag ln DError ("Undefined PCP/SAT instance '" ++ name ++ "'") env

checkDecl env (DReduce ln name target _) =
  let env1 = case M.lookup name (seVars env) of
        Just TSAT_T -> env
        Just ty     -> addDiag ln DError ("Type error: reduce requires a SAT formula, got " ++ typeLabel ty) env
        Nothing
          | S.member name (sePoisoned env) -> env
          | otherwise -> addDiag ln DError ("Undefined SAT formula '" ++ name ++ "'") env
  in if target == "clique"
       then env1
       else addDiag ln DError ("Unsupported reduction target '" ++ target ++ "' (supported: clique)") env1

checkDecl env (DProfile ln expr inputs _) =
  let (mTy, env1) = checkExpr env expr
      envChecked = case mTy of
        Just (TDFA_T _) -> env1
        Just (TNFA_T _) -> env1
        Just (TTM_T _)  -> env1
        Just (TPDA_T _) -> env1
        Just ty ->
          addDiag ln DError
            ("Type error: 'profile' supports only DFA, NFA, TM, or PDA, got " ++ typeLabel ty) env1
        Nothing -> env1
  in L.foldl' (\e s -> checkInputChars ln mTy s e) envChecked inputs

isRegular, isContextFree, isRecognizer :: StaticType -> Bool
isRegular TDFA_T{} = True
isRegular TNFA_T{} = True
isRegular _ = False

isContextFree TCFG_T{} = True
isContextFree TPDA_T{} = True
isContextFree _ = False

isRecognizer TTM_T{} = True
isRecognizer t = isRegular t || isContextFree t

checkEquivTypes :: Line -> StaticType -> StaticType -> SemEnv -> SemEnv
checkEquivTypes ln t1 t2 env = case (t1, t2) of
  (TDFA_T a1, TDFA_T a2) -> checkSameAlpha a1 a2
  (TDFA_T a1, TNFA_T a2) -> checkSameAlpha a1 a2
  (TNFA_T a1, TDFA_T a2) -> checkSameAlpha a1 a2
  (TNFA_T a1, TNFA_T a2) -> checkSameAlpha a1 a2
  (TMealy_T i1 o1, TMealy_T i2 o2)
    | i1 /= i2 || o1 /= o2 ->
        addDiag ln DError ("Mealy alphabet mismatch in equiv(): (" ++ i1 ++ "->" ++ o1 ++ ") vs (" ++ i2 ++ "->" ++ o2 ++ ")") env
    | otherwise -> env
  (TTM_T _, _) | isRecognizer t2 -> undecTM
  (_, TTM_T _) | isRecognizer t1 -> undecTM
  _ | isRecognizer t1 && isRecognizer t2 -> undecCFG
  _ -> addDiag ln DError ("Type mismatch in equiv(): cannot compare " ++ typeLabel t1 ++ " with " ++ typeLabel t2) env
  where
    checkSameAlpha a1 a2
      | a1 /= a2  = addDiag ln DError ("Alphabet mismatch in equiv(): '" ++ a1 ++ "' vs '" ++ a2 ++ "'") env
      | otherwise = env
    undecCFG = addDiag ln DError
      "Undecidable operation: CFG/PDA equivalence is undecidable in general, even against a regular language (CFG universality)" env
    undecTM = addDiag ln DError
      "Undecidable operation (Sipser Theorem 5.4 / Rice's Theorem): EQ_TM is undecidable for Turing Machines" env

checkEmptyType :: Line -> String -> Maybe StaticType -> SemEnv -> SemEnv
checkEmptyType _ _ Nothing env = env
checkEmptyType ln op (Just ty) env = case ty of
  TDFA_T _ -> env
  TNFA_T _ -> env
  TCFG_T _ -> env
  TPDA_T _ ->
    addDiag ln DError ("Type error: " ++ op ++ " runs directly on DFA, NFA, or CFG (not raw PDA)") env
  TTM_T _ ->
    addDiag ln DError
      ("Undecidable operation (Sipser Theorem 5.2): E_TM is undecidable; cannot check " ++ op ++ " on Turing Machine") env
  _ ->
    addDiag ln DError ("Type error: " ++ op ++ " requires DFA, NFA, or CFG, got " ++ typeLabel ty) env

checkSubsetTypes :: Line -> StaticType -> StaticType -> SemEnv -> SemEnv
checkSubsetTypes ln t1 t2 env = case (t1, t2) of
  (TDFA_T a1, TDFA_T a2) -> sameA a1 a2
  (TDFA_T a1, TNFA_T a2) -> sameA a1 a2
  (TNFA_T a1, TDFA_T a2) -> sameA a1 a2
  (TNFA_T a1, TNFA_T a2) -> sameA a1 a2
  _ | isContextFree t1 && isRegular t2 ->
        addDiag ln DError
          "Not implemented: subset(CFG/PDA, DFA/NFA) is decidable. Intersect the context-free language with the complement of the regular language and check emptiness." env
    | isRecognizer t1 && isRecognizer t2 ->
        addDiag ln DError
          ("Undecidable operation: subset(" ++ typeLabel t1 ++ ", " ++ typeLabel t2 ++ ") is undecidable in general") env
  _ -> addDiag ln DError ("Type error: subset() requires regular automata, got " ++ typeLabel t1 ++ " and " ++ typeLabel t2) env
  where
    sameA a1 a2
      | a1 /= a2  = addDiag ln DError ("Alphabet mismatch in subset(): '" ++ a1 ++ "' vs '" ++ a2 ++ "'") env
      | otherwise = env

checkInputChars :: Line -> Maybe StaticType -> String -> SemEnv -> SemEnv
checkInputChars _ Nothing _ env = env
checkInputChars ln (Just ty) inp env =
  case inputAlphaOf ty of
    Nothing -> env
    Just aKey ->
      case M.lookup aKey (seAlphas env) of
        Nothing -> env
        Just aSet ->
          let bad = nub (filter (`S.notMember` aSet) inp)
          in L.foldl' (\e c ->
               addDiag ln DError
                 ("Input character '" ++ [c] ++ "' is not in alphabet '" ++ aKey ++ "'") e)
             env bad

checkOutputChars :: Line -> String -> String -> SemEnv -> SemEnv
checkOutputChars ln outKey outStr env =
  case M.lookup outKey (seAlphas env) of
    Nothing -> env
    Just oSet ->
      let bad = nub (filter (`S.notMember` oSet) outStr)
      in L.foldl' (\e c ->
           addDiag ln DError
             ("Expected output character '" ++ [c] ++ "' is not in output alphabet '" ++ outKey ++ "'") e)
         env bad

checkStateTrans
  :: AutoKind -> String -> String -> String
  -> Maybe (S.Set Char) -> Maybe (S.Set Char) -> S.Set String
  -> (S.Set (String, Char), SemEnv) -> StateDecl -> (S.Set (String, Char), SemEnv)
checkStateTrans kind mname inKey outKey mInSet mOutSet declaredSet acc st =
  L.foldl' checkOne acc (sdTrans st)
  where
    sname = sdName st
    isDet = kind == KDFA || kind == KMealy
    kindLabel = case kind of
                  KDFA   -> "DFA"
                  KNFA   -> "NFA"
                  KMealy -> "Mealy"
                  KPDA   -> "PDA"
                  KTM    -> "TM"

    checkOne (seen, e0) td =
      let tl = tdLine td
          eOut0 = case (kind, tdOut td) of
            (KMealy, Nothing) ->
              addDiag tl DError
                ("Mealy transition in '" ++ mname ++ "' at state '" ++ sname
                 ++ "' must specify an output (syntax: in/out->target)") e0
            (KMealy, Just outStr) ->
              case mOutSet of
                Just oSet ->
                  let badOut = nub (filter (`S.notMember` oSet) outStr)
                  in L.foldl' (\e c ->
                       addDiag tl DError
                         ("Output symbol '" ++ [c] ++ "' is not in output alphabet '" ++ outKey
                          ++ "' (Mealy '" ++ mname ++ "', state '" ++ sname ++ "')") e)
                     e0 badOut
                Nothing -> e0
            (KDFA, Just _) ->
              addDiag tl DError ("Output '/...' is not allowed in DFA '" ++ mname ++ "'") e0
            (KNFA, Just _) ->
              addDiag tl DError ("Output '/...' is not allowed in NFA '" ++ mname ++ "'") e0
            _ -> e0

          (seen1, e1) = case tdSym td of
            Nothing ->
              if isDet
                then (seen, addDiag tl DError
                       ("Epsilon transition not allowed in " ++ kindLabel ++ " '" ++ mname
                        ++ "' at state '" ++ sname ++ "'") eOut0)
                else (seen, eOut0)
            Just c ->
              let eAlpha = case (kind, mInSet) of
                    (KTM, _) -> eOut0
                    (_, Just aSet) | S.notMember c aSet ->
                      addDiag tl DError
                        ("Symbol '" ++ [c] ++ "' is not in alphabet '" ++ inKey
                         ++ "' (" ++ kindLabel ++ " '" ++ mname ++ "', state '" ++ sname ++ "')") eOut0
                    _ -> eOut0
              in if isDet
                   then
                     let eMulti = if length (tdTargets td) > 1
                                    then addDiag tl DError
                                      ("Nondeterminism in " ++ kindLabel ++ " '" ++ mname ++ "': state '" ++ sname
                                       ++ "' has multiple targets for symbol '" ++ [c] ++ "'") eAlpha
                                    else eAlpha
                     in if S.member (sname, c) seen
                          then (seen, addDiag tl DError
                                 ("Nondeterminism in " ++ kindLabel ++ " '" ++ mname ++ "': duplicate transition for state '"
                                  ++ sname ++ "' on symbol '" ++ [c] ++ "'") eMulti)
                          else (S.insert (sname, c) seen, eMulti)
                   else (seen, eAlpha)

          e2 = L.foldl' (\e tgt ->
                 if S.notMember tgt declaredSet
                   then addDiag tl DError
                     ("Undefined target state '" ++ tgt ++ "' in machine '" ++ mname ++ "'") e
                   else e)
               e1 (tdTargets td)
      in (seen1, e2)

summarizeMissing :: [(String, Char)] -> String
summarizeMissing missing =
  let grouped = groupByState missing
      shown = take 5 grouped
      hidden = length grouped - length shown
      renderState (sn, cs) = sn ++ " on " ++ intercalate "," (map (:[]) cs)
      more = if hidden > 0 then "; ... and " ++ show hidden ++ " more" else ""
  in intercalate "; " (map renderState shown) ++ more
  where
    groupByState [] = []
    groupByState xs@((sn, _) : _) =
      let (here, rest) = span ((== sn) . fst) xs
      in (sn, map snd here) : groupByState rest

bfsNames :: [String] -> S.Set String -> M.Map String [String] -> S.Set String
bfsNames [] vis _ = vis
bfsNames (q : qs) vis adj =
  let nxts = filter (`S.notMember` vis) (M.findWithDefault [] q adj)
      vis' = L.foldl' (flip S.insert) vis nxts
  in bfsNames (qs ++ nxts) vis' adj

checkExpr :: SemEnv -> Expr -> (Maybe StaticType, SemEnv)
checkExpr env (EVar ln name) =
  case M.lookup name (seVars env) of
    Just ty -> (Just ty, env)
    Nothing
      | S.member name (sePoisoned env) -> (Nothing, env)
      | otherwise -> (Nothing, addDiag ln DError ("Undefined identifier '" ++ name ++ "'") env)

checkExpr env (ERegex ln mAlpha pat) =
  let aKey = maybe defaultAlphaKey id mAlpha
  in case M.lookup aKey (seAlphas env) of
       Nothing ->
         (Nothing, addDiag ln DError ("Undefined alphabet '" ++ aKey ++ "' in regex") env)
       Just aSet ->
         case regexLiterals pat of
           Left err -> (Nothing, addDiag ln DError err env)
           Right lits ->
             let bad = filter (`S.notMember` aSet) lits
                 env1 = L.foldl' (\e c ->
                          addDiag ln DError
                            ("Regex literal '" ++ [c] ++ "' is not in alphabet '" ++ aKey ++ "'") e)
                        env bad
             in (Just (TNFA_T aKey), env1)

checkExpr env (EDeterminize ln e) =
  let (mTy, env1) = checkExpr env e
  in case mTy of
       Nothing -> (Nothing, env1)
       Just (TNFA_T a) -> (Just (TDFA_T a), env1)
       Just (TDFA_T a) ->
         (Just (TDFA_T a), addDiag ln DWarning "determinize() called on an already-deterministic DFA" env1)
       Just (TPDA_T _) ->
         (Nothing, addDiag ln DError
           "Theoretical impossibility (Sipser Ch. 2.4): Nondeterministic PDAs are strictly more powerful than DPDAs and cannot be determinized in general" env1)
       Just ty ->
         (Nothing, addDiag ln DError ("Type error: determinize() requires NFA, got " ++ typeLabel ty) env1)

checkExpr env (EMinimize ln e) =
  let (mTy, env1) = checkExpr env e
  in case mTy of
       Nothing -> (Nothing, env1)
       Just (TDFA_T a)     -> (Just (TDFA_T a), env1)
       Just (TMealy_T i o) -> (Just (TMealy_T i o), env1)
       Just (TNFA_T _)     ->
         (Nothing, addDiag ln DError "Type error: minimize() requires a DFA or Mealy machine, got NFA (apply determinize(...) first)" env1)
       Just (TTM_T _)      ->
         (Nothing, addDiag ln DError "Undecidable operation (Sipser Ch. 5 / Rice's Theorem): Minimizing a Turing Machine is undecidable" env1)
       Just ty ->
         (Nothing, addDiag ln DError ("Type error: minimize() not supported on " ++ typeLabel ty) env1)

checkExpr env (ECNF ln e) =
  let (mTy, env1) = checkExpr env e
  in case mTy of
       Nothing -> (Nothing, env1)
       Just (TCFG_T a) -> (Just (TCFG_T a), env1)
       Just ty ->
         (Nothing, addDiag ln DError ("Type error (Sipser Theorem 2.9): cnf() requires a CFG, got " ++ typeLabel ty) env1)

checkExpr env (EToPDA ln e) =
  let (mTy, env1) = checkExpr env e
  in case mTy of
       Nothing -> (Nothing, env1)
       Just (TCFG_T a) -> (Just (TPDA_T a), env1)
       Just ty ->
         (Nothing, addDiag ln DError ("Type error (Sipser Lemma 2.21): to_pda() requires a CFG, got " ++ typeLabel ty) env1)

checkExpr env (EComplement ln e) =
  let (mTy, env1) = checkExpr env e
  in case mTy of
       Nothing -> (Nothing, env1)
       Just (TDFA_T a) -> (Just (TDFA_T a), env1)
       Just (TNFA_T _) ->
         (Nothing, addDiag ln DError "Type error: complement '!' requires a DFA, got NFA (apply determinize(...) first)" env1)
       Just (TCFG_T _) ->
         (Nothing, addDiag ln DError "Closure error (Sipser Chapter 2): Context-Free Languages are NOT closed under complement '!'" env1)
       Just (TPDA_T _) ->
         (Nothing, addDiag ln DError "Closure error (Sipser Chapter 2): Context-Free Languages (PDA) are NOT closed under complement '!'" env1)
       Just ty ->
         (Nothing, addDiag ln DError ("Type error: complement '!' requires DFA, got " ++ typeLabel ty) env1)

checkExpr env (EStar ln e) =
  let (mTy, env1) = checkExpr env e
  in case mTy of
       Nothing -> (Nothing, env1)
       Just (TDFA_T a) -> (Just (TNFA_T a), env1)
       Just (TNFA_T a) -> (Just (TNFA_T a), env1)
       Just ty ->
         (Nothing, addDiag ln DError ("Type error: Kleene star '*' requires DFA/NFA, got " ++ typeLabel ty) env1)

checkExpr env (EConcat ln e1 e2) =
  let (mTy1, env1) = checkExpr env e1
      (mTy2, env2) = checkExpr env1 e2
  in case (mTy1, mTy2) of
       (Just t1, Just t2) -> case (t1, t2) of
         (TDFA_T a1, TDFA_T a2) -> sameReg a1 a2 env2
         (TDFA_T a1, TNFA_T a2) -> sameReg a1 a2 env2
         (TNFA_T a1, TDFA_T a2) -> sameReg a1 a2 env2
         (TNFA_T a1, TNFA_T a2) -> sameReg a1 a2 env2
         _ -> (Nothing, addDiag ln DError ("Type error: concatenation '.' requires DFA/NFA, got " ++ typeLabel t1 ++ " and " ++ typeLabel t2) env2)
       _ -> (Nothing, env2)
  where
    sameReg a1 a2 e
      | a1 /= a2  = (Nothing, addDiag ln DError ("Alphabet mismatch in '.': '" ++ a1 ++ "' vs '" ++ a2 ++ "'") e)
      | otherwise = (Just (TNFA_T a1), e)

checkExpr env (EIntersect ln e1 e2) = checkBinarySetOp ln "&" e1 e2 env
checkExpr env (EUnion ln e1 e2)     = checkBinarySetOp ln "|" e1 e2 env

checkExpr env (ECompose ln e1 e2) =
  let (mTy1, env1) = checkExpr env e1
      (mTy2, env2) = checkExpr env1 e2
  in case (mTy1, mTy2) of
       (Just (TMealy_T i1 o1), Just (TMealy_T i2 o2))
         | o1 /= i2 ->
             ( Nothing
             , addDiag ln DError
                 ("Alphabet type mismatch in composition '>>': left output '" ++ o1
                  ++ "' does not match right input '" ++ i2 ++ "'") env2
             )
         | otherwise -> (Just (TMealy_T i1 o2), env2)
       (Just t1, Just t2) ->
         ( Nothing
         , addDiag ln DError ("Type error: composition '>>' requires two Mealy machines, got " ++ typeLabel t1 ++ " and " ++ typeLabel t2) env2
         )
       _ -> (Nothing, env2)

checkBinarySetOp :: Line -> String -> Expr -> Expr -> SemEnv -> (Maybe StaticType, SemEnv)
checkBinarySetOp ln opName e1 e2 env =
  let (mTy1, env1) = checkExpr env e1
      (mTy2, env2) = checkExpr env1 e2
  in case (mTy1, mTy2) of
       (Just t1, Just t2) -> case (t1, t2) of
         (TDFA_T a1, TDFA_T a2) -> sameA a1 a2 env2
         (TDFA_T a1, TNFA_T a2) -> sameA a1 a2 env2
         (TNFA_T a1, TDFA_T a2) -> sameA a1 a2 env2
         (TNFA_T a1, TNFA_T a2) -> sameA a1 a2 env2
         _ | isContextFree t1 && isContextFree t2 && opName == "&" -> cflClosureErr env2
           | (isContextFree t1 && isRegular t2) || (isRegular t1 && isContextFree t2) ->
               (Nothing, addDiag ln DError ("Not implemented: '" ++ opName ++ "' between a context-free and a regular language is context-free") env2)
           | isContextFree t1 && isContextFree t2 ->
               (Nothing, addDiag ln DError "Not implemented: context-free languages are closed under union" env2)
         (TMealy_T _ _, _) -> mealyErr env2
         (_, TMealy_T _ _) -> mealyErr env2
         _ -> (Nothing, addDiag ln DError ("Type error: operator '" ++ opName ++ "' requires DFA/NFA, got " ++ typeLabel t1 ++ " and " ++ typeLabel t2) env2)
       _ -> (Nothing, env2)
  where
    sameA a1 a2 e
      | a1 /= a2  = (Nothing, addDiag ln DError ("Alphabet mismatch in '" ++ opName ++ "': '" ++ a1 ++ "' vs '" ++ a2 ++ "'") e)
      | otherwise = (Just (TDFA_T a1), e)
    cflClosureErr e =
      (Nothing, addDiag ln DError "Closure error (Sipser Chapter 2): Context-Free Languages are NOT closed under intersection '&'" e)
    mealyErr e =
      (Nothing, addDiag ln DError ("Type error: operator '" ++ opName ++ "' is for DFA/NFA sets, not Mealy machines (use '>>' for composition)") e)

checkMembershipAssert :: Line -> String -> Expr -> String -> SemEnv -> SemEnv
checkMembershipAssert ln opName expr inp env =
  let (mTy, env1) = checkExpr env expr
  in case mTy of
       Just (TDFA_T _) -> checkInputChars ln mTy inp env1
       Just (TNFA_T _) -> checkInputChars ln mTy inp env1
       Just (TCFG_T _) -> checkInputChars ln mTy inp env1
       Just (TPDA_T _) -> checkInputChars ln mTy inp env1
       Just (TTM_T _)  -> checkInputChars ln mTy inp env1
       Just ty ->
         addDiag ln DError
           ("Type error: " ++ opName ++ " requires DFA/NFA/CFG/PDA/TM, got " ++ typeLabel ty) env1
       Nothing -> env1
