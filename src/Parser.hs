module Parser
  ( parseProgram
  ) where

import AST
import Lexer
import Control.Monad (foldM)
import Data.Char (digitToInt, isDigit)

type ParseResult a = Either String (a, [Token])

skipNewlines :: [Token] -> [Token]
skipNewlines (Token _ TNewline : ts) = skipNewlines ts
skipNewlines ts                      = ts

syntaxError :: Line -> String -> Either String a
syntaxError pos msg = Left (formatAt pos ("Syntax error: " ++ msg))

peekLine :: [Token] -> Line
peekLine (Token l _ : _) = l
peekLine []              = SourcePos "<input>" 1 1 ""

expectTok :: Tok -> String -> [Token] -> ParseResult Token
expectTok expected desc (t@(Token _ k) : ts)
  | k == expected = Right (t, ts)
  | otherwise     = syntaxError (tokLine t) $ "expected " ++ desc ++ ", got " ++ show k
expectTok _ desc [] = Left $ "Syntax error: unexpected end of input, expected " ++ desc

wordText :: Tok -> Maybe String
wordText (TWord w) = Just w
wordText (TInt ds) = Just ds
wordText _         = Nothing

expectWord :: String -> [Token] -> ParseResult (Line, String)
expectWord _ (Token l k : ts)
  | Just w <- wordText k = Right ((l, w), ts)
expectWord desc (Token l k : _) =
  syntaxError l $ "expected " ++ desc ++ ", got " ++ show k
expectWord desc [] = Left $ "Syntax error: unexpected end of input, expected " ++ desc

expectString :: String -> [Token] -> ParseResult (Line, String)
expectString _ (Token l (TString s) : ts) = Right ((l, s), ts)
expectString desc (Token l k : _) =
  syntaxError l $ "expected " ++ desc ++ ", got " ++ show k
expectString desc [] = Left $ "Syntax error: unexpected end of input, expected " ++ desc

decimalToInt :: String -> Maybe Int
decimalToInt [] = Nothing
decimalToInt digits = foldM step 0 digits
  where
    step n c
      | not (isDigit c) || n > (maxBound - digit) `div` 10 = Nothing
      | otherwise = Just (n * 10 + digit)
      where digit = digitToInt c

expectInt :: String -> [Token] -> ParseResult (Line, Int)
expectInt desc (Token l (TInt digits) : ts) =
  case decimalToInt digits of
    Just n  -> Right ((l, n), ts)
    Nothing -> syntaxError l $ desc ++ " is outside the supported Int range (0 to " ++ show (maxBound :: Int) ++ ")"
expectInt _ (Token l (TWord [c]) : ts)
  | c >= '0' && c <= '9' = Right ((l, fromEnum c - fromEnum '0'), ts)
expectInt desc (Token l k : _) =
  syntaxError l $ "expected " ++ desc ++ ", got " ++ show k
expectInt desc [] = Left $ "Syntax error: unexpected end of input, expected " ++ desc

expectLineEnd :: [Token] -> Either String [Token]
expectLineEnd (Token _ TNewline : ts) = Right (skipNewlines ts)
expectLineEnd ts@(Token _ TEOF : _)   = Right ts
expectLineEnd []                      = Right []
expectLineEnd (Token l k : _) =
  syntaxError l $ "expected end of line, got " ++ show k

parseOptionalLimit :: [Token] -> ParseResult (Maybe Int)
parseOptionalLimit (Token _ TLimit : rest) = do
  ((_, n), rest') <- expectInt "integer step limit after 'limit'" rest
  Right (Just n, rest')
parseOptionalLimit ts = Right (Nothing, ts)

parseProgram :: [Token] -> Either String Program
parseProgram toks = go (skipNewlines toks) []
  where
    go [] acc = Right (reverse acc)
    go (Token _ TEOF : _) acc = Right (reverse acc)
    go ts acc = do
      (decl, rest) <- parseDecl ts
      go (skipNewlines rest) (decl : acc)

parseDecl :: [Token] -> ParseResult Decl
parseDecl (Token l (TWord "import") : ts) = parseImport l ts
parseDecl (Token l TAlphabet : ts) = parseAlphabet l ts
parseDecl (Token l TDFA      : ts) = parseMachine l KDFA ts
parseDecl (Token l TNFA      : ts) = parseMachine l KNFA ts
parseDecl (Token l TMealy    : ts) = parseMachine l KMealy ts
parseDecl (Token l TPDA      : ts) = parseMachine l KPDA ts
parseDecl (Token l TTM       : ts) = parseMachine l KTM ts
parseDecl (Token l TCFG      : ts) = parseCFG l ts
parseDecl (Token l TPCP      : ts) = parsePCP l ts
parseDecl (Token l TSAT      : ts) = parseSAT l ts
parseDecl (Token l TLet      : ts) = parseLet l ts
parseDecl (Token l TTest     : ts) = parseTest l ts
parseDecl (Token l TRun      : ts) = parseRun l ts
parseDecl (Token l TAssert   : ts) = parseAssert l ts
parseDecl (Token l TDraw     : ts) = parseDraw l ts
parseDecl (Token l TTrace    : ts) = parseTrace l ts
parseDecl (Token l TToRegex  : ts) = parseToRegex l ts
parseDecl (Token l TSolve    : ts) = parseSolve l ts
parseDecl (Token l TReduce   : ts) = parseReduce l ts
parseDecl (Token l TProfile  : ts) = parseProfile l ts
parseDecl (Token l k : _) =
  syntaxError l $ "unexpected token " ++ show k ++ " at start of statement"
parseDecl [] = Left "Syntax error: unexpected end of input"

parseImport :: Line -> [Token] -> ParseResult Decl
parseImport ln ts = do
  ((_, path), ts1) <- expectString "file path after 'import'" ts
  ts2 <- expectLineEnd ts1
  Right (DImport ln path, ts2)

parseAlphabet :: Line -> [Token] -> ParseResult Decl
parseAlphabet ln ts0 = case ts0 of
  (Token _ k : Token _ TEq : ts)
    | Just name <- wordText k -> do
        (syms, rest) <- parseAlphaSymbols ln ts
        rest' <- expectLineEnd rest
        Right (DAlphabet ln (Just name) syms, rest')
  _ -> do
    (syms, rest) <- parseAlphaSymbols ln ts0
    rest' <- expectLineEnd rest
    Right (DAlphabet ln Nothing syms, rest')

parseAlphaSymbols :: Line -> [Token] -> ParseResult [Char]
parseAlphaSymbols ln ts = do
  (syms, rest) <- go ts []
  if null syms
    then syntaxError ln "alphabet must declare at least one symbol"
    else Right (reverse syms, rest)
  where
    go toks acc = case toks of
      (Token _ (TChar c)   : rest) -> go rest (c : acc)
      (Token _ (TWord [c]) : rest) -> go rest (c : acc)
      (Token l (TWord w)   : _) ->
        syntaxError l $ "alphabet symbol '" ++ w ++ "' must be a single character"
      (Token l (TInt ds)   : _) ->
        syntaxError l $ "alphabet symbol '" ++ ds ++ "' must be a single character"
      (Token _ TComma : rest) -> go rest acc
      _ -> Right (acc, toks)

parseMachine :: Line -> AutoKind -> [Token] -> ParseResult Decl
parseMachine ln kind ts = do
  ((_, mname), ts1) <- expectWord "machine name" ts
  (mInAlpha, mOutAlpha, ts2) <- case ts1 of
    (Token _ TColon : rest) -> do
      ((_, inName), rest1) <- expectWord "alphabet name" rest
      case (kind, rest1) of
        (KMealy, Token _ TArrow : rest2) -> do
          ((_, outName), rest3) <- expectWord "output alphabet name" rest2
          Right (Just inName, Just outName, rest3)
        (KMealy, _) ->
          Right (Just inName, Just inName, rest1)
        _ ->
          Right (Just inName, Nothing, rest1)
    _ -> Right (Nothing, Nothing, ts1)
  ts3 <- expectLineEnd ts2
  (states, ts4) <- parseStateList kind ts3 []
  if null states
    then syntaxError ln $ "machine '" ++ mname ++ "' must declare at least one state"
    else Right (DMachine ln kind mname mInAlpha mOutAlpha (reverse states), ts4)

isStateStartTok :: Tok -> Bool
isStateStartTok TStart  = True
isStateStartTok TAccept = True
isStateStartTok TReject = True
isStateStartTok TState  = True
isStateStartTok _       = False

parseStateList :: AutoKind -> [Token] -> [StateDecl] -> ParseResult [StateDecl]
parseStateList kind ts acc =
  case skipNewlines ts of
    ts'@(Token _ k : _) | isStateStartTok k -> do
      (st, rest) <- parseStateDecl kind ts'
      parseStateList kind rest (st : acc)
    ts' -> Right (acc, ts')

parseStateDecl :: AutoKind -> [Token] -> ParseResult StateDecl
parseStateDecl kind ts = do
  let ln = peekLine ts
  (isStart, isAccept, isReject, ts1) <- parseFlags False False False ts
  let ts2 = case ts1 of
              (Token _ TState : rest) -> rest
              _                       -> ts1
  ((_, sname), ts3) <- expectWord "state name" ts2
  (trans, ts4) <- parseTransitions kind ts3 []
  ts5 <- expectLineEnd ts4
  Right (StateDecl ln isStart isAccept isReject sname (reverse trans), ts5)
  where
    parseFlags _ a r (Token _ TStart  : rest) = parseFlags True a r rest
    parseFlags s _ r (Token _ TAccept : rest) = parseFlags s True r rest
    parseFlags s a _ (Token _ TReject : rest) = parseFlags s a True rest
    parseFlags s a r rest                     = Right (s, a, r, rest)

parseTransitions :: AutoKind -> [Token] -> [TransDecl] -> ParseResult [TransDecl]
parseTransitions kind ts acc = case ts of
  (Token _ TNewline : _) -> Right (acc, ts)
  (Token _ TEOF     : _) -> Right (acc, ts)
  []                     -> Right (acc, ts)
  _ -> do
    (tr, rest) <- case kind of
      KPDA -> parsePDATrans ts
      KTM  -> parseTMTrans ts
      _    -> parseBasicTrans ts
    parseTransitions kind rest (tr : acc)

-- DFA, NFA, Mealy transition: sym[/out]->t1[,t2...]
parseBasicTrans :: [Token] -> ParseResult TransDecl
parseBasicTrans ts = do
  let ln = peekLine ts
  (sym, ts1) <- parseInputSym ts
  (mOut, ts2) <- case ts1 of
    (Token _ TSlash : rest) -> do
      (outStr, rest') <- parseSymText rest
      Right (Just outStr, rest')
    _ -> Right (Nothing, ts1)
  (_, ts3) <- expectTok TArrow "'->'" ts2
  (targets, ts4) <- parseTargetList ts3
  Right (TransDecl ln sym Nothing mOut Nothing targets, ts4)

-- PDA transition: inSym,popSym/pushStr->t1[,t2...]
parsePDATrans :: [Token] -> ParseResult TransDecl
parsePDATrans ts = do
  let ln = peekLine ts
  (inSym, ts1) <- parseInputSym ts
  (_, ts2)     <- expectTok TComma "','" ts1
  (popSym, ts3) <- case ts2 of
    (Token _ TEps        : rest) -> Right (Nothing, rest)
    (Token _ (TChar c)   : rest) -> Right (Just [c], rest)
    (Token _ (TWord [c]) : rest) -> Right (Just [c], rest)
    (Token l (TWord w)   : _)    -> syntaxError l $ "PDA pop symbol must be a single character or 'eps', got '" ++ w ++ "' (push strings are split into single-character stack symbols)"
    (Token l (TInt ds)   : _)    -> syntaxError l $ "PDA pop symbol must be a single character or 'eps', got '" ++ ds ++ "' (push strings are split into single-character stack symbols)"
    (Token l k : _) -> syntaxError l $ "expected PDA pop symbol or 'eps', got " ++ show k
    []              -> Left "Syntax error: unexpected end of input in PDA transition"
  (_, ts4)      <- expectTok TSlash "'/'" ts3
  (pushStr, ts5) <- parseSymText ts4
  (_, ts6)      <- expectTok TArrow "'->'" ts5
  (targets, ts7) <- parseTargetList ts6
  Right (TransDecl ln inSym popSym (Just pushStr) Nothing targets, ts7)

-- TM transition: readSym/writeSym,Dir->t1[,t2...]
parseTMTrans :: [Token] -> ParseResult TransDecl
parseTMTrans ts = do
  let ln = peekLine ts
  (readSym, ts1) <- parseSingleCharSym "TM read symbol" ts
  (_, ts2)       <- expectTok TSlash "'/'" ts1
  (writeSym, ts3) <- parseSingleCharSym "TM write symbol" ts2
  (_, ts4)       <- expectTok TComma "','" ts3
  (dir, ts5)     <- case ts4 of
    (Token _ (TWord "L") : rest) -> Right (MLeft, rest)
    (Token _ (TWord "R") : rest) -> Right (MRight, rest)
    (Token _ (TWord "S") : rest) -> Right (MStay, rest)
    (Token l k : _) -> syntaxError l $ "expected TM direction L, R, or S, got " ++ show k
    []              -> Left "Syntax error: unexpected end of input in TM transition"
  (_, ts6)       <- expectTok TArrow "'->'" ts5
  (targets, ts7) <- parseTargetList ts6
  Right (TransDecl ln (Just readSym) Nothing (Just [writeSym]) (Just dir) targets, ts7)

parseInputSym :: [Token] -> ParseResult (Maybe Char)
parseInputSym (Token _ TEps        : rest) = Right (Nothing, rest)
parseInputSym (Token _ (TChar c)   : rest) = Right (Just c, rest)
parseInputSym (Token _ (TWord [c]) : rest) = Right (Just c, rest)
parseInputSym (Token l (TWord w)   : _) =
  syntaxError l $ "transition symbol '" ++ w ++ "' must be a single character or 'eps'"
parseInputSym (Token l (TInt ds)   : _) =
  syntaxError l $ "transition symbol '" ++ ds ++ "' must be a single character or 'eps'"
parseInputSym (Token l k : _) =
  syntaxError l $ "expected transition symbol, got " ++ show k
parseInputSym [] = Left "Syntax error: unexpected end of input in transition"

parseSingleCharSym :: String -> [Token] -> ParseResult Char
parseSingleCharSym _ (Token _ (TChar c)   : rest) = Right (c, rest)
parseSingleCharSym _ (Token _ (TWord [c]) : rest) = Right (c, rest)
parseSingleCharSym desc (Token l (TWord w) : _) =
  syntaxError l $ desc ++ " '" ++ w ++ "' must be a single character"
parseSingleCharSym desc (Token l (TInt ds) : _) =
  syntaxError l $ desc ++ " '" ++ ds ++ "' must be a single character"
parseSingleCharSym desc (Token l k : _) =
  syntaxError l $ "expected " ++ desc ++ ", got " ++ show k
parseSingleCharSym desc [] = Left $ "Syntax error: unexpected end of input, expected " ++ desc

parseSymText :: [Token] -> ParseResult String
parseSymText (Token _ TEps        : rest) = Right ("", rest)
parseSymText (Token _ (TChar c)   : rest) = Right ([c], rest)
parseSymText (Token _ (TString s) : rest) = Right (s, rest)
parseSymText (Token _ (TWord w)   : rest) = Right (w, rest)
parseSymText (Token _ (TInt ds)   : rest) = Right (ds, rest)
parseSymText (Token l k : _) =
  syntaxError l $ "expected symbol text after '/', got " ++ show k
parseSymText [] =
  Left "Syntax error: unexpected end of input after '/'"

parseTargetList :: [Token] -> ParseResult [String]
parseTargetList ts = do
  ((_, first), ts1) <- expectWord "target state name" ts
  go ts1 [first]
  where
    go (Token _ TComma : rest) acc = do
      ((_, nxt), rest') <- expectWord "target state name after ','" rest
      go rest' (nxt : acc)
    go rest acc = Right (reverse acc, rest)

parseCFG :: Line -> [Token] -> ParseResult Decl
parseCFG ln ts = do
  ((_, gname), ts1) <- expectWord "CFG name" ts
  (mAlpha, ts2) <- case ts1 of
    (Token _ TColon : rest) -> do
      ((_, aname), rest') <- expectWord "alphabet name" rest
      Right (Just aname, rest')
    _ -> Right (Nothing, ts1)
  ts3 <- expectLineEnd ts2
  (rules, ts4) <- parseCFGRules ts3 []
  if null rules
    then syntaxError ln $ "CFG '" ++ gname ++ "' must declare at least one rule"
    else Right (DCFG ln gname mAlpha (reverse rules), ts4)

parseCFGRules :: [Token] -> [CFGRuleDecl] -> ParseResult [CFGRuleDecl]
parseCFGRules ts acc =
  case skipNewlines ts of
    (Token l k : Token _ TArrow : rest)
      | Just lhs <- wordText k -> do
          (alts, rest') <- parseCFGAlts rest
          rest'' <- expectLineEnd rest'
          parseCFGRules rest'' (CFGRuleDecl l lhs alts : acc)
    ts' -> Right (acc, ts')

parseCFGAlts :: [Token] -> ParseResult [[String]]
parseCFGAlts ts = do
  (first, ts1) <- parseCFGAlt ts
  go ts1 [first]
  where
    go (Token _ TPipe : rest) acc = do
      (nxt, rest') <- parseCFGAlt rest
      go rest' (nxt : acc)
    go rest acc = Right (reverse acc, rest)

parseCFGAlt :: [Token] -> ParseResult [String]
parseCFGAlt (Token _ TEps : rest) = Right ([], rest)
parseCFGAlt ts = do
  (syms, rest) <- go ts []
  if null syms
    then syntaxError (peekLine ts) "empty CFG alternative (use 'eps' for empty string)"
    else Right (reverse syms, rest)
  where
    go (Token _ (TWord w) : rest) acc = go rest (w : acc)
    go (Token _ (TInt ds) : rest) acc = go rest (ds : acc)
    go (Token _ (TChar c) : rest) acc = go rest ([c] : acc)
    go rest acc                       = Right (acc, rest)

parsePCP :: Line -> [Token] -> ParseResult Decl
parsePCP ln ts = do
  ((_, name), ts1) <- expectWord "PCP instance name" ts
  ts2 <- expectLineEnd ts1
  (tiles, ts3) <- parsePCPTiles ts2 []
  if null tiles
    then syntaxError ln $ "PCP '" ++ name ++ "' must declare at least one tile"
    else Right (DPCP ln name (reverse tiles), ts3)

parsePCPTiles :: [Token] -> [(String, String)] -> ParseResult [(String, String)]
parsePCPTiles ts acc =
  case skipNewlines ts of
    (Token _ TTile : rest) -> do
      (top, rest1) <- parsePCPHalf rest
      (_, rest2)   <- expectTok TSlash "'/' in PCP tile" rest1
      (bot, rest3) <- parsePCPHalf rest2
      rest4        <- expectLineEnd rest3
      parsePCPTiles rest4 ((top, bot) : acc)
    ts' -> Right (acc, ts')

parsePCPHalf :: [Token] -> ParseResult String
parsePCPHalf (Token _ (TWord w)   : rest) = Right (w, rest)
parsePCPHalf (Token _ (TString s) : rest) = Right (s, rest)
parsePCPHalf (Token _ (TChar c)   : rest) = Right ([c], rest)
parsePCPHalf (Token _ (TInt ds)   : rest) = Right (ds, rest)
parsePCPHalf (Token l k : _) =
  syntaxError l $ "expected PCP domino string, got " ++ show k
parsePCPHalf [] = Left "Syntax error: unexpected end of input in PCP tile"

parseSAT :: Line -> [Token] -> ParseResult Decl
parseSAT ln ts = do
  ((_, name), ts1) <- expectWord "SAT formula name" ts
  ts2 <- expectLineEnd ts1
  (clauses, ts3) <- parseSATClauses ts2 []
  if null clauses
    then syntaxError ln $ "SAT formula '" ++ name ++ "' must declare at least one clause"
    else Right (DSAT ln name (reverse clauses), ts3)

parseSATClauses :: [Token] -> [[LitDecl]] -> ParseResult [[LitDecl]]
parseSATClauses ts acc =
  case skipNewlines ts of
    (Token _ TClause : rest) -> do
      (lits, rest1) <- parseSATLits rest
      rest2 <- expectLineEnd rest1
      parseSATClauses rest2 (lits : acc)
    ts' -> Right (acc, ts')

parseSATLits :: [Token] -> ParseResult [LitDecl]
parseSATLits ts = do
  (first, ts1) <- parseOneLit ts
  go ts1 [first]
  where
    go (Token _ TPipe : rest) acc = do
      (nxt, rest') <- parseOneLit rest
      go rest' (nxt : acc)
    go rest acc = Right (reverse acc, rest)

parseOneLit :: [Token] -> ParseResult LitDecl
parseOneLit (Token _ TBang : rest) = do
  ((_, v), rest') <- expectWord "boolean variable after '!'" rest
  Right (LNeg v, rest')
parseOneLit (Token _ k : rest)
  | Just v <- wordText k = Right (LPos v, rest)
parseOneLit (Token l k : _) =
  syntaxError l $ "expected boolean literal in clause, got " ++ show k
parseOneLit [] = Left "Syntax error: unexpected end of input in SAT clause"

parseLet :: Line -> [Token] -> ParseResult Decl
parseLet ln ts = do
  ((_, vname), ts1) <- expectWord "variable name" ts
  (_, ts2) <- expectTok TEq "'='" ts1
  (expr, ts3) <- parseExpr ts2
  ts4 <- expectLineEnd ts3
  Right (DLet ln vname expr, ts4)

parseTest :: Line -> [Token] -> ParseResult Decl
parseTest ln ts = do
  (expr, ts1) <- parseExpr ts
  ((_, inp), ts2) <- expectString "test input string" ts1
  (mExp, ts3) <- case ts2 of
    (Token _ TArrow : rest) -> do
      ((_, expected), rest') <- expectString "expected output string after '->'" rest
      Right (Just expected, rest')
    _ -> Right (Nothing, ts2)
  (mLim, ts4) <- parseOptionalLimit ts3
  ts5 <- expectLineEnd ts4
  Right (DTest ln expr inp mExp mLim, ts5)

parseRun :: Line -> [Token] -> ParseResult Decl
parseRun ln ts = do
  (expr, ts1) <- parseExpr ts
  ((_, inp), ts2) <- expectString "input string" ts1
  (mLim, ts3) <- parseOptionalLimit ts2
  ts4 <- expectLineEnd ts3
  Right (DRun ln expr inp mLim, ts4)

parseAssert :: Line -> [Token] -> ParseResult Decl
parseAssert ln (Token _ TEquiv : ts) = do
  (_, ts1)  <- expectTok TLParen "'('" ts
  (e1, ts2) <- parseExpr ts1
  (_, ts3)  <- expectTok TComma "','" ts2
  (e2, ts4) <- parseExpr ts3
  (_, ts5)  <- expectTok TRParen "')'" ts4
  ts6 <- expectLineEnd ts5
  Right (DAssert ln (AEquiv e1 e2), ts6)
parseAssert ln (Token _ TEmpty : ts) = do
  (_, ts1) <- expectTok TLParen "'('" ts
  (e, ts2) <- parseExpr ts1
  (_, ts3) <- expectTok TRParen "')'" ts2
  ts4 <- expectLineEnd ts3
  Right (DAssert ln (AEmpty e), ts4)
parseAssert ln (Token _ TNonEmpty : ts) = do
  (_, ts1) <- expectTok TLParen "'('" ts
  (e, ts2) <- parseExpr ts1
  (_, ts3) <- expectTok TRParen "')'" ts2
  ts4 <- expectLineEnd ts3
  Right (DAssert ln (ANonEmpty e), ts4)
parseAssert ln (Token _ TSubset : ts) = do
  (_, ts1)  <- expectTok TLParen "'('" ts
  (e1, ts2) <- parseExpr ts1
  (_, ts3)  <- expectTok TComma "','" ts2
  (e2, ts4) <- parseExpr ts3
  (_, ts5)  <- expectTok TRParen "')'" ts4
  ts6 <- expectLineEnd ts5
  Right (DAssert ln (ASubset e1 e2), ts6)
parseAssert ln (Token _ TInfinite : ts) = do
  (_, ts1) <- expectTok TLParen "'('" ts
  (e, ts2) <- parseExpr ts1
  (_, ts3) <- expectTok TRParen "')'" ts2
  ts4 <- expectLineEnd ts3
  Right (DAssert ln (AInfinite e), ts4)
parseAssert ln (Token _ (TWord "accepts") : ts) = do
  (_, ts1)        <- expectTok TLParen "'('" ts
  (e, ts2)        <- parseExpr ts1
  (_, ts3)        <- expectTok TComma "','" ts2
  ((_, inp), ts4) <- expectString "input string" ts3
  (_, ts5)        <- expectTok TRParen "')'" ts4
  (mLim, ts6)     <- parseOptionalLimit ts5
  ts7             <- expectLineEnd ts6
  Right (DAssert ln (AAccepts e inp mLim), ts7)
parseAssert ln (Token _ (TWord "rejects") : ts) = do
  (_, ts1)        <- expectTok TLParen "'('" ts
  (e, ts2)        <- parseExpr ts1
  (_, ts3)        <- expectTok TComma "','" ts2
  ((_, inp), ts4) <- expectString "input string" ts3
  (_, ts5)        <- expectTok TRParen "')'" ts4
  (mLim, ts6)     <- parseOptionalLimit ts5
  ts7             <- expectLineEnd ts6
  Right (DAssert ln (ARejects e inp mLim), ts7)
parseAssert _ (Token pos k : _) =
  syntaxError pos $ "expected equiv/empty/nonempty/subset/infinite/accepts/rejects after 'assert', got " ++ show k
parseAssert ln [] =
  syntaxError ln "unexpected end of input after 'assert'"

parseDraw :: Line -> [Token] -> ParseResult Decl
parseDraw ln ts = do
  (expr, ts1) <- parseExpr ts
  (mFile, ts2) <- case ts1 of
    (Token _ (TString name) : rest) -> Right (Just name, rest)
    _                               -> Right (Nothing, ts1)
  ts3 <- expectLineEnd ts2
  Right (DDraw ln expr mFile, ts3)

parseTrace :: Line -> [Token] -> ParseResult Decl
parseTrace ln ts = do
  (expr, ts1) <- parseExpr ts
  ((_, inp), ts2) <- expectString "trace input string" ts1
  (mFile, ts3) <- case ts2 of
    (Token _ TTo : rest) -> do
      ((_, path), rest') <- expectString "log filename after 'to'" rest
      Right (Just path, rest')
    _ -> Right (Nothing, ts2)
  (mLim, ts4) <- parseOptionalLimit ts3
  ts5 <- expectLineEnd ts4
  Right (DTrace ln expr inp mFile mLim, ts5)

parseToRegex :: Line -> [Token] -> ParseResult Decl
parseToRegex ln ts = do
  (expr, ts1) <- parseExpr ts
  ts2 <- expectLineEnd ts1
  Right (DToRegex ln expr, ts2)

parseSolve :: Line -> [Token] -> ParseResult Decl
parseSolve ln ts = do
  ((_, name), ts1) <- expectWord "PCP or SAT instance name" ts
  (mLim, ts2) <- parseOptionalLimit ts1
  ts3 <- expectLineEnd ts2
  Right (DSolve ln name mLim, ts3)

parseReduce :: Line -> [Token] -> ParseResult Decl
parseReduce ln ts = do
  ((_, name), ts1) <- expectWord "SAT formula name" ts
  (_, ts2)         <- expectTok TTo "'to'" ts1
  ((_, target), ts3) <- expectWord "reduction target (e.g. clique)" ts2
  (mOut, ts4) <- case ts3 of
    (Token _ (TString s) : rest) -> Right (Just s, rest)
    _                            -> Right (Nothing, ts3)
  ts5 <- expectLineEnd ts4
  Right (DReduce ln name target mOut, ts5)

parseProfile :: Line -> [Token] -> ParseResult Decl
parseProfile ln ts = do
  (expr, ts1) <- parseExpr ts
  (inputs, ts2) <- parseStringList ln ts1 []
  (mLim, ts3) <- parseOptionalLimit ts2
  ts4 <- expectLineEnd ts3
  Right (DProfile ln expr inputs mLim, ts4)
  where
    parseStringList l (Token _ (TString s) : rest) acc =
      parseStringList l rest (s : acc)
    parseStringList l rest acc
      | null acc  = syntaxError l "'profile' requires at least one input string"
      | otherwise = Right (reverse acc, rest)

parseExpr :: [Token] -> ParseResult Expr
parseExpr ts = do
  (lhs, ts1) <- parseCompose ts
  go lhs ts1
  where
    go lhs (Token l TPipe : rest) = do
      (rhs, rest') <- parseCompose rest
      go (EUnion l lhs rhs) rest'
    go lhs rest = Right (lhs, rest)

parseCompose :: [Token] -> ParseResult Expr
parseCompose ts = do
  (lhs, ts1) <- parseInter ts
  go lhs ts1
  where
    go lhs (Token l TCompose : rest) = do
      (rhs, rest') <- parseInter rest
      go (ECompose l lhs rhs) rest'
    go lhs rest = Right (lhs, rest)

parseInter :: [Token] -> ParseResult Expr
parseInter ts = do
  (lhs, ts1) <- parseConcat ts
  go lhs ts1
  where
    go lhs (Token l TAmp : rest) = do
      (rhs, rest') <- parseConcat rest
      go (EIntersect l lhs rhs) rest'
    go lhs rest = Right (lhs, rest)

parseConcat :: [Token] -> ParseResult Expr
parseConcat ts = do
  (lhs, ts1) <- parseUnary ts
  go lhs ts1
  where
    go lhs (Token l TDot : rest) = do
      (rhs, rest') <- parseUnary rest
      go (EConcat l lhs rhs) rest'
    go lhs rest = Right (lhs, rest)

parseUnary :: [Token] -> ParseResult Expr
parseUnary (Token l TBang : rest) = do
  (e, rest') <- parseUnary rest
  Right (EComplement l e, rest')
parseUnary ts = parsePostfix ts

parsePostfix :: [Token] -> ParseResult Expr
parsePostfix ts = do
  (base, ts1) <- parsePrimary ts
  go base ts1
  where
    go e (Token l TStar : rest) = go (EStar l e) rest
    go e rest                   = Right (e, rest)

parsePrimary :: [Token] -> ParseResult Expr
parsePrimary (Token l TRegex : Token _ k : Token _ (TString pat) : rest)
  | Just alphaName <- wordText k =
      Right (ERegex l (Just alphaName) pat, rest)
parsePrimary (Token l TRegex : Token _ (TString pat) : rest) =
  Right (ERegex l Nothing pat, rest)
parsePrimary (Token l TDeterminize : rest) = do
  (_, ts1) <- expectTok TLParen "'('" rest
  (e, ts2) <- parseExpr ts1
  (_, ts3) <- expectTok TRParen "')'" ts2
  Right (EDeterminize l e, ts3)
parsePrimary (Token l TMinimize : rest) = do
  (_, ts1) <- expectTok TLParen "'('" rest
  (e, ts2) <- parseExpr ts1
  (_, ts3) <- expectTok TRParen "')'" ts2
  Right (EMinimize l e, ts3)
parsePrimary (Token l TCNF : rest) = do
  (_, ts1) <- expectTok TLParen "'('" rest
  (e, ts2) <- parseExpr ts1
  (_, ts3) <- expectTok TRParen "')'" ts2
  Right (ECNF l e, ts3)
parsePrimary (Token l TToPDA : rest) = do
  (_, ts1) <- expectTok TLParen "'('" rest
  (e, ts2) <- parseExpr ts1
  (_, ts3) <- expectTok TRParen "')'" ts2
  Right (EToPDA l e, ts3)
parsePrimary (Token _ TLParen : rest) = do
  (e, ts1) <- parseExpr rest
  (_, ts2) <- expectTok TRParen "')'" ts1
  Right (e, ts2)
parsePrimary (Token l k : rest)
  | Just name <- wordText k =
      Right (EVar l name, rest)
parsePrimary (Token l k : _) =
  syntaxError l $ "expected expression, got " ++ show k
parsePrimary [] =
  Left "Syntax error: unexpected end of input in expression"
