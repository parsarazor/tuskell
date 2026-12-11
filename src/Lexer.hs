module Lexer
  ( Token(..)
  , Tok(..)
  , tokenize
  ) where

import Data.Char (isAlphaNum, isDigit)

data Tok
  = TImport
  | TAlphabet
  | TDFA
  | TNFA
  | TMealy
  | TCFG
  | TPDA
  | TTM
  | TPCP
  | TSAT
  | TRegex
  | TStart
  | TAccept
  | TReject
  | TState
  | TTile
  | TClause
  | TLet
  | TTest
  | TRun
  | TAssert
  | TEquiv
  | TEmpty
  | TNonEmpty
  | TSubset
  | TInfinite
  | TDraw
  | TTrace
  | TTo
  | TToRegex
  | TToPDA
  | TCNF
  | TDeterminize
  | TMinimize
  | TSolve
  | TReduce
  | TProfile
  | TLimit
  | TEps
  | TInt Int
  | TWord String
  | TChar Char
  | TString String
  | TArrow
  | TCompose
  | TSlash
  | TColon
  | TComma
  | TDot
  | TStar
  | TEq
  | TLParen
  | TRParen
  | TBang
  | TAmp
  | TPipe
  | TNewline
  | TEOF
  deriving (Eq, Show)

data Token = Token
  { tokLine :: Int
  , tokKind :: Tok
  } deriving (Eq, Show)

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c == '_' || c == '$'

keywordOrWord :: String -> Tok
keywordOrWord s = case s of
  "import"      -> TImport
  "alphabet"    -> TAlphabet
  "dfa"         -> TDFA
  "nfa"         -> TNFA
  "mealy"       -> TMealy
  "cfg"         -> TCFG
  "pda"         -> TPDA
  "tm"          -> TTM
  "pcp"         -> TPCP
  "sat"         -> TSAT
  "regex"       -> TRegex
  "start"       -> TStart
  "accept"      -> TAccept
  "reject"      -> TReject
  "state"       -> TState
  "tile"        -> TTile
  "clause"      -> TClause
  "let"         -> TLet
  "test"        -> TTest
  "run"         -> TRun
  "assert"      -> TAssert
  "equiv"       -> TEquiv
  "empty"       -> TEmpty
  "nonempty"    -> TNonEmpty
  "subset"      -> TSubset
  "infinite"    -> TInfinite
  "draw"        -> TDraw
  "trace"       -> TTrace
  "to"          -> TTo
  "to_regex"    -> TToRegex
  "to_pda"      -> TToPDA
  "cnf"         -> TCNF
  "determinize" -> TDeterminize
  "minimize"    -> TMinimize
  "solve"       -> TSolve
  "reduce"      -> TReduce
  "profile"     -> TProfile
  "limit"       -> TLimit
  "eps"         -> TEps
  _             -> TWord s

tokenize :: String -> Either String [Token]
tokenize = go 1
  where
    go ln [] = Right [Token ln TEOF]
    go ln ('\n' : cs) = do
      rest <- go (ln + 1) cs
      Right (Token ln TNewline : rest)
    go ln ('\r' : cs) = go ln cs
    go ln (' '  : cs) = go ln cs
    go ln ('\t' : cs) = go ln cs
    go ln ('/' : '/' : cs) = go ln (dropWhile (/= '\n') cs)
    go ln ('#' : cs)       = go ln (dropWhile (/= '\n') cs)
    go ln ('-' : '>' : cs) = (Token ln TArrow :) <$> go ln cs
    go ln ('>' : '>' : cs) = (Token ln TCompose :) <$> go ln cs
    go ln ('/' : cs)       = (Token ln TSlash :) <$> go ln cs
    go ln (':' : cs)       = (Token ln TColon :) <$> go ln cs
    go ln (',' : cs)       = (Token ln TComma :) <$> go ln cs
    go ln ('.' : cs)       = (Token ln TDot :) <$> go ln cs
    go ln ('*' : cs)       = (Token ln TStar :) <$> go ln cs
    go ln ('=' : cs)       = (Token ln TEq :) <$> go ln cs
    go ln ('(' : cs)       = (Token ln TLParen :) <$> go ln cs
    go ln (')' : cs)       = (Token ln TRParen :) <$> go ln cs
    go ln ('!' : cs)       = (Token ln TBang :) <$> go ln cs
    go ln ('&' : cs)       = (Token ln TAmp :) <$> go ln cs
    go ln ('|' : cs)       = (Token ln TPipe :) <$> go ln cs
    go ln ('\949' : cs)    = (Token ln TEps :) <$> go ln cs
    go ln ('\'' : cs)      = lexChar ln cs
    go ln ('"'  : cs)      = lexString ln "" cs
    go ln (c : cs)
      | isWordChar c =
          let (w, rest) = span isWordChar (c : cs)
              tok = if length w > 1 && all isDigit w
                      then TInt (read w)
                      else keywordOrWord w
          in (Token ln tok :) <$> go ln rest
      | otherwise =
          Left $ "Lexer error at line " ++ show ln ++ ": unexpected character " ++ show c

    lexChar ln ('\\' : c : '\'' : cs) =
      let ch = case c of
                 'n' -> '\n'
                 't' -> '\t'
                 _   -> c
      in (Token ln (TChar ch) :) <$> go ln cs
    lexChar ln (c : '\'' : cs)
      | c /= '\n' = (Token ln (TChar c) :) <$> go ln cs
    lexChar ln _ =
      Left $ "Lexer error at line " ++ show ln ++ ": unterminated or invalid character literal"

    lexString ln _ [] =
      Left $ "Lexer error at line " ++ show ln ++ ": unterminated string literal"
    lexString ln _ ('\n' : _) =
      Left $ "Lexer error at line " ++ show ln ++ ": newline inside string literal"
    lexString ln acc ('"' : cs) =
      (Token ln (TString (reverse acc)) :) <$> go ln cs
    lexString ln acc ('\\' : c : cs) =
      let ch = case c of
                 'n'  -> '\n'
                 't'  -> '\t'
                 '"'  -> '"'
                 '\\' -> '\\'
                 _    -> c
      in lexString ln (ch : acc) cs
    lexString ln acc (c : cs) =
      lexString ln (c : acc) cs
