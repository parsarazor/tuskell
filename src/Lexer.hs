module Lexer
  ( Token(..)
  , Tok(..)
  , tokenize
  , tokenizeFile
  ) where

import AST (Line(..), formatAt)
import Data.Char (isAlphaNum, isDigit)

data Tok
  = TAlphabet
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
  { tokLine :: Line
  , tokKind :: Tok
  } deriving (Eq, Show)

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c == '_' || c == '$'

keywordOrWord :: String -> Tok
keywordOrWord s = case s of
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
tokenize = tokenizeFile "<input>"

tokenizeFile :: FilePath -> String -> Either String [Token]
tokenizeFile path = start 1
  where
    lineStart row cs = SourcePos path row 1 (filter (/= '\r') (takeWhile (/= '\n') cs))
    start row cs = go (lineStart row cs) cs
    advance ln n = ln { sourceColumn = sourceColumn ln + n }
    emit ln tok n cs = (Token ln tok :) <$> go (advance ln n) cs
    skipComment ln cs =
      let (comment, rest) = break (== '\n') cs
      in go (advance ln (length comment)) rest
    go ln [] = Right [Token ln TEOF]
    go ln ('\n' : cs) = do
      rest <- start (sourceRow ln + 1) cs
      Right (Token ln TNewline : rest)
    go ln ('\r' : cs) = go ln cs
    go ln (' '  : cs) = go (advance ln 1) cs
    go ln ('\t' : cs) = go (advance ln 1) cs
    go ln cs@('/' : '/' : _) = skipComment ln cs
    go ln cs@('#' : _)       = skipComment ln cs
    go ln ('-' : '>' : cs) = emit ln TArrow 2 cs
    go ln ('>' : '>' : cs) = emit ln TCompose 2 cs
    go ln ('/' : cs)       = emit ln TSlash 1 cs
    go ln (':' : cs)       = emit ln TColon 1 cs
    go ln (',' : cs)       = emit ln TComma 1 cs
    go ln ('.' : cs)       = emit ln TDot 1 cs
    go ln ('*' : cs)       = emit ln TStar 1 cs
    go ln ('=' : cs)       = emit ln TEq 1 cs
    go ln ('(' : cs)       = emit ln TLParen 1 cs
    go ln (')' : cs)       = emit ln TRParen 1 cs
    go ln ('!' : cs)       = emit ln TBang 1 cs
    go ln ('&' : cs)       = emit ln TAmp 1 cs
    go ln ('|' : cs)       = emit ln TPipe 1 cs
    go ln ('\949' : cs)    = emit ln TEps 1 cs
    go ln ('\'' : cs)      = lexChar ln cs
    go ln ('"'  : cs)      = lexString ln (advance ln 1) "" cs
    go ln (c : cs)
      | isWordChar c =
          let (w, rest) = span isWordChar (c : cs)
              tok = if length w > 1 && all isDigit w
                      then TInt (read w)
                      else keywordOrWord w
          in emit ln tok (length w) rest
      | otherwise =
          Left $ formatAt ln ("Lexer error: unexpected character " ++ show c)

    lexChar ln ('\\' : '\n' : '\'' : cs) =
      (Token ln (TChar '\n') :) <$> go (advance (lineStart (sourceRow ln + 1) ('\'' : cs)) 1) cs
    lexChar ln ('\\' : c : '\'' : cs) =
      let ch = case c of
                 'n' -> '\n'
                 't' -> '\t'
                 _   -> c
      in emit ln (TChar ch) 4 cs
    lexChar ln (c : '\'' : cs)
      | c /= '\n' = emit ln (TChar c) 3 cs
    lexChar ln _ =
      Left $ formatAt ln "Lexer error: unterminated or invalid character literal"

    lexString ln _ _ [] =
      Left $ formatAt ln "Lexer error: unterminated string literal"
    lexString ln _ _ ('\n' : _) =
      Left $ formatAt ln "Lexer error: newline inside string literal"
    lexString ln pos acc ('"' : cs) =
      (Token ln (TString (reverse acc)) :) <$> go (advance pos 1) cs
    lexString ln pos acc ('\\' : '\n' : cs) =
      lexString ln (lineStart (sourceRow pos + 1) cs) ('\n' : acc) cs
    lexString ln pos acc ('\\' : c : cs) =
      let ch = case c of
                 'n'  -> '\n'
                 't'  -> '\t'
                 '"'  -> '"'
                 '\\' -> '\\'
                 _    -> c
      in lexString ln (advance pos 2) (ch : acc) cs
    lexString ln pos acc (c : cs) =
      lexString ln (advance pos 1) (c : acc) cs
