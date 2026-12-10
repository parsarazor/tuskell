module Main (main) where

import Lexer
import Parser
import Semantic
import Eval
import Control.Monad (when)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

data CliOpts = CliOpts
  { optFile       :: Maybe FilePath
  , optOutDir     :: FilePath
  , optDumpTokens :: Bool
  , optDumpAST    :: Bool
  , optCheckOnly  :: Bool
  }

defaultOpts :: CliOpts
defaultOpts = CliOpts Nothing "out" False False False

parseArgs :: [String] -> Either String CliOpts
parseArgs = go defaultOpts
  where
    go opts [] = Right opts
    go opts ("--out" : dir : rest)   = go (opts { optOutDir = dir }) rest
    go _    ["--out"]                = Left "Missing directory argument after --out"
    go opts ("--dump-tokens" : rest) = go (opts { optDumpTokens = True }) rest
    go opts ("--dump-ast" : rest)    = go (opts { optDumpAST = True }) rest
    go opts ("--check-only" : rest)  = go (opts { optCheckOnly = True }) rest
    go opts ("-h" : _)               = Left usageText
    go opts ("--help" : _)           = Left usageText
    go opts (arg : rest)
      | take 1 arg == "-" = Left ("Unknown option: " ++ arg ++ "\n\n" ++ usageText)
      | otherwise         = go (opts { optFile = Just arg }) rest

usageText :: String
usageText = unlines
  [ "Tuskell Compiler (tuskell) — Turing + Haskell | Full Sipser Theory of Computation Language"
  , "Supports: DFA, NFA, Regex, Mealy, CFG (CNF/CYK), PDA, Turing Machine, PCP, 3SAT, 3SAT<=CLIQUE"
  , ""
  , "Usage:"
  , "  tuskell <program.tsk> [options]"
  , ""
  , "Options:"
  , "  --out <dir>       Output directory for .dot, .png, and .log files (default: out)"
  , "  --dump-tokens     Print lexer token stream"
  , "  --dump-ast        Print parsed Abstract Syntax Tree"
  , "  --check-only      Run lexer, parser, and semantic/undecidability checks only"
  , "  -h, --help        Show this help message"
  ]

main :: IO ()
main = do
  setLocaleEncoding utf8
  args <- getArgs
  opts <- case parseArgs args of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right o  -> return o
  srcPath <- case optFile opts of
    Just p  -> return p
    Nothing -> hPutStrLn stderr usageText >> exitFailure

  src <- readFile srcPath
  putStrLn $ "=== Tuskell Compiler: " ++ srcPath ++ " ==="

  -- Phase 1: Lexer
  tokens <- case tokenize src of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right ts -> return ts
  when (optDumpTokens opts) $ do
    putStrLn "--- TOKENS ---"
    mapM_ print tokens

  -- Phase 2: Parser
  ast <- case parseProgram tokens of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right p  -> return p
  when (optDumpAST opts) $ do
    putStrLn "--- AST ---"
    mapM_ print ast

  -- Phase 3: Semantic Analysis, Type Checking & Sipser Undecidability Enforcement
  let diags = checkProgram ast
  mapM_ (putStrLn . formatDiagnostic) diags
  when (hasErrors diags) $ do
    hPutStrLn stderr "Compilation aborted due to semantic / type / undecidability errors."
    exitFailure

  if optCheckOnly opts
    then do
      putStrLn "Semantic, type & decidability checks passed with 0 errors."
      exitSuccess
    else do
      -- Phase 4: Execution, Graphviz DOT/PNG, Trace Logging & Complexity Profiling
      res <- evalProgram (optOutDir opts) ast
      if erFailed res
        then exitFailure
        else exitSuccess
