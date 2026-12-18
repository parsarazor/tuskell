module Repl
  ( ReplState(..)
  , newReplState
  , evalReplSnippet
  , evalReplStep
  , runRepl
  ) where

import AST (Program)
import Eval
import Lexer
import Parser
import Project (resolveImports, resolveImportsFromDir)
import Semantic
import Control.Exception (IOException, SomeAsyncException, SomeException, displayException, evaluate, fromException, throwIO, try)
import Data.Char (isSpace)
import Data.Maybe (isJust)
import System.IO (hFlush, hPutStrLn, isEOF, stderr, stdout)

data ReplState = ReplState
  { rsSem      :: SemEnv
  , rsRT       :: RTEnv
  , rsOutPaths :: OutputPaths
  }

newReplState :: OutputPaths -> ReplState
newReplState paths = ReplState emptyReplSemEnv emptyRTEnv paths

evalReplSnippet :: ReplState -> String -> IO (ReplState, Bool)
evalReplSnippet st src = evalReplSnippetWith Nothing st src

evalReplSnippetWith :: Maybe FilePath -> ReplState -> String -> IO (ReplState, Bool)
evalReplSnippetWith mSrcPath st src
  | null (trim src) = return (st, True)
  | otherwise = case tokenizeFile (maybe "<repl>" id mSrcPath) src of
      Left err -> do
        hPutStrLn stderr err
        return (st, False)
      Right tokens -> case parseProgram tokens of
        Left err -> do
          hPutStrLn stderr err
          return (st, False)
        Right rawDecls -> do
          impRes <- case mSrcPath of
            Just p  -> resolveImports p rawDecls
            Nothing -> resolveImportsFromDir "." rawDecls
          case impRes of
            Left err -> do
              hPutStrLn stderr err
              return (st, False)
            Right decls -> do
              let (sem', diags) = checkProgramFrom (rsSem st) decls
              mapM_ (putStrLn . formatDiagnostic) diags
              if hasErrors diags
                then return (st, False)
                else evalReplStep st sem' decls

-- Evaluate one already-checked REPL step without letting an internal evaluator
-- failure destroy the interactive session. Synchronous failures leave the input
-- state untouched; asynchronous exceptions (for example Ctrl-C) are rethrown.
evalReplStep :: ReplState -> SemEnv -> Program -> IO (ReplState, Bool)
evalReplStep st sem' decls = do
  res <- try (evalDeclsFrom (rsOutPaths st) (rsRT st) decls >>= evaluate . forceRTEnvForDecls decls)
        :: IO (Either SomeException RTEnv)
  case res of
    Left ex
      | isAsyncException ex -> throwIO ex
      | otherwise -> do
          reportReplException ex
          return (st, False)
    Right rt' ->
      if rtEnvFailed rt'
        then return (st, False)
        else return (st { rsSem = sem', rsRT = rt' }, True)

isAsyncException :: SomeException -> Bool
isAsyncException ex = isJust (fromException ex :: Maybe SomeAsyncException)

reportReplException :: SomeException -> IO ()
reportReplException ex
  | Just (TuskellRuntimeError msg) <- fromException ex = hPutStrLn stderr msg
  | otherwise =
  case (fromException ex :: Maybe IOException) of
    Just ioEx -> hPutStrLn stderr ("I/O error: " ++ show ioEx)
    Nothing -> do
      hPutStrLn stderr ("Internal error: " ++ displayException ex)
      hPutStrLn stderr "This is a Tuskell bug; please report it. The previous REPL environment was preserved."

runRepl :: OutputPaths -> IO ()
runRepl outPaths = do
  putStrLn "Tuskell Interactive REPL (Sipser Theory of Computation)"
  putStrLn "Type declarations directly (blank line submits multi-line blocks like dfa/cfg/tm)."
  putStrLn "Commands: :load <file>, :env, :reset, :help, :quit"
  loop (newReplState outPaths) []
  where
    loop st buf = do
      putStr (if null buf then "tuskell> " else "...      ")
      hFlush stdout
      eof <- isEOF
      if eof
        then do
          if null buf
            then putStrLn ""
            else do
              putStrLn ""
              _ <- evalReplSnippet st (unlines (reverse buf))
              return ()
        else do
          line <- getLine
          let t = trim line
          if null buf
            then handleTopLine st line t
            else if null t
              then do
                (st', _) <- evalReplSnippet st (unlines (reverse buf))
                loop st' []
              else loop st (line : buf)

    handleTopLine st raw t
      | null t || take 1 t == "#" || take 2 t == "//" = loop st []
      | t == ":quit" || t == ":q" = return ()
      | t == ":help" || t == ":h" = do
          putStr replHelpText
          loop st []
      | t == ":env" = do
          mapM_ putStrLn (describeRTEnv (rsRT st))
          loop st []
      | t == ":reset" = do
          putStrLn "Environment reset."
          loop (newReplState (rsOutPaths st)) []
      | take 6 t == ":load " = do
          let path = trim (drop 6 t)
          st' <- loadFileIntoRepl st path
          loop st' []
      | t == ":load" = do
          hPutStrLn stderr "Usage: :load <file.tsk>"
          loop st []
      | startsBlock t = loop st [raw]
      | otherwise = do
          (st', _) <- evalReplSnippet st raw
          loop st' []

loadFileIntoRepl :: ReplState -> FilePath -> IO ReplState
loadFileIntoRepl st path = do
  srcRes <- try (do s <- readFile path; _ <- evaluate (length s); return s) :: IO (Either IOException String)
  case srcRes of
    Left ex -> do
      hPutStrLn stderr ("I/O error reading '" ++ path ++ "': " ++ show ex)
      return st
    Right src -> do
      (st', ok) <- evalReplSnippetWith (Just path) st src
      if ok
        then putStrLn $ "Loaded " ++ path
        else hPutStrLn stderr ("Failed to load " ++ path ++ " (previous environment preserved)")
      return st'

startsBlock :: String -> Bool
startsBlock s = case words s of
  (kw : _) -> kw `elem` ["dfa", "nfa", "mealy", "cfg", "pda", "tm", "pcp", "sat"]
  []       -> False

replHelpText :: String
replHelpText = unlines
  [ "REPL Commands:"
  , "  :load <file.tsk>  Load and evaluate a Tuskell source file into the session"
  , "  :env              List defined alphabets and machines/variables"
  , "  :reset            Clear all definitions in the current session"
  , "  :help, :h         Show this help message"
  , "  :quit, :q         Exit the REPL"
  , ""
  , "Tips:"
  , "  - Single-line commands (alphabet, let, test, run, assert, to_regex, draw, trace, solve, reduce, profile) run immediately."
  , "  - Multi-line blocks (dfa, nfa, mealy, cfg, pda, tm, pcp, sat) collect lines until you enter a blank line."
  ]

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse
