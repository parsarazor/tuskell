module Main (main) where

import Eval (flatOutputPaths, projectOutputPaths)
import Project
import Repl
import Watch (watchFile)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

data Command
  = CmdHelp
  | CmdVersion
  | CmdRepl FilePath
  | CmdNew FilePath
  | CmdRun FilePath
  | CmdCheck FilePath
  | CmdTest FilePath
  | CmdWatch FilePath
  | CmdFile FilePath FilePath Bool Bool Bool

parseCommand :: [String] -> Either String Command
parseCommand [] = Right (CmdRepl "out")
parseCommand ["-h"] = Right CmdHelp
parseCommand ["--help"] = Right CmdHelp
parseCommand ["--version"] = Right CmdVersion
parseCommand ("repl" : rest) = parseReplOpts "out" rest
parseCommand ("new" : [dir]) = Right (CmdNew dir)
parseCommand ("new" : []) = Left "Usage: tuskell new <project-name>"
parseCommand ("new" : _) = Left "Too many arguments for 'tuskell new'. Usage: tuskell new <project-name>"
parseCommand ("run" : []) = Right (CmdRun ".")
parseCommand ("run" : [dir]) = Right (CmdRun dir)
parseCommand ("run" : _) = Left "Too many arguments for 'tuskell run'. Usage: tuskell run [project-dir]"
parseCommand ("check" : []) = Right (CmdCheck ".")
parseCommand ("check" : [dir]) = Right (CmdCheck dir)
parseCommand ("check" : _) = Left "Too many arguments for 'tuskell check'. Usage: tuskell check [project-dir]"
parseCommand ("test" : []) = Right (CmdTest ".")
parseCommand ("test" : [dir]) = Right (CmdTest dir)
parseCommand ("test" : _) = Left "Too many arguments for 'tuskell test'. Usage: tuskell test [project-dir]"
parseCommand ("watch" : [file]) = Right (CmdWatch file)
parseCommand ("watch" : []) = Left "Usage: tuskell watch <file.tsk>"
parseCommand ("watch" : _) = Left "Too many arguments for 'tuskell watch'. Usage: tuskell watch <file.tsk>"
parseCommand args = parseFileOpts Nothing "out" False False False args

parseReplOpts :: FilePath -> [String] -> Either String Command
parseReplOpts outDir [] = Right (CmdRepl outDir)
parseReplOpts _ ("-h" : _) = Right CmdHelp
parseReplOpts _ ("--help" : _) = Right CmdHelp
parseReplOpts _ ("--out" : dir : rest) = parseReplOpts dir rest
parseReplOpts _ ["--out"] = Left "Missing directory argument after --out"
parseReplOpts _ (arg : _) = Left ("Unknown option for repl: " ++ arg ++ "\n\n" ++ usageText)

parseFileOpts :: Maybe FilePath -> FilePath -> Bool -> Bool -> Bool -> [String] -> Either String Command
parseFileOpts mFile outDir dumpTok dumpAst chkOnly [] =
  case mFile of
    Just f -> Right (CmdFile f outDir dumpTok dumpAst chkOnly)
    Nothing
      | dumpTok || dumpAst || chkOnly ->
          Left ("Missing input file for single-file option\n\n" ++ usageText)
      | otherwise -> Right (CmdRepl outDir)
parseFileOpts mFile _ dumpTok dumpAst chkOnly ("--out" : dir : rest) =
  parseFileOpts mFile dir dumpTok dumpAst chkOnly rest
parseFileOpts _ _ _ _ _ ["--out"] =
  Left "Missing directory argument after --out"
parseFileOpts mFile outDir _ dumpAst chkOnly ("--dump-tokens" : rest) =
  parseFileOpts mFile outDir True dumpAst chkOnly rest
parseFileOpts mFile outDir dumpTok _ chkOnly ("--dump-ast" : rest) =
  parseFileOpts mFile outDir dumpTok True chkOnly rest
parseFileOpts mFile outDir dumpTok dumpAst _ ("--check-only" : rest) =
  parseFileOpts mFile outDir dumpTok dumpAst True rest
parseFileOpts _ _ _ _ _ ("-h" : _) = Right CmdHelp
parseFileOpts _ _ _ _ _ ("--help" : _) = Right CmdHelp
parseFileOpts mFile outDir dumpTok dumpAst chkOnly (arg : rest)
  | take 1 arg == "-" = Left ("Unknown option: " ++ arg ++ "\n\n" ++ usageText)
  | otherwise = case mFile of
      Just _  -> Left ("Multiple input files specified: " ++ arg ++ "\n\n" ++ usageText)
      Nothing -> parseFileOpts (Just arg) outDir dumpTok dumpAst chkOnly rest

usageText :: String
usageText = unlines
  [ "Tuskell Compiler (tuskell) — Turing + Haskell | Full Sipser Theory of Computation Language"
  , "Supports: DFA, NFA, Regex, Mealy, CFG (CNF/CYK), PDA, Turing Machine, PCP, 3SAT, 3SAT<=CLIQUE"
  , ""
  , "Usage:"
  , "  tuskell                         Start the interactive Tuskell REPL"
  , "  tuskell <program.tsk> [options] Compile and run a single .tsk file"
  , "  tuskell new <name>              Create a structured project (src/, tests/, out/logs/, out/images/)"
  , "  tuskell run [project-dir]       Run src/main.tsk with separated out/logs/ and out/images/"
  , "  tuskell check [project-dir]     Run static & undecidability checks on src/main.tsk"
  , "  tuskell test [project-dir]      Run all .tsk files in tests/"
  , "  tuskell watch <file.tsk>        Re-run static checks on a file and its imports when they change (never executes)"
  , ""
  , "Options (single-file / REPL mode):"
  , "  --out <dir>       Output directory (default: out)"
  , "  --dump-tokens     Print lexer token stream"
  , "  --dump-ast        Print parsed Abstract Syntax Tree"
  , "  --check-only      Run lexer, parser, and semantic/undecidability checks only"
  , "  -h, --help        Show this help message"
  , "  --version         Print the compiler version"
  ]

main :: IO ()
main = do
  setLocaleEncoding utf8
  args <- getArgs
  cmd <- case parseCommand args of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right c  -> return c
  case cmd of
    CmdHelp -> putStr usageText >> exitSuccess
    CmdVersion -> putStrLn "tuskell 0.1.0"
    CmdRepl outDir -> runRepl (projectOutputPaths outDir) >> exitSuccess
    CmdNew dir -> do
      res <- initProject dir
      case res of
        Left err -> hPutStrLn stderr err >> exitFailure
        Right () -> exitSuccess
    CmdRun dir -> do
      ok <- runProject dir False
      if ok then exitSuccess else exitFailure
    CmdCheck dir -> do
      ok <- runProject dir True
      if ok then exitSuccess else exitFailure
    CmdTest dir -> do
      ok <- testProject dir
      if ok then exitSuccess else exitFailure
    CmdWatch file -> watchFile file
    CmdFile srcPath outDir dumpTok dumpAst chkOnly -> do
      ok <- compileAndRunFile srcPath (flatOutputPaths outDir) dumpTok dumpAst chkOnly
      if ok then exitSuccess else exitFailure
