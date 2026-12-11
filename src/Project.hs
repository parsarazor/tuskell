module Project
  ( ProjectConfig(..)
  , initProject
  , loadProjectConfig
  , resolveImports
  , resolveImportsFromDir
  , resolveImportsWithSeen
  , resolveImportsFromDirWithSeen
  , compileAndRunFile
  , runProject
  , testProject
  ) where

import AST
import Eval
import Lexer
import Parser
import Semantic
import Control.Exception (IOException, evaluate, try)
import Control.Monad (when)
import Data.Char (isSpace)
import Data.List (intercalate, isPrefixOf, sort)
import qualified Data.Set as S
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.FilePath
  ( (</>)
  , isAbsolute
  , splitDirectories
  , takeBaseName
  , takeDirectory
  , takeExtension
  , takeFileName
  )
import System.IO (hPutStrLn, stderr)

data ProjectConfig = ProjectConfig
  { pcRoot      :: FilePath
  , pcName      :: String
  , pcEntry     :: FilePath
  , pcTestsDir  :: FilePath
  , pcLogsDir   :: FilePath
  , pcImagesDir :: FilePath
  } deriving (Eq, Show)

defaultConfig :: FilePath -> String -> ProjectConfig
defaultConfig root name = ProjectConfig
  { pcRoot      = root
  , pcName      = name
  , pcEntry     = "src" </> "main.tsk"
  , pcTestsDir  = "tests"
  , pcLogsDir   = "out" </> "logs"
  , pcImagesDir = "out" </> "images"
  }

initProject :: FilePath -> IO (Either String ())
initProject targetDir
  | null (trim targetDir) = return (Left "Project name/path cannot be empty.")
  | otherwise = do
      exists <- doesDirectoryExist targetDir
      fileExists <- doesFileExist targetDir
      if exists || fileExists
        then return (Left ("Destination already exists: " ++ targetDir))
        else do
          let projName = takeFileName (stripTrailingSlash targetDir)
              srcDir   = targetDir </> "src"
              testsDir = targetDir </> "tests"
              logsDir  = targetDir </> "out" </> "logs"
              imgsDir  = targetDir </> "out" </> "images"
          res <- try $ do
            createDirectoryIfMissing True srcDir
            createDirectoryIfMissing True testsDir
            createDirectoryIfMissing True logsDir
            createDirectoryIfMissing True imgsDir
            writeFile (targetDir </> "tuskell.toml") (starterToml projName)
            writeFile (srcDir </> "main.tsk") (starterMain projName)
            writeFile (testsDir </> "basic.tsk") starterTest
          case res :: Either IOException () of
            Left ex -> return (Left ("Failed to create project: " ++ show ex))
            Right () -> do
              putStrLn $ "Created Tuskell project '" ++ projName ++ "' in " ++ targetDir
              putStrLn "  tuskell.toml"
              putStrLn "  src/main.tsk"
              putStrLn "  tests/basic.tsk"
              putStrLn "  out/logs/"
              putStrLn "  out/images/"
              putStrLn ""
              putStrLn "Next steps:"
              putStrLn $ "  tuskell run " ++ targetDir
              putStrLn $ "  tuskell test " ++ targetDir
              return (Right ())

starterToml :: String -> String
starterToml projName = unlines
  [ "# Tuskell project configuration"
  , "name = " ++ formatTomlString projName
  , "entry = \"src/main.tsk\""
  , "tests_dir = \"tests\""
  , "logs_dir = \"out/logs\""
  , "images_dir = \"out/images\""
  ]

formatTomlString :: String -> String
formatTomlString s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc '\b' = "\\b"
    esc '\f' = "\\f"
    esc c    = [c]

starterMain :: String -> String
starterMain projName = unlines
  [ "// " ++ projName ++ " — starter Tuskell program"
  , "alphabet Bin = 0 1"
  , ""
  , "dfa EvenOnes : Bin"
  , "  start accept state q0 0->q0 1->q1"
  , "  state q1 0->q1 1->q0"
  , ""
  , "test EvenOnes \"1010\""
  , "test EvenOnes \"100\""
  , "assert nonempty(EvenOnes)"
  , "to_regex EvenOnes"
  , "draw EvenOnes"
  , "trace EvenOnes \"1010\" to \"even_ones.log\""
  ]

starterTest :: String
starterTest = unlines
  [ "// Starter Tuskell test suite"
  , "import \"../src/main.tsk\""
  , ""
  , "assert accepts(EvenOnes, \"\")"
  , "assert accepts(EvenOnes, \"1010\")"
  , "assert rejects(EvenOnes, \"100\")"
  , ""
  , "dfa EndsWith01 : Bin"
  , "  start state q0 0->q1 1->q0"
  , "  state q1 0->q1 1->q2"
  , "  accept state q2 0->q1 1->q0"
  , ""
  , "let R = regex Bin \"(0|1)*01\""
  , "assert equiv(EndsWith01, R)"
  , "assert accepts(EndsWith01, \"1001\")"
  , "assert rejects(EndsWith01, \"1010\")"
  ]

loadProjectConfig :: FilePath -> IO (Either String ProjectConfig)
loadProjectConfig root = do
  let tomlPath = root </> "tuskell.toml"
  exists <- doesFileExist tomlPath
  if not exists
    then return (Left ("No tuskell.toml found in '" ++ root ++ "'. Run 'tuskell new <name>' to create a project."))
    else do
      rawRes <- try (do s <- readFile tomlPath; _ <- evaluate (length s); return s) :: IO (Either IOException String)
      case rawRes of
        Left ex -> return (Left ("I/O error reading '" ++ tomlPath ++ "': " ++ show ex))
        Right content -> return (parseProjectConfig root content)

parseProjectConfig :: FilePath -> String -> Either String ProjectConfig
parseProjectConfig root content =
  let baseName = takeFileName (stripTrailingSlash root)
      initCfg  = defaultConfig root (if null baseName || baseName == "." then "tuskell-project" else baseName)
      ls       = zip [(1 :: Int)..] (lines content)
  in foldl step (Right initCfg) ls
  where
    step (Left err) _ = Left err
    step (Right cfg) (ln, raw) =
      let line = trim raw
      in if null line || "#" `isPrefixOf` line
           then Right cfg
           else case break (== '=') line of
             (kRaw, '=' : vRaw) ->
               let k = trim kRaw
               in case parseTomlValue (trim vRaw) of
                    Left err -> Left ("tuskell.toml line " ++ show ln ++ ": " ++ err)
                    Right v  -> applyKey ln k v cfg
             _ -> Left ("Invalid line " ++ show ln ++ " in tuskell.toml: " ++ raw)

    applyKey ln k v cfg = case k of
      "name"       -> Right (cfg { pcName = v })
      "entry"      -> validateRel ln k v (\p -> cfg { pcEntry = p })
      "tests_dir"  -> validateRel ln k v (\p -> cfg { pcTestsDir = p })
      "logs_dir"   -> validateRel ln k v (\p -> cfg { pcLogsDir = p })
      "images_dir" -> validateRel ln k v (\p -> cfg { pcImagesDir = p })
      _            -> Left ("tuskell.toml line " ++ show ln ++ ": unknown configuration key '" ++ k ++ "'")

    validateRel ln k v f
      | null v || isAbsolute v || ".." `elem` splitDirectories v =
          Left ("tuskell.toml line " ++ show ln ++ ": '" ++ k ++ "' must be a relative path inside the project")
      | otherwise = Right (f v)

isDefinitionDecl :: Decl -> Bool
isDefinitionDecl DAlphabet{} = True
isDefinitionDecl DMachine{}  = True
isDefinitionDecl DCFG{}      = True
isDefinitionDecl DPCP{}      = True
isDefinitionDecl DSAT{}      = True
isDefinitionDecl DLet{}      = True
isDefinitionDecl _           = False

resolveImports :: FilePath -> Program -> IO (Either String Program)
resolveImports srcPath decls =
  fmap fst <$> resolveImportsWithSeen srcPath S.empty decls

resolveImportsFromDir :: FilePath -> Program -> IO (Either String Program)
resolveImportsFromDir baseDir decls =
  fmap fst <$> resolveImportsFromDirWithSeen baseDir S.empty decls

resolveImportsWithSeen :: FilePath -> S.Set FilePath -> Program -> IO (Either String (Program, S.Set FilePath))
resolveImportsWithSeen srcPath seen decls = do
  canonRes <- try (canonicalizePath srcPath) :: IO (Either IOException FilePath)
  let canon = either (const srcPath) id canonRes
  resolveDecls True (takeDirectory canon) [canon] (S.insert canon seen) decls

resolveImportsFromDirWithSeen :: FilePath -> S.Set FilePath -> Program -> IO (Either String (Program, S.Set FilePath))
resolveImportsFromDirWithSeen baseDir seen decls = do
  canonRes <- try (canonicalizePath baseDir) :: IO (Either IOException FilePath)
  let dir = either (const baseDir) id canonRes
  resolveDecls True dir [] seen decls

resolveDecls :: Bool -> FilePath -> [FilePath] -> S.Set FilePath -> Program -> IO (Either String (Program, S.Set FilePath))
resolveDecls keepAll baseDir stack loaded decls = go loaded [] decls
  where
    go seen acc [] = return (Right (reverse acc, seen))
    go seen acc (DImport ln relPath : rest)
      | null (trim relPath) =
          return (Left ("Import error at line " ++ show ln ++ ": empty import path"))
      | otherwise = do
          let target = if isAbsolute relPath then relPath else baseDir </> relPath
          exists <- doesFileExist target
          if not exists
            then return (Left ("Import error at line " ++ show ln ++ ": file not found '" ++ relPath ++ "'"))
            else do
              canonRes <- try (canonicalizePath target) :: IO (Either IOException FilePath)
              case canonRes of
                Left ex ->
                  return (Left ("Import error at line " ++ show ln ++ ": cannot resolve '" ++ relPath ++ "': " ++ show ex))
                Right canon
                  | canon `elem` stack ->
                      return (Left ("Import cycle detected at line " ++ show ln ++ ": " ++ intercalate " -> " (reverse (canon : stack))))
                  | canon `S.member` seen ->
                      go seen acc rest
                  | otherwise -> do
                      srcRes <- try (do s <- readFile canon; _ <- evaluate (length s); return s) :: IO (Either IOException String)
                      case srcRes of
                        Left ex ->
                          return (Left ("Import error at line " ++ show ln ++ " reading '" ++ relPath ++ "': " ++ show ex))
                        Right src -> case tokenize src of
                          Left err ->
                            return (Left ("In imported file '" ++ relPath ++ "': " ++ err))
                          Right toks -> case parseProgram toks of
                            Left err ->
                              return (Left ("In imported file '" ++ relPath ++ "': " ++ err))
                            Right importedAst -> do
                              subRes <- resolveDecls False (takeDirectory canon) (canon : stack) (S.insert canon seen) importedAst
                              case subRes of
                                Left err -> return (Left err)
                                Right (importedDecls, seen') ->
                                  go seen' (reverse importedDecls ++ acc) rest
    go seen acc (d : rest)
      | keepAll || isDefinitionDecl d = go seen (d : acc) rest
      | otherwise                     = go seen acc rest

compileAndRunFile :: FilePath -> OutputPaths -> Bool -> Bool -> Bool -> IO Bool
compileAndRunFile srcPath outPaths dumpTokens dumpAST checkOnly = do
  srcRes <- try (do s <- readFile srcPath; _ <- evaluate (length s); return s) :: IO (Either IOException String)
  case srcRes of
    Left ex -> do
      hPutStrLn stderr ("I/O error reading '" ++ srcPath ++ "': " ++ show ex)
      return False
    Right src -> do
      putStrLn $ "=== Tuskell Compiler: " ++ srcPath ++ " ==="
      case tokenize src of
        Left err -> hPutStrLn stderr err >> return False
        Right tokens -> do
          when dumpTokens $ do
            putStrLn "--- TOKENS ---"
            mapM_ print tokens
          case parseProgram tokens of
            Left err -> hPutStrLn stderr err >> return False
            Right rawAst -> do
              impRes <- resolveImports srcPath rawAst
              case impRes of
                Left err -> hPutStrLn stderr err >> return False
                Right ast -> do
                  when dumpAST $ do
                    putStrLn "--- AST ---"
                    mapM_ print ast
                  let diags = checkProgram ast
                  mapM_ (putStrLn . formatDiagnostic) diags
                  if hasErrors diags
                    then do
                      hPutStrLn stderr "Compilation aborted due to semantic / type / undecidability errors."
                      return False
                    else if checkOnly
                      then do
                        putStrLn "Semantic, type & decidability checks passed with 0 errors."
                        return True
                      else do
                        evalRes <- try (evalProgramWithPaths outPaths ast) :: IO (Either IOException EvalResult)
                        case evalRes of
                          Left ex -> hPutStrLn stderr ("I/O error during execution: " ++ show ex) >> return False
                          Right res -> return (not (erFailed res))

runProject :: FilePath -> Bool -> IO Bool
runProject root checkOnly = do
  cfgRes <- loadProjectConfig root
  case cfgRes of
    Left err -> hPutStrLn stderr err >> return False
    Right cfg -> do
      let entryPath = pcRoot cfg </> pcEntry cfg
          outPaths  = OutputPaths
            { opLogDir   = pcRoot cfg </> pcLogsDir cfg
            , opImageDir = pcRoot cfg </> pcImagesDir cfg
            }
      compileAndRunFile entryPath outPaths False False checkOnly

testProject :: FilePath -> IO Bool
testProject root = do
  cfgRes <- loadProjectConfig root
  case cfgRes of
    Left err -> hPutStrLn stderr err >> return False
    Right cfg -> do
      let testsPath = pcRoot cfg </> pcTestsDir cfg
      exists <- doesDirectoryExist testsPath
      if not exists
        then do
          hPutStrLn stderr ("Tests directory not found: " ++ testsPath)
          return False
        else do
          entries <- sort <$> listDirectory testsPath
          let tskFiles = [ testsPath </> f | f <- entries, takeExtension f == ".tsk" ]
          if null tskFiles
            then do
              putStrLn $ "No .tsk test files found in " ++ testsPath
              return True
            else do
              putStrLn $ "=== Running " ++ show (length tskFiles) ++ " Tuskell test file(s) in " ++ pcName cfg ++ " ==="
              results <- mapM (runOneTest cfg) tskFiles
              let passed = length (filter id results)
                  failed = length results - passed
              putStrLn $ "\nProject tests: " ++ show passed ++ " passed, " ++ show failed ++ " failed."
              return (failed == 0)
  where
    runOneTest cfg f = do
      let name = takeBaseName f
          outPaths = OutputPaths
            { opLogDir   = pcRoot cfg </> pcLogsDir cfg </> "tests" </> name
            , opImageDir = pcRoot cfg </> pcImagesDir cfg </> "tests" </> name
            }
      ok <- compileAndRunFile f outPaths False False False
      putStrLn $ (if ok then "[PASS] " else "[FAIL] ") ++ f
      return ok

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

parseTomlValue :: String -> Either String String
parseTomlValue ('"' : rest) = goDouble rest ""
  where
    goDouble [] _ = Left "unterminated double-quoted string"
    goDouble ('\\' : []) _ = Left "unterminated escape sequence in string"
    goDouble ('\\' : c : cs) acc = case c of
      'b'  -> goDouble cs ('\b' : acc)
      'f'  -> goDouble cs ('\f' : acc)
      'n'  -> goDouble cs ('\n' : acc)
      'r'  -> goDouble cs ('\r' : acc)
      't'  -> goDouble cs ('\t' : acc)
      '"'  -> goDouble cs ('"'  : acc)
      '\\' -> goDouble cs ('\\' : acc)
      _    -> Left ("unsupported escape sequence '\\" ++ [c] ++ "' in string")
    goDouble ('"' : cs) acc = checkTrailing (trim cs) (reverse acc)
    goDouble (c : cs) acc   = goDouble cs (c : acc)
parseTomlValue ('\'' : rest) = case break (== '\'') rest of
  (_, [])          -> Left "unterminated single-quoted string"
  (val, '\'' : cs) -> checkTrailing (trim cs) val
  _                -> Left "unterminated single-quoted string"
parseTomlValue s = Right (trim (stripBareComment s))
  where
    stripBareComment [] = []
    stripBareComment (c : '#' : _) | isSpace c = []
    stripBareComment (c : cs) = c : stripBareComment cs

checkTrailing :: String -> String -> Either String String
checkTrailing "" val = Right val
checkTrailing ('#' : _) val = Right val
checkTrailing extra _ = Left ("unexpected trailing characters after string: " ++ extra)

stripTrailingSlash :: FilePath -> FilePath
stripTrailingSlash p =
  let rev = dropWhile (\c -> c == '/' || c == '\\') (reverse p)
  in if null rev then p else reverse rev
