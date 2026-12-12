module Watch
  ( scanImports
  , importPathsInSource
  , watchFile
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forever)
import Data.Char (isSpace)
import qualified Data.Set as S
import Data.Time.Clock (UTCTime)
import System.Directory (canonicalizePath, doesFileExist, getModificationTime)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (hFlush, hPutStrLn, stderr, stdout)

import Project (compileAndRunFile)
import Eval (flatOutputPaths)

-- | Extract import paths from source text, tolerating lex/parse errors.
-- Only lines whose first token is @import "path"@ count; comment lines
-- (@//@ or @#@) are ignored. This is intentionally a lightweight textual
-- scan: watch mode must still track dependencies of files that do not
-- currently compile, and must keep tracking paths of missing imports so
-- that creating the file later is detected as a change.
importPathsInSource :: String -> [FilePath]
importPathsInSource src =
  [ p | l <- lines src
      , let t = dropWhile isSpace l
      , not ("//" `isPrefix` t)
      , not ("#" `isPrefix` t)
      , Just p <- [matchImport t]
  ]
  where
    isPrefix pre t = take (length pre) t == pre
    matchImport t =
      case stripPrefixWord "import" t of
        Just rest -> readQuoted (dropWhile isSpace rest)
        Nothing   -> Nothing
    stripPrefixWord w t
      | take (length w) t == w &&
        (length t == length w || isSpace (t !! length w)) =
          Just (drop (length w) t)
      | otherwise = Nothing
    readQuoted ('"' : cs) =
      let (p, rest) = break (== '"') cs
      in case rest of
           '"' : _ -> Just p
           _       -> Nothing
    readQuoted _ = Nothing

canon :: FilePath -> IO FilePath
canon p = do
  r <- try (canonicalizePath p) :: IO (Either IOException FilePath)
  return (either (const p) id r)

-- | Transitive closure of imported files starting at the entry file,
-- as canonicalized absolute paths. Includes the entry file itself and
-- paths of imports that do not exist (yet), so recovery is detected.
scanImports :: FilePath -> IO (S.Set FilePath)
scanImports entry = do
  canonEntry <- canon entry
  go S.empty [canonEntry]
  where
    go seen [] = return seen
    go seen (f : rest)
      | f `S.member` seen = go seen rest
      | otherwise = do
          srcRes <- try (readFile f) :: IO (Either IOException String)
          case srcRes of
            Left _ -> go (S.insert f seen) rest
            Right src -> do
              let dir = takeDirectory f
                  rels = importPathsInSource src
              targets <- mapM (\rel -> canon (if isAbsolute rel then rel else dir </> rel)) rels
              go (S.insert f seen) (targets ++ rest)

snapshot :: S.Set FilePath -> IO [(FilePath, Maybe UTCTime)]
snapshot files = mapM stat (S.toAscList files)
  where
    stat f = do
      exists <- doesFileExist f
      if not exists
        then return (f, Nothing)
        else do
          r <- try (getModificationTime f) :: IO (Either IOException UTCTime)
          return (f, either (const Nothing) Just r)

pollIntervalMicros :: Int
pollIntervalMicros = 300 * 1000

-- | Watch a single .tsk file and its transitive imports, re-running the
-- static checker (never executing) whenever any of them change on disk.
-- Only source files in the import closure are polled, so compiler output
-- files (.log/.dot/.png) are never watched. Blocks forever; intended for
-- editor background tasks.
watchFile :: FilePath -> IO ()
watchFile entry = do
  canonEntry <- canon entry
  hPutStrLn stderr ("tuskell watch: watching " ++ canonEntry ++ " (Ctrl+C to stop)")
  forever (checkOnce canonEntry)
  where
    checkOnce canonEntry = do
      files <- scanImports canonEntry
      snap0 <- snapshot files
      putStrLn (">>> tuskell watch: checking " ++ canonEntry)
      hFlush stdout
      exists <- doesFileExist canonEntry
      ok <- if not exists
        then do
          hPutStrLn stderr (canonEntry ++ ":1:1: [ERROR] file not found")
          return False
        else compileAndRunFile canonEntry (flatOutputPaths "out") False False True
      putStrLn (if ok
                  then "<<< tuskell watch: check complete, no errors"
                  else "<<< tuskell watch: check complete, errors found")
      hFlush stdout
      waitForChange files snap0
    waitForChange files snap0 = do
      threadDelay pollIntervalMicros
      snap' <- snapshot files
      if snap' == snap0 then waitForChange files snap0 else return ()
