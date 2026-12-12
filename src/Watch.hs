module Watch
  ( watchFile
  ) where

import AST (sanitizeDisplay)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forever)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Set as S
import Data.Time.Clock (UTCTime)
import System.Directory (doesFileExist, getModificationTime, makeAbsolute)
import System.IO (hFlush, hPutStrLn, stderr, stdout)

import Project (compileAndRunFileWithObserver)
import Eval (flatOutputPaths)

-- | Modification time of a file, or Nothing if it is missing/unreadable.
mtimeOf :: FilePath -> IO (Maybe UTCTime)
mtimeOf f = do
  exists <- doesFileExist f
  if not exists
    then return Nothing
    else do
      r <- try (getModificationTime f) :: IO (Either IOException UTCTime)
      return (either (const Nothing) Just r)

pollIntervalMicros :: Int
pollIntervalMicros = 300 * 1000

-- | Watch a single .tsk file and its transitive imports, re-running the
-- static checker (never executing) whenever any of them change on disk.
--
-- Dependencies are discovered by the compiler's real import resolver via an
-- observer callback, so exactly the files the language semantics considers
-- are tracked — including imports written without whitespace or with escape
-- sequences, and paths of imports that do not exist yet, so creating a
-- missing file is detected as a change (recovery). Only source files in the
-- import closure are polled; compiler output files (.log/.dot/.png) are
-- never watched. Blocks forever; intended for editor background tasks.
watchFile :: FilePath -> IO ()
watchFile entry = do
  absEntry <- makeAbsolute entry
  hPutStrLn stderr ("tuskell watch: watching " ++ sanitizeDisplay absEntry ++ " (Ctrl+C to stop)")
  forever (checkOnce absEntry)
  where
    checkOnce absEntry = do
      snapRef <- newIORef []
      let observe p = do
            -- Record the mtime before the resolver reads the file, so an
            -- edit racing this check round is still detected afterwards.
            mt <- mtimeOf p
            modifyIORef' snapRef ((p, mt) :)
      entryMt <- mtimeOf absEntry
      putStrLn (">>> tuskell watch: checking " ++ sanitizeDisplay absEntry)
      hFlush stdout
      exists <- doesFileExist absEntry
      ok <- if not exists
        then do
          hPutStrLn stderr (sanitizeDisplay absEntry ++ ":1:1: [ERROR] file not found")
          return False
        else compileAndRunFileWithObserver observe absEntry (flatOutputPaths "out") False False True
      putStrLn (if ok
                  then "<<< tuskell watch: check complete, no errors"
                  else "<<< tuskell watch: check complete, errors found")
      hFlush stdout
      depSnap <- readIORef snapRef
      let snap0 = S.toAscList (S.fromList ((absEntry, entryMt) : depSnap))
      waitForChange snap0
    waitForChange snap0 = do
      threadDelay pollIntervalMicros
      snap' <- mapM (\(p, _) -> do mt <- mtimeOf p; return (p, mt)) snap0
      if snap' == snap0 then waitForChange snap0 else return ()
