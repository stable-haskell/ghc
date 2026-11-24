-- SPDX-License-Identifier: Apache-2.0
-- | Bounded subprocess execution: wall-clock timeout with process
-- termination, strict stdout\/stderr capture. No external @timeout@ binary
-- (absent on macOS) and no network use.
module StackageProcess
  ( ProcResult (..)
  , runBounded
  ) where

import Control.Concurrent
  ( forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay
  , tryReadMVar
  )
import Control.Exception (SomeException, try)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO (hGetContents)
import System.Process
  ( CreateProcess (..), StdStream (..), createProcess, proc
  , terminateProcess, waitForProcess
  )

data ProcResult = ProcResult
  { prExit :: ExitCode
  , prStdout :: String
  , prStderr :: String
  , prTimedOut :: Bool
  } deriving (Eq, Show)

-- | Run a command with a wall-clock bound (seconds). On timeout the process
-- is terminated and @prTimedOut@ is set. Both pipes drain on their own
-- threads: a child writing more than a pipe buffer to stderr can no longer
-- deadlock the parent while stdout stays open. Requires @-threaded@ so a
-- thread blocked in a read neither starves its sibling drain nor the
-- watchdog timer.
runBounded :: Int -> FilePath -> [String] -> Maybe FilePath -> [(String, String)] -> IO ProcResult
runBounded secs cmd args mCwd extraEnv = do
  r <- try runIt
  case r of
    Right pr -> return pr
    Left e -> return (ProcResult (ExitFailure 127) "" (show (e :: SomeException)) False)
  where
    runIt = do
      parent <- getEnvironment
      let merged =
            foldl' (\m (k, v) -> (k, v) : filter ((/= k) . fst) m) parent extraEnv
          cp =
            (proc cmd args)
              { std_out = CreatePipe
              , std_err = CreatePipe
              , cwd = mCwd
              , env = Just merged
              }
      (_, Just hOut, Just hErr, ph) <- createProcess cp
      outVar <- newEmptyMVar
      errVar <- newEmptyMVar
      _ <- forkIO (drainInto hOut outVar)
      _ <- forkIO (drainInto hErr errVar)
      fired <- newEmptyMVar
      timer <- forkIO $ do
        threadDelay (secs * 1000000)
        putMVar fired ()
        terminateProcess ph
      code <- waitForProcess ph
      killThread timer
      out <- takeMVar outVar
      err <- takeMVar errVar
      wasTimeout <- case code of
        ExitSuccess -> return False
        _ -> do
          r <- tryReadMVar fired
          return (r == Just ())
      return (ProcResult code out err wasTimeout)
    drainInto h v = do
      r <- try (do s <- hGetContents h; length s `seq` return s) :: IO (Either SomeException String)
      case r of
        Right s -> putMVar v s
        Left _ -> putMVar v ""
