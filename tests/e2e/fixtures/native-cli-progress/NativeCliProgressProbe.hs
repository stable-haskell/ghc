-- SPDX-License-Identifier: Apache-2.0
-- Test-only pipe gates around the actual CLI announcer; no compiler pipeline.
module NativeCliProgressProbe (main) where

import Control.Exception (IOException, try)
import qualified Main as Cli (announceProgress)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hClose, hFlush, hPutStrLn, stderr, stdout)

compiling, linking :: String
compiling = "Compiling Main.hs"
linking = "Linking Main.jar"

gate :: IO ()
gate = do
  released <- try getLine :: IO (Either IOException String)
  case released of
    Right "release" -> return ()
    _ -> hPutStrLn stderr "gate closed" >> exitWith (ExitFailure 7)

stages :: (String -> IO ()) -> IO ()
stages announce = do
  announce compiling
  gate
  announce linking
  gate

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["announced"] -> stages Cli.announceProgress
    -- The old callback is a behavioral control, not an old-CLI acceptance run.
    ["unflushed-control"] -> do
      putStrLn compiling
      hPutStrLn stderr "control reached gate"
      hFlush stderr
      gate
      putStrLn linking
    ["closed-stdout"] -> do
      hClose stdout
      result <- try (Cli.announceProgress compiling) :: IO (Either IOException ())
      case result of
        Left _ -> hPutStrLn stderr "announcement IO error" >> exitWith (ExitFailure 7)
        Right () -> exitWith (ExitFailure 8)
    _ -> hPutStrLn stderr "unknown probe mode" >> exitWith (ExitFailure 2)
