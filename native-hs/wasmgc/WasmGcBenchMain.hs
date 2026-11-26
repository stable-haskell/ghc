-- SPDX-License-Identifier: Apache-2.0
-- | @wasmgc-bench-runner@: differential benchmark driver for the 15
-- phase-2 kernels at 0-pass and 6-pass 'MstgOpt'.
--
-- @wasmgc-bench-runner [--opt-comparison] [--list-kernels] [--json-out PATH]@
--
-- Every kernel row stamps @execution_mode: wasmgc-sim-oracle@: all
-- telemetry is simulated (peak frames, allocations, forces,
-- tail-call counts, WASI stdout), never a live V8\/wasmtime
-- wall-clock measurement.
module Main where

import Control.Monad (forM_, when)
import qualified Data.ByteString as B
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import WasmGcBenchCorpus (BenchKernel (..), benchCorpus)
import WasmGcBenchRun (Prepared (..), prepareKernel)
import WasmGcPhase2Sim (Phase2Outcome (..))

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

data Options = Options
  { optComparison :: Bool
  , optList :: Bool
  , optJsonOut :: Maybe FilePath
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options False False Nothing

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    go opts ("--opt-comparison" : rest) = go (opts {optComparison = True}) rest
    go opts ("--list-kernels" : rest) = go (opts {optList = True}) rest
    go opts ("--json-out" : path : rest) = case optJsonOut opts of
      Just _ -> Left "at most one --json-out path"
      Nothing -> go (opts {optJsonOut = Just path}) rest
    go _ (flag : _)
      | take 1 flag == "-" = Left ("unknown flag: " ++ flag)
    go _ (extra : _) = Left ("unexpected argument: " ++ extra)

-- ---------------------------------------------------------------------------
-- Rows
-- ---------------------------------------------------------------------------

data Row = Row
  { rowKernel :: String
  , rowPasses :: Int
  , rowOk :: Bool
  , rowValues :: [Integer]
  , rowBytes :: Int
  , rowPeak :: Int
  , rowAllocs :: Int
  , rowForces :: Int
  , rowTails :: Int
  , rowSteps :: Int
  , rowStdout :: String
  , rowError :: String
  } deriving (Eq, Show)

runRow :: BenchKernel -> Int -> Row
runRow kern passes = case prepareKernel kern passes of
  Left err ->
    Row (bkName kern) passes False [] 0 0 0 0 0 0 "" err
  Right prep ->
    let out = prepOutcome prep
     in Row
          (bkName kern)
          passes
          True
          (poValues out)
          (B.length (prepBytes prep))
          (poPeakDepth out)
          (poAllocs out)
          (poForces out)
          (poTailCalls out + poTailCallRefs out)
          (poSteps out)
          (poStdout out)
          ""

printRow :: Row -> IO ()
printRow row =
  putStrLn
    ( rowKernel row
        ++ " opt"
        ++ show (rowPasses row)
        ++ " values="
        ++ show (rowValues row)
        ++ " bytes="
        ++ show (rowBytes row)
        ++ " peak="
        ++ show (rowPeak row)
        ++ " allocs="
        ++ show (rowAllocs row)
        ++ " forces="
        ++ show (rowForces row)
        ++ " tails="
        ++ show (rowTails row)
        ++ " steps="
        ++ show (rowSteps row)
        ++ (if rowOk row then " OK" else " FAIL " ++ rowError row)
    )

-- | @--opt-comparison@: per-kernel 0-pass versus 6-pass code size and
-- allocation deltas.
printComparison :: [Row] -> IO ()
printComparison rows = do
  putStrLn "kernel opt0_bytes opt6_bytes opt0_allocs opt6_allocs"
  forM_ benchCorpus $ \kern -> do
    let at n = case [r | r <- rows, rowKernel r == bkName kern, rowPasses r == n] of
          [r] -> r
          _ -> Row (bkName kern) n False [] 0 0 0 0 0 0 "" "missing"
    putStrLn
      ( bkName kern
          ++ " "
          ++ show (rowBytes (at 0))
          ++ " "
          ++ show (rowBytes (at 6))
          ++ " "
          ++ show (rowAllocs (at 0))
          ++ " "
          ++ show (rowAllocs (at 6))
      )

-- ---------------------------------------------------------------------------
-- JSON
-- ---------------------------------------------------------------------------

jsonString :: String -> String
jsonString text = "\"" ++ concatMap esc text ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc c = [c]

rowJson :: Row -> String
rowJson row =
  "{"
    ++ "\"kernel\":"
    ++ jsonString (rowKernel row)
    ++ ",\"opt_passes\":"
    ++ show (rowPasses row)
    ++ ",\"ok\":"
    ++ (if rowOk row then "true" else "false")
    ++ ",\"values\":"
    ++ show (rowValues row)
    ++ ",\"bytes\":"
    ++ show (rowBytes row)
    ++ ",\"peak_depth\":"
    ++ show (rowPeak row)
    ++ ",\"allocs\":"
    ++ show (rowAllocs row)
    ++ ",\"forces\":"
    ++ show (rowForces row)
    ++ ",\"tail_calls\":"
    ++ show (rowTails row)
    ++ ",\"steps\":"
    ++ show (rowSteps row)
    ++ ",\"stdout\":"
    ++ jsonString (rowStdout row)
    ++ ",\"execution_mode\":\"wasmgc-sim-oracle\""
    ++ (if rowOk row then "" else ",\"error\":" ++ jsonString (rowError row))
    ++ "}"

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> hPutStrLn stderr ("wasmgc-bench-runner: " ++ err) >> exitFailure
    Right opts -> do
      when (optList opts) (mapM_ (putStrLn . bkName) benchCorpus)
      let rows = [runRow kern passes | kern <- benchCorpus, passes <- [0, 6]]
      mapM_ printRow rows
      when (optComparison opts) (printComparison rows)
      case optJsonOut opts of
        Nothing -> return ()
        Just path -> writeFile path ("[" ++ joinComma (map rowJson rows) ++ "]\n")
      when (any (not . rowOk) rows) exitFailure
  where
    joinComma [] = ""
    joinComma [x] = x
    joinComma (x : xs) = x ++ "," ++ joinComma xs
