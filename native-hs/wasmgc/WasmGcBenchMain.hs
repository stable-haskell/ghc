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

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'jsonString' threads (@++@) through every row field and 'joinComma'
-- copies the left spine per element (O(N^2) over the row list). The
-- B3 twins ('jsonStringB3', 'joinCommaB3', 'rowJsonB3') thread a
-- 'ShowS' difference list through one left-to-right pass, so the JSON
-- output renders in O(N) with byte-identical bytes
-- (See Note [B3 WasmGC Runner Perf]).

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

-- | B3 twin of 'jsonString': a 'ShowS' difference list, byte-identical
-- output in one pass (See Note [B3 WasmGC Runner Perf]).
jsonStringB3 :: String -> ShowS
jsonStringB3 text = showChar '"' . go text . showChar '"'
  where
    go :: String -> ShowS
    go [] = id
    go ('"' : rest) = showString "\\\"" . go rest
    go ('\\' : rest) = showString "\\\\" . go rest
    go ('\n' : rest) = showString "\\n" . go rest
    go (c : rest) = showChar c . go rest

-- | B3 twin of the local 'joinComma': one 'ShowS' pass, byte-identical
-- output (See Note [B3 WasmGC Runner Perf]).
joinCommaB3 :: [ShowS] -> ShowS
joinCommaB3 [] = id
joinCommaB3 [x] = x
joinCommaB3 (x : xs) = x . showChar ',' . joinCommaB3 xs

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

-- | B3 twin of 'rowJson': a 'ShowS' difference list, byte-identical
-- output in one pass (See Note [B3 WasmGC Runner Perf]).
rowJsonB3 :: Row -> ShowS
rowJsonB3 row =
  showString "{\"kernel\":"
    . jsonStringB3 (rowKernel row)
    . showString ",\"opt_passes\":"
    . shows (rowPasses row)
    . showString ",\"ok\":"
    . showString (if rowOk row then "true" else "false")
    . showString ",\"values\":"
    . shows (rowValues row)
    . showString ",\"bytes\":"
    . shows (rowBytes row)
    . showString ",\"peak_depth\":"
    . shows (rowPeak row)
    . showString ",\"allocs\":"
    . shows (rowAllocs row)
    . showString ",\"forces\":"
    . shows (rowForces row)
    . showString ",\"tail_calls\":"
    . shows (rowTails row)
    . showString ",\"steps\":"
    . shows (rowSteps row)
    . showString ",\"stdout\":"
    . jsonStringB3 (rowStdout row)
    . showString ",\"execution_mode\":\"wasmgc-sim-oracle\""
    . (if rowOk row then id else showString ",\"error\":" . jsonStringB3 (rowError row))
    . showChar '}'

-- | B3 row-list rendering for the @--json-out@ path: one pass,
-- byte-identical to the legacy @joinComma@ framing
-- (See Note [B3 WasmGC Runner Perf]).
rowsJsonB3 :: [Row] -> String
rowsJsonB3 rows = (showChar '[' . joinCommaB3 (map rowJsonB3 rows) . showString "]\n") ""

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> hPutStrLn stderr ("wasmgc-bench-runner: " ++ err) >> exitFailure
    -- @--list-kernels@ is a pure listing contract: print the kernel
    -- names and exit 0 without preparing any kernel, so listing stays
    -- green (and tool-free) even if a kernel fails preparation.
    Right opts
      | optList opts -> mapM_ (putStrLn . bkName) benchCorpus
      | otherwise -> do
          let rows = [runRow kern passes | kern <- benchCorpus, passes <- [0, 6]]
          mapM_ printRow rows
          when (optComparison opts) (printComparison rows)
          case optJsonOut opts of
            Nothing -> return ()
            Just path -> writeFile path (rowsJsonB3 rows)
          when (any (not . rowOk) rows) exitFailure
