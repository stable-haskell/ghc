-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Pure checks for bounded diagnostics on supervisor refusals.
module BootValidatorDiagCheck (main) where

import BootValidatorRun (RunRefusal (..), refusalDiagnostic)
import Capture (CaptureFailure (..), DrainOutcome (..))
import Data.Word (Word8)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

completeDrain :: [Word8] -> DrainOutcome
completeDrain kept = DrainOutcome
  { doKept = kept
  , doTotal = length kept
  , doCapped = False
  , doDrained = 0
  , doEOF = True
  , doHitDrainBound = False
  }

check :: String -> Bool -> IO Bool
check label ok = do
  hPutStrLn stderr ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

main :: IO ()
main = do
  let refusal = "supervisor refused: protocol failure"
      full text = Right (completeDrain (map (fromIntegral . fromEnum) text))
      incomplete = Right ((completeDrain [65]) { doEOF = False })
      capped = Right ((completeDrain [65]) { doCapped = True, doDrained = 1, doTotal = 2 })
      bounded = refusalDiagnostic (replicate 300 'r') (full (replicate 1000 'x'))
      results = sequence
        [ check "complete strict stderr augments but preserves refusal" $
            refusalDiagnostic "protocol failure" (full "child failed\n")
              == RunExecutor "supervisor refused: protocol failure; stderr=\"child failed\\n\""
        , check "empty stderr keeps generic refusal" $
            refusalDiagnostic "protocol failure" (full "")
              == RunExecutor refusal
        , check "unavailable stderr keeps generic refusal" $
            refusalDiagnostic "protocol failure" (Left (CaptureFailure (completeDrain []) "drain failed"))
              == RunExecutor refusal
        , check "no-EOF stderr is not exposed" $
            refusalDiagnostic "protocol failure" incomplete == RunExecutor refusal
        , check "capped stderr is not exposed" $
            refusalDiagnostic "protocol failure" capped == RunExecutor refusal
        , check "malformed UTF-8 stderr is not exposed" $
            refusalDiagnostic "protocol failure" (Right (completeDrain [0xC0, 0xAF]))
              == RunExecutor refusal
        , check "control characters are escaped" $
            refusalDiagnostic "protocol failure" (full "a\NUL\&b\n\"c")
              == RunExecutor "supervisor refused: protocol failure; stderr=\"a\\u{0}b\\n\\\"c\""
        , check "refusal text and context remain bounded" $
            case bounded of
              RunExecutor message -> length message <= 544
              _ -> False
        ]
  if and results
    then hPutStrLn stderr "BootValidatorDiagCheck: 8 checks passed"
    else exitFailure
