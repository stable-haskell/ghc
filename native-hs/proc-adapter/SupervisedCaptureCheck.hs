-- SPDX-License-Identifier: Apache-2.0
-- | Narrow bounded checks for 'SupervisedCapture' (base + unix only).
--
-- Refusal-path checks only: every vector must spawn nothing (a bad
-- supervisor path, bad caps, or a bad adapter bound refuses before
-- any fork). A live supervised run needs the built C supervisor plus
-- a trusted tool and belongs to a sandboxed runtime leg, never to
-- this module check.
--
-- Usage: @SupervisedCaptureCheck@ exits non-zero on any unexpected
-- verdict.
--
-- Toolchain: pinned GHC 9.14, @ghc --make -Wall -Werror -threaded@,
-- deps base + unix only.
module Main where

import Capture (CaptureFailure (..))
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , runCaptured
  )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | A well-formed request shape with a relative supervisor path: the
-- only defect is the path, so refusal must name it and spawn
-- nothing.
baseRequest :: SupervisedRequest
baseRequest =
  SupervisedRequest
    { srSupervisor = "relative/supervisor"
    , srTool = "/bin/echo"
    , srToolArgs = ["hi"]
    , srTimeoutSecs = 5
    , srCpuSecs = 0
    , srAdapterSecs = 30
    }

-- | Well-formed caps: small enough to be refusal-exempt on their own.
goodCaps :: CaptureCaps
goodCaps = CaptureCaps 1024 4096 1024 4096

-- | True when the outcome refused without spawning: process refusal
-- plus both drains 'Left' carrying a reason (no bytes fabricated).
isCleanRefusal :: CapturedOutcome -> Bool
isCleanRefusal out = case (coProc out, coStdout out, coStderr out) of
  (ProcRefused _, Left (CaptureFailure _ r1), Left (CaptureFailure _ r2)) ->
    not (null r1) && not (null r2)
  _ -> False

check :: String -> IO Bool -> IO Bool
check name action = do
  ok <- action
  if ok then return True else hPutStrLn stderr ("FAIL: " ++ name) >> return False

-- | Relative supervisor path refuses before any fork.
relativeSupervisor :: IO Bool
relativeSupervisor = do
  out <- runCaptured baseRequest goodCaps
  return (isCleanRefusal out)

-- | Zero cap refuses before any fork.
zeroCap :: IO Bool
zeroCap = do
  out <- runCaptured baseRequest goodCaps {capStdout = 0}
  return (isCleanRefusal out)

-- | Over-max drain bound refuses before any fork.
hugeDrain :: IO Bool
hugeDrain = do
  out <- runCaptured baseRequest goodCaps {drainStderr = maxBound}
  return (isCleanRefusal out)

-- | Sub-second adapter bound refuses before any fork (whole-second
-- granularity keeps poll accounting exact).
subSecondAdapter :: IO Bool
subSecondAdapter = do
  out <- runCaptured baseRequest {srAdapterSecs = 0.5} goodCaps
  return (isCleanRefusal out)

-- | Over-cap adapter bound refuses before any fork.
overCapAdapter :: IO Bool
overCapAdapter = do
  out <- runCaptured baseRequest {srAdapterSecs = 7200} goodCaps
  return (isCleanRefusal out)

-- | Non-finite adapter bound refuses before any fork.
infiniteAdapter :: IO Bool
infiniteAdapter = do
  out <- runCaptured baseRequest {srAdapterSecs = 1 / 0} goodCaps
  return (isCleanRefusal out)

-- | NUL-bearing tool path refuses via the frozen argv builder.
nulTool :: IO Bool
nulTool = do
  out <- runCaptured baseRequest {srSupervisor = "/bin/true", srTool = "/bin/ec\0ho"} goodCaps
  return (isCleanRefusal out)

main :: IO ()
main = do
  results <-
    sequence
      [ check "relative supervisor refuses without spawn" relativeSupervisor
      , check "zero cap refuses without spawn" zeroCap
      , check "over-max drain refuses without spawn" hugeDrain
      , check "sub-second adapter bound refuses" subSecondAdapter
      , check "over-cap adapter bound refuses" overCapAdapter
      , check "non-finite adapter bound refuses" infiniteAdapter
      , check "NUL tool path refuses" nulTool
      ]
  if and results then return () else exitFailure
