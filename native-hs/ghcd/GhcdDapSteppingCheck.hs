-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Acceptance check for DAP no-op stepping and the scope reference range
-- (tests\/foundation\/test_unified_w179_ghcd_dap_triad.py).
-- See Note [Slice 22 no-op steps and scope reference range] in
-- "GhcdDapEngine".
module Main (main) where

import System.Exit (exitFailure, exitSuccess)

import GhcdDapEngine
import GhcdDapJson (Json (..))

-- | A fiber with the given frames and no registers.
fiberWith :: [DapFrame] -> ModelFiber
fiberWith frs = ModelFiber
  { fiberLabel = "fib", fiberMask = Unmasked, fiberBlockedOn = Nothing
  , fiberFrames = frs, fiberDemandChain = [], fiberRegs = [] }

frame :: Int -> DapFrame
frame n = DapFrame ("f" ++ show n) ActiveFrame "p" 1 3 Nothing

-- | Thread 1 with an empty stack (every line step is a no-op).
emptySess :: Session
emptySess = addThread emptySession 1 (fiberWith [])

-- | Thread 1 with @n@ frames.
deepSess :: Int -> Session
deepSess n = addThread emptySession 1 (fiberWith (map frame [1 .. n]))

journalDepth :: Session -> Int
journalDepth = length . sessJournal

steppedFalse, steppedTrue :: DapResponse
steppedFalse = RespOk (JObj [("stepped", JBool False)])
steppedTrue = RespOk (JObj [("stepped", JBool True)])

isErr :: DapResponse -> Bool
isErr (RespError _) = True
isErr _ = False

scopeRefs :: DapResponse -> [Integer]
scopeRefs (RespOk (JObj [("scopes", JArr ss)])) =
  [ n | JObj kv <- ss, Just (JNum n) <- [lookup "variablesReference" kv] ]
scopeRefs _ = []

cases :: [(String, Bool)]
cases =
  [ -- Regression: the exact pre-fix failure (no-op step journalled).
    ( "noop-next-does-not-journal"
    , journalDepth (fst (dispatch emptySess (ReqNext 1))) == 0 )
  , ( "noop-stepin-does-not-journal"
    , journalDepth (fst (dispatch emptySess (ReqStepIn 1))) == 0 )
  , ( "noop-stepout-does-not-journal"
    , journalDepth (fst (dispatch emptySess (ReqStepOut 1))) == 0 )
  , ( "noop-step-session-byte-identical"
    , fst (dispatch emptySess (ReqNext 1)) == emptySess )
  , ( "noop-step-answers-stepped-false"
    , snd (dispatch emptySess (ReqNext 1)) == steppedFalse )
  , ( "noop-stepback-after-noop-refuses"
    , isErr (snd (dispatch (fst (dispatch emptySess (ReqNext 1))) ReqStepBack)) )
    -- Positive: real steps still journal and report stepped:true.
  , ( "real-next-journals-once"
    , let (s', r) = dispatch (deepSess 2) (ReqNext 1)
      in journalDepth s' == 1 && r == steppedTrue )
  , ( "real-stepout-journals-once"
    , let (s', r) = dispatch (deepSess 2) (ReqStepOut 1)
      in journalDepth s' == 1 && r == steppedTrue )
  , ( "real-step-then-stepback-restores"
    , let (s1, _) = dispatch (deepSess 2) (ReqStepOut 1)
          (s2, r2) = dispatch s1 ReqStepBack
      in journalDepth s2 == 0 && not (isErr r2) )
  , ( "scopes-at-max-frame-resolves"
    , let r = snd (dispatch (deepSess maxScopedFrame) (ReqScopes 1 maxScopedFrame))
      in length (scopeRefs r) == 2 )
  , ( "scopes-locals-ref-unambiguous"
    , scopeRefs (snd (dispatch (deepSess 3) (ReqScopes 1 2))) == [1002, 1502] )
    -- Negative: out-of-range frames fail closed, session untouched.
  , ( "neg-scopes-over-max-refused"
    , isErr (snd (dispatch (deepSess (maxScopedFrame + 1))
                    (ReqScopes 1 (maxScopedFrame + 1)))) )
  , ( "neg-scopes-over-max-names-range"
    , snd (dispatch (deepSess (maxScopedFrame + 1))
                    (ReqScopes 1 (maxScopedFrame + 1)))
      == RespError "frame 501 exceeds variablesReference range (max 500)" )
  , ( "neg-scopes-over-max-session-untouched"
    , let s = deepSess (maxScopedFrame + 1)
      in fst (dispatch s (ReqScopes 1 (maxScopedFrame + 1))) == s )
  , ( "neg-scopes-unknown-frame-still-refused"
    , isErr (snd (dispatch (deepSess 2) (ReqScopes 1 3))) )
  , ( "neg-scopes-zero-frame-refused"
    , isErr (snd (dispatch (deepSess 2) (ReqScopes 1 0))) )
  ]

main :: IO ()
main = do
  results <- mapM run cases
  let failures = length (filter not results)
  putStrLn ("GhcdDapSteppingCheck: checks: " ++ show (length cases))
  putStrLn ("GhcdDapSteppingCheck: failures: " ++ show failures)
  if failures == 0 then exitSuccess else exitFailure
  where
    run (label, ok) = do
      putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ label)
      return ok
