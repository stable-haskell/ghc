-- SPDX-License-Identifier: Apache-2.0
-- | Triad for DAP source-location mapping + pause gating + invalid-id
-- refusal: regression (gate paused unknown threads, frames carried no
-- structured source), positive (valid pause/step cycle, source/column
-- and breakpoint source render), negative (bad thread/frame ids and
-- missing source refuse deterministically, state untouched).
-- See Note [DAP source-location mapping] in GhcdDapEngine.
module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import DapRuntimeGate
import GhcdDapEngine
import GhcdDapJson (Json (..))
isErr :: DapResponse -> Bool
isErr (RespError _) = True
isErr _ = False

field :: String -> Json -> Maybe Json
field k (JObj kvs) = lookup k kvs
field _ _ = Nothing

framesOf :: DapResponse -> [Json]
framesOf (RespOk j) = case field "stackFrames" j of
  Just (JArr fs) -> fs
  _ -> []
framesOf _ = []

bpsOf :: DapResponse -> [Json]
bpsOf (RespOk j) = case field "breakpoints" j of
  Just (JArr bs) -> bs
  _ -> []
bpsOf _ = []

srcPath, srcName :: Json -> Maybe String
srcPath fr = case field "source" fr >>= field "path" of
  Just (JStr p) -> Just p
  _ -> Nothing
srcName fr = case field "source" fr >>= field "name" of
  Just (JStr p) -> Just p
  _ -> Nothing
cases :: [(String, IO Bool)]
cases =
  [ -- Regression: pre-fix the gate paused any thread id and frames had
    -- no structured source, so a client could not navigate to source.
    ( "reg-gate-pause-unknown-thread-refused", do
        g <- newGate livePausedSession
        d0 <- gateDigest g
        r <- runAction g (GPause 99)
        d1 <- gateDigest g
        return (r == RespError "unknown thread 99" && d0 == d1) )
  , ( "reg-frame-source-from-provenance", do
        let (_, r) = dispatch livePausedSession (ReqStackTrace 1)
            fs = framesOf r
        return (length fs == 2
          && map srcPath fs == [Just "Main.hs", Just "Main.hs"]
          && map srcName fs == [Just "Main.hs", Just "Main.hs"]
          && map (field "column") fs == [Just (JNum 1), Just (JNum 3)]) )
  , ( "reg-pause-thread-zero-refused-even-if-present", do
        let s0 = addThread emptySession 0 livePausedFiber
        return (snd (dispatch s0 (ReqPause 0))
                  == RespError "unknown thread 0") )
    -- Positive: valid pause -> step refusal -> resume -> step cycle,
    -- fallback source for synthetic callee frames, breakpoint source.
  , ( "pos-gate-pause-resume-step-cycle", do
        g <- newGate livePausedSession
        r1 <- runAction g (GPause 1)
        r2 <- runAction g (GStepIn 1)
        r3 <- runAction g (GResume 1)
        r4 <- runAction g (GStepIn 1)
        return (r1 == RespOk (JBool True)
          && r2 == RespError "paused thread 1"
          && r3 == RespOk (JBool True) && not (isErr r4)) )
  , ( "pos-synthetic-callee-fallback-source", do
        let (s1, _) = dispatch crossModuleLiveSession (ReqStepIn 1)
            (_, r) = dispatch s1 (ReqStackTrace 1)
            fs = framesOf r
        return (case fs of
          (top : _) -> srcPath top == Just "Lib.hs"
                         && field "column" top == Just (JNum 1)
          [] -> False) )
  , ( "pos-breakpoint-carries-source", do
        let (_, r) = dispatch emptySession
                       (ReqSetBreakpoints "src/Lib.hs" [5])
            bs = bpsOf r
        return (case bs of
          [b1] -> srcPath b1 == Just "src/Lib.hs"
            && srcName b1 == Just "Lib.hs"
            && field "line" b1 == Just (JNum 5)
            && field "verified" b1 == Just (JBool True)
          _ -> False) )
  , ( "pos-gate-pause-cond-value-pauses", do
        g <- newGate livePausedSession
        r <- runAction g (GPauseCond 1 "42")
        r2 <- runAction g (GStepIn 1)
        return (r == RespOk (JBool True)
          && r2 == RespError "paused thread 1") )
    -- Negative: invalid ids refuse deterministically, state untouched.
  , ( "neg-gate-pause-negative-thread", do
        g <- newGate livePausedSession
        d0 <- gateDigest g
        r <- runAction g (GPause (-3))
        d1 <- gateDigest g
        return (r == RespError "unknown thread -3" && d0 == d1) )
  , ( "neg-gate-resume-zero-thread", do
        g <- newGate livePausedSession
        r <- runAction g (GResume 0)
        return (r == RespError "unknown thread 0") )
  , ( "neg-gate-pause-cond-unknown-thread", do
        g <- newGate livePausedSession
        r <- runAction g (GPauseCond 99 "42")
        return (r == RespError "unknown thread 99") )
  , ( "neg-engine-bad-thread-and-frame-ids", do
        let s = livePausedSession
        return (snd (dispatch s (ReqStackTrace 0))
                  == RespError "unknown thread 0"
          && snd (dispatch s (ReqScopes 1 0))
                  == RespError "unknown frame 0"
          && snd (dispatch s (ReqHoverEval 1 (-1) "r0"))
                  == RespError "unknown frame -1"
          && snd (dispatch s (ReqStepIn 0))
                  == RespError "unknown thread 0") )
  , ( "neg-missing-breakpoint-source-untouched", do
        let (s1, r) = dispatch livePausedSession
                        (ReqSetBreakpoints "" [5])
        return (r == RespError "missing source" && s1 == livePausedSession) )
  ]

main :: IO ()
main = do
  results <- mapM run cases
  let failures = length (filter not results)
  putStrLn ("GhcdDapSourceCheck: checks: " ++ show (length cases))
  putStrLn ("GhcdDapSourceCheck: failures: " ++ show failures)
  if failures == 0 then exitSuccess else exitFailure
  where
    run (label, ok) = do
      v <- ok
      putStrLn ((if v then "[PASS] " else "[FAIL] ") ++ label)
      return v
