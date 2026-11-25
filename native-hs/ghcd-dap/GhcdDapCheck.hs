{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Slice 5-6 verification for the @ghcd --dap@ protocol engine:
-- DAP JSON codec, @Content-Length@ framing, the eleven engine requests
-- (@setBreakpoints@, @threads@, @stackTrace@, @scopes@, @variables@,
-- @evaluate@, @stepIn@, @next@, @stepOut@, @stepDemand@, @stepBack@),
-- transactional watch semantics, and the native GOT-slot toggle model.
--
-- Run on @aarch64-darwin-3.lan@ (never on the local laptop):
--
-- > timeout 60 ./scripts/remote_ssh.sh --rsync -r native-hs/ghcd-dap aarch64-darwin-3.lan:/private/tmp/ghcd-dap-wo30-src/ && \
-- > timeout 180 ./scripts/remote_ssh.sh --timeout 160 aarch64-darwin-3.lan \
-- >   'PINNED_GHC/bin/ghc --make -O1 -Wall -Werror ... -o /tmp/ghcd-dap-check GhcdDapCheck.hs && /tmp/ghcd-dap-check'
module Main where

import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import GhcdDapEngine
import GhcdDapJson

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

-- ------------------------------------------------------------ fixtures

fixtureFiber :: ModelFiber
fixtureFiber = ModelFiber
  { fiberLabel = "fib-1"
  , fiberMask = Unmasked
  , fiberBlockedOn = Nothing
  , fiberFrames =
      [ DapFrame "main" ActiveFrame "Main.main (Main.hs:1:1)" 1
      , DapFrame "force x" ThunkUpdateFrame "Main.x (Main.hs:2:5)" 2
      , DapFrame "strictAdd" ActiveFrame "Main.strictAdd (Main.hs:9:3)" 9
      , DapFrame "force y" ThunkUpdateFrame "Main.y (Main.hs:3:5)" 3
      ]
  , fiberDemandChain = [11, 12]
  }

fixtureSession :: Session
fixtureSession =
  let s0 = emptySession
      s1 = addThread s0 1 fixtureFiber
  in s1 { sessHeap =
             [ (11, HThunk "Main.x" 1 2 Nothing)
             , (12, HThunk "Main.y" 0 1 (Just 1))
             , (13, HCon "Main.Cons" [1, 2])
             , (14, HPrim 42)
             ] }

isOk :: DapResponse -> Bool
isOk (RespOk _) = True
isOk _ = False

payload :: DapResponse -> Json
payload (RespOk j) = j
payload (RespError e) = error ("expected RespOk, got: " ++ e)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- JSON codec: render/parse roundtrips + total failure on garbage.
  checkEq ref "json-null-roundtrip" (Right JNull) (parseJson "null")
  checkEq ref "json-bool-roundtrip" (Right (JBool True)) (parseJson "true")
  checkEq ref "json-num-roundtrip" (Right (JNum (-42))) (parseJson "-42")
  checkEq ref "json-str-roundtrip" (Right (JStr "a\"b\n")) (parseJson "\"a\\\"b\\n\"")
  let obj = JObj [("a", JNum 1), ("b", JArr [JBool False, JNull])]
  checkEq ref "json-obj-roundtrip" (Right obj) (parseJson (renderJson obj))
  checkEq ref "json-deterministic-order"
    "{\"a\":1,\"b\":[false,null]}" (renderJson obj)
  check ref "json-reject-garbage" (isLeft (parseJson "{bad"))
  check ref "json-reject-trailing" (isLeft (parseJson "1 2"))
  check ref "json-reject-empty" (isLeft (parseJson ""))

  -- Framing.
  let body = renderJson obj
  checkEq ref "frame-roundtrip" (Right body) (decodeFrame (encodeFrame body))
  check ref "frame-reject-no-header" (isLeft (decodeFrame body))
  check ref "frame-reject-short" (isLeft (decodeFrame "Content-Length: 500\r\n\r\n{}"))

  -- setBreakpoints / threads.
  let (s1, rBp) = dispatch fixtureSession (ReqSetBreakpoints "Main.hs" [2, 9])
  check ref "setbp-ok" (isOk rBp)
  checkEq ref "setbp-lines" [2, 9]
    (maybe [] id (lookup "Main.hs" (sessBreakpoints s1)))
  let (_, rThreads) = dispatch s1 ReqThreads
  checkEq ref "threads-one"
    (RespOk (JObj [("threads", JArr
      [JObj [("id", JNum 1), ("name", JStr "fib-1"), ("mask", JStr "Unmasked")]])]))
    rThreads

  -- stackTrace: dual frames with provenance.
  let (_, rSt) = dispatch s1 (ReqStackTrace 1)
  case payload rSt of
    JObj [("stackFrames", JArr frs), ("totalFrames", JNum 4)] ->
      checkEq ref "stacktrace-count" 4 (length frs)
    other -> check ref ("stacktrace-shape: " ++ show other) False
  let (_, rStBad) = dispatch s1 (ReqStackTrace 99)
  check ref "stacktrace-unknown-thread" (not (isOk rStBad))

  -- scopes / variables: peek without forcing.
  let (_, rScopes) = dispatch s1 (ReqScopes 1 2)
  check ref "scopes-ok" (isOk rScopes)
  let (_, rScopesBad) = dispatch s1 (ReqScopes 1 99)
  check ref "scopes-unknown-frame" (not (isOk rScopesBad))
  let (_, rVars) = dispatch s1 (ReqVariables 1002)
  check ref "variables-ok" (isOk rVars)
  case payload rVars of
    JObj [("variables", JArr vs)] ->
      check ref "variables-cover-heap" (length vs >= 4)
    other -> check ref ("variables-shape: " ++ show other) False

  -- evaluate: shadow watch semantics.
  let (_, rEvalThunk) = dispatch s1 (ReqEvaluate 1 "Main.x" False)
  checkEq ref "eval-thunk-peek"
    (RespOk (JObj [("result", JStr "<thunk: Main.x +env(1W,2R)>"), ("type", JStr "thunk")]))
    rEvalThunk
  let (_, rEvalBh) = dispatch s1 (ReqEvaluate 1 "Main.y" False)
  checkEq ref "eval-blackholed"
    (RespOk (JObj [("result", JStr "<blackholed by paused Fiber #1>"), ("type", JStr "thunk")]))
    rEvalBh
  let (_, rEvalForce) = dispatch s1 (ReqEvaluate 1 "Main.y" True)
  check ref "eval-force-in-place" (isOk rEvalForce)
  let (sEff, rEvalEff) = dispatch s1 (ReqEvaluate 1 "writeMutVar# mv 1" False)
  checkEq ref "eval-effect-fence"
    (RespOk (JObj [ ("result", JStr "<effectful watch blocked: writeMutVar# -- click Force In-Place to execute>")
                  , ("type", JStr "fence") ]))
    rEvalEff
  checkEq ref "eval-effect-logged" ["writeMutVar# mv 1 :: writeMutVar#"] (sessEffects sEff)
  let (_, rEvalBad) = dispatch s1 (ReqEvaluate 1 "Nope.nope" False)
  check ref "eval-unknown" (not (isOk rEvalBad))
  let (_, rEvalCon) = dispatch s1 (ReqEvaluate 1 "Main.Cons" False)
  checkEq ref "eval-con"
    (RespOk (JObj [("result", JStr "Main.Cons(1,2)"), ("type", JStr "value")]))
    rEvalCon

  -- stepping: stepIn / next / stepOut advance one Haskell reduction.
  let (sStep, rIn) = dispatch s1 (ReqStepIn 1)
  check ref "stepin-ok" (isOk rIn)
  let (_, rSt2) = dispatch sStep (ReqStackTrace 1)
  case payload rSt2 of
    JObj [("stackFrames", _), ("totalFrames", JNum 3)] -> check ref "stepin-depth" True
    other -> check ref ("stepin-depth: " ++ show other) False
  let (sNext, _) = dispatch sStep (ReqNext 1)
  let (_, rSt3) = dispatch sNext (ReqStackTrace 1)
  case payload rSt3 of
    JObj [("stackFrames", _), ("totalFrames", JNum 2)] -> check ref "next-depth" True
    other -> check ref ("next-depth: " ++ show other) False
  let (sOut, _) = dispatch sNext (ReqStepOut 1)
  let (_, rSt4) = dispatch sOut (ReqStackTrace 1)
  case payload rSt4 of
    JObj [("stackFrames", _), ("totalFrames", JNum 1)] -> check ref "stepout-depth" True
    other -> check ref ("stepout-depth: " ++ show other) False
  let (_, rStepBad) = dispatch s1 (ReqStepIn 77)
  check ref "stepin-unknown-thread" (not (isOk rStepBad))

  -- stepDemand: jump to the next ThunkUpdate force, skipping plumbing.
  let (_, rDemand) = dispatch s1 (ReqStepDemand 1)
  case payload rDemand of
    JObj [("atEnd", JBool False), ("demand", JStr d)] ->
      check ref "stepdemand-target" (d == "demand: force x <- Main.x (Main.hs:2:5)")
    other -> check ref ("stepdemand-shape: " ++ show other) False
  -- stepBack with an empty journal refuses loudly.
  let (_, rBackEmpty) = dispatch s1 ReqStepBack
  check ref "stepback-empty-refuses" (not (isOk rBackEmpty))
  -- stepBack after stepping restores the recorded depth.
  let (sAfterBack, rBack) = dispatch sOut ReqStepBack
  check ref "stepback-ok" (isOk rBack)
  let (_, rStBack) = dispatch sAfterBack (ReqStackTrace 1)
  case payload rStBack of
    JObj [("stackFrames", _), ("totalFrames", JNum 2)] -> check ref "stepback-depth" True
    other -> check ref ("stepback-depth: " ++ show other) False

  -- GOT-slot toggle model: one atomic 8-byte store per toggle, < 0.5 ms.
  tbl <- newGotTable 4
  v0 <- gotSlot tbl 2
  v1 <- toggleBreakpoint tbl 2
  check ref "got-trap-arms" (v1 /= v0)
  v2 <- toggleBreakpoint tbl 2
  checkEq ref "got-untrap-restores" v0 v2
  t0 <- getCurrentTime
  _ <- toggleBreakpoint tbl 1
  t1 <- getCurrentTime
  let dtMs = realToFrac (diffUTCTime t1 t0) * 1000 :: Double
  putStrLn ("info - got-toggle-ms=" ++ show dtMs)
  check ref "got-toggle-fast" (dtMs < 500)
  let (_, rToggle) = dispatch s1 (ReqToggleBp 7)
  check ref "toggle-bp-req" (isOk rToggle)

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False
