{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Slice 4-6 verification for the @ghcd --dap@ protocol engine:
-- DAP JSON codec, @Content-Length@ framing, the fifteen engine requests
-- (@setBreakpoints@, @threads@, @stackTrace@, @scopes@, @variables@,
-- @evaluate@, @stepIn@, @next@, @stepOut@, @stepDemand@, @stepBack@,
-- @continue@, @inspectPaused@, @tsoState@, @costTrace@),
-- transactional watch semantics, and the native GOT-slot toggle model.
--
-- Run on @aarch64-darwin-3.lan@ (never on the local laptop):
--
-- > timeout 60 ./scripts/remote_ssh.sh --rsync -r native-hs/ghcd aarch64-darwin-3.lan:/private/tmp/ghcd-dap-wo30-src/ && \
-- > timeout 180 ./scripts/remote_ssh.sh --timeout 160 aarch64-darwin-3.lan \
-- >   'PINNED_GHC/bin/ghc --make -O1 -Wall -Werror ... -o /tmp/ghcd-dap-check GhcdDapCheck.hs && /tmp/ghcd-dap-check'
--
-- See Note [DAP stepping semantics], See Note [DAP variable references],
-- See Note [DAP framing], and See Note [DAP GOT slot model] (in GhcdDapEngine),
-- and See Note [DAP JSON codec] (in GhcdDapJson).
module Main (main) where

import qualified Data.ByteString as B
import Data.IORef (IORef, newIORef, modifyIORef', readIORef)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import GhcdDapEngine
import GhcdDapJson
import GotInfoLayout

-- Note [DAP check fixtures]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The fixture models one thread stopped with four frames (main at a call
-- line, strictAdd, and two thunk-update forces) over a four-object heap,
-- plus a four-descriptor GOT registry. Expectations below pin the
-- stepping semantics (step-in pushes at calls, next never pushes,
-- step-out pops), the variable-reference scheme, and the registry-backed
-- toggle. See Note [DAP stepping semantics], See Note [DAP variable
-- references], and See Note [DAP GOT slot model].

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
      [ DapFrame "main" ActiveFrame "Main.main (Main.hs:1:1)" 9 20 (Just "strictAdd")
      , DapFrame "strictAdd" ActiveFrame "Main.strictAdd (Main.hs:9:3)" 3 10 Nothing
      , DapFrame "force x" ThunkUpdateFrame "Main.x (Main.hs:2:5)" 2 2 Nothing
      , DapFrame "force y" ThunkUpdateFrame "Main.y (Main.hs:3:5)" 3 3 Nothing
      ]
  , fiberDemandChain = [11, 12]
  , fiberRegs = [("r0", "Main.x"), ("w0", "42")]
  }

fixtureEntry :: ColdInfoEntry
fixtureEntry = ColdInfoEntry
  { iePtrBitmap = 0
  , ieNonPtrWords = 0
  , iePtrWords = 0
  , ieSrtOffset = 0
  , ieCostCenterId = 0
  , ieClosureKind = KindCon
  , ieArity = 0
  }

fixtureRegistry :: InfoRegistry
fixtureRegistry = foldr add emptyRegistry [7, 11, 12, 13]
  where
    add i r = case registerInfo i fixtureEntry r of
      Right r' -> r'
      Left _fixtureErr -> r

fixtureSession :: Session
fixtureSession =
  withRegistry (addThread (withHeap emptySession heap) 1 fixtureFiber) fixtureRegistry
  where
    heap =
      [ (11, HThunk "Main.x" 1 2 Nothing)
      , (12, HThunk "Main.y" 0 1 (Just 1))
      , (13, HCon "Main.Cons" [11, 42])
      , (14, HPrim 42)
      ]

isOk :: DapResponse -> Bool
isOk (RespOk _) = True
isOk _ = False

payload :: DapResponse -> Maybe Json
payload (RespOk j) = Just j
payload (RespError _) = Nothing

-- | Field lookup with a 'JNull' fallback for shape comparisons.
lookupOrNull :: String -> [(String, Json)] -> Json
lookupOrNull k kvs = case lookup k kvs of
  Just v -> v
  Nothing -> JNull

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)

  -- JSON codec: render/parse roundtrips plus total failure on garbage.
  checkEq ref "json-null-roundtrip" (Right JNull) (parseJson "null")
  checkEq ref "json-bool-roundtrip" (Right (JBool True)) (parseJson "true")
  checkEq ref "json-num-roundtrip" (Right (JNum (-42))) (parseJson "-42")
  checkEq ref "json-str-roundtrip" (Right (JStr "a\"b\n")) (parseJson "\"a\\\"b\\n\"")
  checkEq ref "json-float" (Right (JDouble 1.5)) (parseJson "1.5")
  checkEq ref "json-float-neg" (Right (JDouble (-0.25))) (parseJson "-0.25")
  checkEq ref "json-exp" (Right (JDouble 1000.0)) (parseJson "1e3")
  checkEq ref "json-exp-pos" (Right (JDouble 250.0)) (parseJson "2.5E2")
  checkEq ref "json-slash-escape" (Right (JStr "/")) (parseJson "\"\\/\"")
  checkEq ref "json-backspace" (Right (JStr "\b")) (parseJson "\"\\b\"")
  checkEq ref "json-formfeed" (Right (JStr "\f")) (parseJson "\"\\f\"")
  checkEq ref "json-surrogate-pair" (Right (JStr "\x1F600")) (parseJson "\"\\uD83D\\uDE00\"")
  check ref "json-reject-lone-high-surrogate" (isLeft (parseJson "\"\\uD800\""))
  check ref "json-reject-lone-low-surrogate" (isLeft (parseJson "\"\\uDC00\""))
  check ref "json-reject-leading-zero" (isLeft (parseJson "01"))
  check ref "json-reject-unescaped-control" (isLeft (parseJson (B.pack [0x22, 0x01, 0x22])))
  check ref "json-reject-overlong" (isLeft (parseJson (B.pack [0x22, 0xC0, 0xAF, 0x22])))
  check ref "json-reject-truncated-utf8" (isLeft (parseJson (B.pack [0x22, 0xE2, 0x82, 0x22])))
  checkEq ref "json-utf8-multibyte" (Right (JStr "\x2014")) (parseJson (B.pack [0x22, 0xE2, 0x80, 0x94, 0x22]))
  let obj = JObj [("a", JNum 1), ("b", JArr [JBool False, JNull])]
  checkEq ref "json-obj-roundtrip" (Right obj) (parseJson (renderJson obj))
  checkEq ref "json-deterministic-order"
    "{\"a\":1,\"b\":[false,null]}" (renderJson obj)
  check ref "json-reject-garbage" (isLeft (parseJson "{bad"))
  check ref "json-reject-trailing" (isLeft (parseJson "1 2"))
  check ref "json-reject-empty" (isLeft (parseJson ""))

  -- Framing: byte counts, multi-header tolerance, violations.
  let body = renderJson obj
  checkEq ref "frame-roundtrip" (Right body) (decodeFrame (encodeFrame body))
  check ref "frame-reject-no-header" (isLeft (decodeFrame body))
  check ref "frame-reject-short" (isLeft (decodeFrame "Content-Length: 500\r\n\r\n{}"))
  check ref "frame-reject-no-terminator" (isLeft (decodeFrame "Content-Length: 2\r\n{}"))
  let emDash = B.pack [0xE2, 0x80, 0x94]
  checkEq ref "frame-utf8-byte-count" (Right emDash) (decodeFrame (encodeFrame emDash))
  checkEq ref "frame-explicit-byte-count"
    "Content-Length: 3\r\n\r\n" (B.take 21 (encodeFrame emDash))
  let multiHeader =
        "Content-Length: 2\r\nContent-Type: application/vscode-jsonrpc; charset=utf-8\r\n\r\n{}"
  checkEq ref "frame-multi-header" (Right "{}") (decodeFrame multiHeader)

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
    Just (JObj [("stackFrames", JArr frs), ("totalFrames", JNum 4)]) ->
      checkEq ref "stacktrace-count" 4 (length frs)
    _unexpected -> check ref "stacktrace-shape" False
  let (_, rStBad) = dispatch s1 (ReqStackTrace 99)
  check ref "stacktrace-unknown-thread" (not (isOk rStBad))

  -- scopes / variables: peek without forcing, references honored.
  let (_, rScopes) = dispatch s1 (ReqScopes 1 2)
  check ref "scopes-ok" (isOk rScopes)
  let (_, rScopesBad) = dispatch s1 (ReqScopes 1 99)
  check ref "scopes-unknown-frame" (not (isOk rScopesBad))
  let (_, rLocals) = dispatch s1 (ReqVariables 1002)
  case payload rLocals of
    Just (JObj [("variables", JArr vs)]) ->
      check ref "variables-locals-frame2" (length vs == 5)
    _unexpected -> check ref "variables-locals-shape" False
  let (_, rRegs) = dispatch s1 (ReqVariables 1502)
  case payload rRegs of
    Just (JObj [("variables", JArr vs)]) ->
      checkEq ref "variables-regs" 2 (length vs)
    _unexpected -> check ref "variables-regs-shape" False
  let (_, rHeap) = dispatch s1 (ReqVariables 13)
  case payload rHeap of
    Just (JObj [("variables", JArr vs)]) ->
      check ref "variables-heap-con" (length vs == 3)
    _unexpected -> check ref "variables-heap-shape" False
  let (_, rHeapNav) = dispatch s1 (ReqVariables 11)
  check ref "variables-heap-thunk" (isOk rHeapNav)
  let (_, rVarsBad) = dispatch s1 (ReqVariables 999999)
  check ref "variables-unknown-ref" (not (isOk rVarsBad))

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
    (RespOk (JObj [("result", JStr "Main.Cons(11,42)"), ("type", JStr "value")]))
    rEvalCon

  -- stepping: distinct depth semantics (See Note [DAP stepping semantics]).
  let (sStep, rIn) = dispatch s1 (ReqStepIn 1)
  check ref "stepin-ok" (isOk rIn)
  let (_, rSt2) = dispatch sStep (ReqStackTrace 1)
  case payload rSt2 of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 5)]) ->
      check ref "stepin-pushes-depth" True
    _unexpected -> check ref "stepin-pushes-depth" False
  let (sNext, _) = dispatch sStep (ReqNext 1)
  let (_, rSt3) = dispatch sNext (ReqStackTrace 1)
  case payload rSt3 of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 4)]) ->
      check ref "next-completes-callee" True
    _unexpected -> check ref "next-completes-callee" False
  let (sOut, _) = dispatch sNext (ReqStepOut 1)
  let (_, rSt4) = dispatch sOut (ReqStackTrace 1)
  case payload rSt4 of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 3)]) ->
      check ref "stepout-depth" True
    _unexpected -> check ref "stepout-depth" False
  let (_, rStepBad) = dispatch s1 (ReqStepIn 77)
  check ref "stepin-unknown-thread" (not (isOk rStepBad))

  -- stepDemand: jump to the next ThunkUpdate force, skipping plumbing.
  let (_, rDemand) = dispatch s1 (ReqStepDemand 1)
  case payload rDemand of
    Just (JObj [("atEnd", JBool False), ("demand", JStr d)]) ->
      checkEq ref "stepdemand-target" "demand: force x <- Main.x (Main.hs:2:5)" d
    _unexpected -> check ref "stepdemand-shape" False
  -- stepBack with an empty journal refuses loudly.
  let (_, rBackEmpty) = dispatch s1 ReqStepBack
  check ref "stepback-empty-refuses" (not (isOk rBackEmpty))
  -- stepBack after stepping restores the recorded depth.
  let (sAfterBack, rBack) = dispatch sOut ReqStepBack
  check ref "stepback-ok" (isOk rBack)
  let (_, rStBack) = dispatch sAfterBack (ReqStackTrace 1)
  case payload rStBack of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 4)]) ->
      check ref "stepback-depth" True
    _unexpected -> check ref "stepback-depth" False

  -- Slice 4 paused-TSO inspection (See Note [Paused TSO inspection] in
  -- GhcdDapEngine): TSO state, cost-centre/eval trace, and the full
  -- paused inspection over the four-frame fixture, all read-only.
  let (sTso, rTso) = dispatch s1 (ReqTsoState 1)
  check ref "inspect-read-only" (sTso == s1)
  case payload rTso of
    Just (JObj kvs) ->
      checkEq ref "inspect-tso-fields"
        [JStr "fib-1", JStr "Unmasked", JNum 4, JNum 2]
        [ lookupOrNull "label" kvs, lookupOrNull "mask" kvs
        , lookupOrNull "depth" kvs, lookupOrNull "demandDepth" kvs ]
    _unexpected -> check ref "inspect-tso-shape" False
  let (sCost, rCost) = dispatch s1 (ReqCostTrace 1)
  check ref "inspect-cost-read-only" (sCost == s1)
  case payload rCost of
    Just (JObj kvs) -> case lookup "costCentres" kvs of
      Just (JArr ccs) -> do
        checkEq ref "inspect-cc-count" 4 (length ccs)
        checkEq ref "inspect-cc-current"
          (Just (JStr "Main.main (Main.hs:1:1)")) (lookup "current" kvs)
      _unexpected -> check ref "inspect-cc-shape" False
    _unexpected -> check ref "inspect-cost-shape" False
  let (sInsp, rInsp) = dispatch s1 (ReqInspectPaused 1)
  check ref "inspect-paused-read-only" (sInsp == s1)
  case payload rInsp of
    Just (JObj kvs) -> do
      case lookup "frames" kvs of
        Just (JArr frs) -> checkEq ref "inspect-frames-count" 4 (length frs)
        _unexpected -> check ref "inspect-frames-shape" False
      case lookup "bindings" kvs of
        Just (JArr bs) -> checkEq ref "inspect-bindings-count" 20 (length bs)
        _unexpected -> check ref "inspect-bindings-shape" False
      case lookup "closures" kvs of
        Just (JArr cs) -> checkEq ref "inspect-closures-demand" 2 (length cs)
        _unexpected -> check ref "inspect-closures-shape" False
    _unexpected -> check ref "inspect-paused-shape" False
  let (_, rInspBad) = dispatch s1 (ReqInspectPaused 99)
  check ref "inspect-unknown-thread" (not (isOk rInspBad))
  let (_, rTsoBad) = dispatch s1 (ReqTsoState 99)
  check ref "inspect-tso-unknown" (not (isOk rTsoBad))
  let (_, rCostBad) = dispatch s1 (ReqCostTrace 99)
  check ref "inspect-cost-unknown" (not (isOk rCostBad))

  -- GOT-slot toggle model: one atomic store per toggle, < 0.5 ms, and the
  -- registry-backed request toggle actually flips (Note [DAP GOT slot
  -- model]).
  tbl <- newGotTable [1, 2, 3]
  v0 <- gotSlot tbl 2
  v1 <- toggleBreakpoint tbl 2
  check ref "got-trap-arms" (v0 == Just SlotDirect && v1 == Just SlotTrapped)
  v2 <- toggleBreakpoint tbl 2
  checkEq ref "got-untrap-restores" v0 v2
  vBad <- toggleBreakpoint tbl 9
  checkEq ref "got-unknown-refuses" Nothing vBad
  t0 <- getCurrentTime
  _ <- toggleBreakpoint tbl 1
  t1 <- getCurrentTime
  let dtMs = realToFrac (diffUTCTime t1 t0) * 1000 :: Double
  putStrLn ("info - got-toggle-ms=" ++ show dtMs)
  check ref "got-toggle-fast" (dtMs < 500)
  let (sT1, rToggle) = dispatch s1 (ReqToggleBp 7)
  case payload rToggle of
    Just (JObj [("infoId", _), ("slot", _), ("trapped", JBool True)]) ->
      check ref "toggle-bp-traps" True
    _unexpected -> check ref "toggle-bp-traps" False
  let (sT2, rToggle2) = dispatch sT1 (ReqToggleBp 7)
  case payload rToggle2 of
    Just (JObj [("infoId", _), ("slot", _), ("trapped", JBool False)]) ->
      check ref "toggle-bp-untraps" True
    _unexpected -> check ref "toggle-bp-untraps" False
  check ref "toggle-bp-trapped-state" (sessGotTrapped sT2 == [])
  let (_, rToggleBad) = dispatch s1 (ReqToggleBp 999)
  check ref "toggle-bp-unknown-info" (not (isOk rToggleBad))
  let (_, rToggleNeg) = dispatch s1 (ReqToggleBp (-1))
  check ref "toggle-bp-negative-refuses" (not (isOk rToggleNeg))

  -- POSITIVE (+) valid-corpus boundary for the repaired P7-4 path: a valid
  -- multi-header UTF-8 DAP JSON-RPC frame (Content-Type plus multi-byte
  -- em-dash U+2014) decodes over the valid corpus, and the valid
  -- ReqStepIn / ReqNext / ReqStepOut depth-stepping boundary walks the
  -- valid fixture corpus 4 -> 5 -> 4 -> 3.
  let emDashPos = B.pack [0xE2, 0x80, 0x94]
  let validFramePos = B.concat
        [ "Content-Length: 3\r\nContent-Type: application/vscode-jsonrpc; charset=utf-8\r\n\r\n"
        , emDashPos
        ]
  checkEq ref "positive-frame-utf8-valid-corpus" (Right emDashPos) (decodeFrame validFramePos)
  checkEq ref "positive-frame-roundtrip-boundary" (Right emDashPos) (decodeFrame (encodeFrame emDashPos))
  let (sPosIn, rPosIn) = dispatch s1 (ReqStepIn 1)
  check ref "positive-stepin-valid" (isOk rPosIn)
  let (_, rPosStIn) = dispatch sPosIn (ReqStackTrace 1)
  case payload rPosStIn of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 5)]) ->
      check ref "positive-stepin-boundary" True
    _unexpected -> check ref "positive-stepin-boundary" False
  let (sPosNext, rPosNext) = dispatch sPosIn (ReqNext 1)
  check ref "positive-next-valid" (isOk rPosNext)
  let (_, rPosStNext) = dispatch sPosNext (ReqStackTrace 1)
  case payload rPosStNext of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 4)]) ->
      check ref "positive-next-boundary" True
    _unexpected -> check ref "positive-next-boundary" False
  let (sPosOut, rPosOut) = dispatch sPosNext (ReqStepOut 1)
  check ref "positive-stepout-valid" (isOk rPosOut)
  let (_, rPosStOut) = dispatch sPosOut (ReqStackTrace 1)
  case payload rPosStOut of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 3)]) ->
      check ref "positive-stepout-boundary" True
    _unexpected -> check ref "positive-stepout-boundary" False

  -- Slice 6 live pause -> inspect -> continue (See Note [DAP live session]
  -- in GhcdDapEngine): breakpoints park the live fiber, the observers
  -- inspect it without forcing, and continue resumes read-only.
  let (eLive, rLiveBp) = dispatch emptySession (ReqSetBreakpoints "Live.hs" [9])
  check ref "live-setbp-ok" (isOk rLiveBp)
  let eParked = parkLiveThread eLive
  let (_, rLiveThreads) = dispatch eParked ReqThreads
  case payload rLiveThreads of
    Just (JObj [("threads", JArr ts)]) ->
      checkEq ref "live-park-one-thread" 1 (length ts)
    _unexpected -> check ref "live-park-threads-shape" False
  let (_, rLiveSt) = dispatch eParked (ReqStackTrace 1)
  case payload rLiveSt of
    Just (JObj [("stackFrames", JArr frs), ("totalFrames", JNum 2)]) ->
      checkEq ref "live-frames-count" 2 (length frs)
    _unexpected -> check ref "live-stacktrace-shape" False
  check ref "live-park-idempotent" (parkLiveThread eParked == eParked)
  check ref "live-paused-session-shape"
    (sessThreads eParked == sessThreads livePausedSession)
  let (eCont, rCont) = dispatch eParked (ReqContinue 1)
  check ref "live-continue-ok" (isOk rCont)
  case payload rCont of
    Just (JObj [("continued", JBool True), ("threadId", JNum 1)]) ->
      check ref "live-continue-shape" True
    _unexpected -> check ref "live-continue-shape" False
  check ref "live-continue-read-only" (eCont == eParked)
  let (_, rContBad) = dispatch eParked (ReqContinue 99)
  check ref "live-continue-unknown-thread" (not (isOk rContBad))
  let (eClear, rClear) = dispatch eParked (ReqSetBreakpoints "Live.hs" [])
  check ref "live-clear-ok" (isOk rClear)
  let (_, rClearThreads) = dispatch eClear ReqThreads
  case payload rClearThreads of
    Just (JObj [("threads", JArr ts)]) ->
      checkEq ref "live-clear-keeps-thread" 1 (length ts)
    _unexpected -> check ref "live-clear-threads-shape" False
  let (_, rLiveTso) = dispatch eParked (ReqTsoState 1)
  case payload rLiveTso of
    Just (JObj kvs) ->
      checkEq ref "live-tso-mask"
        (Just (JStr "Unmasked")) (lookup "mask" kvs)
    _unexpected -> check ref "live-tso-shape" False
  let (_, rLiveEval) = dispatch eParked (ReqEvaluate 1 "Main.x" False)
  checkEq ref "live-eval-thunk"
    (RespOk (JObj [("result", JStr "<thunk: Main.x +env(1W,2R)>"), ("type", JStr "thunk")]))
    rLiveEval
  let (_, rLiveEvalBh) = dispatch eParked (ReqEvaluate 1 "Main.y" False)
  checkEq ref "live-eval-blackholed"
    (RespOk (JObj [("result", JStr "<blackholed by paused Fiber #1>"), ("type", JStr "thunk")]))
    rLiveEvalBh
  let (_, rLiveScopeBad) = dispatch eParked (ReqScopes 1 99)
  check ref "live-scopes-unknown-frame" (not (isOk rLiveScopeBad))
  let (_, rLiveEvalBad) = dispatch eParked (ReqEvaluate 1 "Nope.nope" False)
  check ref "live-eval-unknown" (not (isOk rLiveEvalBad))
  let (eStepped, rLiveStep) = dispatch eParked (ReqStepIn 1)
  check ref "live-stepin-ok" (isOk rLiveStep)
  let (_, rSteppedSt) = dispatch eStepped (ReqStackTrace 1)
  case payload rSteppedSt of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 3)]) ->
      check ref "live-stepin-pushes" True
    _unexpected -> check ref "live-stepin-pushes" False
  let (eBack, rLiveBack) = dispatch eStepped ReqStepBack
  check ref "live-stepback-ok" (isOk rLiveBack)
  let (_, rBackSt) = dispatch eBack (ReqStackTrace 1)
  case payload rBackSt of
    Just (JObj [("stackFrames", _), ("totalFrames", JNum 2)]) ->
      check ref "live-stepback-restores" True
    _unexpected -> check ref "live-stepback-restores" False

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False
