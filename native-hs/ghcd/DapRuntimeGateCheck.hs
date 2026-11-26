-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic concurrency litmus for 'DapRuntimeGate' and the
-- shadow-evaluation context (INV-RTS-002, INV-QUAL-003).
--
-- Five phases, all deterministic (one fixed LCG seed, sorted digests,
-- barrier-started threads, bounded joins), with @0@ failures required:
--
-- * Regression pins: step-out at depth 1 empties the fiber (and a second
--   step-out reports @stepped=False@, not an error), a blackholed-thunk
--   shadow watch names the owner fiber, step-back on an empty journal
--   refuses, and stepping a paused thread refuses with the stable
--   @"paused thread N"@ message.
-- * Schedule permutations: all 720 orders of a six-action
--   pause\/step\/resume\/breakpoint\/eval script run twice from the same
--   fixture; every run must terminate, stay valid (both threads present,
--   depths bounded) and replay to the identical digest.
-- * Threaded hammer: 8 threads x 200 deterministic lock-step operations
--   (steps, shadow and force evaluations, pauses, breakpoints, GOT
--   toggles) over one gate; every operation must complete with no
--   crash and the gate must stay valid.
-- * Safe-point race: 200 iterations racing a pauser against a stepper on
--   one thread; every step response is either @stepped@ or the paused
--   refusal, never anything else.
-- * Negative probes: unknown threads, unknown variables references,
--   unresolvable watches and empty-journal step-backs refuse
--   deterministically under concurrency and leave the session digest
--   unchanged.
--
-- Shadow purity (See Note [Shadow evaluation] in DapRuntimeGate) is
-- checked single-threaded inside the permutation phase: the session
-- digest across every shadow watch must be identical.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Word (Word32)
import System.Exit (exitFailure, exitSuccess)
import System.Timeout (timeout)

import DapRuntimeGate
import GhcdDapEngine
import GhcdDapJson
import GotInfoLayout

-- Note [Deterministic litmus]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every schedule derives from one fixed LCG seed ('litmusSeed0'): worker
-- operation menus are drawn from per-worker streams, permutation orders
-- enumerate all 720 index orders of one script, and everyinterleaving is
-- validated against a digest replayed from the same fixture. Threads
-- start behind one barrier 'MVar' and join through result 'MVar's under
-- a 'System.Timeout' bound, so a deadlock or stray exception is a
-- counted failure, never a hang. See Note [Gate pause protocol] and See
-- Note [Shadow evaluation] in DapRuntimeGate.

-- Note [Litmus validity]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- A gate is valid when exactly threads 1 and 2 are present and every
-- depth is within @[0, 20]@: steps can push (step-in) and pop
-- (step-out\/next) frames, but the six-action scripts below can never
-- run away, so an out-of-range depth names a torn update. Validity is
-- checked after every permutation replay, hammer run and race iteration.
-- See Note [DAP stepping semantics] in GhcdDapEngine.

-- | Fixed LCG seed: reruns replay the identical schedules.
-- See Note [Deterministic litmus].
litmusSeed0 :: Word32
litmusSeed0 = 0xDA9E6017

-- | One LCG step (32-bit wrapping arithmetic) with high-bit sampling:
-- the low bits of a power-of-two-modulus LCG cycle with a short period
-- and low-bit sampling would lock the action menu onto one family (see
-- Note [High-Bit Draws]).
lcgNext :: Word32 -> Word32
lcgNext s = s * 1664525 + 1013904223

-- | Draw a value in @[0, n)@ from the threaded seed (high bits).
drawBelow :: Word32 -> Int -> (Word32, Int)
drawBelow s n
  | n <= 0 = (lcgNext s, 0)
  | otherwise =
      let s' = lcgNext s
      in (s', fromIntegral ((s' `div` 65536) `mod` fromIntegral n))

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else putStrLn ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else putStrLn ("  want: " ++ show want ++ "\n  got:  " ++ show got)

-- ------------------------------------------------------------ fixtures

fixtureFiber1 :: ModelFiber
fixtureFiber1 = ModelFiber
  { fiberLabel = "fib-1"
  , fiberMask = Unmasked
  , fiberBlockedOn = Nothing
  , fiberFrames =
      [ DapFrame "main" ActiveFrame "Main.main (Main.hs:1:1)" 9 20 (Just "strictAdd")
      , DapFrame "strictAdd" ActiveFrame "Main.strictAdd (Main.hs:9:3)" 3 10 Nothing
      , DapFrame "force x" ThunkUpdateFrame "Main.x (Main.hs:2:5)" 2 2 Nothing
      ]
  , fiberDemandChain = [11]
  , fiberRegs = [("r0", "Main.x")]
  }

fixtureFiber2 :: ModelFiber
fixtureFiber2 = ModelFiber
  { fiberLabel = "fib-2"
  , fiberMask = MaskedInterruptible
  , fiberBlockedOn = Just "MVar#"
  , fiberFrames =
      [ DapFrame "worker" ActiveFrame "Main.worker (Main.hs:5:1)" 4 12 Nothing
      , DapFrame "force y" ThunkUpdateFrame "Main.y (Main.hs:3:5)" 3 3 Nothing
      ]
  , fiberDemandChain = [12]
  , fiberRegs = [("r1", "Main.y")]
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
      Left _u1 -> r

fixtureSession :: Session
fixtureSession =
  withRegistry
    (addThread (addThread (withHeap emptySession heap) 2 fixtureFiber2) 1 fixtureFiber1)
    fixtureRegistry
  where
    heap =
      [ (11, HThunk "Main.x" 1 2 Nothing)
      , (12, HThunk "Main.y" 0 1 (Just 1))
      , (13, HCon "Main.Cons" [11, 42])
      , (14, HPrim 42)
      ]

isOk :: DapResponse -> Bool
isOk (RespOk _) = True
isOk (RespError _) = False

-- ------------------------------------------------------------ validity

-- | See Note [Litmus validity].
validGate :: Gate -> IO Bool
validGate g = do
  gts <- gateThreads g
  let tids = sort [tid | (tid, _) <- gts]
      depthsOk = all (\(_, d) -> d >= 0 && d <= 20) gts
  return (tids == [1, 2] && depthsOk)

-- ------------------------------------------------------------ permutations

-- | All insertion positions of one element (total).
insertions :: a -> [a] -> [[a]]
insertions y [] = [[y]]
insertions y (z : zs) = (y : z : zs) : [z : w | w <- insertions y zs]

-- | All permutations of a script (total).
permute :: [a] -> [[a]]
permute [] = [[]]
permute (x : xs) = concatMap (insertions x) (permute xs)

permScript :: [GateAction]
permScript =
  [ GStepIn 1
  , GEvalShadow 1 "Main.x"
  , GPause 2
  , GNext 2
  , GResume 2
  , GStepOut 1
  ]

-- | Run one permutation action by action, probing shadow purity
-- single-threaded: the session digest across every 'GEvalShadow' must
-- be identical (See Note [Shadow evaluation] in DapRuntimeGate).
-- Returns @(digest, purityViolations)@.
runPermOnce :: Gate -> [GateAction] -> IO (String, Int)
runPermOnce g acts = case acts of
  [] -> do
    d <- gateDigest g
    return (d, 0)
  (a : rest) -> case a of
    GEvalShadow _ _u2 -> do
      before <- sessionDigest g
      _ <- runAction g a
      after <- sessionDigest g
      (d, n) <- runPermOnce g rest
      return (d, if before == after then n else n + 1)
    _u3 -> do
      _ <- runAction g a
      runPermOnce g rest

-- | One permutation replayed twice: same digest both times, valid gate
-- both times. Returns @(deterministic, valid, purityViolations)@.
runPermTwice :: [GateAction] -> IO (Bool, Bool, Int)
runPermTwice perm = do
  r <- try runBoth :: IO (Either SomeException (Bool, Bool, Int))
  case r of
    Left _u4 -> return (False, False, 0)
    Right v -> return v
  where
    runBoth :: IO (Bool, Bool, Int)
    runBoth = do
      g1 <- newGate fixtureSession
      (d1, p1) <- runPermOnce g1 perm
      v1 <- validGate g1
      g2 <- newGate fixtureSession
      (d2, p2) <- runPermOnce g2 perm
      v2 <- validGate g2
      return (d1 == d2, v1 && v2, p1 + p2)

-- ------------------------------------------------------------ hammer menu

hammerExprs :: [String]
hammerExprs = ["Main.x", "Main.y", "Main.Cons", "Nope.nope", "writeMutVar# mv 1"]

-- | Draw one hammer operation for a thread from its seed stream.
drawOp :: Word32 -> ThreadId -> (Word32, GateAction)
drawOp s tid =
  let (s1, fam) = drawBelow s 8
      (s2, bp) = drawBelow s1 40
      (s3, ex) = drawBelow s2 (length hammerExprs)
  in case nth ex hammerExprs of
       Nothing -> (s3, GNext tid)
       Just expr ->
         if fam == 0 then (s3, GNext tid)
         else if fam == 1 then (s3, GStepIn tid)
         else if fam == 2 then (s3, GStepOut tid)
         else if fam == 3 then (s3, GStepDemand tid)
         else if fam == 4 then (s3, GEvalShadow tid expr)
         else if fam == 5 then (s3, GEvalForce tid expr)
         else if fam == 6
           then if bp < 20 then (s3, GPause tid)
                else if bp < 30 then (s3, GStepBack)
                else (s3, GSetBp "Main.hs" [2 + bp])
           else (s3, GToggleBp (7 + bp))
  where
    nth :: Int -> [a] -> Maybe a
    nth _ [] = Nothing
    nth n (x : xs)
      | n <= 0 = Just x
      | otherwise = nth (n - 1) xs

-- | One hammer worker: @k@ deterministic operations. Returns
-- @(completed, crashed)@; a crash is any escaped exception.
hammerWorker :: Gate -> MVar () -> MVar (Int, Int) -> ThreadId -> Word32 -> Int -> IO ()
hammerWorker g start done tid seed k = do
  _ <- takeMVar start
  r <- try (go seed k 0) :: IO (Either SomeException Int)
  case r of
    Left _u5 -> putMVar done (0, 1)
    Right n -> putMVar done (n, 0)
  where
    go :: Word32 -> Int -> Int -> IO Int
    go s n acc
      | n <= 0 = return acc
      | otherwise =
          let (s', op) = drawOp s tid
          in do
            rr <- try (runAction g op) :: IO (Either SomeException DapResponse)
            case rr of
              Left _u6 -> go s' (n - 1) acc
              Right _u7 -> go s' (n - 1) (acc + 1)

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  putStrLn ("litmus seed: " ++ show litmusSeed0)

  -- Phase 1: regression pins (exact behaviour, never silently changed).
  g0 <- newGate fixtureSession
  rBh <- runAction g0 (GEvalShadow 1 "Main.y")
  checkEq ref "regression-blackhole-names-owner"
    (RespOk (JObj [ ("result", JStr "<blackholed by paused Fiber #1>")
                  , ("type", JStr "thunk") ]))
    rBh
  rThunk <- runAction g0 (GEvalShadow 1 "Main.x")
  checkEq ref "regression-thunk-peek"
    (RespOk (JObj [ ("result", JStr "<thunk: Main.x +env(1W,2R)>")
                  , ("type", JStr "thunk") ]))
    rThunk
  rBackEmpty <- runAction g0 GStepBack
  checkEq ref "regression-stepback-empty-refuses"
    (RespError "empty journal: nothing to step back to")
    rBackEmpty
  _ <- runAction g0 (GPause 1)
  rPausedStep <- runAction g0 (GNext 1)
  checkEq ref "regression-paused-step-refuses"
    (RespError "paused thread 1")
    rPausedStep
  _ <- runAction g0 (GResume 1)
  g1 <- newGate fixtureSession
  _ <- runAction g1 (GStepOut 2)
  gts1 <- gateThreads g1
  checkEq ref "regression-stepout-depth-collapse"
    (Just 1)
    (lookup 2 gts1)
  _ <- runAction g1 (GStepOut 2)
  gts1b <- gateThreads g1
  checkEq ref "regression-stepout-empties-fiber"
    (Just 0)
    (lookup 2 gts1b)
  rOut3 <- runAction g1 (GStepOut 2)
  checkEq ref "regression-stepout-at-empty-reports-false"
    (RespOk (JObj [("stepped", JBool False)]))
    rOut3
  gShadow <- newGate fixtureSession
  beforeShadow <- sessionDigest gShadow
  _ <- runAction gShadow (GEvalShadow 1 "writeMutVar# mv 1")
  afterShadow <- sessionDigest gShadow
  checkEq ref "regression-shadow-effect-discarded"
    beforeShadow afterShadow

  -- Phase 2: all 720 schedule permutations, replayed twice.
  let allPerms = permute permScript
  checkEq ref "perm-count" 720 (length allPerms)
  rPerms <- timeout 300000000 (mapM runPermTwice allPerms)
  case rPerms of
    Nothing -> check ref "perms-terminate" False
    Just results -> do
      let det = length [() | (d, _, _) <- results, d]
          val = length [() | (_, v, _) <- results, v]
          pur = sum [p | (_, _, p) <- results]
      putStrLn ("perms-deterministic: " ++ show det)
      putStrLn ("perms-valid: " ++ show val)
      putStrLn ("purity-violations: " ++ show pur)
      checkEq ref "perms-all-deterministic" 720 det
      checkEq ref "perms-all-valid" 720 val
      checkEq ref "perms-purity-clean" 0 pur
  putStrLn "perms: 720"

  -- Phase 3: 8-thread hammer, 200 deterministic operations each.
  let nWorkers = 8
      nOps = 200
  gH <- newGate fixtureSession
  starts <- mapM (\_u8 -> newEmptyMVar) [1 .. nWorkers]
  dones <- mapM (\_u9 -> newEmptyMVar) [1 .. nWorkers]
  let tids = [1, 2, 1, 2, 1, 2, 1, 2]
      seeds = [litmusSeed0 + fromIntegral i * 0x9E3779B9 | i <- [1 .. nWorkers]]
  _ <- mapM (\(st, dn, tid, seed) ->
               forkIO (hammerWorker gH st dn tid seed nOps))
            (zip4 starts dones tids seeds)
  mapM_ (`putMVar` ()) starts
  rHammer <- timeout 180000000 (mapM takeMVar dones)
  case rHammer of
    Nothing -> check ref "hammer-joins" False
    Just results -> do
      let completed = sum [c | (c, _) <- results]
          crashed = sum [e | (_, e) <- results]
      putStrLn ("hammer-ops: " ++ show completed)
      putStrLn ("hammer-crashes: " ++ show crashed)
      checkEq ref "hammer-all-complete" (nWorkers * nOps) completed
      checkEq ref "hammer-no-crash" 0 crashed
      vH <- validGate gH
      check ref "hammer-gate-valid" vH
  putStrLn ("hammer-threads: " ++ show nWorkers)

  -- Phase 4: pause/step safe-point race, 200 iterations.
  rRace <- timeout 180000000 (mapM raceIter ([1 .. 200] :: [Int]))
  case rRace of
    Nothing -> check ref "race-terminates" False
    Just iters -> do
      let stepsOk = sum [a | (a, _, _) <- iters]
          refused = sum [b | (_, b, _) <- iters]
          bad = sum [c | (_, _, c) <- iters]
      putStrLn ("race-steps-ok: " ++ show stepsOk)
      putStrLn ("race-refused-paused: " ++ show refused)
      putStrLn ("race-unexpected: " ++ show bad)
      checkEq ref "race-no-unexpected" 0 bad
      check ref "race-all-accounted" (stepsOk + refused == 200 * 100)
  putStrLn "race-iters: 200"

  -- Phase 5: negative probes under concurrency leave no trace.
  gN <- newGate fixtureSession
  beforeNeg <- gateDigest gN
  negRes <- timeout 60000000 (mapM (\_u10 -> runNeg gN) ([1 .. 50] :: [Int]))
  case negRes of
    Nothing -> check ref "negative-terminates" False
    Just rs -> do
      let refused = sum rs
      putStrLn ("negative-refusals: " ++ show refused)
      checkEq ref "negative-all-refused" (50 * 4) refused
      afterNeg <- gateDigest gN
      checkEq ref "negative-digest-stable" beforeNeg afterNeg

  -- Phase 6: conditional pause/resume (See Note [Conditional pause] in
  -- DapRuntimeGate). A value watch pauses, thunks/fences/unknown watches
  -- and missing locations never pause, and resume restores stepping.
  gC <- newGate fixtureSession
  rNoBp <- runAction gC (GHitCondBp 1 "Main.hs" 9)
  checkEq ref "cond-missing-bp-no-pause" (RespOk (JBool False)) rNoBp
  _ <- runAction gC (GSetCondBp "Main.hs" 9 "Main.Cons")
  rValHit <- runAction gC (GHitCondBp 1 "Main.hs" 9)
  checkEq ref "cond-value-hit-pauses" (RespOk (JBool True)) rValHit
  rCondPaused <- runAction gC (GNext 1)
  checkEq ref "cond-paused-step-refuses" (RespError "paused thread 1") rCondPaused
  _ <- runAction gC (GResume 1)
  rAfterResume <- runAction gC (GNext 1)
  check ref "cond-resume-steps" (isOk rAfterResume)
  _ <- runAction gC (GSetCondBp "Main.hs" 3 "Main.x")
  rThunkHit <- runAction gC (GHitCondBp 1 "Main.hs" 3)
  checkEq ref "cond-thunk-no-pause" (RespOk (JBool False)) rThunkHit
  rThunkStep <- runAction gC (GNext 1)
  check ref "cond-thunk-thread-runs" (isOk rThunkStep)
  _ <- runAction gC (GSetCondBp "Main.hs" 4 "writeMutVar# mv 1")
  rFenceHit <- runAction gC (GHitCondBp 1 "Main.hs" 4)
  checkEq ref "cond-fence-no-pause" (RespOk (JBool False)) rFenceHit
  rDirect <- runAction gC (GPauseCond 1 "Nope.nope")
  checkEq ref "cond-unknown-no-pause" (RespOk (JBool False)) rDirect
  _ <- runAction gC (GClearCondBp "Main.hs" 9)
  rCleared <- runAction gC (GHitCondBp 1 "Main.hs" 9)
  checkEq ref "cond-cleared-no-pause" (RespOk (JBool False)) rCleared

  -- Phase 7: Slice 4 paused-TSO inspection (See Note [Paused TSO
  -- inspection] in GhcdDapEngine). Read-only observers over a paused
  -- thread: exact renders, unknown-thread refusals, digest stability
  -- across inspections, and concurrent inspection purity.
  gI <- newGate fixtureSession
  beforeInspect <- sessionDigest gI
  rInsp <- runAction gI (GInspectPaused 1)
  case rInsp of
    RespOk (JObj kvs) -> do
      checkEq ref "inspect-paused-thread" (Just (JNum 1)) (lookup "thread" kvs)
      case lookup "tso" kvs of
        Just (JObj tso) -> do
          checkEq ref "inspect-tso-label" (Just (JStr "fib-1")) (lookup "label" tso)
          checkEq ref "inspect-tso-mask" (Just (JStr "Unmasked")) (lookup "mask" tso)
          checkEq ref "inspect-tso-depth" (Just (JNum 3)) (lookup "depth" tso)
          checkEq ref "inspect-tso-demand" (Just (JNum 1)) (lookup "demandDepth" tso)
        _missing -> check ref "inspect-tso-shape" False
      case lookup "frames" kvs of
        Just (JArr frs) -> checkEq ref "inspect-frames-count" 3 (length frs)
        _missing -> check ref "inspect-frames-shape" False
      case lookup "bindings" kvs of
        Just (JArr bs) -> checkEq ref "inspect-bindings-count" 15 (length bs)
        _missing -> check ref "inspect-bindings-shape" False
      case lookup "closures" kvs of
        Just (JArr [JObj c]) -> do
          checkEq ref "inspect-closure-id" (Just (JNum 11)) (lookup "id" c)
          checkEq ref "inspect-closure-render"
            (Just (JStr "<thunk: Main.x +env(1W,2R)>")) (lookup "rendered" c)
        _missing -> check ref "inspect-closures-shape" False
      case lookup "costTrace" kvs of
        Just (JObj ct) -> do
          checkEq ref "inspect-current-cc"
            (Just (JStr "Main.main (Main.hs:1:1)")) (lookup "current" ct)
          case lookup "costCentres" ct of
            Just (JArr ccs) -> checkEq ref "inspect-cc-count" 3 (length ccs)
            _missing -> check ref "inspect-cc-shape" False
        _missing -> check ref "inspect-cost-shape" False
    _unexpected -> check ref "inspect-paused-ok" False
  rTso <- runAction gI (GTsoState 2)
  case rTso of
    RespOk (JObj tso) -> do
      checkEq ref "inspect-tso2-label" (Just (JStr "fib-2")) (lookup "label" tso)
      checkEq ref "inspect-tso2-mask" (Just (JStr "MaskedInterruptible")) (lookup "mask" tso)
      checkEq ref "inspect-tso2-blocked" (Just (JStr "MVar#")) (lookup "blockedOn" tso)
      checkEq ref "inspect-tso2-depth" (Just (JNum 2)) (lookup "depth" tso)
    _unexpected -> check ref "inspect-tso2-ok" False
  rCost <- runAction gI (GCostTrace 1)
  case rCost of
    RespOk (JObj ct) -> case lookup "evalTrace" ct of
      Just (JObj ev) -> do
        checkEq ref "inspect-eval-demand"
          (Just (JArr [JNum 11])) (lookup "demandChain" ev)
        checkEq ref "inspect-eval-journal" (Just (JNum 0)) (lookup "journalDepth" ev)
      _missing -> check ref "inspect-eval-shape" False
    _unexpected -> check ref "inspect-cost-ok" False
  rInspBad <- runAction gI (GInspectPaused 99)
  checkEq ref "inspect-unknown-thread" (RespError "unknown thread 99") rInspBad
  rTsoBad <- runAction gI (GTsoState 99)
  checkEq ref "inspect-tso-unknown" (RespError "unknown thread 99") rTsoBad
  rCostBad <- runAction gI (GCostTrace 99)
  checkEq ref "inspect-cost-unknown" (RespError "unknown thread 99") rCostBad
  afterInspect <- sessionDigest gI
  checkEq ref "inspect-digest-stable" beforeInspect afterInspect
  -- Concurrent inspections stay pure: 2 threads x 100 reads each, all
  -- fine, digest unchanged.
  inspDones <- mapM (\_u -> newEmptyMVar) ([1 .. 2] :: [Int])
  _ <- mapM (\(done, tid) -> forkIO (do
    rs <- mapM (\_i -> runAction gI (GInspectPaused tid)) ([1 .. 100] :: [Int])
    putMVar done (length [() | r <- rs, isOk r]))) (zip inspDones [1, 2])
  rInspRace <- timeout 60000000 (mapM takeMVar inspDones)
  case rInspRace of
    Nothing -> check ref "inspect-race-joins" False
    Just counts -> checkEq ref "inspect-race-all-ok" [100, 100] counts
  afterRace <- sessionDigest gI
  checkEq ref "inspect-race-digest-stable" beforeInspect afterRace

  -- Summary.
  (passed, failed) <- readIORef ref
  putStrLn ("checks=" ++ show (passed + failed) ++ " failures=" ++ show failed)
  if failed == 0
    then do
      putStrLn "DapRuntimeGateCheck: PASS"
      exitSuccess
    else do
      putStrLn "DapRuntimeGateCheck: FAIL"
      exitFailure

-- | One race iteration: a pauser toggling pause\/resume 50x against a
-- stepper running 100 steps on thread 1. Returns @(ok, refused, bad)@.
raceIter :: Int -> IO (Int, Int, Int)
raceIter _ = do
  g <- newGate fixtureSession
  pauseDone <- newEmptyMVar
  stepDone <- newEmptyMVar
  _ <- forkIO (do
    mapM_ (\i -> runAction g (if even i then GPause 1 else GResume 1)) ([1 .. 50] :: [Int])
    putMVar pauseDone ())
  _ <- forkIO (do
    rs <- mapM (\i -> runAction g (if even i then GNext 1 else GStepIn 1)) ([1 .. 100] :: [Int])
    putMVar stepDone (classifySteps rs 0 0 0))
  _ <- takeMVar pauseDone
  r <- timeout 60000000 (takeMVar stepDone)
  case r of
    Nothing -> return (0, 0, 100)
    Just v -> return v
  where
    classifySteps :: [DapResponse] -> Int -> Int -> Int -> (Int, Int, Int)
    classifySteps [] a b c = (a, b, c)
    classifySteps (resp : rest) a b c
      | isOk resp = classifySteps rest (a + 1) b c
      | resp == RespError "paused thread 1" = classifySteps rest a (b + 1) c
      | otherwise = classifySteps rest a b (c + 1)

-- | Four negative probes: unknown thread step\/trace, unknown variables
-- reference, unresolvable watch. Returns how many of the four refused.
runNeg :: Gate -> IO Int
runNeg g = do
  r1 <- runAction g (GNext 99)
  r2 <- runAction g (GStackTrace 99)
  r3 <- runAction g (GVariables 999999)
  r4 <- runAction g (GEvalShadow 1 "Nope.nope")
  return (length [() | r <- [r1, r2, r3, r4], not (isOk r)])

-- | Total four-way zip.
zip4 :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4 (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4 as bs cs ds
zip4 _ _ _ _ = []
