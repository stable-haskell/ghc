-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE InterruptibleFFI #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Bound-task FFI proof corpus (Goal 0028, boundproof slice).
--
-- STATUS: acceptance prep; native capture + JVM differential are QUEUED
-- (see notes/evidence/boundtask/0028-boundproof-matrix.md), NOT run.
--
-- Ten legs observe OS-thread identity (C registry ids) and thread-local
-- storage across unsafe/safe/interruptible boundaries. Identity evidence
-- is pthread/TLS-observed through @btproof_probe.c@ only: this module
-- deliberately never consults 'isCurrentThreadBound' or any flag-only
-- shortcut. Every observation is emitted raw; the only hard failures
-- are protocol-integrity trips (C hang-guard timeout, spin-fuel
-- exhaustion, ABI mismatch), which indicate a broken fixture or
-- environment, never a semantic verdict. Semantic hypotheses live in
-- the matrix record, labeled as hypotheses.
--
-- Capture profile (pinned at capture time, not here): threaded RTS.
module BtProofEntry
  ( LegResult
  , btproofAbi
  , legRoundtrip
  , legForkProgress
  , legErrno
  , legMaskMatrix
  , legLeases
  , legRepeatFlush
  , legCommonWorker
  , legTlsIsolation
  , legReturnBeforeBind
  , legCap0
  ) where

import Control.Concurrent
  ( MVar, forkIO, forkOS, newEmptyMVar, putMVar, takeMVar
  , threadDelay, tryTakeMVar, yield
  )
import Control.Exception
  ( Exception, SomeException, allowInterrupt, mask, throwTo, try
  , uninterruptibleMask
  )
import Control.Monad (unless, when)
import Foreign.C.Error (Errno (Errno), getErrno)
import Foreign.C.Types (CInt (CInt), CUChar (CUChar), CUInt (CUInt), CULLong (CULLong))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr)
import System.Mem (performGC)

-- ---------------------------------------------------------------------------
-- FFI surface (btproof_probe.c; every call bounded, see header contract)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "btproof_abi_version" c_abi :: IO CInt

foreign import ccall unsafe "btproof_self_id" c_selfUnsafe :: IO CInt
foreign import ccall safe "btproof_self_id" c_selfSafe :: IO CInt

foreign import ccall unsafe "btproof_tls_set" c_tlsSetU :: CULLong -> IO ()
foreign import ccall unsafe "btproof_tls_get" c_tlsGetU :: IO CULLong
foreign import ccall safe "btproof_tls_get" c_tlsGetS :: IO CULLong

foreign import ccall safe "btproof_sleep_ms" c_sleepSafe :: CUInt -> IO CInt

foreign import ccall unsafe "btproof_fail_errno" c_failUnsafe :: CInt -> IO CInt
foreign import ccall safe "btproof_fail_errno" c_failSafe :: CInt -> IO CInt

foreign import ccall safe "btproof_gate_wait" c_gateWaitSafe :: CInt -> CInt -> IO CInt
foreign import ccall interruptible "btproof_gate_wait" c_gateWaitIntr :: CInt -> CInt -> IO CInt
foreign import ccall unsafe "btproof_gate_open" c_gateOpenU :: CInt -> IO CInt
foreign import ccall safe "btproof_gate_open" c_gateOpenS :: CInt -> IO CInt
foreign import ccall unsafe "btproof_gate_entered" c_gateEntered :: CInt -> IO CInt
foreign import ccall unsafe "btproof_gate_reset" c_gateReset :: CInt -> IO CInt

foreign import ccall unsafe "btproof_overlap_enter" c_ovEnter :: IO CInt
foreign import ccall unsafe "btproof_overlap_leave" c_ovLeave :: IO CInt
foreign import ccall unsafe "btproof_overlap_max" c_ovMax :: IO CInt
foreign import ccall unsafe "btproof_overlap_reset" c_ovReset :: IO ()

foreign import ccall safe "btproof_fill" c_fillSafe :: Ptr CUChar -> CUInt -> CUChar -> IO CInt

-- ---------------------------------------------------------------------------
-- Shared helpers
-- ---------------------------------------------------------------------------

-- | One leg's observations: @(field, value)@ pairs; the launcher prefixes
-- the leg name and flushes after each leg.
type LegResult = [(String, String)]

-- | Gate assignment (matches btproof_probe.h).
gateFork, gateMask, gateOverlap, gateCap0 :: CInt
gateFork = 0
gateMask = 1
gateOverlap = 2
gateCap0 = 3

-- | C-side hang-guard budget (ms) for every gate wait. A return code of 1
-- means the guard tripped: the leg fails loudly (fixture/environment bug).
hangMs :: CInt
hangMs = 5000

-- | Spin fuel for Haskell-side rendezvous (entered-count, MVar polls).
-- Exhaustion fails loudly; it never silently degrades an observation.
spinFuel :: Int
spinFuel = 500000

btproofAbi :: IO Int
btproofAbi = do
  CInt n <- c_abi
  pure (fromIntegral n)

trip :: String -> IO a
trip what = ioError (userError ("btproof protocol trip: " ++ what))

-- | Spin (yielding) until @probe@ reaches @want@, or the fuel runs out.
spinFor :: IO CInt -> CInt -> IO CInt
spinFor probe want = go spinFuel
  where
    go fuel = do
      v <- probe
      if v >= want
        then pure v
        else if fuel <= 0
          then trip "rendezvous fuel exhausted"
          else yield >> go (fuel - 1)

-- | Bounded takeMVar: spin-try with fuel, then trip (never hang silently).
takeFuel :: MVar a -> IO a
takeFuel mv = go spinFuel
  where
    go fuel = do
      hit <- tryTakeMVar mv
      case hit of
        Just v -> pure v
        Nothing ->
          if fuel <= 0
            then trip "MVar fuel exhausted"
            else yield >> go (fuel - 1)

-- | Drain a gate (wait until no waiter is inside), then relatch it.
drainGate :: CInt -> IO ()
drainGate g = do
  _ <- spinDown
  _ <- c_gateReset g
  pure ()
  where
    spinDown = go spinFuel
    go fuel = do
      v <- c_gateEntered g
      if v <= 0
        then pure v
        else if fuel <= 0
          then trip "gate drain fuel exhausted"
          else yield >> go (fuel - 1)

requireOpened :: String -> CInt -> IO ()
requireOpened leg rc =
  unless (rc == 0) (trip (leg ++ ": gate hang-guard tripped, rc=" ++ show rc))

-- | Async token thrown at mask-matrix children. A dedicated type keeps the
-- inner/outer observations precise (no confusion with RTS exceptions).
data BtProofAsync = BtProofAsync
  deriving (Show)

instance Exception BtProofAsync

showThrown :: Either SomeException a -> String
showThrown = either (\e -> "LEFT:" ++ show e) (const "RIGHT")

-- ---------------------------------------------------------------------------
-- Leg 1: unsafe -> SAFE -> unsafe roundtrip on the bound main thread
-- ---------------------------------------------------------------------------

-- | unsafe, safe, unsafe self-id plus unsafe/safe TLS reads. A safe call
-- from a bound thread runs on a worker OS thread, so the safe id must
-- differ while the two unsafe ids (bound thread) agree; the bound TLS
-- cell is stable across the roundtrip.
legRoundtrip :: IO LegResult
legRoundtrip = do
  c_tlsSetU 45057 -- 0xB001, bound cell via unsafe
  u1 <- c_selfUnsafe
  s <- c_selfSafe
  u2 <- c_selfUnsafe
  tu1 <- c_tlsGetU
  ts <- c_tlsGetS
  tu2 <- c_tlsGetU
  pure
    [ ("unsafe1", show u1)
    , ("safe", show s)
    , ("unsafe2", show u2)
    , ("boundStable", show (u1 == u2))
    , ("safeElsewhere", show (s /= u1))
    , ("tlsBound1", show tu1)
    , ("tlsSafe", show ts)
    , ("tlsBound2", show tu2)
    , ("tlsBoundStable", show (tu1 == tu2 && tu1 == 45057))
    ]

-- ---------------------------------------------------------------------------
-- Leg 2: forkIO progress + GC while main is inside a safe C wait
-- ---------------------------------------------------------------------------

legForkProgress :: IO LegResult
legForkProgress = do
  _ <- c_gateReset gateFork
  done <- newEmptyMVar
  _ <- forkIO $ do
    performGC
    let total = sum [1 .. 10000 :: Int]
    putMVar done total
    _ <- c_gateOpenU gateFork
    pure ()
  rc <- c_gateWaitSafe gateFork hangMs
  requireOpened "forkProgress" rc
  total <- takeFuel done
  drainGate gateFork
  pure [("rc", show rc), ("childSum", show (total :: Int))]

-- ---------------------------------------------------------------------------
-- Leg 3: errno across unsafe/safe failures
-- ---------------------------------------------------------------------------

legErrno :: IO LegResult
legErrno = do
  _ <- c_failSafe 22 -- EINVAL
  Errno eSafe <- getErrno
  _ <- c_failUnsafe 2 -- ENOENT
  Errno eUnsafe <- getErrno
  pure [("safe", show eSafe), ("unsafe", show eUnsafe)]

-- ---------------------------------------------------------------------------
-- Leg 4: ordinary-safe vs interruptible x mask-state matrix
-- ---------------------------------------------------------------------------

data CallKind = OrdinarySafe | Intr deriving (Show)

data MaskCell = Unmasked | MaskIntr | MaskUnintr deriving (Show)

-- | Run one matrix cell. Protocol (race-free by construction): the child
-- signals ready, then blocks in C under the cell mask; the parent spins
-- until the C waiter count proves the child is inside, forks the
-- thrower, takes the thrower's attempting-MVar (proving throwTo was
-- invoked while the child was blocked), and only then opens the gate.
-- inner=LEFT means delivered during the call; inner=RIGHT + post=LEFT
-- means deferred past return. The abandoned interruptible waiter (if
-- any) still holds the gate until the open, so every cell drains.
runCell :: CallKind -> MaskCell -> IO LegResult
runCell kind cell = do
  _ <- c_gateReset gateMask
  ready <- newEmptyMVar
  attempting <- newEmptyMVar
  thrownDone <- newEmptyMVar
  innerM <- newEmptyMVar
  postM <- newEmptyMVar
  let call = case kind of
        OrdinarySafe -> c_gateWaitSafe gateMask hangMs
        Intr -> c_gateWaitIntr gateMask hangMs
      applyMask :: ((forall a. IO a -> IO a) -> IO ()) -> IO ()
      applyMask action = case cell of
        Unmasked -> action (\io -> io)
        MaskIntr -> mask action
        MaskUnintr -> uninterruptibleMask action
  child <- forkIO $ applyMask $ \restore -> do
    putMVar ready ()
    r <- try call
    case r of
      Left (_ :: SomeException) -> putMVar innerM (showThrown r)
      Right rc -> do
        putMVar innerM ("RIGHT:" ++ show rc)
        when (rc == 1) (trip "maskMatrix: hang-guard tripped in cell")
    p <- try (restore (takeMVar thrownDone >> allowInterrupt >> pure ()))
    putMVar postM (showThrown (p :: Either SomeException ()))
  takeFuel ready
  entered <- spinFor (c_gateEntered gateMask) 1
  _ <- forkIO $ do
    putMVar attempting ()
    throwTo child BtProofAsync
    putMVar thrownDone ()
  takeFuel attempting
  _ <- c_gateOpenU gateMask
  inner <- takeFuel innerM
  post <- takeFuel postM
  takeFuel thrownDone
  drainGate gateMask
  let prefix = show kind ++ "." ++ show cell
  pure
    [ (prefix ++ ".entered", show entered)
    , (prefix ++ ".inner", inner)
    , (prefix ++ ".post", post)
    ]

legMaskMatrix :: IO LegResult
legMaskMatrix =
  concat <$> sequence
    [ runCell OrdinarySafe Unmasked
    , runCell OrdinarySafe MaskIntr
    , runCell OrdinarySafe MaskUnintr
    , runCell Intr Unmasked
    , runCell Intr MaskIntr
    , runCell Intr MaskUnintr
    ]

-- ---------------------------------------------------------------------------
-- Leg 5: caller-owned span lease across a safe call
-- ---------------------------------------------------------------------------

legLeases :: IO LegResult
legLeases =
  allocaBytes 64 $ \buf -> do
    fillBytes buf 165 64 -- 0xA5 poison: every observed byte must come from C
    rc <- c_fillSafe buf 64 66 -- 0x42 payload
    bytes <- peekArray 64 buf
    let payload = take 63 bytes
        term = bytes !! 63
    single <- allocaBytes 1 $ \one -> do
      fillBytes one 165 1
      rc1 <- c_fillSafe one 1 66
      term1 <- peekArray 1 one
      pure (rc1, term1)
    pure
      [ ("rc", show rc)
      , ("payloadBytes", show (length (filter (== 66) payload)))
      , ("terminated", show (term == (0 :: CUChar)))
      , ("singleRc", show (fst single))
      , ("singleTerminated", show (snd single == [0]))
      ]

-- ---------------------------------------------------------------------------
-- Leg 6: repeat iterations (state-leak sweep)
-- ---------------------------------------------------------------------------

-- | Five identical iterations: bound unsafe id/TLS must be iteration-
-- stable; safe ids are emitted raw (worker reuse is informational).
legRepeatFlush :: IO LegResult
legRepeatFlush = do
  c_tlsSetU 12345
  iters <- mapM iteration [1 .. 5 :: Int]
  let unsafeIds = map (\(u, _, _) -> u) iters
      stable = and (zipWith (==) unsafeIds (drop 1 unsafeIds))
  pure $
    concatMap (\(n, (u, s, t)) ->
      [ ("iter" ++ show n ++ ".unsafe", show u)
      , ("iter" ++ show n ++ ".safe", show s)
      , ("iter" ++ show n ++ ".tls", show t)
      ]) (zip [1 :: Int ..] iters)
    ++ [("boundStable", show stable)]
  where
    iteration _ = do
      u <- c_selfUnsafe
      s <- c_selfSafe
      t <- c_tlsGetU
      pure (u, s, t)

-- ---------------------------------------------------------------------------
-- Leg 7: common-worker negative (concurrent safe calls must overlap)
-- ---------------------------------------------------------------------------

-- | Two children enter the overlap region, then both block in the gate;
-- the parent opens only after the C waiter count proves both are
-- inside. maxDepth 2 refutes a serializing single common worker.
legCommonWorker :: IO LegResult
legCommonWorker = do
  _ <- c_gateReset gateOverlap
  c_ovReset
  readyA <- newEmptyMVar
  readyB <- newEmptyMVar
  doneA <- newEmptyMVar
  doneB <- newEmptyMVar
  let child ready done = do
        putMVar ready ()
        _ <- c_ovEnter
        rc <- c_gateWaitSafe gateOverlap hangMs
        _ <- c_ovLeave
        putMVar done rc
  _ <- forkIO (child readyA doneA)
  _ <- forkIO (child readyB doneB)
  takeFuel readyA
  takeFuel readyB
  entered <- spinFor (c_gateEntered gateOverlap) 2
  during <- c_ovMax
  _ <- c_gateOpenU gateOverlap
  rcA <- takeFuel doneA
  rcB <- takeFuel doneB
  requireOpened "commonWorker.A" rcA
  requireOpened "commonWorker.B" rcB
  after <- c_ovMax
  drainGate gateOverlap
  pure
    [ ("entered", show entered)
    , ("maxDuring", show during)
    , ("maxAfter", show after)
    ]

-- ---------------------------------------------------------------------------
-- Leg 8: TLS isolation across yield/MVar
-- ---------------------------------------------------------------------------

-- | Bound main cell vs forkOS-bound child cell across yields and MVar
-- roundtrips (both stable, values independent), plus a forkIO unbound
-- migration probe whose values are variance-tolerant (informational).
legTlsIsolation :: IO LegResult
legTlsIsolation = do
  c_tlsSetU 45057 -- 0xB001 main cell
  ping <- newEmptyMVar
  pong <- newEmptyMVar
  childVal <- newEmptyMVar
  _ <- forkOS $ do
    c_tlsSetU 50209 -- 0xC411 child cell
    putMVar ping ()
    takeFuel pong
    yield
    putMVar ping ()
    takeFuel pong
    threadDelay 0
    v <- c_tlsGetU
    putMVar childVal v
  takeFuel ping
  yield
  putMVar pong ()
  takeFuel ping
  threadDelay 0
  putMVar pong ()
  cv <- takeFuel childVal
  mv <- c_tlsGetU
  -- Unbound migration probe: ids/values across scheduling points.
  mu <- newEmptyMVar
  _ <- forkIO $ do
    c_tlsSetU 99991
    i1 <- c_selfUnsafe
    v1 <- c_tlsGetU
    yield
    i2 <- c_selfUnsafe
    v2 <- c_tlsGetU
    putMVar mu (i1, v1, i2, v2)
  (i1, v1, i2, v2) <- takeFuel mu
  pure
    [ ("mainAfter", show mv)
    , ("mainStable", show (mv == 45057))
    , ("childAfter", show cv)
    , ("childStable", show (cv == 50209))
    , ("cellsDiffer", show (mv /= cv))
    , ("unbound.id1", show i1)
    , ("unbound.val1", show v1)
    , ("unbound.id2", show i2)
    , ("unbound.val2", show v2)
    ]

-- ---------------------------------------------------------------------------
-- Leg 9: return-before-bind (rapid native returns)
-- ---------------------------------------------------------------------------

-- | 200 alternating unsafe/safe roundtrips: every unsafe observation must
-- still name the bound thread (no stale generation), safe ids emitted.
legReturnBeforeBind :: IO LegResult
legReturnBeforeBind = do
  first <- c_selfUnsafe
  go first 0 200
  where
    go :: CInt -> Int -> Int -> IO LegResult
    go first mism 0 = do
      s <- c_selfSafe
      pure
        [ ("iters", "200")
        , ("boundId", show first)
        , ("unsafeMismatch", show (mism :: Int))
        , ("safeSample", show s)
        ]
    go first mism n = do
      u <- c_selfUnsafe
      _ <- c_selfSafe
      let mism' = if u == first then mism else mism + 1
      go first mism' (n - 1)

-- ---------------------------------------------------------------------------
-- Leg 10: bound-READY-while-helper-owns-cap0
-- ---------------------------------------------------------------------------

-- | Bound main parks inside a safe gate wait; the forkIO helper sleeps
-- (progress evidence), opens the gate through a *safe* call, and
-- reports. Main must observe the open, never the hang-guard.
legCap0 :: IO LegResult
legCap0 = do
  _ <- c_gateReset gateCap0
  done <- newEmptyMVar
  _ <- forkIO $ do
    slept <- c_sleepSafe 50
    opened <- c_gateOpenS gateCap0
    putMVar done (slept, opened)
  rc <- c_gateWaitSafe gateCap0 hangMs
  requireOpened "cap0" rc
  (slept, opened) <- takeFuel done
  drainGate gateCap0
  pure
    [ ("rc", show rc)
    , ("helperSlept", show slept)
    , ("helperOpened", show opened)
    ]
