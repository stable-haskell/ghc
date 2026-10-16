-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native\/JVM driver for real allocation-counter observations: every
-- row comes from the pinned getter @getThreadAllocationCounter#@
-- (@stg_getThreadAllocationCounterzh@), never from projecting an
-- input. Exact arms print observed values (both runtimes must print
-- identical rows); approx-robust arms print predicates plus retention
-- checksums (both runtimes must print @1@ plus identical checksums).
--
-- Exact arms (tight set-then-get, no allocation between primops):
--
-- > self <V> <O>          O == V, V over zero\/small\/wrap-adjacent
-- > other-self <V> <O>    O == V via the other-entry on our own tid
--
-- Approx-robust arms (native accuracy is ~4KiB; thresholds carry a
-- large margin, and raw deltas are never printed):
--
-- > other-cross-target <P>      P == 1: peer reads our other-set value
-- > other-cross-main <P> <CS>   P == 1: our counter only fell; CS retains
-- > retained-big <P> <CS>       P == 1: ~1.8MB retained drives us negative
-- > retained-wrap <P> <CS>      P == 1: minBound+100k wraps positive
-- > retained-mono <P> <CS1> <CS2>  P == 1: two retains strictly decrease
--
-- Deterministic stdout; no timing or GC-count assumptions. Allocation
-- LIMITS stay refused scope and are not exercised.
-- Charging continuation rows (REAL observations, no constant projections):
--
-- > read <observed>
-- > setread <installed> <observed>
-- > alloc <installed> <n> <c0> <c1> <delta> <size> <checksum>
-- > wrap <installed> <n> <c0> <c1> <delta> <size> <checksum>
-- > other <installed> <n> <c0> <c1> <delta> <size> <checksum>
--
-- where @delta = c0 - c1@ (boxed 'Int64' subtraction on observed values).
-- @read@ is the ambient counter at program start (counts down from 0 as the
-- program allocates). @setread@ is the set-then-read install control.
-- @alloc@ brackets a real @n@-byte 'newByteArray#' allocation (byte 0
-- written/read back into @checksum@; empty arrays report @-1@) with
-- current-thread reads. @wrap@ is the same runner anchored at @maxBound@
-- and @minBound + 8@ to observe counter behavior at the extremes (whether
-- the @minBound + 8@ row wraps natively is whatever the leased capture
-- prints: uncooked). @other@ brackets a real allocation with boxed
-- other-target reads (@getAllocationCounterFor@) around a
-- 'setAllocationCounterFor' install on our own 'ThreadId' (the raw
-- other-thread getter primop is module-private to
-- @GHC.Internal.AllocationLimitHandler@).
--
-- NO expected values are recorded for the new rows: native outputs are
-- UNCOOKED and captured only under the integrator-owned lease. No
-- native-vs-JVM equality is claimed here (native accounting is accurate
-- only to about 4Kbytes; other-target reads on a running thread ignore its
-- current nursery chunk). Legacy projection rows are NOT preserved:
-- the exact self/other-self arms above replace them with real observations.
module Main where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (evaluate)
import Entry
  ( entryOtherSelf64, entryReadCurrent, entrySelf64
  , entrySetCurrent, entrySetOther
  , entryAllocDelta, entryReadSelf, entrySetReadSelf, entryTouchAlloc
  )
import GHC.Conc.Sync (ThreadId (..), myThreadId)
import GHC.Exts (Int (I#))
import GHC.Int (Int64 (I64#))
import GHC.Internal.AllocationLimitHandler (getAllocationCounterFor, setAllocationCounterFor)
import GHC.Types (IO (..))

-- ------------------------------------------------------------------
-- Primop runners (unboxed entries wrapped once in IO).
-- ------------------------------------------------------------------

{-# NOINLINE runSelf64 #-}
runSelf64 :: Int64 -> IO Int64
runSelf64 (I64# v) = IO $ \s0 -> case entrySelf64 v s0 of
  (# s1, c #) -> (# s1, I64# c #)

{-# NOINLINE runOtherSelf64 #-}
runOtherSelf64 :: Int64 -> IO Int64
runOtherSelf64 (I64# v) = IO $ \s0 -> case entryOtherSelf64 v s0 of
  (# s1, c #) -> (# s1, I64# c #)

{-# NOINLINE setCurrent #-}
setCurrent :: Int64 -> IO ()
setCurrent (I64# v) = IO $ \s0 -> case entrySetCurrent v s0 of
  s1 -> (# s1, () #)

{-# NOINLINE readCurrent #-}
readCurrent :: IO Int64
readCurrent = IO $ \s0 -> case entryReadCurrent s0 of
  (# s1, c #) -> (# s1, I64# c #)

{-# NOINLINE setOther #-}
setOther :: Int64 -> ThreadId -> IO ()
setOther (I64# v) (ThreadId tid) = IO $ \s0 ->
  case entrySetOther v tid s0 of
    s1 -> (# s1, () #)

-- ------------------------------------------------------------------
-- Retained allocations: strict boxes built in IO (no fusion, no
-- static precomputation), forced at build, checksummed after the
-- counter read so the whole structure stays alive across it.
-- ------------------------------------------------------------------

data Box = Box !Int !Int !Int !Int

{-# NOINLINE checksum #-}
checksum :: [Box] -> Int
checksum = go 0
  where
    go :: Int -> [Box] -> Int
    go acc [] = acc
    go acc (Box a b c d : rest) =
      let acc' = acc + a + b + c + d
      in acc' `seq` go acc' rest

{-# NOINLINE retainBoxes #-}
retainBoxes :: Int -> IO [Box]
retainBoxes n = go n []
  where
    go :: Int -> [Box] -> IO [Box]
    go k acc
      | k <= 0 = pure acc
      | otherwise = do
          b <- evaluate (Box k (k + 1) (k + 2) (k + 3))
          go (k - 1) (b : acc)

-- ------------------------------------------------------------------
-- Arms.
-- ------------------------------------------------------------------

{-# NOINLINE observeSelf #-}
observeSelf :: Int64 -> IO ()
observeSelf v = do
  o <- runSelf64 v
  putStrLn ("self " ++ show v ++ " " ++ show o)

{-# NOINLINE observeOtherSelf #-}
observeOtherSelf :: Int64 -> IO ()
observeOtherSelf v = do
  o <- runOtherSelf64 v
  putStrLn ("other-self " ++ show v ++ " " ++ show o)

-- Cross-thread targeting: no pinned other-thread getter exists, so
-- the peer reads itself after we set it. MVars order set-before-read.
workerMark, mainMark, crossBound :: Int64
workerMark = 5000000000000
mainMark = 1111111111111
crossBound = 4194304

crossMainN :: Int
crossMainN = 8000

{-# NOINLINE observeOtherCross #-}
observeOtherCross :: IO ()
observeOtherCross = do
  goBox <- newEmptyMVar
  doneBox <- newEmptyMVar
  setCurrent mainMark
  mainRet <- retainBoxes crossMainN
  tid <- forkIO $ do
    takeMVar goBox
    o <- readCurrent
    putMVar doneBox o
  setOther workerMark tid
  putMVar goBox ()
  ow <- takeMVar doneBox
  om <- readCurrent
  cs <- evaluate (checksum mainRet)
  let predTarget = if ow <= workerMark && workerMark - ow < crossBound
        then (1 :: Int) else 0
      predMain = if om < mainMark then (1 :: Int) else 0
  putStrLn ("other-cross-target " ++ show predTarget)
  putStrLn ("other-cross-main " ++ show predMain ++ " " ++ show cs)

bigN :: Int
bigN = 15000

bigThreshold :: Int64
bigThreshold = 262144

{-# NOINLINE observeRetainedBig #-}
observeRetainedBig :: IO ()
observeRetainedBig = do
  setCurrent 0
  xs <- retainBoxes bigN
  o <- readCurrent
  cs <- evaluate (checksum xs)
  let delta = 0 - o
      predBig = if o < 0 && delta > bigThreshold then (1 :: Int) else 0
  putStrLn ("retained-big " ++ show predBig ++ " " ++ show cs)

{-# NOINLINE observeRetainedWrap #-}
observeRetainedWrap :: IO ()
observeRetainedWrap = do
  setCurrent (minBound + 100000)
  xs <- retainBoxes bigN
  o <- readCurrent
  cs <- evaluate (checksum xs)
  let predWrap = if o > 0 then (1 :: Int) else 0
  putStrLn ("retained-wrap " ++ show predWrap ++ " " ++ show cs)

monoMark :: Int64
monoMark = 1000000000000

monoN1, monoN2 :: Int
monoN1 = 7000
monoN2 = 8000

{-# NOINLINE observeRetainedMono #-}
observeRetainedMono :: IO ()
observeRetainedMono = do
  setCurrent monoMark
  xs1 <- retainBoxes monoN1
  o1 <- readCurrent
  xs2 <- retainBoxes monoN2
  o2 <- readCurrent
  cs1 <- evaluate (checksum xs1)
  cs2 <- evaluate (checksum xs2)
  let predMono = if o1 < monoMark && o2 < o1 then (1 :: Int) else 0
  putStrLn ("retained-mono " ++ show predMono
    ++ " " ++ show cs1 ++ " " ++ show cs2)

{-# NOINLINE runReadSelf #-}
runReadSelf :: IO Int64
runReadSelf = IO $ \s0 -> case entryReadSelf s0 of
  (# s1, c #) -> (# s1, I64# c #)

{-# NOINLINE runSetReadSelf #-}
runSetReadSelf :: Int64 -> IO Int64
runSetReadSelf (I64# v) = IO $ \s0 -> case entrySetReadSelf v s0 of
  (# s1, c #) -> (# s1, I64# c #)

{-# NOINLINE runAllocDelta #-}
runAllocDelta :: Int64 -> Int -> IO (Int64, Int64, Int, Int)
runAllocDelta (I64# v) (I# n) = IO $ \s0 -> case entryAllocDelta v n s0 of
  (# s1, c0, c1, sz, ck #) -> (# s1, (I64# c0, I64# c1, I# sz, I# ck) #)

{-# NOINLINE runTouchAlloc #-}
runTouchAlloc :: Int -> IO (Int, Int)
runTouchAlloc (I# n) = IO $ \s0 -> case entryTouchAlloc n s0 of
  (# s1, sz, ck #) -> (# s1, (I# sz, I# ck) #)

main :: IO ()
main = do
  mapM_ observeSelf
    [ 0, 1000, -7, 2000, -1
    , maxBound, minBound, maxBound - 1, minBound + 1
    ]
  mapM_ observeOtherSelf [2000, -1]
  observeOtherCross
  observeRetainedBig
  observeRetainedWrap
  observeRetainedMono
  c0 <- runReadSelf
  putStrLn ("read " ++ show c0)
  observeSetRead 0
  observeSetRead (-7)
  observeAlloc "alloc" 0 0
  observeAlloc "alloc" 0 1
  observeAlloc "alloc" 0 8
  observeAlloc "alloc" 0 9
  observeAlloc "wrap" maxBound 8
  observeAlloc "wrap" (minBound + 8) 8
  tid <- myThreadId
  observeOther tid 0 8
  observeOther tid 0 0
  where
    observeSetRead v = do
      c <- runSetReadSelf v
      putStrLn ("setread " ++ show v ++ " " ++ show c)
    observeAlloc tag installed n = do
      (c0, c1, sz, ck) <- runAllocDelta installed n
      putStrLn (tag ++ " " ++ show installed ++ " " ++ show n
        ++ " " ++ show c0 ++ " " ++ show c1 ++ " " ++ show (c0 - c1)
        ++ " " ++ show sz ++ " " ++ show ck)
    observeOther tid installed n = do
      setAllocationCounterFor installed tid
      c0 <- getAllocationCounterFor tid
      (sz, ck) <- runTouchAlloc n
      c1 <- getAllocationCounterFor tid
      putStrLn ("other " ++ show installed ++ " " ++ show n
        ++ " " ++ show c0 ++ " " ++ show c1 ++ " " ++ show (c0 - c1)
        ++ " " ++ show sz ++ " " ++ show ck)
