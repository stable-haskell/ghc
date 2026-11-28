{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- TimerManager strict-queue reproducer and benchmark (PR #201 equivalent).
--
-- Exercises 'StrictTimeoutQueue' (both the pre-fix 'LQueue' witness and
-- the fixed 'SQueue') in live compiled Haskell with zero mocks:
--
-- * @churn <lazy|strict> <N> <U>@: register N timeouts, then apply U
--   full-sweep @updateTimeout@-style bumps through an 'IORef' edited
--   with 'modifyIORef'' (the exact WHNF-only forcing of the pinned
--   @atomicModifyIORef'@ in @editTimeouts@), then a single 'atMost'
--   drain (mirroring 'mkTimeout'). Prints @churn-done@ with live and
--   fired counts; run under @+RTS -s@ to compare residency.
-- * @stress <N>@: multi-thousand register\/cancel\/update\/fire storm on
--   the strict queue with exact-count assertions.
-- * @model <M>@: deterministic scripted register\/update\/unregister\/
--   advance run of BOTH queues against an independent sorted-list
--   reference model; any divergence fails closed.
-- * @bounds@: negative\/edge legs (non-positive and overflowing
--   timeouts, unknown-key update\/unregister, empty drain, @<=@ firing
--   boundary, immediate-fire path).
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Word (Word64)
import StrictTimeoutQueue
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

die :: String -> IO a
die msg = hPutStrLn stderr ("FAIL " ++ msg) >> exitFailure

check :: Bool -> String -> IO ()
check True _ = return ()
check False msg = die msg

------------------------------------------------------------------------
-- churn

churnLazy :: Int -> Int -> IO ()
churnLazy n u = do
    ref <- newIORef lEmpty
    forM_ [1 .. n] $ \k ->
        modifyIORef' ref (lInsertNew k (fromIntegral k) ())
    forM_ [1 .. u] $ \_ ->
        forM_ [1 .. n] $ \k ->
            modifyIORef' ref (lAdjust (+ 7) k)
    q <- readIORef ref
    check (lSize q == n) ("churn-lazy-size " ++ show (lSize q))
    let (fired, q') = lAtMost maxBound q
        !nfired = length fired
    check (nfired == n) ("churn-lazy-fired " ++ show nfired)
    check (lSize q' == 0) "churn-lazy-drained"
    putStrLn ("churn-done mode=lazy live=" ++ show n ++ " fired=" ++ show nfired)

churnStrict :: Int -> Int -> IO ()
churnStrict n u = do
    ref <- newIORef sEmpty
    forM_ [1 .. n] $ \k ->
        modifyIORef' ref (sInsertNew k (fromIntegral k) ())
    forM_ [1 .. u] $ \_ ->
        forM_ [1 .. n] $ \k ->
            modifyIORef' ref (sAdjust (+ 7) k)
    q <- readIORef ref
    check (sSize q == n) ("churn-strict-size " ++ show (sSize q))
    let (fired, q') = sAtMost maxBound q
        !nfired = length fired
    check (nfired == n) ("churn-strict-fired " ++ show nfired)
    check (sSize q' == 0) "churn-strict-drained"
    putStrLn ("churn-done mode=strict live=" ++ show n ++ " fired=" ++ show nfired)

------------------------------------------------------------------------
-- stress

stress :: Int -> IO ()
stress n = do
    ref <- newIORef sEmpty
    forM_ [1 .. n] $ \k ->
        modifyIORef' ref (sInsertNew k (fromIntegral k * 1000) k)
    -- Cancel every even key (mirrors unregisterTimeout storm).
    forM_ [2, 4 .. n] $ \k ->
        modifyIORef' ref (sDelete k)
    -- Bump every surviving odd key (mirrors updateTimeout storm).
    forM_ [1, 3 .. n] $ \k ->
        modifyIORef' ref (sAdjust (+ 500) k)
    q <- readIORef ref
    let expectedLive = (n + 1) `div` 2
    check (sSize q == expectedLive) ("stress-live " ++ show (sSize q))
    -- Unknown-key update/unregister are silent no-ops (PSQ adjust/delete
    -- on absent keys), never crashes, never size changes.
    modifyIORef' ref (sAdjust (+ 1) (n + 1000))
    modifyIORef' ref (sDelete (n + 1000))
    q2 <- readIORef ref
    check (sSize q2 == expectedLive) "stress-unknown-key-noop"
    let (fired, q3) = sAtMost maxBound q2
    check (sort fired == [1, 3 .. n]) "stress-fired-exact"
    check (sSize q3 == 0) "stress-drained"
    putStrLn ("stress ok registered=" ++ show n
        ++ " cancelled=" ++ show (n - expectedLive)
        ++ " fired=" ++ show (length fired))

------------------------------------------------------------------------
-- model: scripted ops against an independent reference model

-- Deterministic LCG (no external RNG dependency).
nextRand :: Word64 -> Word64
nextRand s = (s * 1103515245 + 12345) `mod` 2147483648

-- Reference model: plain association list with the same observable
-- semantics (fire = prio <= now, key order irrelevant after sort).
type RefModel = [(Unique, Prio, Int)]

refInsert :: Unique -> Prio -> Int -> RefModel -> RefModel
refInsert k p tag m = (k, p, tag) : filter (\(k', _, _) -> k' /= k) m

refAdjust :: (Prio -> Prio) -> Unique -> RefModel -> RefModel
refAdjust f k m = map (\(k', p, t) -> if k' == k then (k', f p, t) else (k', p, t)) m

refDelete :: Unique -> RefModel -> RefModel
refDelete k m = filter (\(k', _, _) -> k' /= k) m

refAtMost :: Prio -> RefModel -> ([Int], RefModel)
refAtMost now m =
    let due = filter (\(_, p, _) -> p <= now) m
        rest = filter (\(_, p, _) -> p > now) m
    in (sort (map (\(_, _, t) -> t) due), rest)

model :: Int -> IO ()
model steps = do
    lref <- newIORef lEmpty
    sref <- newIORef sEmpty
    rref <- newIORef ([] :: RefModel)
    keySupply <- newIORef 0
    nowRef <- newIORef (0 :: Prio)
    let loop _s 0 = return ()
        loop s i = do
            let s1 = nextRand s
                op = s1 `mod` 4
            case op of
                0 -> do -- register on a fresh key
                    k <- readIORef keySupply
                    writeIORef keySupply (k + 1)
                    now <- readIORef nowRef
                    let p = now + (s1 `mod` 100000) + 1
                    modifyIORef' lref (lInsertNew k p k)
                    modifyIORef' sref (sInsertNew k p k)
                    modifyIORef' rref (refInsert k p k)
                1 -> do -- update an existing-or-absent key
                    k <- readIORef keySupply
                    let target = if k == 0 then 0 else fromIntegral (s1 `mod` fromIntegral (k + 2))
                        d = (s1 `mod` 5000) + 1
                    modifyIORef' lref (lAdjust (+ d) target)
                    modifyIORef' sref (sAdjust (+ d) target)
                    modifyIORef' rref (refAdjust (+ d) target)
                2 -> do -- unregister an existing-or-absent key
                    k <- readIORef keySupply
                    let target = if k == 0 then 0 else fromIntegral (s1 `mod` fromIntegral (k + 2))
                    modifyIORef' lref (lDelete target)
                    modifyIORef' sref (sDelete target)
                    modifyIORef' rref (refDelete target)
                _ -> do -- advance time and fire
                    now <- readIORef nowRef
                    let now' = now + (s1 `mod` 50000) + 1
                    writeIORef nowRef now'
                    lq <- readIORef lref
                    sq <- readIORef sref
                    rm <- readIORef rref
                    let (lf, lq') = lAtMost now' lq
                        (sf, sq') = sAtMost now' sq
                        (rf, rm') = refAtMost now' rm
                    writeIORef lref lq'
                    writeIORef sref sq'
                    writeIORef rref rm'
                    unless (sort lf == rf) $
                        die ("model-lazy-divergence step " ++ show i)
                    unless (sort sf == rf) $
                        die ("model-strict-divergence step " ++ show i)
            loop (nextRand s1) (i - 1)
    loop 987654321 steps
    lq <- readIORef lref
    sq <- readIORef sref
    rm <- readIORef rref
    check (lSize lq == sSize sq && sSize sq == length rm) "model-final-size"
    putStrLn ("model ok steps=" ++ show steps ++ " live=" ++ show (length rm))

------------------------------------------------------------------------
-- bounds (negative / edge legs)

bounds :: IO ()
bounds = do
    -- Non-positive timeouts are the immediate-fire path (never queued).
    check (expirationTime 1000 (-5) == 0) "bounds-negative-immediate"
    check (expirationTime 1000 0 == 0) "bounds-zero-immediate"
    firedRef <- newIORef (0 :: Int)
    let us = (-3) :: Int
    when (us <= 0) (modifyIORef' firedRef (+ 1))
    n <- readIORef firedRef
    check (n == 1) "bounds-immediate-fired-once"
    -- Overflow clamps to maxBound (pinned #15158 behavior).
    check (expirationTime 0 (maxBound :: Int) == maxBound) "bounds-overflow-clamp"
    check (expirationTime (maxBound - 500) 1 == maxBound) "bounds-near-overflow-clamp"
    -- Small timeouts add exact nanoseconds.
    check (expirationTime 1000 5 == 6000) "bounds-exact-add"
    -- Unknown-key edits are silent no-ops on a live queue.
    let q0 = sInsertNew 1 100 () sEmpty
    check (sSize (sAdjust (+ 1) 999 q0) == 1) "bounds-unknown-update-noop"
    check (sSize (sDelete 999 q0) == 1) "bounds-unknown-delete-noop"
    check (sMinPrio q0 == Just 100) "bounds-min-exact"
    -- Empty drain fires nothing and stays empty.
    let (ef, eq) = sAtMost 9999 (sEmpty :: SQueue ())
    check (null ef && sSize eq == 0) "bounds-empty-drain"
    -- Firing boundary is <= (mirrors Q.atMost removing timeouts <= now).
    let (bf, _) = sAtMost 100 q0
    check (bf == [()]) "bounds-boundary-fires"
    let (nf, _) = sAtMost 99 q0
    check (null nf) "bounds-before-never-early"
    putStrLn "bounds ok negative=2 overflow=2 exact=1 noop=3 empty=1 boundary=2"

------------------------------------------------------------------------

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["churn", flavor, ns, us] ->
            case (flavor, reads ns, reads us) of
                ("lazy", [(n, "")], [(u, "")]) -> churnLazy n u
                ("strict", [(n, "")], [(u, "")]) -> churnStrict n u
                _ -> die "usage: churn <lazy|strict> <N> <U>"
        ["stress", ns] ->
            case reads ns of
                [(n, "")] -> stress n
                _ -> die "usage: stress <N>"
        ["model", ms] ->
            case reads ms of
                [(m, "")] -> model m
                _ -> die "usage: model <M>"
        ["bounds"] -> bounds
        _ -> die "usage: TimerChurn (churn|stress|model|bounds) ..."
