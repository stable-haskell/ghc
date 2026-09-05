-- SPDX-License-Identifier: Apache-2.0
-- DEAD-004 thread-handle probe.
--
-- THE TRAP (caught three probes): a Bool keepTid after the wait still
-- leaves `tid` free in BOTH wait continuations. These four arms are
-- SEPARATE TOP-LEVEL FUNCTIONS. A reviewer reading Core/STG liveness
-- must see that B's wait continuation does not mention `tid`, and C
-- does not keep `tid` live across the wait.
--
-- The blocked MVar is allocated INSIDE the fiber. Main never holds it.
-- Compile: -O0 -threaded, default -I. Do not pass -I.
module Main (main) where

import Control.Concurrent
import Control.Exception
import System.Environment (getArgs)
import System.Mem (performGC)
import System.Timeout (timeout)

classify :: IO () -> IO String
classify act = do
  r <- try act
  pure $ case r of
    Right () -> "completed"
    Left e
      | Just BlockedIndefinitelyOnMVar <- fromException e -> "BLOCKED"
      | otherwise -> "other:" ++ show (e :: SomeException)

-- The blocked resource lives only on this fiber. Main cannot fill it.
{-# NOINLINE blockedFiber #-}
blockedFiber :: MVar String -> IO ()
blockedFiber box = do
  mv <- newEmptyMVar :: IO (MVar ())
  classify (takeMVar mv) >>= putMVar box

-- A HELD. `tid` is used AFTER the wait, so it is live across the idle window.
{-# NOINLINE armA_held #-}
armA_held :: IO String
armA_held = do
  box <- newEmptyMVar
  tid <- forkIO (blockedFiber box)
  performGC
  r <- timeout 4000000 (takeMVar box)
  n <- evaluate (length (show tid))
  pure (maybe "TIMEOUT" id r ++ ",tidForcedAfterWait=" ++ show (n > 0))

-- B DROPPED. `_ <- forkIO`; the wait continuation cannot mention `tid`
-- because this function never binds it.
{-# NOINLINE armB_dropped #-}
armB_dropped :: IO String
armB_dropped = do
  box <- newEmptyMVar
  _ <- forkIO (blockedFiber box)
  performGC
  r <- timeout 4000000 (takeMVar box)
  pure (maybe "TIMEOUT" id r ++ ",tidDropped")

-- C HELD-THEN-DROPPED. Force `show tid` BEFORE the wait, never after.
{-# NOINLINE armC_heldThenDropped #-}
armC_heldThenDropped :: IO String
armC_heldThenDropped = do
  box <- newEmptyMVar
  tid <- forkIO (blockedFiber box)
  n <- evaluate (length (show tid))
  let forcedBefore = n > 0
  performGC
  r <- timeout 4000000 (takeMVar box)
  pure (maybe "TIMEOUT" id r ++ ",tidForcedBeforeWait=" ++ show forcedBefore)

-- P POSITIVE CONTROL. S2Fixed cycle: fork BOTH waiters, THEN observe.
-- If this is not BLOCKED, idle GC did not fire in this process: not a result.
{-# NOINLINE armP_cycle #-}
armP_cycle :: IO String
armP_cycle = do
  mvA <- newEmptyMVar :: IO (MVar ())
  mvB <- newEmptyMVar :: IO (MVar ())
  boxA <- newEmptyMVar
  boxB <- newEmptyMVar
  _ <- forkIO (classify (takeMVar mvB >>= putMVar mvA) >>= putMVar boxA)
  _ <- forkIO (classify (takeMVar mvA >>= putMVar mvB) >>= putMVar boxB)
  a <- timeout 5000000 (takeMVar boxA)
  b <- timeout 5000000 (takeMVar boxB)
  let cnt = length (filter (== Just "BLOCKED") [a, b])
  if cnt > 0
    then pure ("BLOCKED,classifiedCount=" ++ show cnt
               ++ ",a=" ++ show a ++ ",b=" ++ show b)
    else pure ("HARNESS-DEFECT,classifiedCount=" ++ show cnt
               ++ ",a=" ++ show a ++ ",b=" ++ show b)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["A"] -> putStrLn =<< armA_held
    ["B"] -> putStrLn =<< armB_dropped
    ["C"] -> putStrLn =<< armC_heldThenDropped
    ["P"] -> putStrLn =<< armP_cycle
    [] -> do
      -- One process, P first, so a BLOCKED P witnesses idle GC in this RTS
      -- before A/B/C are scored.
      p <- armP_cycle
      putStrLn ("P " ++ p)
      if take 7 p /= "BLOCKED"
        then pure ()
        else do
          a <- armA_held
          putStrLn ("A " ++ a)
          b <- armB_dropped
          putStrLn ("B " ++ b)
          c <- armC_heldThenDropped
          putStrLn ("C " ++ c)
    _ -> error "usage: dead004 [A|B|C|P]"
