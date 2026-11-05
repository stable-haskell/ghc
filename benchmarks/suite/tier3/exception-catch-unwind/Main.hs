{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 20: exception catch/unwind (Section 9).
-- sync: recurses through explicit Haskell frames, throws at the bottom,
-- catches at the outer boundary, verifies cleanup. async: ready/ack
-- barriers with a masked setup deliver throwTo to a worker and join it.
-- The non-allocating-loop cancellation case is a separate O0 subvariant
-- with a bounded watchdog. Timeouts classify failures; their delay is never
-- treated as useful compute.
module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad (replicateM_, when)
import System.Timeout (timeout)
import BenchmarkHarness (Params (..), runBenchmark)

data BenchExc = BenchExc deriving (Show)
instance Exception BenchExc

paramDepth :: Params -> Int
paramDepth p = maybe 64 read (lookup "depth" (pExtra p))

paramRounds :: Params -> Int
paramRounds p = maybe 2000 read (lookup "rounds" (pExtra p))

paramVariant :: Params -> String
paramVariant p = maybe "sync" id (lookup "variant" (pExtra p))

-- Explicit frame recursion; cleanup verified via bracket counting.
syncRound :: Int -> IO Int
syncRound depth = do
  cleaned <- newMVar (0 :: Int)
  let frame 0 = throwIO BenchExc
      frame k = bracket_ (pure ()) (modifyMVar_ cleaned (pure . (+ 1))) (frame (k - 1))
  _ <- frame depth `catch` (\(_ :: BenchExc) -> pure ())
  n <- readMVar cleaned
  if n /= depth
    then error "exception-catch-unwind: cleanup count mismatch"
    else pure n

asyncRound :: IO Int
asyncRound = mask $ \restore -> do
  ready <- newEmptyMVar
  ack <- newEmptyMVar
  done <- newEmptyMVar
  tid <- forkIO $ do
    putMVar ready ()
    r <- try (restore (takeMVar ack) >> pure (0 :: Int)) :: IO (Either SomeException Int)
    case r of
      Left e
        | Just (_ :: AsyncException) <- fromException e -> putMVar done (1 :: Int)
        | otherwise -> throwIO e
      Right _ -> putMVar done (0 :: Int)
  takeMVar ready
  throwTo tid UserInterrupt
  putMVar ack ()
  takeMVar done

-- Non-allocating-loop cancellation with a bounded watchdog (O0 subvariant).
-- The stop flag is always signaled and the worker's done ack is always
-- consumed before the kernel returns; the watchdog kill fires only when
-- the worker fails to observe the stop.
cancelRound :: IO Int
cancelRound = do
  stop <- newEmptyMVar
  done <- newEmptyMVar
  tid <- forkIO (spin stop done)
  -- Signal the stop, then join the worker through its done ack.
  putMVar stop ()
  r <- timeout 5_000_000 (takeMVar done)
  case r of
    Nothing -> do
      killThread tid
      _ <- timeout 5_000_000 (takeMVar done)
      error "exception-catch-unwind: watchdog expired"
    Just _ -> pure 1
  where
    spin stop done = loop
      where
        loop = do
          hit <- tryTakeMVar stop
          case hit of
            Just _ -> putMVar done ()
            Nothing -> loop

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let depth = paramDepth params
      rounds = paramRounds params
      variant = paramVariant params
  pure $ \seed -> case variant of
    "async" -> do
      total <- go rounds 0 asyncRound
      pure $! seed + total
    "cancel-O0" -> do
      total <- go rounds 0 cancelRound
      pure $! seed + total
    _ -> do
      total <- go rounds 0 (fmap fromIntegral (syncRound depth))
      pure $! seed + total
  where
    go 0 !acc _ = pure acc
    go k !acc act = do
      !v <- act
      go (k - 1) (acc + v) act

main :: IO ()
main = runBenchmark "exception-catch-unwind" prepare
