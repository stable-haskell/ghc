-- SPDX-License-Identifier: Apache-2.0
-- Probe: what does GHC actually do with weak-pointer finalizers?
-- Answers, by measurement rather than recollection:
--   1. is the weak record CLEARED before its finalizer runs?
--   2. is the finalizer scheduled EXACTLY ONCE?
--   3. can running a finalizer RESURRECT the key (deRefWeak Just again)?
--   4. does a finalizer that closes over the value keep the value alive?
module Main (main) where

import Data.IORef
import System.Mem
import System.Mem.Weak
import Control.Concurrent (threadDelay)

main :: IO ()
main = do
  -- (1)(2)(3): finalizer observes the weak's own state, and tries to resurrect.
  ranCount   <- newIORef (0 :: Int)
  seenCleared<- newIORef (Nothing :: Maybe Bool)
  resurrect  <- newIORef (Nothing :: Maybe Int)
  wRef       <- newIORef Nothing

  let mkIt = do
        key <- newIORef (7 :: Int)
        val <- newIORef (99 :: Int)
        w <- mkWeak key val (Just (do
               modifyIORef' ranCount (+1)
               mw <- readIORef wRef
               case mw of
                 Nothing -> pure ()
                 Just w' -> do
                   r <- deRefWeak w'
                   writeIORef seenCleared (Just (maybe True (const False) r))
                   case r of
                     Just v  -> readIORef v >>= writeIORef resurrect . Just
                     Nothing -> pure ()))
        writeIORef wRef (Just w)
        pure ()
  mkIt
  performGC; performGC
  threadDelay 200000   -- let the finalizer thread run
  performGC; performGC
  threadDelay 200000

  n  <- readIORef ranCount
  sc <- readIORef seenCleared
  rr <- readIORef resurrect

  -- (4): a finalizer closing over the value keeps the value reachable.
  keptRef <- newIORef (0 :: Int)
  let mkKeep = do
        k2 <- newIORef (1 :: Int)
        v2 <- newIORef (555 :: Int)
        _ <- mkWeak k2 v2 (Just (readIORef v2 >>= writeIORef keptRef))
        pure ()
  mkKeep
  performGC; performGC
  threadDelay 200000
  kept <- readIORef keptRef

  print ( "FINPROFILE"
        , n            -- finalizer run count
        , sc           -- Just True = weak already cleared when finalizer ran
        , rr           -- Just _ = resurrection observed; Nothing = none
        , kept         -- 555 = finalizer could still read the value
        )
