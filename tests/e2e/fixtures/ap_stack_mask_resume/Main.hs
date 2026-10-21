-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception
  ( AsyncException (ThreadKilled)
  , MaskingState (MaskedInterruptible, MaskedUninterruptible, Unmasked)
  , SomeException, evaluate
  , fromException, getMaskingState, mask_, try, uninterruptibleMask_
  )
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import GHC.Conc.Sync
  ( BlockReason (BlockedOnMVar), ThreadId
  , ThreadStatus (ThreadBlocked, ThreadDied, ThreadFinished), threadStatus
  , throwTo, yield
  )
import System.Exit (exitFailure)
import System.IO.Unsafe (unsafePerformIO)

-- D-030 differential observations, not a new masking policy. Pinned GHC's
-- Exception.cmm documents an AP_STACK masking hole. Print the actual masks;
-- do not substitute the desired captured/resumer state for a native result.
data Observation = Observation Int MaskingState MaskingState
  deriving (Eq, Show)

data ResumeMode = UnmaskedResume | UninterruptibleResume
  deriving (Show)

bump :: IORef Int -> IO ()
bump ref = atomicModifyIORef' ref (\n -> let !next = n + 1 in (next, ()))

-- Each call captures fresh gate/counter references and a distinct token.
-- The local shared binding below is forced repeatedly; the two cases cannot
-- accidentally be the same unsafePerformIO thunk. NOINLINE keeps this entry.
observedThunk :: Int -> MVar () -> IORef Int -> IORef Int
              -> IORef (Maybe MaskingState) -> Observation
observedThunk token gate prefix suffix entryMask = unsafePerformIO $ do
  bump prefix
  bodyMask <- mask_ $ do
    getMaskingState >>= writeIORef entryMask . Just
    takeMVar gate
    getMaskingState
  -- This IO suffix is outside the inner mask but inside the shared thunk.
  bump suffix
  afterInnerMask <- getMaskingState
  pure (Observation token bodyMask afterInnerMask)
{-# NOINLINE observedThunk #-}

awaitMVarPark :: ThreadId -> Int -> IO Bool
awaitMVarPark tid = go
  where
    go 0 = pure False
    go remaining = do
      status <- threadStatus tid
      case status of
        ThreadBlocked BlockedOnMVar -> pure True
        ThreadFinished -> pure False
        ThreadDied -> pure False
        _ -> yield >> go (remaining - 1)

wasThreadKilled :: Either SomeException Observation -> Bool
wasThreadKilled outcome = case outcome of
  Left exception -> case (fromException exception :: Maybe AsyncException) of
    Just ThreadKilled -> True
    _ -> False
  Right _ -> False

require :: String -> Bool -> IO ()
require label ok =
  if ok then putStrLn ("ok " ++ label)
  else putStrLn ("FAIL " ++ label) >> exitFailure

-- The gate is filled before this call, so the uninterruptible case needs no
-- blocking operation. No async exception is forced under that mask.
resume :: ResumeMode -> Observation
       -> IO (MaskingState, Observation, MaskingState)
resume mode shared = case mode of
  UnmaskedResume -> observe
  UninterruptibleResume -> uninterruptibleMask_ observe
  where
    observe = do
      before <- getMaskingState
      value <- evaluate shared
      after <- getMaskingState
      pure (before, value, after)

runCase :: Int -> ResumeMode -> IO ()
runCase token mode = do
  gate <- newEmptyMVar :: IO (MVar ())
  prefix <- newIORef 0
  suffix <- newIORef 0
  entryMask <- newIORef Nothing
  let shared = observedThunk token gate prefix suffix entryMask
      label = show mode
  result <- newEmptyMVar :: IO (MVar (Either SomeException Observation))
  worker <- forkIO $ do
    -- Catch lies outside evaluate's UPDATE, not inside the masked action.
    outcome <- try (evaluate shared)
    putMVar result outcome
  parked <- awaitMVarPark worker 100000
  -- The only blocking MVar operation in this worker is takeMVar gate:
  -- result is initially empty, so publishing its outcome cannot block.
  -- If the real park is not observed, fail before sending cancellation.
  require (label ++ " reached BlockedOnMVar before cancellation") parked
  throwTo worker ThreadKilled
  first <- takeMVar result
  require (label ++ " caught ThreadKilled outside UPDATE") (wasThreadKilled first)
  beforePrefix <- readIORef prefix
  beforeSuffix <- readIORef suffix
  firstEntry <- readIORef entryMask
  require (label ++ " interrupted after prefix and before suffix")
    (beforePrefix == 1 && beforeSuffix == 0 && firstEntry == Just MaskedInterruptible)

  putMVar gate ()
  attempt <- try (resume mode shared)
    :: IO (Either SomeException (MaskingState, Observation, MaskingState))
  (before, observation, after) <- case attempt of
    Right value -> pure value
    Left exception -> do
      putStrLn ("FAIL " ++ label ++ " re-force: " ++ show exception)
      exitFailure
  outside <- getMaskingState
  afterPrefix <- readIORef prefix
  afterSuffix <- readIORef suffix
  let chosenMask = case mode of
        UnmaskedResume -> Unmasked
        UninterruptibleResume -> MaskedUninterruptible
      Observation actualToken _ _ = observation
  require (label ++ " entered chosen resumer mask") (before == chosenMask)
  require (label ++ " resumed same thunk without prefix replay")
    (actualToken == token && afterPrefix == 1 && afterSuffix == 1)
  again <- evaluate shared
  finalPrefix <- readIORef prefix
  finalSuffix <- readIORef suffix
  require (label ++ " later force shares result and IO suffix")
    (again == observation && finalPrefix == 1 && finalSuffix == 1)
  -- These are raw differential observations; no mask tuple is a golden here.
  putStrLn (label ++ " initial-inner-mask=" ++ show firstEntry)
  putStrLn (label ++ " before=" ++ show before ++ " result=" ++ show observation
    ++ " after=" ++ show after ++ " outside=" ++ show outside)

main :: IO ()
main = do
  runCase 101 UnmaskedResume
  runCase 202 UninterruptibleResume
