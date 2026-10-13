-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Goal 0024 no-libdw slice: pinned @!USE_LIBDW@ disabled behavior through
-- the real execution-stack API. @collectStackTrace@ is @Nothing@ (the pool
-- take is NULL, so the session action is never entered),
-- @invalidateDebugCache@ completes, and the @withSession@-equivalent below
-- proves the guarded action is never entered via a sentinel counter.
module LibdwDisabledSlice
  ( collectNothingCount
  , invalidateAround
  , neverEnteredCount
  ) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Foreign.ForeignPtr (ForeignPtr, newForeignPtr)
import Foreign.Ptr (FunPtr, Ptr, nullPtr)
import GHC.Internal.ExecutionStack.Internal (collectStackTrace, invalidateDebugCache)

-- | A LibdwSession from the runtime system (mirrors Internal.hsc).
data Session

foreign import ccall unsafe "libdwPoolTake" libdw_pool_take :: IO (Ptr Session)

foreign import ccall unsafe "&libdwPoolRelease"
  libdw_pool_release :: FunPtr (Ptr Session -> IO ())

-- | 'collectStackTrace' @n@ times; count the 'Nothing' results.
-- Disabled expectation: all @n@.
{-# NOINLINE collectNothingCount #-}
collectNothingCount :: Int -> IO Int
collectNothingCount n = go n 0
  where
    go 0 acc = return acc
    go k acc = do
      r <- collectStackTrace
      case r of
        Nothing -> go (k - 1) (acc + 1)
        Just _ -> go (k - 1) acc

-- | Run 'invalidateDebugCache' before and after an action. Completion of
-- both sides plus the action result proves the no-op completes on both
-- sides of the collects.
{-# NOINLINE invalidateAround #-}
invalidateAround :: IO a -> IO a
invalidateAround action = do
  invalidateDebugCache
  r <- action
  invalidateDebugCache
  return r

-- | @withSession@-equivalent (Internal.hsc:82-89 shape): take the pool,
-- run the action under a 'ForeignPtr' only when take succeeds. Pinned
-- @NOINLINE@ so the take-then-branch shape survives @-O1@.
{-# NOINLINE withSessionProbe #-}
withSessionProbe :: (ForeignPtr Session -> IO a) -> IO (Maybe a)
withSessionProbe action = do
  ptr <- libdw_pool_take
  if ptr == nullPtr
    then return Nothing
    else do
      fptr <- newForeignPtr libdw_pool_release ptr
      ret <- action fptr
      return (Just ret)

-- | Run the guarded action @n@ times. Returns @(sessionNothings,
-- actionEntries)@: disabled expectation @(n, 0)@ — every take is NULL
-- and the sentinel counter proves the action body never ran.
{-# NOINLINE neverEnteredCount #-}
neverEnteredCount :: Int -> IO (Int, Int)
neverEnteredCount n = do
  counter <- newIORef 0
  let go 0 nulls = do
        entries <- readIORef counter
        return (nulls, entries)
      go k nulls = do
        r <- withSessionProbe (bump counter)
        case r of
          Nothing -> go (k - 1) (nulls + 1)
          Just _ -> go (k - 1) nulls
  go n 0
  where
    bump :: IORef Int -> ForeignPtr Session -> IO ()
    bump counter _fptr = modifyIORef' counter (+ 1)
