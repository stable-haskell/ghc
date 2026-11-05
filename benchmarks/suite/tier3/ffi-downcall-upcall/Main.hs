{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 3 family 21: FFI downcall/upcall (Section 9).
-- Separate unsafe-downcall, safe-downcall, callback, and
-- foreignptr-finalize subvariants over one allowlisted hashed C library
-- (ffi_helper.c, C11, public fixed-width types). The C downcall returns an
-- unsigned arithmetic transform; the callback invokes a Haskell function
-- synchronously; explicit finalizeForeignPtr verifies exactly-once cleanup.
-- The library is compiled once outside measured runtime intervals.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (when)
import Data.IORef
import Data.Word (Word32)
import Foreign.Concurrent (newForeignPtr)
import Foreign.ForeignPtr hiding (newForeignPtr)
import Foreign.Ptr (FunPtr, nullPtr)
import BenchmarkHarness (Params (..), runBenchmark)

foreign import ccall unsafe "bench_transform" c_transformUnsafe :: Word32 -> Word32
foreign import ccall safe "bench_transform" c_transformSafe :: Word32 -> Word32
foreign import ccall "bench_call_cb" c_callCb :: FunPtr (Word32 -> IO Word32) -> Word32 -> IO Word32
foreign import ccall "wrapper" mkCallback :: (Word32 -> IO Word32) -> IO (FunPtr (Word32 -> IO Word32))

paramCalls :: Params -> Int
paramCalls p = maybe 10_000 read (lookup "calls" (pExtra p))

paramVariant :: Params -> String
paramVariant p = maybe "unsafe-downcall" id (lookup "variant" (pExtra p))

haskellFn :: Word32 -> IO Word32
haskellFn x = evaluate (x * 3 + 7)

downcalls :: (Word32 -> Word32) -> Int -> Int -> IO Int
downcalls f calls seed = go 0 0
  where
    go !acc i
      | i >= calls = pure acc
      | otherwise = go (acc + fromIntegral (f (fromIntegral (seed + i)))) (i + 1)

finalizeRound :: Int -> Int -> IO Int
finalizeRound calls seed = do
  count <- newIORef (0 :: Int)
  fp <- newForeignPtr nullPtr (modifyIORef' count (+ 1))
  total <- withForeignPtr fp (\_ -> downcalls c_transformUnsafe calls seed)
  -- Explicit deterministic cleanup: the finalizer must run exactly once.
  finalizeForeignPtr fp
  touchForeignPtr fp
  n <- readIORef count
  when (n /= 1) (error "ffi-downcall-upcall: finalizer did not run exactly once")
  pure (total + seed)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let calls = paramCalls params
      variant = paramVariant params
  case variant of
    "safe-downcall" ->
      pure $ \seed -> downcalls c_transformSafe calls seed
    "callback" -> do
      cb <- mkCallback haskellFn
      pure $ \seed -> goCallback cb calls seed
    "foreignptr-finalize" ->
      pure $ \seed -> finalizeRound calls seed
    _ ->
      pure $ \seed -> downcalls c_transformUnsafe calls seed
  where
    goCallback cb calls seed = go 0 0
      where
        go !acc i
          | i >= calls = pure acc
          | otherwise = do
              !v <- c_callCb cb (fromIntegral (seed + i))
              go (acc + fromIntegral v) (i + 1)

main :: IO ()
main = runBenchmark "ffi-downcall-upcall" prepare
