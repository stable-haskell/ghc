{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 10: address scan/copy (Section 9).
-- Allocates owned buffers, writes a seed-dependent Word8 pattern, copies
-- nonoverlapping regions, then reads and checksums every byte through
-- Ptr/Storable operations lowering to address primops. Allocation and free
-- happen inside the invocation; addresses never appear in output.
module Main (main) where

import Data.Word (Word8)
import Foreign.Marshal.Alloc (mallocBytes, free)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (poke, peek)
import BenchmarkHarness (Params (..), runBenchmark)

paramBytes :: Params -> Int
paramBytes p = maybe 262_144 read (lookup "bytes" (pExtra p))

paramRounds :: Params -> Int
paramRounds p = maybe 16 read (lookup "rounds" (pExtra p))

patternByte :: Int -> Int -> Word8
patternByte seed i = fromIntegral ((i * 31 + seed) `mod` 251)

fillBuf :: Ptr Word8 -> Int -> Int -> IO ()
fillBuf _ 0 _ = pure ()
fillBuf ptr len seed = go 0
  where
    go i
      | i >= len = pure ()
      | otherwise = poke (ptr `plusPtr` i) (patternByte seed i) >> go (i + 1)

checksumBuf :: Ptr Word8 -> Int -> IO Int
checksumBuf ptr len = go 0 0
  where
    go !acc i
      | i >= len = pure acc
      | otherwise = do
          b <- peek (ptr `plusPtr` i)
          go (acc + fromIntegral (b :: Word8)) (i + 1)

roundOp :: Int -> Int -> Int -> IO Int
roundOp bytes seed r = do
  src <- mallocBytes bytes
  dst <- mallocBytes bytes
  fillBuf src bytes (seed + r)
  -- Nonoverlapping copy of the second half over the first half's image.
  copyBytes dst src bytes
  chk <- checksumBuf dst bytes
  free src
  free dst
  pure chk

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let bytes = paramBytes params
      rounds = paramRounds params
  pure $ \seed -> go rounds 0 seed
  where
    go 0 !acc _ = pure acc
    go k !acc sd = do
      chk <- roundOp bytes rounds (sd + k) >>= \c -> pure c
      go (k - 1) (acc + chk) sd
    (bytes, rounds) = (paramBytes params, paramRounds params)

main :: IO ()
main = runBenchmark "addr-scan-copy" prepare
