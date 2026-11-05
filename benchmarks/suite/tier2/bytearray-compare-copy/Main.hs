{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 9: byte-array compare/copy (Section 9).
-- Allocates and fills two mutable byte arrays with (index+seed) mod 251,
-- freezes the comparison inputs, then measures equal compares, first-byte
-- and last-byte differences, and nonoverlapping copies as separate
-- subvariants. Comparison goes through the pinned compareByteArrays#
-- primop and copies through copyByteArray#, both via small local wrappers
-- around pinned primops; only the sign of a comparison result is consumed,
-- never a particular negative magnitude.
module Main (main) where

import GHC.Exts
import GHC.Int (Int (I#))
import GHC.IO (IO (..))
import GHC.Word (Word8 (W8#))
import BenchmarkHarness (Params (..), runBenchmark)

-- Local wrappers over pinned primops (Section 9 safeguards).
data MBA s = MBA (MutableByteArray# s)

data BA = BA ByteArray#

newMBA :: Int -> IO (MBA RealWorld)
newMBA (I# n#) = IO $ \s -> case newByteArray# n# s of
  (# s2, arr# #) -> (# s2, MBA arr# #)

writeMBA :: MBA RealWorld -> Int -> Word8 -> IO ()
writeMBA (MBA arr#) (I# i#) (W8# w#) = IO $ \s ->
  case writeWord8Array# arr# i# w# s of s2 -> (# s2, () #)

freezeMBA :: MBA RealWorld -> IO BA
freezeMBA (MBA arr#) = IO $ \s -> case unsafeFreezeByteArray# arr# s of
  (# s2, ba# #) -> (# s2, BA ba# #)

indexBA :: BA -> Int -> Word8
indexBA (BA ba#) (I# i#) = W8# (indexWord8Array# ba# i#)

copyBA :: MBA RealWorld -> Int -> BA -> Int -> Int -> IO ()
copyBA (MBA dst#) (I# do#) (BA src#) (I# so#) (I# n#) = IO $ \s ->
  case copyByteArray# src# so# dst# do# n# s of s2 -> (# s2, () #)

-- | Local wrapper over the pinned comparison primop. Only the sign of the
-- returned Int is consumed as the ordering.
compareBA :: BA -> Int -> BA -> Int -> Int -> Int
compareBA (BA a#) (I# i#) (BA b#) (I# j#) (I# n#) =
  I# (compareByteArrays# a# i# b# j# n#)

fillBytes :: MBA RealWorld -> Int -> Int -> IO ()
fillBytes mba len seed = go 0
  where
    go i
      | i >= len = pure ()
      | otherwise =
          writeMBA mba i (fromIntegral ((i + seed) `mod` 251)) >> go (i + 1)

checksumBA :: BA -> Int -> Int
checksumBA ba len = go 0 0
  where
    go !acc i
      | i >= len = acc
      | otherwise = go (acc + fromIntegral (indexBA ba i)) (i + 1)

paramBytes :: Params -> Int
paramBytes p = maybe 262_144 read (lookup "bytes" (pExtra p))

paramRounds :: Params -> Int
paramRounds p = maybe 16 read (lookup "rounds" (pExtra p))

paramSubvariant :: Params -> String
paramSubvariant p = case lookup "variant" (pExtra p) of
  Just v -> v
  Nothing -> maybe "eq" id (lookup "subvariant" (pExtra p))

-- One round of the selected subvariant; returns (sign, checksum).
roundOp :: String -> Int -> Int -> Int -> IO (Int, Int)
roundOp sub bytes seed r = do
  mba <- newMBA bytes
  mbb <- newMBA bytes
  fillBytes mba bytes (seed + r)
  fillBytes mbb bytes (seed + r)
  case sub of
    "copy" -> do
      dst <- newMBA bytes
      src <- freezeMBA mba
      copyBA dst 0 src 0 bytes
      frozen <- freezeMBA dst
      pure (0, checksumBA frozen bytes)
    "first-diff" -> do
      writeMBA mbb 0 (fromIntegral ((seed + r + 1) `mod` 251))
      fa <- freezeMBA mba
      fb <- freezeMBA mbb
      pure (signum (compareBA fa 0 fb 0 bytes), checksumBA fb bytes)
    "last-diff" -> do
      writeMBA mbb (bytes - 1) (fromIntegral ((seed + r + 1) `mod` 251))
      fa <- freezeMBA mba
      fb <- freezeMBA mbb
      pure (signum (compareBA fa 0 fb 0 bytes), checksumBA fb bytes)
    _ -> do
      fa <- freezeMBA mba
      fb <- freezeMBA mbb
      pure (signum (compareBA fa 0 fb 0 bytes), checksumBA fa bytes)

prepare :: Params -> IO (Int -> IO Int)
prepare params =
  pure $ \seed -> go rounds 0 0 seed
  where
    go 0 !s !c _ = pure (s + c)
    go k !s !c sd = do
      (sgn, chk) <- roundOp sub bytes sd (rounds - k)
      go (k - 1) (s + sgn) (c + chk) sd
    (bytes, rounds, sub) = (paramBytes params, paramRounds params, paramSubvariant params)

main :: IO ()
main = runBenchmark "bytearray-compare-copy" prepare
