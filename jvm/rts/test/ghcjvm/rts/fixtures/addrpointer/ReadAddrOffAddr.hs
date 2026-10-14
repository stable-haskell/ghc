-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | F-A2 'readAddrOffAddr#' reader template with a self-sufficient
-- native proof 'main'.
--
-- Pinned GHC compiles and runs this file natively (-O0/-O1): a real
-- 3-cell pointer array with distinct CString fields plus index/base
-- arithmetic probes. Native setup uses @newCString@/@pokeArray@; that
-- does not authorize a JVM @writeAddrOffAddr#@. The JVM side feeds
-- the same compiled reader from trusted RTS registered cells only
-- (unregistered loads refuse; see AddrPointerCheck).
--
-- Layout contract (driver-supplied array): cell 0 points at @"first"@,
-- cell 1 at @"second"@ (distinct strings; vectors also cover empty,
-- multibyte/non-BMP, and embedded-NUL fields). Compared values are
-- strings and booleans, never native numeric addresses. Expected
-- observations:
--
-- * field reads return the distinct CString contents (ASCII, empty,
--   multibyte/non-BMP, embedded-NUL truncated at the first NUL);
-- * the scale probe reads index 1 from base and index 0 from @base+8@:
--   equal (element scaling vs byte offset), while cell 0 differs;
-- * a nonzero base with a negative in-span index reads the first cell;
-- * a zero cell compares equal to @nullAddr#@;
-- * an interior-pointer cell reads the exact suffix.
--
-- @base+1@ (unaligned partial cell) is a JVM REFUSAL case (native has
-- no typed registry refusal rule) and is never dereferenced: the
-- reader never invents a native pointer by arithmetic and loads
-- through it.
module Main (main, probe) where

import Control.Monad (unless)
import Foreign.C.String (newCString)
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array (mallocArray, pokeArray)
import Foreign.Ptr (Ptr (..))
import GHC.Exts
import GHC.Int (Int (..))
import GHC.IO (IO (..))
import Prelude

-- | Lifted box for a loaded pointer cell. @IO Addr#@ is ill-kinded
-- ('IO' needs a lifted argument), so the reader carries cells boxed.
data BoxedPtr = BoxedPtr Addr#

-- | Load one pointer cell: base @Addr#@, element index @Int#@.
readCell :: Addr# -> Int# -> IO BoxedPtr
readCell base i = IO $ \s -> case readAddrOffAddr# base i s of
  (# s', p #) -> (# s', BoxedPtr p #)

-- | Injectable byte reader: address plus byte offset to the byte value.
-- The probe injects the stateful native reader below; the JVM side
-- feeds the same reader shape from registered cells.
type ByteReader = Addr# -> Int# -> IO Int

-- | Stateful native byte load. Per JVM carrier policy our
-- 'indexCharOffAddr#' is STATIC-only (pure immutable-literal
-- indexing) and must never read NATIVE-returned pointers, which
-- address live mutable memory. (Not a universal GHC rule: GHC's
-- 'indexCharOffAddr#' reads any 'Addr#'.).
readByteNative :: ByteReader
readByteNative p n = IO $ \s -> case readInt8OffAddr# p n s of
  (# s', b #) -> (# s', I# (andI# (int8ToInt# b) 255#) #)

-- | CString bytes up to (excluding) the first NUL, as a list of words.
peekCStringBytes :: ByteReader -> BoxedPtr -> IO [Int]
peekCStringBytes readByte (BoxedPtr p) = go 0#
  where
    go :: Int# -> IO [Int]
    go n = do
      b <- readByte p n
      if b == 0 then pure [] else (b :) <$> go (n +# 1#)

fingerprint :: [Int] -> Int
fingerprint = foldl (\a b -> a * 131 + b) 0

-- | Probe driver over an explicitly injected array base: the scale
-- probe (@index 1 == base+8\/index 0@ with distinct first\/second
-- strings) plus the negative in-span index. @base+1@ is NOT read here:
-- it is a refusal case, never a dereference.
probe :: Addr# -> IO (Int, Int, Int, Int, Bool, Bool)
probe base = do
  let peek = peekCStringBytes readByteNative
  p0 <- readCell base 0#
  p1 <- readCell base 1#
  q0 <- readCell (base `plusAddr#` 8#) 0#
  pNeg <- readCell (base `plusAddr#` 16#) (-2#)
  b0 <- peek p0
  b1 <- peek p1
  bq <- peek q0
  bN <- peek pNeg
  pure (fingerprint b0, fingerprint b1, fingerprint bq, fingerprint bN, b1 == bq, b0 /= b1)

main :: IO ()
main = do
  -- Self-sufficient native proof: a real 3-cell pointer array
  -- [s0, s1, s0] with distinct first/second strings. Exercises the
  -- index1==base+8/index0 scale probe and the negative in-span
  -- index; base+1 stays unread (JVM refusal case).
  s0 <- newCString "alpha0"
  s1 <- newCString "beta1"
  arr <- mallocArray 3
  pokeArray arr [s0, s1, s0]
  out@(f0, f1, fq, fN, scaleOk, distinctOk) <- probe (ptrToAddr arr)
  print out
  unless (scaleOk && distinctOk && fq == f1 && fN == f0) (fail "probe mismatch")
  free arr >> free s0 >> free s1
  where
    ptrToAddr (Ptr a) = a
