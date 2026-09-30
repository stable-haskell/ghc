-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | readWideCharOffAddr# native pin: element scaling (index*4 bytes),
-- little-endian order, and zero-extension. Buffer one holds bytes
-- 0..15; indices 0..3 must read the LE 32-bit words
-- (50462976,117835012,185207048,252579084) — a byte-offset lowering
-- would print 67305985 at index 1 and a big-endian lowering 66051 at
-- index 0. Buffer two holds bytes FF FF 00 80 41 42 43 44; indices
-- 0..1 must read (2147549183,1145258561) — a sign-extending lowering
-- would print a negative first value. Native-only: compiled code has
-- no readable Addr# source yet (byteArrayContents# unimplemented), so
-- there is no jvm_entry; the JVM RTS side is pinned by the widechar-*
-- MemCheck cases and wired by the WideCharExec tests.
module Main (main) where

import Foreign.C.Types (CChar, CUChar)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Ptr (Ptr (..))
import Foreign.Storable (pokeByteOff)
import GHC.Exts
import GHC.IO (IO (..))
import Prelude

readWC :: Addr# -> Int# -> IO Int
readWC a i = IO $ \s0 -> case readWideCharOffAddr# a i s0 of
  (# s1, c #) -> (# s1, I# (ord# c) #)

pokeRange :: Ptr a -> Int -> IO ()
pokeRange _ 16 = return ()
pokeRange buf i = do
  pokeByteOff buf i (fromIntegral i :: CChar)
  pokeRange buf (i + 1)

main :: IO ()
main = do
  buf <- mallocBytes 16
  pokeRange buf 0
  let Ptr addr = buf
  a <- readWC addr 0#
  b <- readWC addr 1#
  c <- readWC addr 2#
  d <- readWC addr 3#
  print (a, b, c, d)
  free buf
  buf2 <- mallocBytes 8
  pokeByteOff buf2 0 (0xFF :: CUChar)
  pokeByteOff buf2 1 (0xFF :: CUChar)
  pokeByteOff buf2 2 (0x00 :: CUChar)
  pokeByteOff buf2 3 (0x80 :: CUChar)
  pokeByteOff buf2 4 (0x41 :: CUChar)
  pokeByteOff buf2 5 (0x42 :: CUChar)
  pokeByteOff buf2 6 (0x43 :: CUChar)
  pokeByteOff buf2 7 (0x44 :: CUChar)
  let Ptr addr2 = buf2
  e <- readWC addr2 0#
  f <- readWC addr2 1#
  print (e, f)
  free buf2
