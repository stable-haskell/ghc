-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | readWord8OffAddr# native pin: index==offset identity (Word8 width is
-- 1, so the element index is the byte offset, no scaling) and
-- zero-extension. Buffer one holds bytes 0..15; indices 0..3 must read
-- (0,1,2,3) — a scaled lowering would print 0 at every index only if it
-- also mis-scaled, and any nonzero base drift shows immediately. Buffer
-- two holds bytes FF 80 00 7F 41 42 43 44; indices 0..3 must read
-- (255,128,0,127) — a sign-extending lowering would print
-- (-1,-128,0,127). Native-only: compiled code has no readable Addr#
-- source yet (byteArrayContents# unimplemented), so there is no
-- jvm_entry; the JVM RTS side is pinned by the readword8-* MemCheck
-- cases and wired by the ReadWord8Exec tests plus the emit-run test.
module Main (main) where

import Foreign.C.Types (CChar, CUChar)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Ptr (Ptr (..))
import Foreign.Storable (pokeByteOff)
import GHC.Exts
import GHC.IO (IO (..))
import Prelude

readW8 :: Addr# -> Int# -> IO Int
readW8 a i = IO $ \s0 -> case readWord8OffAddr# a i s0 of
  (# s1, w #) -> (# s1, I# (word2Int# (word8ToWord# w)) #)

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
  a <- readW8 addr 0#
  b <- readW8 addr 1#
  c <- readW8 addr 2#
  d <- readW8 addr 3#
  print (a, b, c, d)
  free buf
  buf2 <- mallocBytes 8
  pokeByteOff buf2 0 (0xFF :: CUChar)
  pokeByteOff buf2 1 (0x80 :: CUChar)
  pokeByteOff buf2 2 (0x00 :: CUChar)
  pokeByteOff buf2 3 (0x7F :: CUChar)
  pokeByteOff buf2 4 (0x41 :: CUChar)
  pokeByteOff buf2 5 (0x42 :: CUChar)
  pokeByteOff buf2 6 (0x43 :: CUChar)
  pokeByteOff buf2 7 (0x44 :: CUChar)
  let Ptr addr2 = buf2
  e <- readW8 addr2 0#
  f <- readW8 addr2 1#
  g <- readW8 addr2 2#
  h <- readW8 addr2 3#
  print (e, f, g, h)
  free buf2
