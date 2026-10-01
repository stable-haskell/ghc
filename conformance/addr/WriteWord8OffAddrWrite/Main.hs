-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | writeWord8OffAddr# native pin: byte offset (no element scaling),
-- single-byte width (neighbours untouched), and low-8-bit stores.
-- Buffer holds 16 zeroed bytes; writes at 0..3 must read back
-- (65,255,0,128) — an element-scaled lowering would write bytes 0,8,..
-- instead, and a dropped high bit would print 127 at offset 1. From
-- the offset base (buf+8) a write of 0x42 must read back 66 at
-- absolute 8 while 7 and 9 stay 0 — a base-ignoring lowering would
-- print 66 at absolute 0. Out-of-span writes are native UB and stay
-- unpinned here; the JVM side faults closed (writeword8-oob-*
-- MemCheck cases). Native-only: compiled code has no writable Addr#
-- source yet (byteArrayContents# unimplemented), so there is no
-- jvm_entry; the JVM RTS side is pinned by the writeword8-* MemCheck
-- cases and wired by the WriteWord8Exec tests.
module Main (main) where

import Foreign.C.Types (CChar)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Ptr (Ptr (..), plusPtr)
import Foreign.Storable (pokeByteOff)
import GHC.Exts
import GHC.IO (IO (..))
import Prelude

writeW8 :: Addr# -> Int# -> Word# -> IO ()
writeW8 a i w = IO $ \s0 -> case writeWord8OffAddr# a i (wordToWord8# w) s0 of
  s1 -> (# s1, () #)

readW8 :: Addr# -> Int# -> IO Word
readW8 a i = IO $ \s0 -> case readWord8OffAddr# a i s0 of
  (# s1, w #) -> (# s1, W# (word8ToWord# w) #)

zeroRange :: Ptr a -> Int -> IO ()
zeroRange _ 16 = return ()
zeroRange buf i = do
  pokeByteOff buf i (0 :: CChar)
  zeroRange buf (i + 1)

main :: IO ()
main = do
  buf <- mallocBytes 16
  zeroRange buf 0
  let Ptr addr = buf
  writeW8 addr 0# 0x41##
  writeW8 addr 1# 0xFF##
  writeW8 addr 2# 0x00##
  writeW8 addr 3# 0x80##
  a <- readW8 addr 0#
  b <- readW8 addr 1#
  c <- readW8 addr 2#
  d <- readW8 addr 3#
  print (a, b, c, d)
  let Ptr addr8 = buf `plusPtr` 8
  writeW8 addr8 0# 0x42##
  e <- readW8 addr 8#
  f <- readW8 addr 7#
  g <- readW8 addr 9#
  print (e, f, g)
  free buf
