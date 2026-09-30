-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | readWideCharOffAddr# unaligned + edge native pin. Buffer holds bytes
-- 0..15. From the odd base (buf+1) indices 0..1 must read the LE words
-- (67305985,134678021), and from buf+2 index 0 must read 84148994:
-- unaligned bases read on this host (x86-64/AArch64) with the same
-- element scaling. Index 3 from the aligned base is the last full word
-- (bytes 12..15 -> 252579084): the boundary-valid edge. Out-of-span
-- reads are native UB and stay unpinned here; the JVM side faults
-- closed (widechar-oob-* MemCheck cases). Native-only (no jvm_entry):
-- see WideCharOffAddrRead.
module Main (main) where

import Foreign.C.Types (CChar)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Ptr (Ptr (..), plusPtr)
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
      Ptr addr1 = buf `plusPtr` 1
      Ptr addr2 = buf `plusPtr` 2
  u0 <- readWC addr1 0#
  u1 <- readWC addr1 1#
  print (u0, u1)
  v0 <- readWC addr2 0#
  print v0
  edge <- readWC addr 3#
  print edge
  free buf
