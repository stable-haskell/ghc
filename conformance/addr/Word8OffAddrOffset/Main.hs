-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | readWord8OffAddr# base+index composition native pin. Buffer holds
-- bytes 0..15. From the moved base (buf+1) index 0 must read 1 and index
-- 1 must read 2; from buf+12 index 0 must read 12; from buf+5 index 3
-- must read 8 — the effective address is base+index with no scaling and
-- no drift. Index 15 from the aligned base is the last valid byte (the
-- boundary-valid edge). Out-of-span reads are native UB and stay
-- unpinned here; the JVM side faults closed (readword8-oob-* MemCheck
-- cases). Native-only (no jvm_entry): see Word8OffAddrRead.
module Main (main) where

import Foreign.C.Types (CChar)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Ptr (Ptr (..), plusPtr)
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
      Ptr addr1 = buf `plusPtr` 1
      Ptr addr12 = buf `plusPtr` 12
      Ptr addr5 = buf `plusPtr` 5
  u0 <- readW8 addr1 0#
  u1 <- readW8 addr1 1#
  print (u0, u1)
  v0 <- readW8 addr12 0#
  print v0
  w3 <- readW8 addr5 3#
  print w3
  edge <- readW8 addr 15#
  print edge
  free buf
