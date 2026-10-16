-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Internal.InfoProv.Types (InfoProv (..), InfoProvEnt, getIPE, ipeProv, peekInfoProv)
import GHC.Internal.Ptr (Ptr (..))
import GHC.IO (IO (..))
import GHC.Prim (whereFrom#)

-- Single-word probe constructor. The NOINLINE builder plus literal
-- selectors keep the values runtime-shaped at -O0 and -O1 (the
-- WhereFromEntry discipline in tests/primops/fixtures/wherefrom/).
data Probe = Probe Int#

{-# NOINLINE mkProbe #-}
mkProbe :: Int# -> Probe
mkProbe n = Probe n

-- Typed view of a caller-owned entry buffer. The phantom parameter is
-- InfoProvEnt by construction; the Ptr must never outlive the MBA below.
asEnt :: Addr# -> Ptr InfoProvEnt
asEnt a = Ptr a

-- Raw whereFrom# over a caller-owned 72-byte pinned buffer (InfoProvEnt
-- layout: info @0, provenance @8; rts/include/rts/IPE.h). The buffer stays
-- mutable: pattern-filled, handed to the primop via mutableByteArrayContents#,
-- then snapshotted with readWord8Array# threading State# through all 72
-- reads, so the Addr# write is State#-ordered before the snapshot (the
-- UnpackClosureNativeMain.whereFromDesc recipe, kept mutable).
--
-- On a hit the entry is decoded to a typed InfoProv INSIDE the pinned MBA
-- lifetime via ipeProv/peekInfoProv, with keepAlive# on the MBA covering the
-- whole IO action (the pinned allocaBytes Alloc135-141 precedent); no Ptr
-- is returned for decoding after its owner drops. On a miss no decode is
-- attempted (sentinel bytes are not a valid entry) and the decode is
-- Nothing by construction; a miss fails this run (HIT required).
{-# NOINLINE rawEntry #-}
rawEntry :: Probe -> IO (Int, [Word], Maybe InfoProv)
rawEntry p = IO $ \s0 ->
  case newPinnedByteArray# 72# s0 of
    (# s1, mba #) -> keepAlive# mba s1 (body mba)
  where
    body :: MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, (Int, [Word], Maybe InfoProv) #)
    body mba s = case fill mba 0# s of
      s2 -> case whereFrom# p (mutableByteArrayContents# mba) s2 of
        (# s3, flag #)
          | I# flag == 1 ->
              case peekInfoProv (ipeProv (asEnt (mutableByteArrayContents# mba))) of
                IO k -> case k s3 of
                  (# s4, prov #) -> case snap mba 0# s4 of
                    (# s5, ws #) -> (# s5, (I# flag, ws, Just prov) #)
          | otherwise -> case snap mba 0# s3 of
              (# s4, ws #) -> (# s4, (I# flag, ws, Nothing) #)
    fill :: MutableByteArray# s -> Int# -> State# s -> State# s
    fill mba i s
      | I# i >= 72 = s
      | otherwise = fill mba (i +# 1#) (writeWord8Array# mba i pat s)
      where
        pat = wordToWord8# 0x5A##
    snap :: MutableByteArray# s -> Int# -> State# s -> (# State# s, [Word] #)
    snap mba i s
      | I# i >= 72 = (# s, [] #)
      | otherwise = case readWord8Array# mba i s of
          (# s', w8 #) -> case snap mba (i +# 1#) s' of
            (# s'', ws #) -> (# s'', W# (word8ToWord# w8) : ws #)

-- The getIPE core of pinned GHC.Internal.InfoProv.whereFrom (getIPE obj
-- Nothing $ \ent -> Just <$> peekInfoProv (ipeProv ent)): the same primop
-- path, provenance observed as a typed value. Unlike the conditional
-- fixture, Nothing is a FAILURE here: both backends must publish IPE for
-- the probe constructor (native via -finfo-table-map, JVM via link-time
-- IpeRegistry publication), so the wrapper must decode Just.
{-# NOINLINE provInfo #-}
provInfo :: Probe -> IO (Maybe InfoProv)
provInfo p = getIPE p Nothing (\ent -> Just <$> peekInfoProv (ipeProv ent))

sentinel :: [Word]
sentinel = replicate 72 0x5A

isN :: Maybe a -> Bool
isN Nothing = True
isN (Just _) = False

main :: IO ()
main = case mkProbe 41# of
  p@(Probe _) -> do
    (f1, img1, d1) <- rawEntry p
    (f2, img2, d2) <- rawEntry p
    w1 <- provInfo p
    w2 <- provInfo p
    if f1 /= 1 || f2 /= 1
      then error "wherefrom-hit:flag-not-hit"
      else if img1 == sentinel || img2 == sentinel
        then error "wherefrom-hit:hit-empty"
        else if isN d1 || isN d2
          then error "wherefrom-hit:raw-miss-decode"
          else if isN w1 || isN w2
            then error "wherefrom-hit:wrapper-miss"
            else if d1 /= d2
              then error "wherefrom-hit:raw-decoded-unstable"
              else if w1 /= w2
                then error "wherefrom-hit:wrapper-decoded-unstable"
                else if d1 /= w1
                  then error "wherefrom-hit:raw-wrapper-decoded-disagree"
                  else putStrLn "wherefrom-hit:ok"
