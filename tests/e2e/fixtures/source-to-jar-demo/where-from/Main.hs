-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Internal.InfoProv.Types (getIPE)
import GHC.IO (IO (..))
import GHC.Prim (whereFrom#)

-- Single-word probe constructor. The NOINLINE builder plus literal
-- selectors keep the values runtime-shaped at -O0 and -O1 (the
-- WhereFromEntry discipline in tests/primops/fixtures/wherefrom/).
data Probe = Probe Int#

{-# NOINLINE mkProbe #-}
mkProbe :: Int# -> Probe
mkProbe n = Probe n

-- Raw whereFrom# over a caller-owned 72-byte pinned buffer (InfoProvEnt
-- layout: info @0, provenance @8; rts/include/rts/IPE.h). The buffer stays
-- mutable: pattern-filled, handed to the primop via mutableByteArrayContents#,
-- then snapshotted with readWord8Array# threading State# through all 72
-- reads, so the Addr# write is State#-ordered before the snapshot (the
-- UnpackClosureNativeMain.whereFromDesc recipe, kept mutable).
{-# NOINLINE rawEntry #-}
rawEntry :: Probe -> IO (Int, [Word])
rawEntry p = IO $ \s0 ->
  case newPinnedByteArray# 72# s0 of
    (# s1, mba #) ->
      case fill mba 0# s1 of
        s2 -> case whereFrom# p (mutableByteArrayContents# mba) s2 of
          (# s3, flag #) -> case snap mba 0# s3 of
            (# s4, ws #) -> (# s4, (I# flag, ws) #)
  where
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
-- Nothing $ \p -> Just <$> peekInfoProv (ipeProv p)), with the
-- out-of-scope CString peek replaced by a trivial continuation: the same
-- primop path, no provenance bytes observed.
{-# NOINLINE provHit #-}
provHit :: Probe -> IO Bool
provHit p = getIPE p False (\_ -> pure True)

sentinel :: [Word]
sentinel = replicate 72 0x5A

main :: IO ()
main = case mkProbe 41# of
  p@(Probe _) -> do
    (f1, img1) <- rawEntry p
    (f2, img2) <- rawEntry p
    g <- provHit p
    if f1 /= 0 && f1 /= 1
      then error "wherefrom:flag-domain"
      else if f1 /= f2
        then error "wherefrom:flag-unstable"
        else if img1 /= img2
          then error "wherefrom:image-unstable"
          else if (f1 == 1) /= g
            then error "wherefrom:raw-wrapper-disagree"
            else if f1 == 0 && img1 /= sentinel
              then error "wherefrom:miss-clobbered"
              else if f1 == 1 && img1 == sentinel
                then error "wherefrom:hit-empty"
                else putStrLn "wherefrom:ok"
