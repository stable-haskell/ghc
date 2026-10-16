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
-- layout: info @0, provenance @8; rts/include/rts/IPE.h). The buffer is
-- pattern-filled, frozen, then snapshotted through the frozen alias: the
-- pinned Addr# write lands in these same bytes (the
-- UnpackClosureNativeMain.whereFromDesc recipe).
{-# NOINLINE rawEntry #-}
rawEntry :: Probe -> IO (Int, [Word])
rawEntry p = IO $ \s0 ->
  case newPinnedByteArray# 72# s0 of
    (# s1, mba #) ->
      case fill mba 0# s1 of
        s2 -> case unsafeFreezeByteArray# mba s2 of
          (# s3, ba #) ->
            case whereFrom# p (byteArrayContents# ba) s3 of
              (# s4, flag #) -> (# s4, (I# flag, bytes ba) #)
  where
    fill :: MutableByteArray# s -> Int# -> State# s -> State# s
    fill mba i s
      | I# i >= 72 = s
      | otherwise = fill mba (i +# 1#) (writeWord8Array# mba i pat s)
      where
        pat = wordToWord8# 0x5A##
    bytes :: ByteArray# -> [Word]
    bytes ba = go 0#
      where
        go i
          | I# i >= 72 = []
          | otherwise = W# (word8ToWord# (indexWord8Array# ba i)) : go (i +# 1#)

-- The getIPE core of pinned GHC.Internal.InfoProv.whereFrom (getIPE obj
-- Nothing $ \p -> Just <$> peekInfoProv (ipeProv p)), with the
-- out-of-scope CString peek replaced by a trivial continuation: the same
-- primop path, no provenance bytes observed.
{-# NOINLINE provHit #-}
provHit :: Probe -> IO Bool
provHit p = getIPE p Nothing (\_ -> pure True)

sentinel :: [Word]
sentinel = replicate 72 0x5A

main :: IO ()
main = do
  let p = mkProbe 41#
  (f1, img1) <- rawEntry p
  (f2, img2) <- rawEntry p
  g <- provHit p
  if f1 /= f2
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
