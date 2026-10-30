<!-- SPDX-License-Identifier: Apache-2.0 -->
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where

import Control.Monad (unless)
import GHC.Exts
  ( indexArray#, indexSmallArray#
  , newArray#, newSmallArray#
  , sizeofMutableArray#, sizeofSmallMutableArray#
  , unsafeFreezeArray#, unsafeFreezeSmallArray#
  , unsafeThawArray#, unsafeThawSmallArray#
  , writeArray#, writeSmallArray#
  )
import GHC.Types (IO(..), Int(..))
import System.Exit (exitFailure)

-- | Array thaw/write/freeze roundtrip: a write through the thawed handle is
-- preserved across a supported re-freeze, and the thawed handle keeps its
-- size. Only live handles are read: the pre-thaw immutable array is never
-- touched after 'unsafeThawArray#', whose caller contract forbids further
-- use of the frozen handle (so no read through the obsolete alias occurs).
{-# NOINLINE thawArrayRoundtrip #-}
thawArrayRoundtrip :: IO (Int, Int, Int, Int)
thawArrayRoundtrip = IO $ \s0 ->
  case newArray# 3# (I# 0#) s0 of
    (# s1, mut #) -> case writeArray# mut 0# (I# 10#) s1 of
      s2 -> case writeArray# mut 1# (I# 20#) s2 of
        s3 -> case writeArray# mut 2# (I# 30#) s3 of
          s4 -> case unsafeFreezeArray# mut s4 of
            (# s5, frozen #) -> case unsafeThawArray# frozen s5 of
              (# s6, thawed #) -> case writeArray# thawed 1# (I# 99#) s6 of
                s7 -> case sizeofMutableArray# thawed of
                  size# -> case unsafeFreezeArray# thawed s7 of
                    (# s8, refrozen #) -> case indexArray# refrozen 1# of
                      (# I# seen #) -> case indexArray# refrozen 0# of
                        (# I# z #) -> case indexArray# refrozen 2# of
                          (# I# t #) -> (# s8, (I# seen, I# z, I# t, I# size) #)

-- | Small-array mirror of the supported thaw/write/freeze roundtrip.
{-# NOINLINE thawSmallArrayRoundtrip #-}
thawSmallArrayRoundtrip :: IO (Int, Int, Int, Int)
thawSmallArrayRoundtrip = IO $ \s0 ->
  case newSmallArray# 3# (I# 0#) s0 of
    (# s1, mut #) -> case writeSmallArray# mut 0# (I# 10#) s1 of
      s2 -> case writeSmallArray# mut 1# (I# 20#) s2 of
        s3 -> case writeSmallArray# mut 2# (I# 30#) s3 of
          s4 -> case unsafeFreezeSmallArray# mut s4 of
            (# s5, frozen #) -> case unsafeThawSmallArray# frozen s5 of
              (# s6, thawed #) -> case writeSmallArray# thawed 1# (I# 99#) s6 of
                s7 -> case sizeofSmallMutableArray# thawed of
                  size# -> case unsafeFreezeSmallArray# thawed s7 of
                    (# s8, refrozen #) -> case indexSmallArray# refrozen 1# of
                      (# I# seen #) -> case indexSmallArray# refrozen 0# of
                        (# I# z #) -> case indexSmallArray# refrozen 2# of
                          (# I# t #) -> (# s8, (I# seen, I# z, I# t, I# size) #)

-- | A second thaw after a supported freeze keeps earlier writes: each
-- generation is read only through its own live frozen handle, never through
-- an obsolete pre-thaw alias.
{-# NOINLINE rethawAfterFreeze #-}
rethawAfterFreeze :: IO (Int, Int)
rethawAfterFreeze = IO $ \s0 ->
  case newArray# 2# (I# 0#) s0 of
    (# s1, mut #) -> case writeArray# mut 0# (I# 5#) s1 of
      s2 -> case unsafeFreezeArray# mut s2 of
        (# s3, frozen #) -> case unsafeThawArray# frozen s3 of
          (# s4, thawed #) -> case writeArray# thawed 0# (I# 77#) s4 of
            s5 -> case unsafeFreezeArray# thawed s5 of
              (# s6, frozen2 #) -> case unsafeThawArray# frozen2 s6 of
                (# s7, thawed2 #) -> case writeArray# thawed2 1# (I# 88#) s7 of
                  s8 -> case unsafeFreezeArray# thawed2 s8 of
                    (# s9, frozen3 #) -> case indexArray# frozen3 0# of
                      (# I# a #) -> case indexArray# frozen3 1# of
                        (# I# b #) -> (# s9, (I# a, I# b) #)

-- | Boundary: thaw of an empty array has size zero (no reads performed).
{-# NOINLINE emptyThawSize #-}
emptyThawSize :: IO (Int, Int)
emptyThawSize = IO $ \s0 ->
  case newArray# 0# (I# 0#) s0 of
    (# s1, mut #) -> case unsafeFreezeArray# mut s1 of
      (# s2, frozen #) -> case unsafeThawArray# frozen s2 of
        (# s3, thawed #) -> case sizeofMutableArray# thawed of
          a# -> case newSmallArray# 0# (I# 0#) s3 of
            (# s4, smut #) -> case unsafeFreezeSmallArray# smut s4 of
              (# s5, sfrozen #) -> case unsafeThawSmallArray# sfrozen s5 of
                (# s6, sthawed #) -> case sizeofSmallMutableArray# sthawed of
                  b# -> (# s6, (I# a#, I# b#) #)

check :: String -> IO Bool -> IO Bool
check label action = do
  passed <- action
  putStrLn ((if passed then "ok " else "FAIL ") ++ label)
  pure passed

main :: IO ()
main = do
  checks <- sequence
    [ check "array thaw write freeze roundtrip preserves content" $ do
        seen <- thawArrayRoundtrip
        pure (seen == (99, 10, 30, 3))
    , check "small thaw write freeze roundtrip preserves content" $ do
        seen <- thawSmallArrayRoundtrip
        pure (seen == (99, 10, 30, 3))
    , check "second thaw after freeze preserves earlier writes" $ do
        seen <- rethawAfterFreeze
        pure (seen == (77, 88))
    , check "empty thaw has size zero" $ do
        sizes <- emptyThawSize
        pure (sizes == (0, 0))
    ]
  unless (and checks) exitFailure
