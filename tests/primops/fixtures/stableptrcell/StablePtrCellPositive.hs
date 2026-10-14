-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module StablePtrCellPositive (stablePtrCellPositive) where

import GHC.Exts (Int#, Int(..))
import GHC.Types (IO(..))
import StablePtrCellSlice
  ( spcBAElem, spcBAWord8, spcOffElem, spcOffWord8, spcEqDistinct, spcReplace
  )

-- All-12 positive StablePtrCell exercise: eight scalar Ints for
-- native/JVM differential (each fits in Int):
--   (baElem, baWord8unaligned, baWord8aligned, offElem,
--    offWord8unaligned, offWord8aligned, eqDistinct, replace)
-- Every observable is a deRef'd payload or an eq boolean folded into an
-- Int#; raw StablePtr words are never compared (they differ across legs
-- by construction). Index results are folded in beside read results (any
-- F-P1 read/index skew changes the sums and fails differential), and the
-- expected values below are derived by construction in
-- StablePtrCellVectors.json: (82, 15, 19, 23, 27, 35, 6, 124).
{-# NOINLINE stablePtrCellPositive #-}
stablePtrCellPositive :: IO (Int, Int, Int, Int, Int, Int, Int, Int)
stablePtrCellPositive = IO $ \s ->
  (# s, ( I# (spcBAElem 41#)
        , I# (spcBAWord8 1# 7#)
        , I# (spcBAWord8 8# 9#)
        , I# (spcOffElem 0# 11#)
        , I# (spcOffWord8 3# 13#)
        , I# (spcOffWord8 16# 17#)
        , I# (spcEqDistinct 5#)
        , I# (spcReplace 23#) ) #)
