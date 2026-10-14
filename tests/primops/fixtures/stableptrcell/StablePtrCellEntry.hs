-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module StablePtrCellEntry (entry) where

import GHC.Exts
import StablePtrCellSlice

-- Entry-style differential corpus for the L-StablePtr slice: arms 0-17,
-- each returning its Int# result for the launcher to print. Values must
-- match the native oracle corpus exactly (see StablePtrCellVectors.json
-- for the construction-derived expectations). A --io Main cannot link yet
-- (startup-hello scope: base pulls the stack-observability family).

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  -- Bytearray element group (index x8).
  0# -> spcBAElem 41# -- 82
  1# -> spcBAElem 0# -- 0
  2# -> spcBAElem (-7#) -- -14
  -- Bytearray byte group (any in-span offset, aligned or not).
  3# -> spcBAWord8 1# 7# -- 15
  4# -> spcBAWord8 8# 9# -- 19
  5# -> spcBAWord8 24# 3# -- 7
  -- Offaddr element group (index x8 over contents).
  6# -> spcOffElem 0# 11# -- 23
  7# -> spcOffElem 2# 5# -- 11
  8# -> spcOffElem 3# (-4#) -- -7
  -- Offaddr byte group (any in-span offset, aligned or not).
  9# -> spcOffWord8 3# 13# -- 27
  10# -> spcOffWord8 16# 17# -- 35
  11# -> spcOffWord8 24# 2# -- 5
  -- Identity and replacement.
  12# -> spcEqDistinct 5# -- 6
  13# -> spcEqDistinct 0# -- 1
  14# -> spcReplace 23# -- 124
  15# -> spcReplace 0# -- 101
  -- Second-value coverage (straddling unaligned cells).
  16# -> spcBAWord8 15# 6# -- 13
  17# -> spcOffWord8 7# 8# -- 17
  _# -> 987654321#
