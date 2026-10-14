-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module VecByteArraySupport where
import GHC.Exts

-- Raw byte patterns include binary64/binary32 signaling NaNs, payloads and
-- negative zero. No Java/Haskell floating conversion enters the memory path.
{-# NOINLINE sourceByte #-}
sourceByte :: Int# -> Int# -> Int#
sourceByte seed i = case remInt# i 64# of
  0# -> 1#
  1# -> 0#
  2# -> 0#
  3# -> 0#
  4# -> 0#
  5# -> 0#
  6# -> 240#
  7# -> 127#
  8# -> 0#
  9# -> 0#
  10# -> 0#
  11# -> 0#
  12# -> 0#
  13# -> 0#
  14# -> 0#
  15# -> 128#
  16# -> 1#
  17# -> 0#
  18# -> 128#
  19# -> 127#
  20# -> 0#
  21# -> 0#
  22# -> 0#
  23# -> 128#
  24# -> 69#
  25# -> 35#
  26# -> 193#
  27# -> 255#
  28# -> 0#
  29# -> 0#
  30# -> 0#
  31# -> 0#
  32# -> 188#
  33# -> 154#
  34# -> 120#
  35# -> 86#
  36# -> 52#
  37# -> 18#
  38# -> 248#
  39# -> 255#
  40# -> 0#
  41# -> 0#
  42# -> 0#
  43# -> 0#
  44# -> 0#
  45# -> 0#
  46# -> 0#
  47# -> 128#
  48# -> 0#
  49# -> 0#
  50# -> 0#
  51# -> 0#
  52# -> 0#
  53# -> 0#
  54# -> 0#
  55# -> 0#
  _ -> andI# (i *# 37# +# seed) 255#

{-# NOINLINE initialize #-}
initialize :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
initialize array i n seed state = case i >=# n of
  0# -> case writeWord8Array# array i (wordToWord8# (int2Word# (sourceByte seed i))) state of
    next -> initialize array (i +# 1#) n seed next
  _ -> state

{-# NOINLINE checksum #-}
checksum :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
checksum array i n total state = case i >=# n of
  0# -> case readWord8Array# array i state of
    (# next, byte #) -> checksum array (i +# 1#) n (total +# (i +# 1#) *# word2Int# (word8ToWord# byte)) next
  _ -> (# state, total #)
