-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module PinnedContents (pinnedContents) where

import GHC.Exts
  ( mutableByteArrayContents#, newPinnedByteArray#
  , readWord8Array#, readWord8OffAddr#
  , touch#, word2Int#, word8ToWord#, wordToWord8#
  , writeWord8Array#, writeWord8OffAddr#
  )
import GHC.Types (IO(..), Int(..))

-- Both byte indices are within the eight-byte pinned allocation. Each
-- read follows a write to that byte through the other view of the same
-- array. Retain the original array through the final address access.
{-# NOINLINE pinnedContents #-}
pinnedContents :: IO (Int, Int)
pinnedContents = IO $ \s0 ->
  case newPinnedByteArray# 8# s0 of
    (# s1, array #) ->
      case writeWord8Array# array 3# (wordToWord8# 0x80##) s1 of
        s2 -> case mutableByteArrayContents# array of
          addr -> case readWord8OffAddr# addr 3# s2 of
            (# s3, fromAddr #) ->
              case writeWord8OffAddr# addr 4# (wordToWord8# 0xff##) s3 of
                s4 -> case readWord8Array# array 4# s4 of
                  (# s5, fromArray #) -> case touch# array s5 of
                    s6 -> (# s6,
                             ( I# (word2Int# (word8ToWord# fromAddr))
                             , I# (word2Int# (word8ToWord# fromArray))
                             ) #)
