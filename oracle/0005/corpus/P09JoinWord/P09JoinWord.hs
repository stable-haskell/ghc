-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P09JoinWord (entry) where

import GHC.Exts

-- | Two recursive join points. `bump` mentions `i`, the outer loop's index, so
-- it cannot be floated to the top level: a closed inner loop was floated out at
-- -O1 in two earlier attempts and `recursive_join_points` fell back to `1`.
-- Its trip count stays bounded at three, so the program remains linear --
-- P09NestedJoins nests to depth `i` and carries ARGS 4473 for that reason, while
-- this program runs at 10,000,000.
entry :: Int# -> Int#
entry n =
  let k = int2Word# n
      go i acc = case i of
        0## -> acc
        _ ->
          let bump j a = case j of
                0## -> a
                _ -> bump (minusWord# j 1##) (plusWord# a (and# i 1##))
           in go (minusWord# i 1##) (bump (and# i 3##) (xor# acc (timesWord# i k)))
   in word2Int# (go k 0##)
