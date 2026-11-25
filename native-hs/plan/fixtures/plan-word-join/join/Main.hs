{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import GHC.Exts (Word (W#), Word#, plusWord#, minusWord#, eqWord#)

-- Both branches tail-apply the local function capturing y. The original pinned
-- frontend must actually retain the required let-no-escape before admission.
{-# NOINLINE rawJoinWord #-}
rawJoinWord :: Word# -> Word# -> Word#
rawJoinWord x y =
  let {-# NOINLINE finish #-}
      finish :: Word# -> Word#
      finish z = plusWord# z y
  in case eqWord# x 0## of
       1# -> finish (minusWord# x 1##)
       _ -> finish (plusWord# x 1##)

observe :: (Word, Word) -> Word
observe (W# x, W# y) = W# (rawJoinWord x y)

-- Twenty-four original inputs; full unsigned stdout comes only from rawJoinWord.
probes :: [(Word, Word)]
probes =
  [ (0, 0), (0, 1), (0, 18446744073709551615)
  , (1, 7), (7, 1), (18446744073709551615, 7), (7, 18446744073709551615)
  , (18446744073709551609, 1), (1, 18446744073709551609)
  , (18446744073709551609, 18446744073709551615)
  , (18446744073709551615, 18446744073709551609)
  , (42, 17), (18446744073709551574, 17), (17, 18446744073709551574)
  , (9223372036854775807, 0), (9223372036854775808, 0)
  , (9223372036854775807, 1), (9223372036854775808, 18446744073709551615)
  , (9223372036854775807, 9223372036854775807)
  , (9223372036854775808, 9223372036854775808)
  , (9223372036854775808, 9223372036854775807)
  , (9223372036854775807, 9223372036854775808)
  , (18446744073709551615, 1), (18446744073709551615, 18446744073709551615)
  ]

main :: IO ()
main = mapM_ (print . observe) probes
