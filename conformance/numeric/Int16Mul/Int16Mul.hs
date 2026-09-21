-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | JVM entry: timesInt16# with overflowing product (RO-4 / W1.16 follow-up).
-- Operands depend on the entry Int# so STG cannot constant-fold the multiply.
-- With args=0: 300 * 200 = 60000; narrow to Int16 → -5536.
-- A missing narrow (or folded literal) is caught by the no-int16-narrow mutant.
module Int16Mul (entry) where

import GHC.Exts

{-# NOINLINE left #-}
left :: Int# -> Int16#
left n = intToInt16# (300# +# n)

{-# NOINLINE right #-}
right :: Int# -> Int16#
right n = intToInt16# (200# +# n)

entry :: Int# -> Int#
entry n = int16ToInt# (timesInt16# (left n) (right n))
