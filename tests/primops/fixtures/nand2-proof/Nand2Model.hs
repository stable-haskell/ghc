-- SPDX-License-Identifier: Apache-2.0
-- | Hand scalar model of the two fetchNand primops (Goal 0024 NAND2 lane,
-- Lane D proof prep for Lane B U2).
--
-- STATUS: blocked-on-nand-adoption. Parked unexecuted with 'Nand2Slice':
-- no GHC compilation or execution in the authoring lane (Lane D
-- constraint; coordinator runs all qualification).
--
-- Pure Haskell reference for @fetchNandIntArray#@ and
-- @fetchNandWordAddr#@ over the 25 corpus arms. Values are unbounded
-- 'Integer's with explicit 64-bit masking ('tou64') and signed
-- reinterpretation ('wrap64', the 'Int#' arithmetic model). The NAND
-- update is complement-of-AND ('nandNew', D5: @new=~(old&operand)@,
-- return OLD); Int/Word interpretation differs, never the bitwise
-- update, so one function serves both reps.
--
-- The arm functions mirror 'Nand2Slice' worker-for-worker (same init,
-- same operand, same fold combination), so the coordinator differential
-- model-vs-native-slice validates this model against GHC itself, and
-- slice-vs-JVM validates the emitters. Arm 25 is the retained default
-- probe ('defaultProbe', must equal the @987654321#@ fallthrough in
-- 'Nand2Entry').
module Nand2Model
  ( mask64
  , tou64
  , wrap64
  , nandNew
  , armInit
  , armOperand
  , armModel
  , defaultProbe
  , maxArm
  ) where

import Data.Bits ((.&.), complement)

-- | 64-bit mask.
mask64 :: Integer
mask64 = 0xFFFFFFFFFFFFFFFF

-- | Unsigned 64-bit image of a value.
tou64 :: Integer -> Integer
tou64 v = v .&. mask64

-- | Signed 64-bit wrap (the 'Int#' arithmetic model).
wrap64 :: Integer -> Integer
wrap64 v =
  let m = tou64 v
  in if m > 0x7FFFFFFFFFFFFFFF then m - 0x10000000000000000 else m

-- | D5 NAND update: complement of AND, old returned. 'old' and 'operand'
-- are signed 64-bit values; the result is the signed new cell value.
nandNew :: Integer -> Integer -> Integer
nandNew old operand = wrap64 (complement (tou64 old .&. tou64 operand))

-- | Pinned target-cell init per arm (mirrors the slice worker inits).
armInit :: Int -> Integer
armInit k = case k of
  0 -> 0
  1 -> -1
  2 -> 0x7FFFFFFFFFFFFFFF
  3 -> -0x8000000000000000
  4 -> 1085102592571150095
  5 -> -1085102592571150096
  6 -> 0
  7 -> -1
  8 -> 0x7FFFFFFFFFFFFFFF
  9 -> -0x8000000000000000
  10 -> 1085102592571150095
  11 -> -1085102592571150096
  12 -> -1085102592571150096
  13 -> 0x7FFFFFFFFFFFFFFF
  14 -> 0
  15 -> -1
  16 -> 0x7FFFFFFFFFFFFFFF
  17 -> -0x8000000000000000
  18 -> 1085102592571150095
  19 -> -1085102592571150096
  20 -> 0
  21 -> 0
  22 -> 0
  23 -> 0
  24 -> 0
  _ -> error "Nand2Model.armInit: arm out of range"

-- | Pinned NAND operand per arm (mirrors the entry dispatch arguments).
armOperand :: Int -> Integer
armOperand k = case k of
  0 -> 0
  1 -> -1
  2 -> -1
  3 -> -1
  4 -> -1085102592571150096
  5 -> 1085102592571150095
  6 -> 0
  7 -> -1
  8 -> -1
  9 -> -1
  10 -> -1085102592571150096
  11 -> 1085102592571150095
  12 -> -1085102592571150096
  13 -> 0
  14 -> 0
  15 -> -1
  16 -> -1
  17 -> -1
  18 -> -1085102592571150096
  19 -> 1085102592571150095
  20 -> -1085102592571150096
  21 -> -1085102592571150096
  22 -> -1085102592571150096
  23 -> 1085102592571150095
  24 -> 1085102592571150095
  _ -> error "Nand2Model.armOperand: arm out of range"

-- | Single-NAND fold: old +# new.
singleFold :: Int -> Integer
singleFold k =
  let i = armInit k
  in wrap64 (i + nandNew i (armOperand k))

-- | Sequential double-NAND fold: the first operand is the pinned ALT0
-- constant (mirrors the slice), the second is the arm operand.
seqFold :: Int -> Integer
seqFold k =
  let o1 = armInit k
      c1 = nandNew o1 1085102592571150095
      o2 = c1
      f = nandNew o2 (armOperand k)
  in wrap64 (o1 + o2 + f)

-- | Sentinel fold: old +# new +# the two intact @==#@ checks (each 1).
guardFold :: Int -> Integer
guardFold k =
  let i = armInit k
  in wrap64 (i + nandNew i (armOperand k) + 2)

-- | Expected fold per arm; arm 25 is the default probe.
armModel :: Int -> Integer
armModel k
  | k == 25 = defaultProbe
  | k == 20 || k == 21 || k == 22 = seqFold k
  | k == 23 || k == 24 = guardFold k
  | 0 <= k && k <= 24 = singleFold k
  | otherwise = error "Nand2Model.armModel: arm out of range"

-- | Retained default probe (must equal the 'Nand2Entry' fallthrough).
defaultProbe :: Integer
defaultProbe = 987654321

-- | Highest real arm (the launcher runs @[0 .. maxArm + 1]@).
maxArm :: Int
maxArm = 24
