{-# LANGUAGE ExtendedLiterals, MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker per admitted op (plus/sub/times) by source
-- construction, with 12 concrete inputs and one printed observation per
-- input. No expected outputs are stored.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [word8] formal/direct plusWord8#
-- shape with exactly one formal var and one number/word8 literal operand,
-- establish exactly ONE eligible candidate, and inspect the actual plan
-- receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
--
-- Producer note: the literal operand below uses the pinned ExtendedLiterals
-- Word8# spelling (1#Word8), attested in-tree by the oracle corpus
-- oracle/0005/corpus/P03UnsignedSweep/P03UnsignedSweep.hs (0#Word8) and the
-- pinned .hi literal evidence (1#Word8). Whether the pinned frontend keeps
-- it as a canonical number/word8 literal operand (the shape the unary
-- literal lane admits) is a capture decision; any worker whose captured
-- body is not a direct formal-plus/sub/times-literal op is abandoned by
-- that lane, never reshaped to fit it.
module Main where

import GHC.Exts (Word8#, plusWord8#, subWord8#, timesWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawPlusWord8Lit #-}
rawPlusWord8Lit :: Word8# -> Word8#
rawPlusWord8Lit x = plusWord8# x 1#Word8

{-# NOINLINE rawSubWord8Lit #-}
rawSubWord8Lit :: Word8# -> Word8#
rawSubWord8Lit x = subWord8# x 1#Word8

{-# NOINLINE rawTimesWord8Lit #-}
rawTimesWord8Lit :: Word8# -> Word8#
rawTimesWord8Lit x = timesWord8# x 3#Word8

plus :: Word8 -> Word8
plus (W8# x) = W8# (rawPlusWord8Lit x)

inputs :: [Word8]
inputs =
  [0, 1, 2, 3, 7, 63, 127, 128, 129, 200, 254, 255]

main :: IO ()
main = mapM_ (print . plus) inputs
