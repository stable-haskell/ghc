-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- The intermediate address is never dereferenced. Word-width address
-- addition restores the final read to the start of the same static literal.
-- Over a high-byte payload the SIGNED (Int8) and UNSIGNED (Word8) views of
-- the restored first byte differ, so both readers observe the restoration.
--
-- PREDICTED stdout (UNRECORDED, not a recorded result):
--   (-128,128)
-- Same restored first byte 0x80 viewed signed (Int8) and unsigned (Word8).
-- This prediction is explicitly UNRECORDED pending Root/normalguard native
-- O0/O1 recording; it must never be cited as a recorded oracle result.
module Main (main) where
import GHC.Exts

{-# NOINLINE int8Read #-}
int8Read :: Addr# -> Int# -> Int
int8Read address offset =
  I# (int8ToInt# (indexInt8OffAddr# (plusAddr# address offset) offset))

{-# NOINLINE word8Read #-}
word8Read :: Addr# -> Int# -> Int
word8Read address offset =
  I# (word2Int# (word8ToWord# (indexWord8OffAddr# (plusAddr# address offset) offset)))

main :: IO ()
main = case (minBound :: Int) of
  I# offset -> print (int8Read "\x80\xff"# offset, word8Read "\x80\xff"# offset)
