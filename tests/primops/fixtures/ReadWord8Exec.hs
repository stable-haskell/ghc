-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | PRIMOP-FAM-READWORD8 fixture source: entry reads element 0 from the static
-- literal \"abcd\"# through readWord8OffAddr# (the Storable/peek call
-- shape: Addr# + Int# index + state token), then adds its Int#
-- argument. The NOINLINE peek keeps the primop call strict and visible
-- at -O0 and -O1 (the case scrutinises the Word8# result); the primop
-- carries a ReadWriteEffect so GHC cannot drop the call. Natively this
-- computes 97 + n (byte \'a\'); on the JVM the static profile refuses
-- loudly (target-defined). Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link ReadWord8Exec.hs
-- then store the document compact (the Java reader rejects whitespace).
module ReadWord8Exec (entry) where

import GHC.Exts

{-# NOINLINE peek0 #-}
peek0 :: State# RealWorld -> Int#
peek0 s = case readWord8OffAddr# "abcd"# 0# s of (# _, w #) -> word2Int# (word8ToWord# w)

entry :: Int# -> Int#
entry n = peek0 realWorld# +# n
