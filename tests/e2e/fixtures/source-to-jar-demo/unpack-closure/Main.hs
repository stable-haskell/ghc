-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts (Array#, ByteArray#, Double(D#), Double#,
                 Int(I#), Int#, Word(W#), Word#,
                 indexWord64Array#, sizeofArray#, sizeofByteArray#,
                 unpackClosure#, word64ToWord#)

-- Admitted carriers: pointer-free NONEMPTY full-word Int#/Word#/Double#
-- constructors only (the UnpackClosureOps first slice). P/S1/S2 mirror
-- the UnpackClosureCheck positive legs; pointer, Addr#, narrow, and
-- nullary shapes are NOT in this corpus -- the JVM slice refuses them
-- loudly by design while native succeeds, so they cannot appear in a
-- differential (see README).
data P = P Int# Word# Double#
data S1 = S1 Int#
data S2 = S2 Word# Double#

-- NOINLINE runtime producers: every application is genuinely heap-built
-- at runtime, never constant-folded. The caller still seqs each value
-- to WHNF before unpacking: unpackClosure# never evaluates its
-- argument (default topDmd strictness, no evalDmd), so without the seq
-- it would observe the thunk closure -- and fault on the JVM slice.
{-# NOINLINE mkP #-}
mkP :: Int -> Word -> Double -> P
mkP (I# i) (W# w) (D# d) = P i w d

{-# NOINLINE mkS1 #-}
mkS1 :: Int -> S1
mkS1 (I# i) = S1 i

{-# NOINLINE mkS2 #-}
mkS2 :: Word -> Double -> S2
mkS2 (W# w) (D# d) = S2 w d

-- One 8-byte payload word as an unsigned decimal. The 9.14 index primop
-- returns a narrow word, converted explicitly. Index 0 is the header
-- word -- run-varying natively, a stable per-image ordinal on the JVM --
-- and is never compared (see README).
w64 :: ByteArray# -> Int# -> Word
w64 ba i = W# (word64ToWord# (indexWord64Array# ba i))

main :: IO ()
main = do
  let p = mkP (-1234567890123456789) maxBound 1.5
      s1 = mkS1 42
      s2 = mkS2 7 (-2.5)
  p `seq` (s1 `seq` (s2 `seq` (case unpackClosure# p of
    (# _, pDat, pPtrs #) -> case unpackClosure# s1 of
      (# _, s1Dat, s1Ptrs #) -> case unpackClosure# s2 of
        (# _, s2Dat, s2Ptrs #) ->
          if not (I# (sizeofByteArray# pDat) == 32)
            then error "unpack:sizeof-P"
            else if not (I# (sizeofArray# pPtrs) == 0)
              then error "unpack:ptrs-P"
              else if not (w64 pDat 1# == 17212176183586094827)
                then error "unpack:word-P0"
                else if not (w64 pDat 2# == 18446744073709551615)
                  then error "unpack:word-P1"
                  else if not (w64 pDat 3# == 4609434218613702656)
                    then error "unpack:word-P2"
                    else if not (I# (sizeofByteArray# s1Dat) == 16)
                      then error "unpack:sizeof-S1"
                      else if not (I# (sizeofArray# s1Ptrs) == 0)
                        then error "unpack:ptrs-S1"
                        else if not (w64 s1Dat 1# == 42)
                          then error "unpack:word-S1"
                          else if not (I# (sizeofByteArray# s2Dat) == 24)
                            then error "unpack:sizeof-S2"
                            else if not (I# (sizeofArray# s2Ptrs) == 0)
                              then error "unpack:ptrs-S2"
                              else if not (w64 s2Dat 1# == 7)
                                then error "unpack:word-S2-0"
                                else if not (w64 s2Dat 2# == 13836183955189006336)
                                  then error "unpack:word-S2-1"
                                  else putStrLn "unpack:ok")))
