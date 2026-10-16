-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO(..))
import GHC.Magic (dataToTag#)
import GHC.Prim (whereFrom#)
import Prelude
import System.Environment (getArgs)
import UnpackClosureSlice (P(..), S1(..), S2(..), mkP, mkS1, mkS2)

-- unpackClosure# native corpus driver (typecheck-only in this slice; the
-- integrator runs the differential at wiring behind the single heavy
-- lease — this file is authored here, never executed by this slice).
--
-- Each line prints STABLE fields only, so the native oracle and the JVM
-- leg can agree byte for byte: byte length, pointer count, payload words
-- as unsigned decimals, and the constructor tag. The closure header word
-- and the info Addr# are run-varying native pointers and are NEVER
-- printed (the JVM header is a stable per-image ordinal instead —
-- explicit target-defined behavior, pinned by UnpackClosureCheck, never
-- byte-compared).
--
-- The whereFrom leg fills an explicit 72-byte pinned buffer (InfoProvEnt:
-- info ptr @0, table_name @8, closure_desc u32 @16, then six more string
-- pointers; rts/include/rts/IPE.h) and prints the success flag plus the
-- u32 closure_desc assembled from bytes 16..19 (expect 7/CONSTR_NOCAF
-- for P once IPE is present; validated at execution time, not asserted
-- here).

-- One 8-byte payload word as an unsigned decimal (9.14 index primops
-- return narrow words, converted explicitly).
w64 :: ByteArray# -> Int# -> Word
w64 ba i = W# (word64ToWord# (indexWord64Array# ba i))

inspectP :: String -> P -> IO ()
inspectP name p = case unpackClosure# p of
  (# _, dat, ptrs #) -> print ( name
           , I# (sizeofByteArray# dat)
           , I# (sizeofArray# ptrs)
           , w64 dat 1#, w64 dat 2#, w64 dat 3#
           , I# (dataToTag# p)
           )

inspectS1 :: String -> S1 -> IO ()
inspectS1 name s = case unpackClosure# s of
  (# _, dat, ptrs #) -> print ( name
           , I# (sizeofByteArray# dat)
           , I# (sizeofArray# ptrs)
           , w64 dat 1#
           , I# (dataToTag# s)
           )

inspectS2 :: String -> S2 -> IO ()
inspectS2 name s = case unpackClosure# s of
  (# _, dat, ptrs #) -> print ( name
           , I# (sizeofByteArray# dat)
           , I# (sizeofArray# ptrs)
           , w64 dat 1#, w64 dat 2#
           , I# (dataToTag# s)
           )

-- Raw whereFrom# over a caller-owned 72-byte pinned buffer. Reads the
-- u32 closure_desc back through the frozen ByteArray# alias (pinned, so
-- the Addr# write lands in these same bytes).
whereFromDesc :: a -> IO (Int, Word)
whereFromDesc x = IO $ \s0 ->
  case newPinnedByteArray# 72# s0 of
    (# s1, mba #) ->
      case unsafeFreezeByteArray# mba s1 of
        (# s2, ba #) ->
          case whereFrom# x (byteArrayContents# ba) s2 of
            (# s3, ok #) -> (# s3, (I# ok, desc ba) #)
  where
    byteAt :: ByteArray# -> Int# -> Word#
    byteAt ba i = word8ToWord# (indexWord8Array# ba i)
    desc :: ByteArray# -> Word
    desc ba =
      let b0 = byteAt ba 16#
          b1 = uncheckedShiftL# (byteAt ba 17#) 8#
          b2 = uncheckedShiftL# (byteAt ba 18#) 16#
          b3 = uncheckedShiftL# (byteAt ba 19#) 24#
      in W# (b0 `or#` (b1 `or#` (b2 `or#` b3)))

main :: IO ()
main = do
  args <- getArgs
  let rd :: Read a => Int -> a -> a
      rd n d = case drop n args of (a : _) -> read a; [] -> d
      p = mkP (rd 0 (-1234567890123456789 :: Int))
              (rd 1 (maxBound :: Word))
              (rd 2 (0 / 0 :: Double))
      s1 = mkS1 (rd 3 (42 :: Int))
      s2 = mkS2 (rd 4 (7 :: Word)) (rd 5 (1.5 :: Double))
  inspectP "P" p
  inspectS1 "S1" s1
  inspectS2 "S2" s2
  (okP, descP) <- whereFromDesc p
  print ("wherefrom" :: String, "P" :: String, okP, descP)
  (okS1, descS1) <- whereFromDesc s1
  print ("wherefrom" :: String, "S1" :: String, okS1, descS1)
  (okS2, descS2) <- whereFromDesc s2
  print ("wherefrom" :: String, "S2" :: String, okS2, descS2)
