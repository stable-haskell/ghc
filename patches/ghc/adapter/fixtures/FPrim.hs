-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples, UnliftedFFITypes, GHCForeignImportPrim, ForeignFunctionInterface #-}
module FPrim where
import GHC.Exts
foreign import prim "stg_unpackClosurezh" unpackIt :: Any -> (# Addr#, ByteArray#, Array# b #)
foreign import ccall unsafe "strlen" c_strlen :: Addr# -> Int#
useIt :: Any -> Int
useIt x = case unpackIt x of (# _, _, _ #) -> I# 1#
lenIt :: Addr# -> Int
lenIt p = I# (c_strlen p)
