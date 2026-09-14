{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- SPDX-License-Identifier: Apache-2.0
-- Fixture source: foreign calls (static, dynamic) and a label literal.

module F1Ffi
  ( cAbs
  , getpidPtr
  , callDyn
  ) where

import Foreign.Ptr (FunPtr)

foreign import ccall unsafe "abs" c_abs :: Int -> Int

foreign import ccall "&getpid" p_getpid :: FunPtr (IO Int)

foreign import ccall "dynamic" mkFun :: FunPtr (Int -> Int) -> Int -> Int

cAbs :: Int -> Int
cAbs = c_abs

getpidPtr :: FunPtr (IO Int)
getpidPtr = p_getpid

callDyn :: FunPtr (Int -> Int) -> Int -> Int
callDyn = mkFun
