-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module JstgOnlyLFShapesLib
  ( shapeThunk, shapeConstructor, shapeString, shapeRecA, shapeRecB
  , voidOnly, voidAndInt
  ) where

import Data.Word (Word8)
import GHC.Exts
import GHC.Ptr (Ptr (..))

-- Keep the top-level thunk distinct from a statically allocated constructor.
{-# NOINLINE makeInt #-}
makeInt :: Int# -> Int
makeInt n = I# (n +# 1#)

{-# NOINLINE shapeThunk #-}
shapeThunk :: Int
shapeThunk = makeInt 40#

{-# NOINLINE shapeConstructor #-}
shapeConstructor :: Maybe Int
shapeConstructor = Just 43

shapeString :: Ptr Word8
shapeString = Ptr "lf-shape"#

{-# NOINLINE shapeRecA #-}
shapeRecA :: Int# -> Int#
shapeRecA n =
  if isTrue# (n ==# 0#) then n else shapeRecB (n -# 1#)

{-# NOINLINE shapeRecB #-}
shapeRecB :: Int# -> Int#
shapeRecB n =
  if isTrue# (n ==# 0#) then n else shapeRecA (n -# 1#)

{-# NOINLINE voidOnly #-}
voidOnly :: State# RealWorld -> Int#
voidOnly _ = 5#

{-# NOINLINE voidAndInt #-}
voidAndInt :: State# RealWorld -> Int# -> Int#
voidAndInt _ n = n
