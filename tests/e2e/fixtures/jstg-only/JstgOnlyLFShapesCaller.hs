-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module JstgOnlyLFShapesCaller (useShapes) where

import GHC.Exts
import GHC.Ptr (Ptr (..))
import JstgOnlyLFShapesLib

{-# NOINLINE useShapes #-}
useShapes :: Int# -> Int#
useShapes n =
  case shapeThunk of
    I# thunk# ->
      case shapeConstructor of
        Just (I# con#) ->
          thunk# +# con# +# shapeRecA n +# shapeRecB n
            +# voidOnly realWorld# +# voidAndInt realWorld# n
            +# case shapeString of
              Ptr address# -> ord# (indexCharOffAddr# address# 1#)
        Nothing -> n
