-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Complete worker-library source for the eight scalar FMA primops.
-- Each exported binding is a closed direct three-formal primop call.
module NativeFma
  ( fmaFloat
  , fmsubFloat
  , fnmaddFloat
  , fnmsubFloat
  , fmaDouble
  , fmsubDouble
  , fnmaddDouble
  , fnmsubDouble
  ) where

import GHC.Exts

{-# NOINLINE fmaFloat #-}
fmaFloat :: Float# -> Float# -> Float# -> Float#
fmaFloat x# y# z# = fmaddFloat# x# y# z#

{-# NOINLINE fmsubFloat #-}
fmsubFloat :: Float# -> Float# -> Float# -> Float#
fmsubFloat x# y# z# = fmsubFloat# x# y# z#

{-# NOINLINE fnmaddFloat #-}
fnmaddFloat :: Float# -> Float# -> Float# -> Float#
fnmaddFloat x# y# z# = fnmaddFloat# x# y# z#

{-# NOINLINE fnmsubFloat #-}
fnmsubFloat :: Float# -> Float# -> Float# -> Float#
fnmsubFloat x# y# z# = fnmsubFloat# x# y# z#

{-# NOINLINE fmaDouble #-}
fmaDouble :: Double# -> Double# -> Double# -> Double#
fmaDouble x# y# z# = fmaddDouble# x# y# z#

{-# NOINLINE fmsubDouble #-}
fmsubDouble :: Double# -> Double# -> Double# -> Double#
fmsubDouble x# y# z# = fmsubDouble# x# y# z#

{-# NOINLINE fnmaddDouble #-}
fnmaddDouble :: Double# -> Double# -> Double# -> Double#
fnmaddDouble x# y# z# = fnmaddDouble# x# y# z#

{-# NOINLINE fnmsubDouble #-}
fnmsubDouble :: Double# -> Double# -> Double# -> Double#
fnmsubDouble x# y# z# = fnmsubDouble# x# y# z#
