-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Float (F#))
import GHC.Float (castFloatToWord32, castWord32ToFloat)

{-# NOINLINE negativeZero #-}
negativeZero :: Float
negativeZero = castWord32ToFloat 0x80000000

{-# NOINLINE minSubnormal #-}
minSubnormal :: Float
minSubnormal = F# 1.401298464324817e-45#

{-# NOINLINE minNormal #-}
minNormal :: Float
minNormal = F# 1.1754943508222875e-38#

{-# NOINLINE maxFinite #-}
maxFinite :: Float
maxFinite = F# 3.4028234663852886e38#

main :: IO ()
main = mapM_ (print . castFloatToWord32)
  [negativeZero, minSubnormal, minNormal, maxFinite]
