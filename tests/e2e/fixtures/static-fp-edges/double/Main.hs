-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Double (D#))
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

{-# NOINLINE negativeZero #-}
negativeZero :: Double
negativeZero = castWord64ToDouble 0x8000000000000000

{-# NOINLINE minSubnormal #-}
minSubnormal :: Double
minSubnormal = D# 4.9406564584124654e-324##

{-# NOINLINE minNormal #-}
minNormal :: Double
minNormal = D# 2.2250738585072014e-308##

{-# NOINLINE maxFinite #-}
maxFinite :: Double
maxFinite = D# 1.7976931348623157e308##

main :: IO ()
main = mapM_ (print . castDoubleToWord64)
  [negativeZero, minSubnormal, minNormal, maxFinite]
