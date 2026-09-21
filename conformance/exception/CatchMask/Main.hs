-- SPDX-License-Identifier: Apache-2.0
-- | mask_ / uninterruptibleMask_ printing getMaskingState (GHC Int encoding).
module Main (main) where

import Control.Exception (mask_, uninterruptibleMask_)
import GHC.IO (MaskingState (..), getMaskingState)
import Prelude

maskInt :: MaskingState -> Int
maskInt Unmasked = 0
maskInt MaskedUninterruptible = 1
maskInt MaskedInterruptible = 2

main :: IO ()
main = do
  a <- maskInt <$> getMaskingState
  b <- mask_ (maskInt <$> getMaskingState)
  c <- uninterruptibleMask_ (maskInt <$> getMaskingState)
  d <- maskInt <$> getMaskingState
  print (a * 1000 + b * 100 + c * 10 + d)
