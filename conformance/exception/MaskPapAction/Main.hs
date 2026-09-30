-- SPDX-License-Identifier: Apache-2.0
-- | Native twin of MaskPapAction.entry. Fingerprint n+100.
module Main (main) where

import Control.Exception (mask_)
import System.Environment (getArgs)
import Prelude

main :: IO ()
main = do
  [a] <- getArgs
  mask_ (print (read a + 100 :: Int))
