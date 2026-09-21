-- SPDX-License-Identifier: Apache-2.0
-- | Handler taken on pure error under evaluate (observing catch).
module Main (main) where

import Control.Exception (SomeException, catch, evaluate)
import Prelude

main :: IO ()
main = do
  r <- catch
    (evaluate (error "w1.10-evaluate-boom" :: Int) >> pure (0 :: Int))
    (\(_ :: SomeException) -> pure (1 :: Int))
  print r
