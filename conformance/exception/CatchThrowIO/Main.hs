-- SPDX-License-Identifier: Apache-2.0
-- | Handler taken on throwIO.
module Main (main) where

import Control.Exception (ErrorCall (..), SomeException, catch, throwIO)
import Prelude

main :: IO ()
main = do
  r <- catch
    (throwIO (ErrorCall "w1.10-throwIO") >> pure (0 :: Int))
    (\(_ :: SomeException) -> pure (1 :: Int))
  print r
