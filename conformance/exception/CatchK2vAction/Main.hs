-- SPDX-License-Identifier: Apache-2.0
-- | Native twin of CatchK2vAction.entry. Fingerprint n+200.
module Main (main) where

import Control.Exception (SomeException, catch)
import System.Environment (getArgs)
import Prelude

main :: IO ()
main = do
  [a] <- getArgs
  w <- catch (pure (read a + 200 :: Int)) (\(_ :: SomeException) -> pure (-1 :: Int))
  print w
