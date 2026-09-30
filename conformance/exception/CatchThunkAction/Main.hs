-- SPDX-License-Identifier: Apache-2.0
-- | Native twin of CatchThunkAction.entry: cell-parked lazily selected
-- action under catch (cth/thb shape, VD-4c). Arg 7 selects a2: 202.
module Main (main) where

import Control.Exception (SomeException, catch)
import Data.IORef (newIORef, readIORef)
import System.Environment (getArgs)
import Prelude

main :: IO ()
main = do
  [a] <- getArgs
  let b = (read a :: Int) > 100
  cell <- newIORef (if b then pure (101 :: Int) else pure (202 :: Int))
  act <- readIORef cell
  w <- catch act (\(_ :: SomeException) -> pure (-1 :: Int))
  print w
