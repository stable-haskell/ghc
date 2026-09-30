-- SPDX-License-Identifier: Apache-2.0
-- | Native twin of CatchHandlerOnce.entry: inner handler bumps and
-- rethrows, outer handler returns the count. Fingerprint 1.
module Main (main) where

import Control.Exception (ErrorCall (..), SomeException, catch, throwIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Prelude

main :: IO ()
main = do
  m <- newIORef (0 :: Int)
  r <- catch
    (catch
      (throwIO (ErrorCall "boom") >> pure (0 :: Int))
      (\(_ :: SomeException) -> modifyIORef' m (+ 1) >> throwIO (ErrorCall "inner")))
    (\(_ :: SomeException) -> readIORef m)
  print r
