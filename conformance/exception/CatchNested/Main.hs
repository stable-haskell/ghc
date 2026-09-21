-- SPDX-License-Identifier: Apache-2.0
-- | Nested catch with rethrow: outer handler recovers.
module Main (main) where

import Control.Exception (SomeException, catch, throwIO, ErrorCall (..))
import Prelude

main :: IO ()
main = do
  r <- catch
    (catch
      (throwIO (ErrorCall "w1.10-nested") >> pure (0 :: Int))
      (\(e :: SomeException) -> throwIO e))
    (\(_ :: SomeException) -> pure (2 :: Int))
  print r
