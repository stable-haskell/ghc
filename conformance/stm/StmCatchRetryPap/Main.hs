-- SPDX-License-Identifier: Apache-2.0
-- | Native twin of StmCatchRetryPap.entry. Fingerprint 17.
module Main (main) where
import Control.Concurrent.STM
import Prelude
main :: IO ()
main = do
  t <- newTVarIO (10 :: Int)
  print =<< atomically (orElse retry (fmap (+ 7) (readTVar t)))
