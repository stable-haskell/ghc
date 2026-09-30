-- SPDX-License-Identifier: Apache-2.0
-- | Native twin of StmPapAction.entry. Fingerprint 17.
module Main (main) where
import Control.Concurrent.STM
import Prelude
main :: IO ()
main = do
  t <- newTVarIO (10 :: Int)
  print =<< atomically (fmap (+ 7) (readTVar t))
