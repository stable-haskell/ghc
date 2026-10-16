{-# LANGUAGE NoImplicitPrelude #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Packaged-jar argv fixture: echoes each argument on its own line.
-- Exact stdout contract: concat (map (++ "\n") args); no args => empty.
module Main (main) where

import Prelude (IO, (++))
import System.Environment (getArgs)
import System.IO (putStr)
import Data.Foldable (mapM_)

main :: IO ()
main = do
  args <- getArgs
  mapM_ (\a -> putStr (a ++ "\n")) args
