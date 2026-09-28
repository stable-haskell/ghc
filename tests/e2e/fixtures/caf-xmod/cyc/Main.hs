-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for cyc. Compiled only by the oracle; kept for the
-- X-cycle flip (native prints 13). The JVM build currently refuses.
module Main (main) where

import A (entry)
import GHC.Exts (Int (I#))
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
