-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for the call-of-thunk void fixture. Compiled only by the
-- oracle: the program is well-typed with a definite value (43 + n), which
-- the JVM backend must reproduce.
module Main (main) where

import CotVoidEntry (entry)
import GHC.Exts (Int (I#))
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
