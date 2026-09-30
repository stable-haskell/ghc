-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for the call-of-thunk void negative. Compiled only by the
-- oracle: the program is well-typed with a definite value (43 + n); only the
-- JVM backend refuses it (loudly), pending the ADR 0018 void step.
module Main (main) where

import CotVoidEntry (entry)
import GHC.Exts (Int (I#))
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
