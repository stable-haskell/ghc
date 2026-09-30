-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | HELLO-STABLENAME native driver for the pre/post-eval split pin. The
-- argument comes from argv (opaque to GHC), exactly as the JVM entry
-- receives it: a static literal would let native -O1 see through @n@
-- and keep pre/post distinct (11), hiding the strictness artifact the
-- case pins (0).
module Main (main) where
import GHC.Exts
import StabEval (entry)
import System.Environment (getArgs)
main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
