-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#), (+#), (==#))
import VecArithProbe128Model (probeRef)

-- Goal 0028 W1PROBE native truth capture (coordinator heavy leg).
-- Iterates the probe grid 0..47 (n = op * 16 + seed) and prints one
-- "<n> <dec>" line per index, <dec> the SIGNED decimal rendering of
-- the reference fold. The febuild vector leg prints the identical
-- format; the differential compares byte-exact. Integer-only probe:
-- no NaN token exists on either leg.
main :: IO ()
main = loop 0#
  where
    loop n = case n ==# 48# of
      1# -> return ()
      _ -> do
        putStrLn (show (I# n) ++ " " ++ show (I# (probeRef n)))
        loop (n +# 1#)
