-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#), (+#), (>#), int2Word#)
import GHC.Word (Word (W#))
import VecArithScalar (entry, isNanEntry, validEntry)

-- Goal 0024 SIMD-ARITH native truth capture (coordinator heavy leg).
-- Iterates the full (op, kind, lane) grid 0..402963 and prints one line
-- per valid triple: "<n> <dec|NaN>". <dec> is the unsigned decimal
-- rendering of the canonical 64-bit lane pattern; NaN float/double lanes
-- print as NaN (payload/sign hardware-defined, documented
-- target-defined). The JVM vector leg prints the identical format; the
-- scalar-model differential compares byte-exact.
main :: IO ()
main = loop 0#
  where
    loop n = case n ># 402963# of
      1# -> return ()
      _ -> case validEntry n of
        1# -> do
          putStrLn (show (I# n) ++ " " ++ showResult n)
          loop (n +# 1#)
        _ -> loop (n +# 1#)
    showResult n = case isNanEntry n of
      1# -> "NaN"
      _ -> show (W# (int2Word# (entry n)))
