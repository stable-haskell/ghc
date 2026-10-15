-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#), (+#), (-#), (>#), int2Word#)
import GHC.Word (Word (W#))
import VecArithEdges (edgeEntry, isNanEdgeEntry, validEdge)

-- Goal 0024 SIMD-ARITH focused edge native truth capture (coordinator
-- heavy leg). Prints the 420 edge lines (n = sel*1000 + tier*100 + lane,
-- 0..9515, sel 0..9) then the 420 bounce lines (m = 10000 + n,
-- 10000..19515), one "<n> <dec|NaN>" line per valid triple.
-- opaqueStep is the identity, so the bounce scalar twin is
-- edgeEntry (m -# 10000#). The JVM edge driver prints the identical
-- format; the edge differential compares byte-exact (NaN
-- classification-only).
main :: IO ()
main = do
  loopE 0#
  loopB 10000#
  where
    loopE n = case n ># 9515# of
      1# -> return ()
      _ -> case validEdge n of
        1# -> do
          putStrLn (show (I# n) ++ " " ++ showResult n)
          loopE (n +# 1#)
        _ -> loopE (n +# 1#)
    loopB m = case m ># 19515# of
      1# -> return ()
      _ -> case validEdge (m -# 10000#) of
        1# -> do
          putStrLn (show (I# m) ++ " " ++ showResult (m -# 10000#))
          loopB (m +# 1#)
        _ -> loopB (m +# 1#)
    showResult n = case isNanEdgeEntry n of
      1# -> "NaN"
      _ -> show (W# (int2Word# (edgeEntry n)))
