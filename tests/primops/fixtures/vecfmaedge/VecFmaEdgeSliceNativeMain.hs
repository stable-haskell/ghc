-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native oracle launcher for the FMA edge-case corpus (sources only,
-- coordinator runs the GHC/native legs).
--
-- Post-qualification this main captures the native oracle corpus (arms
-- 0-191 plus the default-arm probe at 192) for JVM differential:
-- ghc --make -O1 -mfma -itests/primops/fixtures/vecfmaedge \
--   VecFmaEdgeSliceNativeMain.hs -o vecfmaedge-probe
-- Case indices are frozen by VecFmaEdgeSlice.caseCount = 192.
module Main where

import GHC.Exts (Int (I#))
import VecFmaEdgeSlice (entry)

main :: IO ()
main = mapM_ observe [0 .. 192]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
