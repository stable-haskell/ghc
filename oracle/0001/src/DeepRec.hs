-- SPDX-License-Identifier: Apache-2.0
-- STACK-001 analog: native GHC may grow the C stack; the JVM spike must not.
-- Depth 200 is a native contrast only. It is not the overflow falsifier;
-- the spike must bounce within contract fuel / logical-stack thresholds.
module Main (main) where

deep :: Int -> Int
deep 0 = 0
deep n = 1 + deep (n - 1)

main :: IO ()
main = print ("STACK-001", deep 200)
