-- SPDX-License-Identifier: Apache-2.0
-- IntBitCounts: popCount/countLeadingZeros/countTrailingZeros on 0/-1/extrema.
--
-- Standalone: base only, `main :: IO ()`, deterministic stdout.
-- One row per value: `V=<int> CLZ=<n> CTZ=<n> POP=<n>`.
-- No execution performed; predictions below are UNVERIFIED.
--
-- Predicted stdout (UNVERIFIED, assumes 64-bit two's complement view):
--   INT_BITS=64
--   V=0 CLZ=64 CTZ=64 POP=0
--   V=-1 CLZ=0 CTZ=0 POP=64
--   V=1 CLZ=63 CTZ=0 POP=1
--   V=-9223372036854775808 CLZ=0 CTZ=63 POP=1
--   V=9223372036854775807 CLZ=1 CTZ=0 POP=63
--
-- Boundary notes:
-- * 0 and -1 are all-zero/all-one extremes; extrema are single-bit edges.
-- * 1 anchors the one-bit low case against maxBound (all-but-top-bit).
-- Open questions: signed-Int bit view (two's complement assumed); width; see README.md.

module Main (main) where

import Data.Bits (countLeadingZeros, countTrailingZeros, finiteBitSize, popCount)

row :: Int -> IO ()
row v =
  putStrLn
    ( "V=" ++ show v
        ++ " CLZ=" ++ show (countLeadingZeros v)
        ++ " CTZ=" ++ show (countTrailingZeros v)
        ++ " POP=" ++ show (popCount v)
    )

main :: IO ()
main = do
  putStrLn ("INT_BITS=" ++ show (finiteBitSize (0 :: Int)))
  mapM_ row [0, -1, 1, minBound, maxBound]
