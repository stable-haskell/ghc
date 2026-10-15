-- SPDX-License-Identifier: Apache-2.0
-- | Native scalar-model driver (sources only, never GHC-built here).
--
-- Prints one TSV row per lane per base pair: kind, width, signed, lanes,
-- base index, lane, x, y, expected quot, expected rem. The coordinator feeds
-- the (kind, base, lane, x, y) columns into input arrays for both the JVM
-- vector operators ('VecIntDivVector') and this model, then compares raw
-- JVM lanes against the (q, r) columns plus the modular identity. Uses only
-- 'base'; no vector primops, so it runs on any native target.
module Main (main) where

import Data.List (intercalate)
import VecIntDivScalarModel

main :: IO ()
main = do
  putStrLn "kind\twidth\tsigned\tlanes\tbase\tlane\tx\ty\tq\tr"
  mapM_ emitBase (zip [0 :: Int ..] basePairs)
  where
    emitBase (bi, (a, b)) = mapM_ (emitKind bi a b) kinds
    emitKind bi a b k =
      let (xs, ys) = inputRows k a b
          (qs, rs) = expectQuotRem k xs ys
      in if checkIdentity k xs ys qs rs
           then mapM_ (emitLane bi k xs ys qs rs) [0 .. kLanes k - 1]
           else error ("identity failed: " ++ kName k ++ " base " ++ show bi)
    emitLane bi k xs ys qs rs i =
      putStrLn (intercalate "\t" [ kName k
                        , show (kWidth k)
                        , show (kSigned k)
                        , show (kLanes k)
                        , show bi
                        , show i
                        , show (xs !! i)
                        , show (ys !! i)
                        , show (qs !! i)
                        , show (rs !! i)
                        ])
