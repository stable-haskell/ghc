{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 1 family 5: higher-order partial applications (Section 9).
-- f a b x = (x + a) * 33 + b. Opaque variant: PAPs are built from runtime
-- values inside the kernel and applied through a separately compiled
-- NOINLINE boundary, then strictly folded. Fusion variant: direct
-- map/foldl' without the boundary; its timing is reported separately and
-- never mixed with the opaque one.
module Main (main) where

import qualified Data.List as List
import BenchmarkHarness (Params (..), parseParam, runBenchmark)

f :: Int -> Int -> Int -> Int
f a b x = (x + a) * 33 + b

{-# NOINLINE applyPAP #-}
applyPAP :: (Int -> Int) -> Int -> Int
applyPAP g x = g x

paramItems :: Params -> Int
paramItems p = parseParam p "items" 50_000

paramVariant :: Params -> String
paramVariant p = maybe "opaque-pap" id (lookup "variant" (pExtra p))

-- Fresh closures per invocation; the application stays behind the boundary.
opaqueKernel :: Int -> Int -> Int
opaqueKernel items seed =
  List.foldl' (\acc i -> acc + applyPAP (mkPAP i) (seed + i)) 0 [0 .. items - 1]
  where
    mkPAP i =
      let a = seed + 7919 * i
          b = seed * 31 + 104_729 * i
       in f a b

fusionKernel :: Int -> Int -> Int
fusionKernel items seed =
  List.foldl'
    (\acc i -> acc + f (seed + 7919 * i) (seed * 31 + 104_729 * i) (seed + i))
    0
    [0 .. items - 1]

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let items = paramItems params
      variant = paramVariant params
  pure $ \seed ->
    pure $! case variant of
      "fusion" -> fusionKernel items seed
      _ -> opaqueKernel items seed

main :: IO ()
main = runBenchmark "higher-order-pap" prepare
