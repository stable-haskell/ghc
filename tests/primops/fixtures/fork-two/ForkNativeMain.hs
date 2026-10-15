-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import ForkEntry (entryLazyResult, entryOn, entryPlain)
import GHC.Exts (Int (I#))
import GHC.Types (IO (..))

{-# NOINLINE runPlain #-}
runPlain :: Int -> IO Int
runPlain (I# marker) = IO $ \s0 -> case entryPlain marker s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runOn #-}
runOn :: Int -> Int -> IO Int
runOn (I# cpu) (I# marker) = IO $ \s0 -> case entryOn cpu marker s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runLazyResult #-}
runLazyResult :: IO Int
runLazyResult = IO $ \s0 -> case entryLazyResult s0 of
  (# s1, result #) -> (# s1, I# result #)

main :: IO ()
main = do
  plain <- runPlain 1701
  onNeg <- runOn (-1) 2701
  onMin <- runOn (minBound :: Int) 3701
  onMax <- runOn (maxBound :: Int) 4701
  lazyResult <- runLazyResult
  mapM_ putStrLn
    [ "plain " ++ show plain
    , "on-negative " ++ show onNeg
    , "on-minimum " ++ show onMin
    , "on-maximum " ++ show onMax
    , "lazy-result " ++ show lazyResult
    ]
