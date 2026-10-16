-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import Control.Exception (SomeException, evaluate, try)
import GHC.Exts (Int(I#), Int#((+#)))

-- Partial worker: nonempty input returns the unboxed pair, empty input
-- falls off the patterns and raises when entered.
{-# NOINLINE pair #-}
pair :: [Int] -> (# Int#, Int# #)
pair (I# n : _) = (# n, n +# 1# #)

-- Tail-bottom caller: `pair xs` is the tail call, but the caller returns
-- lifted Int while the worker declares (# Int#, Int# #).
{-# NOINLINE caller #-}
caller :: [Int] -> Int
caller xs = case pair xs of (# a, b #) -> I# a * 1000 + I# b

main :: IO ()
main = do
  if caller [41] /= 41042 then error "tailthrow:good" else pure ()
  r <- try (evaluate (caller [])) :: IO (Either SomeException Int)
  case r of
    Left _ -> putStrLn "tailthrow:ok"
    Right _ -> error "tailthrow:uncaught"
