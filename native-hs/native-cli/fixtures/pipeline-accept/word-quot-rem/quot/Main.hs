-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
-- E2E-owned generic-Word original source: direct worker capture and
-- native/JAR proof remain owed. The current 64-bit machine Word carries
-- full-64 unsigned semantics; quotWord# is the unsigned division primop.
-- Modeled on the frozen binary arithmetic fixture shape: one direct worker
-- applied over a static divisor-nonzero pair pool, plus a separate boxed
-- divide-by-zero Catch control. Every pool divisor is nonzero because raw
-- zero-divisor behavior is undefined and is NOT a compat claim. The quot
-- lane owns this fixture alone; the rem lane lives beside it.
module Main (main) where

import Control.Exception (ArithException (..), catch, evaluate)
import GHC.Exts (Word#, quotWord#)
import GHC.Word (Word (W#))

{-# NOINLINE rawQuot #-}
rawQuot :: Word# -> Word# -> Word#
rawQuot x y = quotWord# x y

{-# NOINLINE apply #-}
apply :: Word -> Word -> Word
apply (W# x) (W# y) = W# (rawQuot x y)

{-# NOINLINE boxedDivZero #-}
boxedDivZero :: Word -> Word -> IO String
boxedDivZero num den = catch run handler
  where
    run = do value <- evaluate (num `div` den)
             return (show value)
    handler DivideByZero = return "caught"
    handler _ = return "unexpected"

pairs :: [(Word, Word)]
pairs =
  [ (0, 1)
  , (1, 1)
  , (0xffffffffffffffff, 1)
  , (0xffffffffffffffff, 0xffffffffffffffff)
  , (0xffffffffffffffff, 2)
  , (0x8000000000000000, 2)
  , (2, 0x8000000000000000)
  , (0x8000000000000000, 0xffffffffffffffff)
  , (0xffffffffffffffff, 0x8000000000000000)
  , (0x7fffffffffffffff, 3)
  , (3, 0x7fffffffffffffff)
  , (0x8000000000000000, 3)
  , (0x8000000000000001, 3)
  , (7, 2)
  , (2, 7)
  , (100, 7)
  , (7, 100)
  , (0xffffffff, 0x10000)
  , (0x10000, 0xffffffff)
  , (12345678901234567890, 987654321)
  , (987654321, 12345678901234567890)
  , (1, 0xffffffffffffffff)
  , (0, 0xffffffffffffffff)
  , (0x8000000000000000, 0x8000000000000000)
  , (0x5555555555555555, 0xaaaaaaaaaaaaaaaa)
  , (0xaaaaaaaaaaaaaaaa, 0x5555555555555555)
  ]

main :: IO ()
main = do
  mapM_ (\(x, y) -> print (apply x y)) pairs
  marker <- boxedDivZero 1 0
  putStrLn ("divZero: " ++ marker)
