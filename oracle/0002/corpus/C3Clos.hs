-- SPDX-License-Identifier: Apache-2.0
-- Class 3: a function returning a lambda that captures >=2 free
-- variables, and a PAP-shaped partial application that is used.
--
-- keep is NOINLINE so the inner lambda is a heap argument, not eta-joined
-- onto capture. apply2 takes an unknown function so f a b stays an
-- unsaturated STG application (a known-function PAP is eta-wrapped to a
-- saturated call by CorePrep; that wrapper is NOT a PAP).

module C3Clos
  ( capture
  , usePap
  ) where

{-# NOINLINE keep #-}
keep :: a -> a
keep x = x

-- Returned lambda with free vars x and y (not eta-combined into capture).
capture :: Int -> Int -> (Int -> Int)
capture x y = keep (\z -> x + y + z)

{-# NOINLINE add3 #-}
add3 :: Int -> Int -> Int -> Int
add3 a b c = a + b + c

-- Unknown-function unsaturated application: STG `f [a b]` with arity 3.
{-# NOINLINE apply2 #-}
apply2 :: (Int -> Int -> Int -> Int) -> Int -> Int -> (Int -> Int)
apply2 f a b = f a b

usePap :: Int
usePap = apply2 add3 1 2 3
