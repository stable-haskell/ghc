-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Census p == nullPtr fingerprint (HELLO-NULLADDR, EQ-2): null/null self
-- equality plus literal-vs-null, for Ptr and FunPtr. Natively 101 at both
-- levels. Native-only (no jvm_entry): the JVM cannot execute it yet (no
-- eqAddr# Spec row; static nullPtr is refused), so the JVM side of the
-- literal is proven by the nulladdr admission/exec tests instead.
module Main (main) where

import GHC.Internal.Ptr (FunPtr (..), Ptr (..), nullFunPtr, nullPtr)
import Prelude

main :: IO ()
main = do
  let a = fromEnum (nullPtr == (nullPtr :: Ptr Int)) -- 1
      b = fromEnum (Ptr "lit"# == (nullPtr :: Ptr Int)) -- 0
      c = fromEnum (nullFunPtr == (nullFunPtr :: FunPtr Int)) -- 1
  -- a*100 + b*10 + c → 101; rejects dropped arms and inverted answers.
  print (a * 100 + b * 10 + c)
