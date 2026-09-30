-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
-- | HELLO-NULLADDR fixture source: nullAddr# through the one allowlisted
-- capi write (module Main is required: the H1 label names Main.write).
-- Natively write(1, NULL, 0) succeeds; on the JVM FdWrite refuses the
-- non-STATIC address (documented divergence, PLUSADDR precedent), so the
-- exec test asserts status 4 plus the exact REFUSED diagnostic.
-- Regenerate the committed JSTG with:
--   ghc-jvm-frontend --jstg-out <dir> -O<0|1> -no-link Main.hs
-- then store the document compact (the Java reader rejects whitespace).
module Main where

import GHC.Exts (Addr#, Int#, Word#, nullAddr#)
import GHC.Internal.Types (IO (..), Int)

foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

main :: IO ()
main = IO (\s0 ->
  case c_write 1# nullAddr# 0## of
    IO f -> case f s0 of
      (# s1, _ #) -> (# s1, () #))
