-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
module Main where

import GHC.Exts (Addr#, Int#, Word#)
import GHC.Internal.Types (IO (..), Int)

-- H1: expression-level "Hello JVM!\n"# through one capi unsafe write.
-- This is not runMainIO and not putStrLn.
foreign import capi unsafe "unistd.h write" c_write
  :: Int# -> Addr# -> Word# -> IO Int

main :: IO ()
main = IO (\s0 ->
  case c_write 1# "Hello JVM!\n"# 11## of
    IO f -> case f s0 of
      (# s1, _ #) -> (# s1, () #))
