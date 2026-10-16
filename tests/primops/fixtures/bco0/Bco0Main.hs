-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Native/JVM driver for the first BCO dialect fixture: builds the
-- two-op thunk (@PUSH_G 0; ENTER@ over one boxed @Int 42@) and forces it
-- through the TWO @NOINLINE@ consumers, printing one row per consumer.
--
-- Contract rows (both runtimes must print exactly):
--
-- > 0 42
-- > 1 42
--
-- Row 0 observes 'consume1' (unboxed projection), row 1 observes
-- 'consume2' (boxed). The update/indirection probes ('probeDoubleForce',
-- 'probePtrShare') are STAGED and unexecuted here: their execution is
-- queued behind the heavy lease (see @README.md@). No addresses printed.
module Main where

import Bco0Entry (consume1, consume2, mkThunk)
import GHC.Exts (Int (I#), Int#)
import GHC.IO (IO (IO))

build :: Int# -> IO Int
build n = IO $ \s0 -> case mkThunk n s0 of
  (# s1, t #) -> (# s1, t #)

main :: IO ()
main = do
  t <- build 42#
  putStrLn ("0 " ++ show (I# (consume1 t)))
  putStrLn ("1 " ++ show (consume2 t))
