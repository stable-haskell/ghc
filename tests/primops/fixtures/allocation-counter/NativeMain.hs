-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native/JVM driver for the allocation-counter setter shapes: prints one
-- row per case as @\"self value projection\"@ or @\"other value
-- projection\"@ for LATER leased native/JVM qualification. Deterministic
-- stdout; no counter values are printed (observation awaits the
-- integrator-owned getter primops).
--
-- Contract rows (both runtimes must print exactly these value
-- projections once executed under lease):
--
-- > self 1000 1000
-- > self -7 -7
-- > other 2000 2000
-- > other -1 -1
--
-- The projections are @int64ToInt#@ of the installed value (identity on the
-- 64-bit machine model). The installed counter values themselves are
-- UNOBSERVED until the getter wiring lands; no counter equality is claimed
-- here. Native execution is Root-owned (heavy lease); this slice performs no
-- GHC capture beyond @-fno-code@ typecheck.
module Main where

import Entry (entryOther, entrySelf)
import GHC.Exts (Int (I#))
import GHC.Int (Int64 (I64#))
import GHC.Types (IO (..))

{-# NOINLINE runSelf #-}
runSelf :: Int64 -> IO Int
runSelf (I64# v) = IO $ \s0 -> case entrySelf v s0 of
  (# s1, result #) -> (# s1, I# result #)

{-# NOINLINE runOther #-}
runOther :: Int64 -> IO Int
runOther (I64# v) = IO $ \s0 -> case entryOther v s0 of
  (# s1, result #) -> (# s1, I# result #)

main :: IO ()
main = do
  observe "self" runSelf 1000
  observe "self" runSelf (-7)
  observe "other" runOther 2000
  observe "other" runOther (-1)
  where
    observe tag run v@(I64# _) = do
      I# p <- run v
      putStrLn (tag ++ " " ++ show v ++ " " ++ show (I# p))
