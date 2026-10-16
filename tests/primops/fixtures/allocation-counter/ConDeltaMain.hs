-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Narrow constructor-allocation delta observations for the alloc-charge
-- slice: bracket a retained run of saturated 4-field 'Box' allocations
-- with current-thread counter reads.
--
-- Rows (every printed number observed, none projected):
--
-- > con <installed> <n> <c0> <c1> <delta> <checksum>
--
-- where @delta = c0 - c1@ (boxed 'Int64' subtraction on observed values).
-- The install (@installed@) and both reads use the pinned foreign-prim
-- getter/setter pair through 'Entry' (@setThreadAllocationCounter#@,
-- @stg_getThreadAllocationCounterzh@); the boxes are built with strict
-- fields, forced at build, and checksummed after @c1@ so the whole graph
-- stays alive across the second read. Allocation LIMITS stay refused
-- scope and are not exercised.
--
-- NO expected values are recorded: native outputs are UNCOOKED and
-- captured only under the integrator-owned lease. No native-vs-JVM
-- equality is claimed here (native accounting is accurate only to about
-- 4Kbytes per pinned @GHC.Internal.Conc.Sync@, and the IO-bind path
-- between the reads allocates natively). Constructor charging on the JVM
-- side is the integrator-owned @Codegen.allocate@ hunk (this driver runs
-- with or without it). Thunk\/FUN\/PAP headers, array\/card formulas, and
-- compact debit stay HELD and are not observed here.
module Main where

import Control.Exception (evaluate)
import Entry (entryReadCurrent, entrySetCurrent)
import GHC.Int (Int64 (I64#))
import GHC.Types (IO (..))

{-# NOINLINE setCurrent #-}
setCurrent :: Int64 -> IO ()
setCurrent (I64# v) = IO $ \s0 -> case entrySetCurrent v s0 of
  s1 -> (# s1, () #)

{-# NOINLINE readCurrent #-}
readCurrent :: IO Int64
readCurrent = IO $ \s0 -> case entryReadCurrent s0 of
  (# s1, c #) -> (# s1, I64# c #)

-- | Saturated 4-word-payload constructor under observation.
data Box = Box !Int !Int !Int !Int

{-# NOINLINE checksum #-}
checksum :: [Box] -> Int
checksum = go 0
  where
    go :: Int -> [Box] -> Int
    go acc [] = acc
    go acc (Box a b c d : rest) =
      let acc' = acc + a + b + c + d
      in acc' `seq` go acc' rest

{-# NOINLINE retainBoxes #-}
retainBoxes :: Int -> IO [Box]
retainBoxes n = go n []
  where
    go :: Int -> [Box] -> IO [Box]
    go k acc
      | k <= 0 = pure acc
      | otherwise = do
          b <- evaluate (Box k (k + 1) (k + 2) (k + 3))
          go (k - 1) (b : acc)

{-# NOINLINE observeCon #-}
observeCon :: Int64 -> Int -> IO ()
observeCon installed n = do
  setCurrent installed
  c0 <- readCurrent
  xs <- retainBoxes n
  c1 <- readCurrent
  cs <- evaluate (checksum xs)
  putStrLn ("con " ++ show installed ++ " " ++ show n
    ++ " " ++ show c0 ++ " " ++ show c1 ++ " " ++ show (c0 - c1)
    ++ " " ++ show cs)

main :: IO ()
main = do
  observeCon 0 1
  observeCon 0 100
  observeCon (minBound + 8) 100
