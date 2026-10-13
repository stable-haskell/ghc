-- SPDX-License-Identifier: Apache-2.0
-- | Pinned-native driver for 'LibdwDisabledSlice': invalidated collects
-- plus the never-entered sentinel. Deterministic stdout at -O0 and -O1:
--
-- > collectNothing=3
-- > sessionNothing=3
-- > actionEntries=0
-- > LIBDW-DISABLED-SLICE-OK
module Main where

import LibdwDisabledSlice (collectNothingCount, invalidateAround, neverEnteredCount)

main :: IO ()
main = do
  nulls <- invalidateAround (collectNothingCount 3)
  putStrLn ("collectNothing=" ++ show nulls)
  (sessNulls, entries) <- neverEnteredCount 3
  putStrLn ("sessionNothing=" ++ show sessNulls)
  putStrLn ("actionEntries=" ++ show entries)
  putStrLn "LIBDW-DISABLED-SLICE-OK"
