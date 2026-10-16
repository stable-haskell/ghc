-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native/JVM driver for the 0028-wherefrom fixture: one @proj@ row per
-- selector (value projection), one @flag@ row per selector (raw
-- @whereFrom#@ hit flag), then one @info@ row per selector (full
-- 'GHC.InfoProv.WhereFrom' observation).
module Main where

import GHC.Exts (Int (I#))
import WhereFromEntry (entry, flagEntry, infoEntry)

main :: IO ()
main = do
  print (I# (entry 0#))
  print (I# (entry 41#))
  print =<< flagEntry 0#
  print =<< flagEntry 41#
  putStrLn =<< infoEntry 0#
  putStrLn =<< infoEntry 41#
