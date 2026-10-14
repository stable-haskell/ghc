-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import EtcTraceEntry (entry)

-- Scalar rows only: native eventlog records have a different format from
-- the JVM TraceSink contract and are not compared by this fixture.
main :: IO ()
main = mapM_ observe [0 .. 5]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
