-- SPDX-License-Identifier: Apache-2.0
-- | listThreads# corpus: single-fiber (main thread) enumeration.
--
-- SCALAR Haskell: 'GHC.Conc.listThreads' over the pinned oracle GHC.
-- No absolute count is observed: native snapshots include RTS system
-- threads (IO manager, timer, the finished primordial TSO) that have no
-- JVM counterpart, so only membership and per-thread uniqueness -- the
-- properties that must agree across targets -- are printed.
module Main (main) where

import Data.List (nub)
import GHC.Conc (listThreads, myThreadId)

main :: IO ()
main = do
  me <- myThreadId
  tids <- listThreads
  print (me `elem` tids)
  print (length tids == length (nub tids))
