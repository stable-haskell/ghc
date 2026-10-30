-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#), (*#), (+#))
import MuseMemoryNarrowMixEntry (entry)

main :: IO ()
main = mapM_ observe [(selector, observation) | selector <- [0 .. 7], observation <- [0 .. 1]]
  where
    observe (selector@(I# s), observation@(I# o)) =
      putStrLn (show selector ++ " " ++ show observation ++ " "
          ++ show (I# (entry (s *# 2# +# o))))
