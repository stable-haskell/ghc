-- SPDX-License-Identifier: Apache-2.0
-- | Native driver for the hand scalar model: prints the same arm rows as
-- 'Nand2NativeMain' from 'Nand2Model', so the coordinator differential
-- model-vs-native-slice validates the model against GHC itself. Needs no
-- NAND support (pure Haskell).
--
-- STATUS: blocked-on-nand-adoption. Parked unexecuted with 'Nand2Model':
-- no GHC compilation or execution in the authoring lane.
module Main where

import Nand2Model

main :: IO ()
main = mapM_ observe [0 .. 25]
  where
    observe k = putStrLn (show k ++ " " ++ show (armModel k))
