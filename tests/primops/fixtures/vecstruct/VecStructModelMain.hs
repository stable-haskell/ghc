-- SPDX-License-Identifier: Apache-2.0
-- | Native driver for the hand scalar model: prints the same observer
-- rows as 'VecStructNativeMain' from 'VecStructModel', so the
-- coordinator differential model-vs-native-slice validates the model
-- against GHC itself. Needs no SIMD support (pure Haskell).
module Main where

import VecStructModel

main :: IO ()
main = mapM_ observe [0 .. 7]
  where
    observe n = do
      putStrLn ("input " ++ show n)
      mapM_ (row n) allKinds
      putStrLn ("entry " ++ show (entryModel n))
    row n k =
      let v = if isFloat k then obsModelF k n else obsModel k n
      in putStrLn (kindName k ++ " " ++ show v)
