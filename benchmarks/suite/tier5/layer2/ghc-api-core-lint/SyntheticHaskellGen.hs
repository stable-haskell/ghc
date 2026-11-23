{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Deterministic synthetic Haskell module generator for the Tier 5
-- ghc-api-core-lint family. Pure base-only code: given a seed and a
-- module index it renders a complete, self-contained Haskell source
-- string exercising ADTs, folds, maps, arithmetic and (for index > 0)
-- a cross-module import of the previous synthetic module, so the GHC
-- API pipeline has a genuine multi-module Core workload.
module SyntheticHaskellGen
  ( moduleNameFor
  , fileNameFor
  , genModule
  ) where

-- | Canonical module name for a synthetic module index.
moduleNameFor :: Int -> String
moduleNameFor i = "SynthMod" ++ show i

-- | Staged file name for a synthetic module index.
fileNameFor :: Int -> FilePath
fileNameFor i = moduleNameFor i ++ ".hs"

-- | Render the full source of synthetic module @i@ for @seed@.
-- Total: any index is accepted; negative indices are clamped to zero.
genModule :: Int -> Int -> String
genModule seed rawI =
  unlines
    ( [ "module " ++ modName ++ " where"
      , ""
      ]
        ++ importLines
        ++ [ "data Tree" ++ suf ++ " = Leaf" ++ suf ++ " Int | Node" ++ suf ++ " (Tree" ++ suf ++ ") (Tree" ++ suf ++ ")"
           , ""
           , "poly" ++ suf ++ " :: Int -> Int"
           , "poly" ++ suf ++ " x = x * x * " ++ show k1 ++ " + x * " ++ show k2 ++ " + " ++ show k3
           , ""
           , "foldIt" ++ suf ++ " :: [Int] -> Int"
           , "foldIt" ++ suf ++ " xs = foldl (\\a b -> a + b * " ++ show k1 ++ ") " ++ show k3 ++ " xs"
           , ""
           , "mapIt" ++ suf ++ " :: [Int] -> [Int]"
           , "mapIt" ++ suf ++ " xs = map (\\v -> poly" ++ suf ++ " v + " ++ show k2 ++ ") xs"
           , ""
           , "evalTree" ++ suf ++ " :: Tree" ++ suf ++ " -> Int"
           , "evalTree" ++ suf ++ " (Leaf" ++ suf ++ " n) = poly" ++ suf ++ " n"
           , "evalTree" ++ suf ++ " (Node" ++ suf ++ " l r) = evalTree" ++ suf ++ " l + evalTree" ++ suf ++ " r + " ++ show k1
           , ""
           , "buildTree" ++ suf ++ " :: Int -> Int -> Tree" ++ suf
           , "buildTree" ++ suf ++ " 0 n = Leaf" ++ suf ++ " (n + " ++ show k3 ++ ")"
           , "buildTree" ++ suf ++ " d n = Node" ++ suf ++ " (buildTree" ++ suf ++ " (d - 1) (n + " ++ show k1 ++ ")) (buildTree" ++ suf ++ " (d - 1) (n + " ++ show k2 ++ "))"
           , ""
           , "chain" ++ suf ++ " :: Int -> Int"
           , chainBody
           , ""
           ]
    )
  where
    i :: Int
    i = if rawI < 0 then 0 else rawI
    suf :: String
    suf = show i
    modName :: String
    modName = moduleNameFor i
    -- Small deterministic positive coefficients derived from seed/index.
    k1, k2, k3 :: Int
    k1 = 1 + ((seed + i * 3 + 7) `mod` 9)
    k2 = 1 + ((seed * 31 + i * 17 + 13) `mod` 9)
    k3 = (seed * 101 + i * 57 + 29) `mod` 100
    importLines :: [String]
    importLines =
      if i == 0
        then []
        else
          [ "import " ++ moduleNameFor (i - 1) ++ " (chain" ++ show (i - 1) ++ ")"
          , ""
          ]
    chainBody :: String
    chainBody =
      if i == 0
        then
          "chain"
            ++ suf
            ++ " x = foldIt"
            ++ suf
            ++ " (mapIt"
            ++ suf
            ++ " [x, x + "
            ++ show k1
            ++ ", x + "
            ++ show k2
            ++ "])"
        else
          "chain"
            ++ suf
            ++ " x = chain"
            ++ show (i - 1)
            ++ " (foldIt"
            ++ suf
            ++ " (mapIt"
            ++ suf
            ++ " [x, evalTree"
            ++ suf
            ++ " (buildTree"
            ++ suf
            ++ " 3 x)]))"
