-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import NativeMathEntry (entry)

unaryNames :: [String]
unaryNames =
  [ "expDouble#", "expm1Double#", "logDouble#", "log1pDouble#"
  , "sinDouble#", "cosDouble#", "tanDouble#", "asinDouble#"
  , "acosDouble#", "atanDouble#", "sinhDouble#", "coshDouble#"
  , "tanhDouble#", "asinhDouble#", "acoshDouble#", "atanhDouble#"
  , "expFloat#", "expm1Float#", "logFloat#", "log1pFloat#"
  , "sinFloat#", "cosFloat#", "tanFloat#", "asinFloat#"
  , "acosFloat#", "atanFloat#", "sinhFloat#", "coshFloat#"
  , "tanhFloat#", "asinhFloat#", "acoshFloat#", "atanhFloat#"
  ]

corpus :: [(String, Int)]
corpus = concat [[(name, edge) | edge <- [0 .. 10]] | name <- unaryNames]
      ++ [("**##", edge) | edge <- [0 .. 6]]
      ++ [("powerFloat#", edge) | edge <- [0 .. 6]]

main :: IO ()
main = mapM_ observe (zip [0 ..] corpus)
  where
    observe (index, (name, edge)) = case index of
      I# index# -> case entry index# of
        result# -> putStrLn (show index ++ " " ++ name ++ " " ++ show edge
                              ++ " " ++ show (I# result#))
