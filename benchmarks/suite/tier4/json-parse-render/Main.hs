{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 4 family 23: JSON parse/render macro workload (Section 9).
-- Parses a frozen valid JSTG-shaped JSON fixture with the repository
-- Jstg.Json parser, traverses the complete JVal, renders it with the
-- benchmark renderer, parses the result again, and checks structural
-- equality. The renderer preserves object order and duplicate keys, renders
-- numbers using retained numeric text, emits valid escapes, and never sorts
-- keys. Immutable bytes load once in prepare; fresh string construction,
-- parsing, traversal, and rendering happen inside the kernel. A designated
-- same-width seed-bearing value varies per iteration.
module Main (main) where

import Data.Char (ord)
import qualified Data.List as List
import BenchmarkHarness (Params (..), runBenchmark)
import Jstg.Json (JVal (..), parseJson)

forceJVal :: JVal -> ()
forceJVal JNull = ()
forceJVal (JBool _) = ()
forceJVal (JNum s) = length s `seq` ()
forceJVal (JStr s) = length s `seq` ()
forceJVal (JArr xs) = List.foldl' (\() v -> forceJVal v) () xs
forceJVal (JObj kvs) = List.foldl' (\() (k, v) -> length k `seq` forceJVal v) () kvs

countNodes :: JVal -> Int
countNodes JNull = 1
countNodes (JBool _) = 1
countNodes (JNum _) = 1
countNodes (JStr _) = 1
countNodes (JArr xs) = 1 + sum (map countNodes xs)
countNodes (JObj kvs) = 1 + sum (map (countNodes . snd) kvs)

escapeChar :: Char -> String
escapeChar '\"' = "\\\""
escapeChar '\\' = "\\\\"
escapeChar '\b' = "\\b"
escapeChar '\f' = "\\f"
escapeChar '\n' = "\\n"
escapeChar '\r' = "\\r"
escapeChar '\t' = "\\t"
escapeChar c
  | ord c < 0x20 =
      let h = "0123456789abcdef"
       in ['\\', 'u', '0', '0', h !! (ord c `div` 16), h !! (ord c `mod` 16)]
  | otherwise = [c]

renderString :: String -> String
renderString s = '"' : concatMap escapeChar s ++ "\""

-- Order- and duplicate-preserving renderer; numbers keep retained text.
renderJSON :: JVal -> String
renderJSON JNull = "null"
renderJSON (JBool True) = "true"
renderJSON (JBool False) = "false"
renderJSON (JNum t) = t
renderJSON (JStr s) = renderString s
renderJSON (JArr xs) = "[" ++ commas (map renderJSON xs) ++ "]"
  where
    commas [] = ""
    commas [x] = x
    commas (x : xt) = x ++ "," ++ commas xt
renderJSON (JObj kvs) =
  "{" ++ commas [renderString k ++ ":" ++ renderJSON v | (k, v) <- kvs] ++ "}"
  where
    commas [] = ""
    commas [x] = x
    commas (x : xt) = x ++ "," ++ commas xt

seedFieldWidth :: Int
seedFieldWidth = 10

-- Fixed-width seed substitution: "seed_field":"0000000000" keeps its width,
-- so every iteration parses the same byte length.
instantiate :: String -> Int -> String
instantiate template seed = replace template
  where
    needle = "\"seed_value\":\"" ++ replicate seedFieldWidth '0' ++ "\""
    replacement = "\"seed_value\":\"" ++ pad seed ++ "\""
    pad n =
      let d = show (n `mod` (10 ^ seedFieldWidth))
       in replicate (seedFieldWidth - length d) '0' ++ d
    replace [] = []
    replace s@(c : cs)
      | take (length needle) s == needle = replacement ++ replace (drop (length needle) s)
      | otherwise = c : replace cs

kernel :: String -> Int -> Int
kernel template seed =
  case parseJson fresh of
    Left e -> error ("json-parse-render: first parse failed: " ++ e)
    Right v1 ->
      forceJVal v1 `seq`
        let rendered = renderJSON v1
            bytes = List.foldl' (\a c -> a + ord c) 0 rendered
         in case parseJson rendered of
              Left e -> error ("json-parse-render: reparse failed: " ++ e)
              Right v2 ->
                if v1 /= v2
                  then error "json-parse-render: structural mismatch after render"
                  else bytes + countNodes v1
  where
    fresh = instantiate template seed

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let path = maybe "fixtures/jstg-sample.json" id (lookup "fixture" (pExtra params))
  template <- readFile path
  let !_ = length template
  pure $ \seed -> pure $! kernel template seed

main :: IO ()
main = runBenchmark "json-parse-render" prepare
