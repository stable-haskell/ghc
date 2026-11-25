{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Minimal deterministic JSON value, renderer, and parser for the
-- @ghcd --dap@ protocol engine (Slice 5-6).
--
-- Dependency-closed on @base@ only (INV-COMP-006: zero Python, no JSON
-- sidecar): objects render keys in the given order so DAP transcripts are
-- byte-stable for golden tests.
module GhcdDapJson
  ( Json (..)
  , renderJson
  , parseJson
  ) where

import Data.Char (isDigit, isSpace, chr, ord)
import Data.List (intercalate)

data Json
  = JNull
  | JBool Bool
  | JNum Integer
  | JStr String
  | JArr [Json]
  | JObj [(String, Json)]
  deriving (Eq, Show)

renderJson :: Json -> String
renderJson JNull = "null"
renderJson (JBool True) = "true"
renderJson (JBool False) = "false"
renderJson (JNum n) = show n
renderJson (JStr s) = '"' : escape s ++ "\""
  where
    escape [] = []
    escape (c : cs) = case c of
      '"' -> '\\' : '"' : escape cs
      '\\' -> '\\' : '\\' : escape cs
      '\n' -> '\\' : 'n' : escape cs
      '\r' -> '\\' : 'r' : escape cs
      '\t' -> '\\' : 't' : escape cs
      _ | ord c < 0x20 -> '\\' : 'u' : hex4 (ord c) ++ escape cs
        | otherwise -> c : escape cs
    hex4 n =
      let h = "0123456789abcdef"
      in [ h !! ((n `div` 4096) `mod` 16)
         , h !! ((n `div` 256) `mod` 16)
         , h !! ((n `div` 16) `mod` 16)
         , h !! (n `mod` 16)
         ]
renderJson (JArr xs) = "[" ++ intercalate "," (map renderJson xs) ++ "]"
renderJson (JObj kvs) =
  "{" ++ intercalate "," (map renderKV kvs) ++ "}"
  where
    renderKV (k, v) = renderJson (JStr k) ++ ":" ++ renderJson v

-- | Total parser: 'Left' names the failure offset on malformed input.
parseJson :: String -> Either String Json
parseJson s = case parseValue (dropSpaces s) of
  Just (v, rest)
    | all isSpace rest -> Right v
    | otherwise -> Left ("trailing input at offset " ++ show (length s - length rest))
  Nothing -> Left "parse failure at offset 0"

dropSpaces :: String -> String
dropSpaces = dropWhile isSpace

parseValue :: String -> Maybe (Json, String)
parseValue [] = Nothing
parseValue s@(c : cs)
  | c == '{' = parseObj cs
  | c == '[' = parseArr cs
  | c == '"' = do (str, rest) <- parseString cs; return (JStr str, rest)
  | c == 't' = matchLit "true" (JBool True) s
  | c == 'f' = matchLit "false" (JBool False) s
  | c == 'n' = matchLit "null" JNull s
  | c == '-' || isDigit c = parseNum s
  | otherwise = Nothing

matchLit :: String -> Json -> String -> Maybe (Json, String)
matchLit lit v s
  | lit `isPrefixOf` s = Just (v, drop (length lit) s)
  | otherwise = Nothing
  where
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys

parseNum :: String -> Maybe (Json, String)
parseNum s =
  let (sign, rest) = case s of
        ('-' : r) -> ("-", r)
        _ -> ("", s)
      (ds, rest') = span isDigit rest
  in if null ds
     then Nothing
     else Just (JNum (read (sign ++ ds)), rest')

parseString :: String -> Maybe (String, String)
parseString = go []
  where
    go _ [] = Nothing
    go acc ('"' : rest) = Just (reverse acc, rest)
    go acc ('\\' : c : rest) = case c of
      '"' -> go ('"' : acc) rest
      '\\' -> go ('\\' : acc) rest
      'n' -> go ('\n' : acc) rest
      'r' -> go ('\r' : acc) rest
      't' -> go ('\t' : acc) rest
      'u' -> case rest of
        (h1 : h2 : h3 : h4 : rest')
          | all isHex [h1, h2, h3, h4] ->
              go (chr (hexVal h1 * 4096 + hexVal h2 * 256 + hexVal h3 * 16 + hexVal h4) : acc) rest'
        _ -> Nothing
      _ -> Nothing
    go acc (c : rest) = go (c : acc) rest
    isHex c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
    hexVal c
      | isDigit c = ord c - ord '0'
      | c >= 'a' = ord c - ord 'a' + 10
      | otherwise = ord c - ord 'A' + 10

parseObj :: String -> Maybe (Json, String)
parseObj s = case dropSpaces s of
  ('}' : rest) -> Just (JObj [], rest)
  s' -> do
    ('"' : r1) <- Just s'
    (k, r2) <- parseString r1
    (':' : r3) <- Just (dropSpaces r2)
    (v, r4) <- parseValue (dropSpaces r3)
    (more, r5) <- parseObjRest (dropSpaces r4)
    return (JObj ((k, v) : more), r5)

parseObjRest :: String -> Maybe ([(String, Json)], String)
parseObjRest (',' : rest) = do
  ('"' : r1) <- Just (dropSpaces rest)
  (k, r2) <- parseString r1
  (':' : r3) <- Just (dropSpaces r2)
  (v, r4) <- parseValue (dropSpaces r3)
  (more, r5) <- parseObjRest (dropSpaces r4)
  return ((k, v) : more, r5)
parseObjRest ('}' : rest) = Just ([], rest)
parseObjRest _ = Nothing

parseArr :: String -> Maybe (Json, String)
parseArr s = case dropSpaces s of
  (']' : rest) -> Just (JArr [], rest)
  s' -> do
    (v, r1) <- parseValue s'
    (more, r2) <- parseArrRest (dropSpaces r1)
    return (JArr (v : more), r2)

parseArrRest :: String -> Maybe ([Json], String)
parseArrRest (',' : rest) = do
  (v, r1) <- parseValue (dropSpaces rest)
  (more, r2) <- parseArrRest (dropSpaces r1)
  return (v : more, r2)
parseArrRest (']' : rest) = Just ([], rest)
parseArrRest _ = Nothing
