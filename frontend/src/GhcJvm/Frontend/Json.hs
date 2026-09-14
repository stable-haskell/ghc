-- SPDX-License-Identifier: Apache-2.0
-- | Canonical JSON for JSTG v2 documents (ADR 0010 §2, docs/spec/JSTG-V2.md).
--
-- One rendering per value:
--
-- * object keys sorted by code point, each key at most once;
-- * no whitespace outside strings;
-- * in strings, @"@ and @\\@ are escaped with a backslash, U+0000 to U+001F
--   as @\\u00xx@ with lowercase hex, and every other character is raw UTF-8;
-- * numbers are non-negative integers below 2^31 only; anything else travels
--   as a string;
-- * no @null@ and no floating-point number.
module GhcJvm.Frontend.Json
  ( J (..)
  , obj
  , render
  ) where

import Data.Char (ord)
import Data.List (sortOn)
import Numeric (showHex)

data J
  = JStr String
  | JNum Int
  | JBool Bool
  | JArr [J]
  | JObj [(String, J)]

obj :: [(String, J)] -> J
obj = JObj

-- | Render to a 'String' of code points. The caller encodes it as UTF-8.
-- Violating the value rules is a programming error in the serializer, not a
-- property of the input, so it fails loudly.
render :: J -> String
render v = go v ""
  where
    go (JStr s) = str s
    go (JNum n)
      | n < 0 || n >= 2 ^ (31 :: Int) = error ("JSTG JSON: number out of range: " ++ show n)
      | otherwise = showString (show n)
    go (JBool b) = showString (if b then "true" else "false")
    go (JArr xs) = showChar '[' . commas (map go xs) . showChar ']'
    go (JObj kvs) =
      let sorted = sortOn fst kvs
       in if distinct (map fst sorted)
            then showChar '{' . commas [str k . showChar ':' . go x | (k, x) <- sorted] . showChar '}'
            else error ("JSTG JSON: duplicate key in " ++ show (map fst sorted))
    commas [] = id
    commas (y : ys) = y . foldr (\z acc -> showChar ',' . z . acc) id ys
    str s = showChar '"' . foldr (\c acc -> esc c . acc) id s . showChar '"'
    esc '"' = showString "\\\""
    esc '\\' = showString "\\\\"
    esc c
      | ord c < 0x20 = showString "\\u00" . showString (pad2 (showHex (ord c) ""))
      | otherwise = showChar c
    pad2 h = replicate (2 - length h) '0' ++ h
    distinct (a : b : rest) = a /= b && distinct (b : rest)
    distinct _ = True
