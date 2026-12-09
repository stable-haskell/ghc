-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Independent literal checks for the bounded boot canonical JSON reader.
-- This is syntax/representation coverage only, not resource admission.
module Main (main) where

import BootCanonicalJson (BootDecodeFailure (..), decodeBootCanonical)
import Control.Monad (unless)
import Data.Char (chr)
import Data.List (intercalate)
import Jstg.Json (JVal (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  let checks =
        [ ("empty object", accepts "{}" (JObj []))
        , ("empty array", accepts "[]" (JArr []))
        , ("nested scalars and natural", accepts "{\"a\":0,\"b\":[true,false]}"
            (JObj [("a", JNum "0"), ("b", JArr [JBool True, JBool False])]))
        , ("Unicode scalar key ordering", accepts ("{\"\xE000\":0,\"😀\":1}")
            (JObj [("\xE000", JNum "0"), ("😀", JNum "1")]))
        , ("escaped control key participates in scalar ordering", accepts
            "{\"\\u000a\":0,\"a\":1}"
            (JObj [("\n", JNum "0"), ("a", JNum "1")]))
        , ("canonical control and quote escapes decode", accepts
            "{\"a\":\"\\u000a\\u001f\\\"\\\\\"}"
            (JObj [("a", JStr ['\n', chr 31, '"', '\\'])]))
        , ("raw supplementary scalar", accepts "\"😀\"" (JStr "😀"))
        , ("canonical maximum natural", accepts "2147483647" (JNum "2147483647"))
        , ("trailing input refuses", refuses "truefalse")
        , ("trailing newline refuses", refuses "true\n")
        , ("whitespace outside values refuses", refuses " true")
        , ("null refuses", refuses "null")
        , ("negative number refuses", refuses "-1")
        , ("leading zero refuses", refuses "01")
        , ("fraction refuses", refuses "1.0")
        , ("exponent refuses", refuses "1e0")
        , ("number upper bound refuses", refuses "2147483648")
        , ("duplicate decoded key refuses", refuses "{\"\\u000a\":0,\"\\u000a\":1}")
        , ("misordered keys refuse", refuses "{\"b\":0,\"a\":1}")
        , ("noncanonical slash escape refuses", refuses "\"\\/\"")
        , ("uppercase control escape refuses", refuses "\"\\u000A\"")
        , ("escaped printable character refuses", refuses "\"\\u0020\"")
        , ("surrogate escape refuses", refuses "\"\\uD800\"")
        , ("raw surrogate scalar refuses at zero-based character offset", malformedAt 1
            ('"' : chr 0xD800 : "\""))
        , ("unexpected EOF reports zero-based character offset", malformedAt 1 "[")
        , ("malformed trailing comma refuses", refuses "[0,]")
        , ("unterminated string refuses", refuses "\"abc")
        , ("key length exact boundary accepted", accepts (objectWithKey (replicate 64 'a'))
            (JObj [(replicate 64 'a', JNum "0")]))
        , ("key length plus one refuses", limitExactly "key_characters" 65 64
            (objectWithKey (replicate 65 'a')))
        , ("value string exact boundary accepted", accepts (quoted (replicate 65536 'x'))
            (JStr (replicate 65536 'x')))
        , ("value string plus one refuses", limitExactly "value_string_characters" 65537 65536
            (quoted (replicate 65537 'x')))
        -- The boot decoder's own finite caps (raw 16 MiB, width
        -- 32768, depth 512) live in BootCanonicalJson.hs, owned by
        -- another lane, and are intentionally unchanged by the w257
        -- Pixel JSTG bounds raise (4 MiB / 131072 in BoundedInput,
        -- CanonicalValidate, Jstg.Ast): the boot corpus peaks at
        -- 18,508 width, so these N/N+1 legs stay green as written.
        , ("container width exact boundary accepted", accepts wideInput
            (JArr (replicate 32768 (JNum "0"))))
        , ("container width plus one refuses", limitExactly "container_width" 32769 32768 widePlusOne)
        , ("container depth exact boundary accepted", accepts deep512 (nestedZero 512))
        , ("container depth plus one refuses", limitExactly "container_depth" 513 512 deep513)
        , ("raw input limit refuses before syntax allocation", limitExactly "raw_characters"
            16777217 16777216
            (quoted (replicate 16777215 'x')))
        ]
      failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\(name, ok) -> if ok then putStrLn ("PASS " ++ name)
        else hPutStrLn stderr ("FAIL " ++ name)) checks
  unless (null failures) exitFailure
  putStrLn ("BootCanonicalJsonCheck: " ++ show (length checks) ++ " controls passed")

accepts :: String -> JVal -> Bool
accepts input expected = case decodeBootCanonical input of
  Right actual -> actual == expected
  Left _ -> False

refuses :: String -> Bool
refuses input = case decodeBootCanonical input of
  Left _ -> True
  Right _ -> False

limitExactly :: String -> Integer -> Integer -> String -> Bool
limitExactly name observed bound input = case decodeBootCanonical input of
  Left (BootLimit _ actualName actual boundActual) ->
    actualName == name && actual == observed && boundActual == bound
  _ -> False

quoted :: String -> String
quoted value = '"' : value ++ "\""

objectWithKey :: String -> String
objectWithKey key = "{\"" ++ key ++ "\":0}"

wideInput :: String
wideInput = "[" ++ intercalate "," (replicate 32768 "0") ++ "]"

widePlusOne :: String
widePlusOne = "[" ++ intercalate "," (replicate 32769 "0") ++ "]"

deep512, deep513 :: String
deep512 = nestedZeroText 512
deep513 = nestedZeroText 513

nestedZeroText :: Int -> String
nestedZeroText depth = replicate depth '[' ++ "0" ++ replicate depth ']'

nestedZero :: Int -> JVal
nestedZero 0 = JNum "0"
nestedZero depth = JArr [nestedZero (depth - 1)]

malformedAt :: Integer -> String -> Bool
malformedAt wanted input = case decodeBootCanonical input of
  Left (BootMalformed actual _) -> actual == wanted
  _ -> False
