-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Independent literal controls for the diagnostic boot-envelope census.
-- These checks do not validate, admit, or change a boot document.
module Main (main) where

import BootEnvelopeCensus
  ( Census (..), CensusFailure (..), CensusLimits (..), census )
import Control.Monad (unless)
import Data.List (intercalate)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  let checks =
        [ ("empty object counters", matches (limits 10) "{}"
            (expected 2 2 1 0 1 0 0 0 0 0))
        , ("empty array counters", matches (limits 10) "[]"
            (expected 2 2 1 0 1 0 0 0 0 0))
        , ("object key and value counters", matches (limits 20) "{\"k\":\"v\"}"
            (expected 9 5 2 1 1 1 1 1 1 1))
        , ("duplicate key spellings are all counted", matches (limits 20) "{\"k\":0,\"k\":1}"
            (expected 13 9 3 2 1 2 1 2 0 0))
        , ("escaped surrogate pair is one decoded scalar", matches (limits 40)
            "{\"\\u0061\":\"\\uD83D\\uDE00\"}"
            (expected 25 5 2 1 1 1 1 1 1 1))
        , ("raw supplementary scalar counts as one character", matches (limits 10)
            "\"😀\"" (expected 3 1 1 0 0 0 0 0 1 1))
        , ("array width and value nodes", matches (limits 10) "[1,2]"
            (expected 5 5 3 0 1 2 0 0 0 0))
        , ("nested container depth starts at one", matches (limits 10) "[[null]]"
            (expected 8 5 3 0 2 1 0 0 0 0))
        , ("whitespace is raw input but not a token", matches (limits 10) " \nnull\t"
            (expected 7 1 1 0 0 0 0 0 0 0))
        , ("boolean is one token and one value", matches (limits 10) "true"
            (expected 4 1 1 0 0 0 0 0 0 0))
        , ("null is one token and one value", matches (limits 10) "null"
            (expected 4 1 1 0 0 0 0 0 0 0))
        , ("number grammar counts one token and value", matches (limits 10) "-12.5e+2"
            (expected 8 1 1 0 0 0 0 0 0 0))
        , ("exact limit equality is accepted", matches (limits 9) "{\"k\":\"v\"}"
            (expected 9 5 2 1 1 1 1 1 1 1))
        , ("raw-character limit accepts exact observed value", matches
            ((limits 100) { clRawCharacters = 2 }) "{}"
            (expected 2 2 1 0 1 0 0 0 0 0))
        , ("token limit accepts exact observed value", matches
            ((limits 100) { clTokens = 2 }) "{}"
            (expected 2 2 1 0 1 0 0 0 0 0))
        , ("value-node limit accepts exact observed value", matches
            ((limits 100) { clValueNodes = 1 }) "{}"
            (expected 2 2 1 0 1 0 0 0 0 0))
        , ("depth limit accepts exact observed value", matches
            ((limits 100) { clContainerDepth = 1 }) "[]"
            (expected 2 2 1 0 1 0 0 0 0 0))
        , ("width limit accepts exact observed value", matches
            ((limits 100) { clContainerWidth = 2 }) "[0,0]"
            (expected 5 5 3 0 1 2 0 0 0 0))
        , ("individual decoded-string limit accepts exact value", matches
            ((limits 100) { clDecodedStringCharacters = 2 }) "{\"ab\":\"\"}"
            (expected 9 5 2 1 1 1 2 2 0 0))
        , ("total decoded-string limit accepts exact value", matches
            ((limits 100) { clTotalDecodedCharacters = 2 }) "{\"a\":\"b\"}"
            (expected 9 5 2 1 1 1 1 1 1 1))
        , ("malformed trailing comma refuses", syntaxFailure (limits 100) "{\"a\":1,}")
        , ("unexpected end refuses", syntaxFailure (limits 100) "[1")
        , ("trailing input refuses at exact raw offset", syntaxAt (limits 100)
            "nullx" (SyntaxFailure 4 "trailing JSON input"))
        , ("leading zero refuses", syntaxFailure (limits 100) "01")
        , ("fraction without digits refuses", syntaxFailure (limits 100) "1.")
        , ("exponent without digits refuses", syntaxFailure (limits 100) "1e+")
        , ("lone high surrogate refuses", syntaxFailure (limits 100) "\"\\uD800\"")
        , ("lone low surrogate refuses", syntaxFailure (limits 100) "\"\\uDE00\"")
        , ("mispaired surrogate refuses", syntaxFailure (limits 100) "\"\\uD800x\\uDE00\"")
        , ("wide list counts elements without a width-sized frame", matches
            (limits 10000) wideInput wideExpected)
        , ("raw character limit plus one refuses first", fails
            ((limits 10) { clRawCharacters = 1 }) "{}"
            (LimitFailure "clRawCharacters" 2 1))
        , ("token limit plus one refuses", fails
            ((limits 10) { clTokens = 1 }) "{}"
            (LimitFailure "clTokens" 2 1))
        , ("value-node limit plus one refuses", fails
            ((limits 10) { clValueNodes = 0 }) "{}"
            (LimitFailure "clValueNodes" 1 0))
        , ("container-depth limit plus one refuses", fails
            ((limits 10) { clContainerDepth = 1 }) "[[null]]"
            (LimitFailure "clContainerDepth" 2 1))
        , ("container-width limit plus one refuses", fails
            ((limits 10) { clContainerWidth = 1 }) "[1,2]"
            (LimitFailure "clContainerWidth" 2 1))
        , ("individual decoded-string limit plus one refuses", fails
            ((limits 10) { clDecodedStringCharacters = 1 }) "{\"ab\":\"\"}"
            (LimitFailure "clDecodedStringCharacters" 2 1))
        , ("total decoded-string limit plus one refuses", fails
            ((limits 10) { clTotalDecodedCharacters = 1 }) "{\"a\":\"b\"}"
            (LimitFailure "clTotalDecodedCharacters" 2 1))
        , ("negative limit refuses", isInvalidLimit
            ((limits 10) { clTotalDecodedCharacters = -1 }) "{}"
            "clTotalDecodedCharacters")
        , ("negative limits use declared field order", isInvalidLimit
            ((limits 10)
              { clRawCharacters = -1
              , clTokens = -2
              , clValueNodes = -3
            }) "{}" "clRawCharacters")
        ]
      failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\(name, ok) ->
      if ok then putStrLn ("PASS " ++ name)
      else hPutStrLn stderr ("FAIL " ++ name)) checks
  unless (null failures) exitFailure
  putStrLn ("BootEnvelopeCensusCheck: " ++ show (length checks) ++ " checks passed")

limits :: Integer -> CensusLimits
limits value = CensusLimits
  { clRawCharacters = value
  , clTokens = value
  , clValueNodes = value
  , clContainerDepth = value
  , clContainerWidth = value
  , clDecodedStringCharacters = value
  , clTotalDecodedCharacters = value
  }

wideInput :: String
wideInput = "[" ++ intercalate "," (replicate wideElementCount "0") ++ "]"

wideExpected :: Census
wideExpected = expected raw tokens (elements + 1) 0 1 elements 0 0 0 0
  where
    elements = toInteger wideElementCount
    raw = 2 * elements + 1
    tokens = raw

wideElementCount :: Int
wideElementCount = 4096

expected :: Integer -> Integer -> Integer -> Integer -> Integer -> Integer
         -> Integer -> Integer -> Integer -> Integer -> Census
expected raw tokens nodes keys depth width maxKey totalKeys maxValue totalValues =
  Census
    { cRawCharacters = raw
    , cTokens = tokens
    , cValueNodes = nodes
    , cObjectKeys = keys
    , cMaxContainerDepth = depth
    , cMaxContainerWidth = width
    , cMaxKeyCharacters = maxKey
    , cTotalKeyCharacters = totalKeys
    , cMaxValueStringCharacters = maxValue
    , cTotalValueStringCharacters = totalValues
    }

matches :: CensusLimits -> String -> Census -> Bool
matches budget input wanted = case census budget input of
  Right actual -> censusEqual actual wanted
  Left _ -> False

censusEqual :: Census -> Census -> Bool
censusEqual actual wanted =
     cRawCharacters actual == cRawCharacters wanted
  && cTokens actual == cTokens wanted
  && cValueNodes actual == cValueNodes wanted
  && cObjectKeys actual == cObjectKeys wanted
  && cMaxContainerDepth actual == cMaxContainerDepth wanted
  && cMaxContainerWidth actual == cMaxContainerWidth wanted
  && cMaxKeyCharacters actual == cMaxKeyCharacters wanted
  && cTotalKeyCharacters actual == cTotalKeyCharacters wanted
  && cMaxValueStringCharacters actual == cMaxValueStringCharacters wanted
  && cTotalValueStringCharacters actual == cTotalValueStringCharacters wanted

syntaxFailure :: CensusLimits -> String -> Bool
syntaxFailure budget input = case census budget input of
  Left (SyntaxFailure _ _) -> True
  _ -> False

syntaxAt :: CensusLimits -> String -> CensusFailure -> Bool
syntaxAt budget input wanted = case census budget input of
  Left actual@(SyntaxFailure _ _) -> failureEqual actual wanted
  _ -> False

fails :: CensusLimits -> String -> CensusFailure -> Bool
fails budget input wanted = case census budget input of
  Left actual -> failureEqual actual wanted
  Right _ -> False

failureEqual :: CensusFailure -> CensusFailure -> Bool
failureEqual (InvalidLimit actual) (InvalidLimit wanted) = actual == wanted
failureEqual (SyntaxFailure actualOffset actualMessage)
             (SyntaxFailure wantedOffset wantedMessage) =
  actualOffset == wantedOffset && actualMessage == wantedMessage
failureEqual (LimitFailure actualName actualValue actualLimit)
             (LimitFailure wantedName wantedValue wantedLimit) =
  actualName == wantedName && actualValue == wantedValue && actualLimit == wantedLimit
failureEqual _ _ = False

isInvalidLimit :: CensusLimits -> String -> String -> Bool
isInvalidLimit budget input name = case census budget input of
  Left (InvalidLimit actualName) -> actualName == name
  _ -> False
