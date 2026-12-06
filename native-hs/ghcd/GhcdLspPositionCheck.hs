-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Acceptance check for the stdio request-position contract of
-- @textDocument/hover@ and @textDocument/definition@
-- (tests\/foundation\/test_unified_w179_ghcd_lsp_triad.py).
-- See Note [Stdio request positions] in "LspServer".
module Main (main) where

import Data.List (isInfixOf)
import System.Exit (exitFailure, exitSuccess)

import LspServer (ServerState, handleJson, newServer)

openMsg :: String
openMsg =
  "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"textDocument/didOpen\","
  ++ "\"params\":{\"textDocument\":{\"uri\":\"file:///a.hs\","
  ++ "\"text\":\"foo :: Int\\nfoo = 1\\nbar = foo\\n\"}}}"

req :: Int -> String -> String -> String
req i method params =
  "{\"jsonrpc\":\"2.0\",\"id\":" ++ show i ++ ",\"method\":\"" ++ method
  ++ "\",\"params\":" ++ params ++ "}"

opened :: ServerState
opened = fst (handleJson (newServer "" [] [] [] []) openMsg)

reply :: String -> String
reply m = concat (snd (handleJson opened m))

-- | (label, request, substring the reply must contain, substring it must not)
cases :: [(String, String, String, String)]
cases =
  [ -- regression: the standard LSP shape used to answer an empty success
    ("lsp-definition-use-site"
    , req 2 "textDocument/definition"
        "{\"textDocument\":{\"uri\":\"file://1\"},\"position\":{\"line\":2,\"character\":6}}"
    , "\"line\":1,\"col\":0", "\"locations\":[]")
  , ("lsp-hover-use-site"
    , req 3 "textDocument/hover"
        "{\"textDocument\":{\"uri\":\"file://1\"},\"position\":{\"line\":2,\"character\":6}}"
    , "\"contents\"", "\"result\":null")
    -- positive: legacy flat shape is unchanged
  , ("flat-definition"
    , req 4 "textDocument/definition" "{\"file\":1,\"line\":3,\"col\":7}"
    , "\"line\":1,\"col\":0", "error")
  , ("flat-hover"
    , req 5 "textDocument/hover" "{\"file\":1,\"line\":3,\"col\":7}"
    , "\"contents\"", "error")
  , ("typeDefinition-lsp-shape"
    , req 6 "textDocument/typeDefinition"
        "{\"textDocument\":{\"uri\":\"file://1\"},\"position\":{\"line\":2,\"character\":6}}"
    , "\"line\":1,\"col\":0", "error")
  , ("lsp-position-outside-document-fails-closed"
    , req 7 "textDocument/definition"
        "{\"textDocument\":{\"uri\":\"file://1\"},\"position\":{\"line\":99,\"character\":600}}"
    , "\"locations\":[]", "error")
  , ("other-file-fails-closed"
    , req 8 "textDocument/definition"
        "{\"textDocument\":{\"uri\":\"file://7\"},\"position\":{\"line\":2,\"character\":6}}"
    , "\"locations\":[]", "error")
  , ("documentSymbol-lists-binders"
    , req 18 "textDocument/documentSymbol" "{\"textDocument\":{\"uri\":\"file://1\"}}"
    , "\"name\":\"bar\"", "error")
    -- negative: corrupt positions are refused, never defaulted to line 0
  , ("neg-line-string"
    , req 9 "textDocument/definition" "{\"file\":1,\"line\":\"x\",\"col\":7}"
    , "-32602", "locations")
  , ("neg-line-negative"
    , req 10 "textDocument/definition" "{\"file\":1,\"line\":-3,\"col\":7}"
    , "-32602", "locations")
  , ("neg-lsp-character-negative"
    , req 11 "textDocument/hover"
        "{\"textDocument\":{\"uri\":\"file://1\"},\"position\":{\"line\":2,\"character\":-1}}"
    , "-32602", "contents")
  , ("neg-lsp-missing-character"
    , req 12 "textDocument/hover"
        "{\"textDocument\":{\"uri\":\"file://1\"},\"position\":{\"line\":2}}"
    , "-32602", "contents")
  , ("neg-position-not-object"
    , req 13 "textDocument/definition"
        "{\"textDocument\":{\"uri\":\"file://1\"},\"position\":[2,6]}"
    , "-32602", "locations")
  , ("neg-bad-uri"
    , req 14 "textDocument/definition"
        "{\"textDocument\":{\"uri\":\"http://x\"},\"position\":{\"line\":2,\"character\":6}}"
    , "-32602", "locations")
  , ("neg-uri-not-string"
    , req 15 "textDocument/hover"
        "{\"textDocument\":{\"uri\":7},\"position\":{\"line\":2,\"character\":6}}"
    , "-32602", "contents")
    -- negative: malformed JSON is refused with a parse error
  , ("neg-truncated-json", "{\"jsonrpc\":\"2.0\",\"id\":16,\"method\":\"textDocument/hover\"", "-32700", "result")
  , ("neg-trailing-garbage", req 17 "textDocument/hover" "{}" ++ " x", "-32700", "result")
  ]

main :: IO ()
main = do
  results <- mapM run cases
  let failures = length (filter not results)
  putStrLn ("GhcdLspPositionCheck: checks: " ++ show (length cases))
  putStrLn ("GhcdLspPositionCheck: failures: " ++ show failures)
  if failures == 0 then exitSuccess else exitFailure
  where
    run (label, m, want, unwanted) = do
      let r = reply m
          ok = want `isInfixOf` r && not (unwanted `isInfixOf` r)
      putStrLn ((if ok then "[PASS] " else "[FAIL] ") ++ label
                ++ (if ok then "" else "\n  reply: " ++ r))
      return ok
