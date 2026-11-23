{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family bytestring-json-parsec (Layer 2) driver.
-- Generates a deterministic nested package-index JSON payload (array
-- of package objects with name/version/deps/license fields, sized to
-- a target kilobyte budget with seed-rotated names and dependencies)
-- and exercises it through two variants selected by --variant:
--   stream-scan   : ByteStringScanner.scanJson, canonical
--                   renderCompact round-trip with rescan equality,
--                   and AST hash;
--   parsec-schema : Text.Parsec parser, typed schema validation
--                   (must be error-free), diff of parsed-vs-rescanned
--                   AST (must be empty), and queryPaths count.
-- The runner compares checksums across variants for the same seed.
module Main (main) where

import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import ByteStringScanner (renderCompact, scanJson)
import Data.ByteString (ByteString)
import Data.Text (Text)
import JsonAst (hashAst)
import JsonBuilderRender (renderStats, summaryCounts)
import ParsecSchemaValidator (diffJson, parseJson, queryPaths, validateCorpus)

baseNames :: [Text]
baseNames =
  ["base", "containers", "text", "bytestring", "parsec", "deepseq", "filepath", "directory"]

licenses :: [Text]
licenses = ["BSD-3-Clause", "Apache-2.0", "MIT"]

scores :: [Text]
scores = ["0.5", "1.25", "2.75", "0.125"]

showT :: Int -> Text
showT = T.pack . show

pick :: [a] -> Int -> a
pick xs i = go (i `mod` length xs) xs
  where
    go :: Int -> [a] -> a
    go _ [] = error "bytestring-json-parsec: impossible empty pool"
    go 0 (y : _) = y
    go n (_ : ys) = go (n - 1) ys

genDep :: Int -> Int -> Int -> Text
genDep seed i j =
  T.concat
    [ "{\"name\":\""
    , pick baseNames (seed + i * 3 + j * 5)
    , "\",\"range\":\">="
    , "1."
    , showT ((seed + j) `mod` 5)
    , ".0, <2."
    , showT ((seed + i + j) `mod` 5)
    , ".0\"}"
    ]

genPackage :: Int -> Int -> Text
genPackage seed i =
  T.concat
    [ "{\"name\":\"pkg-"
    , pick baseNames (seed + i)
    , "-"
    , showT i
    , "\",\"version\":\"1."
    , showT ((seed + i) `mod` 7)
    , "."
    , showT ((seed * 31 + i * 17) `mod` 13)
    , "\",\"deps\":["
    , T.intercalate "," [genDep seed i j | j <- [0 .. nDeps - 1]]
    , "],\"license\":\""
    , pick licenses (seed + i)
    , "\",\"downloads\":"
    , showT ((seed * 1009 + i * 101) `mod` 100000)
    , scorePart
    , "}"
    ]
  where
    nDeps :: Int
    nDeps = (seed + i) `mod` 4
    scorePart :: Text
    scorePart =
      if i `mod` 3 == 0
        then T.concat [",\"score\":", pick scores (seed + i)]
        else ""

genPayload :: Int -> Int -> Text
genPayload targetBytes seed = "[" <> T.intercalate "," (go 0 1) <> "]"
  where
    go :: Int -> Int -> [Text]
    go used i
      | used >= targetBytes = []
      | otherwise =
          let pkg = genPackage seed i
           in pkg : go (used + T.length pkg + 1) (i + 1)

kernelScan :: ByteString -> Int
kernelScan bs = case scanJson bs of
  Left err -> error ("bytestring-json-parsec/stream-scan: scan failed: " ++ err)
  Right ast ->
    let rendered = renderCompact ast
        (nBytes, digest) = renderStats rendered
        h = hashAst ast
        rbs = BL.toStrict (BB.toLazyByteString rendered)
     in case scanJson rbs of
          Left err2 ->
            error ("bytestring-json-parsec/stream-scan: rescan failed: " ++ err2)
          Right ast2 ->
            if ast2 /= ast
              then error "bytestring-json-parsec/stream-scan: round-trip mismatch"
              else
                let acc =
                      foldl'
                        mix
                        0
                        [nBytes, fromIntegral digest, fromIntegral h, fromIntegral (hashAst ast2)]
                 in fromIntegral (maskResult acc)

kernelParsec :: Text -> Int
kernelParsec payloadText = case parseJson (T.unpack payloadText) of
  Left err -> error ("bytestring-json-parsec/parsec-schema: parse failed: " ++ err)
  Right ast -> case validateCorpus ast of
    bad@(_ : _) ->
      error
        ("bytestring-json-parsec/parsec-schema: schema errors: " ++ show (length bad))
    [] ->
      let rendered = renderCompact ast
          (nBytes, digest) = renderStats rendered
          rbs = BL.toStrict (BB.toLazyByteString rendered)
       in case scanJson rbs of
            Left err2 ->
              error ("bytestring-json-parsec/parsec-schema: rescan failed: " ++ err2)
            Right ast2 -> case diffJson ast ast2 of
              d@(_ : _) ->
                error
                  ( "bytestring-json-parsec/parsec-schema: diff non-empty: "
                      ++ show (length d)
                  )
              [] ->
                let (nPkgs, nVers, nDeps) = summaryCounts ast
                    nPaths = length (queryPaths ast)
                    h = hashAst ast
                    acc =
                      foldl'
                        mix
                        0
                        [nBytes, nPkgs, nVers, nDeps, nPaths, fromIntegral digest, fromIntegral h]
                 in fromIntegral (maskResult acc)

kernel :: Int -> Int -> String -> Int
kernel targetBytes seed variant =
  let payloadText = genPayload targetBytes seed
   in case variant of
        "parsec-schema" -> kernelParsec payloadText
        _ -> kernelScan (TE.encodeUtf8 payloadText)

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> read v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let kb = getParam params "kilobytes" 2048 64
      variant = maybe "stream-scan" id (lookup "variant" (pExtra params))
      !_ = (kb, variant)
  pure (\seed -> pure $! kernel (kb * 1024) seed variant)

main :: IO ()
main = runBenchmark "bytestring-json-parsec" prepare
