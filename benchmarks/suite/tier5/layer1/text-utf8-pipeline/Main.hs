{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 2: text-utf8-pipeline (Layer 1).
-- Multi-MB multi-lingual UTF-8 pipeline over text/bytestring/containers:
-- deterministic ASCII + Latin-1 + CJK + emoji ByteString generation,
-- decodeUtf8', case folding, tokenization, strict Map frequency
-- aggregation, template substitution, lazy Builder rendering, UTF-8
-- re-encoding, and a digest check.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import Tier5Util (indexOf, readInt)

asciiWords :: [T.Text]
asciiWords = ["the", "compiler", "lowers", "haskell", "fibers", "across", "capabilities", "quickly", "safely", "deterministic"]

latinWords :: [T.Text]
latinWords = ["caf\x00e9", "na\x00efve", "r\x00e9sum\x00e9", "Z\x00fcrich", "\x00c5ngstr\x00f6m", "se\x00f1or", "cr\x00e8me", "br\x00fbl\x00e9e"]

cjkWords :: [T.Text]
cjkWords = ["\x7de8\x8b6f\x5668", "\x51fd\x6570", "\x7c7b\x578b", "\x5185\x5b58", "\x5e76\x53d1", "\x7ebf\x7a0b", "\x8fd0\x884c\x65f6", "\x6821\x9a8c"]

emojiWords :: [T.Text]
emojiWords = ["\x1F600", "\x1F525", "\x1F680", "\x1F4BB", "\x1F512", "\x1F9EA"]

-- Deterministic multi-lingual text: seed rotation selects words so every
-- iteration builds fresh Text while the UTF-8 byte length stays fixed.
genText :: Int -> Int -> T.Text
genText targetChars seed = T.take targetChars (T.unwords (take count (cycle (rotated seed))))
  where
    pool = asciiWords ++ latinWords ++ cjkWords ++ emojiWords ++ asciiWords
    rotated s = drop (s `mod` length pool) pool ++ take (s `mod` length pool) pool
    count = targetChars `div` 4 + length pool

kernel :: BS.ByteString -> Int -> Int
kernel fixture seed =
  case TE.decodeUtf8' fixture of
    Left e -> error ("text-utf8-pipeline: decode failure: " ++ show e)
    Right decoded ->
      let folded = T.toCaseFold decoded
          toks1 = T.words folded
          toks2 = concatMap (T.splitOn ",") toks1
          toks = concatMap (T.splitOn ";") toks2
          -- Seed rotation keeps the expensive work seed-dependent.
          rot = if null toks then 0 else seed `mod` length toks
          toksR = drop rot toks ++ take rot toks
          freq = foldl' (\m t -> Map.insertWith (+) t (1 :: Int) m) Map.empty toksR
          distinct = Map.size freq
          top3 = take 3 (map fst (sortDesc (Map.toList freq)))
          sortDesc = foldl' insert []
          insert acc kv = let (k, v) = kv in take 3 (go k v acc)
          go k v [] = [(k, v)]
          go k v ((k2, v2) : rest)
            | v >= v2 = (k, v) : (k2, v2) : rest
            | otherwise = (k2, v2) : go k v rest
          template = T.pack "report:{top0}|{top1}|{top2}|distinct={n}|seed={s}\n"
          filled =
            T.replace "{top0}" (at top3 0)
              . T.replace "{top1}" (at top3 1)
              . T.replace "{top2}" (at top3 2)
              . T.replace "{n}" (T.pack (show distinct))
              $ T.replace "{s}" (T.pack (show seed)) template
          at xs i = if i < length xs then indexOf xs i else T.pack "-"
          body = TB.fromText filled <> TB.fromText "\n" <> foldl' (\b t -> b <> TB.fromText t <> TB.singleton ',') mempty toksR
          rendered = TE.encodeUtf8 (TL.toStrict (TB.toLazyText body))
          bytesLazy = BL.fromStrict rendered
          digest = BL.foldl' (\a w -> a * 33 + fromIntegral w) (0 :: Word64) bytesLazy
          nBytes = BL.length bytesLazy
       in if nBytes == 0 || distinct == 0
            then error "text-utf8-pipeline: empty pipeline output"
            else fromIntegral (maskResult (mix (fromIntegral nBytes) (fromIntegral (digest `mod` 1000000007) + distinct)))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let kb = getParam params "kilobytes" 2048 64
      targetChars = kb * 1024
      -- Fixed fixture keeps per-iteration byte length constant; the seed
      -- rotation happens inside the kernel on decoded Text.
      fixture = TE.encodeUtf8 (genText targetChars 7)
      !_ = BS.length fixture
  pure (\seed -> pure $! kernel fixture seed)

main :: IO ()
main = runBenchmark "text-utf8-pipeline" prepare
