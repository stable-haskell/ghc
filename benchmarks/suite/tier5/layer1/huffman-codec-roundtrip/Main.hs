{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family: huffman-codec-roundtrip (Layer 1).
-- Genuine codec workload over a deterministic seeded byte corpus with a
-- skewed symbol distribution: an exact frequency table, a Huffman prefix
-- tree built through a deterministic ordered work list, canonical bit
-- assignment, bitstream packing, a full decode pass, and a bitwise CRC-32
-- over the original and decoded bytes that must match exactly. Any
-- roundtrip or CRC disagreement fails closed; the checksum folds the CRC,
-- the packed size, and the corpus size.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import Data.Bits (xor, shiftR)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.IntMap.Strict as IM
import Data.Word (Word8, Word32, Word64)
import Tier5Util (readInt)

-- | Huffman prefix tree with cached subtree weights.
data Huff = Leaf !Word8 !Int | Node !Int !Huff !Huff

-- | Cached subtree weight (non-recursive: weights are stored at build time).
weight :: Huff -> Int
weight (Leaf _ w) = w
weight (Node w _ _) = w

-- | Deterministic skewed byte: a small hot alphabet with rare cold symbols,
-- so the Huffman tree is always non-degenerate yet seed-sensitive.
genByte :: Int -> Int -> Word8
genByte seed i = fromIntegral val
  where
    h = (seed * 2654435761 + i * 40503 + 764928287) `mod` 100003
    val
      | h `mod` 16 < 13 = 65 + ((h `div` 16) `mod` 8)
      | otherwise = 128 + ((h `div` 128) `mod` 64)

-- | Insert a tree into the weight-ordered work list (single self-recursive pass).
insertByWeight :: Huff -> [Huff] -> [Huff]
insertByWeight h [] = [h]
insertByWeight h (x : xs)
  | weight h <= weight x = h : x : xs
  | otherwise = x : insertByWeight h xs

-- | Build the Huffman tree by repeatedly combining the two lightest entries.
buildTree :: [Huff] -> Huff
buildTree [] = error "huffman-codec-roundtrip: empty alphabet"
buildTree [h] = h
buildTree (a : b : rest) = buildTree (insertByWeight combined rest)
  where
    combined = Node (weight a + weight b) a b

-- | Canonical bit assignment: left is False, right is True.
buildCodes :: Huff -> [(Word8, [Bool])]
buildCodes tree = go tree []
  where
    go (Leaf b _) prefix = [(b, reverse prefix)]
    go (Node _ l r) prefix = go l (False : prefix) ++ go r (True : prefix)

-- | Encode one byte through the code table.
encodeByte :: IM.IntMap [Bool] -> Word8 -> [Bool]
encodeByte table b = case IM.lookup (fromIntegral b) table of
  Just bits -> bits
  Nothing -> error "huffman-codec-roundtrip: symbol without code"

-- | Pack one (possibly short) bit group into a byte, first bit most significant.
packByte :: [Bool] -> Word8
packByte bits = go (take 8 bits) 0
  where
    go [] acc = acc
    go (b : bs) acc = go bs (acc * 2 + (if b then 1 else 0))

-- | Pack the bitstream into bytes (single self-recursive pass).
packBits :: [Bool] -> [Word8]
packBits [] = []
packBits bits = packByte bits : packBits (drop 8 bits)

-- | Decode exactly @left@ symbols; padding bits past the last code are never read.
decodeGo :: Huff -> Huff -> [Bool] -> Int -> [Word8] -> [Word8]
decodeGo root node bits left acc
  | left <= 0 = reverse acc
  | otherwise = case node of
      Leaf b _ -> decodeGo root root bits (left - 1) (b : acc)
      Node _ l r -> case bits of
        [] -> error "huffman-codec-roundtrip: truncated bitstream"
        (False : bs) -> decodeGo root l bs left acc
        (True : bs) -> decodeGo root r bs left acc

-- | Full decode pass against the tree root.
decodeAll :: Huff -> [Bool] -> Int -> [Word8]
decodeAll root bits n = decodeGo root root bits n []

-- | One bitwise CRC-32 step (reflected, polynomial 0xEDB88320).
crcStep :: Word32 -> Word8 -> Word32
crcStep crc byte = go (crc `xor` fromIntegral byte) 0
  where
    go :: Word32 -> Int -> Word32
    go c 8 = c
    go c k
      | c `mod` 2 == 1 = go ((c `shiftR` 1) `xor` 0xEDB88320) (k + 1)
      | otherwise = go (c `shiftR` 1) (k + 1)

-- | CRC-32 over a byte list.
crc32 :: [Word8] -> Word32
crc32 bytes = foldl' crcStep 0xFFFFFFFF bytes `xor` 0xFFFFFFFF

kernel :: Int -> Int -> Int
kernel kilobytes seed
  | kilobytes < 1 = error "huffman-codec-roundtrip: kilobytes must be >= 1"
  | otherwise =
      let n = kilobytes * 1024
          bytes = [genByte seed i | i <- [0 .. n - 1]]
          corpus = BS.pack bytes
          freqMap = foldl' bump IM.empty bytes
          bump m b = IM.insertWith (+) (fromIntegral b) (1 :: Int) m
          leafPairs = sort [(c, fromIntegral k) | (k, c) <- IM.toList freqMap] :: [(Int, Word8)]
          tree = buildTree [Leaf s c | (c, s) <- leafPairs]
          table = IM.fromList [(fromIntegral s, code) | (s, code) <- buildCodes tree]
          bits = concatMap (encodeByte table) bytes
          packed = packBits bits
          encLen = length packed
          decoded = decodeAll tree bits n
          crcOrig = crc32 bytes
          crcDec = crc32 decoded
          c0 = fromIntegral crcOrig :: Word64
      in if decoded /= BS.unpack corpus
        then error "huffman-codec-roundtrip: decode roundtrip mismatch"
        else if crcOrig /= crcDec
          then error "huffman-codec-roundtrip: CRC-32 mismatch after decode"
          else fromIntegral (maskResult (mix (mix c0 encLen) n))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let kb = getParam params "kilobytes" 1024 32
      !_ = kb
  pure (\seed -> pure $! kernel kb seed)

main :: IO ()
main = runBenchmark "huffman-codec-roundtrip" prepare
