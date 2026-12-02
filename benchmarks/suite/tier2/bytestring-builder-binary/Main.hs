{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 2 family 14: bytestring builder encode/decode round trip (Section 9).
-- For each record, encodes a Word64 ID, a Word32 tag, and a 32-byte seeded
-- payload with explicitly little-endian Builder operations, materializes all
-- chunks, decodes with local bounds-checked readers, verifies every field,
-- and folds the complete encoded stream. bytestring comes from the pinned
-- supported package closure.
module Main (main) where

import Data.Bits (shiftL, (.|.))
import qualified Data.List as List
import Data.Word (Word32, Word64, Word8)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import BenchmarkHarness (Params (..), parseParam, runBenchmark)

paramRecords :: Params -> Int
paramRecords p = parseParam p "records" 10_000

payloadByte :: Int -> Int -> Int -> Word8
payloadByte seed i j = fromIntegral ((seed + i * 37 + j * 101) `mod` 251)

encodeRecord :: Int -> Int -> BB.Builder
encodeRecord seed i =
  BB.word64LE wid <> BB.word32LE tag <> BB.byteString payload
  where
    wid = fromIntegral (seed + i * 1000003) :: Word64
    tag = fromIntegral ((seed + i) `mod` 65521) :: Word32
    payload = BS.pack [payloadByte seed i j | j <- [0 .. 31]]

-- Local bounds-checked little-endian readers.
readWord64LE :: BS.ByteString -> Int -> Word64
readWord64LE bs o
  | o + 8 > BS.length bs = error "bytestring-builder-binary: bounds"
  | otherwise =
      List.foldl' (\acc k -> acc .|. fromIntegral (BS.index bs (o + k)) `shiftL` (8 * k)) 0 [0 .. 7]

readWord32LE :: BS.ByteString -> Int -> Word32
readWord32LE bs o
  | o + 4 > BS.length bs = error "bytestring-builder-binary: bounds"
  | otherwise =
      List.foldl' (\acc k -> acc .|. fromIntegral (BS.index bs (o + k)) `shiftL` (8 * k)) 0 [0 .. 3]

recordSize :: Int
recordSize = 8 + 4 + 32

verifyRecord :: BS.ByteString -> Int -> Int -> Int -> Int
verifyRecord bs seed i base =
  if wid /= fromIntegral (seed + i * 1000003)
    then error "bytestring-builder-binary: id mismatch"
    else
      if tag /= fromIntegral ((seed + i) `mod` 65521)
        then error "bytestring-builder-binary: tag mismatch"
        else
          if payload /= BS.pack [payloadByte seed i j | j <- [0 .. 31]]
            then error "bytestring-builder-binary: payload mismatch"
            else List.foldl' (\acc k -> acc + fromIntegral (BS.index bs (base + k))) 0 [0 .. recordSize - 1]
  where
    wid = readWord64LE bs base
    tag = readWord32LE bs (base + 8)
    payload = BS.take 32 (BS.drop (base + 12) bs)

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let records = paramRecords params
  pure $ \seed -> do
    let stream = BL.toStrict (BB.toLazyByteString (mconcat [encodeRecord seed i | i <- [0 .. records - 1]]))
        !_ = BS.length stream -- force the complete encoded stream
    pure $! List.foldl' (+) 0 [verifyRecord stream seed i (i * recordSize) | i <- [0 .. records - 1]]

main :: IO ()
main = runBenchmark "bytestring-builder-binary" prepare
