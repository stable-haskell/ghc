-- SPDX-License-Identifier: Apache-2.0
module VecByteArrayScalarModel (model, laneBits, rawLanes) where
import Data.Bits
import Data.Word

-- Native scalar byte-codec model: no vector types or vector primops.
motif :: [Int]
motif = [1, 0, 0, 0, 0, 0, 240, 127, 0, 0, 0, 0, 0, 0, 0, 128, 1, 0, 128, 127, 0, 0, 0, 128, 69, 35, 193, 255, 0, 0, 0, 0, 188, 154, 120, 86, 52, 18, 248, 255, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0]

sourceByte :: Int -> Int -> Int
sourceByte seed i = let p = i `mod` 64 in
  if p < length motif then motif !! p else (i * 37 + seed) .&. 255

-- Exposes raw lane words for inspecting FP payloads without Float/Double.
laneBits :: Int -> [Int] -> [Word64]
laneBits laneBytes bytes = case bytes of
  [] -> []
  _ -> let (lane, rest) = splitAt laneBytes bytes
       in foldr (\byte acc -> fromIntegral byte + acc * 256) 0 lane : laneBits laneBytes rest

rawLanes :: Int -> Int -> Int -> Bool -> [Word64]
rawLanes shape laneBytes lanes scalarIndexed =
  let width = laneBytes * lanes
      base = if scalarIndexed then laneBytes else width
      source = map (sourceByte (shape + 11)) [0 .. width * 3 - 1]
  in laneBits laneBytes (take width (drop base source))

model :: Int -> Int -> Int -> Int
model shape laneBytes lanes =
  let width = laneBytes * lanes
      size = width * 3
      source = map (sourceByte (shape + 11)) [0 .. size - 1]
      ordinary = take width (drop width source)
      scalar = take width (drop laneBytes source)
      store offset value target = take offset target ++ value ++ drop (offset + width) target
      weighted = sum . zipWith (*) [1 .. size]
      a = store width ordinary (replicate size 0)
      b = store laneBytes scalar a
      c = store (2 * width) ordinary b
      d = store (2 * laneBytes) scalar c
  in weighted a + 3 * weighted b + 5 * weighted c + 7 * weighted d
