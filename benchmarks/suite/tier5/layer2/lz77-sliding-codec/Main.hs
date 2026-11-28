{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family: lz77-sliding-codec (Layer 2).
-- A genuine LZ77 sliding-window compressor over deterministic seeded
-- structured pseudo-text: every iteration generates a fresh byte
-- stream from a small seeded word dictionary (heavy repetition, so
-- the window actually matches), compresses it with a hash-chained
-- longest-match search over a 4096-byte window, decompresses the
-- token stream with strict back-reference expansion, and verifies
-- the roundtrip byte-for-byte plus a bitwise CRC-32 over the original
-- versus decoded bytes. The CRC, the token census, and the saved
-- bytes fold into one deterministic checksum.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Data.ByteString as BS
import Data.Bits ((.&.), (.|.), shiftL, shiftR, xor)
import qualified Data.IntMap.Strict as IM
import Data.Word (Word8, Word32, Word64)
import Tier5Util (indexOf, readInt)

data Token = Lit !Word8 | Ref !Int !Int

windowSize :: Int
windowSize = 4096

minMatch :: Int
minMatch = 4

maxMatch :: Int
maxMatch = 258

maxChain :: Int
maxChain = 16

-- | Small seeded word dictionary: heavy reuse across the stream, so
-- the sliding window finds genuine matches at every scale. Exactly
-- 64 entries (the generator draws @rng mod 64@).
dictWords :: [String]
dictWords =
  [ "the", "and", "haskell", "compiler", "runtime", "system", "module", "function"
  , "value", "type", "class", "instance", "monad", "parser", "server", "client"
  , "cache", "queue", "stack", "token", "stream", "buffer", "offset", "window"
  , "length", "match", "literal", "block", "chunk", "table", "index", "window"
  , "alpha", "bravo", "delta", "gamma", "kappa", "lambda", "sigma", "omega"
  , "north", "south", "east", "west", "river", "forest", "desert", "mountain"
  , "planet", "comet", "orbit", "gravity", "plasma", "quasar", "nebula", "radar"
  , "engine", "piston", "turbine", "circuit", "sensor", "signal", "cable", "panel"
  ]

toWord8s :: String -> [Word8]
toWord8s [] = []
toWord8s (ch : rest) = fromIntegral (fromEnum ch) : toWord8s rest

-- | One deterministic structured pseudo-text stream of @count@
-- bytes: dictionary words separated by blanks, every eleventh word
-- terminated by a newline instead. Built with a single 'unfoldrN'
-- pass, so generation is linear with no deep intermediate spine.
genBytes :: Int -> Int -> BS.ByteString
genBytes seed count =
  let (bs, _) = BS.unfoldrN count stepGen (rngInit, 0, [])
  in bs
  where
    rngInit :: Word64
    rngInit = fromIntegral (seed `mod` 2147483648) * 2654435761 + 1

stepGen :: (Word64, Int, [Word8]) -> Maybe (Word8, (Word64, Int, [Word8]))
stepGen (rng, kw, pending) =
  case pending of
    (b : rest) -> Just (b, (rng, kw, rest))
    [] ->
      let rngNext = rng * 6364136223846793005 + 1442695040888963407
          pick = fromIntegral (rngNext `mod` 64) :: Int
          word = toWord8s (indexOf dictWords pick)
          sep = if kw `mod` 11 == 7 then [10] else [32]
          chunk = word ++ sep
      in case chunk of
           [] -> Nothing
           (b : rest) -> Just (b, (rngNext, kw + 1, rest))

-- | Three-byte hash key at position @i@ (caller guarantees @i + 2@
-- is in range).
keyAt :: BS.ByteString -> Int -> Int
keyAt buf i =
  (fromIntegral (BS.index buf i) `shiftL` 16) .|.
  (fromIntegral (BS.index buf (i + 1)) `shiftL` 8) .|.
  fromIntegral (BS.index buf (i + 2))

-- | Record position @j@ in the hash chains, keeping the most recent
-- 'maxChain' positions per key. Positions too close to the end to
-- form a key are skipped.
insertPos :: BS.ByteString -> Int -> IM.IntMap [Int] -> IM.IntMap [Int]
insertPos buf j table
  | j + 2 >= BS.length buf = table
  | otherwise =
      let key = keyAt buf j
          entry = case IM.lookup key table of
            Nothing -> [j]
            Just old -> take maxChain (j : old)
      in IM.insert key entry table

-- | Longest common prefix of the suffixes at @i@ and @j@, capped at
-- 'maxMatch' and the end of input.
matchLen :: BS.ByteString -> Int -> Int -> Int
matchLen buf i j = goML 0
  where
    total = BS.length buf
    goML :: Int -> Int
    goML l
      | l >= maxMatch = maxMatch
      | i + l >= total = l
      | BS.index buf (i + l) /= BS.index buf (j + l) = l
      | otherwise = goML (l + 1)

-- | Longest in-window candidate for position @i@: strictly-greater
-- replacement over most-recent-first chains keeps the choice
-- deterministic. Returns @(position, length)@.
bestAt :: BS.ByteString -> Int -> [Int] -> (Int, Int)
bestAt buf i cands = goBest cands i 0
  where
    goBest :: [Int] -> Int -> Int -> (Int, Int)
    goBest [] bestPos bestLen = (bestPos, bestLen)
    goBest (cand : rest) bestPos bestLen
      | cand < i - windowSize = goBest rest bestPos bestLen
      | otherwise =
          let l = matchLen buf i cand
          in if l > bestLen
             then goBest rest cand l
             else goBest rest bestPos bestLen

-- | Greedy LZ77 compressor: longest in-window match of at least
-- 'minMatch' bytes becomes a @(offset, length)@ reference, otherwise
-- the byte is a literal. Skipped positions still enter the chains
-- so later matches can point into them.
compress :: BS.ByteString -> [Token]
compress buf = goComp 0 IM.empty []
  where
    total = BS.length buf
    goComp :: Int -> IM.IntMap [Int] -> [Token] -> [Token]
    goComp i table acc
      | i >= total = reverse acc
      | i + 2 >= total =
          goComp (i + 1) (insertPos buf i table) (Lit (BS.index buf i) : acc)
      | otherwise =
          let cands = case IM.lookup (keyAt buf i) table of
                Nothing -> []
                Just ps -> ps
              (bestPos, bestLen) = bestAt buf i cands
          in if bestLen >= minMatch
             then
               let tableNext = insertRange i (i + bestLen) table
               in goComp (i + bestLen) tableNext (Ref (i - bestPos) bestLen : acc)
             else goComp (i + 1) (insertPos buf i table) (Lit (BS.index buf i) : acc)
    insertRange :: Int -> Int -> IM.IntMap [Int] -> IM.IntMap [Int]
    insertRange j end table
      | j >= end = table
      | otherwise = insertRange (j + 1) end (insertPos buf j table)

-- | Strict back-reference expansion into a position table, then
-- materialised in order. Overlapping matches work because each
-- copied byte is inserted before the next is read.
decompress :: [Token] -> BS.ByteString
decompress toks = materialize (expandToks toks 0 IM.empty)

expandToks :: [Token] -> Int -> IM.IntMap Word8 -> IM.IntMap Word8
expandToks [] _ table = table
expandToks (Lit w : rest) pos table = expandToks rest (pos + 1) (IM.insert pos w table)
expandToks (Ref off ln : rest) pos table =
  expandToks rest (pos + ln) (copyMatch pos off ln table)

copyMatch :: Int -> Int -> Int -> IM.IntMap Word8 -> IM.IntMap Word8
copyMatch pos off ln table
  | ln <= 0 = table
  | otherwise =
      case IM.lookup (pos - off) table of
        Nothing -> error "lz77-sliding-codec: match reaches beyond decoded prefix"
        Just w -> copyMatch (pos + 1) off (ln - 1) (IM.insert pos w table)

materialize :: IM.IntMap Word8 -> BS.ByteString
materialize table = BS.pack (goMat 0 (IM.size table))
  where
    goMat :: Int -> Int -> [Word8]
    goMat i total
      | i >= total = []
      | otherwise =
          case IM.lookup i table of
            Nothing -> error "lz77-sliding-codec: sparse decode table"
            Just w -> w : goMat (i + 1) total

-- | Bitwise CRC-32 (IEEE polynomial) over the stream.
crc32 :: BS.ByteString -> Word64
crc32 buf = fromIntegral (xor (goCrc 0 0xFFFFFFFF) 0xFFFFFFFF)
  where
    total = BS.length buf
    goCrc :: Int -> Word32 -> Word32
    goCrc i c
      | i >= total = c
      | otherwise = goCrc (i + 1) (crcByte c (BS.index buf i))
    crcByte :: Word32 -> Word8 -> Word32
    crcByte acc w = goBits 8 (xor acc (fromIntegral w))
    goBits :: Int -> Word32 -> Word32
    goBits 0 x = x
    goBits k x =
      if x .&. 1 == 1
      then goBits (k - 1) (xor (shiftR x 1) 0xEDB88320)
      else goBits (k - 1) (shiftR x 1)

-- | Token census: @(tokens, references, savedBytes)@.
tokenStats :: [Token] -> (Int, Int, Int)
tokenStats toks = goStat toks 0 0 0
  where
    goStat :: [Token] -> Int -> Int -> Int -> (Int, Int, Int)
    goStat [] nTok nRef saved = (nTok, nRef, saved)
    goStat (Lit _ : rest) nTok nRef saved = goStat rest (nTok + 1) nRef saved
    goStat (Ref _ ln : rest) nTok nRef saved = goStat rest (nTok + 1) (nRef + 1) (saved + ln)

kernel :: Int -> String -> Int -> Int
kernel nKB variant seed
  | nKB < 1 = error "lz77-sliding-codec: kilobytes must be >= 1"
  | nKB > 4096 = error "lz77-sliding-codec: kilobytes must be <= 4096"
  | variant /= "default" = error ("lz77-sliding-codec: unknown variant: " ++ variant)
  | otherwise =
      let original = genBytes seed (nKB * 1024)
          toks = compress original
          decoded = decompress toks
          crcOrig = crc32 original
          crcDec = crc32 decoded
          (nTok, nRef, saved) = tokenStats toks
      in if decoded /= original
         then error "lz77-sliding-codec: roundtrip mismatch"
         else if crcOrig /= crcDec
              then error "lz77-sliding-codec: CRC mismatch"
              else fromIntegral (maskResult (mix (mix (mix (fromIntegral crcOrig) nTok) nRef) saved))

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nKB = getParam params "kilobytes" 512 32
      variant = case lookup "variant" (pExtra params) of
        Just v -> v
        Nothing -> "default"
      !_ = (nKB, variant)
  pure (\seed -> pure $! kernel nKB variant seed)

main :: IO ()
main = runBenchmark "lz77-sliding-codec" prepare
