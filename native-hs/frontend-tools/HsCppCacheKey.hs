{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Transitive include-SHA256 cache key for the in-process HS-CPP stage.
--
-- The key covers everything that can change the preprocessed output:
-- a module version tag, the effective macro environment (sorted), the
-- top-level source bytes, and the bytes of every transitively reachable
-- header (sorted by resolved path, each hashed once).  Editing any
-- header, adding or removing one, or changing @-D@\/@-U@ flags changes
-- the key; reordering flags with the same effective environment does not.
--
-- SHA-256 is implemented in pure Haskell (@base@ + @bytestring@ only)
-- so the key computation itself needs no subprocess, no temp file and
-- no native crypto library.  The implementation is validated against
-- @shasum -a 256@ over the differential corpus fixtures.
--
-- Pinned toolchain: GHC 9.14 (@-package base -package bytestring@ only).
--
-- See Note [B3 Frontend Tools Perf] in FrontendProducer.
module HsCppCacheKey
  ( -- * Cache key
    cppCacheKey
  , CppKeyEnv (..)
    -- * Pure SHA-256 (validated against @shasum -a 256@)
  , sha256Hex
  , sha256Bytes
  , bytesToHex
  ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as Builder
import Data.ByteString (ByteString)
import Data.Bits (xor, rotateR, shiftR, (.&.), complement)
import Data.List (sortOn)
import Data.Word (Word32, Word8)

-- | Everything that feeds the cache key.
data CppKeyEnv = CppKeyEnv
  { keyDefines :: ![(String, String)]
    -- ^ Effective defines, @(name, body)@.
  , keyUndefs :: ![String]
    -- ^ Effective undefs.
  , keyIncDirs :: ![String]
    -- ^ Include search directories (order matters).
  , keySource :: !ByteString
    -- ^ Top-level source bytes.
  , keyHeaders :: ![(FilePath, ByteString)]
    -- ^ Transitively reachable headers: resolved path + bytes.
  } deriving (Eq, Show)

-- | Version tag: bump whenever 'NativeHsCpp' output semantics change.
-- @/2@: long blank-run resync markers and false-@#elif@ taken-tracking
-- (Lane 16); earlier output is not interchangeable with the new output.
keyVersion :: ByteString
keyVersion = "native-hs-cpp-cachekey/2"

-- | Compute the cache key as 64 lowercase hex characters.
--
-- B3: the canonical bytes are emitted through one 'Builder' in a
-- single pass with a single final copy instead of the 'B.concat'\/
-- 'B.append'\/'B.intercalate' chain that re-copied the prefixes at
-- every separator. Byte-identical output: separators stay single
-- bytes and per-character encoding still truncates 'fromEnum' to one
-- byte exactly like the old 'B.pack . map' packing.
cppCacheKey :: CppKeyEnv -> String
cppCacheKey env = bytesToHex (sha256Bytes canonical)
  where
    canonical = B.toStrict (Builder.toLazyByteString canonicalBuilder)
    canonicalBuilder =
      Builder.byteString keyVersion <> Builder.char8 '\0'
        <> encPairs (sortOn fst (keyDefines env)) <> Builder.char8 '\0'
        <> encStrs (sortOn id (keyUndefs env)) <> Builder.char8 '\0'
        <> encStrs (keyIncDirs env) <> Builder.char8 '\0'
        <> encLen (keySource env) <> Builder.byteString (keySource env)
        <> Builder.char8 '\0'
        <> encHeaders (sortOn fst (keyHeaders env))
    encPairs xs = case xs of
      [] -> mempty
      (first : rest) ->
        encPair first <> foldMap (\pair -> Builder.char8 '\1' <> encPair pair) rest
      where
        encPair (a, b) = encUtf8 a <> Builder.char8 '\2' <> encUtf8 b
    encStrs xs = case xs of
      [] -> mempty
      (first : rest) ->
        encUtf8 first <> foldMap (\s -> Builder.char8 '\1' <> encUtf8 s) rest
    encUtf8 = foldMap (\c -> Builder.word8 (fromIntegral (fromEnum c)))
    encLen bs = encUtf8 (show (B.length bs)) <> Builder.char8 '\3'
    encHeaders hs = case hs of
      [] -> mempty
      (first : rest) ->
        encHeader first <> foldMap (\h -> Builder.char8 '\4' <> encHeader h) rest
      where
        encHeader (p, b) =
          encUtf8 p <> Builder.char8 '\2' <> encLen b <> Builder.byteString b

-- | B3: right-nested difference-list rendering instead of
-- 'concatMap' over two-character segments.
bytesToHex :: ByteString -> String
bytesToHex bs = B.foldr step id bs []
  where
    step w rest = (hexDig (w `quot` 16) :) . (hexDig (w `rem` 16) :) . rest
    hexDig n
      | n < 10 = toEnum (fromEnum '0' + fromIntegral n)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral n - 10)

-- ---------------------------------------------------------------------------
-- Pure SHA-256 (FIPS 180-4).
-- ---------------------------------------------------------------------------

-- | SHA-256 digest of the input, 32 bytes.
sha256Bytes :: ByteString -> ByteString
sha256Bytes msg = B.pack (finalH >>= wordToBytes)
  where
    ml = fromIntegral (B.length msg) * 8 :: Integer
    padded = padMessage msg ml
    blocks = chunksOf 64 padded
    -- B3: strict recursion so the eight working variables never build
    -- a block-length thunk chain (no bare 'foldl'').
    finalH = compressAll h0 blocks
    -- Total: explicit strict recursion over blocks.
    compressAll :: [Word32] -> [ByteString] -> [Word32]
    compressAll !h [] = h
    compressAll !h (blk : blks) = compressAll (compress h blk) blks

-- | SHA-256 digest rendered as 64 lowercase hex characters.
sha256Hex :: ByteString -> String
sha256Hex = bytesToHex . sha256Bytes

h0 :: [Word32]
h0 =
  [ 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

kTable :: [Word32]
kTable =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5
  , 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc
  , 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7
  , 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3
  , 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5
  , 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

padMessage :: ByteString -> Integer -> ByteString
padMessage msg ml =
  let len = B.length msg
      -- 0x80 then zeros until length ≡ 56 (mod 64), then 8-byte big-endian length.
      withOne = B.snoc msg 0x80
      zeroCount = (56 - (len + 1) `mod` 64) `mod` 64
      zeros = B.replicate zeroCount 0
  -- B3: one 'B.concat' allocation instead of two chained 'B.append'
  -- copies of the message.
  in B.concat [withOne, zeros, lenBytes ml]

lenBytes :: Integer -> ByteString
lenBytes ml = B.pack [fromIntegral ((ml `div` (256 ^ i)) `mod` 256) | i <- ([7, 6 .. 0] :: [Int])]

chunksOf :: Int -> ByteString -> [ByteString]
chunksOf n bs
  | B.null bs = []
  | otherwise =
      let (h, t) = B.splitAt n bs
      in h : chunksOf n t

wordToBytes :: Word32 -> [Word8]
wordToBytes w =
  [ fromIntegral ((w `shiftR` 24) .&. 0xff)
  , fromIntegral ((w `shiftR` 16) .&. 0xff)
  , fromIntegral ((w `shiftR` 8) .&. 0xff)
  , fromIntegral (w .&. 0xff)
  ]

bytesToWord :: [Word8] -> Word32
bytesToWord [a, b, c, d] =
  fromIntegral a * 0x1000000
    + fromIntegral b * 0x10000
    + fromIntegral c * 0x100
    + fromIntegral d
bytesToWord _ = 0

compress :: [Word32] -> ByteString -> [Word32]
compress [a0, b0, c0, d0, e0, f0, g0, h0v] blk =
  let ws = extendSchedule (map bytesToWord (map B.unpack (chunksOf 4 blk)))
      (a, b, c, d, e, f, g, h) =
        runRounds (a0, b0, c0, d0, e0, f0, g0, h0v) (zip kTable ws)
      -- Total: explicit strict recursion over rounds (no bare 'foldl'').
      runRounds :: (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
                -> [(Word32, Word32)]
                -> (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
      runRounds !st [] = st
      runRounds !st (kw : rest) = runRounds (roundFn st kw) rest
  in [a0 + a, b0 + b, c0 + c, d0 + d, e0 + e, f0 + f, g0 + g, h0v + h]
compress hs _ = hs

-- | Message schedule: extend 16 words to 64.
--
-- B3: one strict left fold over the 48 extension indices carries the
-- schedule prefix reversed (O(1) cons per word, no '(++)' snoc) with
-- each new word forced before it is consed, so no thunk chain
-- survives the pass. Indexing walks the same total order as the
-- reference recurrence, and out-of-range reads stay total (0), so the
-- 64 words are identical. The schedule is constant-bounded (64
-- words); the input-size-dependent passes (padding, chunking,
-- compression over blocks, canonical encoding) are all single-pass.
extendSchedule :: [Word32] -> [Word32]
extendSchedule w16 =
  reverse (buildRev (reverse w16) [16 .. 63])
  where
    -- Total: explicit strict recursion over indices (no bare 'foldl'').
    buildRev :: [Word32] -> [Int] -> [Word32]
    buildRev !racc [] = racc
    buildRev !racc (i : is) =
      let get j = indexRev racc (i - 1 - j)
          older = get (i - 15)
          recent = get (i - 2)
          s0 = rotateR older 7
            `xor` rotateR older 18
            `xor` (older `shiftR` 3)
          s1 = rotateR recent 17
            `xor` rotateR recent 19
            `xor` (recent `shiftR` 10)
          w = get (i - 16) + s0 + get (i - 7) + s1
      in w `seq` buildRev (w : racc) is
    indexRev xs n = case drop n xs of
      (w : _) -> w
      [] -> 0

roundFn
  :: (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
  -> (Word32, Word32)
  -> (Word32, Word32, Word32, Word32, Word32, Word32, Word32, Word32)
roundFn (a, b, c, d, e, f, g, h) (k, w) =
  let s1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
      ch = (e .&. f) `xor` (complement e .&. g)
      t1 = h + s1 + ch + k + w
      s0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
      mj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
      t2 = s0 + mj
  in (t1 + t2, a, b, c, d + t1, e, f, g)
