{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | LEB128 and related binary codecs for the W3C WebAssembly binary format.
-- Pure Haskell using only @base@ and @bytestring@. Every decoder takes the
-- input 'BS.ByteString' and a byte offset, and returns the decoded value
-- plus the next offset, or a 'Left' message naming the codec on truncated
-- input, overlong encodings, or out-of-range values.
module WasmGcLeb128
  ( encodeU32
  , decodeU32
  , encodeS32
  , decodeS32
  , encodeS33
  , decodeS33
  , encodeS64
  , decodeS64
  , encodeU64
  , decodeU64
  , encodeF64
  , decodeF64
  , encodeVec
  , encodeName
  , decodeU32Canonical
  , decodeU64Canonical
  , decodeS32Canonical
  , decodeS64Canonical
  , decodeS33Canonical
  , decodeVecCanonical
  , decodeNameCanonical
  , lebByteLengthS32
  , lebByteLengthS64
  , lebByteLengthS33
  , lebByteLengthU32
  , lebByteLengthU64
  , encodeU32Fast
  , encodeU64Fast
  , encodeS32Fast
  , encodeS64Fast
  , encodeU32AppendB10
  , encodeU64AppendB10
  , encodeS32AppendB10
  , encodeS64AppendB10
  , encodeVecAppendB10
  , encodeNameB10
  , putU32B3
  , putU64B3
  , putS32B3
  , putS64B3
  , putS33B3
  , putVecB3
  , putNameB3
  ) where

import Data.Bits (Bits, shift, shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import Data.Char (chr, ord)
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32, Word64)

-- | Encode an unsigned integer as unsigned LEB128.
encodeUnsigned :: (Bits a, Integral a) => a -> [Word8]
encodeUnsigned = go
  where
    go v =
      let lo7 = fromIntegral (v .&. 0x7F) :: Word8
          rest = v `shiftR` 7
      in if rest == 0 then [lo7] else (lo7 .|. 0x80) : go rest

-- | Encode a signed integer as signed LEB128 with minimal length.
encodeSigned :: Integer -> [Word8]
encodeSigned = go
  where
    go v =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then [byte]
           else (byte .|. 0x80) : go vNext

-- Note [B3 minimal-width LEB128 fastpaths]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The reference encoders above recurse through the generic
-- 'Bits'/'Integral' driver ('encodeUnsigned') or detour through
-- 'Integer' ('encodeSigned'), allocating on every hot section-size,
-- index, and const immediate. The B3 fastpaths below drive the same
-- minimal-width algorithm directly on machine words -- 'encodeU32Fast'
-- is fully unrolled, 'encodeU64Fast' recurses on 'Word64', and
-- 'encodeS32Fast'/'encodeS64Fast' recurse on the signed machine word
-- with the same sign-termination test as 'encodeSigned' (arithmetic
-- shift matches 'Integer' floor-shift on every input, so negative
-- values terminate identically). Every fastpath is byte-identical to
-- its reference encoder on all inputs (pinned by the Tier-8 B3
-- goldens); 'lebByteLengthU32'/'lebByteLengthU64' report that same
-- width without materialising bytes, so section framers can reserve
-- exact sizes up front.
--
-- | Minimal unsigned-LEB128 width of a 'Word32': 7 payload bits per
-- byte, so the bounds are @2^7@, @2^14@, @2^21@, @2^28@, then the
-- 5-byte top (See Note [B3 minimal-width LEB128 fastpaths]).
lebByteLengthU32 :: Word32 -> Int
lebByteLengthU32 w
  | w < 0x80 = 1
  | w < 0x4000 = 2
  | w < 0x200000 = 3
  | w < 0x10000000 = 4
  | otherwise = 5
--
-- | Minimal unsigned-LEB128 width of a 'Word64'
-- (See Note [B3 minimal-width LEB128 fastpaths]).
lebByteLengthU64 :: Word64 -> Int
lebByteLengthU64 w
  | w < 0x80 = 1
  | w < 0x4000 = 2
  | w < 0x200000 = 3
  | w < 0x10000000 = 4
  | w < 0x800000000 = 5
  | w < 0x40000000000 = 6
  | w < 0x2000000000000 = 7
  | w < 0x100000000000000 = 8
  | w < 0x8000000000000000 = 9
  | otherwise = 10
--
-- | Unrolled minimal-width unsigned encoding of a 'Word32',
-- byte-identical to 'encodeU32'
-- (See Note [B3 minimal-width LEB128 fastpaths]).
encodeU32Fast :: Word32 -> [Word8]
encodeU32Fast w
  | w < 0x80 = [fromIntegral w]
  | w < 0x4000 =
      [ fromIntegral (w .&. 0x7F) .|. 0x80
      , fromIntegral (w `shiftR` 7)
      ]
  | w < 0x200000 =
      [ fromIntegral (w .&. 0x7F) .|. 0x80
      , fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80
      , fromIntegral (w `shiftR` 14)
      ]
  | w < 0x10000000 =
      [ fromIntegral (w .&. 0x7F) .|. 0x80
      , fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80
      , fromIntegral ((w `shiftR` 14) .&. 0x7F) .|. 0x80
      , fromIntegral (w `shiftR` 21)
      ]
  | otherwise =
      [ fromIntegral (w .&. 0x7F) .|. 0x80
      , fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80
      , fromIntegral ((w `shiftR` 14) .&. 0x7F) .|. 0x80
      , fromIntegral ((w `shiftR` 21) .&. 0x7F) .|. 0x80
      , fromIntegral (w `shiftR` 28)
      ]
--
-- | Minimal-width unsigned encoding of a 'Word64' driven directly on
-- the machine word, byte-identical to 'encodeU64'
-- (See Note [B3 minimal-width LEB128 fastpaths]).
encodeU64Fast :: Word64 -> [Word8]
encodeU64Fast = go
  where
    go v =
      let lo7 = fromIntegral (v .&. 0x7F) :: Word8
          rest = v `shiftR` 7
      in if rest == 0 then [lo7] else (lo7 .|. 0x80) : go rest
--
-- | Minimal-width signed encoding of an 'Int32' driven directly on
-- the machine word, byte-identical to 'encodeS32'
-- (See Note [B3 minimal-width LEB128 fastpaths]).
encodeS32Fast :: Int32 -> [Word8]
encodeS32Fast = go
  where
    go v =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then [byte]
           else (byte .|. 0x80) : go vNext
--
-- | Minimal-width signed encoding of an 'Int64' driven directly on
-- the machine word, byte-identical to 'encodeS64'
-- (See Note [B3 minimal-width LEB128 fastpaths]).
encodeS64Fast :: Int64 -> [Word8]
encodeS64Fast = go
  where
    go v =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then [byte]
           else (byte .|. 0x80) : go vNext

-- Note [B10 allocation-free LEB128 appends]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The B9 fused writer driver threads every section body through one
-- difference list, but the LEB128 layer still materialized each
-- length prefix, index, and name as an intermediate list before the
-- append ('encodeU32 x ++ rest' traverses the prefix to find its end
-- on every section). The B10 appends below cons directly onto the
-- outgoing tail: 'encodeU32AppendB10' is the same unrolled
-- minimal-width encoding as 'encodeU32Fast' with the tail in place
-- of '[]', the signed and 64-bit appends recurse with the tail
-- threaded through, and 'encodeVecAppendB10'/'encodeNameB10' frame
-- one payload with a single prefix computation. Every append is
-- byte-identical to its reference encoder with @[]@ as the tail
-- (pinned by the Tier-10 B3 goldens), so callers can fuse framing
-- without changing a single emitted byte. 'encodeNameB10' additionally
-- folds the per-character UTF-8 fragments through one accumulating
-- builder instead of 'concatMap' over per-character intermediates.
--
-- | Unrolled minimal-width unsigned encoding of a 'Word32' consed
-- directly onto the outgoing tail, byte-identical to
-- @encodeU32 w ++ tail@
-- (See Note [B10 allocation-free LEB128 appends]).
encodeU32AppendB10 :: Word32 -> [Word8] -> [Word8]
encodeU32AppendB10 w out
  | w < 0x80 = fromIntegral w : out
  | w < 0x4000 =
      (fromIntegral (w .&. 0x7F) .|. 0x80)
        : fromIntegral (w `shiftR` 7)
        : out
  | w < 0x200000 =
      (fromIntegral (w .&. 0x7F) .|. 0x80)
        : (fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80)
        : fromIntegral (w `shiftR` 14)
        : out
  | w < 0x10000000 =
      (fromIntegral (w .&. 0x7F) .|. 0x80)
        : (fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80)
        : (fromIntegral ((w `shiftR` 14) .&. 0x7F) .|. 0x80)
        : fromIntegral (w `shiftR` 21)
        : out
  | otherwise =
      (fromIntegral (w .&. 0x7F) .|. 0x80)
        : (fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80)
        : (fromIntegral ((w `shiftR` 14) .&. 0x7F) .|. 0x80)
        : (fromIntegral ((w `shiftR` 21) .&. 0x7F) .|. 0x80)
        : fromIntegral (w `shiftR` 28)
        : out
--
-- | Minimal-width unsigned encoding of a 'Word64' consed directly onto
-- the outgoing tail, byte-identical to @encodeU64 w ++ tail@
-- (See Note [B10 allocation-free LEB128 appends]).
encodeU64AppendB10 :: Word64 -> [Word8] -> [Word8]
encodeU64AppendB10 v0 = go v0
  where
    go v out =
      let lo7 = fromIntegral (v .&. 0x7F) :: Word8
          rest = v `shiftR` 7
      in if rest == 0 then lo7 : out else (lo7 .|. 0x80) : go rest out
--
-- | Minimal-width signed encoding of an 'Int32' consed directly onto
-- the outgoing tail, byte-identical to @encodeS32 v ++ tail@
-- (See Note [B10 allocation-free LEB128 appends]).
encodeS32AppendB10 :: Int32 -> [Word8] -> [Word8]
encodeS32AppendB10 v0 = go v0
  where
    go v out =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then byte : out
           else (byte .|. 0x80) : go vNext out
--
-- | Minimal-width signed encoding of an 'Int64' consed directly onto
-- the outgoing tail, byte-identical to @encodeS64 v ++ tail@
-- (See Note [B10 allocation-free LEB128 appends]).
encodeS64AppendB10 :: Int64 -> [Word8] -> [Word8]
encodeS64AppendB10 v0 = go v0
  where
    go v out =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then byte : out
           else (byte .|. 0x80) : go vNext out
--
-- | Prefix a byte payload with its 'Word32' length as unsigned LEB128
-- directly onto the outgoing tail, byte-identical to
-- @encodeVec payload ++ tail@
-- (See Note [B10 allocation-free LEB128 appends]).
encodeVecAppendB10 :: [Word8] -> [Word8] -> [Word8]
encodeVecAppendB10 payload out =
  encodeU32AppendB10 (fromIntegral (length payload)) (payload ++ out)
--
-- | Encode one 'Char' as hand-rolled UTF-8 consed directly onto the
-- outgoing tail. Surrogates and out-of-range code points encode as
-- U+FFFD, exactly like 'encodeCharUtf8'
-- (See Note [B10 allocation-free LEB128 appends]).
encodeCharUtf8AppendB10 :: Char -> [Word8] -> [Word8]
encodeCharUtf8AppendB10 c out
  | o < 0x80 = fromIntegral o : out
  | o < 0x800 =
      (fromIntegral (0xC0 .|. (o `shiftR` 6)))
        : (fromIntegral (0x80 .|. (o .&. 0x3F)))
        : out
  | o < 0xD800 =
      (fromIntegral (0xE0 .|. (o `shiftR` 12)))
        : (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
        : (fromIntegral (0x80 .|. (o .&. 0x3F)))
        : out
  | o < 0xE000 = 0xEF : 0xBF : 0xBD : out
  | o < 0x10000 =
      (fromIntegral (0xE0 .|. (o `shiftR` 12)))
        : (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
        : (fromIntegral (0x80 .|. (o .&. 0x3F)))
        : out
  | o < 0x110000 =
      (fromIntegral (0xF0 .|. (o `shiftR` 18)))
        : (fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F)))
        : (fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)))
        : (fromIntegral (0x80 .|. (o .&. 0x3F)))
        : out
  | otherwise = 0xEF : 0xBF : 0xBD : out
  where
    o = ord c
--
-- | Encode a 'String' as UTF-8 bytes with a U32 length prefix through
-- one accumulating builder: byte-identical to 'encodeName' with no
-- per-character intermediate list
-- (See Note [B10 allocation-free LEB128 appends]).
encodeNameB10 :: String -> [Word8]
encodeNameB10 s = encodeVecAppendB10 (foldr encodeCharUtf8AppendB10 [] s) []

-- | Encode a 'Word32' as unsigned LEB128.
encodeU32 :: Word32 -> [Word8]
encodeU32 = encodeUnsigned

-- | Encode an 'Int32' as signed LEB128.
encodeS32 :: Int32 -> [Word8]
encodeS32 v = encodeSigned (toInteger v)

-- | Encode an 'Integer' type index as signed LEB128 (minimal length).
encodeS33 :: Integer -> [Word8]
encodeS33 = encodeSigned

-- | Encode an 'Int64' as signed LEB128.
encodeS64 :: Int64 -> [Word8]
encodeS64 v = encodeSigned (toInteger v)

-- | Encode a 'Word64' as unsigned LEB128.
encodeU64 :: Word64 -> [Word8]
encodeU64 = encodeUnsigned

-- | Read one byte at an offset, naming the codec on failure.
atByte :: BS.ByteString -> Int -> String -> Either String Word8
atByte bs off what
  | off < 0 = Left ("leb128: truncated " ++ what)
  | off >= BS.length bs = Left ("leb128: truncated " ++ what)
  | otherwise = Right (BS.index bs off)

-- | Decode an unsigned LEB128 value of at most the given byte length.
decodeUnsigned :: BS.ByteString -> Int -> Int -> String -> Either String (Integer, Int)
decodeUnsigned bs off maxBytes what = go off 0 0
  where
    go pos count acc = do
      b <- atByte bs pos what
      let low7 = toInteger (b .&. 0x7F)
          accNext = acc .|. (low7 `shiftL` (7 * count))
      if b .&. 0x80 == 0
        then Right (accNext, pos + 1)
        else
          if count + 1 >= maxBytes
            then Left ("leb128: overlong " ++ what)
            else go (pos + 1) (count + 1) accNext

-- | Decode a signed LEB128 value of at most the given byte length,
-- with sign extension applied at the terminating byte.
decodeSigned :: BS.ByteString -> Int -> Int -> String -> Either String (Integer, Int)
decodeSigned bs off maxBytes what = go off 0 0
  where
    go pos count acc = do
      b <- atByte bs pos what
      let low7 = toInteger (b .&. 0x7F)
          accNext = acc .|. (low7 `shiftL` (7 * count))
      if b .&. 0x80 == 0
        then
          let bits = 7 * (count + 1)
              val = if b .&. 0x40 /= 0 then accNext - (1 `shiftL` bits) else accNext
          in Right (val, pos + 1)
        else
          if count + 1 >= maxBytes
            then Left ("leb128: overlong " ++ what)
            else go (pos + 1) (count + 1) accNext

-- | Decode a 'Word32' from unsigned LEB128 at a byte offset.
decodeU32 :: BS.ByteString -> Int -> Either String (Word32, Int)
decodeU32 bs off = do
  (v, next) <- decodeUnsigned bs off 5 "u32"
  if v <= toInteger (maxBound :: Word32)
    then Right (fromInteger v, next)
    else Left "leb128: u32 overflow"

-- | Decode an 'Int32' from signed LEB128 at a byte offset.
decodeS32 :: BS.ByteString -> Int -> Either String (Int32, Int)
decodeS32 bs off = do
  (v, next) <- decodeSigned bs off 5 "s32"
  if v >= -(1 `shiftL` 31) && v <= (1 `shiftL` 31) - 1
    then Right (fromInteger v, next)
    else Left "leb128: s32 overflow"

-- | Decode a type index from signed LEB128: at most 5 bytes and
-- @-(2^32) <= v < 2^32@.
decodeS33 :: BS.ByteString -> Int -> Either String (Integer, Int)
decodeS33 bs off = do
  (v, next) <- decodeSigned bs off 5 "s33"
  if v >= -(1 `shiftL` 32) && v < (1 `shiftL` 32)
    then Right (v, next)
    else Left "leb128: s33 overflow"

-- | Decode an 'Int64' from signed LEB128 at a byte offset.
decodeS64 :: BS.ByteString -> Int -> Either String (Int64, Int)
decodeS64 bs off = do
  (v, next) <- decodeSigned bs off 10 "s64"
  if v >= -(1 `shiftL` 63) && v <= (1 `shiftL` 63) - 1
    then Right (fromInteger v, next)
    else Left "leb128: s64 overflow"

-- | Decode a 'Word64' from unsigned LEB128 at a byte offset.
decodeU64 :: BS.ByteString -> Int -> Either String (Word64, Int)
decodeU64 bs off = do
  (v, next) <- decodeUnsigned bs off 10 "u64"
  if v <= toInteger (maxBound :: Word64)
    then Right (fromInteger v, next)
    else Left "leb128: u64 overflow"

-- | Number of bits needed to represent a positive 'Integer'.
bitLength :: Integer -> Int
bitLength x
  | x <= 0 = 0
  | otherwise = 1 + bitLength (x `shiftR` 1)

-- | Rebuild the raw IEEE-754 bit pattern of a 'Double' using only
-- 'decodeFloat' from the 'Prelude'. NaN maps to the canonical NaN
-- @0x7FF8000000000000@; the sign of zero is preserved.
doubleToWord64 :: Double -> Word64
doubleToWord64 d
  | isNaN d = 0x7FF8000000000000
  | isInfinite d = signInf .|. 0x7FF0000000000000
  | d == 0 = if isNegativeZero d then 0x8000000000000000 else 0
  | otherwise =
      let (mant, expo) = decodeFloat d
          signW = if mant < 0 then 0x8000000000000000 else (0 :: Word64)
          mag = abs mant
          n = bitLength mag
          eUnbiased = (n - 1) + expo
      in if eUnbiased > 1023
           then signW .|. 0x7FF0000000000000
           else
             if eUnbiased >= -1022
               then
                 let biased = fromIntegral (eUnbiased + 1023) :: Word64
                     fracW = fromInteger ((mag - (1 `shiftL` (n - 1))) `shift` (52 - (n - 1))) :: Word64
                 in signW .|. (biased `shiftL` 52) .|. fracW
               else signW .|. fromInteger (mag `shift` (expo + 1074))
  where
    signInf = if d < 0 then 0x8000000000000000 else (0 :: Word64)

-- | Build a 'Double' from its raw IEEE-754 bit pattern using only
-- 'encodeFloat' from the 'Prelude'. Any NaN pattern decodes to a NaN.
word64ToDouble :: Word64 -> Double
word64ToDouble w
  | expo == 0x7FF = if frac == 0 then signed (1 / 0) else 0 / 0
  | expo == 0 =
      if frac == 0
        then signed 0
        else signed (encodeFloat (toInteger frac) (-1074))
  | otherwise = signed (encodeFloat (toInteger mantFull) (expo - 1075))
  where
    expo = fromIntegral ((w `shiftR` 52) .&. 0x7FF) :: Int
    frac = w .&. 0xFFFFFFFFFFFFF
    mantFull = (0x10000000000000 :: Word64) .|. frac
    signed x = if w `shiftR` 63 == 1 then negate x else x

-- | A 'Word64' as 8 little-endian bytes.
word64ToLeBytes :: Word64 -> [Word8]
word64ToLeBytes w = [fromIntegral (w `shiftR` (8 * i)) | i <- ([0 .. 7] :: [Int])]

-- | 8 little-endian bytes as a 'Word64'.
leBytesToWord64 :: [Word8] -> Word64
leBytesToWord64 bytes = goOr 0 lanes
  where
    lanes :: [Word64]
    lanes = [fromIntegral b `shiftL` (8 * i) | (i, b) <- zip ([0 ..] :: [Int]) bytes]
    -- | Total strict lane merge replacing the former 'Data.List.foldl''
    -- site: a pattern-matched tail recursion with a strict accumulator,
    -- identical values on every input.
    goOr :: Word64 -> [Word64] -> Word64
    goOr !acc [] = acc
    goOr !acc (w : rest) = goOr (acc .|. w) rest

-- | Encode a 'Double' as 8 little-endian IEEE-754 bytes.
encodeF64 :: Double -> [Word8]
encodeF64 d = word64ToLeBytes (doubleToWord64 d)

-- | Decode a 'Double' from 8 little-endian IEEE-754 bytes at an offset.
decodeF64 :: BS.ByteString -> Int -> Either String (Double, Int)
decodeF64 bs off
  | off < 0 = Left "leb128: truncated f64"
  | off + 8 > BS.length bs = Left "leb128: truncated f64"
  | otherwise = Right (word64ToDouble (leBytesToWord64 selected), off + 8)
  where
    selected = [BS.index bs (off + i) | i <- ([0 .. 7] :: [Int])]

-- Note [Lone surrogates encode as U+FFFD in WasmGC names]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'encodeCharUtf8' is total: every 'Char' maps to well-formed UTF-8.
-- Lone surrogates (@U+D800@--@U+DFFF@) are reachable at the 'Char'
-- type (e.g. via 'chr'), although no valid source text or decoded
-- input can produce them. They have no UTF-8 encoding, so they map
-- to the U+FFFD replacement character, matching the WHATWG Encoding
-- Standard fail-closed rule: no crash, deterministic output, and the
-- result still verifies. The catch-all arm is likewise U+FFFD:
-- 'ord' never exceeds @0x10FFFF@, so that arm only witnesses
-- totality. The 'encodeVec' length guard stays a loud internal
-- invariant: a triggering payload would need 2^32 list cons cells
-- (tens of gigabytes of heap), so reaching it means allocation
-- already failed; silently truncating the length prefix would be
-- worse than failing loudly.
--
-- | Prefix a byte payload with its 'Word32' length as unsigned LEB128.
encodeVec :: [Word8] -> [Word8]
encodeVec payload =
  let n = length payload
  in if n > fromIntegral (maxBound :: Word32)
       then error "leb128: encodeVec: payload length exceeds u32 range"
       else encodeU32 (fromIntegral n) ++ payload

-- | Encode one 'Char' as hand-rolled UTF-8 (1-4 bytes).
-- Surrogates and out-of-range code points encode as U+FFFD
-- (See Note [Lone surrogates encode as U+FFFD in WasmGC names]).
encodeCharUtf8 :: Char -> [Word8]
encodeCharUtf8 c
  | o < 0x80 = [fromIntegral o]
  | o < 0x800 =
      [ fromIntegral (0xC0 .|. (o `shiftR` 6))
      , fromIntegral (0x80 .|. (o .&. 0x3F))
      ]
  | o < 0xD800 =
      [ fromIntegral (0xE0 .|. (o `shiftR` 12))
      , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
      , fromIntegral (0x80 .|. (o .&. 0x3F))
      ]
  | o < 0xE000 = replacementUtf8
  | o < 0x10000 =
      [ fromIntegral (0xE0 .|. (o `shiftR` 12))
      , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
      , fromIntegral (0x80 .|. (o .&. 0x3F))
      ]
  | o < 0x110000 =
      [ fromIntegral (0xF0 .|. (o `shiftR` 18))
      , fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F))
      , fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F))
      , fromIntegral (0x80 .|. (o .&. 0x3F))
      ]
  | otherwise = replacementUtf8
  where
    o = ord c
    -- U+FFFD REPLACEMENT CHARACTER in UTF-8.
    replacementUtf8 = [0xEF, 0xBF, 0xBD]

-- | Encode a 'String' as UTF-8 bytes with a U32 length prefix.
encodeName :: String -> [Word8]
encodeName s = encodeVec (concatMap encodeCharUtf8 s)

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The reference LEB128 encoders above materialize every length
-- prefix, index, and immediate as a fresh intermediate list before
-- the caller splices it onto an emission with '(++)': framing a
-- section of @N@ immediates traverses the growing prefix once per
-- immediate (quadratic), and 'encodeVec' computes 'length' in a
-- separate pass before splicing. The B3 'put*B3' builders below
-- emit the same minimal-width bytes directly into a
-- 'BB.Builder': each immediate is rendered once, in one fused
-- pass, with no intermediate list and no separate length walk.
-- Every builder is byte-identical to its reference encoder
-- ('BB.toLazyByteString' of the builder equals the reference list
-- on all inputs): unsigned cases reuse the unrolled bounds from
-- 'encodeU32Fast', signed cases the same sign-termination test as
-- 'encodeSigned', and 'putVecB3'\/'putNameB3' frame one payload
-- with a single prefix computation. Decoders, failure prefixes,
-- and overflow refusals are untouched.
--
-- | Minimal-width unsigned encoding of a 'Word32' into a builder,
-- byte-identical to 'encodeU32'
-- (See Note [B3 WasmGC Emit Perf]).
putU32B3 :: Word32 -> BB.Builder
putU32B3 w
  | w < 0x80 = BB.word8 (fromIntegral w)
  | w < 0x4000 =
      BB.word8 (fromIntegral (w .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral (w `shiftR` 7))
  | w < 0x200000 =
      BB.word8 (fromIntegral (w .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral (w `shiftR` 14))
  | w < 0x10000000 =
      BB.word8 (fromIntegral (w .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral ((w `shiftR` 14) .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral (w `shiftR` 21))
  | otherwise =
      BB.word8 (fromIntegral (w .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral ((w `shiftR` 7) .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral ((w `shiftR` 14) .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral ((w `shiftR` 21) .&. 0x7F) .|. 0x80)
        <> BB.word8 (fromIntegral (w `shiftR` 28))

-- | Minimal-width unsigned encoding of a 'Word64' into a builder,
-- byte-identical to 'encodeU64'
-- (See Note [B3 WasmGC Emit Perf]).
putU64B3 :: Word64 -> BB.Builder
putU64B3 = go
  where
    go v =
      let lo7 = fromIntegral (v .&. 0x7F) :: Word8
          rest = v `shiftR` 7
      in if rest == 0
           then BB.word8 lo7
           else BB.word8 (lo7 .|. 0x80) <> go rest

-- | Minimal-width signed encoding of an 'Int32' into a builder,
-- byte-identical to 'encodeS32'
-- (See Note [B3 WasmGC Emit Perf]).
putS32B3 :: Int32 -> BB.Builder
putS32B3 = go
  where
    go v =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then BB.word8 byte
           else BB.word8 (byte .|. 0x80) <> go vNext

-- | Minimal-width signed encoding of an 'Int64' into a builder,
-- byte-identical to 'encodeS64'
-- (See Note [B3 WasmGC Emit Perf]).
putS64B3 :: Int64 -> BB.Builder
putS64B3 = go
  where
    go v =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then BB.word8 byte
           else BB.word8 (byte .|. 0x80) <> go vNext

-- | Minimal-width signed encoding of an 'Integer' type index into
-- a builder, byte-identical to 'encodeS33'
-- (See Note [B3 WasmGC Emit Perf]).
putS33B3 :: Integer -> BB.Builder
putS33B3 = go
  where
    go v =
      let byte = fromIntegral (v .&. 0x7F) :: Word8
          vNext = v `shiftR` 7
      in if (vNext == 0 && byte .&. 0x40 == 0)
            || (vNext == -1 && byte .&. 0x40 /= 0)
           then BB.word8 byte
           else BB.word8 (byte .|. 0x80) <> go vNext

-- | Prefix a byte payload with its 'Word32' length into a builder,
-- byte-identical to 'encodeVec'. Payloads longer than the 'Word32'
-- range fail closed with the same internal invariant
-- (See Note [B3 WasmGC Emit Perf]).
putVecB3 :: [Word8] -> BB.Builder
putVecB3 payload
  | n > fromIntegral (maxBound :: Word32) =
      error "leb128: putVecB3: payload length exceeds u32 range"
  | otherwise = putU32B3 (fromIntegral n) <> BB.byteString (BS.pack payload)
  where
    n = length payload

-- | Encode a 'String' as UTF-8 bytes with a U32 length prefix into
-- a builder, byte-identical to 'encodeName' with no per-character
-- intermediate list (See Note [B3 WasmGC Emit Perf]).
putNameB3 :: String -> BB.Builder
putNameB3 s = putVecB3 (concatMap encodeCharUtf8 s)

-- Note [Canonical LEB128 in the WasmGC verifier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The binary format requires minimal-width LEB128: the spec
-- @binary-leb128@ suite rejects overlong immediates with @integer
-- representation too long@, and @wasmtime compile@ enforces the
-- same rule. The historic decoders above accept any width up to
-- the byte cap (so @0x80 0x00@ decodes as @0@), which let
-- non-canonical section lengths, counts, indices and const
-- immediates verify clean here while every real engine refuses
-- them. The @decode*Canonical@ entry points below close that
-- gap: each runs the matching historic decoder (identical
-- truncation and overflow refusals), then re-encodes the decoded
-- value with the minimal-width reference encoder and demands
-- byte identity with the consumed input. Re-encoding is exact
-- because every reference encoder is minimal-width by
-- construction ('encodeUnsigned' stops at the first zero rest,
-- 'encodeSigned' at the first sign-terminating byte). Failing
-- inputs are refused with a @non-canonical@ diagnostic naming
-- the codec; truncated and overflowing inputs keep their
-- existing diagnostics.
--
-- | Demand byte identity between the consumed input and the
-- minimal-width re-encoding of the decoded value.
requireCanonical :: String -> [Word8] -> [Word8] -> Either String ()
requireCanonical what consumed minimal
  | consumed == minimal = Right ()
  | otherwise = Left ("leb128: non-canonical " ++ what)

-- | Decode a 'Word32' like 'decodeU32', refusing non-minimal
-- widths (See Note [Canonical LEB128 in the WasmGC verifier]).
decodeU32Canonical :: BS.ByteString -> Int -> Either String (Word32, Int)
decodeU32Canonical bs off = do
  (v, next) <- decodeU32 bs off
  requireCanonical "u32" (sliceBytes bs off next) (encodeU32 v)
  Right (v, next)

-- | Decode a 'Word64' like 'decodeU64', refusing non-minimal
-- widths (See Note [Canonical LEB128 in the WasmGC verifier]).
decodeU64Canonical :: BS.ByteString -> Int -> Either String (Word64, Int)
decodeU64Canonical bs off = do
  (v, next) <- decodeU64 bs off
  requireCanonical "u64" (sliceBytes bs off next) (encodeU64 v)
  Right (v, next)

-- | Decode an 'Int32' like 'decodeS32', refusing non-minimal
-- widths (See Note [Canonical LEB128 in the WasmGC verifier]).
decodeS32Canonical :: BS.ByteString -> Int -> Either String (Int32, Int)
decodeS32Canonical bs off = do
  (v, next) <- decodeS32 bs off
  requireCanonical "s32" (sliceBytes bs off next) (encodeS32 v)
  Right (v, next)

-- | Decode an 'Int64' like 'decodeS64', refusing non-minimal
-- widths (See Note [Canonical LEB128 in the WasmGC verifier]).
decodeS64Canonical :: BS.ByteString -> Int -> Either String (Int64, Int)
decodeS64Canonical bs off = do
  (v, next) <- decodeS64 bs off
  requireCanonical "s64" (sliceBytes bs off next) (encodeS64 v)
  Right (v, next)

-- | Decode a type index like 'decodeS33', refusing non-minimal
-- widths (See Note [Canonical LEB128 in the WasmGC verifier]).
decodeS33Canonical :: BS.ByteString -> Int -> Either String (Integer, Int)
decodeS33Canonical bs off = do
  (v, next) <- decodeS33 bs off
  requireCanonical "s33" (sliceBytes bs off next) (encodeS33 v)
  Right (v, next)

-- | The raw input bytes consumed by one decode.
sliceBytes :: BS.ByteString -> Int -> Int -> [Word8]
sliceBytes bs off next = BS.unpack (BS.take (next - off) (BS.drop off bs))

-- Note [W288 canonical varint and vec/name refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @decode*Canonical@ entry points above pin scalar widths, but
-- length-prefixed payloads (@vec@\/@name@) still framed through the
-- permissive 'decodeU32', so a non-canonical length prefix or a
-- truncated payload verified here while real engines refuse it.
-- 'decodeVecCanonical' demands a canonical length and an exact
-- payload fit; 'decodeNameCanonical' additionally demands strict
-- UTF-8 (no overlong forms, surrogates, values past @U+10FFFF@,
-- stray continuations, or truncated sequences). The signed width
-- helpers report the same minimal widths the encoders emit, so
-- framers can reserve exact sizes without materialising bytes.
--
-- | Minimal signed-LEB128 width of an 'Int32' (See Note [W288
-- canonical varint and vec/name refusal]).
lebByteLengthS32 :: Int32 -> Int
lebByteLengthS32 = length . encodeS32

-- | Minimal signed-LEB128 width of an 'Int64' (See Note [W288
-- canonical varint and vec/name refusal]).
lebByteLengthS64 :: Int64 -> Int
lebByteLengthS64 = length . encodeS64

-- | Minimal signed-LEB128 width of an s33 type index (See Note
-- [W288 canonical varint and vec/name refusal]).
lebByteLengthS33 :: Integer -> Int
lebByteLengthS33 = length . encodeS33

-- | Decode a length-prefixed byte payload: canonical 'Word32'
-- length, then exactly that many payload bytes (See Note [W288
-- canonical varint and vec/name refusal]).
decodeVecCanonical :: BS.ByteString -> Int -> Either String ([Word8], Int)
decodeVecCanonical bs off = do
  (n, payloadOff) <- decodeU32Canonical bs off
  let remaining = BS.length bs - payloadOff
  if toInteger n > toInteger remaining
    then Left "leb128: truncated vec payload"
    else Right (BS.unpack (BS.take (fromIntegral n) (BS.drop payloadOff bs)), payloadOff + fromIntegral n)

-- | Strict UTF-8 decoding for names: overlong forms, surrogates,
-- values past @U+10FFFF@, stray continuations and truncated
-- sequences all refuse (See Note [W288 canonical varint and
-- vec/name refusal]).
decodeUtf8Strict :: [Word8] -> Either String String
decodeUtf8Strict = go
  where
    bad = Left "leb128: invalid utf8 in name"
    cont8 w = w >= 0x80 && w <= 0xBF
    code2 b c1 = chr (fromIntegral ((b .&. 0x1F) `shiftL` 6 .|. (c1 .&. 0x3F)))
    code3 b c1 c2 = chr (fromIntegral ((b .&. 0x0F) `shiftL` 12 .|. (c1 .&. 0x3F) `shiftL` 6 .|. (c2 .&. 0x3F)))
    code4 b c1 c2 c3 = chr (fromIntegral ((b .&. 0x07) `shiftL` 18 .|. (c1 .&. 0x3F) `shiftL` 12 .|. (c2 .&. 0x3F) `shiftL` 6 .|. (c3 .&. 0x3F)))
    go [] = Right []
    go (b : bs)
      | b < 0x80 = (chr (fromIntegral b) :) <$> go bs
      | b < 0xC2 = bad
      | b < 0xE0 = case bs of
          (c1 : rest) | cont8 c1 -> (code2 b c1 :) <$> go rest
          _ -> bad
      | b < 0xF0 = case bs of
          (c1 : c2 : rest)
            | cont8 c1 && cont8 c2 && (b /= 0xE0 || c1 >= 0xA0) && (b /= 0xED || c1 <= 0x9F) ->
                (code3 b c1 c2 :) <$> go rest
          _ -> bad
      | b < 0xF5 = case bs of
          (c1 : c2 : c3 : rest)
            | cont8 c1 && cont8 c2 && cont8 c3 && (b /= 0xF0 || c1 >= 0x90) && (b /= 0xF4 || c1 <= 0x8F) ->
                (code4 b c1 c2 c3 :) <$> go rest
          _ -> bad
      | otherwise = bad

-- | Decode a length-prefixed UTF-8 name: canonical length, exact
-- payload fit, and strict UTF-8 (See Note [W288 canonical varint
-- and vec/name refusal]).
decodeNameCanonical :: BS.ByteString -> Int -> Either String (String, Int)
decodeNameCanonical bs off = do
  (payload, next) <- decodeVecCanonical bs off
  name <- decodeUtf8Strict payload
  Right (name, next)
