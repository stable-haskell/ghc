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
  ) where

import Data.Bits (Bits, shift, shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.Char (ord)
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
leBytesToWord64 bytes =
  foldl (.|.) 0 [fromIntegral b `shiftL` (8 * i) | (i, b) <- zip ([0 ..] :: [Int]) bytes]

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
