-- SPDX-License-Identifier: Apache-2.0
-- | Pure total LSB-first bitstream cursor: the reader half of @Bitstream@.
--
-- Mirrors the writer primitives one by one:
--
-- * 'cursorFromByteString' starts a cursor at bit 0.
-- * 'readBits' reads @w@ bits (@0 <= w <= 64@) LSB-first.
-- * 'readVBR' reads a variable-bit-rate integer with @w@-bit groups
--   (@w >= 2@): the low @w - 1@ bits of each group are payload and the
--   top bit continues to the next group.
-- * 'readChar6' reads one 6-bit @a-zA-Z0-9._@ character.
-- * 'readBlob' reads a @vbr6@ length, 32-bit alignment, that many raw
--   bytes, and the zero padding to a multiple of 4 bytes.
-- * 'alignTo32' advances to the next 32-bit boundary.
-- * 'cursorPos' reports the position in bits, 'cursorLimit' the total
--   bit length, and 'cursorAtEnd' reports exhaustion.
--
-- Every failure is an @Either String@ error; there are no partial
-- functions.
--
-- Remote build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -outputdir \/tmp\/wt-llvm-phase-b-build \\
--   -inative-hs\/llvm -inative-hs\/llvm --make \\
--   native-hs\/llvm\/BitstreamReader.hs
-- @
module BitstreamReader
  ( Cursor
  , cursorFromByteString
  , cursorPos
  , cursorLimit
  , cursorAtEnd
  , readBits
  , readVBR
  , readChar6
  , readBlob
  , alignTo32
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (chr, ord)
import Data.Word (Word64)

-- ---------------------------------------------------------------------------
-- * Cursor
-- ---------------------------------------------------------------------------

-- | A bit position inside a byte string. Positions count bits from 0.
data Cursor = Cursor
  { cBytes :: !ByteString
  , cPos   :: !Int
  } deriving (Eq, Show)

-- | Start a cursor at bit 0.
cursorFromByteString :: ByteString -> Cursor
cursorFromByteString bs = Cursor bs 0

-- | Current position in bits.
cursorPos :: Cursor -> Int
cursorPos = cPos

-- | Total length in bits.
cursorLimit :: Cursor -> Int
cursorLimit c = BS.length (cBytes c) * 8

-- | True once the position reaches (or passes) the end of the input.
cursorAtEnd :: Cursor -> Bool
cursorAtEnd c = cPos c >= cursorLimit c

-- | Advance to the next 32-bit boundary.
alignTo32 :: Cursor -> Cursor
alignTo32 c = c { cPos = ((cPos c + 31) `div` 32) * 32 }

-- ---------------------------------------------------------------------------
-- * Primitives
-- ---------------------------------------------------------------------------

-- | Read @w@ bits (@0 <= w <= 64@) LSB-first.
--
-- Note [B3 word-at-a-time decoding]: the hot loop used to extract one
-- bit per 'BS.index'. Positions are bounds-checked once up front, so
-- the window below loads whole bytes little-endian and shifts out the
-- result: one bounds check plus at most sixteen indexed loads per
-- call (two eight-byte windows only when a 64-bit read straddles the
-- window edge).
-- Bytes past the end of the buffer read as zero, which is exact here
-- because every returned bit lies inside the input.
readBits :: Int -> Cursor -> Either String (Word64, Cursor)
readBits w c
  | w < 0 = Left "BitstreamReader.readBits: negative width"
  | w > 64 = Left "BitstreamReader.readBits: width above 64"
  -- Note [W288 subtraction bounds]: the end check keeps the
  -- subtraction form @w > limit - pos@ instead of @pos + w > limit@,
  -- so a cursor advanced past the end (by 'alignTo32' on a truncated
  -- stream) can never wrap the addition into a false in-range.
  | w > cursorLimit c - cPos c =
      Left "BitstreamReader.readBits: end of input"
  | otherwise =
      Right (wordAt (cBytes c) (cPos c) w, Cursor (cBytes c) (cPos c + w))

-- | Load @w@ bits (@0 <= w <= 64@) at a bit position already known to
-- be in range (see Note [B3 word-at-a-time decoding]).
wordAt :: ByteString -> Int -> Int -> Word64
wordAt bs pos w
  | w <= 0 = 0
  | off + w <= 64 = (loadLE bs byteOff `shiftR` off) .&. maskFor w
  | otherwise =
      let lo = loadLE bs byteOff `shiftR` off
          need = off + w - 64
          hi = loadLE bs (byteOff + 8) .&. maskFor need
      in lo .|. (hi `shiftL` (64 - off))
  where
    byteOff = pos `div` 8
    off = pos `mod` 8
    maskFor :: Int -> Word64
    maskFor k
      | k >= 64 = maxBound
      | otherwise = (1 `shiftL` k) - 1

-- | Little-endian 64-bit window of eight bytes from a byte offset;
-- bytes past the end of the buffer contribute zero.
loadLE :: ByteString -> Int -> Word64
loadLE bs o =
    b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24)
    .|. (b4 `shiftL` 32) .|. (b5 `shiftL` 40)
    .|. (b6 `shiftL` 48) .|. (b7 `shiftL` 56)
  where
    b0 = byteAt bs o
    b1 = byteAt bs (o + 1)
    b2 = byteAt bs (o + 2)
    b3 = byteAt bs (o + 3)
    b4 = byteAt bs (o + 4)
    b5 = byteAt bs (o + 5)
    b6 = byteAt bs (o + 6)
    b7 = byteAt bs (o + 7)

-- | One byte as a word, or zero past the end of the buffer (total:
-- the caller masks away every out-of-range bit).
byteAt :: ByteString -> Int -> Word64
byteAt bs i
  | i < 0 || i >= BS.length bs = 0
  | otherwise = fromIntegral (BS.index bs i)

-- | Read a variable-bit-rate integer with @w@-bit groups (@w >= 2@).
readVBR :: Int -> Cursor -> Either String (Word64, Cursor)
readVBR w c
  | w < 2 = Left "BitstreamReader.readVBR: group width below 2"
  | w > 64 = Left "BitstreamReader.readVBR: group width above 64"
  | otherwise = loop 0 0 c
  where
    payload = w - 1
    mask = ((1 :: Word64) `shiftL` payload) - 1
    loop :: Word64 -> Int -> Cursor -> Either String (Word64, Cursor)
    -- Note [W288 VBR terminating overflow]: the pre-W288 loop only
    -- refused a /continuation/ group past bit 64, so a terminating
    -- group whose payload crosses bit 64 (e.g. twelve continuation
    -- groups at width 6, then a final payload at shift 60 with the
    -- bit-64 payload bit set) silently wrapped in the 'Word64'
    -- shift and returned a truncated value. The terminating case
    -- now refuses exactly when payload bits at or past bit 64 are
    -- set -- a final group whose excess payload bits are zero (the
    -- writer's encoding of @maxBound@ at width 6) still fits -- and
    -- the continuation rule is unchanged.
    loop acc sh cur = do
      (g, cur1) <- readBits w cur
      let cont = ((g `shiftR` payload) .&. 1) == 1
          sh1 = sh + payload
          excess = (g .&. mask) `shiftR` (64 - sh)
      if excess /= 0 || (cont && sh1 >= 64)
        then Left "BitstreamReader.readVBR: value too large"
        else
          let acc1 = acc .|. ((g .&. mask) `shiftL` sh)
          in if cont
             then loop acc1 sh1 cur1
             else Right (acc1, cur1)

-- | The 64 encodable characters, indexed by 6-bit code.
char6Table :: String
char6Table =
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._"

-- | The same table as bytes, for constant-time indexing.
--
-- Note [B6 constant-time Char6]: the old decoder walked the table
-- with a linear 'pick' (up to 64 comparisons per character, and one
-- bounds proof per step). 'readBits 6' already yields @0..63@, so a
-- single indexed load decodes a character with no walk and no
-- allocation; the miss branch is unreachable and reported, never a
-- crash.
char6Bytes :: ByteString
char6Bytes = BS.pack (map (fromIntegral . ord) char6Table)

-- | Read one 6-bit @a-zA-Z0-9._@ character.
readChar6 :: Cursor -> Either String (Char, Cursor)
readChar6 c = do
  (v, c1) <- readBits 6 c
  let i = fromIntegral v :: Int
  if i >= 0 && i < BS.length char6Bytes
    then Right (chr (fromIntegral (BS.index char6Bytes i)), c1)
    else Left "BitstreamReader.readChar6: code out of range"

-- | An operand\/array length that must fit an 'Int'.
checkLen :: String -> Word64 -> Either String Int
checkLen ctx v
  | v > fromIntegral (maxBound :: Int) =
      Left ("BitstreamReader." ++ ctx ++ ": length out of range")
  | otherwise = Right (fromIntegral v)

-- | Read a blob: @vbr6@ length, 32-bit alignment, raw bytes, then the
-- zero padding to a multiple of 4 bytes.
readBlob :: Cursor -> Either String (ByteString, Cursor)
readBlob c = do
  (len64, c1) <- readVBR 6 c
  let c2 = alignTo32 c1
      off = cPos c2 `div` 8
      avail = BS.length (cBytes c2) - off
  len <- checkLen "readBlob" len64
  if len > avail
    then Left "BitstreamReader.readBlob: end of input"
    else
      let pad = (4 - len `mod` 4) `mod` 4
      -- Note [W288 blob padding bounds]: the pre-W288 reader
      -- returned the blob and advanced past 'len + pad' bytes
      -- without checking the padding exists, so a stream truncated
      -- inside the pad decoded as a valid blob and left the cursor
      -- beyond the end of input. The pad must fit too; comparing
      -- against @avail - len@ (>= 0 here) cannot overflow.
      in if pad > avail - len
         then Left "BitstreamReader.readBlob: end of input"
         else
           let bs = BS.take len (BS.drop off (cBytes c2))
           in Right (bs, Cursor (cBytes c2) (cPos c2 + (len + pad) * 8))
