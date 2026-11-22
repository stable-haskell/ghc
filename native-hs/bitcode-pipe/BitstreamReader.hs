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
--   -inative-hs\/llvm-bitcode -inative-hs\/bitcode-pipe --make \\
--   native-hs\/bitcode-pipe\/BitstreamReader.hs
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
readBits :: Int -> Cursor -> Either String (Word64, Cursor)
readBits w c
  | w < 0 = Left "BitstreamReader.readBits: negative width"
  | w > 64 = Left "BitstreamReader.readBits: width above 64"
  | cPos c + w > cursorLimit c =
      Left "BitstreamReader.readBits: end of input"
  | otherwise =
      Right (collect 0 0, Cursor (cBytes c) (cPos c + w))
  where
    collect :: Word64 -> Int -> Word64
    collect acc i
      | i >= w = acc
      | otherwise =
          let p = cPos c + i
              byte = BS.index (cBytes c) (p `div` 8)
              bit = ((fromIntegral byte :: Word64) `shiftR` (p `mod` 8)) .&. 1
          in collect (acc .|. (bit `shiftL` i)) (i + 1)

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
    loop acc sh cur = do
      (g, cur1) <- readBits w cur
      let acc1 = acc .|. (((g .&. mask) `shiftL` sh))
      if ((g `shiftR` payload) .&. 1) == 1
        then if sh + payload >= 64
             then Left "BitstreamReader.readVBR: value too large"
             else loop acc1 (sh + payload) cur1
        else Right (acc1, cur1)

-- | The 64 encodable characters, indexed by 6-bit code.
char6Table :: String
char6Table =
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789._"

-- | Read one 6-bit @a-zA-Z0-9._@ character.
readChar6 :: Cursor -> Either String (Char, Cursor)
readChar6 c = do
  (v, c1) <- readBits 6 c
  case pick (fromIntegral v :: Int) char6Table of
    Just ch -> Right (ch, c1)
    Nothing -> Left "BitstreamReader.readChar6: code out of range"
  where
    pick :: Int -> String -> Maybe Char
    pick _ [] = Nothing
    pick 0 (x : _) = Just x
    pick n (_ : xs) = pick (n - 1) xs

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
      let bs = BS.take len (BS.drop off (cBytes c2))
          pad = (4 - len `mod` 4) `mod` 4
      in Right (bs, Cursor (cBytes c2) (cPos c2 + (len + pad) * 8))
