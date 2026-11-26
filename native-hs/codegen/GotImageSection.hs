-- SPDX-License-Identifier: Apache-2.0
-- | @__ghc_entry_got@ section image: dense little-endian slot VMAs.
--
-- Each slot is one 8-byte little-endian absolute VMA, indexed by 'InfoId'
-- (see @GotInfoLayout.gotSlotIndex@). 'buildGotSlots' renders the whole
-- table image in slot order; 'patchGotSlot' rewrites a single slot with
-- bounds checking. The cold @__ghc_info_table@ bytes travel alongside the
-- plan ('CodeAtom.GotPlan') but are emitted by the image writers.
module GotImageSection
  ( ghcEntryGotSymbol
  , ghcColdTableSymbol
  , buildGotSlots
  , patchGotSlot
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), shiftR)
import Data.Word (Word64)

-- | Linker-visible symbol for the hot entry-function-pointer table.
ghcEntryGotSymbol :: String
ghcEntryGotSymbol = "__ghc_entry_got"

-- | Linker-visible symbol for the cold info-table side array.
ghcColdTableSymbol :: String
ghcColdTableSymbol = "__ghc_info_table"

-- | Render slot VMAs (in order) as 8-byte little-endian slot images.
buildGotSlots :: [Word64] -> B.ByteString
buildGotSlots = B.concat . map wordLE
  where
    wordLE v = B.pack [fromIntegral ((v `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]

-- | Splice one 8-byte slot VMA into a table image. 'Left' on any
-- out-of-bounds index or short image.
patchGotSlot :: Int -> Word64 -> B.ByteString -> Either String B.ByteString
patchGotSlot idx v bs
  | idx < 0 = Left "patchGotSlot: negative slot index"
  | off + 8 > B.length bs = Left "patchGotSlot: slot out of bounds"
  | otherwise = Right (B.concat [B.take off bs, wordLE v, B.drop (off + 8) bs])
  where
    off = idx * 8
    wordLE w = B.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xFF) | i <- [0 .. 7 :: Int]]
