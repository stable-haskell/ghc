-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family bytestring-json-parsec (Layer 2): Builder-based
-- canonical rendering helpers. Byte counts and digests are computed
-- from a single toLazyByteString conversion per call; record-summary
-- builders count packages, versioned records, and dependencies from
-- a validated corpus.
module JsonBuilderRender
  ( renderJson
  , renderStrict
  , renderStats
  , byteCount
  , digestBuilder
  , summaryCounts
  , renderSummary
  ) where

import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import ByteStringScanner (renderCompact)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.Word (Word64, Word8)
import JsonAst (JsonAst (..), lookupField)

fnvOffset :: Word64
fnvOffset = 14695981039346656037

fnvPrime :: Word64
fnvPrime = 1099511628211

digestStep :: Word64 -> Word8 -> Word64
digestStep acc b = (acc `xor` fromIntegral b) * fnvPrime

digestLazy :: BL.ByteString -> Word64
digestLazy = BL.foldl' digestStep fnvOffset

renderJson :: JsonAst -> BB.Builder
renderJson = renderCompact

renderStrict :: JsonAst -> ByteString
renderStrict v = BL.toStrict (BB.toLazyByteString (renderCompact v))

renderStats :: BB.Builder -> (Int, Word64)
renderStats b =
  let lbs = BB.toLazyByteString b
   in (fromIntegral (BL.length lbs), digestLazy lbs)

byteCount :: BB.Builder -> Int
byteCount b = fromIntegral (BL.length (BB.toLazyByteString b))

digestBuilder :: BB.Builder -> Word64
digestBuilder b = digestLazy (BB.toLazyByteString b)

hasVersion :: JsonAst -> Int
hasVersion pkg = case lookupField "version" pkg of
  Just (JStr _) -> 1
  _ -> 0

depCount :: JsonAst -> Int
depCount pkg = case lookupField "deps" pkg of
  Just (JArr ds) -> length ds
  _ -> 0

summaryCounts :: JsonAst -> (Int, Int, Int)
summaryCounts (JArr pkgs) = foldl' step (0, 0, 0) pkgs
  where
    step :: (Int, Int, Int) -> JsonAst -> (Int, Int, Int)
    step (np, nv, nd) pkg = (np + 1, nv + hasVersion pkg, nd + depCount pkg)
summaryCounts _ = (0, 0, 0)

renderSummary :: JsonAst -> BB.Builder
renderSummary v =
  let (np, nv, nd) = summaryCounts v
   in BB.stringUtf8 "{\"packages\":"
        <> BB.intDec np
        <> BB.stringUtf8 ",\"versions\":"
        <> BB.intDec nv
        <> BB.stringUtf8 ",\"dependencies\":"
        <> BB.intDec nd
        <> BB.stringUtf8 "}"
