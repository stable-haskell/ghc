-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Shared stable identities for @ghcd --mcp@: 'SymId', 'Span', 'FileId'.
--
-- 'SymId' is the stable symbol identity of PRD §0: @(UnitIdHash,
-- ModSymIdx, NameSpaceTag, OccStrIdx)@. It survives edits that change a
-- declaration body or signature — keying overlays on content hashes
-- instead would break symbol resolution on every keystroke.
module GhcdMcpTypes
  ( FileId
  , SymId (..)
  , symIdToString
  , symIdOf
  , NameSpaceTag (..)
  , Span (..)
  , spanToString
  , nullSpan
  , Severity (..)
  , fnv1a64
  ) where

import Data.Bits (xor)
import Data.Char (ord)
import Data.Word (Word32, Word64)

type FileId = Word32

-- | Namespace tag: 0 = values, 1 = types, 2 = data constructors.
data NameSpaceTag = NsValue | NsType | NsDataCon
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Stable symbol identity (never a content hash).
data SymId = SymId
  { symUnit :: !Word64
  , symModIdx :: !Word32
  , symNs :: !NameSpaceTag
  , symOccIdx :: !Word32
  } deriving (Eq, Ord, Show)

symIdToString :: SymId -> String
symIdToString s =
  show (symUnit s) ++ "." ++ show (symModIdx s) ++ "."
    ++ show (fromEnum (symNs s)) ++ "." ++ show (symOccIdx s)

-- | Deterministic 'SymId' for @(unitName, moduleName, occName)@.
symIdOf :: String -> String -> String -> NameSpaceTag -> SymId
symIdOf unitName modName occ ns = SymId
  { symUnit = fnv1a64 unitName
  , symModIdx = fromIntegral (fnv1a64 modName `mod` 4294967291)
  , symNs = ns
  , symOccIdx = fromIntegral (fnv1a64 occ `mod` 4294967291)
  }

-- | Source span with 1-based lines/columns, matching the PRD tick
-- convention @source \<file>:\<sl>:\<sc>:\<el>:\<ec>@.
data Span = Span
  { spanFile :: !String
  , spanStartLine :: !Int
  , spanStartCol :: !Int
  , spanEndLine :: !Int
  , spanEndCol :: !Int
  } deriving (Eq, Show)

nullSpan :: String -> Span
nullSpan f = Span f 1 1 1 1

spanToString :: Span -> String
spanToString s =
  spanFile s ++ ":" ++ show (spanStartLine s) ++ ":" ++ show (spanStartCol s)
    ++ ":" ++ show (spanEndLine s) ++ ":" ++ show (spanEndCol s)

data Severity = SevError | SevWarning | SevInfo | SevHint
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | FNV-1a 64-bit content hash. Used for H_sig / H_sem style fingerprints
-- in the miniature checking core; determinism across runs is what matters,
-- not cryptographic strength.
fnv1a64 :: String -> Word64
fnv1a64 = foldl step 14695981039346656037 . map (fromIntegral . ord)
  where
    step :: Word64 -> Word64 -> Word64
    step h b = (h `xor` b) * 1099511628211
