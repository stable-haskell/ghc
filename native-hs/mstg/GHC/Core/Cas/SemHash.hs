-- SPDX-License-Identifier: Apache-2.0
-- | Canonical semantic content hashing (@H_sem@\/@H_mstg@) for @cas-ghc-lib@.
--
-- This module is the upstreamable entry point for content addressing:
-- the total engine lives in "CasBoot207"; this hierarchy exposes the
-- stable @GHC.Core.Cas@ surface with explicit exports. Downstream
-- declaration partitioning builds on these keys; see
-- @GHC.Driver.DeclScc@ and See Note [DeclScc Partitioning].
--
-- The Note titled Cas Semantic Hashing below records the key algebra.
-- The Note titled B3 SemHash Perf below records the single-pass rule.
--
-- Note [Cas Semantic Hashing]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~
--  @H_sem@ is the 64-bit FNV-1a hash (16 lowercase hex characters) of a
--  module's alpha normal form: comments and layout are dropped, binders
--  rewrite to positional @#k@ indices, and literals are preserved, so
--  cosmetic or renaming edits share one key while semantic edits move
--  it. @H_mstg@ binds one module's @H_sem@ to the sorted
--  @(name, hash)@ pairs of its direct dependencies plus 'abiTag'
--  (@mstg-3.0\/cas-boot207\/v1@), computed bottom-up over Kahn layers
--  so every dependency key settles first. FNV-1a keeps the gate
--  dependency-free (@base@ + @containers@ + @bytestring@); production
--  @H_sem@ addressing upgrades to SHA-256 through OS crypto without
--  changing this key algebra. Every malformed input (NUL bytes, invalid
--  UTF-8, unterminated comments or literals, missing module headers,
--  malformed hash text) fails closed via 'CorpusError' or 'Nothing'.
--
-- Note [B3 SemHash Perf]
--  ~~~~~~~~~~~~~~~~~~~~~
--  Batch hash/dedup/render helpers below are O(N log N) single-pass:
--  'hSemOfSources' folds the corpus once with a strict accumulator and
--  short-circuits on the first 'CorpusError' (no per-module rescan);
--  'nubHashHex' is an order-preserving single-pass dedup over a strict
--  'Set' (replacing quadratic @nub@\/@elem@ scans); and
--  'renderHashHexLines' renders through a 'ShowS' difference list
--  (replacing @(++)@-in-a-loop appends). Per-module keys are
--  byte-identical to the one-at-a-time 'hSemOfSource' results, and
--  malformed inputs still fail closed via 'CorpusError'.
--  See Note [B3 SemHash Perf].
module GHC.Core.Cas.SemHash
  ( HashHex
  , hashHexText
  , parseHashHex
  , fnv1a64Hex
  , abiTag
  , CorpusError (..)
  , CorpusModule (..)
  , ImportRef (..)
  , decodeCorpusFile
  , parseCorpusModule
  , hSemOf
  , hMstgOf
  , hSemOfSource
  , hSemOfSources
  , nubHashHex
  , renderHashHexLines
  ) where

import CasBoot207
  ( CorpusError (..)
  , CorpusModule (..)
  , HashHex
  , ImportRef (..)
  , abiTag
  , decodeCorpusFile
  , fnv1a64Hex
  , hMstgOf
  , hSemOf
  , hashHexText
  , parseCorpusModule
  , parseHashHex
  )
import qualified Data.Set as Set

-- | Hash the alpha normal form of one decoded source text. A @Left@
-- 'CorpusError' means the source is malformed and must be refused;
-- it never yields a hash for suspect bytes.
hSemOfSource :: FilePath -> String -> Either CorpusError HashHex
hSemOfSource fp src = hSemOf <$> parseCorpusModule fp src

-- | Batch-hash a corpus in one strict left fold. Results are
-- byte-identical to mapping 'hSemOfSource'; the first malformed
-- module short-circuits the whole batch. See Note [B3 SemHash Perf].
hSemOfSources :: [(FilePath, String)] -> Either CorpusError [(FilePath, HashHex)]
hSemOfSources pairs = go pairs []
  where
    go [] acc = Right (reverse acc)
    go ((fp, src) : rest) acc =
      case hSemOfSource fp src of
        Left err -> Left err
        Right h ->
          let acc' = (fp, h) : acc
           in acc' `seq` go rest acc'

-- | Order-preserving single-pass dedup over a strict 'Set'.
-- See Note [B3 SemHash Perf].
nubHashHex :: [HashHex] -> [HashHex]
nubHashHex = go Set.empty
  where
    go _ [] = []
    go seen (h : rest)
      | h `Set.member` seen = go seen rest
      | otherwise =
          let seen' = Set.insert h seen
           in seen' `seq` h : go seen' rest

-- | Render hashes one per line through a 'ShowS' difference list.
-- See Note [B3 SemHash Perf].
renderHashHexLines :: [HashHex] -> String
renderHashHexLines hashes = foldr (.) id parts ""
  where
    parts = [showString (hashHexText h) . showChar '\n' | h <- hashes]
