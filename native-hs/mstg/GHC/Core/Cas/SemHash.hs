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

-- | Hash the alpha normal form of one decoded source text. A @Left@
-- 'CorpusError' means the source is malformed and must be refused;
-- it never yields a hash for suspect bytes.
hSemOfSource :: FilePath -> String -> Either CorpusError HashHex
hSemOfSource fp src = hSemOf <$> parseCorpusModule fp src
