-- SPDX-License-Identifier: Apache-2.0
-- | Unified @GHC.*@ umbrella surface for @qual-unified@ (@INV-QUAL-001@).
--
-- One import site for the cohesive compiler hierarchy: canonical
-- content hashing (@GHC.Core.Cas.SemHash@), declaration-SCC
-- partitioning (@GHC.Driver.DeclScc@), the hermetic metaprogramming
-- AST (@PureThAst@), the content-addressed pack format (@PkgCasFormat@),
-- and the incremental syntax tree (@GreenCst@). Every wrapper below is
-- total and effect-free; malformed inputs surface as @Left@ or
-- @Nothing@, never as partial matches or exceptions.
--
-- See Note [Cas Semantic Hashing] in GHC.Core.Cas.SemHash.
-- See Note [DeclScc Partitioning] in GHC.Driver.DeclScc.
module GhcJvmUmbrella
  ( -- * Content hashing (GHC.Core.Cas.SemHash)
    HashHex
  , hashHexText
  , parseHashHex
  , fnv1a64Hex
  , abiTag
  , CorpusError (..)
  , CorpusModule (..)
  , ImportRef (..)
  , parseCorpusModule
  , hSemOf
  , hMstgOf
  , hSemOfSource
    -- * Declaration partitioning (GHC.Driver.DeclScc)
  , ModuleGraph (..)
  , BootAudit (..)
  , umbrellaBuildGraph
  , umbrellaSccs
  , umbrellaLayers
  , umbrellaLayersValid
  , umbrellaAudit
  , umbrellaPartition
    -- * Cross-hierarchy probes (PureTH, PkgCas, Ghcd)
  , umbrellaPureNameBase
  , umbrellaPkgMagicLength
  , umbrellaPkgVersion
  , umbrellaHeaderSize
  , umbrellaDocName
  , umbrellaChunkCount
  ) where

import GHC.Core.Cas.SemHash
  ( CorpusError (..)
  , CorpusModule (..)
  , HashHex
  , ImportRef (..)
  , abiTag
  , fnv1a64Hex
  , hMstgOf
  , hSemOf
  , hSemOfSource
  , hashHexText
  , parseCorpusModule
  , parseHashHex
  )
import GHC.Driver.DeclScc
  ( BootAudit (..)
  , ModuleGraph (..)
  , auditBoot
  , buildGraph
  , layersValid
  , moduleSccs
  , sccLayers
  )
import GreenCst (ModuleDoc (..), chunkModule)
import PkgCasFormat (headerSize, pkgCasMagic, pkgCasVersion)
import PureThAst (mkNameQ, nameBase')
import qualified Data.ByteString as B
import Data.Word (Word16, Word64)

-- ------------------------------------------------------------ wrappers

-- | Build the intra-slice dependency graph over file paths.
umbrellaBuildGraph :: [(FilePath, CorpusModule)] -> ModuleGraph
umbrellaBuildGraph = buildGraph

-- | Deterministic Tarjan partition of one graph.
umbrellaSccs :: ModuleGraph -> [[FilePath]]
umbrellaSccs = moduleSccs

-- | Kahn layering of the SCC condensation.
umbrellaLayers :: ModuleGraph -> [[[FilePath]]]
umbrellaLayers = sccLayers

-- | Layering validity: every edge descends across layers or stays
-- inside one SCC, and every node is covered exactly once.
umbrellaLayersValid :: ModuleGraph -> [[[FilePath]]] -> Bool
umbrellaLayersValid = layersValid

-- | Zero-missed-boot audit over one partition: the fourth argument
-- lists the @.hs-boot@ files in scope (empty here: the slice refuses
-- @SOURCE@ imports, so zero boot files is the expected shape).
umbrellaAudit
  :: ModuleGraph
  -> [[FilePath]]
  -> [[[FilePath]]]
  -> [FilePath]
  -> BootAudit
umbrellaAudit = auditBoot

-- | Graph, partition, and layering in one total pass.
umbrellaPartition
  :: [(FilePath, CorpusModule)] -> (ModuleGraph, [[FilePath]], [[[FilePath]]])
umbrellaPartition pairs = (graph, umbrellaSccs graph, umbrellaLayers graph)
  where
    graph = umbrellaBuildGraph pairs

-- ------------------------------------------------------------ probes

-- | Printable base of one qualified 'PureTH' name: the umbrella links
-- the metaprogramming AST without depending on @TemplateHaskell@.
umbrellaPureNameBase :: String
umbrellaPureNameBase = nameBase' (mkNameQ (Just "PureTH") "splice")

-- | Length of the @.pkg-cas@ magic prefix: the umbrella links the
-- pack format constants without touching the reader or writer.
umbrellaPkgMagicLength :: Int
umbrellaPkgMagicLength = B.length pkgCasMagic

-- | @.pkg-cas@ format major version carried by the umbrella.
umbrellaPkgVersion :: Word16
umbrellaPkgVersion = pkgCasVersion

-- | @.pkg-cas@ fixed header size carried by the umbrella.
umbrellaHeaderSize :: Word64
umbrellaHeaderSize = headerSize

-- | Module name recovered by the incremental syntax tree: the
-- umbrella links the @ghcd@ frontend surface without starting it.
umbrellaDocName :: String -> String
umbrellaDocName src = docName (chunkModule [] src)

-- | Chunk count for one source text under the default configuration.
umbrellaChunkCount :: String -> Int
umbrellaChunkCount src = length (docChunks (chunkModule [] src))

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 audit of the umbrella surface with unchanged behavior and zero
new flags (INV-QUAL-006): every wrapper here delegates to one
single-pass traversal in its owning module ('buildGraph',
'moduleSccs', 'sccLayers', 'auditBoot', 'chunkModule'); the probes
are O(1) re-exports. No quadratic @(++)@, 'nub', or 'elem' scan
over input-sized data exists in this module, so no rewrite was
needed.
-}
