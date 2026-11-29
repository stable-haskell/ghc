-- SPDX-License-Identifier: Apache-2.0
-- | WasmGC representation normalization: pure MSTG 3.0 preprocessing
-- shared by every 'MstgToWasmGc' entry point.
--
-- 'StgToMstg' emits one spelling per GHC 'PrimRep': every boxed heap
-- value -- function arguments, case binders, constructor fields and
-- operation results of lifted type -- carries @"lifted"@ (see
-- @StgToMstg.repJ@: @BoxedRep (Just Lifted)@; @BoxedRep Nothing@ yields
-- @"boxed"@). The WasmGC lowering resolves those spellings to its
-- generic lifted-heap sort (see Note [Lifted heap references in
-- WasmGC] in MstgToWasmGc); this module owns the spelling vocabulary
-- and the module-level completion the lowering relies on.
module WasmGcRepNorm
  ( heapRepSpellings
  , isHeapRep
  , declareMissingConstructors
  , normalizeModuleForWasmGc
  ) where

import qualified Data.Set as Set
import MstgAst
  ( MstgConLayout (..)
  , MstgDataCon (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgTyCon (..)
  )

-- | Heap-pointer representation spellings: the 'StgToMstg' renderings of
-- boxed heap values. @"lifted"@ is @BoxedRep (Just Lifted)@,
-- @"boxed"@ is @BoxedRep Nothing@, and @"unboxed"@ is the spelling the
-- JVM production lowerer already classifies into its generic reference
-- lane ('JvmProductionLower.repLane'). All three denote a heap
-- reference whose statically-known tycon (if any) is carried elsewhere;
-- the WasmGC lowering maps them to its generic closure sort (see
-- Note [Lifted heap references in WasmGC] in MstgToWasmGc).
heapRepSpellings :: [String]
heapRepSpellings = ["lifted", "boxed", "unboxed"]

-- | Whether a representation spelling denotes a generic heap pointer.
isHeapRep :: MstgRep -> Bool
isHeapRep (MstgRep spelling) = spelling `elem` heapRepSpellings

-- | Declare every tycon-listed constructor missing from
-- 'mstgDataCons'. 'StgToMstg' records all constructors of a referenced
-- tycon on the 'MstgTyCon' ('tyConRef') but only materializes
-- descriptors for constructors the module uses ('conRef'), so tycons
-- such as @ghc-internal:[]@ or @Bool@ routinely list constructors
-- with no descriptor. The lowering indexes constructors through their
-- tycon pairs and refuses tycons naming undeclared constructors, so
-- the missing descriptors are completed here with placeholder
-- nullary layouts. Placeholders are inert: no emitted expression
-- references them (every used constructor has a real descriptor from
-- 'conRef'), and any unexpected use still fails closed in the
-- lowering -- constructor argument, binder-count and selector-range
-- checks disagree with the empty layout.
declareMissingConstructors :: MstgModule -> MstgModule
declareMissingConstructors mod_ =
  mod_ {mstgDataCons = mstgDataCons mod_ ++ placeholders}
  where
    declared = Set.fromList [con | MstgDataCon con _ _ _ _ <- mstgDataCons mod_]
    placeholders =
      [ MstgDataCon con ty tag 0 (FieldReps [])
      | MstgTyCon ty pairs <- mstgTyCons mod_
      , (con, tag) <- pairs
      , Set.notMember con declared
      ]

-- | Module-level normalization for the WasmGC lowering: constructor
-- declaration completion. Representation spellings pass through
-- unchanged (the lowering resolves 'isHeapRep' spellings itself, so
-- binding structure, sharing and evaluation order are untouched).
normalizeModuleForWasmGc :: MstgModule -> MstgModule
normalizeModuleForWasmGc = declareMissingConstructors
