-- SPDX-License-Identifier: Apache-2.0
-- | The unified target-profile ABI contract of the Hadrian-free
-- unified backend (Goal 0037 Phase E3, @INV-COMP-007@).
--
-- 'targetObjectFormat' and 'targetLinkerHook' pin the @INV-COMP-003@
-- object format and linker hook of every leg beside its triple
-- ('backendKindTriple'); 'parseTargetSpelling' resolves a @--target@
-- spelling (@jvm|llvm|ncg|clr|wasmgc@); 'checkBackendTargetCombo'
-- and 'selectLoweringTarget' agree a @--backend@ leg with a
-- @--target@ leg so one leg's object is never emitted under another
-- leg's ABI.
--
-- Everything here runs in-process in linked-in Haskell: no Python
-- (@INV-COMP-006@), no build-description evaluation at dispatch time,
-- and no toolchain subprocess is ever spawned by this contract
-- ('targetProfileUsesHadrian').
--
-- See Note [Target Profile].
module GHC.Driver.Backend.TargetProfile
  ( targetObjectFormat
  , targetLinkerHook
  , targetProfileRow
  , renderTargetProfiles
  , parseTargetSpelling
  , checkBackendTargetCombo
  , selectLoweringTarget
  , targetProfileUsesHadrian
  ) where

import Data.List (nub, sort)
import GHC.Driver.Backend.JVM
  ( BackendKind (..)
  , backendKindName
  , backendKindTriple
  , parseBackendKind
  )

-- | Object file format emitted by a leg: the @INV-COMP-003@ format
-- the compatibility claim names beside the target triple.
-- See Note [Target Profile].
targetObjectFormat :: BackendKind -> String
targetObjectFormat NCG = "o"
targetObjectFormat LLVM = "bc"
targetObjectFormat JVM = "class"
targetObjectFormat CLR = "il"
targetObjectFormat WasmGC = "wasm"

-- | Linker hook consuming a leg's object: the in-process entry that
-- assembles the leg's image from its object files.
-- See Note [Target Profile].
targetLinkerHook :: BackendKind -> String
targetLinkerHook NCG = "cc"
targetLinkerHook LLVM = "llvm-link"
targetLinkerHook JVM = "jar"
targetLinkerHook CLR = "ilasm"
targetLinkerHook WasmGC = "wasm-ld"

-- | Render one target-profile row: @\<name\>  \<triple\>
-- \<object-format\>  \<linker-hook\>@.
-- See Note [Target Profile].
targetProfileRow :: BackendKind -> String
targetProfileRow leg =
  backendKindName leg
    ++ "  "
    ++ backendKindTriple leg
    ++ "  "
    ++ targetObjectFormat leg
    ++ "  "
    ++ targetLinkerHook leg

-- | Render deterministic profile rows in canonical registry order,
-- so the bytes never depend on lane completion order.
-- See Note [Target Profile].
renderTargetProfiles :: [BackendKind] -> String
renderTargetProfiles legs =
  unlines (map targetProfileRow (sort (nub legs)))

-- | Resolve a @--target@ spelling to its leg. Only the five
-- canonical spellings resolve; per-leg aliases (@jvm25@,
-- @llvm-phaseB@, @clr10@) belong to the leg descriptors and are
-- refused here, and anything else fails closed with no silent
-- default leg.
-- See Note [Target Profile].
parseTargetSpelling :: String -> Either String BackendKind
parseTargetSpelling spelling = case spelling of
  "ncg" -> Right NCG
  "llvm" -> Right LLVM
  "jvm" -> Right JVM
  "clr" -> Right CLR
  "wasmgc" -> Right WasmGC
  other ->
    Left
      ( "unknown target: " ++ show other
          ++ " (want ncg|llvm|jvm|clr|wasmgc)"
      )

-- | Agree one @--backend@ leg with one @--target@ leg: the same leg
-- on both sides lowers; a mismatch is refused rather than emitting
-- one leg's object under another leg's ABI.
-- See Note [Target Profile].
checkBackendTargetCombo :: BackendKind -> BackendKind -> Either String BackendKind
checkBackendTargetCombo backend target
  | backend == target = Right backend
  | otherwise =
      Left
        ( "backend/target mismatch: backend "
            ++ backendKindName backend
            ++ " cannot lower target "
            ++ backendKindName target
            ++ " (refusing rather than emitting one leg's object under another leg's ABI)"
        )

-- | Resolve a @--backend@ spelling together with a @--target@
-- spelling to the single lowering leg: both sides parse, then must
-- agree. Unknown, empty, and mismatched spellings fail closed.
-- See Note [Target Profile].
selectLoweringTarget :: String -> String -> Either String BackendKind
selectLoweringTarget backendSpelling targetSpelling = do
  backend <- parseBackendKind backendSpelling
  target <- parseTargetSpelling targetSpelling
  checkBackendTargetCombo backend target

-- | 'False': the target-profile contract resolves in-process with no
-- build-description evaluation at dispatch time.
-- See Note [Target Profile].
targetProfileUsesHadrian :: Bool
targetProfileUsesHadrian = False

-- Note [Target Profile]
-- ~~~~~~~~~~~~~~~~~~~~~
-- One module owns the four facts the single binary needs to route
-- every leg through one target contract: the per-leg object format
-- ('targetObjectFormat'), the per-leg linker hook
-- ('targetLinkerHook'), the canonical @--target@ selector
-- ('parseTargetSpelling'), and the backend/target agreement
-- ('checkBackendTargetCombo' with 'selectLoweringTarget'). Triples
-- stay owned by 'GHC.Driver.Backend.JVM' ('backendKindTriple') so
-- the @INV-COMP-003@ claim keeps one source. Every entry point is
-- total and fail-closed: unknown spellings, per-leg aliases at the
-- unified selector, and mismatched pairs are 'Left', never a silent
-- default or a misrouted emission. Sorting ('sort', 'nub') makes
-- profile bytes independent of lane completion order.
-- See Note [Target Profile].
