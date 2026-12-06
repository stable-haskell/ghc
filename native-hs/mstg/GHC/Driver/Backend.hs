-- SPDX-License-Identifier: Apache-2.0
-- | Unified in-process codegen registry for @GHC.Driver.Backend@.
--
-- Phase B2 of Goal 0037 (@INV-COMP-007@) wires every codegen leg into
-- one upstream-built @ghc@: this module is the single source of truth
-- mapping backend names and target spellings to their leg
-- (@NCG@, @LLVM@, @JVM@, @CLR@, @WasmGC@). Parsing, target
-- resolution, and selection are total and fail closed, and every leg
-- lowers in linked-in Haskell with no external Java compiler
-- subprocess (@INV-COMP-006@).
--
-- Note [Unified Backend Registration]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  One registry owns all five legs so the upstream build links
--  exactly one backend graph into the unified @ghc@ (Phase B2 retires
--  the external Java compiler subprocess split). 'allBackends' enumerates
--  '[minBound .. maxBound]' in constructor order, so the rendering is
--  alphabetical and pinned by the gate golden. 'parseBackend' accepts
--  only the five lowercase canonical names and 'resolveBackendForTarget'
--  only the documented target spellings; anything else (empty input,
--  uppercase, trailing flags, unknown targets) is 'Left', never a
--  silent default. 'backendRefusesFlag' refuses @-prof@ on every
--  vanilla leg and @-C@\/@-S@ on managed legs (which have no C or
--  assembly product, mirroring 'stopRefusal'); benign stop flags pass.
--  'backendEmitsSubprocess' is 'False' for every leg by construction.
--  See Note [Unified Backend Registration].
module GHC.Driver.Backend
  ( UnifiedBackend (..)
  , allBackends
  , backendName
  , backendTriple
  , backendManaged
  , backendDescription
  , backendEmitsSubprocess
  , isManagedBackend
  , parseBackend
  , resolveBackendForTarget
  , selectBackend
  , backendRefusesFlag
  , renderRegistry
  ) where

import Data.List (intercalate)
import qualified GHC.Driver.Backend.CLR as CLR
import qualified GHC.Driver.Backend.JVM as JVM
import qualified GHC.Driver.Backend.LLVM as LLVM
import qualified GHC.Driver.Backend.NCG as NCG
import qualified GHC.Driver.Backend.WasmGC as WasmGC

-- | The five codegen legs linked into the unified @ghc@, in stable
-- alphabetical order (the gate golden pins the rendering).
-- See Note [Unified Backend Registration].
data UnifiedBackend
  = BackendCLR
  | BackendJVM
  | BackendLLVM
  | BackendNCG
  | BackendWasmGC
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every leg, in stable emission order.
allBackends :: [UnifiedBackend]
allBackends = [minBound .. maxBound]

-- | Canonical lowercase backend name (the @--backend=@ spelling).
backendName :: UnifiedBackend -> String
backendName backend = case backend of
  BackendCLR -> CLR.backendName
  BackendJVM -> JVM.backendName
  BackendLLVM -> LLVM.backendName
  BackendNCG -> NCG.backendName
  BackendWasmGC -> WasmGC.backendName

-- | Canonical emission target label for the leg.
backendTriple :: UnifiedBackend -> String
backendTriple backend = case backend of
  BackendCLR -> CLR.backendTriple
  BackendJVM -> JVM.backendTriple
  BackendLLVM -> LLVM.backendTriple
  BackendNCG -> NCG.backendTriple
  BackendWasmGC -> WasmGC.backendTriple

-- | 'True' for legs with no C or assembly product.
backendManaged :: UnifiedBackend -> Bool
backendManaged backend = case backend of
  BackendCLR -> CLR.backendManaged
  BackendJVM -> JVM.backendManaged
  BackendLLVM -> LLVM.backendManaged
  BackendNCG -> NCG.backendManaged
  BackendWasmGC -> WasmGC.backendManaged

-- | One-line description of the leg.
backendDescription :: UnifiedBackend -> String
backendDescription backend = case backend of
  BackendCLR -> CLR.backendDescription
  BackendJVM -> JVM.backendDescription
  BackendLLVM -> LLVM.backendDescription
  BackendNCG -> NCG.backendDescription
  BackendWasmGC -> WasmGC.backendDescription

-- | 'False' for every leg: lowering is in-process Haskell, never an
-- external subprocess. See Note [Unified Backend Registration].
backendEmitsSubprocess :: UnifiedBackend -> Bool
backendEmitsSubprocess backend = case backend of
  BackendCLR -> CLR.backendEmitsSubprocess
  BackendJVM -> JVM.backendEmitsSubprocess
  BackendLLVM -> LLVM.backendEmitsSubprocess
  BackendNCG -> NCG.backendEmitsSubprocess
  BackendWasmGC -> WasmGC.backendEmitsSubprocess

-- | 'True' for @JVM@, @CLR@, and @WasmGC@ (no C\/assembly product).
isManagedBackend :: UnifiedBackend -> Bool
isManagedBackend = backendManaged

-- | Parse one lowercase canonical backend name. Fails closed: empty,
-- uppercase, suffixed, and unknown spellings are 'Left', never a
-- silent default. See Note [Unified Backend Registration].
parseBackend :: String -> Either String UnifiedBackend
parseBackend name = case name of
  "clr" -> Right BackendCLR
  "jvm" -> Right BackendJVM
  "llvm" -> Right BackendLLVM
  "ncg" -> Right BackendNCG
  "wasmgc" -> Right BackendWasmGC
  other -> Left ("unknown backend: " ++ other ++ " (want clr|jvm|llvm|ncg|wasmgc)")

-- | Resolve one documented target spelling to its leg (the
-- @--target@ spellings of the in-tree driver). Fails closed on
-- unknown targets. See Note [Unified Backend Registration].
resolveBackendForTarget :: String -> Either String UnifiedBackend
resolveBackendForTarget target = case target of
  "jvm25" -> Right BackendJVM
  "jvm" -> Right BackendJVM
  "clr10" -> Right BackendCLR
  "clr" -> Right BackendCLR
  "wasmgc" -> Right BackendWasmGC
  "llvm-phaseB" -> Right BackendLLVM
  "llvm" -> Right BackendLLVM
  "aarch64-apple-darwin" -> Right BackendNCG
  "ncg" -> Right BackendNCG
  other -> Left ("unknown target: " ++ other ++ " (want jvm25|clr10|wasmgc|llvm-phaseB|aarch64-apple-darwin)")

-- | In-process backend selection by canonical name: the unified @ghc@
-- selects the leg through this total function, never by spawning a
-- compiler subprocess. See Note [Unified Backend Registration].
selectBackend :: String -> Either String UnifiedBackend
selectBackend = parseBackend

-- | Refuse flags the leg cannot honor. @-prof@ is refused on every
-- vanilla leg (profiling is a separate bindist); @-C@\/@-S@ are
-- refused on managed legs (no C or assembly product). Anything else
-- passes with 'Nothing'. See Note [Unified Backend Registration].
backendRefusesFlag :: UnifiedBackend -> String -> Maybe String
backendRefusesFlag backend flag = case flag of
  "-prof" ->
    Just (backendName backend ++ ": -prof requires the separate profiling bindist")
  "-C" -> stopRefusal backend flag
  "-S" -> stopRefusal backend flag
  _other -> Nothing
  where
    stopRefusal leg stop
      | isManagedBackend leg =
          Just (backendName leg ++ ": " ++ stop ++ " is not supported on the managed leg (no C or assembly product)")
      | otherwise = Nothing

-- | Stable comma-separated rendering of the registry (gate golden).
renderRegistry :: String
renderRegistry = intercalate "," (map backendName allBackends)
