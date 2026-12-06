-- SPDX-License-Identifier: Apache-2.0
-- | Typed binding between the unified backend graph
-- (@GHC.Driver.Backend@) and the in-tree MSTG 3.0 pipeline.
--
-- Phase B1+B2 of Goal 0037 (@INV-COMP-007@) links every codegen leg
-- into one upstream-built @ghc@. The registry selects legs by name,
-- but selection alone does not say which in-tree target spelling a
-- leg compiles through, which artifact an emission produces, or under
-- which verifier flags a @.jar@ may be accepted. This module is that
-- binding, and it is total and fail-closed:
--
-- * 'backendTargetSpelling' maps every leg to its canonical in-tree
--   @--target@ spelling (the spellings 'parseInTreeTarget' and
--   'resolveBackendForTarget' both accept). The native leg maps to
--   the short @"ncg"@ alias rather than @"aarch64-apple-darwin"@ so
--   the mapping is one spelling per leg.
-- * 'targetSpellingBackend' is the reverse direction, defined as the
--   registry resolver itself so the two directions cannot drift.
-- * 'backendEmitArtifact' routes the four MSTG-managed legs to their
--   emission artifact (@jar@\/@dll@\/@wasm@\/@bc@). The native leg
--   lowers through upstream GHC NCG directly, outside the MSTG
--   pipeline, so it has no in-tree artifact and is refused rather
--   than silently misrouted to @jvm25@\/@jar@.
-- * 'strictVerifyFlags' \/ 'forbiddenVerifyFlags' \/
--   'checkVerifyArgv' pin the HotSpot strict-verification gate every
--   boot @.jar@ must pass: @-Xverify:all@ is required on the @java@
--   argv and @-Xverify:none@ is forbidden anywhere on it, mirroring
--   the @Loader.check@ strict-verification gate of the @jvm\/compiler@
--   lane. 'JvmBootVerifyCheck.verifyBootJar' builds its argv from
--   these constants instead of a string literal.
--
-- Only @base@ is used: no subprocesses, no toolchain probes at
-- compile time ('INV-COMP-006').
--
-- Note [Unified Backend Pipeline Binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One binding owns three facts that used to live in three places
-- (or nowhere): the canonical per-leg target spelling, the per-leg
-- emission artifact, and the strict @-Xverify@ gate. Callers that
-- need any of them import this module instead of re-deriving the
-- answer from backend names, so a new leg or a renamed spelling
-- fails at this binding first, loudly, rather than miscompiling
-- downstream. The native-leg artifact refusal is the load-bearing
-- case: NCG shares the registry with four managed legs, and the
-- only safe answer for @"what .jar does NCG emit?"@ is 'Left'.
-- See Note [Unified Backend Pipeline Binding].
module UnifiedBackendPipeline
  ( backendTargetSpelling
  , targetSpellingBackend
  , backendEmitArtifact
  , strictVerifyFlags
  , forbiddenVerifyFlags
  , checkVerifyArgv
  ) where

import GHC.Driver.Backend (UnifiedBackend (..), resolveBackendForTarget)

-- | Canonical in-tree @--target@ spelling for a backend leg. Total:
-- every leg has exactly one spelling. The native leg maps to @"ncg"@
-- (the short alias the registry also resolves); it still lowers
-- through upstream NCG, not through MSTG.
-- See Note [Unified Backend Pipeline Binding].
backendTargetSpelling :: UnifiedBackend -> String
backendTargetSpelling BackendCLR = "clr10"
backendTargetSpelling BackendJVM = "jvm25"
backendTargetSpelling BackendLLVM = "llvm-phaseB"
backendTargetSpelling BackendNCG = "ncg"
backendTargetSpelling BackendWasmGC = "wasmgc"

-- | Reverse direction: resolve a @--target@ spelling to its leg.
-- Defined as the registry resolver, so the two directions share one
-- source of truth and cannot drift.
-- See Note [Unified Backend Pipeline Binding].
targetSpellingBackend :: String -> Either String UnifiedBackend
targetSpellingBackend = resolveBackendForTarget

-- | Emission artifact extension for a backend leg through the
-- in-tree MSTG pipeline. The four managed legs lower in linked-in
-- Haskell; the native leg has no MSTG emitter and fails closed.
-- See Note [Unified Backend Pipeline Binding].
backendEmitArtifact :: UnifiedBackend -> Either String String
backendEmitArtifact BackendJVM = Right "jar"
backendEmitArtifact BackendCLR = Right "dll"
backendEmitArtifact BackendWasmGC = Right "wasm"
backendEmitArtifact BackendLLVM = Right "bc"
backendEmitArtifact BackendNCG =
  Left "ncg: the native leg lowers through upstream GHC NCG directly and has no in-tree MSTG emission artifact (refusing rather than misrouting to jvm25/jar)"

-- | Verifier flags every boot-@.jar@ acceptance must carry on the
-- @java@ argv. HotSpot verifies every loaded class exactly like the
-- @Loader.check@ strict-verification gate.
-- See Note [Unified Backend Pipeline Binding].
strictVerifyFlags :: [String]
strictVerifyFlags = ["-Xverify:all"]

-- | Verifier flags that fail a boot-@.jar@ acceptance wherever they
-- appear on the @java@ argv. @-Xverify:none@ disables verification
-- outright and must never be accepted.
-- See Note [Unified Backend Pipeline Binding].
forbiddenVerifyFlags :: [String]
forbiddenVerifyFlags = ["-Xverify:none"]

-- | Gate one @java@ argv for boot-@.jar@ acceptance: every strict
-- flag must be present and no forbidden flag may appear. Fails
-- closed with the offending policy named.
-- See Note [Unified Backend Pipeline Binding].
checkVerifyArgv :: [String] -> Either String ()
checkVerifyArgv argv
  | any (`elem` forbiddenVerifyFlags) argv =
      Left "boot-verify: -Xverify:none is forbidden (strict verification cannot be disabled)"
  | all (`elem` argv) strictVerifyFlags = Right ()
  | otherwise =
      Left "boot-verify: argv lacks -Xverify:all (every loaded class must be strictly verified)"
