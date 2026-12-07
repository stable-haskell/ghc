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
  , sortUnifiedBackends
  , parseBackendTargetsStrict
  , resolveBackendFlag
  , renderBackendDispatch
  ) where

import Data.List (nub, sort)
import GHC.Driver.Backend
  ( UnifiedBackend (..)
  , backendName
  , backendTriple
  , parseBackend
  , resolveBackendForTarget
  )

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

-- | Canonicalize a backend request for @-jN@ execution: deduplicate
-- and sort into stable registry order so every worker order
-- dispatches identically.
-- See Note [W185 Unified Backend Dispatch].
sortUnifiedBackends :: [UnifiedBackend] -> [UnifiedBackend]
sortUnifiedBackends = sort . nub

-- | Resolve one GHC-compatible @-f@ codegen switch to its leg
-- (@-fasm@ to 'BackendNCG', @-fllvm@ to 'BackendLLVM', @-fjvm@ to
-- 'BackendJVM', @-fclr@ to 'BackendCLR', @-fwasmgc@ to
-- 'BackendWasmGC'). Anything else is 'Left', never a silent default.
-- See Note [W190 Unified Backend Dispatch Cutover].
resolveBackendFlag :: String -> Either String UnifiedBackend
resolveBackendFlag flag = case flag of
  "-fasm" -> Right BackendNCG
  "-fllvm" -> Right BackendLLVM
  "-fjvm" -> Right BackendJVM
  "-fclr" -> Right BackendCLR
  "-fwasmgc" -> Right BackendWasmGC
  other ->
    Left
      ( "unknown backend flag: " ++ other
          ++ " (want -fasm|-fllvm|-fjvm|-fclr|-fwasmgc)"
      )

-- | Strictly validate a multi-backend dispatch request. Each item is
-- a @--backend@ name, a @--target@ spelling, or a GHC-compatible @-f@
-- codegen switch (all three resolve through the registry, so aliases
-- of one leg count as duplicates). Fails closed on a missing
-- request, an empty or unknown item, and a duplicated leg, and
-- returns canonical registry order ('sortUnifiedBackends') so @-j1@
-- and @-j8@ dispatch identically.
-- See Notes [W185 Unified Backend Dispatch] and
-- [W190 Unified Backend Dispatch Cutover].
parseBackendTargetsStrict :: [String] -> Either String [UnifiedBackend]
parseBackendTargetsStrict [] =
  Left
    "dispatch: missing backends (want one of clr|jvm|llvm|ncg|wasmgc or a --target spelling)"
parseBackendTargetsStrict items = do
  legs <- mapM resolveOne items
  checkDuplicates legs
  Right (sortUnifiedBackends legs)
  where
    resolveOne "" =
      Left
        "dispatch: empty backend spelling (want clr|jvm|llvm|ncg|wasmgc or a --target spelling)"
    resolveOne item = case parseBackend item of
      Right leg -> Right leg
      Left _err -> case resolveBackendForTarget item of
        Right leg -> Right leg
        Left _targetErr -> resolveBackendFlag item
    checkDuplicates legs = goDups legs []
      where
        goDups [] _ = Right ()
        goDups (leg : more) seen
          | leg `elem` seen =
              Left ("dispatch: duplicate backend: " ++ backendName leg)
          | otherwise = goDups more (leg : seen)

-- | Deterministic one-row-per-leg dispatch rendering: @\<name\>
-- \<triple\> \<artifact\>@ lines sorted by leg name, so the rendered
-- bytes are identical regardless of the @-jN@ completion order that
-- produced the request. The native leg has no in-tree emission
-- artifact and renders @native@ (it lowers through upstream NCG).
-- See Note [W185 Unified Backend Dispatch].
renderBackendDispatch :: [UnifiedBackend] -> String
renderBackendDispatch legs =
  unlines
    [ backendName leg ++ "  " ++ backendTriple leg ++ "  " ++ artifactOf leg
    | leg <- sortUnifiedBackends legs
    ]
  where
    artifactOf leg = case backendEmitArtifact leg of
      Right ext -> ext
      Left _err -> "native"

-- Note [W185 Unified Backend Dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This binding owns the multi-backend dispatch the single binary
-- needs beyond one-leg spelling and artifact lookups: strict
-- request validation ('parseBackendTargetsStrict'), canonical
-- request order ('sortUnifiedBackends'), and order-independent
-- dispatch rendering ('renderBackendDispatch'). Every one of the
-- five legs participates: 'parseBackendTargetsStrict' accepts each
-- @--backend@ name, each @--target@ spelling, and each
-- GHC-compatible @-f@ switch through the registry (see
-- 'resolveBackendFlag'), and 'renderBackendDispatch' renders all five
-- rows (the native leg renders @native@: it has no in-tree artifact by
-- 'backendEmitArtifact'). Refusals name the offending item; nothing
-- here defaults, aliases silently, or reorders silently.
-- See Notes [W185 Unified Backend Dispatch] and
-- [W190 Unified Backend Dispatch Cutover].

-- Note [W190 Unified Backend Dispatch Cutover]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified single binary (Goal 0037, INV-COMP-007) dispatches the
-- GHC-compatible @-f@ codegen switches (@-fasm@, @-fllvm@, @-fjvm@,
-- @-fclr@, @-fwasmgc@) through the same strict request path as
-- @--backend@ names and @--target@ spellings. 'resolveBackendFlag' is
-- the total, fail-closed mapping from switch to leg; it is the last
-- resolver tried by 'parseBackendTargetsStrict', so a bare name or
-- target spelling still resolves exactly as before and an unknown
-- @-f@ switch (or a bare @-f@) fails with the flag diagnostic rather
-- than the target one. Aliases keep counting as duplicates across
-- all three spellings (@-fjvm@ with @jvm@, @-fasm@ with @ncg@), and
-- the canonical registry order is unchanged, so @-jN@ completion
-- order and 'renderBackendDispatch' bytes are identical with or
-- without @-f@ inputs.
-- See Note [W190 Unified Backend Dispatch Cutover].
