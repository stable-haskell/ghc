-- SPDX-License-Identifier: Apache-2.0
-- | Composable frontend phase hooks ('GhcJvm.Frontend.PhaseHooks').
--
-- This module is the zero-collision plug-in seam for the installed
-- compiler frontend: every track that used to touch the shared
-- chokepoint driver (@frontend\/app\/Main.hs@) registers a
-- 'FrontendPhaseHooks' value here instead, and the driver applies it.
-- The record is total, pure, and monoidally combinable
-- ('noopFrontendPhaseHooks' is the identity, 'chainFrontendPhaseHooks'
-- is associative composition), so standalone engines (@NativeUnlit@ \/
-- @NativeHsCpp@ preprocessing, @PureTH@ splicing, @CoreSemHasher@
-- early-cutoff, @.pkg-cas@ interface lookup, post-unarise observation
-- and lint) compose without editing the driver.
--
-- See Note [DriverPhaseHooks Composition Order] in DriverPhaseHooks.
--
-- Note [Frontend PhaseHooks Seam]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The five fields run in a fixed canonical order, also recorded in
-- 'frontendHookOrder' so engines and tests can verify it
-- deterministically:
--
-- 1. 'fphPreprocess': in-memory @.hs@ \/ @.lhs@ \/ @CPP@ source
--    transformation (the @NativeUnlit@ \/ @NativeHsCpp@ zero-tmp plug-in
--    point). The default is pass-through identity.
-- 2. 'fphSplicePureTh': hermetic @PureTH@ splice \/ @QuasiQuoter@
--    evaluation (the @PureThImpurityGate@ + @PureThBcoV2Eval@ plug-in
--    point). Impure @runIO@ must fail closed: return
--    @Left 'PhaseHookRefusal'@ deterministically, never throw and never
--    perform the effect.
-- 3. 'fphCoreSemCas': post-desugar @Core@ SCC early-cutoff \/ cache
--    lookup and store (the @CoreSemHasher@ plug-in point).
--    @CasMiss@ means "compile normally"; @CasHit@ carries the cached
--    artefact.
-- 4. 'fphPackageLookup': @.pkg-cas@ zero-copy interface lookup before
--    the legacy @.hi@ fallback. @PackageMiss@ means "fall back".
-- 5. 'fphPostExportJstg': post-unarise @JSTG@ \/ @MSTG@ observation and
--    lint (the lint \/ cost-centre-stamp plug-in point). The hook
--    observes and may rewrite the document, never the driver flags.
--
-- 'chainFrontendPhaseHooks' runs the first hooks, then the second
-- hooks, field by field, and short-circuits fail-closed on the first
-- @Left 'PhaseHookRefusal'@. Lookup fields ('fphCoreSemCas',
-- 'fphPackageLookup') always run both hooks in order unless the first
-- refuses: the first hit wins, and a refusal anywhere in the chain
-- fails the whole composition closed.
module GhcJvm.Frontend.PhaseHooks
  ( PhaseHookRefusal (..)
  , PreprocessHook
  , SpliceHook
  , CoreSemCasHook
  , PackageLookupHook
  , PostExportHook
  , CasLookup (..)
  , PackageHit (..)
  , FrontendPhaseHooks (..)
  , HookOrder
  , frontendHookOrder
  , noopFrontendPhaseHooks
  , chainFrontendPhaseHooks
  ) where

-- | A deterministic, fail-closed hook refusal. The stage names the
-- hook field that refused (one of 'frontendHookOrder'); the reason is
-- a human-readable attribution carried into driver diagnostics.
data PhaseHookRefusal = PhaseHookRefusal
  { phrStage :: String
  , phrReason :: String
  }
  deriving (Eq, Show)

-- | In-memory source transformation: the file path as spelled plus
-- the current source text, returning the replacement source text.
-- @NativeUnlit@ \/ @NativeHsCpp@ plug-in point; default is identity.
type PreprocessHook = FilePath -> String -> Either PhaseHookRefusal String

-- | Hermetic splice evaluation: the module name plus the current
-- source text, returning the spliced source text. The
-- @PureThImpurityGate@ + @PureThBcoV2Eval@ plug-in point; impure
-- @runIO@ fails closed with @Left 'PhaseHookRefusal'@.
type SpliceHook = String -> String -> Either PhaseHookRefusal String

-- | Post-desugar @Core@ SCC lookup: the module name plus the @Core@
-- text, returning a cache verdict. The @CoreSemHasher@ plug-in point;
-- @CasMiss@ compiles normally.
data CasLookup
  = CasMiss
  | CasHit String
  deriving (Eq, Show)

-- | Post-desugar @Core@ SCC early-cutoff \/ cache lookup and store
-- (see 'CasLookup').
type CoreSemCasHook = String -> String -> Either PhaseHookRefusal CasLookup

-- | @.pkg-cas@ interface lookup verdict: @PackageMiss@ falls back to
-- the legacy @.hi@ read; @PackageFound@ carries the zero-copy
-- interface bytes.
data PackageHit
  = PackageMiss
  | PackageFound String
  deriving (Eq, Show)

-- | @.pkg-cas@ zero-copy interface lookup before the legacy @.hi@
-- fallback (see 'PackageHit').
type PackageLookupHook = String -> Either PhaseHookRefusal PackageHit

-- | Post-unarise observation and lint: the module name plus the
-- exported @JSTG@ \/ @MSTG@ document, returning the document to keep.
-- The post-export lint \/ cost-centre-stamp plug-in point.
type PostExportHook = String -> String -> Either PhaseHookRefusal String

-- | The complete frontend hook record. Every field is total: a hook
-- transforms, answers, or refuses with @Left 'PhaseHookRefusal'@;
-- hooks never throw and never perform I\/O.
data FrontendPhaseHooks = FrontendPhaseHooks
  { fphPreprocess :: PreprocessHook
  , fphSplicePureTh :: SpliceHook
  , fphCoreSemCas :: CoreSemCasHook
  , fphPackageLookup :: PackageLookupHook
  , fphPostExportJstg :: PostExportHook
  }

-- | Canonical hook execution order (stage names in run order).
-- See Note [Frontend PhaseHooks Seam].
type HookOrder = [String]

-- | The canonical hook execution order: preprocess, splice, Core
-- @H_sem@ lookup, package lookup, post-export observation.
frontendHookOrder :: HookOrder
frontendHookOrder =
  [ "fphPreprocess"
  , "fphSplicePureTh"
  , "fphCoreSemCas"
  , "fphPackageLookup"
  , "fphPostExportJstg"
  ]

-- | The identity hooks: pass-through transformations and cache
-- misses, so the driver behaves exactly as if no hooks existed.
noopFrontendPhaseHooks :: FrontendPhaseHooks
noopFrontendPhaseHooks = FrontendPhaseHooks
  { fphPreprocess = \_path contents -> Right contents
  , fphSplicePureTh = \_modName source -> Right source
  , fphCoreSemCas = \_modName _core -> Right CasMiss
  , fphPackageLookup = \_modName -> Right PackageMiss
  , fphPostExportJstg = \_modName document -> Right document
  }

-- | Compose two hook records: the first record's hooks run, then the
-- second record's hooks run on the threaded result, field by field.
-- The first @Left 'PhaseHookRefusal'@ short-circuits the whole field
-- fail-closed. Lookup fields always run both hooks in order unless
-- the first refuses; the first hit wins.
chainFrontendPhaseHooks :: FrontendPhaseHooks -> FrontendPhaseHooks -> FrontendPhaseHooks
chainFrontendPhaseHooks first second = FrontendPhaseHooks
  { fphPreprocess = \path contents ->
      case fphPreprocess first path contents of
        Left refusal -> Left refusal
        Right mid -> fphPreprocess second path mid
  , fphSplicePureTh = \modName source ->
      case fphSplicePureTh first modName source of
        Left refusal -> Left refusal
        Right mid -> fphSplicePureTh second modName mid
  , fphCoreSemCas = \modName core ->
      case fphCoreSemCas first modName core of
        Left refusal -> Left refusal
        Right CasMiss -> fphCoreSemCas second modName core
        Right firstHit ->
          either Left (lookupHitWins firstHit) (fphCoreSemCas second modName core)
  , fphPackageLookup = \modName ->
      case fphPackageLookup first modName of
        Left refusal -> Left refusal
        Right PackageMiss -> fphPackageLookup second modName
        Right firstHit ->
          either Left (packageHitWins firstHit) (fphPackageLookup second modName)
  , fphPostExportJstg = \modName document ->
      case fphPostExportJstg first modName document of
        Left refusal -> Left refusal
        Right mid -> fphPostExportJstg second modName mid
  }

-- | First lookup hit wins; the second hook has already run in order,
-- so its verdict is observed only for refusal (handled by 'either'
-- above). The name is bound (not a wildcard) so silent catch-alls
-- stay impossible.
lookupHitWins :: CasLookup -> CasLookup -> Either PhaseHookRefusal CasLookup
lookupHitWins firstHit _secondHit = Right firstHit

-- | First package hit wins (see 'lookupHitWins').
packageHitWins :: PackageHit -> PackageHit -> Either PhaseHookRefusal PackageHit
packageHitWins firstHit _secondHit = Right firstHit
