-- SPDX-License-Identifier: Apache-2.0
-- | Typed binding between the unified backend graph
-- (@GHC.Driver.Backend@) and the in-tree MSTG 3.0 pipeline.
--
-- Phase B1+B2 of Goal 0037 (@INV-COMP-007@) links every codegen leg
-- into one upstream-built @ghc@. The registry selects legs by name,
-- but selection alone does not say which in-tree target spelling a
-- leg compiles through, which artifact an emission produces, or under
-- which verifier flags a @.jar@ may be accepted. This module is that
-- binding, and it is total and fail-closed. The serializable-stage
-- consumer is @UnifiedMstgPhasePipe@: its @ghc | ghc | ghc@ stage
-- pipe resolves @--to-target@ through 'parseBackendTargetsStrict'
-- here (see Note [W284 Backend Stage Binding] there):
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
  , checkBackendTargetAgreement
  , requiredBackendScript
  , requireBackendScripts
  , checkDuplicateBackends
  , validateBackendLink
  , strictVerifyFlags
  , forbiddenVerifyFlags
  , checkVerifyArgv
  , sortUnifiedBackends
  , parseBackendTargetsStrict
  , resolveBackendFlag
  , renderBackendDispatch
    -- * Pipeline epoch fingerprint (warm-session binding)
  , pipelineEpochLen
  , pipelineFingerprintInput
  , pipelineFingerprint
  , pipelineEpochSha
  , isValidPipelineEpochSha
  , checkPipelineEpochAgreement
  ) where

import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (intercalate, isPrefixOf, nub, sort)
import Data.Word (Word32, Word64, Word8)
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

-- | Agree one backend leg with one target spelling: the spelling
-- must resolve (through the registry, the single source of truth)
-- to exactly the leg it is paired with. A @jvm@ leg paired with a
-- @clr10@ spelling (or any other cross-leg pairing) fails closed,
-- so one leg's object is never emitted under another leg's ABI.
-- An unknown spelling fails with the registry diagnostic.
-- See Note [W184 Backend Link Binding].
checkBackendTargetAgreement :: UnifiedBackend -> String -> Either String ()
checkBackendTargetAgreement leg spelling = case targetSpellingBackend spelling of
  Left err -> Left ("link: " ++ err)
  Right leg'
    | leg' == leg -> Right ()
    | otherwise ->
        Left
          ("link: cross-target mismatch: backend " ++ backendName leg
            ++ " does not serve target spelling " ++ show spelling
            ++ " (it resolves to " ++ backendName leg'
            ++ "; refusing rather than emitting one leg's object under another leg's ABI)")

-- | Linker script required to link one backend leg, if any. The four
-- managed legs assemble their image in linked-in Haskell and need no
-- script; the native leg links through the platform linker pinned by
-- a checked-in script.
-- See Note [W184 Backend Link Binding].
requiredBackendScript :: UnifiedBackend -> Maybe FilePath
requiredBackendScript BackendCLR = Nothing
requiredBackendScript BackendJVM = Nothing
requiredBackendScript BackendLLVM = Nothing
requiredBackendScript BackendWasmGC = Nothing
requiredBackendScript BackendNCG = Just "aarch64-apple-darwin.ld"

-- | Basename of a script path using only @base@. Local helper,
-- total on any string.
-- See Note [W184 Backend Link Binding].
backendScriptBaseName :: FilePath -> FilePath
backendScriptBaseName = reverse . takeWhile (/= '/') . reverse

-- | Refuse a dispatch whose required linker scripts are absent from
-- the supplied script set: the native leg without its link script
-- has no pinned link step and must not emit. Comparison is by
-- basename, so absolute operator paths match. Managed legs always
-- pass. See Note [W184 Backend Link Binding].
requireBackendScripts :: [UnifiedBackend] -> [FilePath] -> Either String ()
requireBackendScripts legs have = case missing of
  [] -> Right ()
  ((leg, need) : _) ->
    Left
      ("link: missing linker script: "
        ++ backendName leg ++ " requires " ++ show need
        ++ " (refusing rather than emitting an unlinked object)")
  where
    haveBase = map backendScriptBaseName have
    missing =
      [ (leg, need)
      | leg <- sortUnifiedBackends legs
      , Just need <- [requiredBackendScript leg]
      , backendScriptBaseName need `notElem` haveBase
      ]

-- | Refuse the same backend leg entering a dispatch twice: a
-- duplicated leg would emit (and manifest) one leg's object twice
-- under one name. 'parseBackendTargetsStrict' already refuses
-- duplicates at the request layer; this pins the invariant for
-- dispatch lists assembled any other way.
-- See Note [W184 Backend Link Binding].
checkDuplicateBackends :: [UnifiedBackend] -> Either String ()
checkDuplicateBackends legs = goDups (sort legs) []
  where
    goDups [] _ = Right ()
    goDups (leg : more) seen
      | leg `elem` seen =
          Left ("dispatch: duplicate backend: " ++ backendName leg)
      | otherwise = goDups more (seen ++ [leg])

-- | Validate one backend link dispatch end to end: refuse a missing
-- request, a leg entered twice, and a missing linker script, in
-- that order, before any emission runs.
-- See Note [W184 Backend Link Binding].
validateBackendLink :: [UnifiedBackend] -> [FilePath] -> Either String ()
validateBackendLink [] _ =
  Left "dispatch: missing backends (need at least one backend leg)"
validateBackendLink legs scripts = do
  _ <- checkDuplicateBackends legs
  requireBackendScripts legs scripts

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
resolveBackendFlag flag
  | "-fbackend=" `isPrefixOf` flag =
      parseBackend (drop (length "-fbackend=") flag)
  | flag == "-fbackend" =
      Left "-fbackend requires a backend name (want -fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc)"
  | otherwise = case flag of
  "-fasm" -> Right BackendNCG
  "-fllvm" -> Right BackendLLVM
  "-fjvm" -> Right BackendJVM
  "-fclr" -> Right BackendCLR
  "-fwasmgc" -> Right BackendWasmGC
  other ->
    Left
      ( "unknown backend flag: " ++ other
          ++ " (want -fasm|-fllvm|-fjvm|-fclr|-fwasmgc|-fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc)"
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

-- ------------------------------------------------------------ epoch fingerprint
-- The pipeline epoch fingerprint binds a warm daemon session to the
-- exact dispatch shape it was warmed under. One fingerprint covers
-- every fact selection alone does not pin: the leg set (name, triple,
-- canonical spelling, emission artifact, required link script) and the
-- strict-verification gate flags. See Note [W288 Daemon Pipeline Epoch Binding].

-- | Length of a pipeline epoch SHA: 16 lowercase hex chars, matching
-- the daemon epoch length ('UnifiedGhcdDaemon.epochShaLen') so a
-- pipeline fingerprint can pin a warm session directly.
-- See Note [W288 Daemon Pipeline Epoch Binding].
pipelineEpochLen :: Int
pipelineEpochLen = 16

-- | Canonical fingerprint input for one dispatch: one row per leg in
-- canonical registry order (@name triple spelling artifact script@,
-- @native@\/@-@ for the leg without an in-tree artifact\/script),
-- then the strict and forbidden verifier flags. Deterministic bytes:
-- identical dispatches render identical input regardless of request
-- order or spelling aliases.
-- See Note [W288 Daemon Pipeline Epoch Binding].
pipelineFingerprintInput :: [UnifiedBackend] -> String
pipelineFingerprintInput legs =
  unlines
    [ backendName leg ++ " " ++ backendTriple leg ++ " "
        ++ backendTargetSpelling leg ++ " " ++ artifactOf leg ++ " "
        ++ scriptOf leg
    | leg <- sortUnifiedBackends legs
    ]
    ++ "verify-all:" ++ intercalate "," strictVerifyFlags ++ "\n"
    ++ "verify-forbidden:" ++ intercalate "," forbiddenVerifyFlags ++ "\n"
  where
    artifactOf leg = case backendEmitArtifact leg of
      Right ext -> ext
      Left _err -> "native"
    scriptOf leg = case requiredBackendScript leg of
      Just script -> script
      Nothing -> "-"

-- | UTF-8 bytes of the fingerprint input (total: surrogates and
-- out-of-range code points become U+FFFD; the canonical input is
-- ASCII by construction, so this is the identity on every real row).
-- See Note [W288 Daemon Pipeline Epoch Binding].
utf8BytesOf :: String -> [Word8]
utf8BytesOf = concatMap encodeChar
  where
    encodeChar :: Char -> [Word8]
    encodeChar c
      | n < 0x80 = [fromIntegral n]
      | n < 0x800 =
          [ 0xC0 .|. fromIntegral (n `shiftR` 6)
          , 0x80 .|. fromIntegral (n .&. 0x3F)
          ]
      | n < 0x10000
      , n < 0xD800 || n >= 0xE000 =
          [ 0xE0 .|. fromIntegral (n `shiftR` 12)
          , 0x80 .|. fromIntegral ((n `shiftR` 6) .&. 0x3F)
          , 0x80 .|. fromIntegral (n .&. 0x3F)
          ]
      | n >= 0x10000 && n <= 0x10FFFF =
          [ 0xF0 .|. fromIntegral (n `shiftR` 18)
          , 0x80 .|. fromIntegral ((n `shiftR` 12) .&. 0x3F)
          , 0x80 .|. fromIntegral ((n `shiftR` 6) .&. 0x3F)
          , 0x80 .|. fromIntegral (n .&. 0x3F)
          ]
      | otherwise = [0xEF, 0xBF, 0xBD]
      where
        n :: Word32
        n = fromIntegral (ord c)

-- | One lowercase hex digit for a masked nibble (0..15). The fallback
-- is unreachable: callers mask to four bits first.
-- See Note [W288 Daemon Pipeline Epoch Binding].
hexDigitLower :: Word64 -> Char
hexDigitLower nibble = case nibble of
  0 -> '0'
  1 -> '1'
  2 -> '2'
  3 -> '3'
  4 -> '4'
  5 -> '5'
  6 -> '6'
  7 -> '7'
  8 -> '8'
  9 -> '9'
  10 -> 'a'
  11 -> 'b'
  12 -> 'c'
  13 -> 'd'
  14 -> 'e'
  15 -> 'f'
  _ -> '0'

-- | 64-bit FNV-1a over the canonical fingerprint input, rendered as
-- 'pipelineEpochLen' lowercase hex digits. Order-independent (the
-- input is canonicalized) and alias-independent (spellings resolve to
-- legs before rendering).
-- See Note [W288 Daemon Pipeline Epoch Binding].
pipelineFingerprint :: [UnifiedBackend] -> String
pipelineFingerprint legs =
  let digest = foldl step 14695981039346656037 (utf8BytesOf (pipelineFingerprintInput legs))
  in [hexDigitLower ((digest `shiftR` shift) .&. 0xf) | shift <- [60, 56 .. 0]]
  where
    step :: Word64 -> Word8 -> Word64
    step acc byte = (acc `xor` fromIntegral byte) * 1099511628211

-- | The pipeline epoch SHA for one dispatch: the fingerprint itself
-- (its 64-bit rendering is exactly 'pipelineEpochLen' hex chars), so
-- a daemon warm session pinned to an epoch SHA can be bound to this
-- dispatch with 'checkPipelineEpochAgreement'.
-- See Note [W288 Daemon Pipeline Epoch Binding].
pipelineEpochSha :: [UnifiedBackend] -> String
pipelineEpochSha = pipelineFingerprint

-- | True only for exact pipeline epoch SHAs: 16 lowercase hex chars
-- and nothing else (same rule as the daemon epoch guard).
-- See Note [W288 Daemon Pipeline Epoch Binding].
isValidPipelineEpochSha :: String -> Bool
isValidPipelineEpochSha sha =
  length sha == pipelineEpochLen && all isHexLower sha
  where
    isHexLower c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Bind one pinned epoch SHA to one dispatch: refuse an empty
-- dispatch (no pipeline identity to bind), a malformed epoch, and any
-- fingerprint mismatch, naming the offending values. A warm session
-- whose epoch does not match the requested dispatch fails closed
-- here instead of serving artifacts compiled under another pipeline.
-- See Note [W288 Daemon Pipeline Epoch Binding].
checkPipelineEpochAgreement :: String -> [UnifiedBackend] -> Either String ()
checkPipelineEpochAgreement sha legs
  | null legs =
      Left "epoch: missing backends (a warm session needs a non-empty pipeline dispatch)"
  | not (isValidPipelineEpochSha sha) =
      Left
        ("epoch: malformed pipeline epoch " ++ show sha
          ++ " (want 16 lowercase hex chars)")
  | sha == pipelineEpochSha legs = Right ()
  | otherwise =
      Left
        ("epoch: warm-session mismatch: pinned epoch " ++ sha
          ++ " does not match pipeline fingerprint " ++ pipelineEpochSha legs
          ++ " for this dispatch (refusing rather than serving artifacts compiled under another pipeline)")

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
--
-- Note [W184 Backend Link Binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Dispatch validation is fail-closed on three defect classes that
-- selection alone cannot catch:
--
-- * Cross-target pairs: 'checkBackendTargetAgreement' refuses a
--   backend leg paired with a target spelling that resolves to a
--   different leg, so one leg's object is never emitted under
--   another leg's ABI.
-- * Missing linker scripts: 'requiredBackendScript' pins which legs
--   need a link script (the native leg only; the managed legs
--   assemble their image in-process), and 'requireBackendScripts'
--   refuses a dispatch whose script set lacks one.
-- * Duplicate entry legs: 'checkDuplicateBackends' refuses the same
--   leg entered twice, pinning for hand-assembled dispatch lists
--   the invariant 'parseBackendTargetsStrict' already enforces at
--   the request layer.
--
-- 'validateBackendLink' runs all three (missing request first,
-- then duplicates, then scripts) before any emission runs.
-- See Note [W184 Backend Link Binding].
--
-- Note [W288 Daemon Pipeline Epoch Binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A warm daemon session is only valid for the dispatch shape it was
-- warmed under. 'pipelineFingerprintInput' renders that shape
-- canonically (legs in registry order with name, triple, spelling,
-- artifact and required script, plus the strict\/forbidden verifier
-- flags), and 'pipelineFingerprint' hashes it to a 16-hex epoch SHA —
-- the same shape the daemon epoch guard accepts
-- ('UnifiedGhcdDaemon.isValidEpochSha'), so a pipeline fingerprint
-- can pin a warm session without a second spelling of the rule.
-- 'checkPipelineEpochAgreement' is the fail-closed gate: empty
-- dispatch, malformed epoch, and mismatch all refuse with the
-- offending values named. The daemon folds the fingerprint into its
-- warm-cache key and refuses a pinned-epoch session whose requested
-- dispatch fingerprints differently; 'WayDynShim.planDynTooShimForEpoch'
-- applies the same epoch shape before planning legacy links.
-- See Note [W288 Daemon Pipeline Epoch Binding].
