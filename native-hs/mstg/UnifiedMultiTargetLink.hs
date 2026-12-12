-- SPDX-License-Identifier: Apache-2.0
-- | Unified multi-target link phase: one pruned MSTG module fanned out to
-- four verified target objects.
--
-- * 'LinkJvmJar': executable @ClassFile v69@ JAR, assembled by the
--   pure-Haskell ZIP writer (no @jar@ subprocess, INV-COMP-006).
-- * 'LinkCilDll': verified ECMA-335 @PE32+@ @.dll@ plus the
--   @.runtimeconfig.json@ sidecar pinning @.NET 10@.
-- * 'LinkWasmGc': deterministic @.wasm@ image for the entry closure.
-- * 'LinkDarwinMachO': @Mach-O@ executable (@arm64@, entry @_main@).
--
-- 'linkModules' merges input modules, normalizes alternative order,
-- unboxes a boxed-@Int@ entry, prunes to the entry-reachable slice,
-- enforces top-level name uniqueness, then runs the per-target 'MstgOpt'
-- pipeline and backend emission with magic-byte verification. Every byte
-- is produced by linked-in Haskell: no subprocess is ever spawned. Only
-- @base@, @bytestring@ and @containers@ are used.
module UnifiedMultiTargetLink
  ( LinkTarget (..)
  , allLinkTargets
  , sortLinkTargets
  , validateLinkTargetRequest
  , parseLinkTargetsStrict
  , linkTargetSpellings
  , validateLinkInputs
  , checkUniformModuleTarget
  , checkDuplicateEntryUnits
  , requiredLinkScript
  , allRequiredLinkScripts
  , requireLinkScripts
  , linkTargetName
  , linkTargetExtension
  , linkTargetProfile
  , multiTargetOfLinkTarget
  , linkTargetOfMultiTarget
  , linkTargetsOfMultiTargets
  , parseLinkTarget
  , LinkOptions (..)
  , defaultLinkOptions
  , LinkArtifact (..)
  , artifactFileName
  , resolveEntry
  , resolveWasmEntry
  , prepareForLink
  , emitLinkTarget
  , checkArtifactForTarget
  , checkArtifactsForTargets
  , validateLinkArtifactSet
  , linkModules
  , linkManifest
  , digestBytes
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.List (intercalate, nub, sort)
import Data.Word (Word8)
import CilDllWriter (writeRuntimeConfig)
import CodeAtom (ArchABI (..), linkReachable)
import DeclSccTargets (cilModule, wasmGcModule)
import JvmProductionLower (lowerProductionModule, prodClasses, productionJar)
import JvmRtsAbi (RtsAbi (..), assertNoBridgeRt, defaultRtsAbi)
import MachOWriter (emitMachOWithGot)
import MstgAst
import MstgCasHasher (hashRaw, hashToHex)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToArm64Atoms (CompiledNative (..), compileMstgModuleWithEntry)
import MstgToCilDll (mstgToDll)
import MstgToJvmClass (jvmAssembleJar, mstgToJvmProgram)
import MstgToWasmGc (compileModule)
import StgMultiTargetPipeline
  ( MultiTarget (..)
  , PipelineOpts (..)
  , prepareLinkedModule
  , targetName
  , targetProfile
  , targetSuffix
  )
import WasmGcBinaryWriter (writeWasm)

-- ---------------------------------------------------------------------------
-- Targets
-- ---------------------------------------------------------------------------

-- | The four linked target objects.
data LinkTarget
  = LinkJvmJar
  | LinkCilDll
  | LinkWasmGc
  | LinkDarwinMachO
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every target, in stable emission order.
allLinkTargets :: [LinkTarget]
allLinkTargets = [minBound .. maxBound]

-- | Stable target id used in artifact file names.
linkTargetName :: LinkTarget -> String
linkTargetName LinkJvmJar = "jvm-jar"
linkTargetName LinkCilDll = "cil-dll"
linkTargetName LinkWasmGc = "wasm-gc"
linkTargetName LinkDarwinMachO = "darwin-arm64"

-- | Artifact file extension (without the dot). Delegates to the
-- pipeline suffix table ('targetSuffix') through
-- 'multiTargetOfLinkTarget' so the link and pipeline artifact names
-- cannot drift (see Note [W287 Unified Multi-Target Routing]).
linkTargetExtension :: LinkTarget -> String
linkTargetExtension target = case targetSuffix (multiTargetOfLinkTarget target) of
  ('.' : rest) -> rest
  suffix -> suffix

-- | Optimizer profile per target. Delegates to the single pipeline
-- profile table ('targetProfile'): managed JIT targets keep their
-- platform profile; the native leg optimizes under the LLVM Phase B
-- profile, matching the native codegenerators.
linkTargetProfile :: LinkTarget -> TargetProfile
linkTargetProfile = targetProfile . multiTargetOfLinkTarget

-- | The pipeline leg of one link leg: the four link legs are the
-- @jvm-jar@, @cil-dll@, @wasm-gc@ and @arm64-macho@ subset of the
-- eight-leg pipeline table. Total on 'LinkTarget'.
-- See Note [W287 Unified Multi-Target Routing].
multiTargetOfLinkTarget :: LinkTarget -> MultiTarget
multiTargetOfLinkTarget LinkJvmJar = TargetJvmJar
multiTargetOfLinkTarget LinkCilDll = TargetCilDll
multiTargetOfLinkTarget LinkWasmGc = TargetWasmGc
multiTargetOfLinkTarget LinkDarwinMachO = TargetArm64Macho

-- | The link leg of one pipeline target, when the pipeline leg is
-- one of the four link legs; the ELF\\/PE object legs and @llvm-bc@
-- have no link leg and map to 'Nothing' rather than forcing a
-- misrouted emission. Total on 'MultiTarget'.
linkTargetOfMultiTarget :: MultiTarget -> Maybe LinkTarget
linkTargetOfMultiTarget TargetJvmJar = Just LinkJvmJar
linkTargetOfMultiTarget TargetCilDll = Just LinkCilDll
linkTargetOfMultiTarget TargetWasmGc = Just LinkWasmGc
linkTargetOfMultiTarget TargetArm64Macho = Just LinkDarwinMachO
linkTargetOfMultiTarget TargetArm64Elf = Nothing
linkTargetOfMultiTarget TargetX86_64Elf = Nothing
linkTargetOfMultiTarget TargetX86_64Pe = Nothing
linkTargetOfMultiTarget TargetLlvmBc = Nothing
-- Explicit 'Nothing' arms, no catch-all (INV-QUAL-004): the four
-- pipeline-only legs are named so a fifth 'LinkTarget' leg or a new
-- 'MultiTarget' leg fails -Wincomplete-uni-patterns under -Werror
-- until both tables are deliberately extended together.
-- See Note [W296 Strict Resolved Target Request].

-- | Project a pipeline request onto link legs: every requested leg
-- must have one, in request order. A pipeline-only leg
-- (@arm64-elf@, @x86_64-elf@, @x86_64-pe@, @llvm-bc@) refuses the
-- whole projection by name instead of being silently dropped.
linkTargetsOfMultiTargets :: [MultiTarget] -> Either String [LinkTarget]
linkTargetsOfMultiTargets = mapM project
  where
    project target = case linkTargetOfMultiTarget target of
      Just leg -> Right leg
      Nothing ->
        Left
          ("link: pipeline target " ++ targetName target
            ++ " has no link leg (want a subset of jvm-jar|cil-dll|wasm-gc|arm64-macho)")

-- | Every spelling that selects one link leg: the link leg's own
-- name, the canonical pipeline name of its pipeline counterpart
-- ('targetName' over 'multiTargetOfLinkTarget' -- so @arm64-macho@
-- selects the leg the link table calls @darwin-arm64@), and the
-- composable-pipe aliases the pipeline accepts (@jvm@, @clr@,
-- @wasmgc@). One shared spelling table: the driver, the pipeline,
-- and the link can never drift on what a leg is called.
-- See Note [W291 Unified Link Preparation].
linkTargetSpellings :: LinkTarget -> [String]
linkTargetSpellings target =
  nub (linkTargetName target : targetName (multiTargetOfLinkTarget target) : pipeAliases target)
  where
    pipeAliases LinkJvmJar = ["jvm"]
    pipeAliases LinkCilDll = ["clr"]
    pipeAliases LinkWasmGc = ["wasmgc"]
    pipeAliases LinkDarwinMachO = []

-- | Parse @--target@: one concrete name or @all@. Accepts every
-- spelling in 'linkTargetSpellings' (link names, canonical pipeline
-- names, and pipe aliases), so @--target=arm64-macho@ and
-- @--target=darwin-arm64@ route to the same leg; unknown spellings
-- fail closed naming the canonical set.
parseLinkTarget :: String -> Either String [LinkTarget]
parseLinkTarget "all" = Right allLinkTargets
parseLinkTarget name =
  case [target | target <- allLinkTargets, name `elem` linkTargetSpellings target] of
    [target] -> Right [target]
    _ ->
      Left
        ("unknown link target: " ++ name
          ++ " (want jvm-jar|cil-dll|wasm-gc|darwin-arm64|arm64-macho|all|jvm|clr|wasmgc)")

-- | Canonicalize a link-target request for @-jN@ execution:
-- deduplicate and sort into stable emission order so every worker
-- order produces identical artifact sequences and manifests.
-- See Note [W185 Strict Multi-Target Link].
sortLinkTargets :: [LinkTarget] -> [LinkTarget]
sortLinkTargets = sort . nub

-- | Fail-closed validation of an already-parsed link request at the
-- library boundary: no targets and duplicated legs refuse (naming
-- the leg); otherwise the request passes through in canonical
-- emission order. Twin of the pipeline 'validateTargetRequest':
-- 'linkModules' canonicalized silently before, so @[]@ emitted zero
-- artifacts as a successful link and duplicates were dropped.
-- See Note [W293 Strict Link Target Request].
validateLinkTargetRequest :: [LinkTarget] -> Either String [LinkTarget]
validateLinkTargetRequest [] =
  Left "link: missing link targets (want jvm-jar|cil-dll|wasm-gc|darwin-arm64)"
validateLinkTargetRequest targets = case firstDuplicate (sort targets) of
  Just dup -> Left ("link: duplicate link target: " ++ linkTargetName dup)
  Nothing -> Right (sortLinkTargets targets)
  where
    firstDuplicate (a : b : rest)
      | a == b = Just a
      | otherwise = firstDuplicate (b : rest)
    firstDuplicate _ = Nothing
--
-- Note [W293 Strict Link Target Request]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'parseLinkTargetsStrict' refused malformed spellings at the CLI
-- boundary, but 'linkModules' itself accepted @[]@ and duplicated
-- legs from any programmatic caller, emitting nothing (or a
-- deduplicated subset) as success. 'linkModules' now validates its
-- request through 'validateLinkTargetRequest' before any input,
-- script, or emission step, matching the pipeline contract exactly.
-- See Note [W293 Strict Link Target Request].

-- | Strictly validate a multi-target link request. Fails closed on a
-- missing request (no targets at all), an empty spelling, an unknown
-- spelling, and a duplicated leg (@all@ counts once per leg, so
-- @["all", "jvm-jar"]@ is a duplicate). Expands @all@ and returns
-- the legs in canonical emission order ('sortLinkTargets') so @-j1@
-- and @-j8@ link byte-identical bytes.
-- See Note [W185 Strict Multi-Target Link].
parseLinkTargetsStrict :: [String] -> Either String [LinkTarget]
parseLinkTargetsStrict [] =
  Left
    "link: missing link targets (want one of jvm-jar|cil-dll|wasm-gc|darwin-arm64|all)"
parseLinkTargetsStrict spellings = do
  expanded <- concat <$> mapM expandOne spellings
  checkDuplicates expanded
  Right (sortLinkTargets expanded)
  where
    expandOne "" =
      Left
        "link: empty link target spelling (want jvm-jar|cil-dll|wasm-gc|darwin-arm64|all)"
    expandOne spelling = parseLinkTarget spelling
    checkDuplicates legs = goDups legs []
      where
        goDups [] _ = Right ()
        goDups (leg : more) seen
          | leg `elem` seen =
              Left ("link: duplicate link target: " ++ linkTargetName leg)
          | otherwise = goDups more (leg : seen)

-- | Refuse a link with no input modules before merge, normalize,
-- unbox, prune, or uniqueness runs: an empty link has no entry to
-- resolve and no bytes to emit. Passes the modules through unchanged
-- otherwise. See Note [W185 Strict Multi-Target Link].
validateLinkInputs :: [MstgModule] -> Either String [MstgModule]
validateLinkInputs [] =
  Left "link: missing link inputs (need at least one MSTG module)"
validateLinkInputs mms = Right mms

-- | Refuse input modules that disagree on their MSTG target: one module
-- produced under @jvm25@ and another under @clr10@ are objects for
-- different ABI profiles, and merging them would emit one target's
-- object from another target's bytes. Modules with an empty target
-- (unspecified) agree with everything; two distinct non-empty targets
-- fail closed. See Note [W184 Multi-Target Link Hardening].
checkUniformModuleTarget :: [MstgModule] -> Either String ()
checkUniformModuleTarget mms = case distinctTargets of
  (_ : _ : _) ->
    Left
      ("link: cross-target object mismatch: input modules disagree on MSTG target "
        ++ intercalate " vs " distinctTargets
        ++ " (refusing rather than mixing objects across ABI profiles)")
  _ -> Right ()
  where
    distinctTargets =
      nub (sort [target | mm <- mms, let target = mstgTarget mm, not (null target)])

-- | Refuse the same compilation unit entering the link twice: two
-- inputs sharing one @(unit, name)@ pair are one unit linked twice,
-- and merging the unit with itself duplicates (rather than shares)
-- its top-level bindings downstream. Distinct units pass through
-- unchanged. See Note [W184 Multi-Target Link Hardening].
checkDuplicateEntryUnits :: [MstgModule] -> Either String ()
checkDuplicateEntryUnits mms = case firstDup sortedKeys of
  Just (unit, name) ->
    Left
      ("link: duplicate entry unit: " ++ unit ++ ":" ++ name
        ++ " enters the link twice (refusing rather than merging one unit twice)")
  Nothing -> Right ()
  where
    sortedKeys = sort [(mstgUnit mm, mstgName mm) | mm <- mms]
    firstDup (a : b : rest)
      | a == b = Just a
      | otherwise = firstDup (b : rest)
    firstDup _ = Nothing

-- | Linker script required to link one target leg, if any. The
-- self-describing image legs (@jar@, @dll@) assemble their container
-- in linked-in Haskell and need no script; the native-image legs
-- lower through an external link step pinned by a checked-in script.
-- See Note [W184 Multi-Target Link Hardening].
requiredLinkScript :: LinkTarget -> Maybe FilePath
requiredLinkScript LinkJvmJar = Nothing
requiredLinkScript LinkCilDll = Nothing
requiredLinkScript LinkWasmGc = Just "wasmgc-link.ld"
requiredLinkScript LinkDarwinMachO = Just "darwin-arm64-link.ld"

-- | Every linker script any leg can require, in stable target order.
-- The default link options carry exactly this set, so default links
-- keep passing while an operator-supplied script set is checked
-- against it. See Note [W184 Multi-Target Link Hardening].
allRequiredLinkScripts :: [FilePath]
allRequiredLinkScripts =
  [script | target <- allLinkTargets, Just script <- [requiredLinkScript target]]

-- | Basename of a script path using only @base@: @takeFileName@
-- would drag in @filepath@ and falsify the module header. Local
-- helper, total on any string.
-- See Note [W184 Multi-Target Link Hardening].
scriptBaseName :: FilePath -> FilePath
scriptBaseName = reverse . takeWhile (/= '/') . reverse

-- | Refuse a link whose required linker scripts are absent from the
-- supplied script set: a native-image leg without its link script
-- has no pinned link step and must not emit an unlinked object.
-- Comparison is by basename, so operator-supplied absolute paths
-- match the required script names. Legs needing no script always
-- pass. See Note [W184 Multi-Target Link Hardening].
requireLinkScripts :: [LinkTarget] -> [FilePath] -> Either String ()
requireLinkScripts targets have = case missing of
  [] -> Right ()
  ((target, need) : _) ->
    Left
      ("link: missing linker script: "
        ++ linkTargetName target ++ " requires " ++ show need
        ++ " (refusing rather than emitting an unlinked object)")
  where
    haveBase = map scriptBaseName have
    missing =
      [ (target, need)
      | target <- sortLinkTargets targets
      , Just need <- [requiredLinkScript target]
      , scriptBaseName need `notElem` haveBase
      ]

-- Note [W185 Strict Multi-Target Link]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified @ghc@ links one pruned MSTG module to every requested
-- target object, possibly across @-jN@ workers. The request layer is
-- fail-closed: 'parseLinkTargetsStrict' refuses a missing request,
-- empty or unknown spellings, and duplicated legs, and returns
-- canonical emission order; 'validateLinkInputs' refuses an
-- input-less link before merge runs; and 'linkModules' canonicalizes
-- its target order ('sortLinkTargets') so @-j1@ and @-j8@ emit
-- byte-identical artifact sequences. The table itself stays at four
-- legs (the @linkLeg@ contract pins exactly four): LLVM @.bc@
-- emits through 'InTreeMstgPipeline' (@emitBcBytes@), not this table.
-- See Note [W185 Strict Multi-Target Link].
--
-- Note [W184 Multi-Target Link Hardening]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Beyond the request layer, the link itself is fail-closed on three
-- defect classes the merge used to tolerate silently:
--
-- * Cross-target objects: 'checkUniformModuleTarget' refuses input
--   modules that disagree on their MSTG target (one leg's object
--   must never be emitted from another leg's bytes), and
--   'checkArtifactForTarget' re-verifies every emitted artifact
--   against its leg's container magic ('expectedMagic'), so a
--   swapped or misrouted object fails the link rather than
--   shipping under the wrong extension.
-- * Missing linker scripts: 'requiredLinkScript' pins which legs
--   need a link script, and 'requireLinkScripts' refuses a link
--   whose script set lacks one (compared by basename, so absolute
--   operator paths match). The image legs need none; the
--   native-image legs must not emit without theirs.
-- * Duplicate entry units: 'checkDuplicateEntryUnits' refuses the
--   same @(unit, name)@ pair entering the link twice, which merge
--   would otherwise duplicate instead of share.
--
-- 'linkModules' runs all three before and after emission; the
-- validators are also exported so drivers and tests pin each
-- refusal directly.
-- See Note [W184 Multi-Target Link Hardening].

-- ---------------------------------------------------------------------------
-- Options and artifacts
-- ---------------------------------------------------------------------------

-- | Link options: uniform entry binder, the per-target 'MstgOpt' switch,
-- the JVM runtime ABI, the output stem used for artifact and
-- sidecar file names, and the linker scripts available to the
-- native-image legs (checked by 'requireLinkScripts';
-- see Note [W184 Multi-Target Link Hardening]).
data LinkOptions = LinkOptions
  { loEntry :: String
  , loOptMstg :: Bool
  , loOutStem :: String
  , loRtsAbi :: RtsAbi
  , loLinkScripts :: [FilePath]
  } deriving (Eq, Show)

-- | Defaults: @main@ entry, 6-pass 'MstgOpt' on, @a@ stem, the
-- legacy bridge JVM ABI (production via @--rts-abi=production@),
-- and every required linker script present.
defaultLinkOptions :: LinkOptions
defaultLinkOptions = LinkOptions
  { loEntry = "main"
  , loOptMstg = True
  , loOutStem = "a"
  , loRtsAbi = defaultRtsAbi
  , loLinkScripts = allRequiredLinkScripts
  }

-- | One emitted target object plus its sidecars. The CIL leg carries the
-- @.runtimeconfig.json@ sidecar; the other legs carry none.
data LinkArtifact = LinkArtifact
  { laTarget :: LinkTarget
  , laFileName :: FilePath
  , laBytes :: BS.ByteString
  , laSidecars :: [(FilePath, BS.ByteString)]
  } deriving (Eq, Show)

-- | Deterministic output file name: @\<stem\>-\<target\>.\<ext\>@.
artifactFileName :: LinkOptions -> LinkTarget -> FilePath
artifactFileName opts target =
  loOutStem opts ++ "-" ++ linkTargetName target ++ "." ++ linkTargetExtension target

-- | Deterministic SHA-256 hex digest via the OS library
-- ('MstgCasHasher'): the repository forbids hand-written cryptography.
digestBytes :: BS.ByteString -> String
digestBytes = hashToHex . hashRaw

-- ---------------------------------------------------------------------------
-- Entry resolution
-- ---------------------------------------------------------------------------

-- | Top-level occurrence names bound by the module, in module order.
topOccNames :: MstgModule -> [String]
topOccNames mm =
  [ miName (binderIdent binder)
  | item <- mstgItems mm
  , MstgBind binder _ <- bindsOf item
  ]
  where
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Resolve the entry binding name: the requested name when bound, else
-- the first top-level binder. Fails closed on binder-less modules.
-- B3: the name list is built once instead of twice (the old code
-- recomputed 'topOccNames' on a miss; identical result; see Note
-- [B3 Mstg Driver Perf] in 'MstgAst').
resolveEntry :: String -> MstgModule -> Either String String
resolveEntry want mm = case topOccNames mm of
  [] -> Left "link: module has no top-level bindings"
  names@(first : _) -> Right (if want `elem` names then want else first)

-- | Resolve the WasmGC entry closure identity: the requested name when
-- it names a top-level closure, else the first top-level closure. Fails
-- closed when the module binds no closures at all ('MstgToWasmGc'
-- requires the entry in its top map).
resolveWasmEntry :: String -> MstgModule -> Either String MstgIdent
resolveWasmEntry want mm = case closures of
  -- B3: one scan without materializing the intermediate filtered
  -- list (identical result; see Note [B3 Mstg Driver Perf] in
  -- 'MstgAst').
  [] -> Left "link: module has no top-level closures for the wasm-gc entry"
  allClosures@(first : _) -> Right (findWant allClosures first)
  where
    findWant [] fallback = fallback
    findWant (ident : rest) fallback
      | miName ident == want = ident
      | otherwise = findWant rest fallback
    closures =
      [ binderIdent binder
      | item <- mstgItems mm
      , MstgBind binder rhs <- bindsOf item
      , isClosure rhs
      ]
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []
    isClosure (MClosure {}) = True
    isClosure _ = False

-- ---------------------------------------------------------------------------
-- Link front end: merge, normalize, unbox, prune, uniqueness
-- ---------------------------------------------------------------------------

-- | Prepare linked modules for emission: module-qualified worker
-- disambiguation, merge (first module keeps its identity rows),
-- default-last alternative order, boxed-@Int@ entry unboxing,
-- entry-reachable pruning, top-level uniqueness, and a final lint.
-- See Note [Canonical Worker Disambiguation] in
-- 'StgMultiTargetPipeline'. Fails closed with the offending stage named.
prepareForLink :: LinkOptions -> [MstgModule] -> Either String MstgModule
prepareForLink opts mms = do
  -- The shared pipeline preparation (disambiguate before merge, then
  -- normalize, unbox, prune, uniqueness); this link adds only its
  -- final unconditional lint below. See Note [W291 Unified Link
  -- Preparation] in 'StgMultiTargetPipeline'.
  pruned <-
    prepareLinkedModule
      PipelineOpts {poEntry = loEntry opts, poTargets = [], poOptMstg = loOptMstg opts, poLint = True}
      mms
  case runMstgPipeline (defaultOptEnv (llvmPhaseBProfile)) [] pruned of
    Right checked -> Right checked
    Left errs -> Left ("link: lint: " ++ unlines (map show errs))

-- ---------------------------------------------------------------------------
-- Emission with magic-byte verification
-- ---------------------------------------------------------------------------

-- | Refuse unless the leading bytes match the container magic.
-- B3: 'BS.isPrefixOf' over the packed prefix instead of unpacking to
-- '[Word8]' (identical verdict; see Note [B3 Mstg Driver Perf] in
-- 'MstgAst').
checkMagic :: String -> [Word8] -> BS.ByteString -> Either String BS.ByteString
checkMagic target want bytes
  | BS.pack want `BS.isPrefixOf` bytes = Right bytes
  | otherwise =
      Left (target ++ ": bad magic bytes: " ++ show (BS.unpack (BS.take 4 bytes)))

-- | Expected container magic per link leg, in one table so emission
-- and post-link verification cannot drift: @PK\x03\x04@ (ZIP),
-- @MZ@ (PE), @\0asm@ (Wasm), and @0xFEEDFACF@ (64-bit Mach-O).
-- See Note [W184 Multi-Target Link Hardening].
expectedMagic :: LinkTarget -> [Word8]
expectedMagic LinkJvmJar = [0x50, 0x4B, 0x03, 0x04]
expectedMagic LinkCilDll = [0x4D, 0x5A]
expectedMagic LinkWasmGc = [0x00, 0x61, 0x73, 0x6D]
expectedMagic LinkDarwinMachO = [0xCF, 0xFA, 0xED, 0xFE]

-- | Re-verify one emitted artifact against its own leg's container
-- magic: a swapped or misrouted object (one leg's bytes filed
-- under another leg's target) fails closed here rather than
-- shipping under the wrong extension.
-- See Note [W184 Multi-Target Link Hardening].
checkArtifactForTarget :: LinkArtifact -> Either String LinkArtifact
checkArtifactForTarget artifact =
  case checkMagic (linkTargetName (laTarget artifact)) (expectedMagic (laTarget artifact)) (laBytes artifact) of
    Left err -> Left ("link: cross-target object mismatch: " ++ err)
    Right _ -> Right artifact

-- | Re-verify every emitted artifact against its leg. Fails closed
-- on the first swapped or misrouted object.
-- See Note [W184 Multi-Target Link Hardening].
checkArtifactsForTargets :: [LinkArtifact] -> Either String [LinkArtifact]
checkArtifactsForTargets = mapM checkArtifactForTarget

-- | Validate a whole emitted artifact set at the library boundary:
-- non-empty, every artifact magic-correct for its own leg (via
-- 'checkArtifactsForTargets'), no leg emitted twice, and no output
-- file name claimed twice (two legs writing one path would silently
-- overwrite each other on disk). Programmatic callers assembling
-- artifacts from 'emitLinkTarget' directly get the same fail-closed
-- contract 'linkModules' enforces on its own emission.
-- See Note [W296 Strict Link Artifact Set].
validateLinkArtifactSet :: [LinkArtifact] -> Either String [LinkArtifact]
validateLinkArtifactSet [] =
  Left "link: no artifacts to validate (want at least one emitted target object)"
validateLinkArtifactSet artifacts = do
  checked <- checkArtifactsForTargets artifacts
  case firstDuplicate (sort (map laTarget checked)) of
    Just dup ->
      Left ("link: duplicate link target in artifact set: " ++ linkTargetName dup)
    Nothing -> case firstDuplicate (sort (map laFileName checked)) of
      Just name ->
        Left ("link: duplicate artifact file name in artifact set: " ++ name)
      Nothing -> Right checked
  where
    firstDuplicate (a : b : rest)
      | a == b = Just a
      | otherwise = firstDuplicate (b : rest)
    firstDuplicate _ = Nothing

-- Note [W296 Strict Link Artifact Set]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkArtifactsForTargets' verified each artifact against its own
-- leg but accepted a set with one leg twice or two legs sharing one
-- output file name: a hand-assembled emission could overwrite its
-- own jar on disk and still pass the magic check.
-- 'validateLinkArtifactSet' now refuses empty sets, duplicated legs
-- (naming the leg) and duplicated file names (naming the path)
-- before the magic verdict is trusted, and 'linkModules' routes its
-- final emission through it. See Note [W296 Strict Link Artifact Set].

-- | Run the per-target 'MstgOpt' pipeline when 'loOptMstg' holds (the
-- 6-pass default pipeline under the target profile, lint boundary on);
-- otherwise emit the prepared module unchanged.
optForTarget :: LinkOptions -> LinkTarget -> MstgModule -> Either String MstgModule
optForTarget opts target mm
  | loOptMstg opts =
      case runMstgPipeline (defaultOptEnv (linkTargetProfile target)) defaultPipeline mm of
        Right optimized -> Right optimized
        Left errs -> Left (linkTargetName target ++ ": opt: " ++ unlines (map show errs))
  | otherwise = Right mm

-- | Emit one prepared module for one target: per-target optimization,
-- the genuine backend lowerer and image writer, and structural magic
-- verification. No subprocesses, no IO.
emitLinkTarget
  :: LinkOptions -> LinkTarget -> MstgModule -> Either String LinkArtifact
emitLinkTarget opts target mm = do
  bound <- resolveEntry (loEntry opts) mm
  optimized <- optForTarget opts target mm
  let fileName = artifactFileName opts target
  case target of
    LinkJvmJar -> case loRtsAbi opts of
      RtsAbiBridge -> do
        prog <- mstgToJvmProgram optimized bound []
        jar <- jvmAssembleJar prog
        bytes <- checkMagic (linkTargetName target) (expectedMagic target) jar
        Right (LinkArtifact target fileName bytes [])
      RtsAbiProduction -> do
        prog <- lowerProductionModule optimized bound
        _ <- case assertNoBridgeRt (prodClasses prog) of
          Left why -> Left ("jvm-jar: " ++ why)
          Right () -> Right ()
        jar <- productionJar prog
        bytes <- checkMagic (linkTargetName target) (expectedMagic target) jar
        Right (LinkArtifact target fileName bytes [])
    LinkCilDll -> do
      dll <- mstgToDll (cilModule optimized)
      bytes <- checkMagic (linkTargetName target) (expectedMagic target) dll
      let rcName = loOutStem opts ++ ".runtimeconfig.json"
          rcBytes = BSC.pack (writeRuntimeConfig (loOutStem opts))
      Right (LinkArtifact target fileName bytes [(rcName, rcBytes)])
    LinkWasmGc -> do
      let adapted = wasmGcModule optimized
      entry <- resolveWasmEntry bound adapted
      wmod <- compileModule (linkTargetProfile target) adapted entry
      bytes <- checkMagic (linkTargetName target) (expectedMagic target) (writeWasm wmod)
      Right (LinkArtifact target fileName bytes [])
    LinkDarwinMachO -> do
      compiled <- compileMstgModuleWithEntry DarwinArm64 bound optimized
      reach <- linkReachable DarwinArm64 (cnStore compiled) (cnEntry compiled)
      macho <-
        emitMachOWithGot
          reach
          (cnEntry compiled)
          (mstgName optimized)
          (cnColdBytes compiled)
          (cnGotSyms compiled)
      bytes <- checkMagic (linkTargetName target) (expectedMagic target) macho
      Right (LinkArtifact target fileName bytes [])

-- | Link modules and emit every requested target: refuse missing
-- inputs, mixed-target inputs, duplicate entry units, and missing
-- linker scripts; merge, normalize, unbox, prune, uniqueness; then
-- per-target optimize and emit in canonical target order; finally
-- re-verify every artifact against its leg's container magic
-- (see Notes [W185 Strict Multi-Target Link] and
-- [W184 Multi-Target Link Hardening]).
linkModules
  :: LinkOptions -> [LinkTarget] -> [MstgModule] -> Either String [LinkArtifact]
linkModules opts targets mms = do
  requested <- validateLinkTargetRequest targets
  validated <- validateLinkInputs mms
  _ <- checkUniformModuleTarget validated
  _ <- checkDuplicateEntryUnits validated
  _ <- requireLinkScripts requested (loLinkScripts opts)
  prepared <- prepareForLink opts validated
  emitted <- mapM (\target -> emitLinkTarget opts target prepared) requested
  validateLinkArtifactSet emitted

-- ---------------------------------------------------------------------------
-- Manifest
-- ---------------------------------------------------------------------------

-- | One manifest row per emitted file (main bytes plus sidecars):
-- @\<sha256hex\>  \<size\>  \<filename\>@. Sorted by file name so the
-- result is deterministic regardless of target order.
linkManifest :: [LinkArtifact] -> String
linkManifest artifacts = unlines rows
  where
    entries =
      sort
        ( [ (laFileName artifact, laBytes artifact)
          | artifact <- artifacts
          ]
            ++ [ (name, bytes)
               | artifact <- artifacts
               , (name, bytes) <- laSidecars artifact
               ]
        )
    rows =
      [ digestBytes bytes ++ "  " ++ show (BS.length bytes) ++ "  " ++ name
      | (name, bytes) <- entries
      ]
