-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}

-- | Pure-Haskell in-memory multi-target pipeline over @MSTG 3.0@ modules:
-- @[MstgModule] -> MstgLint -> [optional 6-pass MstgOpt] -> 5-target backend@
-- with zero JSON anywhere on the path.
--
-- The pipeline links one or more 'MstgModule's (e.g. @Lib@ + @Main@, in
-- any order) into a single closed module, prunes every binding,
-- constructor, tycon and external that is not reachable from the uniform
-- @--entry@ binder (this drops GHC-generated @$tc*\/@$trModule*@ metadata
-- and unrelated top-level code such as an @IO@ @main@ when the entry is a
-- pure numeric worker, so pure numeric\/ADT programs lower cleanly across
-- all targets), then compiles the pruned module once per target:
--
-- * @jvm-jar@: 'MstgToJvmClass' to executable @ClassFile v69@ JAR,
-- * @cil-dll@: 'MstgToCilDll' to verified ECMA-335 @PE32+@ @.dll@,
-- * @arm64-macho@: 'MstgToArm64Atoms' + @MachOWriter@ (ad-hoc SHA-256
--   @LC_CODE_SIGNATURE@ included by the writer),
-- * @arm64-elf@: 'MstgToArm64Atoms' + @ElfWriter@ (@ELF64@ PIE),
-- * @x86_64-elf@: 'MstgToX86_64Atoms' + 'emitX86Elf' (@ELF64@ PIE),
-- * @x86_64-pe@: 'MstgToX86_64Atoms' + 'emitX86Pe' (@PE32+@),
-- * @wasm-gc@ (opt-in, not in @all@): 'MstgToWasmGc' (@compileModule@) +
--   'WasmGcBinaryWriter' (@writeWasm@), verified with 'WasmGcVerifier'
--   (@verifyWasmGcBytes@),
-- * @llvm-bc@: 'MstgBridge.toJstgDoc' + 'MstgToLlvmBitcode.lowerDocWith'
--   (internal zero-cast\/prototype audit) + 'LlvmBitcodeWriter.encodeModule'
--   (wrapperless @BC@ bitcode; externally re-verified with
--   @llvm-as@\/@opt -passes=verify@ per @INV-QUAL-002@).
--
-- Every backend emission is structurally verified in pure Haskell before
-- the bytes are returned (JVM @PK@ magic, CIL internal verification,
-- Mach-O\/ELF\/PE verifier round trip, WasmGC verifier round trip, LLVM
-- bitcode magic after the lowerer's internal audit). No subprocess is ever
-- spawned (@INV-COMP-006@); no @.jstg.json@ is read or written. The whole
-- fan-out is one in-process @StgTopBinding -> MstgModule -> MstgOpt@ pass:
-- the driver hook calls 'StgToMstg.exportMstgModule' directly, and every
-- target below consumes that same linked\/pruned module (see
-- @StgMultiTargetDriver@).
--
-- Link constraints (fail-closed): after pruning to the entry slice,
-- top-level @miName@s must be unique (every backend keys its symbol
-- tables by binder name), and exactly one top-level binder must carry
-- the entry name. Entry contract: GHC rejects top-level unlifted
-- bindings, so sources offer @entry :: Int = I# \<kernel\>@; the
-- pipeline unboxes that one shape ('unboxIntEntry') to the integer
-- entry every backend invokes, and fails closed on anything else.
module StgMultiTargetPipeline
  ( MultiTarget (..)
  , allTargets
  , parseTargets
  , sortMultiTargets
  , parseTargetsStrict
  , validateTargetRequest
  , validatePipelineInputs
  , targetName
  , targetSuffix
  , targetProfile
  , PipelineOpts (..)
  , defaultPipelineOpts
  , MstgOptTier (..)
  , optTierLevel
  , parseOptTier
  , optTierPasses
  , pipelineOptTier
  , runMstgOptTier
  , compileModulesToTargetsTiered
  , compileModulesWithJvm
  , prepareLinkedModule
  , TargetArtifact (..)
  , compileModulesToTargets
  , compileOneTarget
  , normalizeHeapReps
  , compileModulesToTargetsCached
  , compileBmstgToTargets
  , compileBmstgStreamToTarget
  , parsePipeTarget
  , dumpBmstgStdout
  , EpochCache (..)
  , emptyEpochCache
  , epochCacheKey
  , DagModuleReport (..)
  , DagCompileReport (..)
  , compileModulesToTargetsDagCached
  , compileModulesToTargetsIfaceDagCached
  , fourCasTargets
  , epochBundleKey
  , storeFourBundle
  , loadFourBundle
  , DagIfaceModulePlan (..)
  , dagIfacePlanModules
  , verifyArtifactMagic
  , mergeMstgModules
  , normalizeAltOrder
  , unboxIntEntry
  , pruneDeadFromEntry
  , checkUniqueTopNames
  , disambiguateTopBinders
  , countRenamed
  , materializeWasmTopRefs
  , alphaRenameLocalBinders
  , decodeJstgInputBytes
  , decodeBootInputBytes
  , compileModulesToBootJar
  , compileModulesToBootClasses
  , packBootJar
  , cleanupOptModule
  , eliminateDeadBindings
  , inlineSmallWrappers
  , foldDuplicateBindings
  , specializeKnownConstructors
  ) where

import qualified Data.ByteString as BS
import Data.Char (isAlphaNum)
import Data.List (intercalate, partition, sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import CodeAtom (ArchABI (..), linkReachable)
import ElfVerifier (verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElfWithGot)
import MachOVerifier (verifyMachOWithGot)
import MachOWriter (emitMachOWithGot)
import MstgAst
import MstgCodec (freezeBinary, thawBinary)
import MstgLint (LintError (..), lintModule)
import PkgCasHash (sha256)
import PkgCasWriter (CasDagPlan (..), CasFingerprint, CasIfaceDagSpec (..), casBundleKey, casFourTargets, casKeyHex, casTargetKey, loadCasBundle, planCasDagIface, storeCasBundle)
import UnifiedMstgPhasePipe (CasDagModulePlan (..), InputLang (..), casDagPlanModules, casDagUnitId, cleanupOptModule, decodeBmstgBytes, decodeJstgBytes, decodeMstgBytes, eliminateDeadBindings, foldDuplicateBindings, inlineSmallWrappers, moduleDepKeys, moduleKey, specializeKnownConstructors)
import JarWriter (writeJar)
import JvmEmitVerify (verifyEmittedClasses)
import MstgOpt (MstgToDo, defaultOptEnv, defaultPipeline, passPeephole, passSingleEntrySelector, runMstgPipeline)
import LlvmBitcodeWriter (encodeModule)
import MstgBridge (renameShadowedLocals, toJstgDoc)
import MstgToArm64Atoms (CompiledNative (..), compileMstgModuleWithEntry)
import MstgToCilDll (mstgToDll)
import MstgToJvmClass (bootVerifierClass, compileBootArchive, jvmAssembleJar, mstgToJvmProgram)
import MstgToLlvmBitcode (lowerDocWith)
import MstgToWasmGc (compileModule)
import MstgToX86_64Atoms (compileX86ModuleWithEntry)
import PeCoffVerifier (verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..))
import WasmGcBinaryWriter (writeWasm)
import WasmGcVerifier (verifyWasmGcBytes)
import X86_64ImageEmit (emitX86Elf, emitX86Pe)

-- ---------------------------------------------------------------------------
-- Targets
-- ---------------------------------------------------------------------------

-- | The backend target families (ARM64 and x86-64 each cover two
-- object formats). @all@ emits seven artifacts: the original six
-- plus @llvm-bc@. @wasm-gc@ dispatches opt-in only: the WasmGC
-- lowerer honestly refuses unboxed-tuple returns (observed on the
-- tuple kernel: @unboxed constructor cannot be heap-allocated@), so
-- folding it into @all@ would regress the multi-target suite.
data MultiTarget
  = TargetJvmJar
  | TargetCilDll
  | TargetArm64Macho
  | TargetArm64Elf
  | TargetX86_64Elf
  | TargetX86_64Pe
  | TargetWasmGc
  | TargetLlvmBc
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The @all@ target set, in stable emission order (see the
-- 'MultiTarget' note: @wasm-gc@ is opt-in, not part of @all@).
allTargets :: [MultiTarget]
allTargets =
  [ TargetJvmJar, TargetCilDll, TargetArm64Macho, TargetArm64Elf
  , TargetX86_64Elf, TargetX86_64Pe, TargetLlvmBc
  ]

-- | CLI spelling of one target.
targetName :: MultiTarget -> String
targetName = \case
  TargetJvmJar -> "jvm-jar"
  TargetCilDll -> "cil-dll"
  TargetArm64Macho -> "arm64-macho"
  TargetArm64Elf -> "arm64-elf"
  TargetX86_64Elf -> "x86_64-elf"
  TargetX86_64Pe -> "x86_64-pe"
  TargetWasmGc -> "wasm-gc"
  TargetLlvmBc -> "llvm-bc"

-- | Artifact filename suffix (including the dot) for @--target=all@ mode.
targetSuffix :: MultiTarget -> String
targetSuffix = \case
  TargetJvmJar -> ".jar"
  TargetCilDll -> ".dll"
  TargetArm64Macho -> ".macho"
  TargetArm64Elf -> ".arm64.elf"
  TargetX86_64Elf -> ".x86_64.elf"
  TargetX86_64Pe -> ".x86_64.exe"
  TargetWasmGc -> ".wasm"
  TargetLlvmBc -> ".bc"

-- | Parse @--target@: one concrete name or @all@. The composable-pipe
-- spellings @jvm@, @clr@, @wasmgc@ and @llvm@ are aliases of the
-- canonical @jvm-jar@, @cil-dll@, @wasm-gc@ and @llvm-bc@ names, so a
-- stage can be written @--to-target=jvm@ without knowing the canonical
-- artifact names; both spellings derive identical artifacts and keys.
parseTargets :: String -> Either String [MultiTarget]
parseTargets "all" = Right allTargets
parseTargets name =
  case [t | t <- [minBound .. maxBound], targetName t == name || pipeTargetAlias t name] of
    [t] -> Right [t]
    _ -> Left ("unknown --target: " ++ name ++ " (want jvm-jar|cil-dll|arm64-macho|arm64-elf|x86_64-elf|x86_64-pe|wasm-gc|llvm-bc|all|jvm|clr|wasmgc|llvm)")
  where
    pipeTargetAlias TargetJvmJar "jvm" = True
    pipeTargetAlias TargetCilDll "clr" = True
    pipeTargetAlias TargetWasmGc "wasmgc" = True
    pipeTargetAlias TargetLlvmBc "llvm" = True
    pipeTargetAlias _ _ = False

-- | Canonicalize a multi-target request for emission: deduplicate
-- is the caller's job ('parseTargetsStrict' refuses duplicates);
-- this only sorts into stable emission order so @-j1@ and @-j8@
-- produce identical artifact sequences.
sortMultiTargets :: [MultiTarget] -> [MultiTarget]
sortMultiTargets = sort

-- | Strictly validate a multi-target request: a missing request, an
-- empty or unknown spelling, and a duplicated leg (@all@ counts once
-- per leg, so @["all", "jvm-jar"]@ duplicates) fail closed. Expands
-- @all@ and returns canonical emission order. This is the pipeline
-- twin of @UnifiedMultiTargetLink.parseLinkTargetsStrict@: the
-- driver, the direct compile, and the link all refuse the same
-- malformed requests instead of silently emitting twice or nothing.
-- See Note [W287 Unified Multi-Target Routing].
parseTargetsStrict :: [String] -> Either String [MultiTarget]
parseTargetsStrict [] =
  Left "missing --target (want jvm-jar|cil-dll|arm64-macho|arm64-elf|x86_64-elf|x86_64-pe|wasm-gc|llvm-bc|all)"
parseTargetsStrict spellings = do
  expanded <- concat <$> mapM expandOne spellings
  checkDuplicates expanded
  Right (sortMultiTargets expanded)
  where
    expandOne "" =
      Left "empty --target spelling (want jvm-jar|cil-dll|arm64-macho|arm64-elf|x86_64-elf|x86_64-pe|wasm-gc|llvm-bc|all)"
    expandOne spelling = parseTargets spelling
    checkDuplicates legs = goDups legs []
      where
        goDups [] _ = Right ()
        goDups (leg : more) seen
          | leg `elem` seen =
              Left ("duplicate --target: " ++ targetName leg)
          | otherwise = goDups more (leg : seen)

-- | Fail-closed validation of an already-parsed target request at
-- the library boundary: no targets and duplicated legs refuse;
-- otherwise the request passes through in canonical emission order.
validateTargetRequest :: [MultiTarget] -> Either String [MultiTarget]
validateTargetRequest [] =
  Left "no targets requested (want at least one of jvm-jar|cil-dll|arm64-macho|arm64-elf|x86_64-elf|x86_64-pe|wasm-gc|llvm-bc)"
validateTargetRequest targets = case firstDuplicate (sort targets) of
  Just dup -> Left ("duplicate --target: " ++ targetName dup)
  Nothing -> Right (sortMultiTargets targets)
  where
    firstDuplicate (a : b : rest)
      | a == b = Just a
      | otherwise = firstDuplicate (b : rest)
    firstDuplicate _ = Nothing
-- The refusal names the duplicated leg (as 'parseTargetsStrict' and
-- the link twin 'validateLinkTargetRequest' always did): programmatic
-- callers feeding resolved legs (e.g. GhcdMain @--make@ accumulation,
-- where @jvm@ and @jvm-jar@ resolve onto one leg) see the leg, not a
-- bare "duplicate" with no spelling to fix. See Note [W296 Strict
-- Resolved Target Request].

-- | Refuse a compile whose inputs cannot link honestly: no modules
-- at all, modules disagreeing on their non-empty MSTG target (mixed
-- ABI profiles must never emit one target's object from another's
-- bytes), or the same @(unit, name)@ compilation unit entering twice
-- (merging one unit with itself duplicates rather than shares its
-- bindings). Twin of the link-side checks in
-- @UnifiedMultiTargetLink@, applied here so the driver path refuses
-- exactly what the link path refuses.
-- See Note [W287 Unified Multi-Target Routing].
validatePipelineInputs :: [MstgModule] -> Either String [MstgModule]
validatePipelineInputs [] =
  Left "link: no input modules (need at least one MSTG module)"
validatePipelineInputs mms = do
  checkUniform mms
  checkDupUnits mms
  Right mms
  where
    distinctTargets =
      dedupeSorted [t | mm <- mms, let t = mstgTarget mm, not (null t)]
    dedupeSorted = go . sort
      where
        go [] = []
        go [x] = [x]
        go (x : y : rest)
          | x == y = go (y : rest)
          | otherwise = x : go (y : rest)
    checkUniform _ = case distinctTargets of
      (_ : _ : _) ->
        Left
          ("cross-target object mismatch: input modules disagree on MSTG target "
            ++ intercalate " vs " distinctTargets
            ++ " (refusing rather than mixing objects across ABI profiles)")
      _ -> Right ()
    checkDupUnits _ = case firstDup (sort [(mstgUnit mm, mstgName mm) | mm <- mms]) of
      Just (unit, name) ->
        Left
          ("duplicate entry unit: " ++ unit ++ ":" ++ name
            ++ " enters the link twice (refusing rather than merging one unit twice)")
      Nothing -> Right ()
    firstDup (a : b : rest)
      | a == b = Just a
      | otherwise = firstDup (b : rest)
    firstDup _ = Nothing

-- Note [W287 Unified Multi-Target Routing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Before this slice the driver path (@compileModulesToTargets@) and
-- the link path (@UnifiedMultiTargetLink.linkModules@) enforced
-- different request contracts: the link refused missing, empty,
-- unknown, or duplicated target spellings, mixed-target inputs, and
-- duplicate entry units, while the pipeline silently emitted zero
-- artifacts for an empty request, duplicated artifacts for a
-- duplicated leg, and merged mixed-ABI modules without a word. The
-- strict validators above (@parseTargetsStrict@,
-- @validateTargetRequest@, @validatePipelineInputs@) are the single
-- contract: every compile entry (tiered, epoch-cached, DAG-cached,
-- bmstg dump) validates inputs and targets before merge, and the
-- driver resolves repeated @--target@ flags through
-- @parseTargetsStrict@. Emission order is canonical
-- ('sortMultiTargets') on every path, so artifact sequences are
-- byte-identical regardless of request order or worker count.
--
-- Parse @--to-target=@ for one pipe stage: exactly one backend.
-- @all@, the empty string, and unknown spellings fail closed, because
-- a stdout stream can carry one artifact only. Accepts every spelling
-- 'parseTargets' accepts (canonical names plus pipe aliases).
parsePipeTarget :: String -> Either String MultiTarget
parsePipeTarget "" = Left "empty --to-target (want jvm|llvm-bc|wasmgc|clr)"
parsePipeTarget "all" = Left "--to-target=all refused: a pipe stage emits exactly one target to stdout"
parsePipeTarget name = case parseTargets name of
  Right [t] -> Right t
  Right _ -> Left "--to-target refused: a pipe stage emits exactly one target"
  Left err -> Left err

-- | Optimizer profile per target. JVM and CLR keep their managed
-- profiles; both native families optimize under the LLVM Phase B
-- profile, matching @mstg-direct-native@ and @mstg-x86_64-native@.
targetProfile :: MultiTarget -> TargetProfile
targetProfile TargetJvmJar = jvm25Profile
targetProfile TargetCilDll = clr10Profile
targetProfile TargetWasmGc = wasmGcProfile
targetProfile TargetArm64Macho = llvmPhaseBProfile
targetProfile TargetArm64Elf = llvmPhaseBProfile
targetProfile TargetX86_64Elf = llvmPhaseBProfile
targetProfile TargetX86_64Pe = llvmPhaseBProfile
targetProfile TargetLlvmBc = llvmPhaseBProfile
-- Explicit arms, no catch-all (INV-QUAL-004): a future 'MultiTarget'
-- leg must make a deliberate profile choice here; -Wincomplete-uni-
-- patterns under -Wall -Werror then refuses to compile until it has.
-- See Note [W296 Strict Resolved Target Request].

-- Note [W296 Strict Resolved Target Request]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'validateTargetRequest' is the library boundary for already-resolved
-- legs (the @--make@ door resolves spellings before validating), so
-- its duplicate refusal names the leg exactly like the spelling-level
-- 'parseTargetsStrict' does. Both native families keep the LLVM Phase
-- B profile; the table is now spelled out per leg so adding a leg
-- cannot silently inherit it.
-- See Note [W296 Strict Resolved Target Request].

-- ---------------------------------------------------------------------------
-- Options and artifacts
-- ---------------------------------------------------------------------------

-- | Pipeline options: uniform entry binder, selected targets, optional
-- 6-pass 'MstgOpt', and the @-dmstg-lint@ boundary switch.
data PipelineOpts = PipelineOpts
  { poEntry :: String
  , poTargets :: [MultiTarget]
  , poOptMstg :: Bool
  , poLint :: Bool
  } deriving (Eq, Show)

-- | Defaults: @entry@, all targets, 0-pass, lint on.
defaultPipelineOpts :: PipelineOpts
defaultPipelineOpts = PipelineOpts "entry" allTargets False True

-- Note [MstgOptTier Levels]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The metamorphic @-O0@/@-O1@/@-O2@ door for this pipeline: every
-- tier is semantics-preserving, so identical runtime stdout is the
-- contract and any divergence is an optimizer defect. @OptNone@
-- (@-O0@) runs no 'MstgOpt' pass (the lint-guarded 'cleanupOptModule'
-- sweep in 'compileOneTarget' still runs, exactly as the legacy
-- @poOptMstg=False@ path always did). @OptSafe@ (@-O1@) is the
-- conservative subset whose folds are purely local: peephole
-- constant folding \/ known-constructor \/ dead-let elimination and
-- single-entry selector shortening. @OptFull@ (@-O2@) is the whole
-- 'defaultPipeline'. Unknown spellings fail closed, never silently
-- downgrade to a neighbouring tier. The legacy Boolean maps
-- @False@->@OptNone@ and @True@->@OptFull@ ('pipelineOptTier'), so
-- existing callers keep byte-identical behaviour.
data MstgOptTier = OptNone | OptSafe | OptFull
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Numeric level of a tier: @-O0@\/@-O1@\/@-O2@ spell @0@\/@1@\/@2@.
optTierLevel :: MstgOptTier -> Int
optTierLevel = fromEnum

-- | Parse an optimization-level spelling. Accepts exactly
-- @-O0@\/@--opt-mstg=none@, @-O1@\/@-O@, and
-- @-O2@\/@--opt-mstg@\/@--opt-mstg=all@; anything else (including
-- @-O3@ and bare pass lists) refuses fail-closed.
parseOptTier :: String -> Either String MstgOptTier
parseOptTier lvl
  | lvl == "-O0" || lvl == "--opt-mstg=none" = Right OptNone
  | lvl == "-O1" || lvl == "-O" = Right OptSafe
  | lvl == "-O2" || lvl == "--opt-mstg" || lvl == "--opt-mstg=all" = Right OptFull
  | otherwise = Left ("unknown optimization level: " ++ lvl ++ " (want -O0|-O1|-O2)")

-- | The pass list of one tier (see Note [MstgOptTier Levels]).
optTierPasses :: MstgOptTier -> [MstgToDo]
optTierPasses OptNone = []
optTierPasses OptSafe = [passPeephole, passSingleEntrySelector]
optTierPasses OptFull = defaultPipeline

-- | The tier a legacy 'PipelineOpts' selects via its Boolean switch.
pipelineOptTier :: PipelineOpts -> MstgOptTier
pipelineOptTier opts = if poOptMstg opts then OptFull else OptNone

-- | Run one tier under the @-dmstg-lint@ boundary: 'runMstgPipeline'
-- lints the input and every pass output, and the tier result is
-- linted once more so a clean verdict here means the returned module
-- itself passes 'lintModule' at every level, @OptNone@ included.
runMstgOptTier :: MstgOptTier -> TargetProfile -> MstgModule -> Either String MstgModule
runMstgOptTier tier prof mm = case runMstgPipeline (defaultOptEnv prof) (optTierPasses tier) mm of
  Left errs -> Left ("opt-tier " ++ show (optTierLevel tier) ++ ": " ++ unlines (take 3 (map fmtLint errs)))
  Right mm2 -> case lintModule mm2 of
    Left errs -> Left ("opt-tier " ++ show (optTierLevel tier) ++ ": lint: " ++ unlines (take 3 (map fmtLint errs)))
    Right () -> Right mm2

-- | One emitted artifact: the target, its verified image bytes, and the
-- exact per-target (profiled, linted, optimized) module that was
-- emitted, so differential suites can evaluate it directly.
data TargetArtifact = TargetArtifact
  { taTarget :: MultiTarget
  , taBytes :: BS.ByteString
  , taModule :: MstgModule
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Link: merge several modules into one closed module
-- ---------------------------------------------------------------------------

-- | Merge modules (e.g. @Lib@ + @Main@) into a single closed module.
-- Items, data constructors, tycons and externals concatenate; externals
-- that resolve to a home top-level binder in the merged scope are dropped
-- (uses address the home binder first), as are duplicate constructor,
-- tycon and external rows and exact-duplicate top-level bindings
-- (See Note [Merge Drops Exact-Duplicate Bindings]). Name collisions are deliberately tolerated
-- here: GHC emits synthetic same-named binders (e.g. the @:Main@ program
-- @main@ next to the user's @Main.main@) that dead-code pruning removes
-- before any backend sees the module. The merged module keeps the first
-- module's unit, name, target, header and advisory rows.
mergeMstgModules :: [MstgModule] -> Either String MstgModule
mergeMstgModules [] = Left "link: no input modules"
mergeMstgModules mms@(first : _) = do
  let tops = [(binderIdent b, b) | mm <- mms, item <- mstgItems mm, b <- boundBindersOf item]
      topSet = Set.fromList [ident | (ident, _) <- tops]
      externals =
        [ e
        | mm <- mms
        , e@(MstgExternal ident _ _ _ _ _) <- mstgExternals mm
        , ident `Set.notMember` topSet
        ]
      cons = dedupeOn conIdent (concatMap mstgDataCons mms)
      tycons = dedupeOn tyconIdent (concatMap mstgTyCons mms)
  Right
    ( first
        { mstgItems = dedupeTopItems (concatMap mstgItems mms)
        , mstgDataCons = cons
        , mstgTyCons = tycons
        , mstgExternals = dedupeOn extIdent externals
        }
    )
  where
    boundBindersOf (MBindGroup _ binds) = [b | MstgBind b _ <- binds]
    boundBindersOf (MStringItem _ _) = []
    conIdent (MstgDataCon ident _ _ _ _) = ident
    tyconIdent (MstgTyCon ident _) = ident
    extIdent (MstgExternal ident _ _ _ _ _) = ident

-- Note [Merge Drops Exact-Duplicate Bindings]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Two modules may define the same global identity with an equal
-- right-hand side: every module that mentions an external manifest
-- constant materializes its own home copy (see Note [External
-- Manifest Constants] in 'StgToMstg'), so the merged unit binds the
-- constant once per mentioning module. Keeping one copy is
-- semantics-preserving (same identity, same definition) and later
-- stages -- pruning reachability, top-name uniqueness, lint -- all
-- assume at most one home binding per identity. Only exact
-- duplicates drop: the same identity with differing right-hand
-- sides is kept for 'checkUniqueTopNames' and lint to refuse, and
-- order is preserved (first module wins).

-- | Drop exact-duplicate top-level bindings, keeping order (see Note
-- [Merge Drops Exact-Duplicate Bindings]). A binding drops when an
-- equal binding for the same identity was already kept; emptied
-- groups drop with it.
-- B3: the seen sets are 'Set.Set's over @(identity, rhs)@ keys (the
-- 'Ord' instances come from 'MstgAst') instead of @`elem`@ scans over
-- seen lists (identical keep\/drop decisions and order; see Note
-- [B3 Mstg Driver Perf] in 'MstgAst').
dedupeTopItems :: [MstgItem] -> [MstgItem]
dedupeTopItems items = reverse (fst (goTop ([], (Set.empty, Set.empty)) items))
  where
    -- Explicit strict tail recursion over items and binders
    -- (was two lazy left folds): seq-forced accumulators, identical
    -- keep/drop decisions and order.
    goTop acc [] = acc
    goTop acc (item : rest) =
      let acc' = step acc item
       in acc' `seq` goTop acc' rest
    goBind acc [] = acc
    goBind acc (b : rest) =
      let acc' = dropBind acc b
       in acc' `seq` goBind acc' rest
    step (kept, seen) item = case item of
      MBindGroup rec binds ->
        let (binds', seen') = goBind ([], seen) binds
         in case reverse binds' of
              [] -> (kept, seen')
              keptBinds -> (MBindGroup rec keptBinds : kept, seen')
      MStringItem binder bytes
        | (binderIdent binder, bytes) `Set.member` snd seen ->
            (kept, seen)
        | otherwise ->
            (item : kept, (fst seen, Set.insert (binderIdent binder, bytes) (snd seen)))
    dropBind (kb, (seenBinds, seenStrs)) b@(MstgBind binder rhs)
      | (binderIdent binder, rhs) `Set.member` seenBinds = (kb, (seenBinds, seenStrs))
      | otherwise = (b : kb, (Set.insert (binderIdent binder, rhs) seenBinds, seenStrs))

-- | Fail closed when two distinct top-level identities share one
-- binder name in the module the backends will see: every backend keys
-- its symbol table by name, so survivors of pruning can never link
-- ambiguously. Runs after 'pruneDeadFromEntry', never at merge time,
-- so GHC-synthesized same-named binders that pruning removes (e.g.
-- the @:Main@ program @main@ shadowing the user's @Main.main@) do not
-- fail the link.
checkUniqueTopNames :: MstgModule -> Either String ()
checkUniqueTopNames mm = case collidingNames [(ident, ident) | ident <- tops] of
  (name : _) -> Left ("link: top-level name collision after pruning: " ++ name)
  [] -> Right ()
  where
    tops = [binderIdent b | item <- mstgItems mm, MstgBind b _ <- bindsOf item]
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Names claimed by two distinct identities: every backend keys its
-- symbol table by binder name, so these can never link.
-- B3: groups accumulate 'Set.Set's ('Set.union' is @O(min)@) instead
-- of 'Map.fromListWith' @(++)@, which recopies the group per insert
-- (identical collision verdicts; see Note [B3 Mstg Driver Perf] in
-- 'MstgAst').
collidingNames :: [(MstgIdent, MstgIdent)] -> [String]
collidingNames pairs =
  [ name
  | (name, idents) <- Map.toList groups
  , Set.size idents > 1
  ]
  where
    groups :: Map.Map String (Set.Set MstgIdent)
    groups =
      Map.fromListWith Set.union [(miName ident, Set.singleton ident) | (ident, _) <- pairs]

-- | First occurrence wins; order-preserving.
dedupeOn :: Ord k => (a -> k) -> [a] -> [a]
dedupeOn key = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | key x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert (key x) seen) xs

-- ---------------------------------------------------------------------------
-- Normalize: default alternatives last in every case
-- ---------------------------------------------------------------------------

-- | Move default alternatives last in every @MCase@ in the module.
-- GHC STG prints @__DEFAULT@ first, but STG tries it after all
-- specific alternatives (native execution proves it); every backend
-- requires the default last. The rewrite is semantics-preserving:
-- specific arms match exactly the same values in the same order, and
-- the default still catches precisely the unmatched remainder.
-- Runs before lint\/optimize\/emit so every consumer sees one shape.
normalizeAltOrder :: MstgModule -> MstgModule
normalizeAltOrder mm = mm {mstgItems = map normItem (mstgItems mm)}
  where
    normItem (MBindGroup rec binds) = MBindGroup rec (map normBind binds)
    normItem item = item
    normBind (MstgBind b rhs) = MstgBind b (normRhs rhs)
    normRhs = \case
      MClosure u c free args body ty dd -> MClosure u c free args (normExpr body) ty dd
      MThunk body -> MThunk (normExpr body)
      MSingleEntry body -> MSingleEntry (normExpr body)
      r -> r
    normAlt (MstgAlt con bs body) = MstgAlt con bs (normExpr body)
    isDefault (MstgAlt MDefaultAlt _ _) = True
    isDefault _ = False
    -- B3: one 'partition' pass instead of two filter passes plus
    -- @(++)@ (identical order: specifics in order, then defaults in
    -- order; see Note [B3 Mstg Driver Perf] in 'MstgAst').
    defaultsLast alts = map normAlt spec ++ map normAlt defs
      where (defs, spec) = partition isDefault alts
    normExpr = \case
      MCase scrut b ty alts -> MCase (normExpr scrut) b ty (defaultsLast alts)
      MLet rec binds body -> MLet rec (map normBind binds) (normExpr body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map normBind binds) (normExpr body)
      MTick s body -> MTick s (normExpr body)
      MSpeculativeEval n fast fallback -> MSpeculativeEval n (normExpr fast) (normExpr fallback)
      MTmcLoop hole input nil cons fun tl -> MTmcLoop hole input (normExpr nil) cons fun tl
      MSimdCountedLoop n idx bound body -> MSimdCountedLoop n idx bound (normExpr body)
      MChargeBytes n body -> MChargeBytes n (normExpr body)
      e -> e

-- ---------------------------------------------------------------------------
-- Unbox: turn a boxed-Int entry thunk into an int entry
-- ---------------------------------------------------------------------------

-- | Rewrite the named entry when it is a 0-argument closure whose
-- result position case-returns a boxed @I#@: the unwrapping pushes
-- through result cases, @let@\/tick\/charge wrappers and a direct @I#@
-- construction (base-subset @MCon@ or optimizer @MAllocCon@ spelling),
-- and every unwrapped arm becomes the bare @arg@ with the binder and
-- result reps reset to @int@. Total and fail-soft: any other shape is
-- returned unchanged (prune and the backends then fail closed with
-- their honest errors).
--
-- Rationale: GHC rejects top-level unlifted bindings, so real Haskell
-- sources can only offer @entry :: Int = I# \<unboxed kernel\>@, which
-- STG keeps as a @case \<kernel\> of v -> I# v@ thunk. Every backend
-- invokes the entry as an integer-returning function, and 'MstgEval'
-- agrees on the unboxed value, so the pipeline performs exactly this
-- one unwrapping. @I#@ is pure boxing: dropping it preserves the value.
-- 'MChargeBytes' is transparent cost accounting ('MstgEval' sees through
-- it, every backend compiles the body), so it is preserved around the
-- unwrapped body; @MAllocCon@ is the optimizer's spelling of the same
-- direct construction 'MCon'.
unboxIntEntry :: String -> MstgModule -> MstgModule
unboxIntEntry entry mm = case entryBinders of
  [target] -> mm {mstgItems = map (unboxItem target) (mstgItems mm)}
  _ -> mm
  where
    entryBinders =
      [ binder
      | item <- mstgItems mm
      , MBindGroup _ binds <- [item]
      , MstgBind binder _ <- binds
      , miName (binderIdent binder) == entry
      ]
    unboxItem target (MBindGroup rec binds) = MBindGroup rec (map (unboxBind target) binds)
    unboxItem _ item = item
    unboxBind target b@(MstgBind binder rhs)
      | binderIdent binder == binderIdent target = case rhs of
          MClosure u c free [] body _ dd -> case unboxBody body of
            Just body' -> MstgBind (binder {binderReps = [MstgRep "int"]}) (MClosure u c free [] body' (Just [MstgRep "int"]) dd)
            Nothing -> b
          -- GHC also emits a static I# for a literal or folded entry.
          -- Turn just this constructor into a nullary worker before
          -- pruning. A user-defined I# must remain an ordinary value.
          MConRhs c con [MLitArg lit@(NumberLit "int" _)] _
            | con == MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing ->
                let reps = [MstgRep "int"]
                in MstgBind (binder {binderReps = reps})
                     (MClosure "reentrant" c [] [] (MLit lit) (Just reps) Nothing)
          _ -> b
      | otherwise = b
    unboxBody = unboxResult
    -- Push the unwrapping through the result position: a result case
    -- unboxes when every arm does, wrappers recurse, and a direct @I#@
    -- construction unwraps. Anything else (in particular a genuinely
    -- lifted result) fails soft so prune and the backends refuse
    -- honestly.
    unboxResult = \case
      MCase s b ty alts
        | not (null alts)
        , Just alts' <- mapM unboxArmResult alts ->
            Just (MCase s b ty alts')
      MLet rec binds body -> MLet rec binds <$> unboxResult body
      MLetNoEscape rec binds body -> MLetNoEscape rec binds <$> unboxResult body
      MTick s body -> MTick s <$> unboxResult body
      MChargeBytes n body -> MChargeBytes n <$> unboxResult body
      MCon con [arg]
        | miName con == "I#" -> Just (argToExpr arg)
      MAllocCon _ con [arg]
        | miName con == "I#" -> Just (argToExpr arg)
      _ -> Nothing
    unboxArmResult (MstgAlt con bs body) = MstgAlt con bs <$> unboxResult body
    argToExpr (MVarArg i) = MVar i
    argToExpr (MLitArg l) = MLit l

-- ---------------------------------------------------------------------------
-- Prune: keep exactly what the entry can reach
-- ---------------------------------------------------------------------------

-- Note [Prune Keeps Referenced Tycons]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'pruneDeadFromEntry' used to keep a tycon row only when it parented a
-- kept constructor. That drops every tycon the reachable slice still
-- references without one: class tycons such as @Typeable@ declare no
-- constructors at all, and a case whose alternatives never name data
-- constructors (a lone @__DEFAULT@ arm over a superclass dictionary,
-- as GHC emits for @Exception.fromException@) or a @tagToEnum#@ result
-- tycon can reference a tycon whose constructors are all unreachable.
-- The merged rows then lose the declaration while the reachable code
-- still mentions it, and link lint fails closed with @unknown tycon@
-- (observed as @t:Typeable@ on every multibackend target). The keep
-- set is therefore the union of the
-- kept constructors' parent tycons and every tycon the reachable slice
-- references ('tyconIdentsOf': 'MAlgAlt' case types and 'MOp' result
-- tycons). Only declared rows are ever kept, so a reference to a
-- tycon with no declaration still fails link lint loudly; and no
-- benchmark, symbol, or tycon name is special-cased.
--
-- | Prune a merged module down to the entry-reachable slice: the named
-- entry binder plus every top-level binding it transitively references,
-- the referenced constructors\/tycons\/externals, and the string items
-- the reachable slice references. Everything else -- GHC-generated
-- @$tc*\/@$trModule*@ metadata, unrelated top-level code such as an
-- @IO@ @main@ when the entry is a pure numeric worker, unreferenced
-- string rodata (outside the JVM runnable subset), and unreferenced
-- externals -- is dropped, so pure numeric\/ADT programs lower cleanly
-- across all targets. Exactly one top-level binder must carry the entry
-- name; the entry right-hand side must be a closure (every backend
-- invokes it as a function).
--
-- GHC designates the program entry with a @:Main@-module wrapper
-- (@:Main.main@ calls the @runMainIO@ adapter, which calls the user's
-- @Main.main@), so a merged unit for a real program carries two
-- same-named @main@ binders by design. When several tops share the
-- entry occurrence name, the single @:Main@-module candidate wins;
-- anything else stays an ambiguity failure (fail closed).
--
-- Note [Prune Keeps Referenced Externals]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'reachable' follows only home top-level binders ('deps' intersects
-- with 'topSet'), so it never holds a cross-module library identity:
-- deriving the kept-external set from it keeps nothing and every
-- backend then refuses the dangling reference ('unbound variable' on
-- CLR, 'unknown callee' on LLVM Phase B). The referenced externals are
-- instead the non-home, non-local free variables of the reachable
-- slice ('allFree' minus 'topSet', locals excluded since an external
-- row is always module-qualified). Unreferenced externals are still
-- dropped.
--
-- Note [Prune Keeps Twin-Spelled Constructor Uses]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC STG spells a bare nullary-constructor occurrence in value
-- position (a constructor passed as an argument or scrutinized as a
-- value rather than applied) as a variable use in the value
-- namespace: 'StgToMstg.useId' records it with the 'v' namespace
-- while the declaration 'StgToMstg.conRef' registers carries the
-- data namespace 'd' (see 'StgToMstg.nsPair'). 'conIdentsOf' therefore
-- collects e.g. @GHC.Internal.Stack.Types.EmptyCallStack@ as
-- @MstgIdent ... "v" "EmptyCallStack"@ although the only
-- 'MstgDataCon' row is @... "d" "EmptyCallStack"@. Intersecting the
-- raw candidate set with the declared constructors would silently
-- drop the declaration while the reachable slice still mentions the
-- constructor, and every backend then refuses the dangling reference
-- ('MstgToLlvmBitcode: unknown identifier' on LLVM Phase B,
-- 'unbound variable' on CLR). The kept set ('conSet') therefore
-- matches each declared constructor against both its own spelling
-- and its value-namespace twin ('valueTwin'): keeping is the safe
-- direction (a surplus row materializes one dead global downstream),
-- and an exact-name collision between an unrelated 'v' variable and
-- a same-module 'd' constructor cannot arise from Haskell source
-- (constructors are uppercase, variables lowercase).
-- See Note [Prune Keeps Twin-Spelled Constructor Uses] at 'conSet'
-- and 'valueTwin'.
pruneDeadFromEntry :: String -> MstgModule -> Either String MstgModule
pruneDeadFromEntry entry mm = do
  entryIdent <- case [ident | (ident, _) <- topBinds, miName ident == entry] of
    [] ->
      Left
        ( "prune: unknown entry "
            ++ entry
            ++ " (top-level: "
            ++ intercalate ", " (Set.toAscList (Set.fromList [miName ident | (ident, _) <- topBinds]))
            ++ ")"
        )
    [ident] -> Right ident
    cands -> case [ident | ident <- cands, miModule ident == Just ":Main"] of
      [ident] -> Right ident
      _ -> Left ("prune: ambiguous entry name across modules: " ++ entry)
  case Map.lookup entryIdent rhsByIdent of
    Just (MClosure {}) -> Right ()
    Just _ -> Left ("prune: entry right-hand side is not a function: " ++ entry)
    Nothing -> Left ("prune: entry has no right-hand side: " ++ entry)
  let reach = reachable topSet rhsByIdent entryIdent
      reachCons = Set.unions [conIdentsOf rhs | (ident, rhs) <- topBinds, ident `Set.member` reach]
      -- See Note [Prune Keeps Referenced Tycons]: class tycons and
      -- otherwise constructor-less case\/operation types are kept by
      -- direct reference, not through their constructors.
      reachTcs = Set.unions [tyconIdentsOf rhs | (ident, rhs) <- topBinds, ident `Set.member` reach]
      keepBind ident = ident `Set.member` reach
      -- Every identity the reachable slice mentions, including string
      -- rodata binders (never in 'topSet', so 'reachable' ignores them).
      allFree = Set.unions [freeVarsRhsSet rhs | (ident, rhs) <- topBinds, ident `Set.member` reach]
      keepStr ident = ident `Set.member` allFree
      items =
        [ group
        | item <- mstgItems mm
        , group <- pruneItem keepBind keepStr item
        ]
      -- See Note [Prune Keeps Twin-Spelled Constructor Uses]: a
      -- value-position use carries the 'v' twin of the declared 'd'
      -- constructor, so the declaration is kept on either spelling.
      conSet = Set.fromList [con | MstgDataCon con _ _ _ _ <- mstgDataCons mm, con `Set.member` reachCons || valueTwin con `Set.member` reachCons]
      -- See Note [Prune Keeps Referenced Tycons].
      tyconSet = Set.fromList [tc | MstgDataCon _ tc _ _ _ <- mstgDataCons mm, tc `Set.member` reachConsTcs conSet]
        `Set.union` reachTcs
      -- See Note [Prune Keeps Referenced Externals]: 'reach' only ever
      -- holds home top-level binders, so deriving the external set from
      -- it keeps nothing. The referenced externals are the non-home,
      -- non-local free variables of the reachable slice ('allFree').
      extSet = Set.filter (\ident -> ident `Set.notMember` topSet && not (isLocalIdent ident)) allFree
  Right
    ( mm
        { mstgItems = items
        , mstgDataCons = [dc | dc@(MstgDataCon con _ _ _ _) <- mstgDataCons mm, con `Set.member` conSet]
        , mstgTyCons = [tc | tc@(MstgTyCon ident _) <- mstgTyCons mm, ident `Set.member` tyconSet]
        , mstgExternals = [e | e@(MstgExternal ident _ _ _ _ _) <- mstgExternals mm, ident `Set.member` extSet]
        }
    )
  where
    topBinds = [(ident, rhs) | item <- mstgItems mm, MstgBind binder rhs <- bindsOf item, let ident = binderIdent binder]
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []
    topSet = Set.fromList [ident | (ident, _) <- topBinds]
    rhsByIdent = Map.fromList topBinds
    reachConsTcs cons = Set.fromList [tc | MstgDataCon con tc _ _ _ <- mstgDataCons mm, con `Set.member` cons]
    pruneItem keep _ (MBindGroup rec binds) =
      let kept = [MstgBind b rhs | MstgBind b rhs <- binds, keep (binderIdent b)]
       in [MBindGroup rec kept | not (null kept)]
    pruneItem _ keepStr (MStringItem b s) = [MStringItem b s | keepStr (binderIdent b)]

-- | Fixpoint of top-level binders reachable from the entry through
-- 'freeVarsRhs' (locals never intersect the top set, so they are
-- ignored here).
reachable :: Set.Set MstgIdent -> Map.Map MstgIdent MstgRhs -> MstgIdent -> Set.Set MstgIdent
reachable topSet rhss entry = go (Set.singleton entry)
  where
    go known =
      let step = Set.unions (Set.singleton entry : [deps ident | ident <- Set.toList known])
       in if step == known then known else go step
    deps ident = case Map.lookup ident rhss of
      Nothing -> Set.empty
      Just rhs -> Set.intersection (freeVarsRhsSet rhs) topSet

-- | Value-namespace twin of a declared constructor: the spelling a
-- value-position use carries (see Note [Prune Keeps Twin-Spelled
-- Constructor Uses]). Only the data namespace twins; any other
-- namespace maps to itself (already matched by the direct member
-- check in 'pruneDeadFromEntry').
valueTwin :: MstgIdent -> MstgIdent
valueTwin con
  | miNamespace con == "d" = con {miNamespace = "v"}
  | otherwise = con

-- | Constructor identities referenced by one right-hand side (tycons
-- resolve through the constructor table in 'pruneDeadFromEntry').
-- Value-position references ('MVar', 'MApp' function and argument
-- spots) are collected as candidates as well: GHC STG uses nullary
-- constructors such as @[]@ as first-class values, and the producer
-- spells those as 'MVar' (see Note [List ADT Value Constructors] in
-- @JstgToCil@). Candidates are safe: 'pruneDeadFromEntry' intersects
-- with the declared constructors modulo the value-namespace twin
-- (See Note [Prune Keeps Twin-Spelled Constructor Uses]), and a
-- module-local binder can never match a module-qualified constructor
-- declaration.
conIdentsOf :: MstgRhs -> Set.Set MstgIdent
conIdentsOf = \case
  MClosure _ _ _ _ body _ _ -> conIdentsOfExpr body
  MConRhs _ con args _ -> Set.insert con (Set.unions (map conIdentsOfArg args))
  MThunk body -> conIdentsOfExpr body
  MSingleEntry body -> conIdentsOfExpr body
  MSelector _ con scrut -> Set.insert con (conIdentsOfArg scrut)

conIdentsOfExpr :: MstgExpr -> Set.Set MstgIdent
conIdentsOfExpr = \case
  MApp fun args -> Set.unions (Set.singleton fun : map conIdentsOfArg args)
  MVar ident -> Set.singleton ident
  MLit _ -> Set.empty
  MCon con args -> Set.insert con (Set.unions (map conIdentsOfArg args))
  MOp _ _ _ _ -> Set.empty
  MCase scrut _ _ alts ->
    Set.unions (conIdentsOfExpr scrut : [Set.unions (conIdentsOfAlt alt) | alt <- alts])
  MLet _ binds body -> Set.unions (conIdentsOfExpr body : [conIdentsOf rhs | MstgBind _ rhs <- binds])
  MLetNoEscape _ binds body -> Set.unions (conIdentsOfExpr body : [conIdentsOf rhs | MstgBind _ rhs <- binds])
  MTick _ body -> conIdentsOfExpr body
  MDirectCall _ _ _ -> Set.empty
  MPureRecCall _ _ _ _ -> Set.empty
  MUnboxedReturn con args -> Set.insert con (Set.unions (map conIdentsOfArg args))
  MAllocCon _ con args -> Set.insert con (Set.unions (map conIdentsOfArg args))
  MAllocSelector _ con scrut -> Set.insert con (conIdentsOfArg scrut)
  MSpeculativeEval _ fast fallback -> Set.union (conIdentsOfExpr fast) (conIdentsOfExpr fallback)
  MRegionVirtualCon con args -> Set.insert con (Set.unions (map conIdentsOfArg args))
  MTmcLoop _ _ nil con _ _ -> Set.insert con (conIdentsOfExpr nil)
  MManagedSlice _ _ _ -> Set.empty
  MSimdCountedLoop _ _ _ body -> conIdentsOfExpr body
  MMakeHaskellWeak _ _ _ -> Set.empty
  MChargeBytes _ body -> conIdentsOfExpr body
  where
    conIdentsOfAlt (MstgAlt MDefaultAlt _ rhs) = [conIdentsOfExpr rhs]
    conIdentsOfAlt (MstgAlt (MLitAlt _) _ rhs) = [conIdentsOfExpr rhs]
    conIdentsOfAlt (MstgAlt (MDataAlt con) _ rhs) = [Set.insert con (conIdentsOfExpr rhs)]

conIdentsOfArg :: MstgArg -> Set.Set MstgIdent
conIdentsOfArg (MVarArg ident) = Set.singleton ident
conIdentsOfArg (MLitArg _) = Set.empty

-- | Tycon identities referenced by one right-hand side: exactly the
-- 'MAlgAlt' case types and the 'MOp' result tycons (see Note [Prune
-- Keeps Referenced Tycons]). Constructor positions carry no tycon, so
-- only these two sites contribute; data-constructor references resolve
-- through 'conIdentsOf' instead.
tyconIdentsOf :: MstgRhs -> Set.Set MstgIdent
tyconIdentsOf = \case
  MClosure _ _ _ _ body _ _ -> tyconIdentsOfExpr body
  MConRhs _ _ _ _ -> Set.empty
  MThunk body -> tyconIdentsOfExpr body
  MSingleEntry body -> tyconIdentsOfExpr body
  MSelector _ _ _ -> Set.empty

tyconIdentsOfExpr :: MstgExpr -> Set.Set MstgIdent
tyconIdentsOfExpr = \case
  MApp _ _ -> Set.empty
  MVar _ -> Set.empty
  MLit _ -> Set.empty
  MCon _ _ -> Set.empty
  MOp _ _ _ tycon -> maybe Set.empty Set.singleton tycon
  MCase scrut _ altType alts ->
    Set.unions (tyconIdentsOfExpr scrut : altTycon altType : map tyconIdentsOfAlt alts)
  MLet _ binds body -> Set.unions (tyconIdentsOfExpr body : [tyconIdentsOf rhs | MstgBind _ rhs <- binds])
  MLetNoEscape _ binds body -> Set.unions (tyconIdentsOfExpr body : [tyconIdentsOf rhs | MstgBind _ rhs <- binds])
  MTick _ body -> tyconIdentsOfExpr body
  MDirectCall _ _ _ -> Set.empty
  MPureRecCall _ _ _ _ -> Set.empty
  MUnboxedReturn _ _ -> Set.empty
  MAllocCon _ _ _ -> Set.empty
  MAllocSelector _ _ _ -> Set.empty
  MSpeculativeEval _ fast fallback -> Set.union (tyconIdentsOfExpr fast) (tyconIdentsOfExpr fallback)
  MRegionVirtualCon _ _ -> Set.empty
  MTmcLoop _ _ nil _ _ _ -> tyconIdentsOfExpr nil
  MManagedSlice _ _ _ -> Set.empty
  MSimdCountedLoop _ _ _ body -> tyconIdentsOfExpr body
  MMakeHaskellWeak _ _ _ -> Set.empty
  MChargeBytes _ body -> tyconIdentsOfExpr body
  where
    altTycon (MAlgAlt tc) = Set.singleton tc
    altTycon _ = Set.empty
    tyconIdentsOfAlt (MstgAlt _ _ rhs) = tyconIdentsOfExpr rhs

-- ---------------------------------------------------------------------------
-- Canonical worker disambiguation
-- ---------------------------------------------------------------------------

-- Note [Canonical Worker Disambiguation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every backend keys its symbol table by bare binder name, so two
-- distinct top-level identities sharing one 'miName' can never link.
-- GHC routinely emits such same-named binders: harness loop workers
-- ('$lgo1'\/'$lgo3'), a 'go' worker repeated across modules, or the
-- ':Main' program 'main' next to the user's 'Main.main'. Worse, two
-- reachable same-named binders (':Main.main' calling 'Main.main', or
-- 'Main.main' calling a helper 'Lib.main') both survive pruning and
-- fail 'checkUniqueTopNames' with a name collision.
--
-- 'disambiguateTopBinders' renames every top-level value binder that
-- does not resolve to the link entry, qualifying it by
-- @(unit, module, unique)@ so GHC-distinct same-named binders never
-- share the bare name:
--
-- * Only occurrence names claimed by two or more distinct identities
--   are renamed (the single entry identity is resolved up front via
--   'resolveEntryIdent': candidates sharing the entry occurrence name
--   prefer the ':Main' module wrapper, then the 'Main' module, then
--   module order; every *other* entry-named binder ('Main.main',
--   'Lib.main') is renamed like any other worker, so ':Main.main' +
--   'Main.main'\/'Lib.main' never collide after pruning). Unique names
--   pass through untouched, which makes disambiguation a fixpoint:
--   re-running it on an already-disambiguated unit (e.g. a prepared
--   module linked again downstream) renames nothing.
-- * References are rewritten by EXACT 'MstgIdent' match over the whole
--   link unit (binders, bodies, closure free-variable rows, externals).
--   Module-local binders carry no unit\/module and RTS\/prim externals
--   never appear as map keys, so both are untouched; cross-module uses
--   resolve because a use and its binder are the same 'globalId'
--   identity. Unmapped identities pass through (fail closed downstream).
-- * Lexical shadowing is preserved: entering a scope that binds locals
--   ('MClosure' args, 'MLet'\/'MLetNoEscape' binds, 'MCase'
--   scrutinee\/alt binders, the 'MTmcLoop' hole, the
--   'MSimdCountedLoop' index) removes those exact identities from the
--   rename map ('Map.withoutKeys'), and local binder definitions are
--   never rewritten through the top-level map (an 'MstgOpt'-synthesized
--   local sharing an 'MstgIdent' with a top-level binder keeps
--   referring to the local).
-- * Constructor\/tycon table rows ('mstgDataCons'\/'mstgTyCons') are
--   never rewritten through the value-binder map (it only keys value
--   binders).
-- * Deterministic: the same input modules always produce the same
--   output names (all orders use 'Ord MstgIdent', never 'show').
--
-- Callers run this BEFORE merge\/prune, so production multi-module
-- links never see the collision: see
-- 'UnifiedMultiTargetLink.prepareForLink' (which disambiguates every
-- link) and the canonical Track F driver (which disambiguates before
-- 'mergeForLink'). Entry-named binders that survive pruning still fail
-- closed downstream, as before.

-- | Rename every top-level value binder sharing its occurrence name
-- with another distinct identity (except the resolved link entry),
-- qualifying it by @(unit, module, unique)@. See Note [Canonical
-- Worker Disambiguation].
disambiguateTopBinders :: String -> [MstgModule] -> [MstgModule]
disambiguateTopBinders entry mms =
  map (renameModule renameMap) mms
  where
    renameMap = buildRenameMap entry mms

-- | Count renamed top-level binders (forensics for the @renamed=@
-- line). Set difference, $O(B \log B)$.
countRenamed :: [MstgModule] -> [MstgModule] -> Int
countRenamed before after =
  sum
    [ Set.size (Set.fromList (topIdents mm1) `Set.difference` Set.fromList (topIdents mm0))
    | (mm0, mm1) <- zip before after
    ]
  where
    topIdents mm = [binderIdent b | item <- mstgItems mm, MstgBind b _ <- bindsOfItem item]
    bindsOfItem (MBindGroup _ binds) = binds
    bindsOfItem _ = []

-- | Build the exact-match rename map for the whole link unit. Fresh
-- names are qualified by @(namespace, unit, module, ordinal)@; a final
-- deterministic de-duplication pass appends @__cN@ if two distinct
-- identities ever produce the same spelling (fail safe, never merge).
-- See Note [Canonical Worker Disambiguation].
buildRenameMap :: String -> [MstgModule] -> Map.Map MstgIdent MstgIdent
buildRenameMap entry mms = Map.fromList (dedupeFresh renamed)
  where
    tops =
      [ ident
      | mm <- mms
      , item <- mstgItems mm
      , MstgBind binder _ <- bindsOfItem item
      , let ident = binderIdent binder
      ]
    entryKeep = resolveEntryIdent entry tops
    -- Occurrence names claimed by two or more distinct identities:
    -- only these can break backend symbol tables. Fixpoint: on an
    -- already-disambiguated unit every name is unique, so 'targets' is
    -- empty and the rename map is empty.
    -- B3: groups accumulate sets instead of 'fromListWith' @(++)@
    -- (identical collision sets; see Note [B3 Mstg Driver Perf] in
    -- 'MstgAst').
    colliding =
      Set.fromList
        [ name
        | (name, idents) <- Map.toList groups
        , Set.size idents > 1
        ]
      where
        groups :: Map.Map String (Set.Set MstgIdent)
        groups =
          Map.fromListWith Set.union [(miName ident, Set.singleton ident) | ident <- tops]
    targets =
      [ ident
      | ident <- tops
      , miName ident `Set.member` colliding
      , Just ident /= entryKeep
      ]
    bindsOfItem (MBindGroup _ binds) = binds
    bindsOfItem _ = []
    -- Resolve the single entry identity up front: candidates sharing
    -- the entry occurrence name prefer the ':Main' module wrapper,
    -- then the 'Main' module, then module order.
    resolveEntryIdent :: String -> [MstgIdent] -> Maybe MstgIdent
    resolveEntryIdent want idents = prefer (filter ((== want) . miName) idents)
      where
        prefer [] = Nothing
        prefer cands@(fallback : _) =
          Just $ case filter ((== Just ":Main") . miModule) cands of
            (ident : _) -> ident
            [] -> case filter ((== Just "Main") . miModule) cands of
              (ident : _) -> ident
              [] -> fallback
    -- Stable per-identity index within its (unit, module, ns, parent,
    -- name) group; covers ordinal-less external identities sharing one
    -- occurrence name in a module.
    groupKey ident =
      (miUnit ident, miModule ident, miNamespace ident, miParent ident, miName ident)
    ranked =
      concatMap rankGroup groupSorted
    -- B3: groups accumulate sets instead of 'fromListWith' @(++)@
    -- (the downstream 'rankGroup' sorts, so accumulation order is
    -- irrelevant; see Note [B3 Mstg Driver Perf] in 'MstgAst').
    groupSorted =
      map Set.toList
        (Map.elems
          (Map.fromListWith Set.union [(groupKey ident, Set.singleton ident) | ident <- targets]))
    rankGroup idents =
      zip (sort idents) [0 :: Int ..]
    renamed =
      [ (ident, ident {miName = freshName ident idx})
      | (ident, idx) <- ranked
      ]
    -- Deterministic de-duplication of fresh spellings: singletons keep
    -- their spelling; a group sharing one spelling gets @__cN@ suffixes
    -- in old-identity order (fail safe, never merged).
    dedupeFresh pairs = concatMap fixGroup (Map.toList bySpelling)
      where
        -- B3: groups accumulate sets instead of 'fromListWith' @(++)@
        -- (fix groups sort by old identity, so accumulation order is
        -- irrelevant; see Note [B3 Mstg Driver Perf] in 'MstgAst').
        bySpelling :: Map.Map String (Set.Set (MstgIdent, MstgIdent))
        bySpelling =
          Map.fromListWith Set.union
            [(miName new, Set.singleton (old, new)) | (old, new) <- pairs]
        fixGroup (_, singletons) = case Set.toList singletons of
          [(old, new)] -> [(old, new)]
          olds ->
            [ (old, new {miName = miName new ++ "__c" ++ show n})
            | (n, (old, new)) <- zip [1 :: Int ..] (sortOn fst olds)
            ]
    freshName ident idx =
      sym (miName ident) ++ "__" ++ sym (miNamespace ident)
        ++ maybe "" (("__p" ++) . sym) (miParent ident)
        ++ "_" ++ sym (maybe "nounit" id (miUnit ident))
        ++ "_" ++ sym (maybe "nomod" id (miModule ident))
        ++ "_u" ++ maybe (show idx) show (miOrdinal ident)
    sym = map (\c -> if isAlphaNum c || c == '$' then c else '_')

-- | Apply an exact-match rename map to every identity in a module:
-- top-level binders, bodies, closure free-variable rows, and externals
-- (so home-resolving externals still match their renamed binders).
-- Local binder definitions and constructor\/tycon table rows pass
-- through unchanged; scopes binding locals shadow the map. Unmapped
-- identities pass through unchanged.
-- See Note [Canonical Worker Disambiguation].
renameModule :: Map.Map MstgIdent MstgIdent -> MstgModule -> MstgModule
renameModule ren mm = mm
  { mstgExternals = map renameExternal (mstgExternals mm)
  , mstgItems = map renameTopItem (mstgItems mm)
  }
  where
    renameTopItem (MBindGroup rec binds) = MBindGroup rec (map renameTopBind binds)
    renameTopItem (MStringItem binder bytes) =
      MStringItem (renameTopBinder binder) bytes
    renameTopBinder (MstgBinder ident reps ex) = MstgBinder (renameIdent ren ident) reps ex
    renameTopBind (MstgBind binder rhs) = MstgBind (renameTopBinder binder) (renameRhs ren rhs)
    renameExternal (MstgExternal ident arity lambda details reps dead) =
      MstgExternal (renameIdent ren ident) arity lambda details reps dead
    shadow scope locals = Map.withoutKeys scope (Set.fromList locals)
    renameArg scope (MVarArg ident) = MVarArg (renameIdent scope ident)
    renameArg _ lit = lit
    renameAltCon _ MDefaultAlt = MDefaultAlt
    renameAltCon scope (MDataAlt con) = MDataAlt (renameIdent scope con)
    renameAltCon _ (MLitAlt lit) = MLitAlt lit
    renameAltType _ MPolyAlt = MPolyAlt
    renameAltType _ (MMultiAlt n) = MMultiAlt n
    renameAltType scope (MAlgAlt con) = MAlgAlt (renameIdent scope con)
    renameAltType _ (MPrimAlt rep) = MPrimAlt rep
    renameAlt scope (MstgAlt con binders body) =
      MstgAlt (renameAltCon scope con) binders (renameExpr scopeBody body)
      where
        scopeBody = shadow scope (map binderIdent binders)
    renameLocalBinds scope binds =
      let scopeLocal = shadow scope [binderIdent b | MstgBind b _ <- binds]
      in (scopeLocal, [MstgBind b (renameRhs scopeLocal rhs) | MstgBind b rhs <- binds])
    renameRhs scope (MClosure upd ccs free args body reps dd) =
      MClosure upd ccs (map (renameIdent scope) free) args (renameExpr scopeArgs body) reps dd
      where
        scopeArgs = shadow scope (map binderIdent args)
    renameRhs scope (MConRhs tag con args layout) =
      MConRhs tag (renameIdent scope con) (map (renameArg scope) args) layout
    renameRhs scope (MThunk body) = MThunk (renameExpr scope body)
    renameRhs scope (MSingleEntry body) = MSingleEntry (renameExpr scope body)
    renameRhs scope (MSelector n con scrut) = MSelector n (renameIdent scope con) (renameArg scope scrut)
    renameExpr scope expr = case expr of
      MApp fun args -> MApp (renameIdent scope fun) (map (renameArg scope) args)
      MVar ident -> MVar (renameIdent scope ident)
      MLit lit -> MLit lit
      MCon con args -> MCon (renameIdent scope con) (map (renameArg scope) args)
      MOp op args reps tycon -> MOp op (map (renameArg scope) args) reps (fmap (renameIdent scope) tycon)
      MCase scrut binder ty alts ->
        MCase (renameExpr scope scrut) binder (renameAltType scope ty) (map (renameAlt scopeAlt) alts)
        where
          scopeAlt = shadow scope (binderIdent binder : [ident | MstgAlt _ bs _ <- alts, ident <- map binderIdent bs])
      MLet rec binds body ->
        MLet rec binds' (renameExpr scopeLocal body)
        where
          (scopeLocal, binds') = renameLocalBinds scope binds
      MLetNoEscape rec binds body ->
        MLetNoEscape rec binds' (renameExpr scopeLocal body)
        where
          (scopeLocal, binds') = renameLocalBinds scope binds
      MTick name body -> MTick name (renameExpr scope body)
      MDirectCall fun args reps -> MDirectCall (renameIdent scope fun) (map (renameArg scope) args) reps
      MPureRecCall fun args depth reps ->
        MPureRecCall (renameIdent scope fun) (map (renameArg scope) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn (renameIdent scope con) (map (renameArg scope) args)
      MAllocCon pub con args -> MAllocCon pub (renameIdent scope con) (map (renameArg scope) args)
      MAllocSelector n con scrut -> MAllocSelector n (renameIdent scope con) (renameArg scope scrut)
      MSpeculativeEval n fast slow ->
        MSpeculativeEval n (renameExpr scope fast) (renameExpr scope slow)
      MRegionVirtualCon con args -> MRegionVirtualCon (renameIdent scope con) (map (renameArg scope) args)
      MTmcLoop hole input nil cons fun tl ->
        MTmcLoop hole (renameArg scope input) (renameExpr scopeLoop nil)
          (renameIdent scopeLoop cons) (renameIdent scopeLoop fun) (renameIdent scopeLoop tl)
        where
          scopeLoop = shadow scope [binderIdent hole]
      MManagedSlice owner off len ->
        MManagedSlice (renameArg scope owner) (renameArg scope off) (renameArg scope len)
      MSimdCountedLoop n idx bound body ->
        MSimdCountedLoop n idx (renameArg scope bound) (renameExpr scopeBody body)
        where
          scopeBody = shadow scope [binderIdent idx]
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (renameArg scope key) (renameArg scope val) (fmap (renameArg scope) fin)
      MChargeBytes n body -> MChargeBytes n (renameExpr scope body)

-- | Exact-match rename of one identity (unmapped passes through).
renameIdent :: Map.Map MstgIdent MstgIdent -> MstgIdent -> MstgIdent
renameIdent ren ident = Map.findWithDefault ident ident ren

-- Note [WasmGC materialises bare top-level values]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Linking several modules can leave a home top-level nullary closure
-- referenced in expression position as a bare 'MVar': @Main.entry@
-- aliasing @B.fb@, @B.fb@ aliasing @A.fa@. The JVM, CIL and LLVM
-- backends resolve such a top by identity, but the WasmGC lowerer's
-- variable environment is locals-only, so a bare top reference refuses
-- with @unbound variable@ even though the binding is present, linked
-- and pruned-in (observed on the multi-module CAS DAG slice). Forcing
-- a nullary top is exactly a nullary call, so 'materializeWasmTopRefs'
-- rewrites every unshadowed expression-position 'MVar' naming a home
-- nullary top ('MClosure' with no arguments, 'MThunk', 'MSingleEntry',
-- 'MConRhs', 'MSelector') to @MApp ident []@, for the WasmGC target
-- only. The set is exactly the tops the WasmGC lowerer registers as
-- nullary functions in its @collectTops@ census ('MConRhs' and
-- 'MSelector' included), so a folded cross-module CAF such as
-- @LibA.baseVal = IS 42@ ('MConRhs' over a lifted small-'Integer'
-- constructor cell, built by the top's own function with its literal
-- field untouched -- no unboxing, no wrapping) forces through the
-- same call path as a nullary closure instead of refusing as an
-- unbound variable in sort inference. Argument and call-head
-- positions (higher-order passing), non-nullary tops, externals and
-- shadowed locals pass through unchanged, so anything still
-- unresolvable keeps refusing downstream fail-closed instead of being
-- silently invented here.
materializeWasmTopRefs :: MstgModule -> MstgModule
materializeWasmTopRefs mm = mm {mstgItems = map matItem (mstgItems mm)}
  where
    -- A closure with declared free variables ('rhsFree') is open:
    -- a nullary call would invoke it without its captures, so it
    -- is not a nullary top (matching @isNullaryTop@ in
    -- 'InTreeMstgPipeline' and the JVM @checkTopCaf@ open-CAF
    -- refusal in 'JvmProductionLower'). An identity bound by two
    -- differing right-hand sides is ambiguous and likewise never
    -- materialises: the reference stays bare and refuses
    -- downstream instead of silently aliasing the first definition
    -- ('collectTops' in the WasmGC backend poisons the same
    -- identities). Exact-duplicate binds keep the first, per
    -- Note [Merge Drops Exact-Duplicate Bindings].
    nullaryTop rhs = case rhs of
      MClosure _ _ free args _ _ _ -> null args && null free
      MThunk _ -> True
      MSingleEntry _ -> True
      -- See Note [WasmGC materialises bare top-level values]:
      -- 'collectTops' registers constructor and selector tops as
      -- nullary functions too, so forcing one is a nullary call.
      MConRhs _ _ _ _ -> True
      MSelector _ _ _ -> True
    topBinds =
      [ (binderIdent binder, b)
      | item <- mstgItems mm
      , MBindGroup _ binds <- [item]
      , b@(MstgBind binder _) <- binds
      ]
    rhsSets = foldl step Map.empty topBinds
      where
        step acc (ident, MstgBind _ rhs) =
          Map.insert ident (Set.insert rhs (Map.findWithDefault Set.empty ident acc)) acc
    closedNullary =
      Set.fromList
        [ ident
        | (ident, rhss) <- Map.toList rhsSets
        , all nullaryTop (Set.toList rhss)
        ]
    ambiguous =
      Set.fromList [ident | (ident, rhss) <- Map.toList rhsSets, Set.size rhss > 1]
    tops = closedNullary `Set.difference` ambiguous
    matItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map matTopBind binds)
      MStringItem binder bytes -> MStringItem binder bytes
    matTopBind (MstgBind binder rhs) = MstgBind binder (matRhs Set.empty rhs)
    matBinds locals binds =
      let locals' = Set.union locals (Set.fromList [binderIdent b | MstgBind b _ <- binds])
       in [MstgBind b (matRhs locals' rhs) | MstgBind b rhs <- binds]
    matRhs locals rhs = case rhs of
      MClosure upd ccs free args body reps dd ->
        MClosure upd ccs free args
          (matExpr
            (Set.union locals
              (Set.union (Set.fromList free) (Set.fromList (map binderIdent args))))
            body)
          reps dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (matExpr locals body)
      MSingleEntry body -> MSingleEntry (matExpr locals body)
      MSelector _ _ _ -> rhs
    matExpr locals expr = case expr of
      MVar ident
        | ident `Set.member` tops && ident `Set.notMember` locals -> MApp ident []
        | otherwise -> MVar ident
      MApp _ _ -> expr
      MLit _ -> expr
      MCon _ _ -> expr
      MOp _ _ _ _ -> expr
      MDirectCall _ _ _ -> expr
      MPureRecCall _ _ _ _ -> expr
      MUnboxedReturn _ _ -> expr
      MAllocCon _ _ _ -> expr
      MAllocSelector _ _ _ -> expr
      MRegionVirtualCon _ _ -> expr
      MManagedSlice _ _ _ -> expr
      MMakeHaskellWeak _ _ _ -> expr
      MCase scrut binder ty alts ->
        MCase (matExpr locals scrut) binder ty (map matAlt alts)
        where
          matAlt (MstgAlt con binders body) =
            MstgAlt con binders
              (matExpr
                (Set.union locals
                  (Set.fromList (binderIdent binder : map binderIdent binders)))
                body)
      MLet rec binds body -> MLet rec (matBinds locals binds) (matExpr locals' body)
        where
          locals' = Set.union locals (Set.fromList [binderIdent b | MstgBind b _ <- binds])
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (matBinds locals binds) (matExpr locals' body)
        where
          locals' = Set.union locals (Set.fromList [binderIdent b | MstgBind b _ <- binds])
      MTick tag body -> MTick tag (matExpr locals body)
      MChargeBytes n body -> MChargeBytes n (matExpr locals body)
      MSpeculativeEval n fast slow ->
        MSpeculativeEval n (matExpr locals fast) (matExpr locals slow)
      MTmcLoop hole input nil cons fun tl ->
        MTmcLoop hole input
          (matExpr (Set.insert (binderIdent hole) locals) nil)
          cons fun tl
      MSimdCountedLoop n idx bound body ->
        MSimdCountedLoop n idx bound (matExpr (Set.insert (binderIdent idx) locals) body)

-- ---------------------------------------------------------------------------
-- Full pipeline: link, prune, lint, optimize, emit, verify
-- ---------------------------------------------------------------------------

-- Note [W291 Unified Link Preparation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Before this slice the driver path merged validated modules directly
-- while @UnifiedMultiTargetLink.prepareForLink@ first ran
-- 'disambiguateTopBinders': a two-module batch whose entry slice reaches
-- two distinct same-named top-level workers (@Lib.go@ and @Main.go@,
-- both @NOINLINE@ so STG keeps them) linked through the link path but
-- failed @checkUniqueTopNames@ with exit 3 on the live-GHC driver path.
-- 'prepareLinkedModule' is now the single preparation every compile
-- entry shares -- tiered, epoch-cached, DAG-cached, @.bmstg@ dump, and
-- the link's @prepareForLink@ (which adds only its final lint): rename
-- colliding top-level workers by exact identity, merge, normalize
-- alternative order, unbox the boxed-@Int@ entry, prune to the entry
-- slice, and enforce top-level name uniqueness. Disambiguation is a
-- fixpoint on collision-free units (unique names pass through
-- untouched), so previously linking inputs produce byte-identical
-- modules and cache keys; only inputs that used to collide get the
-- qualified names the link path always gave them.
--
-- Cache-key stability matters here: epoch, DAG, and bundle keys derive
-- from module bytes, so a preparation change that rewrote every module
-- would spuriously miss every cache in the fleet. It does not:
-- 'disambiguateTopBinders' renames only occurrence names claimed by two
-- or more distinct identities (the resolved entry identity excepted),
-- so a collision-free unit comes out byte-identical and every key
-- derived from it is unchanged. The DAG-cached path still plans from
-- the original input modules and its miss path re-enters the direct
-- compile, which prepares again; because preparation is a fixpoint on
-- already-prepared units, hit and miss artifacts agree byte for byte.
-- The @.bmstg@ dump gains the same property: a colliding multi-module
-- batch now freezes the disambiguated module the backends will see
-- instead of a stream whose re-entry would fail uniqueness.
-- See Note [W291 Unified Link Preparation].

-- | Prepare validated input modules for emission: the shared
-- disambiguate-then-merge-then-prune step of
-- Note [W291 Unified Link Preparation]. Fails closed with the
-- offending stage named; never spawns a subprocess.
prepareLinkedModule :: PipelineOpts -> [MstgModule] -> Either String MstgModule
prepareLinkedModule opts validated = do
  merged <-
    mergeMstgModules (disambiguateTopBinders (poEntry opts) validated)
  -- Library mode (empty entry): no entry binder is designated, so
  -- nothing is unboxed or pruned -- every top-level binder survives
  -- for the boot-archive jar / .bmstg dump doors. An executable
  -- compile still needs a named entry (see the tiered guard below).
  -- See Note [W297 Library Mode And Boot Archive].
  prepared <-
    if null (poEntry opts)
      then Right (normalizeAltOrder merged)
      else do
        let unboxed = unboxIntEntry (poEntry opts) (normalizeAltOrder merged)
        pruneDeadFromEntry (poEntry opts) unboxed
  checkUniqueTopNames prepared
  -- The ordinal supply of each captured module starts at zero. A join
  -- can therefore reintroduce drift even after the individual modules
  -- passed lint. See Note [Shadowed Local Ordinals (w297-g01)].
  Right (case validated of
    _ : _ : _ -> renameShadowedLocals prepared
    _ -> prepared)

-- Note [W297 Library Mode And Boot Archive]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Boot-archive documents (207 pinned modules) are a library, not a
-- program: no @Main.entry@ exists, so the executable doors above --
-- unbox the entry, prune to its reachable slice -- refuse them
-- ('prune: unknown entry'). The boot door below compiles every
-- module whole through 'compileBootArchive' (the shared core of
-- @JvmBootArchiveLower.compileBootDocsToExecutableJar@, whose
-- module is not in this package's module list: the jar packing
-- here mirrors its @packBootDocs True@ exactly -- verifier splice,
-- emission gate, executable manifest, sorted entries) with zero
-- subprocesses. Decoding @.jstg.json@ first applies
-- 'alphaRenameLocalBinders': the JSON producer restarts local
-- ordinals per top-level binder, so one local identity can carry
-- two disagreeing rep lists and '-dmstg-lint' refuses the module
-- as binder rep drift before any backend runs (the same
-- canonicalization the StgToMstg driver applies to its own output;
-- see Note [Module-wide local identities] there). Top-level and
-- global identities are untouched.
-- See Note [W297 Library Mode And Boot Archive].

-- | Rename local binders to module-wide unique identities: a
-- per-name counter continues across the whole module while the
-- old-to-new map stays lexically scoped (closure formals, case
-- binder with alternatives, each alternative, each let group, TMC
-- hole, SIMD index), so a use resolves only through its enclosing
-- binders. Unregistered local uses pass through for the linter.
alphaRenameLocalBinders :: MstgModule -> MstgModule
alphaRenameLocalBinders mm =
  mm {mstgItems = fst (runAlphaRen (mapM renItem (mstgItems mm)) (Map.empty, Map.empty))}
  where
    getsA f = AlphaRen $ \st -> (f st, st)
    modifyA f = AlphaRen $ \st -> ((), f st)
    alphaLocal i = case (miUnit i, miModule i, miOrdinal i) of
      (Nothing, Nothing, Just _) -> True
      _ -> False
    registerA i
      | alphaLocal i = do
          let key = (miNamespace i, miName i, miParent i)
          n <- getsA (Map.findWithDefault 0 key . fst)
          let fresh = i {miOrdinal = Just (fromIntegral n)}
          modifyA $ \(cs, m) -> (Map.insert key (n + 1) cs, Map.insert i fresh m)
          pure fresh
      | otherwise = pure i
    useA i
      | alphaLocal i = do
          m <- getsA snd
          pure (Map.findWithDefault i i m)
      | otherwise = pure i
    binderA b = do
      i <- registerA (binderIdent b)
      pure b {binderIdent = i}
    scopedA act = do
      saved <- getsA snd
      a <- act
      modifyA $ \(cs, _m) -> (cs, saved)
      pure a
    renItem item = do
      modifyA $ \(cs, _m) -> (cs, Map.empty)
      case item of
        MBindGroup isRec binds -> MBindGroup isRec <$> bindsA binds
        MStringItem binder hex -> do
          binder' <- binderA binder
          pure (MStringItem binder' hex)
    bindsA binds = do
      ids <- mapM (\(MstgBind b _) -> registerA (binderIdent b)) binds
      mapM (\(MstgBind b r, i) -> do
              r' <- rhsA r
              pure (MstgBind b {binderIdent = i} r'))
           (zip binds ids)
    rhsA = \case
      MClosure u c free args body reps dead -> do
        free' <- mapM useA free
        (args', body') <- scopedA $ do
          args' <- mapM binderA args
          body' <- exprA body
          pure (args', body')
        pure (MClosure u c free' args' body' reps dead)
      MConRhs c con as ticks -> do
        con' <- useA con
        as' <- mapM argA as
        pure (MConRhs c con' as' ticks)
      MThunk e -> MThunk <$> exprA e
      MSingleEntry e -> MSingleEntry <$> exprA e
      MSelector n con a -> do
        con' <- useA con
        a' <- argA a
        pure (MSelector n con' a')
    argA = \case
      MVarArg v -> MVarArg <$> useA v
      MLitArg l -> pure (MLitArg l)
    altA (MstgAlt con bs r) = do
      con' <- case con of
        MDefaultAlt -> pure MDefaultAlt
        MDataAlt c -> MDataAlt <$> useA c
        MLitAlt l -> pure (MLitAlt l)
      (bs', r') <- scopedA $ do
        bs' <- mapM binderA bs
        r' <- exprA r
        pure (bs', r')
      pure (MstgAlt con' bs' r')
    exprA = \case
      MApp f as -> do f' <- useA f; as' <- mapM argA as; pure (MApp f' as')
      MVar v -> MVar <$> useA v
      MLit l -> pure (MLit l)
      MCon c as -> do c' <- useA c; as' <- mapM argA as; pure (MCon c' as')
      MOp op as reps tc -> do
        as' <- mapM argA as
        tc' <- traverse useA tc
        pure (MOp op as' reps tc')
      MCase scrut binder at alts -> do
        scrut' <- exprA scrut
        (binder', alts') <- scopedA $ do
          binder' <- binderA binder
          alts' <- mapM altA alts
          pure (binder', alts')
        pure (MCase scrut' binder' at alts')
      MLet isRec binds body -> letA MLet isRec binds body
      MLetNoEscape isRec binds body -> letA MLetNoEscape isRec binds body
      MTick t e -> MTick t <$> exprA e
      MDirectCall f as reps -> do f' <- useA f; as' <- mapM argA as; pure (MDirectCall f' as' reps)
      MPureRecCall f as n reps -> do f' <- useA f; as' <- mapM argA as; pure (MPureRecCall f' as' n reps)
      MUnboxedReturn f as -> do f' <- useA f; as' <- mapM argA as; pure (MUnboxedReturn f' as')
      MAllocCon pm c as -> do c' <- useA c; as' <- mapM argA as; pure (MAllocCon pm c' as')
      MAllocSelector n c a -> do c' <- useA c; a' <- argA a; pure (MAllocSelector n c' a')
      MSpeculativeEval n f fb -> do f' <- exprA f; fb' <- exprA fb; pure (MSpeculativeEval n f' fb')
      MRegionVirtualCon c as -> do c' <- useA c; as' <- mapM argA as; pure (MRegionVirtualCon c' as')
      MTmcLoop hole input nil a b c -> do
        (hole', input', nil', a', b', c') <- scopedA $ do
          hole' <- binderA hole
          input' <- argA input
          nil' <- exprA nil
          a' <- useA a
          b' <- useA b
          c' <- useA c
          pure (hole', input', nil', a', b', c')
        pure (MTmcLoop hole' input' nil' a' b' c')
      MManagedSlice a b c -> do
        a' <- argA a
        b' <- argA b
        c' <- argA c
        pure (MManagedSlice a' b' c')
      MSimdCountedLoop n idx bound body -> do
        bound' <- argA bound
        (idx', body') <- scopedA $ do
          idx' <- binderA idx
          body' <- exprA body
          pure (idx', body')
        pure (MSimdCountedLoop n idx' bound' body')
      MMakeHaskellWeak k v fin -> do
        k' <- argA k
        v' <- argA v
        fin' <- traverse argA fin
        pure (MMakeHaskellWeak k' v' fin')
      MChargeBytes n e -> MChargeBytes n <$> exprA e
    letA mk isRec binds body = do
      (binds', body') <- scopedA $ do
        binds' <- bindsA binds
        body' <- exprA body
        pure (binds', body')
      pure (mk isRec binds' body')

-- | Rename state for 'alphaRenameLocalBinders': per-name counters
-- plus the lexically scoped old-to-new local identity map.
type AlphaRenState = (Map.Map (String, String, Maybe String) Int, Map.Map MstgIdent MstgIdent)

newtype AlphaRen a = AlphaRen {runAlphaRen :: AlphaRenState -> (a, AlphaRenState)}

instance Functor AlphaRen where
  fmap f (AlphaRen g) = AlphaRen $ \st -> let (a, st') = g st in (f a, st')

instance Applicative AlphaRen where
  pure a = AlphaRen $ \st -> (a, st)
  AlphaRen f <*> AlphaRen g = AlphaRen $ \st -> let (h, st1) = f st; (a, st2) = g st1 in (h a, st2)

instance Monad AlphaRen where
  AlphaRen g >>= k = AlphaRen $ \st -> let (a, st') = g st in runAlphaRen (k a) st'

-- | Decode one @.jstg.json@ document: lift, alpha-rename locals
-- (see Note [W297 Library Mode And Boot Archive]), then lint.
-- The plain 'decodeInputBytes' door lints before any rename can
-- run, so boot documents refuse there as binder rep drift.
decodeJstgInputBytes :: TargetProfile -> BS.ByteString -> Either String MstgModule
decodeJstgInputBytes profile bytes = do
  mm <- decodeJstgBytes profile bytes
  let renamed = alphaRenameLocalBinders mm
  case lintModule renamed of
    Left errs -> Left (unlines (map show errs))
    Right () -> Right renamed

-- | Decode one serialized input for the boot-archive door:
-- alpha-rename locals, but no @MstgLint@ gate. Pinned boot docs
-- carry producer primop shapes (mixed-lane number literals) that
-- the executable-door lint refuses by design yet the raw
-- AstDoc boot path ('JvmBootVerifyCheck') compiles and verifies
-- whole; the boot door's gates are the emission verifier here
-- and HotSpot @-Xverify:all@ downstream, never a lint pass that
-- would refuse the pinned archive. See Note [W297 Library Mode
-- And Boot Archive].
decodeBootInputBytes :: TargetProfile -> InputLang -> BS.ByteString -> Either String MstgModule
decodeBootInputBytes profile lang bytes = do
  mm <- case lang of
    LangHs -> Left "boot decode: .hs inputs lower through the source producer"
    LangLhs -> Left "boot decode: .lhs inputs lower through the source producer"
    LangMstg -> decodeMstgBytes bytes
    LangBmstg -> decodeBmstgBytes bytes
    LangMstgSexpr -> decodeMstgBytes bytes
    LangJstg -> decodeJstgBytes profile bytes
  Right (alphaRenameLocalBinders mm)

-- Note [W297 Oversized String Chunking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A top-level byte-string literal lowers to one thunk method whose
-- body stores the table byte by byte (@rodataTableOps@ in
-- @MstgToJvmClass@): past ~9,000 bytes the method code passes the
-- JVM 64KiB limit and the lowerer refuses the whole archive (the
-- pinned @bitmap#@ tables are ~16,000 bytes). The boot door there-
-- fore splits any string item over 6,000 bytes into chunk string
-- items plus a thunk that copies the chunks into one fresh byte
-- array with @copyByteArray#@ and freezes it -- the exact primop
-- shapes the bridge checks exercise -- so every emitted method
-- stays bounded while the value (and the binder identity other
-- modules reference) is unchanged.
-- See Note [W297 Oversized String Chunking].

-- | Hex-char budget per chunked string item (6,000 bytes).
bootStringChunkHex :: Int
bootStringChunkHex = 12000

-- | Split oversized top-level string items into bounded chunks
-- plus a copy-and-freeze thunk (see Note [W297 Oversized String
-- Chunking]). Odd-length hex (already malformed) is left alone
-- for the lowerer to refuse downstream.
chunkOversizedStringItems :: MstgModule -> MstgModule
chunkOversizedStringItems mm = mm {mstgItems = concatMap splitItem (mstgItems mm)}
  where
    splitItem item@(MStringItem binder hex)
      | length hex <= bootStringChunkHex || odd (length hex) = [item]
      | otherwise = chunkItems ++ [MBindGroup False [MstgBind binder (MClosure "reentrant" "current" [] [] concatExpr Nothing Nothing)]]
      where
        chunks = hexChunks hex
        chunkBinders =
          [ binder {binderIdent = (binderIdent binder) {miName = miName (binderIdent binder) ++ "$w297c" ++ show i}}
          | i <- [0 :: Int .. length chunks - 1]
          ]
        chunkItems = zipWith (\b c -> MStringItem b c) chunkBinders chunks
        totalBytes = length hex `div` 2
        mutB = chunkLocal "$w297mut" 900000
        concatExpr = seqCase (MOp (MPrimOp "newByteArray#") [litArg totalBytes, w297World] [liftedRep] Nothing) mutB
          (foldr step (MOp (MPrimOp "unsafeFreezeByteArray#") [MVarArg (binderIdent mutB), w297World] [liftedRep] Nothing)
            (zip3 [0 :: Int ..] chunkBinders chunks))
        step (i, cb, chex) body =
          seqCase (MOp (MPrimOp "copyByteArray#")
                    [MVarArg (binderIdent cb), litArg 0, MVarArg (binderIdent mutB), litArg (i * (bootStringChunkHex `div` 2)), litArg (length chex `div` 2), w297World]
                    [] Nothing)
                  (chunkLocal ("$w297st" ++ show i) (900001 + i)) body
    splitItem item = [item]
    hexChunks = go
      where
        go [] = []
        go cs = let (a, b) = splitAt bootStringChunkHex cs in a : go b
    seqCase rhs binder body = MCase rhs binder MPolyAlt [MstgAlt MDefaultAlt [] body]
    litArg :: Int -> MstgArg
    litArg n = MLitArg (NumberLit "int" (show n))
    liftedRep = MstgRep "lifted"
    chunkLocal :: String -> Int -> MstgBinder
    chunkLocal name ordI = MstgBinder (MstgIdent Nothing Nothing "v" name Nothing (Just (fromIntegral ordI))) [MstgRep "lifted"] Nothing
    w297World = MVarArg (MstgIdent (Just "ghc-prim") (Just "GHC.Prim") "v" "realWorld#" Nothing Nothing)

-- Note [W297 Parallel Boot Verify]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The emission gate is per-class except for main-class presence and
-- duplicate-name shape, so the driver door may verify round-robin
-- chunks concurrently through 'JvmEmitVerify.verifyClassesAgainst'
-- against the full program-name set (identical per-class checks,
-- identical refusal on the first failing chunk in index order)
-- after the same two set-level checks itself. The pure door below
-- keeps the single-threaded 'verifyEmittedClasses' call.
-- See Note [W297 Parallel Boot Verify] in "GhcdMain".

-- | Compile whole modules (no entry, no prune) to the boot-archive
-- class set: per-module documents through 'compileBootArchive'
-- (oversized string items chunked first, see Note [W297
-- Oversized String Chunking]), the spliced @BootVerifier@ class
-- first. Unverified: callers gate with 'verifyEmittedClasses'
-- (or chunked 'JvmEmitVerify.verifyClassesAgainst', see Note
-- [W297 Parallel Boot Verify]) before 'packBootJar'.
compileModulesToBootClasses :: [MstgModule] -> Either String (String, [(String, BS.ByteString)])
compileModulesToBootClasses mms = do
  validated <- validatePipelineInputs mms
  docs <- mapM toJstgDoc (map chunkOversizedStringItems validated)
  (classes, _stats) <- compileBootArchive docs
  (verifierName, verifierBytes) <- bootVerifierClass
  if null classes
    then Left "boot-archive: empty class set (no module classes lowered)"
    else if verifierName `elem` map fst classes
      then Left ("boot-archive: module class collides with verifier " ++ verifierName)
      else Right ()
  Right (verifierName, (verifierName, verifierBytes) : classes)

-- | Pack a verified boot class set as the executable jar:
-- @Main-Class@ verifier manifest, entries in ascending path
-- order. Pair with the emission gate before calling.
packBootJar :: (String, [(String, BS.ByteString)]) -> Either String BS.ByteString
packBootJar (verifierName, allClasses) = writeJar (Just dotName) entries
  where
    entries = [(name ++ ".class", bytes) | (name, bytes) <- sortOn fst allClasses]
    dotName = map (\c -> if c == '/' then '.' else c) verifierName

-- | Compile whole modules (no entry, no prune) to one executable
-- boot-archive jar: 'compileModulesToBootClasses', every class
-- through the emission gate, then 'packBootJar'. In-process
-- only; zero subprocesses.
compileModulesToBootJar :: [MstgModule] -> Either String BS.ByteString
compileModulesToBootJar mms = do
  pair@(verifierName, allClasses) <- compileModulesToBootClasses mms
  _ <- verifyEmittedClasses verifierName allClasses
  packBootJar pair

-- | Link, prune to the entry, then compile the pruned module once per
-- target (per-target profile, lint boundary, optional 6-pass 'MstgOpt',
-- backend emission, structural verification). Zero JSON on the path.
compileModulesToTargets :: PipelineOpts -> [MstgModule] -> Either String [TargetArtifact]
compileModulesToTargets opts = compileModulesToTargetsTiered (pipelineOptTier opts) opts

-- | 'compileModulesToTargets' at an explicit 'MstgOptTier' (see Note
-- [MstgOptTier Levels]): the tier overrides the Boolean
-- @poOptMstg@ switch for pass selection only; entry, targets and
-- the @-dmstg-lint@ boundary (@poLint@) are unchanged. Every tier
-- must produce identical runtime behaviour: divergence between
-- tiers is an optimizer defect, not a licence to differ.
compileModulesToTargetsTiered :: MstgOptTier -> PipelineOpts -> [MstgModule] -> Either String [TargetArtifact]
compileModulesToTargetsTiered tier = compileWithEmitter tier emitForTarget

-- | Select a JVM lowering without bypassing link, lint, optimization or
-- artifact verification. All other targets use the ordinary emitter.
compileModulesWithJvm :: (MstgModule -> String -> Either String BS.ByteString)
                      -> PipelineOpts -> [MstgModule] -> Either String [TargetArtifact]
compileModulesWithJvm emitJvm opts = compileWithEmitter (pipelineOptTier opts) emit opts
  where
    emit TargetJvmJar mm entry = do
      jar <- emitJvm mm entry
      verifyArtifactMagic TargetJvmJar jar
      Right jar
    emit target mm entry = emitForTarget target mm entry

-- | Executable-compile entry boundary shared by every compile door:
-- per-target backends invoke one entry closure, so library mode
-- (empty entry) refuses before any preparation, cache lookup or
-- emission; the boot-archive jar door is the no-entry compile.
-- See Note [W297 Library Mode And Boot Archive] and
-- Note [W311 Cached Empty-Entry Refusal].
checkEntryForCompile :: PipelineOpts -> Either String ()
checkEntryForCompile opts
  | null (poEntry opts) =
      Left "compile: library mode (empty --entry) needs --boot-archive (per-target backends invoke one entry binder)"
  | otherwise = Right ()

-- Note [W311 Cached Empty-Entry Refusal]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The direct tiered door refused an empty entry, but the
-- epoch-cached and DAG-cached doors called 'prepareLinkedModule'
-- without that guard: in library mode preparation returns the whole
-- module unpruned, and a cache hit under the empty-entry key was
-- served as a verified artifact without any backend ever resolving
-- an entry binder. Every executable compile door now runs
-- 'checkEntryForCompile' before preparation or cache lookup, so the
-- refusal is identical on the direct, cached, DAG-cached and pipe
-- paths ('compileBmstgStreamToTarget' already delegates to the
-- direct door). 'dumpBmstgStdout' keeps its documented library-mode
-- behaviour: it freezes the merged module stream, it does not
-- invoke an entry.
-- See Note [W311 Cached Empty-Entry Refusal].

compileWithEmitter :: MstgOptTier
                   -> (MultiTarget -> MstgModule -> String -> Either String BS.ByteString)
                   -> PipelineOpts -> [MstgModule] -> Either String [TargetArtifact]
compileWithEmitter tier emit opts mms = do
  validated <- validatePipelineInputs mms
  targets <- validateTargetRequest (poTargets opts)
  checkEntryForCompile opts
  pruned <- prepareLinkedModule opts validated
  mapM (compileOne pruned) targets
  where
    compileOne base target = do
      optimized <- compileOneTarget tier opts base target
      bytes <- emit target optimized (poEntry opts)
      Right (TargetArtifact target bytes optimized)

-- | One target's lint \/ cleanup \/ tier-optimize boundary, shared by
-- the direct and epoch-cached compiles so tier semantics cannot
-- drift between paths. @OptNone@ preserves the legacy no-opt shape
-- exactly (cleaned module, no pass); higher tiers run
-- 'runMstgOptTier', whose post-pass lint is unconditional.
compileOneTarget :: MstgOptTier -> PipelineOpts -> MstgModule -> MultiTarget -> Either String MstgModule
compileOneTarget tier opts base target = do
  let prof = targetProfile target
      scoped = base {mstgTarget = tpName prof}
  linted <-
    if poLint opts
      then case lintModule scoped of
        Left errs -> Left (targetName target ++ ": lint: " ++ unlines (take 3 (map fmtLint errs)))
        Right () -> Right scoped
      else Right scoped
  -- Lint-guarded cleanup (dead local lets + exact forwarding
  -- wrappers) runs even with poOptMstg off; under poLint its result
  -- is re-linted fail-closed before any pass or emission.
  cleaned <-
    if poLint opts
      then case lintModule (cleanupOptModule linted) of
        Left errs -> Left (targetName target ++ ": lint: " ++ unlines (take 3 (map fmtLint errs)))
        Right () -> Right (cleanupOptModule linted)
      else Right (cleanupOptModule linted)
  case tier of
    OptNone -> Right cleaned
    _ -> case runMstgOptTier tier prof cleaned of
      Left err -> Left (targetName target ++ ": opt: " ++ err)
      Right mm2 -> Right mm2

-- ---------------------------------------------------------------------------
-- Epoch-cached multi-target compile + composable @.bmstg@ pipe entry
-- ---------------------------------------------------------------------------

-- | In-memory epoch cache: verified artifact bytes keyed by
-- 'epochCacheKey'. The on-disk @.pkg-cas@ store ('PkgCasWriter')
-- uses the same key derivation for module units.
newtype EpochCache = EpochCache {unEpochCache :: Map.Map String BS.ByteString}
  deriving (Eq, Show)

-- | The empty epoch cache.
emptyEpochCache :: EpochCache
emptyEpochCache = EpochCache Map.empty

-- | INV-COMP-008 + target epoch key for one (fingerprint, target,
-- merged module, entry, opt\/lint shape): a stale epoch, another
-- target, or a different entry\/shape derives a different key.
epochCacheKey :: CasFingerprint -> MultiTarget -> PipelineOpts -> MstgModule -> String
epochCacheKey fp target opts mm =
  casKeyHex (casTargetKey fp (targetName target) unitId (freezeBinary mm) [])
  where
    unitId = mstgUnit mm ++ "/" ++ mstgName mm ++ "@" ++ poEntry opts
      ++ if poOptMstg opts then "/opt" else "/noopt"
      ++ if poLint opts then "/lint" else "/nolint"

-- ---------------------------------------------------------------------------
-- Four-target .pkg-cas bundle (INV-COMP-008, on-disk)
-- ---------------------------------------------------------------------------

-- | The four bundle targets and their @.pkg-cas@ bundle spellings:
-- @jvm@, @llvm@, @clr@ and @wasmgc@. Native/object-format targets
-- (Mach-O\/ELF\/PE) are not bundle members and are refused by the
-- bundle store\/load wrappers below.
fourCasTargets :: [(MultiTarget, String)]
fourCasTargets =
  [ (TargetJvmJar, "jvm")
  , (TargetLlvmBc, "llvm")
  , (TargetCilDll, "clr")
  , (TargetWasmGc, "wasmgc")
  ]

-- | The bundle-key inputs derived from the pipeline opts and the
-- input modules: the entry-shaped unit id, the concatenated frozen
-- module bytes, and one SHA-256 dependency key per input module.
-- Touching any input module changes both the source and its
-- dependency key, so the whole bundle invalidates.
bundleInputs :: PipelineOpts -> [MstgModule] -> (String, BS.ByteString, [BS.ByteString])
bundleInputs opts mms =
  ( unitId
  , BS.concat (map freezeBinary mms)
  , map (sha256 . freezeBinary) mms
  )
  where
    unitId = mstgUnitOf ++ "/" ++ poEntry opts
    mstgUnitOf = case mms of
      (first : _) -> mstgUnit first ++ "/" ++ mstgName first
      [] -> "no-modules"

-- | INV-COMP-008 bundle epoch key (hex) over fingerprint, CAS
-- schema, entry unit, every input module's exact bytes, their
-- dependency keys, and the canonical four-target set. A stale
-- epoch, an edited module, or a different entry derives a
-- different key: the bundle misses instead of serving stale bytes.
epochBundleKey :: CasFingerprint -> PipelineOpts -> [MstgModule] -> Either String String
epochBundleKey fp opts mms = case mms of
  [] -> Left "bundle: no input modules"
  _ -> case casBundleKey fp unitId source depKeys [(t, BS.empty) | t <- casFourTargets] of
    Left err -> Left err
    Right key -> Right (casKeyHex key)
  where
    (unitId, source, depKeys) = bundleInputs opts mms

-- | Refuse any bundle target set that is not exactly the four
-- bundle targets, each once: a duplicated leg names the duplicate,
-- otherwise every missing leg is named. Total on the request list.
-- See Note [W293 Exact Four-Target Bundle].
checkExactFourTargets :: [MultiTarget] -> Either String ()
checkExactFourTargets targets = case firstDuplicate (sort targets) of
  Just dup -> Left ("bundle: duplicate bundle target: " ++ targetName dup)
  Nothing -> case missing of
    [] -> Right ()
    names -> Left ("bundle: missing bundle target(s): " ++ intercalate "|" names)
  where
    missing = [targetName t | (t, _) <- fourCasTargets, t `notElem` targets]
    firstDuplicate (a : b : rest)
      | a == b = Just a
      | otherwise = firstDuplicate (b : rest)
    firstDuplicate _ = Nothing
--
-- Note [W293 Exact Four-Target Bundle]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'storeFourBundle' documented an exact-four contract but only
-- checked membership, so a partial or duplicated artifact set was
-- stored (and later loaded) as if it were the full bundle. Both
-- wrappers now run 'checkExactFourTargets' before any byte is
-- written or returned, and 'loadFourBundle' additionally reorders
-- hits into canonical bundle order instead of store order.

-- | Store the four artifacts of a multi-target compile as one
-- epoch-bound bundle. The artifact set must be exactly the four
-- bundle targets; any other target (or a missing\/duplicate one)
-- is refused before any file is written.
storeFourBundle
  :: FilePath -> CasFingerprint -> PipelineOpts -> [MstgModule] -> [TargetArtifact]
  -> IO (Either String String)
storeFourBundle dir fp opts mms arts = case mms of
  [] -> pure (Left "bundle: no input modules")
  _ -> case bundleArtsOf arts of
    Left err -> pure (Left err)
    Right named -> case checkExactFourTargets (map taTarget arts) of
      Left err -> pure (Left err)
      Right () -> storeCasBundle dir fp unitId source depKeys named
  where
    (unitId, source, depKeys) = bundleInputs opts mms
    bundleArtsOf [] = Right []
    bundleArtsOf (a : rest) = case lookup (taTarget a) fourCasTargets of
      Nothing ->
        pure_err ("bundle: target not in jvm|llvm|clr|wasmgc: " ++ targetName (taTarget a))
      Just name -> case bundleArtsOf rest of
        Left err -> Left err
        Right named -> Right ((name, taBytes a) : named)
    pure_err = Left

-- | Load a four-target bundle under the current fingerprint and
-- re-verify every artifact's magic for its target, so a bundle
-- whose bytes were swapped across targets fails closed even when
-- the meta digests were recomputed. Returns artifacts in
-- canonical @jvm@, @llvm@, @clr@, @wasmgc@ order.
loadFourBundle
  :: FilePath -> CasFingerprint -> PipelineOpts -> [MstgModule]
  -> IO (Either String [(MultiTarget, BS.ByteString)])
loadFourBundle dir fp opts mms = case mms of
  [] -> pure (Left "bundle: no input modules")
  _ -> do
    loaded <- loadCasBundle dir fp unitId source depKeys
    pure (case loaded of
      Left err -> Left err
      Right named -> case withTargets named of
        Left err -> Left err
        Right pairs -> case checkExactFourTargets (map fst pairs) of
          Left err -> Left err
          Right () -> case mapM (\(t, b) -> verifyArtifactMagic t b >> Right (t, b)) pairs of
            Left err -> Left err
            Right checked -> Right (canonicalOrder checked))
  where
    (unitId, source, depKeys) = bundleInputs opts mms
    canonicalOrder pairs =
      [pair | (t, _) <- fourCasTargets, pair@(t', _) <- pairs, t' == t]
    withTargets [] = Right []
    withTargets ((name, bytes) : rest) = case lookup name (map (\(t, n) -> (n, t)) fourCasTargets) of
      Nothing -> Left ("bundle: unknown bundle target " ++ name)
      Just t -> case withTargets rest of
        Left err -> Left err
        Right pairs -> Right ((t, bytes) : pairs)

-- Note [W293 Total Artifact Magic Dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The wildcard arm below used to route every remaining target
-- through the ELF check, so @TargetX86_64Pe@ both refused genuine
-- @MZ@ bytes and accepted misrouted ELF bytes filed under the PE
-- leg. Every one of the eight legs now names its own container
-- magic explicitly (total on 'MultiTarget', INV-QUAL-004): PE legs
-- (@cil-dll@, @x86_64-pe@) require @MZ@, ELF legs require
-- @\x7fELF@, and a swapped object fails closed on every leg.
--
-- | Fail closed unless @bytes@ carry the magic of @target@'s family:
-- a cache hit serving another target's bytes is refused, never
-- returned as this target's artifact.
-- See Note [W293 Total Artifact Magic Dispatch].
verifyArtifactMagic :: MultiTarget -> BS.ByteString -> Either String ()
verifyArtifactMagic target bytes = case target of
  TargetJvmJar -> need [0x50, 0x4B, 0x03, 0x04] "PK"
  TargetCilDll -> need [0x4D, 0x5A] "MZ"
  TargetWasmGc -> need [0x00, 0x61, 0x73, 0x6D] "wasm"
  TargetLlvmBc -> need [0x42, 0x43, 0xC0, 0xDE] "BC"
  TargetX86_64Pe -> need [0x4D, 0x5A] "MZ"
  TargetArm64Elf -> need [0x7F, 0x45, 0x4C, 0x46] "ELF"
  TargetX86_64Elf -> need [0x7F, 0x45, 0x4C, 0x46] "ELF"
  TargetArm64Macho ->
    if BS.unpack (BS.take 4 bytes) `elem` [[0xCF, 0xFA, 0xED, 0xFE], [0xFE, 0xED, 0xFA, 0xCF]]
      then Right ()
      else Left (targetName target ++ ": cached artifact lacks Mach-O magic")
  where
    need magic label
      | BS.unpack (BS.take (length magic) bytes) == magic = Right ()
      | otherwise =
          Left (targetName target ++ ": cached artifact lacks " ++ label ++ " magic (target mismatch)")

-- | 'compileModulesToTargets' with epoch caching: each target's
-- verified artifact is stored under its 'epochCacheKey'; a hit is
-- served only after 'verifyArtifactMagic' for the requested
-- target, a miss emits via the direct path. Stale epoch or
-- cross-target requests miss by construction (new key) and
-- recompile; corrupt cached bytes under a correct key fail closed.
compileModulesToTargetsCached
  :: CasFingerprint -> EpochCache -> PipelineOpts -> [MstgModule]
  -> Either String ([TargetArtifact], EpochCache)
compileModulesToTargetsCached fp cache0 opts mms = do
  validated <- validatePipelineInputs mms
  targets <- validateTargetRequest (poTargets opts)
  checkEntryForCompile opts
  pruned <- prepareLinkedModule opts validated
  go pruned cache0 targets []
  where
    go _pruned cache [] acc = Right (reverse acc, cache)
    go pruned cache (target : rest) acc = do
      optimized <- compileOneTarget (pipelineOptTier opts) opts pruned target
      let key = epochCacheKey fp target opts optimized
      case Map.lookup key (unEpochCache cache) of
        Just hit -> do
          verifyArtifactMagic target hit
          go pruned cache rest (TargetArtifact target hit optimized : acc)
        Nothing -> do
          bytes <- emitForTarget target optimized (poEntry opts)
          let cache' = EpochCache (Map.insert key bytes (unEpochCache cache))
          go pruned cache' rest (TargetArtifact target bytes optimized : acc)

-- | Per-module DAG facts of one dag-cached compile (keys under the
-- first requested target's epoch binding).
data DagModuleReport = DagModuleReport
  { dmrUnitId :: String
  , dmrKeyHex :: String
  , dmrDepth :: Int
  } deriving (Eq, Show)

-- | Report of 'compileModulesToTargetsDagCached': per-module DAG
-- keys\/depths plus, per target, the artifact cache key and whether
-- it was a hit in the incoming cache.
data DagCompileReport = DagCompileReport
  { dcrModules :: [DagModuleReport]
  , dcrTargetKeys :: [(String, String, Bool)]
  } deriving (Eq, Show)

-- | 'compileModulesToTargets' with multi-module DAG epoch caching:
-- the per-target artifact key derives from the entry module's
-- effective DAG key ('casDagPlanModules', so the whole transitive
-- dependency closure of the entry is bound) instead of the merged
-- module's bytes alone. Editing a leaf therefore misses every
-- dependent and the entry artifact on all targets, while an edit
-- confined to a module outside the entry closure (or no edit at
-- all) keeps the entry key and hits. Misses emit through the direct
-- path (byte-identical artifacts); hits are magic-verified. The
-- artifact module field is the linked\/pruned module. Zero targets,
-- or an entry binder owned by zero or several input modules, fail
-- closed.
compileModulesToTargetsDagCached
  :: CasFingerprint -> EpochCache -> PipelineOpts -> [MstgModule]
  -> Either String ([TargetArtifact], EpochCache, DagCompileReport)
compileModulesToTargetsDagCached fp cache0 opts mms =
  compileDagCachedWith (\t -> map (\p -> (cdmpModule p, cdmpPlan p)) <$> casDagPlanModules fp (targetName t) mms) fp cache0 opts mms

-- | 'compileModulesToTargetsDagCached' under ModIface-selective DAG
-- keys ('dagIfacePlanModules', see Note [ModIface-Selective DAG
-- Keys] in 'PkgCasWriter'): the entry artifact key on every target
-- binds the entry module's iface-selective effective key, so an
-- upstream body-only edit keeps the entry key (cache hit on every
-- requested target) while an upstream interface bump
-- deterministically derives a new entry key (miss on every target,
-- recompile through the direct path). Unchanged modules outside the
-- bumped closure keep their per-module plan keys; callers needing
-- the on-disk @.pkg-cas@ entries derive them from the same plans
-- ('planCasDagIfaceTargets' + 'storeCasModuleTarget').
compileModulesToTargetsIfaceDagCached
  :: (MstgModule -> BS.ByteString) -> CasFingerprint -> EpochCache -> PipelineOpts -> [MstgModule]
  -> Either String ([TargetArtifact], EpochCache, DagCompileReport)
compileModulesToTargetsIfaceDagCached ifaceOf fp cache0 opts mms =
  compileDagCachedWith (\t -> map (\p -> (dimpModule p, dimpPlan p)) <$> dagIfacePlanModules ifaceOf fp (targetName t) mms) fp cache0 opts mms

compileDagCachedWith :: (MultiTarget -> Either String [(MstgModule, CasDagPlan)]) -> CasFingerprint -> EpochCache -> PipelineOpts -> [MstgModule] -> Either String ([TargetArtifact], EpochCache, DagCompileReport)
compileDagCachedWith plannedByTarget fp cache0 opts mms
  | null (poTargets opts) = Left "dag-cache: no targets requested"
  | otherwise = do
      validated <- validatePipelineInputs mms
      targets <- validateTargetRequest (poTargets opts)
      checkEntryForCompile opts
      pruned <- prepareLinkedModule opts validated
      let firstTarget = case targets of
            (t : _) -> t
            [] -> TargetJvmJar
      firstPlans <- plannedByTarget firstTarget
      let moduleReports =
            [ DagModuleReport (cdpUnitId (snd p)) (cdpKeyHex (snd p)) (cdpDepth (snd p))
            | p <- firstPlans
            ]
          entryPlans plans =
            [ p
            | p <- plans
            , any isEntryBind (bindsOfModule (fst p))
            ]
          bindsOfModule mm = concatMap bindsOf (mstgItems mm)
            where
              bindsOf (MBindGroup _ binds) = binds
              bindsOf (MStringItem _ _) = []
          isEntryBind (MstgBind binder _) = miName (binderIdent binder) == poEntry opts
          shapeSuffix =
            (if poOptMstg opts then "/opt" else "/noopt")
              ++ (if poLint opts then "/lint" else "/nolint")
          cacheKeyFor t rootPlan =
            casKeyHex
              (casTargetKey fp (targetName t)
                (cdpUnitId rootPlan ++ "@" ++ poEntry opts ++ shapeSuffix)
                (cdpKey rootPlan) [])
          go [] cache acc reports = Right (reverse acc, cache, DagCompileReport moduleReports (reverse reports))
          go (t : rest) cache acc reports = do
            plans <- plannedByTarget t
            root <- case entryPlans plans of
              [only] -> Right only
              [] -> Left ("dag-cache: no input module owns entry " ++ poEntry opts)
              _ -> Left ("dag-cache: several input modules own entry " ++ poEntry opts)
            let key = cacheKeyFor t (snd root)
            case Map.lookup key (unEpochCache cache) of
              Just hit -> do
                verifyArtifactMagic t hit
                go rest cache (TargetArtifact t hit pruned : acc)
                  ((targetName t, key, True) : reports)
              Nothing -> do
                arts <- compileModulesToTargets opts {poTargets = [t]} mms
                case arts of
                  [TargetArtifact _ bytes _] -> do
                    verifyArtifactMagic t bytes
                    let cache' = EpochCache (Map.insert key bytes (unEpochCache cache))
                    go rest cache' (TargetArtifact t bytes pruned : acc)
                      ((targetName t, key, False) : reports)
                  _ -> Left (targetName t ++ ": dag-cache produced no artifact")
      go targets cache0 [] []

-- | One input module paired with its caller-supplied ModIface hash
-- bytes and its ModIface-selective 'CasDagPlan' (see
-- Note [ModIface-Selective DAG Keys] in 'PkgCasWriter').
data DagIfaceModulePlan = DagIfaceModulePlan
  { dimpModule :: MstgModule
  , dimpIface :: BS.ByteString
  , dimpPlan :: CasDagPlan
  } deriving (Eq, Show)

-- | Plan a batch under ModIface-selective DAG keys: sources are the
-- canonical module freezes, dependencies are the in-batch
-- 'moduleDepKeys' of each module, and interface bytes come from the
-- caller (the driver supplies the real GHC @ModIface@ hash). A
-- body-only upstream edit therefore keeps downstream keys (their
-- @.pkg-cas@ entries hit), while an upstream signature edit misses
-- every transitive dependent deterministically; an empty interface
-- hash, duplicate module, or unknown dependency fails closed.
dagIfacePlanModules :: (MstgModule -> BS.ByteString) -> CasFingerprint -> String -> [MstgModule] -> Either String [DagIfaceModulePlan]
dagIfacePlanModules ifaceOf fp target mms = do
  plans <- planCasDagIface fp target [specOf mm | mm <- mms]
  let byUnit = Map.fromList [(cdpUnitId p, p) | p <- plans]
  mapM
    ( \mm -> case Map.lookup (casDagUnitId mm) byUnit of
        Just p -> Right (DagIfaceModulePlan mm (ifaceOf mm) p)
        Nothing -> Left ("cas-iface-dag: no plan for module " ++ casDagUnitId mm))
    mms
  where
    inBatch = Set.fromList (map moduleKey mms)
    specOf mm = CasIfaceDagSpec
      { cidsUnitId = casDagUnitId mm
      , cidsSource = freezeBinary mm
      , cidsIface = ifaceOf mm
      , cidsDeps =
          [ u ++ "/" ++ n
          | (u, n) <- Set.toList (moduleDepKeys mm)
          , (u, n) `Set.member` inBatch
          ]
      }

-- | Canonical @.bmstg@ freeze of the merged\/pruned module for a
-- @ghc --dump-mstg-stdout@ pipe stage: merge+normalize+unbox+prune,
-- lint the pruned module when the lint boundary is on (so the dump
-- never emits a stream the re-entry lint would refuse), then
-- 'freezeBinary'. Fail closed on any link\/prune\/lint refusal.
dumpBmstgStdout :: PipelineOpts -> [MstgModule] -> Either String BS.ByteString
dumpBmstgStdout opts mms = do
  validated <- validatePipelineInputs mms
  pruned <- prepareLinkedModule opts validated
  linted <-
    if poLint opts
      then case lintModule (cleanupOptModule pruned) of
        Left errs -> Left ("bmstg-dump: lint: " ++ unlines (take 3 (map fmtLint errs)))
        Right () -> Right (cleanupOptModule pruned)
      else Right (cleanupOptModule pruned)
  Right (freezeBinary linted)

-- | Checked @.bmstg@ decode for pipe re-entry: thaw (bad
-- magic\/version, truncation and trailing bytes fail closed in
-- 'thawBinary'), demand the canonical re-freeze equals the input, and
-- pass the deterministic lint boundary unconditionally (even under
-- @poLint=False@: a stream entering a stage is untrusted input).
decodeBmstgCheckedLint :: BS.ByteString -> Either String MstgModule
decodeBmstgCheckedLint bytes
  | BS.null bytes = Left "bmstg: empty stream"
  | otherwise = do
      mm <- thawBinary bytes
      if freezeBinary mm == bytes
        then case lintModule mm of
          Left errs -> Left ("bmstg: lint: " ++ unlines (take 3 (map fmtLint errs)))
          Right () -> Right mm
        else Left "bmstg: re-frozen bytes differ from input (not canonical)"

-- | Pipe-stage entry (@ghc --from-mstg@): each stdin @.bmstg@ stream
-- is decoded by 'decodeBmstgCheckedLint' before any backend runs.
-- Decoded modules then compile exactly as the direct path.
compileBmstgToTargets :: PipelineOpts -> [BS.ByteString] -> Either String [TargetArtifact]
compileBmstgToTargets opts streams = do
  mms <- mapM decodeBmstgCheckedLint streams
  compileModulesToTargets opts mms

-- | Single-stream pipe stage (@ghc --dump-bmstg - \| ghc --from-mstg -
-- --to-target=jvm@): decode one @.bmstg@ stream (canonical + lint via
-- 'decodeBmstgCheckedLint'), compile it for exactly @target@ through
-- the direct path, and verify the artifact magic. The bytes are
-- identical to the direct compile for that target, because this is the
-- direct path over the thawed module, not a second emitter.
compileBmstgStreamToTarget
  :: PipelineOpts -> MultiTarget -> BS.ByteString -> Either String BS.ByteString
compileBmstgStreamToTarget opts target stream = do
  mm <- decodeBmstgCheckedLint stream
  arts <- compileModulesToTargets opts {poTargets = [target]} [mm]
  case arts of
    [TargetArtifact _ bytes _] -> do
      verifyArtifactMagic target bytes
      Right bytes
    _ -> Left (targetName target ++ ": pipe stage produced no artifact")

fmtLint :: LintError -> String
fmtLint err = "[" ++ lintScope err ++ "] " ++ lintMessage err

-- | Backend emission plus pure-Haskell structural verification. Every
-- branch fails closed with a target-prefixed reason; no subprocess runs.
emitForTarget :: MultiTarget -> MstgModule -> String -> Either String BS.ByteString
emitForTarget target mm entry = atTarget target $ case target of
  TargetJvmJar -> do
    prog <- mstgToJvmProgram mm entry []
    jar <- jvmAssembleJar prog
    if take 4 (BS.unpack jar) == [0x50, 0x4B, 0x03, 0x04]
      then Right jar
      else Left "jvm: emitted JAR lacks PK magic"
  TargetCilDll -> mstgToDll mm
  TargetArm64Macho -> do
    cn <- compileMstgModuleWithEntry DarwinArm64 entry (lowerNativeUnboxedTuples mm)
    reach <- linkReachable DarwinArm64 (cnStore cn) (cnEntry cn)
    img <- emitMachOWithGot reach (cnEntry cn) "stg-multitarget" (cnColdBytes cn) (cnGotSyms cn)
    _ <- verifyMachOWithGot img
    Right img
  TargetArm64Elf -> do
    cn <- compileMstgModuleWithEntry LinuxArm64 entry (lowerNativeUnboxedTuples mm)
    reach <- linkReachable LinuxArm64 (cnStore cn) (cnEntry cn)
    img <- emitElfWithGot ElfPie ElfAarch64 reach "main" (cnColdBytes cn) (cnGotSyms cn)
    _ <- verifyElfWithGot ElfPie ElfAarch64 img
    Right img
  TargetX86_64Elf -> do
    cn <- compileX86ModuleWithEntry LinuxX86_64 entry (lowerNativeUnboxedTuples mm)
    img <- emitX86Elf cn
    _ <- verifyElfWithGot ElfPie ElfX86_64 img
    Right img
  TargetX86_64Pe -> do
    cn <- compileX86ModuleWithEntry LinuxX86_64 entry (lowerNativeUnboxedTuples mm)
    img <- emitX86Pe cn
    _ <- verifyPeWithGot PeAmd64 PeExe img
    Right img
  TargetWasmGc -> do
    ident <- resolveEntryClosure entry mm
    wmod <- compileModule wasmGcProfile (materializeWasmTopRefs mm) ident
    let img = writeWasm wmod
    _ <- verifyWasmGcBytes img
    if take 4 (BS.unpack img) == [0x00, 0x61, 0x73, 0x6D]
      then Right img
      else Left "wasm-gc: emitted module lacks wasm magic"
  TargetLlvmBc -> do
    -- Genuine LLVM bitcode: bridge to a JSTG document, lower with the
    -- entry as the C entry point ('lowerDocWith' runs the zero-cast /
    -- prototype audit internally and fails closed), then serialize
    -- wrapperless bitcode. External @llvm-as@ / @opt -passes=verify@
    -- re-verification happens in the triad suite (INV-QUAL-002); no
    -- subprocess is spawned here (INV-COMP-006).
    doc <- toJstgDoc (normalizeHeapReps mm)
    lmod <- lowerDocWith (Just entry) doc
    let img = encodeModule lmod
    if take 4 (BS.unpack img) == [0x42, 0x43, 0xC0, 0xDE]
      then Right img
      else Left "llvm-bc: emitted bitcode lacks BC magic"
  where
    atTarget t action = case action of
      Left err -> Left (targetName t ++ ": " ++ err)
      Right x -> Right x

-- | Resolve the WasmGC entry closure identity: the named top-level
-- closure, failing closed when the entry names no top-level closure
-- ('MstgToWasmGc.compileModule' keys its top map by identity, so a
-- name-only guess would silently lower the wrong binder).
resolveEntryClosure :: String -> MstgModule -> Either String MstgIdent
resolveEntryClosure entry mm =
  case [binderIdent b | MBindGroup _ binds <- mstgItems mm, MstgBind b (MClosure {}) <- binds, miName (binderIdent b) == entry] of
    (ident : _) -> Right ident
    [] -> Left ("wasm-gc: entry is not a top-level closure: " ++ entry)

-- | Map heap-representation spellings to the @lifted@ dialect the LLVM
-- lowerer ('MstgToLlvmBitcode') speaks: @ref:*@ and @fun@ become
-- @lifted@ (mirrors 'MstgOmniTarget.normalizeHeapReps', kept local so
-- this pipeline's build closure stays exactly its backend set). Only
-- representation spellings change; binding structure, sharing and
-- evaluation order are untouched.
normalizeHeapReps :: MstgModule -> MstgModule
normalizeHeapReps mm =
  mm {mstgItems = map normItem (mstgItems mm), mstgDataCons = map normCon (mstgDataCons mm)}
  where
    normRep (MstgRep spelling)
      | spelling == "fun" = MstgRep "lifted"
      | take 4 spelling == "ref:" = MstgRep "lifted"
      | otherwise = MstgRep spelling
    normBinder binder = binder {binderReps = map normRep (binderReps binder)}
    normItem (MBindGroup rec binds) = MBindGroup rec (map normBind binds)
    normItem (MStringItem binder str) = MStringItem (normBinder binder) str
    normBind (MstgBind binder rhs) = MstgBind (normBinder binder) (normRhs rhs)
    normRhs (MClosure u c free args body tr dd) =
      MClosure u c free (map normBinder args) (normExpr body) (fmap (map normRep) tr) dd
    normRhs (MConRhs c con args ticks) = MConRhs c con (map normArg args) ticks
    normRhs (MThunk body) = MThunk (normExpr body)
    normRhs (MSingleEntry body) = MSingleEntry (normExpr body)
    normRhs (MSelector n con arg) = MSelector n con (normArg arg)
    normArg (MLitArg lit) = MLitArg (normLit lit)
    normArg arg = arg
    normLit (RubbishLit reps) = RubbishLit (map normRep reps)
    normLit lit = lit
    normExpr (MCase scrut binder ty alts) =
      MCase (normExpr scrut) (normBinder binder) (normAltTy ty) (map normAlt alts)
    normExpr (MLet rec binds body) = MLet rec (map normBind binds) (normExpr body)
    normExpr (MLetNoEscape rec binds body) = MLetNoEscape rec (map normBind binds) (normExpr body)
    normExpr (MTick t body) = MTick t (normExpr body)
    normExpr (MOp op args reps res) = MOp op (map normArg args) (map normRep reps) res
    normExpr (MDirectCall fun args reps) = MDirectCall fun (map normArg args) (map normRep reps)
    normExpr (MPureRecCall fun args n reps) = MPureRecCall fun (map normArg args) n (map normRep reps)
    normExpr (MSpeculativeEval n a b) = MSpeculativeEval n (normExpr a) (normExpr b)
    normExpr (MTmcLoop binder arg body x y z) =
      MTmcLoop (normBinder binder) (normArg arg) (normExpr body) x y z
    normExpr (MSimdCountedLoop n binder arg body) =
      MSimdCountedLoop n (normBinder binder) (normArg arg) (normExpr body)
    normExpr (MChargeBytes n body) = MChargeBytes n (normExpr body)
    normExpr other = other
    normAltTy (MPrimAlt rep) = MPrimAlt (normRep rep)
    normAltTy ty = ty
    normAlt (MstgAlt con binders body) = MstgAlt con (map normBinder binders) (normExpr body)
    normCon (MstgDataCon con ty tag arity layout) = MstgDataCon con ty tag arity (normLayout layout)
    normLayout (FieldReps reps) = FieldReps (map normRep reps)
    normLayout layout = layout

-- | Normalize pinned-GHC STG shapes for the register-lane native codegens
-- ('MstgToArm64Atoms' and 'MstgToX86_64Atoms'):
--
-- 1. Top-level static constructors ('MConRhs') and bare thunks ('MThunk',
--    'MSingleEntry') become 0-argument 'MClosure' entries.
-- 2. Uses of 0-argument top-level CAFs\/static constructors in expression
--    ('MVar') or argument ('MVarArg') position lower to explicit 0-arg
--    calls ('MApp top []'), spilled to a fresh strict local slot when in
--    argument position.
-- 3. Unboxed-tuple returns ('MCon' on an 'UnboxedLayout' constructor or
--    wired-in @(#...#)@) and single-arm 'MMultiAlt' data alternatives
--    become 'MUnboxedReturn' and 'MDefaultAlt'.
lowerNativeUnboxedTuples :: MstgModule -> MstgModule
lowerNativeUnboxedTuples mm = mm {mstgItems = map goTopItem (mstgItems mm)}
  where
    unboxedCons =
      Set.fromList
        [ con
        | MstgDataCon con _ _ _ (UnboxedLayout _) <- mstgDataCons mm
        ]
    isUnboxedCon con =
      con `Set.member` unboxedCons
        || take 2 (miName con) == "(#"
        || miName con == "MkSolo#"
    topZeroArgs =
      Set.fromList
        [ binderIdent b
        | MBindGroup _ binds <- mstgItems mm
        , MstgBind b rhs <- binds
        , isZeroArgTop rhs
        ]
    isZeroArgTop = \case
      MClosure _ _ _ [] _ _ _ -> True
      MConRhs {} -> True
      MThunk {} -> True
      MSingleEntry {} -> True
      _ -> False
    goTopItem (MBindGroup rec binds) = MBindGroup rec [MstgBind b (goTopRhs r) | MstgBind b r <- binds]
    goTopItem item = item
    goTopRhs = \case
      MClosure u c free args body ty dd ->
        MClosure u c free args (snd (goExpr 900000 body)) ty dd
      MConRhs _ con args _ ->
        MClosure "single-entry" "dont-care" [] [] (snd (goExpr 900000 (MCon con args))) (Just [MstgRep "lifted"]) Nothing
      MThunk body ->
        MClosure "single-entry" "dont-care" [] [] (snd (goExpr 900000 body)) (Just [MstgRep "lifted"]) Nothing
      MSingleEntry body ->
        MClosure "single-entry" "dont-care" [] [] (snd (goExpr 900000 body)) (Just [MstgRep "lifted"]) Nothing
      MSelector idx con scrut ->
        MClosure "single-entry" "dont-care" [] [] (snd (goExpr 900000 (MAllocSelector idx con scrut))) (Just [MstgRep "word"]) Nothing
    mkTmp :: Int -> MstgBinder
    mkTmp k =
      MstgBinder
        (MstgIdent Nothing Nothing "v" "$topcaf" Nothing (Just (fromIntegral k)))
        [MstgRep "word"]
        Nothing
    liftArgs :: Int -> [MstgArg] -> (Int, [MstgBind], [MstgArg])
    liftArgs k [] = (k, [], [])
    liftArgs k (arg : rest) = case arg of
      MVarArg i
        | i `Set.member` topZeroArgs ->
            let tmpB = mkTmp k
                bind = MstgBind tmpB (MClosure "single-entry" "dont-care" [] [] (MApp i []) (Just [MstgRep "word"]) Nothing)
                (k2, bs, as) = liftArgs (k + 1) rest
             in (k2, bind : bs, MVarArg (binderIdent tmpB) : as)
      _ ->
        let (k2, bs, as) = liftArgs k rest
         in (k2, bs, arg : as)
    wrapBinds :: [MstgBind] -> MstgExpr -> MstgExpr
    wrapBinds [] e = e
    wrapBinds bs e = MLet False bs e
    goLocalBind :: Int -> MstgBind -> (Int, MstgBind)
    goLocalBind k (MstgBind b rhs) = case rhs of
      MClosure u c free args body ty dd ->
        let (k1, body') = goExpr k body
         in (k1, MstgBind b (MClosure u c free args body' ty dd))
      MThunk body ->
        let (k1, body') = goExpr k body
         in (k1, MstgBind b (MThunk body'))
      MSingleEntry body ->
        let (k1, body') = goExpr k body
         in (k1, MstgBind b (MSingleEntry body'))
      MConRhs bar con args ty ->
        let (k1, bs, args') = liftArgs k args
         in case bs of
              [] -> (k1, MstgBind b (MConRhs bar con args' ty))
              _ -> (k1, MstgBind b (MClosure "single-entry" "dont-care" [] [] (wrapBinds bs (MCon con args')) (Just [MstgRep "lifted"]) Nothing))
      MSelector idx con scrut ->
        let (k1, bs, sList) = liftArgs k [scrut]
            scrut' = case sList of (a : _) -> a; [] -> scrut
         in case bs of
              [] -> (k1, MstgBind b (MSelector idx con scrut'))
              _ -> (k1, MstgBind b (MClosure "single-entry" "dont-care" [] [] (wrapBinds bs (MAllocSelector idx con scrut')) (Just [MstgRep "word"]) Nothing))
    goLocalBinds :: Int -> [MstgBind] -> (Int, [MstgBind])
    goLocalBinds k [] = (k, [])
    goLocalBinds k (b : bs) =
      let (k1, b') = goLocalBind k b
          (k2, bs') = goLocalBinds k1 bs
       in (k2, b' : bs')
    goAlts :: Int -> [MstgAlt] -> (Int, [MstgAlt])
    goAlts k [] = (k, [])
    goAlts k (MstgAlt con bs body : rest) =
      let (k1, body') = goExpr k body
          (k2, rest') = goAlts k1 rest
       in (k2, MstgAlt con bs body' : rest')
    goExpr :: Int -> MstgExpr -> (Int, MstgExpr)
    goExpr k = \case
      MVar i
        | i `Set.member` topZeroArgs -> (k, MApp i [])
      MCon con args ->
        let (k1, bs, args') = liftArgs k args
            core = if isUnboxedCon con then MUnboxedReturn con args' else MCon con args'
         in (k1, wrapBinds bs core)
      MAllocCon bar con args ->
        let (k1, bs, args') = liftArgs k args
            core = if isUnboxedCon con then MUnboxedReturn con args' else MAllocCon bar con args'
         in (k1, wrapBinds bs core)
      MRegionVirtualCon con args ->
        let (k1, bs, args') = liftArgs k args
            core = if isUnboxedCon con then MUnboxedReturn con args' else MRegionVirtualCon con args'
         in (k1, wrapBinds bs core)
      MUnboxedReturn con args ->
        let (k1, bs, args') = liftArgs k args
         in (k1, wrapBinds bs (MUnboxedReturn con args'))
      MApp fun args ->
        let (k1, bs, args') = liftArgs k args
         in (k1, wrapBinds bs (MApp fun args'))
      MDirectCall fun args reps ->
        let (k1, bs, args') = liftArgs k args
         in (k1, wrapBinds bs (MDirectCall fun args' reps))
      MPureRecCall fun args d reps ->
        let (k1, bs, args') = liftArgs k args
         in (k1, wrapBinds bs (MPureRecCall fun args' d reps))
      MOp op args reps tc ->
        let (k1, bs, args') = liftArgs k args
         in (k1, wrapBinds bs (MOp op args' reps tc))
      MAllocSelector idx con scrut ->
        let (k1, bs, sList) = liftArgs k [scrut]
            scrut' = case sList of (a : _) -> a; [] -> scrut
         in (k1, wrapBinds bs (MAllocSelector idx con scrut'))
      MCase scrut b ty@(MMultiAlt _) [MstgAlt (MDataAlt _) bs rhs] ->
        let (k1, scrut') = goExpr k scrut
            (k2, rhs') = goExpr k1 rhs
         in (k2, MCase scrut' b ty [MstgAlt MDefaultAlt bs rhs'])
      MCase scrut b ty alts ->
        let (k1, scrut') = goExpr k scrut
            (k2, alts') = goAlts k1 alts
         in (k2, MCase scrut' b ty alts')
      MLet rec binds body ->
        let (k1, binds') = goLocalBinds k binds
            (k2, body') = goExpr k1 body
         in (k2, MLet rec binds' body')
      MLetNoEscape rec binds body ->
        let (k1, binds') = goLocalBinds k binds
            (k2, body') = goExpr k1 body
         in (k2, MLetNoEscape rec binds' body')
      MTick s body ->
        let (k1, body') = goExpr k body
         in (k1, MTick s body')
      MSpeculativeEval n fast fallback ->
        let (k1, fast') = goExpr k fast
            (k2, fallback') = goExpr k1 fallback
         in (k2, MSpeculativeEval n fast' fallback')
      MTmcLoop hole input nil cons fun tl ->
        let (k1, bs, iList) = liftArgs k [input]
            inp' = case iList of (a : _) -> a; [] -> input
            (k2, nil') = goExpr k1 nil
         in (k2, wrapBinds bs (MTmcLoop hole inp' nil' cons fun tl))
      MSimdCountedLoop n idx bound body ->
        let (k1, bs, bList) = liftArgs k [bound]
            bnd' = case bList of (a : _) -> a; [] -> bound
            (k2, body') = goExpr k1 body
         in (k2, wrapBinds bs (MSimdCountedLoop n idx bnd' body'))
      MChargeBytes n body ->
        let (k1, body') = goExpr k body
         in (k1, MChargeBytes n body')
      -- Total: the remaining constructors need no lowering (a bare
      -- variable that is not a top-level 0-argument CAF, a literal, a
      -- managed slice, or a weak-pointer edge passes through
      -- unchanged). Every 'MstgExpr' constructor is named explicitly;
      -- no wildcard remains (INV-QUAL-004). ('MSelector' is an
      -- 'MstgRhs' constructor, not an 'MstgExpr' one, so it has no arm
      -- here.)
      MVar ident -> (k, MVar ident)
      MLit lit -> (k, MLit lit)
      MManagedSlice owner off len -> (k, MManagedSlice owner off len)
      MMakeHaskellWeak key val fin -> (k, MMakeHaskellWeak key val fin)
