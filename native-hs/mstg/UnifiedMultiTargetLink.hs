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
  , parseLinkTargetsStrict
  , validateLinkInputs
  , linkTargetName
  , linkTargetExtension
  , linkTargetProfile
  , parseLinkTarget
  , LinkOptions (..)
  , defaultLinkOptions
  , LinkArtifact (..)
  , artifactFileName
  , resolveEntry
  , resolveWasmEntry
  , prepareForLink
  , emitLinkTarget
  , linkModules
  , linkManifest
  , digestBytes
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.List (nub, sort)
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
  ( checkUniqueTopNames
  , disambiguateTopBinders
  , mergeMstgModules
  , normalizeAltOrder
  , pruneDeadFromEntry
  , unboxIntEntry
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

-- | Artifact file extension (without the dot).
linkTargetExtension :: LinkTarget -> String
linkTargetExtension LinkJvmJar = "jar"
linkTargetExtension LinkCilDll = "dll"
linkTargetExtension LinkWasmGc = "wasm"
linkTargetExtension LinkDarwinMachO = "macho"

-- | Optimizer profile per target: managed JIT targets keep their
-- platform profile; the native leg optimizes under the LLVM Phase B
-- profile, matching the native codegenerators.
linkTargetProfile :: LinkTarget -> TargetProfile
linkTargetProfile LinkJvmJar = jvm25Profile
linkTargetProfile LinkCilDll = clr10Profile
linkTargetProfile LinkWasmGc = wasmGcProfile
linkTargetProfile LinkDarwinMachO = llvmPhaseBProfile

-- | Parse @--target@: one concrete name or @all@.
parseLinkTarget :: String -> Either String [LinkTarget]
parseLinkTarget "all" = Right allLinkTargets
parseLinkTarget name =
  case [target | target <- allLinkTargets, linkTargetName target == name] of
    [target] -> Right [target]
    _ ->
      Left
        ("unknown link target: " ++ name
          ++ " (want jvm-jar|cil-dll|wasm-gc|darwin-arm64|all)")

-- | Canonicalize a link-target request for @-jN@ execution:
-- deduplicate and sort into stable emission order so every worker
-- order produces identical artifact sequences and manifests.
-- See Note [W185 Strict Multi-Target Link].
sortLinkTargets :: [LinkTarget] -> [LinkTarget]
sortLinkTargets = sort . nub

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

-- ---------------------------------------------------------------------------
-- Options and artifacts
-- ---------------------------------------------------------------------------

-- | Link options: uniform entry binder, the per-target 'MstgOpt' switch,
-- the JVM runtime ABI, and the output stem used for artifact and
-- sidecar file names.
data LinkOptions = LinkOptions
  { loEntry :: String
  , loOptMstg :: Bool
  , loOutStem :: String
  , loRtsAbi :: RtsAbi
  } deriving (Eq, Show)

-- | Defaults: @main@ entry, 6-pass 'MstgOpt' on, @a@ stem, and the
-- legacy bridge JVM ABI (production via @--rts-abi=production@).
defaultLinkOptions :: LinkOptions
defaultLinkOptions = LinkOptions
  { loEntry = "main"
  , loOptMstg = True
  , loOutStem = "a"
  , loRtsAbi = defaultRtsAbi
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
  merged <- mergeMstgModules (disambiguateTopBinders (loEntry opts) mms)
  let unboxed = unboxIntEntry (loEntry opts) (normalizeAltOrder merged)
  pruned <- pruneDeadFromEntry (loEntry opts) unboxed
  _ <- checkUniqueTopNames pruned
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
        bytes <- checkMagic "jvm-jar" [0x50, 0x4B, 0x03, 0x04] jar
        Right (LinkArtifact target fileName bytes [])
      RtsAbiProduction -> do
        prog <- lowerProductionModule optimized bound
        _ <- case assertNoBridgeRt (prodClasses prog) of
          Left why -> Left ("jvm-jar: " ++ why)
          Right () -> Right ()
        jar <- productionJar prog
        bytes <- checkMagic "jvm-jar" [0x50, 0x4B, 0x03, 0x04] jar
        Right (LinkArtifact target fileName bytes [])
    LinkCilDll -> do
      dll <- mstgToDll (cilModule optimized)
      bytes <- checkMagic "cil-dll" [0x4D, 0x5A] dll
      let rcName = loOutStem opts ++ ".runtimeconfig.json"
          rcBytes = BSC.pack (writeRuntimeConfig (loOutStem opts))
      Right (LinkArtifact target fileName bytes [(rcName, rcBytes)])
    LinkWasmGc -> do
      let adapted = wasmGcModule optimized
      entry <- resolveWasmEntry bound adapted
      wmod <- compileModule (linkTargetProfile target) adapted entry
      bytes <- checkMagic "wasm-gc" [0x00, 0x61, 0x73, 0x6D] (writeWasm wmod)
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
      bytes <- checkMagic "darwin-arm64" [0xCF, 0xFA, 0xED, 0xFE] macho
      Right (LinkArtifact target fileName bytes [])

-- | Link modules and emit every requested target: refuse missing
-- inputs, merge, normalize, unbox, prune, uniqueness, then
-- per-target optimize and emit in canonical target order
-- (See Note [W185 Strict Multi-Target Link]).
linkModules
  :: LinkOptions -> [LinkTarget] -> [MstgModule] -> Either String [LinkArtifact]
linkModules opts targets mms = do
  validated <- validateLinkInputs mms
  prepared <- prepareForLink opts validated
  mapM (\target -> emitLinkTarget opts target prepared) (sortLinkTargets targets)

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
