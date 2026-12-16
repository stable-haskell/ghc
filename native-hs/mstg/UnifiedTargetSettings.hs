-- SPDX-License-Identifier: Apache-2.0
-- | Target-bound identity for the unified STG/MSTG driver.
--
-- Each compiler binary is bound at build time to one target triple.
-- There is no runtime @--target@ switch: the program name selects the
-- 'TargetTriple', and 'targetArch'/'targetOs' follow the two axes of
-- @UNIFIED-DESIGN.md@ §1 (architecture is the code's machine, OS is the
-- target execution environment). Vendor is carried but never branched on.
module UnifiedTargetSettings
  ( Abi (..)
  , TargetTriple (..)
  , knownTargets
  , targetFromProgramName
  , targetArch
  , targetOs
  , targetVendor
  , targetAbi
  , targetProgramName
  , isManagedTarget
  , cppDefines
  , ghcInfoFields
  , mstgAbiVersion
  , printLibdir
  , profBindistName
  , profRefusal
  , profRefusalExitCode
  , stopRefusal
  , BackendLeg (..)
  , allBackendLegs
  , backendLegName
  , backendLegFlag
  , knownBackendEqualsFlags
  , parseBackendFlagLeg
  , parseBackendLeg
  , parseBackendSelection
  , resolveBackendTarget
  , backendLegTriple
  , backendLegManaged
  , backendLegArtifact
  , targetBackendLeg
  , backendLegTarget
  , sortBackendLegs
  , renderBackendManifest
  , targetTripleString
  , knownTargetSpellings
  , renderBackendList
  , renderTargetList
  , validateBackendManifestRows
  , parseJobsFlag
  , validateTargetProfile
  , CompilerEpoch (..)
  , parseCompilerEpoch
  , checkEpochAgreement
  , resolveInTreeTargetLeg
  , linkTargetLeg
  ) where

import Data.List (isPrefixOf, isSuffixOf, nub, sort)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))

-- | ABI tag of a bindist. Only 'AbiVanilla' is accepted by this slice;
-- profiling is a separate bindist, never a flag on the vanilla compiler.
data Abi = AbiVanilla deriving (Eq, Show)

-- | The four target-bound compilers of this slice.
data TargetTriple
  = TargetJvm
  | TargetClr
  | TargetWasmGc
  | TargetNativeAarch64Darwin
  deriving (Eq, Show, Enum, Bounded)

-- | Every compiler this slice knows how to identify itself as.
knownTargets :: [TargetTriple]
knownTargets = [minBound .. maxBound]

-- | Canonical triple string, also the '<triple>-ghc' program-name stem.
targetTripleString :: TargetTriple -> String
targetTripleString TargetJvm = "jvm-unknown-java25"
targetTripleString TargetClr = "clr-unknown-net10"
targetTripleString TargetWasmGc = "wasm32-wasi-wasmgc"
targetTripleString TargetNativeAarch64Darwin = "aarch64-apple-darwin"

-- | Bound compiler program name, e.g. @jvm-unknown-java25-ghc@.
targetProgramName :: TargetTriple -> String
targetProgramName t = targetTripleString t ++ "-ghc"

-- | Identify the target from the invoked program name (or path).
-- Accepts an optional trailing @-ghc@ and @.exe@ suffix. Returns
-- 'Nothing' for unknown names, including @-prof@ bindist names:
-- the prof bindist is named by 'profBindistName', never selected
-- here, so a profiling invocation cannot silently run vanilla.
--
-- See Note [B3 Mstg Omni Perf]: the lookup table is a hoisted CAF
-- (was rebuilt per call) and the @.exe@ suffix test is a single
-- 'isSuffixOf' scan plus one 'take' (was three whole-string
-- 'reverse' allocations).
targetFromProgramName :: String -> Maybe TargetTriple
targetFromProgramName prog = lookup (stripExeSuffix (baseName prog)) programNameTable
  where
    -- Accept a full path ('getProgName' may carry one): only the
    -- final component names the bindist. Both separators are
    -- stripped so a Windows-style path fails closed only on the
    -- unknown name itself, never on its directory. See Note [W308
    -- Canonical Triple Normalization].
    baseName = reverse . takeWhile (\c -> c /= '/' && c /= '\\') . reverse
    stripExeSuffix s
      | ".exe" `isSuffixOf` s = take (length s - 4) s
      | otherwise = s

-- | Program-name lookup table shared by every 'targetFromProgramName'
-- call: the canonical triple plus the trailing @-ghc@ spelling.
-- See Note [B3 Mstg Omni Perf].
programNameTable :: [(String, TargetTriple)]
programNameTable =
  [(targetTripleString t, t) | t <- knownTargets]
    ++ [(targetTripleString t ++ "-ghc", t) | t <- knownTargets]

-- | Architecture axis: the code's machine (backend test).
targetArch :: TargetTriple -> String
targetArch TargetJvm = "jvm"
targetArch TargetClr = "clr"
targetArch TargetWasmGc = "wasm32"
targetArch TargetNativeAarch64Darwin = "aarch64"

-- | OS axis: the target execution environment (not a kernel for managed).
targetOs :: TargetTriple -> String
targetOs TargetJvm = "java25"
targetOs TargetClr = "net10"
targetOs TargetWasmGc = "wasi-wasmgc"
targetOs TargetNativeAarch64Darwin = "darwin"

-- | Vendor axis: carried, never branched on.
targetVendor :: TargetTriple -> String
targetVendor TargetJvm = "unknown"
targetVendor TargetClr = "unknown"
targetVendor TargetWasmGc = "wasi"
targetVendor TargetNativeAarch64Darwin = "apple"

-- | ABI tag reported by every compiler in this slice.
targetAbi :: TargetTriple -> Abi
targetAbi _ = AbiVanilla

-- | 'True' for targets with no C or assembly product ('-C'/'-S' refused).
isManagedTarget :: TargetTriple -> Bool
isManagedTarget TargetJvm = True
isManagedTarget TargetClr = True
isManagedTarget TargetWasmGc = True
isManagedTarget TargetNativeAarch64Darwin = False

-- | CPP macros naming this target in code it compiles: '<arch>_HOST_ARCH'
-- and '<os>_HOST_OS' with '-' mapped to '_' (macros cannot contain '-').
cppDefines :: TargetTriple -> [String]
cppDefines t = [sanitize (targetArch t) ++ "_HOST_ARCH", sanitize (targetOs t) ++ "_HOST_OS"]
  where
    sanitize = map (\c -> if c == '-' then '_' else c)

-- | Version string of the MSTG (Managed STG) ABI consumed/emitted here.
mstgAbiVersion :: String
mstgAbiVersion = "mstg-3.0"

-- | @--info@ association list for a target. Includes the GHC axis fields
-- plus @("MSTG ABI", mstg-3.0)@ and @("Target ABI", "vanilla")@.
ghcInfoFields :: TargetTriple -> [(String, String)]
ghcInfoFields t =
  [ ("Target platform", targetTripleString t)
  , ("Target arch", targetArch t)
  , ("Target OS", targetOs t)
  , ("Target vendor", targetVendor t)
  , ("Target ABI", "vanilla")
  , ("MSTG ABI", mstgAbiVersion)
  , ("Backend", backendName t)
  ]
  where
    backendName TargetJvm = "jvm"
    backendName TargetClr = "clr"
    backendName TargetWasmGc = "wasmgc"
    backendName TargetNativeAarch64Darwin = "ncg"

-- | @--print-libdir@: per-target library directory under the installation
-- top directory, so parallel bindists never share a package database.
printLibdir :: FilePath -> TargetTriple -> FilePath
printLibdir topDir t = topDir </> (targetTripleString t ++ "-ghc")

-- | Name of the separate profiling bindist for a target, e.g.
-- @jvm-unknown-java25-prof-ghc@.
profBindistName :: TargetTriple -> String
profBindistName t = targetTripleString t ++ "-prof-ghc"

-- | Exit code used when refusing @-prof@ on a vanilla compiler.
profRefusalExitCode :: ExitCode
profRefusalExitCode = ExitFailure 2

-- | Refuse @-prof@: the vanilla compiler never emits the profiling ABI.
-- Returns 'Left' with the diagnostic naming the separate prof bindist.
profRefusal :: TargetTriple -> Either (ExitCode, String) ()
profRefusal t =
  Left
    ( profRefusalExitCode
    , "this is the vanilla " ++ targetProgramName t ++ " compiler;"
        ++ " -prof requires the separate profiling bindist "
        ++ profBindistName t
    )

-- | Refuse @-C@/@-S@ on managed targets, which have no C or assembly
-- product. Returns 'Left' on refusal, 'Right ()' when the stop flag is
-- meaningful for the target. @-E@ and @-c@ are never refused here.
stopRefusal :: TargetTriple -> String -> Either (ExitCode, String) ()
stopRefusal t flag
  | (flag == "-C" || flag == "-S") && isManagedTarget t =
      Left
        ( ExitFailure 2
        , targetProgramName t ++ ": " ++ flag
            ++ " is not supported on the managed "
            ++ targetTripleString t
            ++ " target (no C or assembly product)"
        )
  | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- Five-leg backend dispatch (w183): NCG, LLVM, JVM, CLR, WasmGC
-- ---------------------------------------------------------------------------

-- | The five codegen legs of the unified single binary. The four
-- 'TargetTriple' bindists cover every leg with a @\<triple\>-ghc@
-- program except 'LegLLVM', which lowers to @llvm-bitcode@ through
-- the in-tree MSTG pipeline and owns no @\<triple\>-ghc@ bindist.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
data BackendLeg
  = LegCLR
  | LegJVM
  | LegLLVM
  | LegNCG
  | LegWasmGC
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Every leg, in stable canonical order (alphabetical by leg name).
-- See Note [W183 Deterministic Multi-Backend Dispatch].
allBackendLegs :: [BackendLeg]
allBackendLegs = [minBound .. maxBound]

-- | Canonical lowercase backend name (the @--backend=@ spelling).
-- See Note [W183 Deterministic Multi-Backend Dispatch].
backendLegName :: BackendLeg -> String
backendLegName leg = case leg of
  LegCLR -> "clr"
  LegJVM -> "jvm"
  LegLLVM -> "llvm"
  LegNCG -> "ncg"
  LegWasmGC -> "wasmgc"

-- | The GHC 9.14 @-fbackend=@ spelling selecting this leg, e.g.
-- @-fbackend=jvm@. See Note [W285 Backend Flag Parity].
backendLegFlag :: BackendLeg -> String
backendLegFlag leg = "-fbackend=" ++ backendLegName leg

-- | Every @-fbackend=@ spelling, in canonical leg order.
-- See Note [W285 Backend Flag Parity].
knownBackendEqualsFlags :: [String]
knownBackendEqualsFlags = map backendLegFlag allBackendLegs

-- | Parse one @-fbackend=@ flag token to its leg. Fails closed:
-- bare @-fbackend@ (missing value), empty, uppercase, suffixed, and
-- unknown names are 'Left', never a silent default.
-- See Note [W285 Backend Flag Parity].
parseBackendFlagLeg :: String -> Either String BackendLeg
parseBackendFlagLeg flag
  | "-fbackend=" `isPrefixOf` flag =
      parseBackendLeg (drop (length "-fbackend=") flag)
  | flag == "-fbackend" =
      Left "-fbackend requires a backend name (want -fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc)"
  | otherwise =
      Left ("unknown backend flag: " ++ flag ++ " (want -fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc)")

-- | Parse one lowercase canonical backend name. Fails closed: empty,
-- uppercase, suffixed, and unknown spellings are 'Left', never a
-- silent default.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
parseBackendLeg :: String -> Either String BackendLeg
parseBackendLeg name = case name of
  "clr" -> Right LegCLR
  "jvm" -> Right LegJVM
  "llvm" -> Right LegLLVM
  "ncg" -> Right LegNCG
  "wasmgc" -> Right LegWasmGC
  other -> Left ("unknown backend: " ++ other ++ " (want clr|jvm|llvm|ncg|wasmgc)")

-- | Resolve any accepted backend-selection spelling to its leg in
-- one total door: a bare leg name (@jvm@), the GHC 9.14
-- @-fbackend=\<name\>@ and unified @--backend=\<name\>@ spellings, a
-- GHC @-f@ codegen switch (@-fasm@, @-fllvm@, @-fjvm@, @-fclr@,
-- @-fwasmgc@), or a documented @--target@ spelling
-- ('resolveBackendTarget'). Fails closed on empty, uppercase,
-- suffixed, bare-flag, and unknown spellings, never a silent
-- default leg. See Note [W287 Backend Selection Parity].
parseBackendSelection :: String -> Either String BackendLeg
parseBackendSelection spelling
  | "-fbackend=" `isPrefixOf` spelling =
      parseBackendLeg (drop (length "-fbackend=") spelling)
  | "--backend=" `isPrefixOf` spelling =
      parseBackendLeg (drop (length "--backend=") spelling)
  | spelling == "-fbackend" || spelling == "--backend" =
      Left (spelling ++ " requires a backend name (want clr|jvm|llvm|ncg|wasmgc)")
  | otherwise = case spelling of
      "-fasm" -> Right LegNCG
      "-fllvm" -> Right LegLLVM
      "-fjvm" -> Right LegJVM
      "-fclr" -> Right LegCLR
      "-fwasmgc" -> Right LegWasmGC
      _ -> case parseBackendLeg spelling of
        Right leg -> Right leg
        Left _ -> case resolveBackendTarget spelling of
          Right leg -> Right leg
          Left _ ->
            Left
              ( "unknown backend selection: " ++ spelling
                  ++ " (want clr|jvm|llvm|ncg|wasmgc|-fbackend=clr|-fbackend=jvm|-fbackend=llvm|-fbackend=ncg|-fbackend=wasmgc|-fasm|-fllvm|-fjvm|-fclr|-fwasmgc|jvm25|clr10|wasmgc|llvm-phaseB|aarch64-apple-darwin|jvm-unknown-java25|clr-unknown-net10|wasm32-wasi-wasmgc|llvm-bitcode)"
              )

-- | Resolve one documented @--target@ spelling to its leg. Fails
-- closed on unknown targets, never a silent default.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
resolveBackendTarget :: String -> Either String BackendLeg
resolveBackendTarget target = case target of
  "jvm25" -> Right LegJVM
  "jvm" -> Right LegJVM
  "clr10" -> Right LegCLR
  "clr" -> Right LegCLR
  "wasmgc" -> Right LegWasmGC
  "llvm-phaseB" -> Right LegLLVM
  "llvm" -> Right LegLLVM
  "aarch64-apple-darwin" -> Right LegNCG
  "ncg" -> Right LegNCG
  -- Canonical triples emitted by 'backendLegTriple' round-trip
  -- here. See Note [W308 Canonical Triple Normalization].
  "jvm-unknown-java25" -> Right LegJVM
  "clr-unknown-net10" -> Right LegCLR
  "wasm32-wasi-wasmgc" -> Right LegWasmGC
  "llvm-bitcode" -> Right LegLLVM
  other -> Left ("unknown target: " ++ other ++ " (want jvm25|clr10|wasmgc|llvm-phaseB|aarch64-apple-darwin|jvm-unknown-java25|clr-unknown-net10|wasm32-wasi-wasmgc|llvm-bitcode)")

-- | Every spelling 'resolveBackendTarget' accepts, in resolver
-- order. Mirrors @GHC.Driver.Backend.knownTargetSpellings@.
-- See Note [W308 Canonical Triple Normalization].
knownTargetSpellings :: [String]
knownTargetSpellings =
  [ "jvm25", "jvm", "clr10", "clr", "wasmgc", "llvm-phaseB", "llvm"
  , "aarch64-apple-darwin", "ncg"
  , "jvm-unknown-java25", "clr-unknown-net10", "wasm32-wasi-wasmgc"
  , "llvm-bitcode"
  ]

-- | Stable @--list-backends@ rendering: canonical leg names, one
-- per line, in canonical leg order. See Note [W308 Canonical
-- Triple Normalization].
renderBackendList :: String
renderBackendList = unlines (map backendLegName allBackendLegs)

-- | Stable @--list-targets@ rendering: canonical leg triples, one
-- per line, in canonical leg order; every line resolves back
-- through 'resolveBackendTarget'. See Note [W308 Canonical Triple
-- Normalization].
renderTargetList :: String
renderTargetList = unlines (map backendLegTriple allBackendLegs)

-- | Canonical emission target label for the leg.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
backendLegTriple :: BackendLeg -> String
backendLegTriple leg = case leg of
  LegCLR -> "clr-unknown-net10"
  LegJVM -> "jvm-unknown-java25"
  LegLLVM -> "llvm-bitcode"
  LegNCG -> "aarch64-apple-darwin"
  LegWasmGC -> "wasm32-wasi-wasmgc"

-- | 'True' for legs with no C or assembly product.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
backendLegManaged :: BackendLeg -> Bool
backendLegManaged leg = case leg of
  LegCLR -> True
  LegJVM -> True
  LegLLVM -> False
  LegNCG -> False
  LegWasmGC -> True

-- | Emission artifact extension for a backend leg through the in-tree
-- MSTG pipeline. The native leg lowers through upstream GHC NCG
-- directly, outside the MSTG pipeline, so it has no in-tree artifact
-- and fails closed rather than misrouting to @jvm25@\/@jar@.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
backendLegArtifact :: BackendLeg -> Either String String
backendLegArtifact leg = case leg of
  LegJVM -> Right "jar"
  LegCLR -> Right "dll"
  LegWasmGC -> Right "wasm"
  LegLLVM -> Right "bc"
  LegNCG ->
    Left "ncg: the native leg lowers through upstream GHC NCG directly and has no in-tree MSTG emission artifact (refusing rather than misrouting to jvm25/jar)"

-- | The backend leg bound to a target triple compiler.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
targetBackendLeg :: TargetTriple -> BackendLeg
targetBackendLeg triple = case triple of
  TargetJvm -> LegJVM
  TargetClr -> LegCLR
  TargetWasmGc -> LegWasmGC
  TargetNativeAarch64Darwin -> LegNCG

-- | The target triple compiler bound to a backend leg. The LLVM leg
-- owns no @\<triple\>-ghc@ bindist in this slice (it lowers to
-- @llvm-bitcode@ through the in-tree MSTG pipeline), so it fails
-- closed here rather than aliasing the NCG bindist.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
backendLegTarget :: BackendLeg -> Either String TargetTriple
backendLegTarget leg = case leg of
  LegJVM -> Right TargetJvm
  LegCLR -> Right TargetClr
  LegWasmGC -> Right TargetWasmGc
  LegNCG -> Right TargetNativeAarch64Darwin
  LegLLVM ->
    Left "llvm: no <triple>-ghc bindist in this slice (lowers to llvm-bitcode through the in-tree MSTG pipeline, not through aarch64-apple-darwin-ghc)"

-- | Canonicalize a leg list for @-jN@ execution: deduplicate and sort
-- by leg name so every worker order produces identical output bytes
-- and identical manifests.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
sortBackendLegs :: [BackendLeg] -> [BackendLeg]
sortBackendLegs = sort . nub

-- | Deterministic manifest over @(leg, content-digest)@ rows: sorted
-- by leg name with one @\<leg\>  \<digest\>@ row per entry, so the
-- rendered bytes are identical regardless of the @-jN@ completion
-- order that produced the rows. Callers hash this rendering with
-- 'MstgCasHasher' when they need a cryptographic digest; the
-- rendering itself carries no crypto.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
renderBackendManifest :: [(BackendLeg, String)] -> String
renderBackendManifest rows =
  unlines [backendLegName leg ++ "  " ++ digest | (leg, digest) <- sort rows]

-- | Fail closed on a manifest row set 'renderBackendManifest'
-- would otherwise render silently: a leg entered twice (ambiguous:
-- two digests claim one leg) or an empty digest. Callers gate on
-- this before rendering or hashing. See Note [W308 Canonical
-- Triple Normalization].
validateBackendManifestRows :: [(BackendLeg, String)] -> Either String ()
validateBackendManifestRows rows = go rows []
  where
    go [] _ = Right ()
    go ((leg, digest) : more) seen
      | leg `elem` seen =
          Left ("duplicate backend leg in manifest: " ++ backendLegName leg
            ++ " (at most one digest per leg)")
      | null digest =
          Left ("empty digest for backend leg in manifest: " ++ backendLegName leg)
      | otherwise = go more (leg : seen)

-- | Strictly validate one @-jN@ parallelism token. @"-j"@ selects the
-- default worker count; @"-j\<N\>"@ and @"--jobs=\<N\>"@ select
-- exactly @N@ workers with @N >= 1@. Anything else (empty counts,
-- non-digits, zero, an unrelated flag spelling, or a count past
-- @maxBound :: Int@) fails closed. Digits fold in unbounded
-- 'Integer' so a huge count is refused rather than wrapping around a
-- fixed-width accumulator into a small accepted value. The count only
-- sizes the worker pool: accepted values never change output bytes
-- (see 'sortBackendLegs' and 'renderBackendManifest').
-- See Note [W183 Deterministic Multi-Backend Dispatch].
parseJobsFlag :: String -> Either String (Maybe Int)
parseJobsFlag flag
  | flag == "-j" = Right Nothing
  | isJobsPrefix "-j" flag = parseCount (drop 2 flag)
  | isJobsPrefix "--jobs=" flag = parseCount (drop (length "--jobs=") flag)
  | otherwise = Left ("unknown jobs flag: " ++ flag ++ " (want -j[-N]|--jobs=N)")
  where
    isJobsPrefix [] _ = True
    isJobsPrefix _ [] = False
    isJobsPrefix (p : ps) (x : xs) = p == x && isJobsPrefix ps xs
    parseCount [] = Left ("missing job count in: " ++ flag ++ " (want -j[-N]|--jobs=N)")
    parseCount digits
      | all isDecDigit digits = jobsResult (toJobsNumber digits)
      | otherwise = Left ("invalid job count in: " ++ flag ++ " (want N >= 1)")
    jobsResult n
      | n >= 1 && n <= toInteger (maxBound :: Int) = Right (Just (fromInteger n))
      | otherwise = Left ("invalid job count in: " ++ flag ++ " (want N >= 1)")
    isDecDigit c = c >= '0' && c <= '9'
    toJobsNumber :: String -> Integer
    toJobsNumber digits = goJobs 0 digits
    goJobs :: Integer -> String -> Integer
    goJobs acc [] = acc
    goJobs acc (c : rest) = goJobs (acc * 10 + toInteger (fromEnum c - fromEnum '0')) rest

-- | Refuse an incompatible leg\/triple pairing: each managed leg
-- pairs only with its own triple, NCG pairs only with the native
-- triple, and LLVM pairs with no triple bindist at all.
-- See Note [W183 Deterministic Multi-Backend Dispatch].
validateTargetProfile :: BackendLeg -> TargetTriple -> Either String ()
validateTargetProfile LegJVM TargetJvm = Right ()
validateTargetProfile LegCLR TargetClr = Right ()
validateTargetProfile LegWasmGC TargetWasmGc = Right ()
validateTargetProfile LegNCG TargetNativeAarch64Darwin = Right ()
validateTargetProfile leg triple =
  Left
    ( backendLegName leg
        ++ " is incompatible with target "
        ++ targetTripleString triple
        ++ " (want "
        ++ wantTriple
        ++ ")"
    )
  where
    -- 'either id ...' on the LLVM refusal sentence used to splice
    -- a full sentence inside "(want ...)"; name the facts plainly.
    wantTriple = case backendLegTarget leg of
      Right want -> targetTripleString want
      Left _ ->
        "no <triple>-ghc bindist (llvm lowers to llvm-bitcode in-tree)"

-- Note [W183 Deterministic Multi-Backend Dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- One section owns the three facts the single-binary driver needs from
-- target settings: the five-leg dispatch (@NCG@, @LLVM@, @JVM@, @CLR@,
-- @WasmGC@), the deterministic @-jN@ execution contract, and the
-- fail-closed refusal boundary. 'BackendLeg' covers all five legs while
-- 'TargetTriple' keeps its four @\<triple\>-ghc@ bindists;
-- 'backendLegTarget' refuses 'LegLLVM' because LLVM owns no bindist in
-- this slice. 'sortBackendLegs' plus 'renderBackendManifest' make @-jN@
-- output hashing order-independent: workers canonicalize leg order
-- before emitting and manifests sort rows by leg name, so @-j1@ and
-- @-j8@ render byte-identical bytes. 'parseBackendLeg',
-- 'resolveBackendTarget', 'parseJobsFlag', and 'validateTargetProfile'
-- are total and fail closed on unknown inputs, never silent defaults;
-- 'parseJobsFlag' additionally refuses counts past @maxBound :: Int@
-- rather than accepting a wrapped value.
-- See Note [W183 Deterministic Multi-Backend Dispatch].

-- | A compiler-epoch fingerprint for the single binary (INV-COMP-008):
-- the content digest of the active compiler + RTS + codegen +
-- CAS-schema bundle. Short stamps are 16 lowercase hex chars (mirroring
-- the daemon epoch SHA discipline); full stamps are 64 lowercase hex
-- chars (SHA-256). Anything else is not an epoch and fails closed in
-- 'parseCompilerEpoch', so a truncated, padded, or uppercased stamp can
-- never agree with a live epoch by accident.
-- See Note [W192 Single-Binary Epoch and Leg Binding].
newtype CompilerEpoch = CompilerEpoch
  { compilerEpochStamp :: String
  } deriving (Eq, Show)

-- | True only for lowercase hex digits (the epoch alphabet: no @0x@
-- prefix, no uppercase, no whitespace).
-- See Note [W192 Single-Binary Epoch and Leg Binding].
isEpochHex :: Char -> Bool
isEpochHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Parse one epoch stamp fail-closed: empty, whitespace-bearing,
-- non-hex, and wrong-length stamps are 'Left', never a silent epoch
-- zero. Both the 16-char short form and the 64-char SHA-256 form are
-- accepted; the width is preserved in the stamp itself.
-- See Note [W192 Single-Binary Epoch and Leg Binding].
parseCompilerEpoch :: String -> Either String CompilerEpoch
parseCompilerEpoch stamp
  | null stamp =
      Left "invalid compiler epoch stamp: empty (want 16 or 64 lowercase hex chars)"
  | any isBlank stamp =
      Left ("invalid compiler epoch stamp: whitespace is not an epoch: " ++ show stamp)
  | not (all isEpochHex stamp) =
      Left ("invalid compiler epoch stamp: not lowercase hex: " ++ show stamp)
  | length stamp == 16 || length stamp == 64 = Right (CompilerEpoch stamp)
  | otherwise =
      Left ("invalid compiler epoch stamp: want 16 or 64 hex chars, got "
        ++ show (length stamp))
  where
    isBlank :: Char -> Bool
    isBlank c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

-- | Epoch agreement for the single binary (INV-COMP-008): the live
-- toolchain epoch must equal the pinned epoch (daemon id, @.pkg-cas@
-- key, boot-archive receipt). A mismatch fails closed so a stale
-- daemon, cache entry, or artifact can never serve a new epoch, and an
-- unparseable stamp fails on parse, never as a vacuous agreement.
-- See Note [W192 Single-Binary Epoch and Leg Binding].
checkEpochAgreement :: CompilerEpoch -> CompilerEpoch -> Either String ()
checkEpochAgreement live pinned
  | live == pinned = Right ()
  | otherwise =
      Left ("compiler epoch mismatch: live " ++ compilerEpochStamp live
        ++ " differs from pinned " ++ compilerEpochStamp pinned
        ++ " (refusing stale daemon/cache/artifact; restart or rebuild at the new epoch)")

-- | Resolve one in-tree @--target@ spelling to its backend leg for the
-- single binary. Only legs that lower through the in-tree MSTG pipeline
-- are accepted: the native leg lowers through upstream GHC NCG directly
-- (outside MSTG, with no in-tree emission artifact) and fails closed
-- here rather than misrouting to @jvm25@\/@jar@. Unknown spellings fail
-- closed, never a silent default leg.
-- See Note [W192 Single-Binary Epoch and Leg Binding].
resolveInTreeTargetLeg :: String -> Either String BackendLeg
resolveInTreeTargetLeg target = case target of
  "jvm25" -> Right LegJVM
  "jvm" -> Right LegJVM
  "clr10" -> Right LegCLR
  "clr" -> Right LegCLR
  "wasmgc" -> Right LegWasmGC
  "llvm-phaseB" -> Right LegLLVM
  "llvm" -> Right LegLLVM
  -- Canonical triples of the managed legs round-trip here too;
  -- the native canonical triple still refuses below. See Note
  -- [W308 Canonical Triple Normalization].
  "jvm-unknown-java25" -> Right LegJVM
  "clr-unknown-net10" -> Right LegCLR
  "wasm32-wasi-wasmgc" -> Right LegWasmGC
  "llvm-bitcode" -> Right LegLLVM
  "ncg" ->
    Left "ncg: the native leg lowers through upstream GHC NCG directly and has no in-tree MSTG pipeline leg (refusing rather than misrouting to jvm25/jar)"
  "aarch64-apple-darwin" ->
    Left "aarch64-apple-darwin: the native leg lowers through upstream GHC NCG directly and has no in-tree MSTG pipeline leg (refusing rather than misrouting to jvm25/jar)"
  other -> Left ("unknown in-tree target: " ++ other ++ " (want jvm25|clr10|wasmgc|llvm-phaseB)")

-- | Resolve one link-target name to its backend leg so the link stage
-- can prove the requested artifacts match the bound backend. Every
-- documented link-target name maps to exactly one leg; unknown names
-- fail closed, never a silent default artifact.
-- See Note [W192 Single-Binary Epoch and Leg Binding].
linkTargetLeg :: String -> Either String BackendLeg
linkTargetLeg name = case name of
  "jvm-jar" -> Right LegJVM
  "cil-dll" -> Right LegCLR
  "wasm-gc" -> Right LegWasmGC
  "darwin-arm64" -> Right LegNCG
  other -> Left ("unknown link target: " ++ other ++ " (want jvm-jar|cil-dll|wasm-gc|darwin-arm64)")

-- Note [W192 Single-Binary Epoch and Leg Binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Goal 0037 runs the whole pipeline in one process, so the single
-- binary must prove three facts up front instead of discovering them
-- mid-emission: the compiler epoch is well-formed and current
-- ('parseCompilerEpoch' plus 'checkEpochAgreement', the INV-COMP-008
-- stale-daemon\/stale-cache refusal), the @--target@ spelling names a
-- leg that actually lowers through the in-tree MSTG pipeline
-- ('resolveInTreeTargetLeg' refuses the native leg, mirroring
-- 'backendLegArtifact'), and every requested link artifact belongs to
-- the bound leg ('linkTargetLeg' gives the link stage one name-to-leg
-- table). All three are total and fail closed on unknown, malformed,
-- or mismatched inputs, never silent defaults or vacuous agreements.
-- See Note [W192 Single-Binary Epoch and Leg Binding].

-- Note [W285 Backend Flag Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified single binary accepts the GHC 9.14 @-fbackend=@
-- spelling alongside @--backend@ and the legacy @-f@ switches.
-- 'backendLegFlag' renders the one spelling per leg,
-- 'knownBackendEqualsFlags' pins all five in canonical leg order,
-- and 'parseBackendFlagLeg' is their total inverse: it delegates the
-- name after @-fbackend=@ to 'parseBackendLeg', so empty, uppercase,
-- suffixed, and unknown names fail closed with the same diagnostic
-- as a bare backend name, and a bare @-fbackend@ reports its missing
-- value instead of silently defaulting. The spellings here mirror
-- 'UnifiedCliFlags.knownBackendEqualsFlags' spelling-for-spelling.
-- See Note [W285 Backend Flag Parity].

-- Note [W287 Backend Selection Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'UnifiedCliFlags' and the phase-pipe stages each grew their own
-- spelling tables, so one backend could be spelled in ways the
-- other door refused. 'parseBackendSelection' is now the single
-- total door in target settings: it delegates the name after
-- @-fbackend=@\/@--backend=@ to 'parseBackendLeg', maps the five
-- GHC @-f@ switches directly, and falls back to 'parseBackendLeg'
-- then 'resolveBackendTarget' for bare names and target spellings.
-- Empty, uppercase, suffixed, bare-flag, and unknown spellings all
-- fail closed with one diagnostic; the native leg still resolves
-- here (refusal happens at emission, e.g. 'backendLegArtifact'),
-- never at spelling time.
-- See Note [W287 Backend Selection Parity].

-- Note [W308 Canonical Triple Normalization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'backendLegTriple' emits the canonical triple per leg, so
-- 'resolveBackendTarget' and 'resolveInTreeTargetLeg' must accept
-- that exact spelling or the round-trip fails for every leg except
-- NCG. Both resolvers now accept the four canonical triples not
-- already spelled; 'knownTargetSpellings' pins the full set in
-- lockstep with @GHC.Driver.Backend.knownTargetSpellings@.
-- 'renderBackendList' and 'renderTargetList' are the stable
-- @--list-backends@ \/ @--list-targets@ renderings (one per line,
-- canonical order, every line resolving back to its leg).
-- 'targetFromProgramName' strips a directory prefix (both
-- separators) before lookup so a path-carrying @getProgName@
-- resolves by bindist name, while unknown and @-prof@ names still
-- return 'Nothing'. 'validateBackendManifestRows' fails closed on
-- duplicate legs and empty digests that 'renderBackendManifest'
-- would otherwise render silently; alias pairs naming one leg
-- (e.g. @jvm@ and @jvm-unknown-java25@) remain duplicates at the
-- dispatch layer, which keys duplicates by leg.
-- See Note [W308 Canonical Triple Normalization].

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the per-invocation scans in this module with
byte-identical results and zero new flags (INV-QUAL-006):

* 'programNameTable' is hoisted to a top-level CAF: every
  'targetFromProgramName' call shared one freshly built association
  list before.
* The @.exe@ suffix strip is one 'isSuffixOf' scan plus one 'take':
  the old shape allocated three whole-string 'reverse' copies.
* 'cppDefines', 'ghcInfoFields', 'printLibdir', 'profRefusal' and
  'stopRefusal' were already single-pass over fixed small inputs and
  are untouched.
-}
