-- SPDX-License-Identifier: Apache-2.0
-- | Omni target descriptor: one 'MstgModule' fanned out in memory to
-- eight managed and native artifacts.
--
-- The eight targets are 'OmniJvmJar', 'OmniCilDll', 'OmniWasmGc',
-- 'OmniLlvmBc', 'OmniDarwinArm64', 'OmniLinuxArm64', 'OmniLinuxX86_64'
-- and 'OmniLinuxRv64'. Emission is pure and in memory: no subprocesses,
-- no file IO, no environment access. Every artifact is produced by the
-- genuine per-backend lowering pipeline (not a synthetic framing):
--
-- * 'OmniJvmJar': 'MstgToJvmClass' (@mstgToJvmProgram@) plus
--   @JarWriter@ (@jvmAssembleJar@): executable @.jar@.
-- * 'OmniCilDll': 'MstgToCilDll' (@mstgToDll@): verified PE32+\/CIL @.dll@.
-- * 'OmniWasmGc': 'MstgToWasmGc' (@compileModule@) plus
--   'WasmGcBinaryWriter' (@writeWasm@): deterministic @.wasm@.
-- * 'OmniLlvmBc': 'MstgToLlvmBitcode' (@lowerDocWith@ over the
--   'MstgBridge' JSTG document) plus 'LlvmBitcodeWriter'
--   (@encodeModule@): wrapperless @.bc@ bitcode.
-- * 'OmniDarwinArm64': 'MstgToArm64Atoms'
--   (@compileMstgModuleWithEntry@) plus 'MachOWriter'
--   (@emitMachOWithGot@ over the 'linkReachable' subset): Mach-O
--   executable.
-- * 'OmniLinuxArm64': 'MstgToArm64Atoms' plus 'ElfWriter'
--   (@emitElfWithGot@): ELF64 PIE.
-- * 'OmniLinuxX86_64': 'MstgToX86_64Atoms'
--   (@compileX86ModuleWithEntry@) plus 'X86_64ImageEmit' (@emitX86Elf@):
--   ELF64 PIE.
-- * 'OmniLinuxRv64': 'MstgToRv64Atoms'
--   (@compileRv64ModuleWithEntry@) plus 'Rv64ElfEmit' (@emitRv64Elf@):
--   ELF64 PIE.
--
-- Every artifact is a deterministic function of the per-target
-- optimized module (via 'applyOmniOpt'), and every manifest entry
-- carries a deterministic SHA-256 hex digest plus the byte size.
-- See 'MstgOmniAdapters' for the per-backend entry and module-name
-- conventions each leg implements.
module MstgOmniTarget
  ( OmniTarget (..)
  , allOmniTargets
  , omniTargetName
  , omniFileExtension
  , omniProfile
  , omniOptLevel
  , omniOptPasses
  , applyOmniOpt
  , omniEmit
  , omniEmitWith
  , emitOmniLeg
  , normalizeHeapReps
  , emitOmniAll
  , omniOutputFileName
  , OmniManifestEntry (..)
  , manifestEntriesFor
  , renderOmniManifest
  , renderOmniManifestJson
  , sha256Hex
  ) where

import Data.Char (ord)
import Data.List (sortBy)
import Data.Ord (comparing)
import qualified Data.ByteString as B
import CodeAtom (ArchABI (..), linkReachable)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElfWithGot)
import LlvmBitcodeWriter (encodeModule)
import MachOWriter (emitMachOWithGot)
import MstgAst
  ( MstgAlt (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (MstgBind)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgIdent (miName)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  , TargetProfile
  , clr10Profile
  , jvm25Profile
  , llvmPhaseBProfile
  , wasmGcProfile
  )
import MstgBridge (toJstgDoc)
import MstgCasHasher (hashRaw, hashToHex)
import MstgOpt (MstgToDo, defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToArm64Atoms (CompiledNative (..), compileMstgModuleWithEntry)
import MstgToCilDll (mstgToDll)
import MstgToJvmClass (jvmAssembleJar, mstgToJvmProgram)
import MstgToLlvmBitcode (lowerDocWith)
import MstgToRv64Atoms (Rv64Arch (..), compileRv64ModuleWithEntry)
import MstgToWasmGc (compileModule)
import MstgToX86_64Atoms (compileX86ModuleWithEntry)
import Rv64ElfEmit (emitRv64Elf)
import WasmGcBinaryWriter (writeWasm)
import X86_64ImageEmit (emitX86Elf)

-- | The eight fan-out targets.
data OmniTarget
  = OmniJvmJar
  | OmniCilDll
  | OmniWasmGc
  | OmniLlvmBc
  | OmniDarwinArm64
  | OmniLinuxArm64
  | OmniLinuxX86_64
  | OmniLinuxRv64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | All targets in canonical ('Enum') order.
allOmniTargets :: [OmniTarget]
allOmniTargets = [minBound .. maxBound]

-- | Stable target id used in manifest file names.
omniTargetName :: OmniTarget -> String
omniTargetName target = case target of
  OmniJvmJar -> "jvm-jar"
  OmniCilDll -> "cil-dll"
  OmniWasmGc -> "wasm-gc"
  OmniLlvmBc -> "llvm-bc"
  OmniDarwinArm64 -> "darwin-arm64"
  OmniLinuxArm64 -> "linux-arm64"
  OmniLinuxX86_64 -> "linux-x86_64"
  OmniLinuxRv64 -> "linux-rv64"

-- | File extension for the emitted artifact. Container targets keep
-- their conventional extension; bare native executables use the
-- explicit image-kind suffix so fan-out outputs never collide.
omniFileExtension :: OmniTarget -> String
omniFileExtension target = case target of
  OmniJvmJar -> ".jar"
  OmniCilDll -> ".dll"
  OmniWasmGc -> ".wasm"
  OmniLlvmBc -> ".bc"
  OmniDarwinArm64 -> ".macho"
  OmniLinuxArm64 -> ".arm64.elf"
  OmniLinuxX86_64 -> ".x86_64.elf"
  OmniLinuxRv64 -> ".rv64.elf"

-- | Tuning profile per target, reusing the surveyed 'TargetProfile'
-- values: managed JIT targets use their platform profile, ahead-of-time
-- targets use the native Phase-B profile.
omniProfile :: OmniTarget -> TargetProfile
omniProfile target = case target of
  OmniJvmJar -> jvm25Profile
  OmniCilDll -> clr10Profile
  OmniWasmGc -> wasmGcProfile
  OmniLlvmBc -> llvmPhaseBProfile
  OmniDarwinArm64 -> llvmPhaseBProfile
  OmniLinuxArm64 -> llvmPhaseBProfile
  OmniLinuxX86_64 -> llvmPhaseBProfile
  OmniLinuxRv64 -> llvmPhaseBProfile

-- | Per-target optimization level: @0@ for managed JIT targets (the
-- host JIT/AOT tier optimizes the @-O0@ subset directly) and @6@ for
-- ahead-of-time targets (the full six-pass 'MstgOpt' pipeline).
omniOptLevel :: OmniTarget -> Int
omniOptLevel target = case target of
  OmniJvmJar -> 0
  OmniCilDll -> 0
  OmniWasmGc -> 6
  OmniLlvmBc -> 6
  OmniDarwinArm64 -> 6
  OmniLinuxArm64 -> 6
  OmniLinuxX86_64 -> 6
  OmniLinuxRv64 -> 6

-- | The 'MstgOpt' pass list implied by 'omniOptLevel': empty at level 0,
-- 'defaultPipeline' (six passes) at level 6.
omniOptPasses :: OmniTarget -> [MstgToDo]
omniOptPasses target =
  if omniOptLevel target == 0 then [] else defaultPipeline

-- | Run the per-target 'MstgOpt' pipeline under the per-target
-- 'TargetProfile'. Fails closed with the lint scope on violations.
applyOmniOpt :: OmniTarget -> MstgModule -> Either String MstgModule
applyOmniOpt target mm =
  case runMstgPipeline (defaultOptEnv (omniProfile target)) (omniOptPasses target) mm of
    Right optimized -> Right optimized
    Left errs -> Left (unlines (map show errs))

-- | Every top-level binder in module order.
topBinders :: MstgModule -> [MstgBinder]
topBinders mm =
  [binder | MBindGroup _ binds <- mstgItems mm, MstgBind binder _ <- binds]

-- | Every top-level closure identity in module order (the entry
-- candidates for closure-addressed backends such as WasmGC).
topClosureIdents :: MstgModule -> [MstgIdent]
topClosureIdents mm =
  [ binderIdent binder
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind binder (MClosure _ _ _ _ _ _ _) <- binds
  ]

-- | Resolve the entry binding name: the requested name when bound,
-- else the first top-level binder. Mirrors the native
-- codegenerators\' own @main@-else-first fallback
-- ('MstgToArm64Atoms', 'MstgToX86_64Atoms'). Fails closed on
-- binder-less modules.
resolveEntryName :: String -> MstgModule -> Either String String
resolveEntryName want mm =
  let names = map (miName . binderIdent) (topBinders mm)
  in case filter (== want) names of
    (found : _) -> Right found
    [] -> case names of
      (first : _) -> Right first
      [] -> Left "omni: module has no top-level bindings"

-- | Resolve the WasmGC entry closure identity: the requested name when
-- it names a top-level closure, else the first top-level closure.
-- Fails closed when the module binds no closures at all
-- ('MstgToWasmGc' requires the entry in its top map).
resolveWasmEntry :: String -> MstgModule -> Either String MstgIdent
resolveWasmEntry want mm =
  let named = [cand | cand <- topClosureIdents mm, miName cand == want]
  in case named of
    (found : _) -> Right found
    [] -> case topClosureIdents mm of
      (first : _) -> Right first
      [] -> Left "omni: module has no top-level closures"

-- | JVM leg: compile the entry binding with the baked entry
-- arguments and pack the program as an executable @.jar@ with the main
-- class in the manifest. The corpus entry is a zero-argument @main@,
-- so callers pass @[]@; the @[Integer]@ parameter keeps the
-- argument-baking convention explicit at the call site.
emitJvmJar :: String -> [Integer] -> MstgModule -> Either String B.ByteString
emitJvmJar entry args mm = do
  prog <- mstgToJvmProgram mm entry args
  jvmAssembleJar prog

-- | CIL leg: lower the whole module and emit the verified PE32+\/CIL
-- @.dll@ (lowering, deterministic emission, and verification happen
-- inside 'mstgToDll').
emitCilDll :: MstgModule -> Either String B.ByteString
emitCilDll = mstgToDll

-- | WasmGC leg: lower the entry closure under 'wasmGcProfile' and
-- serialize the deterministic @.wasm@ image.
emitWasmGc :: MstgIdent -> MstgModule -> Either String B.ByteString
emitWasmGc entry mm = do
  wmod <- compileModule wasmGcProfile mm entry
  Right (writeWasm wmod)

-- | LLVM leg: bridge the module back to a JSTG document and lower it
-- with the entry binding as the C entry point, then serialize the
-- wrapperless bitcode image.
emitLlvmBc :: String -> MstgModule -> Either String B.ByteString
emitLlvmBc entry mm = do
  doc <- toJstgDoc mm
  lmod <- lowerDocWith (Just entry) doc
  Right (encodeModule lmod)

-- | Darwin arm64 leg: compile per-binding atoms, keep the reachable
-- subset, and emit the Mach-O executable (entry @_main@).
emitDarwinArm64 :: String -> MstgModule -> Either String B.ByteString
emitDarwinArm64 entry mm = do
  cn <- compileMstgModuleWithEntry DarwinArm64 entry mm
  reach <- linkReachable DarwinArm64 (cnStore cn) (cnEntry cn)
  emitMachOWithGot reach (cnEntry cn) (mstgName mm) (cnColdBytes cn) (cnGotSyms cn)

-- | Linux arm64 leg: same atoms as Darwin, emitted as an ELF64 PIE
-- (entry @main@).
emitLinuxArm64 :: String -> MstgModule -> Either String B.ByteString
emitLinuxArm64 entry mm = do
  cn <- compileMstgModuleWithEntry LinuxArm64 entry mm
  reach <- linkReachable LinuxArm64 (cnStore cn) (cnEntry cn)
  emitElfWithGot ElfPie ElfAarch64 reach (cnEntry cn) (cnColdBytes cn) (cnGotSyms cn)

-- | Linux x86-64 leg: compile per-binding atoms and emit the ELF64 PIE
-- (two-pass GOT resolution happens inside 'emitX86Elf').
emitLinuxX86_64 :: String -> MstgModule -> Either String B.ByteString
emitLinuxX86_64 entry mm = do
  cx <- compileX86ModuleWithEntry LinuxX86_64 entry mm
  emitX86Elf cx

-- | Linux rv64 leg: compile per-binding atoms with the requested
-- entry and emit the ELF64 PIE (no second 'MstgOpt' pass: the module
-- arrives pre-optimized).
emitLinuxRv64 :: String -> MstgModule -> Either String B.ByteString
emitLinuxRv64 entry mm = do
  rc <- compileRv64ModuleWithEntry LinuxRv64 False entry mm
  emitRv64Elf rc

-- | Map heap-representation spellings to the @lifted@ dialect shared
-- by the CIL and LLVM lowerers ('JstgToCil', 'MstgToLlvmBitcode'):
-- @ref:*@ and @fun@ become @lifted@. The WasmGC, JVM and native legs
-- keep the canonical corpus spellings ('MstgToWasmGc' needs the
-- @ref:TyCon@ tycon names). Only representation spellings change;
-- binding structure, sharing and evaluation order are untouched.
normalizeHeapReps :: MstgModule -> MstgModule
normalizeHeapReps mm =
  mm { mstgItems = map normItem (mstgItems mm)
     , mstgDataCons = map normCon (mstgDataCons mm)
     }
  where
    normRep (MstgRep spelling)
      | spelling == "fun" = MstgRep "lifted"
      | take 4 spelling == "ref:" = MstgRep "lifted"
      | otherwise = MstgRep spelling
    normBinder binder = binder { binderReps = map normRep (binderReps binder) }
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

-- | Emit one already-optimized module for a single target: the genuine
-- per-backend lowerer and image writer, no subprocesses, no IO. The
-- entry name selects the entry binding (with the documented
-- @main@-else-first fallback) and the argument list is baked in by
-- the JVM leg; the remaining backends consume the zero-argument
-- canonical @main@ directly. The CIL and LLVM legs first map heap
-- representations to their @lifted@ dialect ('normalizeHeapReps').
emitOmniLeg :: OmniTarget -> String -> [Integer] -> MstgModule -> Either String B.ByteString
emitOmniLeg target entry args mm = do
  bound <- resolveEntryName entry mm
  case target of
    OmniJvmJar -> emitJvmJar bound args mm
    OmniCilDll -> emitCilDll (normalizeHeapReps mm)
    OmniWasmGc -> do
      ident <- resolveWasmEntry bound mm
      emitWasmGc ident mm
    OmniLlvmBc -> emitLlvmBc bound (normalizeHeapReps mm)
    OmniDarwinArm64 -> emitDarwinArm64 bound mm
    OmniLinuxArm64 -> emitLinuxArm64 bound mm
    OmniLinuxX86_64 -> emitLinuxX86_64 bound mm
    OmniLinuxRv64 -> emitLinuxRv64 bound mm

-- | Emit one artifact in memory with the genuine per-backend pipeline:
-- per-target 'MstgOpt' ('omniOptPasses') first, then the backend
-- lowerer and image writer for the requested target. No subprocesses,
-- no IO.
omniEmit :: OmniTarget -> String -> [Integer] -> MstgModule -> Either String B.ByteString
omniEmit target entry args mm = omniEmitWith target (omniOptPasses target) entry args mm

-- | 'omniEmit' with an explicit 'MstgOpt' pass selection: @[]@ for the
-- 0-pass lint-only matrix leg, 'defaultPipeline' for the 6-pass leg.
omniEmitWith :: OmniTarget -> [MstgToDo] -> String -> [Integer] -> MstgModule -> Either String B.ByteString
omniEmitWith target passes entry args mm = do
  optimized <- case runMstgPipeline (defaultOptEnv (omniProfile target)) passes mm of
    Right m -> Right m
    Left errs -> Left (unlines (map show errs))
  emitOmniLeg target entry args optimized

-- | Fan out one module to all eight targets in memory.
emitOmniAll :: String -> [Integer] -> MstgModule -> [(OmniTarget, Either String B.ByteString)]
emitOmniAll entry args mm = [(target, omniEmit target entry args mm) | target <- allOmniTargets]

-- | Deterministic output file name: @\<module\>-\<target\>\<ext\>@.
omniOutputFileName :: OmniTarget -> MstgModule -> FilePath
omniOutputFileName target mm =
  mstgName mm ++ "-" ++ omniTargetName target ++ omniFileExtension target

-- | One deterministic manifest entry per artifact: file name, byte size
-- and SHA-256 hex digest.
data OmniManifestEntry = OmniManifestEntry
  { omeTarget :: OmniTarget
  , omeFileName :: FilePath
  , omeSize :: Int
  , omeSha256 :: String
  } deriving (Eq, Show)

-- | Build manifest entries for successfully emitted artifacts, carrying
-- the module along for file-name derivation. Sorts by file name so the
-- result is deterministic regardless of input order.
manifestEntriesFor :: MstgModule -> [(OmniTarget, B.ByteString)] -> [OmniManifestEntry]
manifestEntriesFor mm artifacts =
  sortBy (comparing omeFileName) (map toEntry artifacts)
  where
    toEntry (target, bytes) =
      OmniManifestEntry target (omniOutputFileName target mm) (B.length bytes) (sha256Hex bytes)

-- | Render manifest entries one per line as
-- @\<sha256hex\>  \<size\>  \<filename\>@ with a trailing newline.
renderOmniManifest :: [OmniManifestEntry] -> String
renderOmniManifest entries =
  unlines [omeSha256 entry ++ "  " ++ show (omeSize entry) ++ "  " ++ omeFileName entry | entry <- entries]

-- | JSON string escaping for manifest paths and names.
jsonEscape :: String -> String
jsonEscape input = escapeAll input ""
  where
    escapeAll :: String -> ShowS
    escapeAll [] = id
    escapeAll (c : rest) = escapeChar c . escapeAll rest
    escapeChar :: Char -> ShowS
    escapeChar c = case c of
      '"' -> showString "\\\""
      '\\' -> showString "\\\\"
      _ | ord c < 0x20 -> showString "\\u" . showString (hex4 (ord c))
        | otherwise -> showChar c
    hex4 :: Int -> String
    hex4 n = map hexDigit [shift4 n 12, shift4 n 8, shift4 n 4, n `mod` 16]
    hexDigit :: Int -> Char
    hexDigit d
      | d < 10 = toEnum (fromEnum '0' + d)
      | otherwise = toEnum (fromEnum 'a' + d - 10)
    shift4 :: Int -> Int -> Int
    shift4 v s = (v `div` (2 ^ s)) `mod` 16

-- | Render one manifest row with fixed key order: one
-- right-nested 'ShowS' pass. See Note [B3 Mstg Omni Perf].
renderManifestRow :: OmniManifestEntry -> String
renderManifestRow entry =
  ( showString "{\"path\":\""
      . showString (jsonEscape (omeFileName entry))
      . showString "\",\"sha256\":\""
      . showString (omeSha256 entry)
      . showString "\",\"size\":"
      . shows (omeSize entry)
      . showString "}"
  )
    ""

-- | Join rendered fragments with commas: one right-nested
-- 'ShowS' pass. See Note [B3 Mstg Omni Perf].
commaJoin :: [String] -> String
commaJoin fragments = joinWithComma fragments ""
  where
    joinWithComma [] = id
    joinWithComma [x] = showString x
    joinWithComma (x : rest) = showString x . showChar ',' . joinWithComma rest

-- | Deterministic JSON manifest: fixed key order, rows in the given
-- (file-name sorted) order. Carries the entry name, the @MstgOpt@
-- level, and the target-name list. The on-disk file appends one LF.
renderOmniManifestJson :: String -> Int -> [String] -> [OmniManifestEntry] -> String
renderOmniManifestJson entry level targetNames entries =
  ( showString "{\"entry\":\""
      . showString (jsonEscape entry)
      . showString "\",\"files\":["
      . showString (commaJoin (map renderManifestRow entries))
      . showString "],\"format\":\"ghc-mstg-omni-manifest-1\",\"optMstg\":\""
      . shows level
      . showString "\",\"targets\":["
      . showString (commaJoin (map quoteName targetNames))
      . showString "]}"
  )
    ""
  where
    quoteName name = "\"" ++ jsonEscape name ++ "\""

-- | Deterministic SHA-256 hex digest via 'MstgCasHasher' (Apple
-- CommonCrypto on Darwin, OpenSSL elsewhere, through FFI): the
-- repository forbids hand-written cryptography without explicit user
-- approval, so emission hashes through the OS library.
sha256Hex :: B.ByteString -> String
sha256Hex = hashToHex . hashRaw

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the manifest rendering paths with byte-identical
manifests and zero new flags (INV-QUAL-006):

* 'jsonEscape', 'commaJoin', 'renderManifestRow' and
  'renderOmniManifestJson' are single right-nested 'ShowS' passes
  (were left-associated @(++)@ chains and 'concatMap' over
  per-character strings).
* 'manifestEntriesFor' still sorts once by file name; only its
  rendering changed, so entry order and digests are untouched.
* 'normalizeHeapReps' and the entry-resolution helpers were already
  single-pass and are untouched.
-}
