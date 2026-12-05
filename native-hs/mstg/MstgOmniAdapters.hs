-- SPDX-License-Identifier: Apache-2.0
-- | Canonical entry convention for omni fan-out plus per-backend
-- adapter differences.
--
-- There is exactly ONE canonical 'MstgModule' entry convention:
--
-- * the @mstgTarget@ header tag ('mstgTargetHeaderTag') names the
--   intended target, and
-- * a top-level zero-argument @main@ binding ('mainWrapperName')
--   returning an @int@ exit code is the program entry point.
--
-- Every backend adapter below consumes that same module shape; the
-- per-backend notes ('adapterNotesFor') record how each artifact
-- format exposes the identical @main@ to its host (class method,
-- assembly entry, exported function, or native symbol), including the
-- module-name mapping each leg applies.
--
-- Genuine emission mapping (see 'MstgOmniTarget', pure and in memory,
-- no subprocesses):
--
-- * JVM jar: 'MstgToJvmClass' (@mstgToJvmProgram@ with the entry name
--   and zero baked arguments, then @jvmAssembleJar@). The module maps
--   to one @bridge\/\<Sanitized\>@ class ('jvmMainClassName'); the
--   generated static @main@ prints the integer result and the jar
--   manifest records it as @Main-Class@. Entry bindings that take
--   arguments are refused by the arity gate.
-- * CIL dll: 'MstgToCilDll' (@mstgToDll@: JSTG lowering, deterministic
--   emission, then verification). The assembly name is
--   'bridgeAssemblyName' (dots mapped to underscores); the CLI entry
--   is the lowered assembly\'s entry point.
-- * WasmGC: 'MstgToWasmGc' (@compileModule@ under 'wasmGcProfile')
--   with the entry closure identity (exported as @main@), then
--   'WasmGcBinaryWriter' (@writeWasm@). No start section is required;
--   the host calls @main@ and reads the exit code.
-- * LLVM bitcode: the module is bridged back to a JSTG document
--   ('MstgBridge' @toJstgDoc@), lowered with @lowerDocWith (Just
--   entry)@ under the fat-slot layout, and serialized with
--   'LlvmBitcodeWriter' (@encodeModule@). The entry binding becomes
--   the @i32 \@main@ C entry point when present.
-- * Darwin arm64 Mach-O: atoms via 'MstgToArm64Atoms'
--   (@compileMstgModuleWithEntry@, @main@-else-first), reachable
--   subset via @linkReachable@, executable via 'MachOWriter'
--   (@emitMachOWithGot@). The linker-visible entry is @_main@
--   ('nativeEntryFor'); the code-directory identity is the MSTG
--   module name.
-- * Linux arm64 ELF: the same atoms, emitted as an ELF64 PIE via
--   'ElfWriter' (@emitElfWithGot@ with @ElfPie@\/@ElfAarch64@); the
--   linker-visible entry is @main@.
-- * Linux x86-64 ELF: atoms via 'MstgToX86_64Atoms'
--   (@compileX86ModuleWithEntry@, @main@-else-first), ELF64 PIE via
--   'X86_64ImageEmit' (@emitX86Elf@, two-pass GOT resolution); entry
--   @main@.
-- * Linux rv64 ELF: atoms via 'MstgToRv64Atoms'
--   (@compileRv64ModuleWithEntry@, @main@-else-first, no second
--   'MstgOpt' pass), ELF64 PIE via 'Rv64ElfEmit' (@emitRv64Elf@);
--   entry @main@.
module MstgOmniAdapters
  ( mstgTargetHeaderTag
  , mainWrapperName
  , canonicalEntryNotes
  , adapterNotesFor
  , allAdapterNotes
  , hasMainWrapper
  , ensureMainWrapper
  , withTargetTag
  , withCanonicalEntry
  , canonicalEntryReport
  ) where

import Jstg.Json (JVal (..))
import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  )
import MstgOmniTarget (OmniTarget (..), allOmniTargets, omniTargetName)

-- | Header key naming the intended omni target. Carried twice: in the
-- 'mstgTarget' field and as a @mstgTarget@ entry of 'mstgHeader' so
-- downstream tools can read it without parsing the record.
mstgTargetHeaderTag :: String
mstgTargetHeaderTag = "mstgTarget"

-- | Canonical top-level entry binding: zero arguments, @int@ result.
mainWrapperName :: String
mainWrapperName = "main"

-- | The single canonical entry convention, as human-readable notes.
canonicalEntryNotes :: String
canonicalEntryNotes =
  unlines
    [ "Canonical omni entry convention (all backends):"
    , "1. mstgTarget names the intended target (e.g. jvm-jar)."
    , "2. mstgHeader carries (mstgTarget, JStr <target>) alongside it."
    , "3. Exactly one top-level zero-argument binding named main"
    , "   returns an int exit code (0 success, nonzero failure)."
    , "4. The main binding is SingleEntry/singleton: evaluated at most"
    , "   once, with no free variables and no arguments."
    , "5. Backend adapters only re-expose this main to their host;"
    , "   they never invent a second entry point."
    ]

-- | How one backend exposes the canonical @main@ to its host,
-- including the module-name mapping its leg applies.
adapterNotesFor :: OmniTarget -> String
adapterNotesFor target = case target of
  OmniJvmJar ->
    "JVM jar (MstgToJvmClass mstgToJvmProgram + JarWriter jvmAssembleJar): "
      ++ "module maps to one bridge/<Sanitized>Main class; the generated "
      ++ "static void main calls the zero-arg int main with no baked "
      ++ "arguments, prints the result, and the jar manifest sets "
      ++ "Main-Class. Entry bindings that take arguments are refused "
      ++ "by the arity gate."
  OmniCilDll ->
    "CIL dll (MstgToCilDll mstgToDll: lower, emit, verify): assembly "
      ++ "name is bridgeAssemblyName (dots to underscores); the CLI "
      ++ "entry is the lowered assembly entry point wrapping the "
      ++ "zero-arg int main."
  OmniWasmGc ->
    "WasmGC (MstgToWasmGc compileModule under wasmGcProfile + "
      ++ "WasmGcBinaryWriter writeWasm): the entry closure identity "
      ++ "(main, else the first top-level closure) is exported as func "
      ++ "main; no start section is required, the host calls main and "
      ++ "reads the exit code."
  OmniLlvmBc ->
    "LLVM bitcode (MstgBridge toJstgDoc + MstgToLlvmBitcode lowerDocWith "
      ++ "under InfoFatSlot + LlvmBitcodeWriter encodeModule): the "
      ++ "module travels as one JSTG document and the entry binding "
      ++ "(main, else the first top-level binder) becomes the i32 @main "
      ++ "C entry point when present."
  OmniDarwinArm64 ->
    "Darwin arm64 Mach-O (MstgToArm64Atoms compileMstgModuleWithEntry + "
      ++ "CodeAtom linkReachable + MachOWriter emitMachOWithGot): entry "
      ++ "is main, else the first top-level function; the linker-visible "
      ++ "symbol is _main and the code-directory identity is the MSTG "
      ++ "module name; returns the int exit code in x0."
  OmniLinuxArm64 ->
    "Linux arm64 ELF (MstgToArm64Atoms compileMstgModuleWithEntry + "
      ++ "CodeAtom linkReachable + ElfWriter emitElfWithGot ElfPie "
      ++ "ElfAarch64): entry main called by crt (which provides _start); "
      ++ "returns the int exit code in x0."
  OmniLinuxX86_64 ->
    "Linux x86-64 ELF (MstgToX86_64Atoms compileX86ModuleWithEntry + "
      ++ "X86_64ImageEmit emitX86Elf with two-pass GOT resolution): "
      ++ "entry main called by crt (which provides _start); returns the "
      ++ "int exit code in eax."
  OmniLinuxRv64 ->
    "Linux rv64 ELF (MstgToRv64Atoms compileRv64ModuleWith Nothing, "
      ++ "main-else-first, + Rv64ElfEmit emitRv64Elf): entry main called "
      ++ "by crt (which provides _start); returns the int exit code in "
      ++ "a0. GP relaxation is a linker detail."

-- | Every target paired with its adapter note, in canonical order.
allAdapterNotes :: [(OmniTarget, String)]
allAdapterNotes = [(target, adapterNotesFor target) | target <- allOmniTargets]

-- | True when the module already binds a top-level zero-argument
-- @main@ (any right-hand side shape counts; the wrapper check is
-- structural, not semantic).
hasMainWrapper :: MstgModule -> Bool
hasMainWrapper mm = any itemHasMain (mstgItems mm)
  where
    itemHasMain (MBindGroup _ binds) = any bindIsMain binds
    itemHasMain (MStringItem _ _) = False
    bindIsMain (MstgBind binder _) = miName (binderIdent binder) == mainWrapperName

-- | Add the canonical zero-argument int @main@ (constant @0@) when the
-- module has no top-level @main@ yet; return the module unchanged
-- otherwise. The wrapper is @single-entry@\/@singleton@ with no free
-- variables, so it is inert for modules that ignore it.
ensureMainWrapper :: MstgModule -> MstgModule
ensureMainWrapper mm
  | hasMainWrapper mm = mm
  | otherwise = mm {mstgItems = mstgItems mm ++ [MBindGroup False [mainBindFor mm]]}

-- | The canonical zero-argument int @main@ binding (constant @0@)
-- for one module: the unit\/module-qualified @main@ ident plus the
-- @single-entry@\/@singleton@ closure. Shared by
-- 'ensureMainWrapper' and 'withCanonicalEntry' so both stamp the
-- identical wrapper.
mainBindFor :: MstgModule -> MstgBind
mainBindFor mm = MstgBind mainBinder mainRhs
  where
    mainBinder =
      MstgBinder
        { binderIdent =
            MstgIdent
              { miUnit = Just (mstgUnit mm)
              , miModule = Just (mstgName mm)
              , miNamespace = "v"
              , miName = mainWrapperName
              , miParent = Nothing
              , miOrdinal = Nothing
              }
        , binderReps = [MstgRep "int"]
        , binderExported = Just True
        }
    mainRhs =
      MClosure
        { rhsUpdate = "single-entry"
        , rhsCcs = "singleton"
        , rhsFree = []
        , rhsArgs = []
        , rhsBody = MLit (NumberLit "int" "0")
        , rhsTypeReps = Just [MstgRep "int"]
        , rhsDeadEnd = Nothing
        }

-- | Stamp the canonical target tag: set 'mstgTarget' and upsert the
-- @mstgTarget@ header entry to @JStr \<target\>@.
withTargetTag :: OmniTarget -> MstgModule -> MstgModule
withTargetTag target mm =
  mm {mstgTarget = name, mstgHeader = (mstgTargetHeaderTag, JStr name) : rest}
  where
    name = omniTargetName target
    rest = filter (\(key, _) -> key /= mstgTargetHeaderTag) (mstgHeader mm)

-- | Stamp the target tag and the @main@ wrapper in one fused pass:
-- exactly @withTargetTag target (ensureMainWrapper mm)@. The tag
-- upsert and the wrapper touch disjoint fields, so the fused record
-- update is byte-identical to the composition while traversing the
-- module record once. See Note [B3 Mstg Omni Perf].
withCanonicalEntry :: OmniTarget -> MstgModule -> MstgModule
withCanonicalEntry target mm =
  (withTargetTag target mm)
    { mstgItems = stampedItems
    }
  where
    stampedItems
      | hasMainWrapper mm = mstgItems mm
      | otherwise = mstgItems mm ++ [MBindGroup False [mainBindFor mm]]

-- | Structural report on the canonical convention: the @mstgTarget@
-- field, its header entry, and the @main@ binding. Empty means clean.
canonicalEntryReport :: MstgModule -> [String]
canonicalEntryReport mm = fieldProblems ++ headerProblems ++ entryProblems
  where
    fieldProblems
      | null (mstgTarget mm) = ["mstgTarget field is empty"]
      | otherwise = []
    headerProblems =
      case lookup mstgTargetHeaderTag (mstgHeader mm) of
        Nothing -> ["mstgHeader lacks the mstgTarget tag"]
        Just (JStr tag)
          | tag == mstgTarget mm -> []
          | otherwise -> ["mstgHeader tag " ++ show tag ++ " disagrees with mstgTarget " ++ show (mstgTarget mm)]
        Just _ -> ["mstgHeader mstgTarget tag is not a string"]
    entryProblems
      | hasMainWrapper mm = []
      | otherwise = ["no top-level zero-arg main binding"]

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the adapter stamping paths with byte-identical
conventions and zero new flags (INV-QUAL-006):

* 'withCanonicalEntry' fuses the tag upsert and the @main@ wrapper
  into one record update (was @withTargetTag target
  (ensureMainWrapper mm)@: two whole-module traversals composed).
  The two stamp disjoint fields, so the fused result is identical.
* 'mainBindFor' shares the single wrapper construction between
  both stamping paths.
* 'hasMainWrapper', 'withTargetTag' and 'canonicalEntryReport'
  were already single-pass ('any', one 'filter', one 'lookup' plus
  small constant fragments) and are untouched; the per-backend
  'adapterNotesFor' notes are O(1) constants.
-}
