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
  ) where

import Data.List (isSuffixOf)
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

-- | Identify the target from the invoked program name. Accepts an
-- optional @-prof@ ABI infix (used only to name the refusal bindist)
-- and an optional trailing @-ghc@. Returns 'Nothing' for unknown names.
--
-- See Note [B3 Mstg Omni Perf]: the lookup table is a hoisted CAF
-- (was rebuilt per call) and the @.exe@ suffix test is a single
-- 'isSuffixOf' scan plus one 'take' (was three whole-string
-- 'reverse' allocations).
targetFromProgramName :: String -> Maybe TargetTriple
targetFromProgramName prog = lookup (stripExeSuffix prog) programNameTable
  where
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
