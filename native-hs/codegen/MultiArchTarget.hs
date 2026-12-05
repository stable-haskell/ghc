-- SPDX-License-Identifier: Apache-2.0
-- | The six first-class direct-native cross-compilation targets of the
-- unified multi-architecture content-addressed compiler.
--
-- One 'MstgModule' feeds all six images: three ARM64 OS variants sharing
-- the 'FamArm64' instruction set ('darwin-arm64', 'linux-arm64',
-- 'win-arm64'), two x86-64 OS variants sharing 'FamX86_64'
-- ('linux-x86_64', 'win-amd64'), and one RISC-V 64 OS variant
-- ('linux-riscv64').
--
-- 'BackendPassEpoch' is the per-ISA code-generation epoch. Bumping one
-- family's epoch invalidates exactly that family's cached 'CodeAtom's
-- while every other family keeps serving '100%' CAS hits.
module MultiArchTarget
  ( ArchFamily (..)
  , MultiTarget (..)
  , BackendPassEpoch (..)
  , allTargets
  , targetName
  , parseTargets
  , targetFamily
  , targetCodeArch
  , codegenConfig
  , targetEpoch
  , familyEpoch
  , targetMapB3
  ) where

import CodeAtom (ArchABI (..))
import qualified Data.Map.Strict as Map
import Data.Word (Word32)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): this module is the
-- shared target index for the six direct-native lanes. 'parseTargets'
-- used to scan the six-element target list per parse; 'targetMapB3'
-- indexes names once in a strict 'Map.Map' so parsing is one O(log N)
-- lookup with byte-identical diagnostics (the same unknown-target
-- refusal, the same @"all"@ expansion).
-- See Note [B3 Codegen Atoms Perf].

-- | Instruction-set family of a target. Pure-instruction worker 'CodeAtom's
-- are shared across operating systems on the same family whenever the
-- syscall prelude ('codegenConfig') agrees.
data ArchFamily
  = FamArm64
  | FamX86_64
  | FamRv64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The six cross-compilation targets.
data MultiTarget
  = TgtDarwinArm64
  | TgtLinuxArm64
  | TgtWinArm64
  | TgtLinuxX86_64
  | TgtWinAmd64
  | TgtLinuxRv64
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Per-ISA backend pass epoch. Each family reads only its own lane, so a
-- 'Rv64' epoch bump leaves 'Arm64' and 'X86_64' cache keys untouched.
data BackendPassEpoch = BackendPassEpoch
  { epArm64 :: Word32
  , epX86_64 :: Word32
  , epRv64 :: Word32
  }
  deriving (Eq, Show)

-- | All six targets in emission order.
allTargets :: [MultiTarget]
allTargets = [minBound .. maxBound]

-- | Canonical triple spelling of a target.
targetName :: MultiTarget -> String
targetName TgtDarwinArm64 = "darwin-arm64"
targetName TgtLinuxArm64 = "linux-arm64"
targetName TgtWinArm64 = "win-arm64"
targetName TgtLinuxX86_64 = "linux-x86_64"
targetName TgtWinAmd64 = "win-amd64"
targetName TgtLinuxRv64 = "linux-riscv64"

-- | Name-to-target index, built once: O(log N) per parse.
-- See Note [B3 Codegen Atoms Perf].
targetMapB3 :: Map.Map String MultiTarget
targetMapB3 = Map.fromList [(targetName t, t) | t <- allTargets]

-- | Parse @--target@: one triple or @all@ for the whole matrix.
-- See Note [B3 Codegen Atoms Perf].
parseTargets :: String -> Either String [MultiTarget]
parseTargets "all" = Right allTargets
parseTargets name = case Map.lookup name targetMapB3 of
  Just t -> Right [t]
  Nothing -> Left ("unknown --target: " ++ name ++ " (want darwin-arm64|linux-arm64|win-arm64|linux-x86_64|win-amd64|linux-riscv64|all)")

-- | Instruction-set family of a target.
targetFamily :: MultiTarget -> ArchFamily
targetFamily TgtDarwinArm64 = FamArm64
targetFamily TgtLinuxArm64 = FamArm64
targetFamily TgtWinArm64 = FamArm64
targetFamily TgtLinuxX86_64 = FamX86_64
targetFamily TgtWinAmd64 = FamX86_64
targetFamily TgtLinuxRv64 = FamRv64

-- | 'ArchABI' fed to the per-ISA code generator. @win-arm64@ reuses the
-- @DarwinArm64@ prelude (so @darwin-arm64@ and @win-arm64@ share every
-- cached atom including the entry, and the PE32+ emitter's 'DarwinArm64'
-- gate is satisfied), while @linux-arm64@ shares only pure non-entry
-- workers cross-OS. Both x86-64 targets share the @LinuxX86_64@
-- generator. @linux-riscv64@ lowers through the separate 'Rv64Arch' code
-- generator and never consults this mapping (the 'LinuxX86_64'
-- placeholder keeps the function total).
targetCodeArch :: MultiTarget -> ArchABI
targetCodeArch TgtDarwinArm64 = DarwinArm64
targetCodeArch TgtLinuxArm64 = LinuxArm64
targetCodeArch TgtWinArm64 = DarwinArm64
targetCodeArch TgtLinuxX86_64 = LinuxX86_64
targetCodeArch TgtWinAmd64 = LinuxX86_64
targetCodeArch TgtLinuxRv64 = LinuxX86_64

-- | Code-generation configuration byte: targets sharing a byte emit
-- bit-identical atoms from identical sources (same syscall prelude and
-- frame layout), so their CAS entries -- including the entry SCC -- are
-- interchangeable. @darwin-arm64@ and @win-arm64@ share the Darwin
-- direct-SVC prelude; @linux-arm64@ stands alone with the Linux prelude.
codegenConfig :: MultiTarget -> Word32
codegenConfig TgtDarwinArm64 = 0
codegenConfig TgtLinuxArm64 = 1
codegenConfig TgtWinArm64 = 0
codegenConfig TgtLinuxX86_64 = 2
codegenConfig TgtWinAmd64 = 2
codegenConfig TgtLinuxRv64 = 3

-- | Epoch lane read by a target's cache keys.
targetEpoch :: BackendPassEpoch -> MultiTarget -> Word32
targetEpoch eps tgt = case targetFamily tgt of
  FamArm64 -> epArm64 eps
  FamX86_64 -> epX86_64 eps
  FamRv64 -> epRv64 eps

-- | Epoch lane read by a family's worker keys.
familyEpoch :: BackendPassEpoch -> ArchFamily -> Word32
familyEpoch eps FamArm64 = epArm64 eps
familyEpoch eps FamX86_64 = epX86_64 eps
familyEpoch eps FamRv64 = epRv64 eps
