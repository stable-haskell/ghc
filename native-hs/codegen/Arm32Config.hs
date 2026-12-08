-- SPDX-License-Identifier: Apache-2.0
-- | Phase 0: toolchain float-ABI\/FPU\/IDIV detection and override validation.
--
-- Fixes the swapped SOFT\/SOFTFP detection documented in the spec:
-- @-mfloat-abi=soft@ defines @__SOFTFP__@ while @-mfloat-abi=softfp@
-- defines @__ARM_FP@ (and neither @__SOFTFP__@ nor @__ARM_PCS_VFP@);
-- @__VFP_FP__@ only describes double word order and is present under all
-- three ABIs, so it must never imply FPU presence.
module Arm32Config
  ( FloatMode (..)
  , ArmISAExt (..)
  , ArmTarget (..)
  , CompilerMacros (..)
  , FloatAbiOverride (..)
  , FpuOverride (..)
  , IdvOverride (..)
  , detectFloatMode
  , detectDRegs
  , detectExts
  , detectTarget
  , targetFromArch
  , floatHeaderFlags
  , fpuDirective
  ) where

import qualified Data.Set as Set
import Data.Word (Word32)

-- Note [B3 Arch Elf Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 replaces quadratic list scans in the Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules with strict
-- indexed structures and single-pass folds, keeping every emitted byte
-- and every refusal diagnostic identical:
--
-- * @(++)@-accumulation becomes difference lists or @Builder@
--   single-pass framing;
-- * @nub@\/@elem@\/per-symbol @lookup@ scans become strict @Map@\/@Set@
--   indexes built once per emission;
-- * repeated section\/reloc traversals become one strict fold producing
--   every accumulator together.
--
-- Determinism is untouched: indexes only accelerate lookups, never
-- reorder output. In this module 'targetFromArch' builds one strict
-- extension 'Set' in a single pass instead of scanning the extension
-- list once per predicate. See Note [B3 Arch Elf Perf].

-- | Configured float ABI.
data FloatMode
  = FPHard -- ^ @-mfloat-abi=hard@: VFP regs, @Tag_ABI_VFP_args@
  | FPSoftFP -- ^ @-mfloat-abi=softfp@: VFP insns, integer calling convention
  | FPSoft -- ^ @-mfloat-abi=soft@: no VFP at all, @__aeabi_*@ libcalls
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | ARM ISA extensions relevant to codegen.
data ArmISAExt
  = VFPv2
  | VFPv3
  | VFPv3D16
  | NEON
  | IWMMX2
  | IDIV -- ^ SDIV\/UDIV in ARM state (Cortex-A7\/A15\/A17)
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | NCG view of the target, derived once per module.
data ArmTarget = ArmTarget
  { atFloat :: !FloatMode
  , atDRegs :: !Int -- ^ 0, 16 or 32
  , atIdiv :: !Bool
  , atMovwt :: !Bool -- ^ Always True on ARMv7-A
  } deriving (Eq, Ord, Show)

-- | Preprocessor macros reported by @ghc-toolchain@ for the C compiler.
data CompilerMacros = CompilerMacros
  { cmArmPcsVfp :: !Bool -- ^ @__ARM_PCS_VFP@
  , cmSoftfp :: !Bool -- ^ @__SOFTFP__@
  , cmArmFp :: !Bool -- ^ @__ARM_FP@
  , cmVfpFp :: !Bool -- ^ @__VFP_FP__@ (word order only: NOT FPU presence)
  , cmArmNeon :: !Bool -- ^ @__ARM_NEON@
  , cmArmFeatureIdiv :: !Bool -- ^ @__ARM_FEATURE_IDIV@
  , cmArmFpuD32 :: !Bool -- ^ D32 FPU macro (e.g. @__ARM_FPV5__@ class)
  } deriving (Eq, Ord, Show)

-- | Explicit @--arm-float-abi=@ override.
data FloatAbiOverride
  = NoFloatAbiOverride
  | ForceHard
  | ForceSoftFP
  | ForceSoft
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Explicit @--arm-fpu=@ override.
data FpuOverride
  = NoFpuOverride
  | ForceFpuNone
  | ForceFpuVfpv3D16
  | ForceFpuVfpv3
  | ForceFpuNeon
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Explicit @--arm-idiv@ \/ @--no-arm-idiv@ override.
data IdvOverride
  = NoIdivOverride
  | ForceIdiv
  | ForceNoIdiv
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Detect the float mode purely from compiler macros. This is the fixed
-- mapping: @__ARM_PCS_VFP@ means HARD; else @__ARM_FP@ means SOFTFP;
-- else SOFT (even when @__VFP_FP__@ is defined).
detectFloatMode :: CompilerMacros -> FloatMode
detectFloatMode cm
  | cmArmPcsVfp cm = FPHard
  | cmArmFp cm = FPSoftFP
  | otherwise = FPSoft

-- | Detect D-register count. Zero whenever no FPU is present, even if
-- @__VFP_FP__@ is defined. NEON or an explicit D32 macro means 32.
detectDRegs :: CompilerMacros -> Int
detectDRegs cm
  | not (cmArmFp cm) = 0
  | cmArmNeon cm || cmArmFpuD32 cm = 32
  | otherwise = 16

-- | Detect the extension set from macros.
detectExts :: CompilerMacros -> [ArmISAExt]
detectExts cm =
  concat
    [ [VFPv3D16 | cmArmFp cm && not (cmArmNeon cm) && not (cmArmFpuD32 cm)]
    , [VFPv3 | cmArmFp cm && (cmArmNeon cm || cmArmFpuD32 cm)]
    , [NEON | cmArmNeon cm]
    , [IDIV | cmArmFeatureIdiv cm]
    ]

-- | Detect the full target, applying explicit overrides. An override that
-- contradicts the compiler macros is a hard 'Left' error, never a warning.
detectTarget
  :: CompilerMacros
  -> FloatAbiOverride
  -> FpuOverride
  -> IdvOverride
  -> Either String ArmTarget
detectTarget cm fOver fpuOver idivOver = do
  let detected = detectFloatMode cm
  mode <- case fOver of
    NoFloatAbiOverride -> Right detected
    ForceHard ->
      if cmArmPcsVfp cm then Right FPHard
      else Left "contradictory --arm-float-abi=hard: __ARM_PCS_VFP not defined"
    ForceSoftFP ->
      if cmArmFp cm && not (cmArmPcsVfp cm) then Right FPSoftFP
      else Left "contradictory --arm-float-abi=softfp: __ARM_FP without __ARM_PCS_VFP not defined"
    ForceSoft ->
      if not (cmArmPcsVfp cm) then Right FPSoft
      else Left "contradictory --arm-float-abi=soft: __ARM_PCS_VFP is defined"
  dregs <- case fpuOver of
    NoFpuOverride -> Right (if mode == FPSoft then 0 else detectDRegs cm)
    ForceFpuNone ->
      if not (cmArmFp cm) || mode == FPSoft then Right 0
      else Left "contradictory --arm-fpu=none: __ARM_FP is defined"
    ForceFpuVfpv3D16 ->
      if cmArmFp cm then Right 16
      else Left "contradictory --arm-fpu=vfpv3-d16: __ARM_FP not defined"
    ForceFpuVfpv3 ->
      if cmArmFp cm && (cmArmNeon cm || cmArmFpuD32 cm) then Right 32
      else Left "contradictory --arm-fpu=vfpv3: no D32 macro defined"
    ForceFpuNeon ->
      if cmArmNeon cm then Right 32
      else Left "contradictory --arm-fpu=neon: __ARM_NEON not defined"
  let detectedIdiv = cmArmFeatureIdiv cm
  idiv <- case idivOver of
    NoIdivOverride -> Right detectedIdiv
    ForceIdiv ->
      if detectedIdiv then Right True
      else Left "contradictory --arm-idiv: __ARM_FEATURE_IDIV not defined"
    ForceNoIdiv ->
      if not detectedIdiv then Right False
      else Left "contradictory --no-arm-idiv: __ARM_FEATURE_IDIV is defined"
  Right (ArmTarget mode dregs idiv True)

-- | Rebuild the NCG target view from an 'ArchARM'-style triple
-- @(exts, abiTag)@ where @abiTag@ is 0=SOFT, 1=SOFTFP, 2=HARD.
targetFromArch :: [ArmISAExt] -> Int -> ArmTarget
targetFromArch exts abiTag =
  let extSet = Set.fromList exts
      has e = Set.member e extSet
      -- 'abiTag' is an unbounded 'Int' (0=SOFT, 1=SOFTFP, 2=HARD, and
      -- anything else a foreign triple may carry): the fallthrough
      -- names its binding instead of discarding it, so an unknown tag
      -- stays Soft (the safe default) without a silent wildcard.
      mode = case abiTag of
        2 -> FPHard
        1 -> FPSoftFP
        _other -> FPSoft
      dregs = case mode of
        FPSoft -> 0
        _ | has NEON || has VFPv3 -> 32
          | otherwise -> 16
  in ArmTarget mode dregs (has IDIV) True

-- | ELF header float-ABI flags for the target.
floatHeaderFlags :: ArmTarget -> Word32
-- | 'FloatMode' is matched per-head: both soft variants carry the
-- @EF_ARM_ABI_FLOAT_SOFT@ tag, so a new mode can never silently
-- inherit it.
floatHeaderFlags t = case atFloat t of
  FPHard -> 0x00000400 -- EF_ARM_ABI_FLOAT_HARD
  FPSoftFP -> 0x00000200 -- EF_ARM_ABI_FLOAT_SOFT
  FPSoft -> 0x00000200 -- EF_ARM_ABI_FLOAT_SOFT

-- | GNU as @.fpu@ directive for the target.
fpuDirective :: ArmTarget -> String
fpuDirective t = case atFloat t of
  FPSoft -> ".fpu softvfp"
  _ | atDRegs t >= 32 -> ".fpu neon"
    | otherwise -> ".fpu vfpv3-d16"
