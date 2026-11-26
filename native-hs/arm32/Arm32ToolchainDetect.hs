-- SPDX-License-Identifier: Apache-2.0
-- | Pure ARM32 toolchain feature detection from compiler predefined macros.
--
-- The detection input is the macro map obtained from @cc -dM -E@ (see
-- 'macrosFromDefineLines'): presence of a macro in the map means the
-- compiler defines it; the mapped value is the macro body, if any.
--
-- Detection rules (fixed mapping):
--
-- * Float ABI: @__ARM_PCS_VFP@ means 'ArmHard'; otherwise @__ARM_FP@
--   means 'ArmSoftFp'; otherwise 'ArmSoft'. @-mfloat-abi=soft@ defines
--   @__SOFTFP__@ without @__ARM_FP@, while @-mfloat-abi=softfp@ defines
--   @__ARM_FP@ (with neither @__SOFTFP__@ nor @__ARM_PCS_VFP@).
--   @__VFP_FP__@ only describes double word order and is defined under
--   all three ABIs, so it must never imply FPU presence.
-- * FPU: no @__ARM_FP@ (and no @__ARM_NEON@/@__ARM_FPREG@ witness) means
--   no FPU. @__ARM_NEON@ implies VFPv3 plus NEON. Otherwise the D32
--   witness macros select VFPv3, and the remainder is VFPv3-D16.
-- * IDIV: @__ARM_FEATURE_IDIV@ means hardware SDIV\/UDIV in ARM state.
--
-- An explicit override contradicting the detected toolchain is a hard
-- 'Left' error, never a silent downgrade (see 'applyArmOverrides').
module Arm32ToolchainDetect
  ( ArmFloatAbi (..)
  , ArmFpuExt (..)
  , ArmTarget (..)
  , ArmFloatAbiOverride (..)
  , ArmFpuOverride (..)
  , ArmIdivOverride (..)
  , macrosFromDefineLines
  , detectArmFloatAbi
  , detectArmFpu
  , detectArmDRegs
  , detectArmIdiv
  , detectArmTarget
  , parseArmFloatAbi
  , parseArmFpu
  , applyArmOverrides
  ) where

import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

-- | Configured float ABI.
data ArmFloatAbi
  = ArmHard -- ^ @-mfloat-abi=hard@: VFP registers for argument passing.
  | ArmSoftFp -- ^ @-mfloat-abi=softfp@: VFP instructions, integer calling convention.
  | ArmSoft -- ^ @-mfloat-abi=soft@: no VFP at all, @__aeabi_*@ libcalls.
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | FPU extensions relevant to ARM32 codegen.
data ArmFpuExt
  = ArmVFPv3D16 -- ^ VFPv3 with 16 double registers.
  | ArmVFPv3 -- ^ VFPv3 with 32 double registers.
  | ArmNeon -- ^ Advanced SIMD (implies VFPv3).
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Detected ARM32 target view.
data ArmTarget = ArmTarget
  { atFloatAbi :: !ArmFloatAbi
  , atFpu :: ![ArmFpuExt]
  , atDRegs :: !Int -- ^ 0, 16 or 32 D registers.
  , atIdiv :: !Bool -- ^ Hardware SDIV\/UDIV in ARM state.
  } deriving (Eq, Show)

-- | Explicit @--arm-float-abi=@ override.
data ArmFloatAbiOverride
  = NoFloatAbiOverride
  | ForceFloatAbi ArmFloatAbi
  deriving (Eq, Show)

-- | Explicit @--arm-fpu=@ override.
data ArmFpuOverride
  = NoFpuOverride
  | ForceFpu [ArmFpuExt]
  deriving (Eq, Show)

-- | Explicit @--arm-idiv@ \/ @--no-arm-idiv@ override.
data ArmIdivOverride
  = NoIdivOverride
  | ForceIdiv
  | ForceNoIdiv
  deriving (Eq, Show)

-- | Build a macro map from @cc -dM -E@ output lines of the form
-- @#define NAME BODY@ or @#define NAME@. Non-define lines are ignored.
macrosFromDefineLines :: [String] -> Map String String
macrosFromDefineLines = Map.fromList . foldr collect []
  where
    collect :: String -> [(String, String)] -> [(String, String)]
    collect line acc = case words line of
      ("#define" : name : rest) -> (name, unwords rest) : acc
      _ -> acc

-- | True when the macro is defined (present in the map).
defined :: Map String String -> String -> Bool
defined macros name = Map.member name macros

-- | D32 witness macros: a 32-double-register FPU without NEON.
d32Witnesses :: [String]
d32Witnesses =
  [ "__ARM_FPV4__"
  , "__ARM_FPV5__"
  , "__ARM_VFPV4__"
  ]

-- | Macros witnessing some hardware FPU, even without @__ARM_FP@.
fpuWitnesses :: [String]
fpuWitnesses = "__ARM_NEON" : "__ARM_FPREG" : d32Witnesses

-- | Detect the float ABI purely from the macro map.
detectArmFloatAbi :: Map String String -> ArmFloatAbi
detectArmFloatAbi macros
  | macros `defined` "__ARM_PCS_VFP" = ArmHard
  | macros `defined` "__ARM_FP" = ArmSoftFp
  | any (defined macros) fpuWitnesses = ArmSoftFp
  | otherwise = ArmSoft

-- | Detect the FPU extension set purely from the macro map.
detectArmFpu :: Map String String -> [ArmFpuExt]
detectArmFpu macros
  | macros `defined` "__ARM_NEON" = [ArmNeon, ArmVFPv3]
  | not (any (defined macros) ("__ARM_FP" : fpuWitnesses)) = []
  | any (defined macros) d32Witnesses = [ArmVFPv3]
  | otherwise = [ArmVFPv3D16]

-- | Detect the D-register count: 0 without an FPU, 32 for NEON or a
-- D32 witness, otherwise 16.
detectArmDRegs :: Map String String -> Int
detectArmDRegs macros = case detectArmFpu macros of
  [] -> 0
  exts
    | ArmNeon `elem` exts || ArmVFPv3 `elem` exts -> 32
    | otherwise -> 16

-- | Detect hardware integer divide support.
detectArmIdiv :: Map String String -> Bool
detectArmIdiv macros = macros `defined` "__ARM_FEATURE_IDIV"

-- | Detect the full target view from the macro map.
detectArmTarget :: Map String String -> ArmTarget
detectArmTarget macros = ArmTarget
  { atFloatAbi = detectArmFloatAbi macros
  , atFpu = detectArmFpu macros
  , atDRegs = detectArmDRegs macros
  , atIdiv = detectArmIdiv macros
  }

-- | Parse a @--arm-float-abi=@ value: @hard@, @softfp@ or @soft@.
parseArmFloatAbi :: String -> Either String ArmFloatAbi
parseArmFloatAbi s = case s of
  "hard" -> Right ArmHard
  "softfp" -> Right ArmSoftFp
  "soft" -> Right ArmSoft
  _ -> Left ("unknown --arm-float-abi=" ++ show s ++ ", expected hard|softfp|soft")

-- | Parse a @--arm-fpu=@ value: @none@, @vfpv3@, @vfpv3-d16@ or @neon@.
parseArmFpu :: String -> Either String [ArmFpuExt]
parseArmFpu s = case s of
  "none" -> Right []
  "vfpv3-d16" -> Right [ArmVFPv3D16]
  "vfpv3" -> Right [ArmVFPv3]
  "neon" -> Right [ArmNeon, ArmVFPv3]
  _ -> Left ("unknown --arm-fpu=" ++ show s ++ ", expected none|vfpv3|vfpv3-d16|neon")

-- | Detect the target and apply explicit overrides. An override that
-- contradicts the toolchain macros is a hard 'Left' error.
applyArmOverrides
  :: Map String String
  -> ArmFloatAbiOverride
  -> ArmFpuOverride
  -> ArmIdivOverride
  -> Either String ArmTarget
applyArmOverrides macros abiOv fpuOv idivOv = do
  let detected = detectArmTarget macros
  abi <- checkAbi (atFloatAbi detected) abiOv
  fpu <- checkFpu (atFpu detected) fpuOv
  idiv <- checkIdiv (atIdiv detected) idivOv
  return detected { atFloatAbi = abi, atFpu = fpu, atDRegs = dRegsFor fpu, atIdiv = idiv }
  where
    checkAbi :: ArmFloatAbi -> ArmFloatAbiOverride -> Either String ArmFloatAbi
    checkAbi det NoFloatAbiOverride = Right det
    checkAbi det (ForceFloatAbi want)
      | want == det = Right det
      | otherwise = Left
          ( "contradiction: --arm-float-abi=" ++ show want
            ++ " but toolchain macros detect " ++ show det
          )

    checkFpu :: [ArmFpuExt] -> ArmFpuOverride -> Either String [ArmFpuExt]
    checkFpu det NoFpuOverride = Right det
    checkFpu det (ForceFpu want)
      | sort want == sort det = Right det
      | otherwise = Left
          ( "contradiction: --arm-fpu=" ++ show want
            ++ " but toolchain macros detect " ++ show det
          )

    checkIdiv :: Bool -> ArmIdivOverride -> Either String Bool
    checkIdiv det NoIdivOverride = Right det
    checkIdiv det ForceIdiv
      | det = Right det
      | otherwise = Left
          "contradiction: --arm-idiv but toolchain macros lack __ARM_FEATURE_IDIV"
    checkIdiv det ForceNoIdiv
      | not det = Right det
      | otherwise = Left
          "contradiction: --no-arm-idiv but toolchain macros define __ARM_FEATURE_IDIV"

    dRegsFor :: [ArmFpuExt] -> Int
    dRegsFor [] = 0
    dRegsFor exts
      | ArmNeon `elem` exts || ArmVFPv3 `elem` exts = 32
      | otherwise = 16
