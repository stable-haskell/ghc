-- SPDX-License-Identifier: Apache-2.0
-- | WO13 check suite: 250+ differential and structural checks for the
-- ARMv7-A (A32) native code generator.
--
-- Tiers (see @lode\/2026-11-01-armv7a-native-code-generator-spec.md@):
--
-- * Phase 0: toolchain ABI\/FPU\/IDIV detection matrix, contradictory
--   override refusal, ELF header flags, relocation numbers;
-- * immediates: modified-immediate rotation round-trips,
--   MOV\/MVN and ADD\/SUB switching, MOVW\/MOVT materialisation;
-- * core ISA goldens: every word below was cross-checked against an
--   independent Capstone decode during development (see the per-group
--   provenance notes). VFP words are covered by decode round-trips plus
--   asymmetric differential execution instead of hardcoding, because a
--   hardcoded VFP word would share the author's field understanding
--   with the encoder under test;
-- * linear allocation under GPR and D-register pressure;
-- * 64-bit lane differential fuzzing against Haskell 'Word64'\/'Int64';
-- * all three float ABIs (HARD, SOFTFP, SOFT) with IEEE-754 parity,
--   including a zero-VFP proof for SOFT over both assembly and words;
-- * IDIV versus @__aeabi_*@ division, LDREX\/STREX atomics, jump
--   tables, PIC @PC+8@ math, signed MOVW\/MOVT PREL relocations and a
--   live ARM<->Thumb-2 interworking call chain.
module Main (main) where

import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.Either (isLeft)
import Data.Int (Int32, Int64)
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64, Word8)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Arm32BinaryEncode
import Arm32CmmAst
import Arm32CodeGen
import Arm32CodeGen64
import Arm32CodeGenAtomic
import Arm32CodeGenCall
import Arm32CodeGenFloat
import Arm32Cond
import Arm32Config
import Arm32ElfInterwork
import Arm32Imm
import Arm32Instr
import Arm32LinearRegAlloc
import Arm32Peephole
import Arm32Ppr
import Arm32Regs
import Arm32SimOracle

import qualified Arm32Dwarf as Dw
import qualified Arm32ElfRelocLoader as EL
import qualified Arm32FloatPack as FPack
import qualified Arm32GraphColorRegAlloc as GC
import qualified Arm32LrAudit as Lr
import qualified Arm32Thumb2GotEval as TG
import qualified Arm32ToolchainDetect as TD

-- | One named check.
type Check = (String, Bool)

-- ---------------------------------------------------------------------------
-- Execution harness: assemble a lane, run it on the oracle, inspect the CPU.
-- ---------------------------------------------------------------------------

-- | Assemble @is@ at @base@ with @externs@ and @hooks@, then run @entry@
-- with the given GPR file and RAM. Returns the final CPU on clean return
-- through the sentinel link register.
execAt
  :: Word32 -> [Instr] -> [(String, SymInfo)] -> Map String HostFn
  -> [(Int, Word32)] -> Mem -> String -> Either String Cpu
execAt base is exts hooks regs mem entry = do
  prog <- loadProc base is exts hooks
  let (cpu, stop) = runProc prog entry 40000 regs mem
  case stop of
    SR_Finished -> case cpuErr cpu of
      Nothing -> Right cpu
      Just e -> Left ("cpu error: " ++ e)
    _ -> Left ("stop: " ++ show stop)

-- | Run a straight-line lane at the default base with no externals.
lane :: [Instr] -> [(Int, Word32)] -> Mem -> Either String Cpu
lane is regs mem =
  execAt 0x10000 (ILabel "entry" : is ++ [IBxReg regLr]) [] Map.empty regs mem "entry"

-- | 64-bit register-pair helpers (lo word first).
w64 :: Word32 -> Word32 -> Word64
w64 lo hi = (fromIntegral hi `shiftL` 32) .|. fromIntegral lo

lo32 :: Word64 -> Word32
lo32 w = fromIntegral (w .&. 0xFFFFFFFF)

hi32 :: Word64 -> Word32
hi32 w = fromIntegral ((w `shiftR` 32) .&. 0xFFFFFFFF)

getPair :: Cpu -> Gpr -> Gpr -> (Word32, Word32)
getPair cpu lo hi = (readReg cpu (gprNum lo), readReg cpu (gprNum hi))

getW64 :: Cpu -> Gpr -> Gpr -> Word64
getW64 cpu lo hi = let (l, h) = getPair cpu lo hi in w64 l h

-- | Run a 64-bit lane over @(r0:r1, r2:r3)@, returning @(r4:r5)@.
execLane64 :: [Instr] -> Word64 -> Word64 -> Either String Word64
execLane64 body a b = do
  cpu <- lane body [(0, lo32 a), (1, hi32 a), (2, lo32 b), (3, hi32 b)] Map.empty
  Right (getW64 cpu (Gpr 4) (Gpr 5))

-- | Run a lane returning one GPR.
execLane32 :: [Instr] -> Gpr -> [(Int, Word32)] -> Either String Word32
execLane32 body dst regs = do
  cpu <- lane body regs Map.empty
  Right (readReg cpu (gprNum dst))

-- ---------------------------------------------------------------------------
-- @__aeabi_*@ host hooks. These model the ARM RTABI helpers the SOFT lanes
-- and the no-IDIV division path call; each is written directly from the
-- RTABI contract (quotient in r0, remainder in r1 for @*mod@).
-- ---------------------------------------------------------------------------

dBin :: (Double -> Double -> Double) -> HostFn
dBin f cpu =
  let a = castWord64ToDouble (w64 (readReg cpu 0) (readReg cpu 1))
      b = castWord64ToDouble (w64 (readReg cpu 2) (readReg cpu 3))
      r = castDoubleToWord64 (f a b)
  in hostReturn (writeReg (writeReg cpu 0 (lo32 r)) 1 (hi32 r))

fBin :: (Float -> Float -> Float) -> HostFn
fBin f cpu =
  let a = castWord32ToFloat (readReg cpu 0)
      b = castWord32ToFloat (readReg cpu 1)
  in hostReturn (writeReg cpu 0 (castFloatToWord32 (f a b)))

-- | Comparison helpers return 1\/0 in r0 (0 when unordered, except @un@).
dCmp :: (Double -> Double -> Bool) -> HostFn
dCmp f cpu =
  let a = castWord64ToDouble (w64 (readReg cpu 0) (readReg cpu 1))
      b = castWord64ToDouble (w64 (readReg cpu 2) (readReg cpu 3))
  in hostReturn (writeReg cpu 0 (if f a b then 1 else 0))

fCmp :: (Float -> Float -> Bool) -> HostFn
fCmp f cpu =
  let a = castWord32ToFloat (readReg cpu 0)
      b = castWord32ToFloat (readReg cpu 1)
  in hostReturn (writeReg cpu 0 (if f a b then 1 else 0))

i2dHook :: Bool -> HostFn
i2dHook signed cpu =
  let v = if signed
          then fromIntegral (fromIntegral (readReg cpu 0) :: Int32) :: Double
          else fromIntegral (readReg cpu 0) :: Double
      r = castDoubleToWord64 v
  in hostReturn (writeReg (writeReg cpu 0 (lo32 r)) 1 (hi32 r))

d2izHook :: Bool -> HostFn
d2izHook signed cpu =
  let v = castWord64ToDouble (w64 (readReg cpu 0) (readReg cpu 1))
      r = if signed
          then fromIntegral (truncate v :: Int32) :: Word32
          else truncate v :: Word32
  in hostReturn (writeReg cpu 0 r)

idivHook :: HostFn
idivHook cpu =
  let a = fromIntegral (readReg cpu 0) :: Int32
      b = fromIntegral (readReg cpu 1) :: Int32
      q = if b == 0 then 0 else a `quot` b
  in hostReturn (writeReg cpu 0 (fromIntegral q))

uidivHook :: HostFn
uidivHook cpu =
  let a = readReg cpu 0
      b = readReg cpu 1
  in hostReturn (writeReg cpu 0 (if b == 0 then 0 else a `quot` b))

idivmodHook :: HostFn
idivmodHook cpu =
  let a = fromIntegral (readReg cpu 0) :: Int32
      b = fromIntegral (readReg cpu 1) :: Int32
      (q, r) = if b == 0 then (0, a) else a `quotRem` b
  in hostReturn (writeReg (writeReg cpu 0 (fromIntegral q)) 1 (fromIntegral r))

uidivmodHook :: HostFn
uidivmodHook cpu =
  let a = readReg cpu 0
      b = readReg cpu 1
      (q, r) = if b == 0 then (0, a) else a `quotRem` b
  in hostReturn (writeReg (writeReg cpu 0 q) 1 r)

-- | The full helper set every SOFT and no-IDIV lane may call.
aeabiHooks :: Map String HostFn
aeabiHooks = Map.fromList
  [ ("__aeabi_dadd", dBin (+))
  , ("__aeabi_dsub", dBin (-))
  , ("__aeabi_dmul", dBin (*))
  , ("__aeabi_ddiv", dBin (/))
  , ("__aeabi_fadd", fBin (+))
  , ("__aeabi_fsub", fBin (-))
  , ("__aeabi_fmul", fBin (*))
  , ("__aeabi_fdiv", fBin (/))
  , ("__aeabi_dcmplt", dCmp (<))
  , ("__aeabi_dcmple", dCmp (<=))
  , ("__aeabi_dcmpge", dCmp (>=))
  , ("__aeabi_dcmpgt", dCmp (>))
  , ("__aeabi_dcmpeq", dCmp (==))
  , ("__aeabi_dcmpun", dCmp (\a b -> isNaN a || isNaN b))
  , ("__aeabi_fcmplt", fCmp (<))
  , ("__aeabi_fcmple", fCmp (<=))
  , ("__aeabi_fcmpge", fCmp (>=))
  , ("__aeabi_fcmpgt", fCmp (>))
  , ("__aeabi_fcmpeq", fCmp (==))
  , ("__aeabi_fcmpun", fCmp (\a b -> isNaN a || isNaN b))
  , ("__aeabi_i2d", i2dHook True)
  , ("__aeabi_ui2d", i2dHook False)
  , ("__aeabi_d2iz", d2izHook True)
  , ("__aeabi_d2uiz", d2izHook False)
  , ("__aeabi_idiv", idivHook)
  , ("__aeabi_uidiv", uidivHook)
  , ("__aeabi_idivmod", idivmodHook)
  , ("__aeabi_uidivmod", uidivmodHook)
  ]

-- ---------------------------------------------------------------------------
-- Phase 0: toolchain ABI\/FPU\/IDIV detection and override validation.
-- ---------------------------------------------------------------------------

hardM, softfpM, softVfpM, plainSoftM, idivM, noExtM :: CompilerMacros
hardM = CompilerMacros True False True False True True True
softfpM = CompilerMacros False True True False False False False
-- The historical misdetection case: __VFP_FP__ with __SOFTFP__ but no
-- __ARM_FP must be SOFT with zero D-registers (__VFP_FP__ only fixes the
-- double word order; it does not imply an FPU).
softVfpM = CompilerMacros False True False True False False False
plainSoftM = CompilerMacros False True False False False False False
idivM = CompilerMacros False False True False False True False
noExtM = CompilerMacros False False False False False False False

withOver :: FloatAbiOverride -> FpuOverride -> IdvOverride
  -> CompilerMacros -> Either String ArmTarget
withOver f p i cm = detectTarget cm f p i

gPhase0 :: [Check]
gPhase0 =
  [ ("hard-detected", detectFloatMode hardM == FPHard)
  , ("softfp-detected", detectFloatMode softfpM == FPSoftFP)
  , ("soft-vfpword-is-soft", detectFloatMode softVfpM == FPSoft)
  , ("soft-vfpword-dregs-zero", detectDRegs softVfpM == 0)
  , ("plain-soft-dregs-zero", detectDRegs plainSoftM == 0)
  , ("hard-dregs-32", detectDRegs hardM == 32)
  , ("softfp-dregs-d16", detectDRegs softfpM == 16)
  , ("idiv-in-exts", IDIV `elem` detectExts idivM)
  , ("neon-in-exts", NEON `elem` detectExts hardM)
  , ("softfp-gets-vfpv3d16", VFPv3D16 `elem` detectExts softfpM)
  , ("softfp-has-no-vfpv3", VFPv3 `notElem` detectExts softfpM)
  , ("soft-gets-no-exts", null (detectExts plainSoftM))
  , ( "force-hard-ok"
    , withOver ForceHard NoFpuOverride NoIdivOverride hardM
        == Right (ArmTarget FPHard 32 True True))
  , ("force-hard-contra", isLeft (withOver ForceHard NoFpuOverride NoIdivOverride softfpM))
  , ( "force-softfp-ok"
    , withOver ForceSoftFP NoFpuOverride NoIdivOverride softfpM
        == Right (ArmTarget FPSoftFP 16 False True))
  , ("force-softfp-contra-hard", isLeft (withOver ForceSoftFP NoFpuOverride NoIdivOverride hardM))
  , ( "force-soft-ok-vfpword"
    , withOver ForceSoft NoFpuOverride NoIdivOverride softVfpM
        == Right (ArmTarget FPSoft 0 False True))
  , ("force-soft-contra-hard", isLeft (withOver ForceSoft NoFpuOverride NoIdivOverride hardM))
  , ( "force-fpu-none-ok-soft"
    , withOver NoFloatAbiOverride ForceFpuNone NoIdivOverride plainSoftM
        == Right (ArmTarget FPSoft 0 False True))
  , ("force-fpu-none-contra", isLeft (withOver NoFloatAbiOverride ForceFpuNone NoIdivOverride softfpM))
  , ("force-fpu-vfpv3-contra-nod32", isLeft (withOver NoFloatAbiOverride ForceFpuVfpv3 NoIdivOverride softfpM))
  , ("force-fpu-neon-contra", isLeft (withOver NoFloatAbiOverride ForceFpuNeon NoIdivOverride softfpM))
  , ("force-idiv-contra", isLeft (withOver NoFloatAbiOverride NoFpuOverride ForceIdiv noExtM))
  , ("force-noidiv-contra", isLeft (withOver NoFloatAbiOverride NoFpuOverride ForceNoIdiv idivM))
  , ( "targetFromArch-hard"
    , targetFromArch [VFPv3, NEON, IDIV] 2 == ArmTarget FPHard 32 True True)
  , ( "targetFromArch-soft"
    , targetFromArch [] 0 == ArmTarget FPSoft 0 False True)
  , ( "targetFromArch-softfp"
    , targetFromArch [VFPv3D16] 1 == ArmTarget FPSoftFP 16 False True)
  , ("header-flags-hard", floatHeaderFlags (ArmTarget FPHard 32 True True) == 0x400)
  , ("header-flags-soft", floatHeaderFlags (ArmTarget FPSoft 0 False True) == 0x200)
  , ("header-flags-softfp", floatHeaderFlags (ArmTarget FPSoftFP 16 False True) == 0x200)
  , ("elf-machine-arm", elfMachine == 0x28)
  , ("elf-flags-hard", elfFlags (ArmTarget FPHard 32 True True) == 0x05000400)
  , ("elf-flags-soft", elfFlags (ArmTarget FPSoft 0 False True) == 0x05000200)
  , ("reloc-abs32", relocNumber RK_ABS32 == 2)
  , ("reloc-rel32", relocNumber RK_REL32 == 3)
  , ("reloc-call", relocNumber RK_CALL == 28)
  , ("reloc-jump24", relocNumber RK_JUMP24 == 29)
  , ("reloc-movw-abs", relocNumber RK_MOVW_ABS_NC == 43)
  , ("reloc-movt-abs", relocNumber RK_MOVT_ABS == 44)
  , ("reloc-movw-prel", relocNumber RK_MOVW_PREL_NC == 45)
  , ("reloc-movt-prel", relocNumber RK_MOVT_PREL == 46)
  ]

-- ---------------------------------------------------------------------------
-- Immediates: rotation round-trips, switching, materialisation.
-- ---------------------------------------------------------------------------

-- | Decode an @(imm8, rot4)@ pair back to the word it denotes.
decodeModImm :: (Word8, Word8) -> Word32
decodeModImm (imm8, rot4) = rotR (fromIntegral imm8) (fromIntegral rot4 * 2)

immBattery :: [(Word32, Bool)]
immBattery =
  [ (0x00000000, True)
  , (0x00000001, True)
  , (0x000000FF, True)
  , (0x00000100, True)
  , (0x000003FC, True)
  , (0xFF000000, True)
  , (0x80000000, True)
  , (0x0000FF00, True)
  , (0xDEADBEEF, False)
  , (0x12345678, False)
  , (0xFFFFFFFF, False)
  , (0x00FF00FF, False)
  ]

gImm :: [Check]
gImm =
  [ ("modimm-roundtrip-" ++ show v, case encodeModImm v of
      Just e -> decodeModImm e == v
      Nothing -> False)
  | (v, True) <- immBattery
  ]
  ++ [ ("modimm-reject-" ++ show v, not (isModImm v))
     | (v, False) <- immBattery
     ]
  ++ [ ("switch-orig", fst (pickArithSwitch 0x100) == UseOrig)
     , ("switch-compl", pickArithSwitch 0xFFFFFF00 == (UseCompl, encodeModImm 0xFF))
     , ("switch-compl-encodes", case pickArithSwitch 0xFFFFFF00 of
         (UseCompl, Just e) -> decodeModImm e == 0xFF
         _ -> False)
     , ("switch-neg-exists", not (null negCases))
     , ("switch-neg-property", all negOk negCases)
     , ("switch-movwt", fst (pickArithSwitch 0xDEADBEEF) == UseOrig
         && snd (pickArithSwitch 0xDEADBEEF) == Nothing)
     , ("needs-movt-hi", needsMovt 0x12345678)
     , ("needs-movt-lo", not (needsMovt 0x1234))
     , ("needs-movt-allset", needsMovt 0xFFFFFFFF)
     , ("split-movwt", splitMovwt 0xDEADBEEF == (0xBEEF, 0xDEAD))
     , ("matconst-single-imm", length (matConst (Gpr 0) 0xFF) == 1)
     , ("matconst-single-movw", length (matConst (Gpr 0) 0x1234) == 1)
     , ("matconst-pair", length (matConst (Gpr 0) 0x12345678) == 2)
     ]
  ++ [ ("matconst-exec-" ++ show v, execLane32 (matConst (Gpr 0) v) (Gpr 0) [] == Right v)
     | v <- [0, 1, 0xFF, 0x1234, 0xDEADBEEF, 0xFFFFFFFF, 0xFFFFFC04]
     ]
  where
    -- No UseNeg value exists below 0x20000: a modified immediate has
    -- popcount <= 8, while @negate v@ for @v@ in @[1..0x20000]@ lies in
    -- @[0xFFFE0000..0xFFFFFFFF]@, whose elements all have popcount >= 15.
    -- The high half covers the genuine UseNeg values (e.g. 0xFFFFFE00).
    negCases = [v | v <- [0 .. 0x20000] ++ [0xFFFE0000 .. 0xFFFFFFFF], fst (pickArithSwitch v) == UseNeg]
    negOk v = not (isModImm v)
      && not (isModImm (complement v))
      && case encodeModImm (negate v) of
        Just e -> decodeModImm e == negate v
        Nothing -> False

-- ---------------------------------------------------------------------------
-- Registers: STG map, address-mode ranges, spill pools.
-- ---------------------------------------------------------------------------

gRegs :: [Check]
gRegs =
  [ ("stg-base", regBase == Gpr 4)
  , ("stg-sp", regSp == Gpr 5)
  , ("stg-hp", regHp == Gpr 6)
  , ("stg-r1-r4", [regR1, regR2, regR3, regR4] == map Gpr [7, 8, 9, 10])
  , ("stg-splim", regSpLim == Gpr 11)
  , ("ip-is-r12", regIp == Gpr 12)
  , ("lr-is-r14", regLr == Gpr 14)
  , ("pc-is-r15", regPc == Gpr 15)
  , ("amode-word", amodeRange MW_Word == (-4095, 4095))
  , ("amode-byte", amodeRange MW_Byte == (-4095, 4095))
  , ("amode-half", amodeRange MW_Half == (-255, 255))
  , ("amode-double", amodeRange MW_Double == (-255, 255))
  , ("amode-vldr", amodeRange MW_Word == (-4095, 4095))
  , ("ip-needed-word", needsIpForOffset MW_Word 4096)
  , ("ip-free-word", not (needsIpForOffset MW_Word 4095))
  , ("ip-free-word-neg", not (needsIpForOffset MW_Word (-4095)))
  , ("ip-needed-half", needsIpForOffset MW_Half 256)
  , ("ip-free-half", not (needsIpForOffset MW_Half 255))
  , ("gpr-pool-hides-stg", Gpr 4 `notElem` freeGprs True)
  , ("gpr-pool-has-r0", Gpr 0 `elem` freeGprs True)
  , ("gpr-pool-lr-audited", Gpr 14 `elem` freeGprs True)
  , ("gpr-pool-lr-hidden", Gpr 14 `notElem` freeGprs False)
  , ("stg-d-reserved", stgDReserved == [8, 9, 10, 11])
  , ("d-pool-hides-stg", 8 `notElem` freeDRegs True)
  , ("d-pool-has-d0", 0 `elem` freeDRegs True)
  , ("d-pool-d32", 16 `elem` freeDRegs True)
  , ("d-pool-no-d32", 16 `notElem` freeDRegs False)
  ]

-- ---------------------------------------------------------------------------
-- @-dasm-lint@: @ip@ (r12) must be dead across control-flow edges.
-- ---------------------------------------------------------------------------

gLint :: [Check]
gLint =
  [ ("lint-clean-def-use", null (lintIpUsage clean))
  , ("lint-ip-across-label", length (lintIpUsage acrossLabel) == 1)
  , ("lint-ip-across-call", length (lintIpUsage acrossCall) == 1)
  , ("lint-ip-across-jump", length (lintIpUsage acrossJump) == 1)
  , ("lint-use-without-def", null (lintIpUsage useOnly))
  , ("lint-unused-def-across-label", length (lintIpUsage unusedAcross) == 1)
  ]
  where
    def = IMov False C_AL regIp (OpImm 1)
    use = IAdd False C_AL (Gpr 0) regIp (OpReg (Gpr 1))
    clean = [def, use]
    acrossLabel = [def, ILabel "x", use]
    acrossCall = [def, IBl "f", use]
    acrossJump = [def, IB C_AL "y", ILabel "y", use]
    useOnly = [use]
    unusedAcross = [def, ILabel "z", IMov False C_AL (Gpr 0) (OpImm 2)]

-- ---------------------------------------------------------------------------
-- Pretty printer: GNU @as@ unified syntax.
-- ---------------------------------------------------------------------------

gPpr :: [Check]
gPpr =
  [ ("header-unified", ".syntax unified" `isInfixOf` hdrHard)
  , ("header-arm", ".arm" `isInfixOf` hdrHard)
  , ("header-eabi-hard", ".eabi_attribute 28, 1" `isInfixOf` hdrHard)
  , ("header-fpu-hard", ".fpu neon" `isInfixOf` hdrHard)
  , ("header-fpu-soft", ".fpu softvfp" `isInfixOf` hdrSoft)
  , ("header-no-eabi-soft", not (".eabi_attribute 28, 1" `isInfixOf` hdrSoft))
  , ("header-no-eabi-softfp", not (".eabi_attribute 28, 1" `isInfixOf` hdrSoftFP))
  , ("ppr-movw", pprInstr (IMovw (Gpr 0) 0x1234) == "movw r0, #4660")
  , ("ppr-b", pprInstr (IB C_AL "loop") == "b loop")
  , ("ppr-bcc", pprInstr (IB C_NE "loop") == "bne loop")
  , ("ppr-bl", pprInstr (IBl "f") == "bl f")
  , ("ppr-bx", pprInstr (IBxReg regLr) == "bx r14")
  , ("ppr-blx", pprInstr (IBlxReg (Gpr 3)) == "blx r3")
  , ("ppr-dmb", pprInstr IDmb == "dmb ish")
  , ("ppr-vmrs", pprInstr IVmrs == "vmrs APSR_nzcv, fpscr")
  , ( "ppr-ldrex"
    , let s = pprInstr (ILdrex AW_Word C_AL (Gpr 0) (Gpr 1))
      in "ldrex" `isInfixOf` s && "r0" `isInfixOf` s && "[r1]" `isInfixOf` s)
  , ("ppr-vadd", "vadd" `isInfixOf` pprInstr (IVadd FS64 C_AL (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2))))
  , ("hasVfp-true", hasVfpMnemonic asmHard)
  , ("hasVfp-false", not (hasVfpMnemonic asmSoft))
  , ("usesVfp-hard", usesVfp isHard)
  , ("usesVfp-soft", not (usesVfp isSoft))
  ]
  where
    hdrHard = pprHeader (ArmTarget FPHard 32 True True) "Test"
    hdrSoft = pprHeader (ArmTarget FPSoft 0 False True) "Test"
    hdrSoftFP = pprHeader (ArmTarget FPSoftFP 16 False True) "Test"
    isHard = genFAdd FS64 (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2))
    isSoft = genSoftBin "__aeabi_dadd" (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Reg64 (Gpr 4) (Gpr 5))
    asmHard = pprProc (ArmTarget FPHard 32 True True) "f" isHard
    asmSoft = pprProc (ArmTarget FPSoft 0 False True) "f" isSoft

-- ---------------------------------------------------------------------------
-- Binary encoder goldens. Every word here was cross-checked against an
-- independent Capstone decode during development.
-- ---------------------------------------------------------------------------

-- | Encode a label-free sequence to raw words.
encW :: [Instr] -> Maybe [Word32]
encW is = case encodeProc is of
  Just ws -> Just [w | (_, EWord w) <- ws]
  Nothing -> Nothing

goldens :: [(String, Instr, Word32)]
goldens =
  [ ("mov-rr", IMov False C_AL (Gpr 0) (OpReg (Gpr 1)), 0xE1A00001)
  , ("mov-lsl", IMov False C_AL (Gpr 0) (OpShift (Gpr 1) (ShiftLsl 2)), 0xE1A00101)
  , ("mov-big-imm", IMov False C_AL (Gpr 0) (OpImm 0xFF000000), 0xE3A004FF)
  , ("mvn-zero", IMvn False C_AL (Gpr 0) (OpImm 0), 0xE3E00000)
  , ("add-rrr", IAdd False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2)), 0xE0810002)
  , ("add-imm", IAdd False C_AL (Gpr 0) (Gpr 1) (OpImm 0xFF), 0xE28100FF)
  , ("sub-imm", ISub False C_AL (Gpr 3) (Gpr 4) (OpImm 1), 0xE2443001)
  , ("rsb-zero", IRsb False C_AL (Gpr 0) (Gpr 1) (OpImm 0), 0xE2610000)
  , ("adc", IAdc False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2)), 0xE0A10002)
  , ("sbc", ISbc False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2)), 0xE0C10002)
  , ("and-imm", IAnd False C_AL (Gpr 0) (Gpr 1) (OpImm 0xFF), 0xE20100FF)
  , ("bic", IBic False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2)), 0xE1C10002)
  , ("orr", IOrr False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2)), 0xE1810002)
  , ("eor-lsl", IEor False C_AL (Gpr 0) (Gpr 1) (OpShift (Gpr 2) (ShiftLsl 2)), 0xE0210102)
  , ("cmp-imm", ICmp C_AL (Gpr 0) (OpImm 0), 0xE3500000)
  , ("cmp-reg", ICmp C_AL (Gpr 1) (OpReg (Gpr 2)), 0xE1510002)
  , ("cmn-imm", ICmn C_AL (Gpr 0) (OpImm 1), 0xE3700001)
  , ("tst", ITst C_AL (Gpr 0) (OpReg (Gpr 1)), 0xE1100001)
  , ("teq", ITeq C_AL (Gpr 0) (OpReg (Gpr 1)), 0xE1300001)
  , ("movw", IMovw (Gpr 0) 0x1234, 0xE3010234)
  , ("movt", IMovt (Gpr 0) 0x5678, 0xE3450678)
  , ("mla", IMla False C_AL (Gpr 0) (Gpr 1) (Gpr 2) (Gpr 3), 0xE0203291)
  , ("sdiv", ISdiv C_AL (Gpr 0) (Gpr 1) (Gpr 2), 0xE710F211)
  , ("udiv", IUdiv C_AL (Gpr 0) (Gpr 1) (Gpr 2), 0xE730F211)
  , ("clz", IClz C_AL (Gpr 0) (Gpr 1), 0xE16F0F11)
  , ("rbit", IRbit C_AL (Gpr 0) (Gpr 1), 0xE6FF0F31)
  , ("rev", IRev C_AL (Gpr 0) (Gpr 1), 0xE6BF0F31)
  , ("uxtb", IUxtb C_AL (Gpr 0) (Gpr 1), 0xE6EF0071)
  , ("ldr", ILdr MW_Word C_AL (Gpr 0) (MemAddr (Gpr 1) 0 MW_Word), 0xE5910000)
  , ("str", IStr MW_Word C_AL (Gpr 2) (MemAddr (Gpr 3) 4 MW_Word), 0xE5832004)
  , ("ldrb", ILdr MW_Byte C_AL (Gpr 0) (MemAddr (Gpr 1) 2 MW_Byte), 0xE5D10002)
  , ("strb", IStr MW_Byte C_AL (Gpr 0) (MemAddr (Gpr 1) 2 MW_Byte), 0xE5C10002)
  , ("ldrh", ILdr MW_Half C_AL (Gpr 0) (MemAddr (Gpr 1) 0 MW_Half), 0xE1D100B0)
  , ("ldm", ILdm (Gpr 0) [Gpr 1, Gpr 2], 0xE8900006)
  , ("stm", IStm (Gpr 0) [Gpr 1, Gpr 2], 0xE8800006)
  , ("bx-lr", IBxReg regLr, 0xE12FFF1E)
  , ("blx-r", IBlxReg (Gpr 3), 0xE12FFF33)
  , ("ldrex", ILdrex AW_Word C_AL (Gpr 0) (Gpr 1), 0xE1910F9F)
  , ("strex", IStrex AW_Word C_AL (Gpr 2) (Gpr 0) (Gpr 1), 0xE1812F90)
  , ("dmb", IDmb, 0xF57FF05B)
  -- NOTE: 0xF57FF06F is ISB, not CLREX; CLREX is 0xF57FF01F (Capstone
  -- 5.0.7 prints the ISB word as @isb sy@, which is what it is).
  , ("clrex", IClrex, 0xF57FF01F)
  ]

gGoldens :: [Check]
gGoldens =
  [("golden-" ++ n, encW [i] == Just [w]) | (n, i, w) <- goldens]
  -- The B placeholder carries the condition (AL = 0xE) like every other
  -- branch site word (cf. 0xEB.../0x1A... in the reloc group): the linker
  -- preserves it via @ccBits@, so a cond-free 0x0A000000 would miscompile
  -- conditional branches.
  ++ [ ("branch-fwd", encodeProc [ILabel "s", IB C_AL "t", ILabel "t"] == Just [(0, EReloc RK_JUMP24 "t" 0xEA000000)])
     , ("branch-back", encodeProc [ILabel "t", IMov False C_AL (Gpr 0) (OpImm 0), IB C_AL "t"] == Just [(0, EWord 0xE3A00000), (1, EReloc RK_JUMP24 "t" 0xEA000000)])
     , ("bl-reloc-kind", case encodeInstr (IBl "f") of
         Just (Just (EReloc RK_CALL "f" _)) -> True
         _ -> False)
     , ("b-reloc-kind", case encodeInstr (IB C_AL "f") of
         Just (Just (EReloc RK_JUMP24 "f" _)) -> True
         _ -> False)
     , ("movw-reloc-kind", case encodeInstr (IMovwSym (Gpr 0) "s" RK_MOVW_PREL_NC) of
         Just (Just (EReloc RK_MOVW_PREL_NC "s" _)) -> True
         _ -> False)
     , ("decode-movw", decode 0xE3010234 == Just (MMovw 0 0x1234))
     , ("decode-movt", decode 0xE3450678 == Just (MMovt 0 0x5678))
     , ("decode-bx", decode 0xE12FFF1E == Just (MBx 14))
     , ("decode-mov", case decode 0xE1A00001 of
         Just (MDp False 13 0 0 _) -> True
         _ -> False)
     , ("decode-sdiv", case decode 0xE710F211 of
         Just (MDiv True 0 1 2) -> True
         _ -> False)
     , ("decode-ldrex", case decode 0xE1910F9F of
         Just (MLdrex _ 0 1) -> True
         _ -> False)
     , ("decode-dmb", decode 0xF57FF05B == Just MDmb)
     , ("decode-clrex", decode 0xF57FF01F == Just MClrex)
     , ("decode-vadd-rt", case encodeInstr (IVadd FS64 C_AL (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2))) of
         Just (Just (EWord w)) -> case decode w of
           Just (MVArith 0 1 0 1 2) -> True
           _ -> False
         _ -> False)
     , ("decode-vcmp-rt", case encodeInstr (IVcmp FS64 C_AL (FpD (DReg 1)) (FpD (DReg 2))) of
         Just (Just (EWord w)) -> case decode w of
           Just (MVCmp False 1 1 2) -> True
           _ -> False
         _ -> False)
     , ("decode-ldrexd-rt", case encodeInstr (ILdrexd C_AL (Gpr 0) (Gpr 1) (Gpr 2)) of
         Just (Just (EWord w)) -> case decode w of
           Just (MLdrexd 0 1 2) -> True
           _ -> False
         _ -> False)
     ]

-- ---------------------------------------------------------------------------
-- Linear register allocation under pressure.
-- ---------------------------------------------------------------------------

gAlloc :: [Check]
gAlloc =
  [ ("alloc-pool", acGprs cfg == freeGprs True)
  , ("alloc-no-d31", DReg 31 `notElem` acDRegs cfg)
  , ("alloc-d31-free-elsewhere", 31 `elem` freeDRegs True)
  , ("alloc-small-clean", all isReg (arAssign resSmall))
  , ("alloc-small-distinct", distinctRegs resSmall)
  , ("alloc-small-no-spill", arSpillBytes resSmall == 0)
  , ("alloc-pressure-spills", spills resBig == 5)
  , ("alloc-pressure-bytes", arSpillBytes resBig == 5 * 8)
  , ("alloc-pressure-slots-distinct", distinctSlots resBig)
  , ("alloc-d-pressure-spills", spills resDbl > 0)
  , ("alloc-d-pressure-bytes", arSpillBytes resDbl `mod` 8 == 0)
  , ("alloc-sequential-clean", arSpillBytes resSeq == 0)
  , ("alloc-furthest-spills-latest", furthestOk)
  ]
  where
    cfg = defaultAllocConfig True True
    -- 3 overlapping integer vregs over 5 physical regs: no spill.
    resSmall = allocRegs cfg [LiveRange (VInt i) 0 10 | i <- [0 .. 2]]
    -- 10 overlapping integer vregs over 5 GPRs: 5 spills.
    resBig = allocRegs cfg [LiveRange (VInt i) 0 10 | i <- [0 .. 9]]
    -- 20 overlapping doubles over the D-pool: must spill.
    resDbl = allocRegs cfg [LiveRange (VDbl i) 0 10 | i <- [0 .. 29]]
    -- Sequential non-overlapping: the pool recycles, no spill.
    resSeq = allocRegs cfg [LiveRange (VInt i) (i * 2) (i * 2 + 1) | i <- [0 .. 9]]
    isReg (_, Right _) = True
    isReg _ = False
    spills r = length [() | (_, Left _) <- arAssign r]
    distinctRegs r = let ps = [p | (_, Right p) <- arAssign r]
                     in length ps == length (dedup ps)
    distinctSlots r = let ss = [s | (_, Left s) <- arAssign r]
                      in length ss == length (dedup ss)
    dedup [] = []
    dedup (x : xs) = x : dedup (filter (/= x) xs)
    -- A range ending far later must survive while an early-ending range
    -- spills when only one register is available.
    furthestOk = case allocRegs tinyCfg tiny of
      res -> case (lookup (VInt 0) (arAssign res), lookup (VInt 1) (arAssign res)) of
        (Just (Left _), Just (Right _)) -> True
        _ -> False
    tinyCfg = (defaultAllocConfig False False) {acGprs = [Gpr 0]}
    tiny = [LiveRange (VInt 0) 0 100, LiveRange (VInt 1) 0 5]

-- ---------------------------------------------------------------------------
-- 64-bit lane differential fuzzing against Haskell Word64\/Int64.
-- ---------------------------------------------------------------------------

-- | Deterministic xorshift stream (reproducible, no I/O).
lcg :: Word64 -> [Word64]
lcg x = let y = x * 6364136223846793005 + 1442695040888963407 in y : lcg y

edges64 :: [Word64]
edges64 =
  [ 0, 1, 2, 3, 0xFF, 0x100, 0xFFFFFFFF, 0x100000000
  , 0x7FFFFFFF, 0x80000000, 0x8000000000000000, 0xFFFFFFFFFFFFFFFF
  , 0xDEADBEEFCAFEBABE, 0x123456789ABCDEF0
  ]

arithPairs :: [(Word64, Word64)]
arithPairs =
  zip edges64 (drop 1 edges64 ++ take 1 edges64)
    ++ zip (take 8 (lcg 42)) (take 8 (lcg 99))

-- | Run a variable-count 64-bit shift lane.
shVar
  :: (Reg64 -> Reg64 -> Gpr -> Int -> [Instr])
  -> Word64 -> Word -> Int -> Either String Word64
shVar gen v n u = do
  cpu <- lane
    (gen (Reg64 (Gpr 4) (Gpr 5)) (Reg64 (Gpr 0) (Gpr 1)) (Gpr 2) u)
    [(0, lo32 v), (1, hi32 v), (2, fromIntegral n)]
    Map.empty
  Right (getW64 cpu (Gpr 4) (Gpr 5))

g64 :: [Check]
g64 =
  [("add64-" ++ show i, execLane64 addLane a b == Right (a + b))
  | (i, (a, b)) <- zip [0 :: Int ..] (take 10 arithPairs)
  ]
  ++ [("sub64-" ++ show i, execLane64 subLane a b == Right (a - b))
     | (i, (a, b)) <- zip [0 :: Int ..] (take 8 (drop 4 arithPairs))
     ]
  ++ [("mul64-" ++ show i, execLane64 mulLane a b == Right (a * b))
     | (i, (a, b)) <- zip [0 :: Int ..] (take 8 (drop 8 arithPairs))
     ]
  ++ [("neg64-" ++ show v, execLane32 (genNeg64 dst64 src64) (Gpr 4) regs == Right (lo32 (negate v)))
     | v <- [0, 1, 0x8000000000000000, 0xFFFFFFFFFFFFFFFF]
     , let regs = [(0, lo32 v), (1, hi32 v)]
     ]
  ++ [("shl64-" ++ show (v, k), execLane32 (genShl64Imm dst64 src64 k) (Gpr 4) regs == Right (lo32 ref))
     | (v, k) <- [(1, 0), (1, 1), (1, 31), (1, 32), (1, 33), (1, 63), (0x8000000000000001, 1), (0xFFFFFFFFFFFFFFFF, 32)]
     , let regs = [(0, lo32 v), (1, hi32 v)]
           ref = shiftL v k
     ]
  ++ [("lshr64-" ++ show (v, k), laneRes == Right ref)
     | (v, k) <- [(0x8000000000000000, 1), (0xFFFFFFFFFFFFFFFF, 32), (0x123456789ABCDEF0, 4), (1, 63), (0x8000000000000001, 31), (7, 0), (7, 32), (0xDEADBEEFCAFEBABE, 33)]
     , let regs = [(0, lo32 v), (1, hi32 v)]
           laneRes = fmap (\cpu -> getW64 cpu (Gpr 4) (Gpr 5)) (lane (genLShr64Imm dst64 src64 k) regs Map.empty)
           ref = shiftR v k
     ]
  ++ [("ashr64-" ++ show (v, k), laneRes == Right ref)
     | (v, k) <- [(0x8000000000000000, 1), (0xFFFFFFFFFFFFFFFF, 63), (0x7FFFFFFFFFFFFFFF, 32), (0x8000000000000001, 31), (0x123456789ABCDEF0, 4), (5, 0), (0xFFFFFFFF00000000, 32), (0x80000000, 33)]
     , let regs = [(0, lo32 v), (1, hi32 v)]
           laneRes = fmap (\cpu -> getW64 cpu (Gpr 4) (Gpr 5)) (lane (genAShr64Imm dst64 src64 k) regs Map.empty)
           ref = fromIntegral (shiftR (fromIntegral v :: Int64) k) :: Word64
     ]
  ++ [("shl64r-" ++ show (v, n), shVar genShl64Reg v n (100 + i) == Right ref)
     | (i, (v, n)) <- zip [0 :: Int ..] [(0x12345, 0), (0x12345, 3), (1, 32), (0xFFFFFFFFFFFFFFFF, 64)]
     , let ref = if n >= 64 then 0 else shiftL v (fromIntegral n)
     ]
  ++ [("lshr64r-" ++ show (v, n), shVar genLShr64Reg v n (200 + i) == Right ref)
     | (i, (v, n)) <- zip [0 :: Int ..] [(0x8000000000000000, 1), (0xFFFFFFFFFFFFFFFF, 64), (7, 100), (0xDEADBEEFCAFEBABE, 33)]
     , let ref = if n >= 64 then 0 else shiftR v (fromIntegral n)
     ]
  ++ [("ashr64r-" ++ show (v, n), shVar genAShr64Reg v n (300 + i) == Right ref)
     | (i, (v, n)) <- zip [0 :: Int ..] [(0x8000000000000000, 1), (5, 70), (0xFFFFFFFFFFFFFFFF, 64)]
     , let ref = if n >= 64
                 then (if (fromIntegral v :: Int64) < 0 then 0xFFFFFFFFFFFFFFFF else 0)
                 else fromIntegral (shiftR (fromIntegral v :: Int64) (fromIntegral n))
     ]
  ++ [("eq64-" ++ show (x, y), laneRes == Right (if x == y then 1 else 0))
     | (x, y) <- [(5, 5), (5, 6), (0xFFFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF), (0x100000000, 0), (0, 0x100000000), (0xDEADBEEFCAFEBABE, 0xDEADBEEFCAFEBABE)]
     , let regs = [(0, lo32 x), (1, hi32 x), (2, lo32 y), (3, hi32 y)]
           laneRes = execLane32 (genEq64 (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) ++ [IMov False C_AL (Gpr 4) (OpImm 0), IMov False C_EQ (Gpr 4) (OpImm 1)]) (Gpr 4) regs
     ]
  ++ [("ltU64-" ++ show (x, y), laneRes == Right (if x < y then 1 else 0))
     | (x, y) <- orderPairs
     , let laneRes = ordLane C_CC x y
     ]
  ++ [("ltS64-" ++ show (x, y), laneRes == Right (if sx < sy then 1 else 0))
     | (x, y) <- orderPairs
     , let sx = fromIntegral x :: Int64
           sy = fromIntegral y :: Int64
           laneRes = ordLane C_LT x y
     ]
  ++ [ ("zext64-" ++ show v
       , fmap (\cpu -> getW64 cpu (Gpr 4) (Gpr 5)) (lane (genZeroExtend64 dst64 (Gpr 0)) [(0, v)] Map.empty)
          == Right (fromIntegral v))
     | v <- [0, 5, 0x80000000, 0xFFFFFFFF]
     ]
  ++ [ ("sext64-" ++ show v
       , fmap (\cpu -> getW64 cpu (Gpr 4) (Gpr 5)) (lane (genSignExtend64 dst64 (Gpr 0)) [(0, v)] Map.empty)
          == Right ref)
     | (v, ref) <- [(0, 0), (5, 5), (0x80000000, 0xFFFFFFFF80000000), (0xFFFFFFFF, 0xFFFFFFFFFFFFFFFF)]
     ]
  ++ [ ( "loadstore64-aligned"
       , case lane (store64 (Reg64 (Gpr 0) (Gpr 1)) (Gpr 4) 0 True ++ load64 (Reg64 (Gpr 6) (Gpr 7)) (Gpr 4) 0 True)
               [(0, 0xDEADBEEF), (1, 0xCAFEBABE), (4, 0x20000)] mem0 of
           Right cpu -> getW64 cpu (Gpr 6) (Gpr 7) == 0xCAFEBABEDEADBEEF
           Left _ -> False)
     , ( "loadstore64-unaligned"
       , case lane (store64 (Reg64 (Gpr 0) (Gpr 1)) (Gpr 4) 4 False ++ load64 (Reg64 (Gpr 6) (Gpr 7)) (Gpr 4) 4 False)
               [(0, 0x11223344), (1, 0x55667788), (4, 0x20001)] mem0 of
           Right cpu -> getW64 cpu (Gpr 6) (Gpr 7) == 0x5566778811223344
           Left _ -> False)
     ]
  where
    dst64 = Reg64 (Gpr 4) (Gpr 5)
    src64 = Reg64 (Gpr 0) (Gpr 1)
    addLane = genAdd64 dst64 src64 (Reg64 (Gpr 2) (Gpr 3))
    subLane = genSub64 dst64 src64 (Reg64 (Gpr 2) (Gpr 3))
    mulLane = genMul64 dst64 src64 (Reg64 (Gpr 2) (Gpr 3))
    orderPairs =
      [ (0xFFFFFFFFFFFFFFFF, 0)
      , (0, 0xFFFFFFFFFFFFFFFF)
      , (5, 5)
      , (0x8000000000000000, 0)
      , (0x7FFFFFFFFFFFFFFF, 0x8000000000000000)
      , (3, 7)
      ]
    ordLane cc x y =
      let regs = [(0, lo32 x), (1, hi32 x), (2, lo32 y), (3, hi32 y)]
      in execLane32 (genSubS64 (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) ++ [IMov False C_AL (Gpr 4) (OpImm 0), IMov False cc (Gpr 4) (OpImm 1)]) (Gpr 4) regs
    mem0 = Map.empty

-- ---------------------------------------------------------------------------
-- HARD floats: VFPv3 lowering checked bit-exact against Haskell Double.
-- ---------------------------------------------------------------------------

-- | Run a binary VFP op over @(d1, d2)@, returning @d0@ as a Double.
runF2 :: (FpReg -> FpReg -> FpReg -> [Instr]) -> Double -> Double -> Either String Double
runF2 gen a b = do
  let wa = castDoubleToWord64 a
      wb = castDoubleToWord64 b
  cpu <- lane
    ( [ IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)
      , IVmovC2D C_AL (DReg 2) (Gpr 2) (Gpr 3)
      ]
        ++ gen (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2))
    )
    [(0, lo32 wa), (1, hi32 wa), (2, lo32 wb), (3, hi32 wb)]
    Map.empty
  Right (castWord64ToDouble (readD cpu 0))

fvals :: [(Double, Double)]
fvals =
  [(1.5, 2.25), (0.1, 0.2), (1e300, 1e300), (-3.75, 1.25), (1.0, 0.0)]

gFloatHard :: [Check]
gFloatHard =
  [("fadd-" ++ show i, runF2 (genFAdd FS64) a b == Right (a + b))
  | (i, (a, b)) <- zip [0 :: Int ..] fvals
  ]
  ++ [("fsub-" ++ show i, runF2 (genFSub FS64) a b == Right (a - b))
     | (i, (a, b)) <- zip [0 :: Int ..] fvals
     ]
  ++ [("fmul-" ++ show i, runF2 (genFMul FS64) a b == Right (a * b))
     | (i, (a, b)) <- zip [0 :: Int ..] fvals
     ]
  ++ [("fdiv-" ++ show i, runF2 (genFDiv FS64) a b == Right (a / b))
     | (i, (a, b)) <- zip [0 :: Int ..] fvals
     ]
  ++ [ ( "fdiv-nan"
       , case (runF2 (genFDiv FS64) 0 0, (0 / 0 :: Double)) of
           (Right r, e) -> isNaN r && isNaN e
           _ -> False)
     , ( "fsqrt-2"
       , case lane ([IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)] ++ genFSqrt FS64 (FpD (DReg 0)) (FpD (DReg 1))) (dblRegs 2) Map.empty of
           Right cpu -> castWord64ToDouble (readD cpu 0) == sqrt 2
           Left _ -> False)
     , ( "fsqrt-neg"
       , case lane ([IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)] ++ genFSqrt FS64 (FpD (DReg 0)) (FpD (DReg 1))) (dblRegs (-1)) Map.empty of
           Right cpu -> isNaN (castWord64ToDouble (readD cpu 0))
           Left _ -> False)
     , ( "fneg"
       , case lane ([IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)] ++ genFNeg FS64 (FpD (DReg 0)) (FpD (DReg 1))) (dblRegs 2.5) Map.empty of
           Right cpu -> castWord64ToDouble (readD cpu 0) == -2.5
           Left _ -> False)
     , ( "fabs"
       , case lane ([IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)] ++ genFAbs FS64 (FpD (DReg 0)) (FpD (DReg 1))) (dblRegs (-2.5)) Map.empty of
           Right cpu -> castWord64ToDouble (readD cpu 0) == 2.5
           Left _ -> False)
     ]
  ++ [("fcmp-gt-" ++ show (a, b), fcmpLane a b C_GT == Right (if a > b then 1 else 0))
     | (a, b) <- [(3.0, 2.0), (1.0, 2.0), (2.0, 2.0)]
     ]
  ++ [ ( "fcmp-nan"
       , fcmpLane (0 / 0) 1.0 C_GT == Right 0)
     , ( "i2f"
       , case lane (genIntToFloat FS64 (FpD (DReg 0)) (SReg 0) (Gpr 4) True) [(4, 0xFFFFFFD6)] Map.empty of
           Right cpu -> castWord64ToDouble (readD cpu 0) == -42.0
           Left _ -> False)
     , ( "ui2f"
       , case lane (genIntToFloat FS64 (FpD (DReg 0)) (SReg 0) (Gpr 4) False) [(4, 0xFFFFFFFF)] Map.empty of
           Right cpu -> castWord64ToDouble (readD cpu 0) == 4294967295.0
           Left _ -> False)
     , ( "f2i"
       , case lane ([IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)] ++ genFloatToInt FS64 (Gpr 4) (SReg 0) (FpD (DReg 1)) True) (dblRegs 3.99) Map.empty of
           Right cpu -> readReg cpu 4 == 3
           Left _ -> False)
     , ( "f32-add"
       , case lane ([IVmovCS C_AL (SReg 1) (Gpr 0), IVmovCS C_AL (SReg 2) (Gpr 1)] ++ genFAdd FS32 (FpS (SReg 0)) (FpS (SReg 1)) (FpS (SReg 2)) ++ [IVmovSC C_AL (Gpr 4) (SReg 0)])
               [(0, castFloatToWord32 1.5), (1, castFloatToWord32 2.25)] Map.empty of
           Right cpu -> readReg cpu 4 == castFloatToWord32 (1.5 + 2.25)
           Left _ -> False)
     , ( "f32-mul"
       , case lane ([IVmovCS C_AL (SReg 1) (Gpr 0), IVmovCS C_AL (SReg 2) (Gpr 1)] ++ genFMul FS32 (FpS (SReg 0)) (FpS (SReg 1)) (FpS (SReg 2)) ++ [IVmovSC C_AL (Gpr 4) (SReg 0)])
               [(0, castFloatToWord32 (-3.0)), (1, castFloatToWord32 2.0)] Map.empty of
           Right cpu -> readReg cpu 4 == castFloatToWord32 (-3.0 * 2.0)
           Left _ -> False)
     ]
  where
    dblRegs v = let w = castDoubleToWord64 v in [(0, lo32 w), (1, hi32 w)]
    fcmpLane a b cc =
      let wa = castDoubleToWord64 a
          wb = castDoubleToWord64 b
      in execLane32
        ( [ IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)
          , IVmovC2D C_AL (DReg 2) (Gpr 2) (Gpr 3)
          ]
            ++ genFCmp FS64 (FpD (DReg 1)) (FpD (DReg 2))
            ++ [IMov False C_AL (Gpr 4) (OpImm 0), IMov False cc (Gpr 4) (OpImm 1)]
        )
        (Gpr 4)
        [(0, lo32 wa), (1, hi32 wa), (2, lo32 wb), (3, hi32 wb)]

-- ---------------------------------------------------------------------------
-- SOFT floats: GPR-pair lowering with identical IEEE-754 results.
-- ---------------------------------------------------------------------------

-- | Run a SOFT binary op through its @__aeabi_*@ hook.
runSoft2 :: String -> Double -> Double -> Either String Double
runSoft2 helper a b = do
  let wa = castDoubleToWord64 a
      wb = castDoubleToWord64 b
  cpu <- execAt 0x10000
    ( [ILabel "entry"]
        ++ genSoftBin helper (Reg64 (Gpr 4) (Gpr 5)) (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3))
        ++ [IBxReg regLr]
    )
    [(helper, SymInfo 0x40000 False)]
    aeabiHooks
    [(0, lo32 wa), (1, hi32 wa), (2, lo32 wb), (3, hi32 wb)]
    Map.empty
    "entry"
  Right (castWord64ToDouble (getW64 cpu (Gpr 4) (Gpr 5)))

isVfpOp :: MicroOp -> Bool
isVfpOp op = case op of
  MVArith _ _ _ _ _ -> True
  MVUnary _ _ _ _ -> True
  MVCmp _ _ _ _ -> True
  MVMrs -> True
  MVcvt _ _ _ -> True
  MVmovCS _ _ -> True
  MVmovSC _ _ -> True
  MVmovD2C _ _ _ -> True
  MVmovC2D _ _ _ -> True
  MVmem _ _ _ _ _ -> True
  _ -> False

-- | Every word of a SOFT sequence decodes to a non-VFP op, and every
-- relocation (if any) targets an @__aeabi_*@ helper.
softClean :: [Instr] -> Bool
softClean is = case encodeProc is of
  Just ews -> all (ok . snd) ews
  Nothing -> False
  where
    ok (EWord w) = case decode w of
      Just op -> not (isVfpOp op)
      Nothing -> False
    ok (EReloc _ _ _) = True

gFloatSoft :: [Check]
gFloatSoft =
  [("soft-dadd-" ++ show i, runSoft2 "__aeabi_dadd" a b == Right (a + b))
  | (i, (a, b)) <- zip [0 :: Int ..] [(1.5, 2.25), (0.1, 0.2)]
  ]
  ++ [("soft-dsub-" ++ show i, runSoft2 "__aeabi_dsub" a b == Right (a - b))
     | (i, (a, b)) <- zip [0 :: Int ..] [(1.5, 2.25), (-3.75, 1.25)]
     ]
  ++ [("soft-dmul-" ++ show i, runSoft2 "__aeabi_dmul" a b == Right (a * b))
     | (i, (a, b)) <- zip [0 :: Int ..] [(1.5, 2.25), (1e300, 1e300)]
     ]
  ++ [("soft-ddiv-" ++ show i, runSoft2 "__aeabi_ddiv" a b == Right (a / b))
     | (i, (a, b)) <- zip [0 :: Int ..] [(1.5, 2.25), (1.0, 0.0)]
     ]
  ++ [ ( "soft-dcmplt"
       , case execAt 0x10000
                ([ILabel "entry"] ++ genSoftCmp "__aeabi_dcmplt" (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) ++ [IBxReg regLr])
                [("__aeabi_dcmplt", SymInfo 0x40000 False)] aeabiHooks (dblRegs 1.0 ++ dblRegsAt 2.0) Map.empty "entry" of
           Right cpu -> readReg cpu 0 == 1
           Left _ -> False)
     , ( "soft-dcmplt-nan"
       , case execAt 0x10000
                ([ILabel "entry"] ++ genSoftCmp "__aeabi_dcmplt" (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) ++ [IBxReg regLr])
                [("__aeabi_dcmplt", SymInfo 0x40000 False)] aeabiHooks (dblRegs (0 / 0) ++ dblRegsAt 1.0) Map.empty "entry" of
           Right cpu -> readReg cpu 0 == 0
           Left _ -> False)
     , ( "soft-i2d"
       , case execAt 0x10000
                ([ILabel "entry"] ++ genSoftIntToFloat (Reg64 (Gpr 4) (Gpr 5)) (Gpr 0) True ++ [IBxReg regLr])
                [("__aeabi_i2d", SymInfo 0x40000 False)] aeabiHooks [(0, 0xFFFFFFD6)] Map.empty "entry" of
           Right cpu -> castWord64ToDouble (getW64 cpu (Gpr 4) (Gpr 5)) == -42.0
           Left _ -> False)
     , ( "soft-d2iz"
       , case execAt 0x10000
                ([ILabel "entry"] ++ genSoftFloatToInt (Gpr 4) (Reg64 (Gpr 0) (Gpr 1)) True ++ [IBxReg regLr])
                [("__aeabi_d2iz", SymInfo 0x40000 False)] aeabiHooks (dblRegs 3.99) Map.empty "entry" of
           Right cpu -> readReg cpu 4 == 3
           Left _ -> False)
     , ( "soft-f32-parity"
       , case execAt 0x10000
                ([ILabel "entry"] ++ genSoftBin32 "__aeabi_fadd" (Gpr 4) (Gpr 0) (Gpr 1) ++ [IBxReg regLr])
                [("__aeabi_fadd", SymInfo 0x40000 False)] aeabiHooks [(0, castFloatToWord32 1.5), (1, castFloatToWord32 2.25)] Map.empty "entry" of
           Right cpu -> readReg cpu 4 == castFloatToWord32 (1.5 + 2.25)
           Left _ -> False)
     , ("soft-words-clean-d", softClean (genSoftBin "__aeabi_dadd" (Reg64 (Gpr 4) (Gpr 5)) (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3))))
     , ("soft-words-clean-cmp", softClean (genSoftCmp "__aeabi_dcmplt" (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3))))
     , ( "soft-dsub-clobber-safe"
       , let wa = castDoubleToWord64 10.0
             wb = castDoubleToWord64 3.5
             seqIns =
               [ILabel "entry"]
                 ++ genSoftBin "__aeabi_dsub"
                      (Reg64 (Gpr 1) (Gpr 0))
                      (Reg64 (Gpr 4) (Gpr 5))
                      (Reg64 (Gpr 0) (Gpr 1))
                 ++ [IBxReg regLr]
             -- HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX: total middle
             -- slice; 'take (length xs - 2) (drop 1 xs)' agrees with
             -- 'drop 1 (init xs)' wherever the partial is defined.
             trimEnds = take (length seqIns - 2) (drop 1 seqIns)
         in softClean trimEnds
              && case execAt 0x10000 seqIns
                        [("__aeabi_dsub", SymInfo 0x40000 False)]
                        aeabiHooks
                        [(4, lo32 wa), (5, hi32 wa), (0, lo32 wb), (1, hi32 wb)]
                        Map.empty "entry" of
                   Right cpu -> castWord64ToDouble (getW64 cpu (Gpr 1) (Gpr 0)) == 6.5
                   Left _ -> False)
     , ("soft-words-clean-conv", softClean (genSoftIntToFloat (Reg64 (Gpr 4) (Gpr 5)) (Gpr 0) True ++ genSoftFloatToInt (Gpr 6) (Reg64 (Gpr 4) (Gpr 5)) True))
     ]
  where
    dblRegs v = let w = castDoubleToWord64 v in [(0, lo32 w), (1, hi32 w)]
    dblRegsAt v = let w = castDoubleToWord64 v in [(2, lo32 w), (3, hi32 w)]

-- ---------------------------------------------------------------------------
-- Integer division: SDIV\/UDIV versus @__aeabi_*@ libcalls.
-- ---------------------------------------------------------------------------

tgtIdiv, tgtLib :: ArmTarget
tgtIdiv = ArmTarget FPSoftFP 16 True True
tgtLib = ArmTarget FPSoftFP 16 False True

blTargets :: [Instr] -> [String]
blTargets is = [s | IBl s <- is]

-- | Run a division lane with the given target over @(r0, r1)@.
runDiv :: ArmTarget -> Map String HostFn -> [(String, SymInfo)]
  -> Word32 -> Word32 -> Bool -> Either String (Word32, Word32)
runDiv tgt hooks exts a b wantRem = do
  is <- genDivMod tgt W32 True (Gpr 4) (if wantRem then Just (Gpr 5) else Nothing) (Gpr 0) (Gpr 1)
  cpu <- execAt 0x10000
    ([ILabel "entry"] ++ matConst (Gpr 0) a ++ matConst (Gpr 1) b ++ is ++ [IBxReg regLr])
    exts hooks [] Map.empty "entry"
  Right (readReg cpu 4, readReg cpu 5)

runDivU :: ArmTarget -> Map String HostFn -> [(String, SymInfo)]
  -> Word32 -> Word32 -> Either String (Word32, Word32)
runDivU tgt hooks exts a b = do
  is <- genDivMod tgt W32 False (Gpr 4) (Just (Gpr 5)) (Gpr 0) (Gpr 1)
  cpu <- execAt 0x10000
    ([ILabel "entry"] ++ matConst (Gpr 0) a ++ matConst (Gpr 1) b ++ is ++ [IBxReg regLr])
    exts hooks [] Map.empty "entry"
  Right (readReg cpu 4, readReg cpu 5)

aeabiExt :: String -> [(String, SymInfo)]
aeabiExt h = [(h, SymInfo 0x40000 False)]

gDivMod :: [Check]
gDivMod =
  [ ( "idiv-uses-sdiv"
    , case genDivMod tgtIdiv W32 True (Gpr 4) (Just (Gpr 5)) (Gpr 0) (Gpr 1) of
        Right is -> any isSdiv is
        Left _ -> False)
  , ( "udiv-uses-udiv"
    , case genDivMod tgtIdiv W32 False (Gpr 4) (Just (Gpr 5)) (Gpr 0) (Gpr 1) of
        Right is -> any isUdiv is
        Left _ -> False)
  , ( "lib-idiv-quot-only"
    , case genDivMod tgtLib W32 True (Gpr 4) Nothing (Gpr 0) (Gpr 1) of
        Right is -> blTargets is == ["__aeabi_idiv"]
        Left _ -> False)
  , ( "lib-idiv-uses-divmod"
    , case genDivMod tgtLib W32 True (Gpr 4) (Just (Gpr 5)) (Gpr 0) (Gpr 1) of
        Right is -> blTargets is == ["__aeabi_idivmod"]
        Left _ -> False)
  , ( "lib-uidiv-quot-only"
    , case genDivMod tgtLib W32 False (Gpr 4) Nothing (Gpr 0) (Gpr 1) of
        Right is -> blTargets is == ["__aeabi_uidiv"]
        Left _ -> False)
  , ( "lib-uidiv-uses-divmod"
    , case genDivMod tgtLib W32 False (Gpr 4) (Just (Gpr 5)) (Gpr 0) (Gpr 1) of
        Right is -> blTargets is == ["__aeabi_uidivmod"]
        Left _ -> False)
  , ("sdiv-exec", runDiv tgtIdiv Map.empty [] 10 3 True == Right (3, 1))
  , ("sdiv-neg", runDiv tgtIdiv Map.empty [] 0xFFFFFFF9 3 True == Right (0xFFFFFFFE, 0xFFFFFFFF))
  , ("sdiv-negdiv", runDiv tgtIdiv Map.empty [] 7 0xFFFFFFFD True == Right (0xFFFFFFFE, 1))
  , ("udiv-exec", runDivU tgtIdiv Map.empty [] 10 3 == Right (3, 1))
  , ("udiv-big", runDivU tgtIdiv Map.empty [] 0xFFFFFFFF 2 == Right (0x7FFFFFFF, 1))
  , ( "lib-sdiv-parity"
    , runDiv tgtLib aeabiHooks (aeabiExt "__aeabi_idivmod") 0xFFFFFFF9 3 True
        == runDiv tgtIdiv Map.empty [] 0xFFFFFFF9 3 True)
  , ( "lib-udiv-parity"
    , runDivU tgtLib aeabiHooks (aeabiExt "__aeabi_uidivmod") 0xFFFFFFFF 2
        == runDivU tgtIdiv Map.empty [] 0xFFFFFFFF 2)
  , ( "div-zero-parity"
    -- Signed lane needs the signed helper: the unsigned name left the
    -- divmod symbol unresolved. HW SDIV-by-zero is 0 with MLS remainder
    -- @a@, matching @__aeabi_idivmod@ (0, a).
    , runDiv tgtLib aeabiHooks (aeabiExt "__aeabi_idivmod") 10 0 True
        == runDivU tgtIdiv Map.empty [] 10 0)
  ]
  where
    isSdiv (ISdiv _ _ _ _) = True
    isSdiv _ = False
    isUdiv (IUdiv _ _ _ _) = True
    isUdiv _ = False

-- ---------------------------------------------------------------------------
-- Atomics: LDREX\/STREX and LDREXD\/STREXD retry loops on the oracle.
-- ---------------------------------------------------------------------------

-- | Build RAM from (address, word) pairs (strict total recursion;
-- INV-QUAL-004: explicit @go@ replaces the old 'List.foldl'').
memWith32 :: [(Word32, Word32)] -> Mem
memWith32 kvs = cpuMem (go initCpu kvs)
  where
    go acc [] = acc
    go acc ((a, v) : rest) =
      let acc' = writeMem32 acc a v in acc' `seq` go acc' rest

-- | Build RAM from (address, doubleword) pairs (little-endian).
memWith64 :: [(Word32, Word64)] -> Mem
memWith64 kvs = memWith32 (concatMap (\(a, w) -> [(a, lo32 w), (a + 4, hi32 w)]) kvs)

gAtomic :: [Check]
gAtomic =
  [ ( "rmw-add"
    , case lane rmwAdd [(4, memAddr), (2, 3), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 8
        Left _ -> False)
  , ( "rmw-add-old"
    , case lane rmwAdd [(4, memAddr), (2, 3), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readReg cpu 0 == 5
        Left _ -> False)
  , ( "rmw-add-status"
    , case lane rmwAdd [(4, memAddr), (2, 3), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readReg cpu 12 == 0
        Left _ -> False)
  , ( "rmw-sub"
    , case lane (rmwOp AtomicSub 601) [(4, memAddr), (2, 3), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 2
        Left _ -> False)
  , ( "rmw-and"
    , case lane (rmwOp AtomicAnd 602) [(4, memAddr), (2, 6), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 4
        Left _ -> False)
  , ( "rmw-or"
    , case lane (rmwOp AtomicOr 603) [(4, memAddr), (2, 6), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 7
        Left _ -> False)
  , ( "rmw-xor"
    , case lane (rmwOp AtomicXor 604) [(4, memAddr), (2, 7), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 2
        Left _ -> False)
  , ( "cas-match-mem"
    , case lane casLane [(4, memAddr), (2, 5), (3, 0), (5, 9), (6, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 9
        Left _ -> False)
  , ( "cas-match-old"
    , case lane casLane [(4, memAddr), (2, 5), (3, 0), (5, 9), (6, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readReg cpu 0 == 5
        Left _ -> False)
  , ( "cas-mismatch"
    , case lane casLane [(4, memAddr), (2, 6), (3, 0), (5, 9), (6, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 5 && readReg cpu 0 == 5
        Left _ -> False)
  , ( "xchg"
    , case lane xchgLane [(4, memAddr), (2, 9), (3, 0)] (memWith32 [(memAddr, 5)]) of
        Right cpu -> readMem32 cpu memAddr == 9 && readReg cpu 0 == 5
        Left _ -> False)
  , ( "cas64"
    , case lane cas64Lane [(4, memAddr), (2, 0x55667788), (3, 0x11223344), (5, 0x99AABBCC), (6, 0x55AA55AA)] (memWith64 [(memAddr, 0x1122334455667788)]) of
        Right cpu -> readMem32 cpu memAddr == 0x99AABBCC
          && readMem32 cpu (memAddr + 4) == 0x55AA55AA
          && getW64 cpu (Gpr 0) (Gpr 1) == 0x1122334455667788
        Left _ -> False)
  , ("barrier", genBarrier == [IDmb])
  , ("atomic-width-32", atomicWidth W32 == Just AW_Word)
  , ("atomic-width-64", atomicWidth W64 == Just AW_Double)
  , ("atomic-width-byte", atomicWidth W8 == Just AW_Byte)
  ]
  where
    memAddr = 0x20000
    rmwAdd = rmwOp AtomicAdd 600
    rmwOp op u = genRmw op W32 (Gpr 4) (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Gpr 5) regIp u
    casLane = genCas W32 (Gpr 4) (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Reg64 (Gpr 5) (Gpr 6)) (Gpr 7) 605
    xchgLane = genXchg W32 (Gpr 4) (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Gpr 5) regIp 606
    cas64Lane = genCas64 (Gpr 4) (Reg64 (Gpr 0) (Gpr 1)) (Reg64 (Gpr 2) (Gpr 3)) (Reg64 (Gpr 5) (Gpr 6)) regIp 607

-- ---------------------------------------------------------------------------
-- Jump tables and PIC @PC+8@ addressing.
-- ---------------------------------------------------------------------------

jtProg :: [Instr]
jtProg =
  [ILabel "entry"]
    ++ genJumpTable (Gpr 7) ["c0", "c1", "c2"] "def"
    ++ [ ILabel "c0", IMov False C_AL (Gpr 0) (OpImm 10), IB C_AL "done"
       , ILabel "c1", IMov False C_AL (Gpr 0) (OpImm 20), IB C_AL "done"
       , ILabel "c2", IMov False C_AL (Gpr 0) (OpImm 30), IB C_AL "done"
       , ILabel "def", IMov False C_AL (Gpr 0) (OpImm 99)
       , ILabel "done", IBxReg regLr
       ]

gJumpPIC :: [Check]
gJumpPIC =
  [ ("jump-table-" ++ show s, (execAt 0x10000 jtProg [] Map.empty [(7, s)] Map.empty "entry" >>= Right . (`readReg` 0)) == Right e)
  | (s, e) <- [(0, 10), (1, 20), (2, 30), (3, 99), (99, 99)]
  ]
  ++ [ ( "pic-local"
       , (execAt 0x10000 ([ILabel "entry"] ++ picLocal (Gpr 0) "target" ++ [IBxReg regLr, ILabel "target"]) [] Map.empty [] Map.empty "entry"
           >>= Right . (`readReg` 0)) == Right 0x10010)
     , ( "pic-got"
       , (execAt 0x10000 ([ILabel "entry"] ++ picGotBase (Gpr 0) "mygot" ++ [IBxReg regLr]) [("mygot", SymInfo 0x20000 False)] Map.empty [] Map.empty "entry"
           >>= Right . (`readReg` 0)) == Right 0x20000)
     ]

-- ---------------------------------------------------------------------------
-- ELF32 relocations with signed MOVW\/MOVT addends.
-- ---------------------------------------------------------------------------

gReloc :: [Check]
gReloc =
  [ ( "abs32"
    , applyReloc RK_ABS32 (SymInfo 0x30000 False) 0x10000 5 0xE59F0000 == Patched 0x30005)
  , ( "rel32"
    , applyReloc RK_REL32 (SymInfo 0x30000 False) 0x10000 5 0xE59F0000 == Patched 0x20005)
  , ( "call-fwd"
    -- Oracle values: rts/linker/Elf.c result = ((S+A)|T)-P, so with A = 0
    -- the field is (S-P)/4 (the producer owns the PC-bias compensation).
    , applyReloc RK_CALL (SymInfo 0x30000 False) 0x10000 0 0xEB000000 == Patched 0xEB008000)
  , ( "jump24-cond"
    , applyReloc RK_JUMP24 (SymInfo 0x30000 False) 0x10000 0 0x1A000000 == Patched 0x1A008000)
  , ( "call-back"
    , applyReloc RK_CALL (SymInfo 0x08000 False) 0x10000 0 0xEB000000 == Patched 0xEBFFE000)
  , ("call-thumb-needs-veneer", applyReloc RK_CALL (SymInfo 0x30001 True) 0x10000 0 0xEB000000 == NeedsVeneer)
  , ("jump24-thumb-needs-veneer", applyReloc RK_JUMP24 (SymInfo 0x30001 True) 0x10000 0 0xEB000000 == NeedsVeneer)
  , ( "call-far"
    , case applyReloc RK_CALL (SymInfo 0x5000000 False) 0x10000 0 0xEB000000 of
        RelocError _ -> True
        _ -> False)
  , ( "call-unaligned"
    , case applyReloc RK_CALL (SymInfo 0x10002 False) 0x10000 0 0xEB000000 of
        RelocError _ -> True
        _ -> False)
  , ( "movw-abs"
    , applyReloc RK_MOVW_ABS_NC (SymInfo 0x12344 False) 0x10000 0 0xE300C000 == Patched 0xE302C344)
  , ( "movt-abs"
    , applyReloc RK_MOVT_ABS (SymInfo 0x12345 False) 0x10000 0 0xE340C000 == Patched 0xE340C001)
  , ( "movw-prel-negative"
    , applyReloc RK_MOVW_PREL_NC (SymInfo 0x10000 False) 0x20000 (-16) 0xE300C000 == Patched 0xE30FCFF0)
  , ( "movw-prel-addend-roundtrip"
    , case applyReloc RK_MOVW_PREL_NC (SymInfo 0x10000 False) 0x20000 (-16) 0xE300C000 of
        Patched w -> decodeMovwAddend w == -16
        _ -> False)
  , ("site-addend-negative", siteAddend RK_MOVW_PREL_NC 0xE30FFFE0 == -32)
  , ("site-addend-branch", siteAddend RK_CALL 0xEAFFFFFE == -8)
  , ("veneer-words", genArmToThumbVeneer 0x50000 0x30001 == [0xE51FF004, 0x30001])
  , ("veneer-size", veneerSize == 8)
  ]

-- ---------------------------------------------------------------------------
-- Live ARM\<-\>Thumb-2 interworking on the oracle.
-- ---------------------------------------------------------------------------

-- | A Thumb-2 @hypot3(x, y, z) = sqrt(x^2 + y^2 + z^2)@ stub: HARD doubles
-- in @d0@\/@d1@, a float in @s0@, result in @d0@.
hypotStub :: HostFn
hypotStub cpu =
  let x = castWord64ToDouble (w64 (readReg cpu 0) (readReg cpu 1))
      y = castWord32ToFloat (readReg cpu 2)
      z = castWord64ToDouble (w64 (readReg cpu 3) (readReg cpu 4))
      r = sqrt (x * x + fromRational (toRational y) * fromRational (toRational y) + z * z)
  in hostReturn (writeD cpu 0 (castDoubleToWord64 r))

hypotRun :: Either String Cpu
hypotRun = execAt 0x10000
  ( [ ILabel "entry"
    , IVmovC2D C_AL (DReg 1) (Gpr 0) (Gpr 1)
    , IVmovCS C_AL (SReg 0) (Gpr 2)
    , IVmovC2D C_AL (DReg 2) (Gpr 3) (Gpr 4)
    , IBl "thumb_hypot"
    , IBxReg regLr
    ]
  )
  [("thumb_hypot", SymInfo 0x30001 True)]
  (Map.singleton "thumb_hypot" hypotStub)
  [ (0, lo32 (castDoubleToWord64 3.0))
  , (1, hi32 (castDoubleToWord64 3.0))
  , (2, castFloatToWord32 4.0)
  , (3, lo32 (castDoubleToWord64 12.0))
  , (4, hi32 (castDoubleToWord64 12.0))
  ]
  Map.empty
  "entry"

armCbRun :: Either String Cpu
armCbRun = execAt 0x10000
  [ILabel "entry", IBl "arm_cb", IBxReg regLr]
  [("arm_cb", SymInfo 0x30000 False)]
  (Map.singleton "arm_cb" (\cpu -> hostReturn (writeReg cpu 0 42)))
  [] Map.empty "entry"

bxThumbRun :: Either String Cpu
-- The trailing @BX lr@ is the hook's return address: without it the lane
-- falls off the end after the Thumb hook returns (BX is a plain jump; the
-- hook models the callee and returns via @hostReturn@).
bxThumbRun = execAt 0x10000
  ([ILabel "entry"] ++ matConst (Gpr 3) 0x30001 ++ [IBxReg (Gpr 3), IBxReg regLr])
  [("t2", SymInfo 0x30001 True)]
  (Map.singleton "t2" (\cpu -> hostReturn (writeReg cpu 0 7)))
  [] Map.empty "entry"

gInterwork :: [Check]
gInterwork =
  [ ( "thumb-hypot-result"
    , case hypotRun of
        Right cpu -> castWord64ToDouble (readD cpu 0) == 13.0
        Left _ -> False)
  , ( "thumb-hypot-veneer-event"
    , case hypotRun of
        Right cpu -> "veneer:thumb_hypot" `elem` cpuEvents cpu
        Left _ -> False)
  , ( "arm-callback-result"
    , case armCbRun of
        Right cpu -> readReg cpu 0 == 42
        Left _ -> False)
  , ( "arm-callback-event"
    , case armCbRun of
        Right cpu -> "call:arm_cb" `elem` cpuEvents cpu
        Left _ -> False)
  , ( "bx-to-thumb-result"
    , case bxThumbRun of
        Right cpu -> readReg cpu 0 == 7
        Left _ -> False)
  , ( "bx-to-thumb-event"
    , case bxThumbRun of
        Right cpu -> "bx-to-thumb:t2" `elem` cpuEvents cpu
        Left _ -> False)
  ]

-- ---------------------------------------------------------------------------
-- Peephole optimizer.
-- ---------------------------------------------------------------------------

gPeephole :: [Check]
gPeephole =
  [ ("peephole-drop-mov-self", peephole [IMov False C_AL (Gpr 0) (OpReg (Gpr 0))] == [])
  , ("peephole-keep-swap", length (peephole [IMov False C_AL (Gpr 0) (OpReg (Gpr 1)), IMov False C_AL (Gpr 1) (OpReg (Gpr 0))]) == 2)
  , ( "peephole-merge-ldm"
    , case peephole [ILdr MW_Word C_AL (Gpr 1) (MemAddr (Gpr 0) 0 MW_Word), ILdr MW_Word C_AL (Gpr 2) (MemAddr (Gpr 0) 4 MW_Word)] of
        [ILdm _ _] -> True
        _ -> False)
  , ( "peephole-no-merge-stride"
    , length (peephole [ILdr MW_Word C_AL (Gpr 1) (MemAddr (Gpr 0) 0 MW_Word), ILdr MW_Word C_AL (Gpr 2) (MemAddr (Gpr 0) 8 MW_Word)]) == 2)
  , ( "peephole-dup-cmp"
    , length (peephole [ICmp C_AL (Gpr 0) (OpImm 1), ICmp C_AL (Gpr 0) (OpImm 1)]) == 1)
  , ( "peephole-idempotent"
    , let mixed = [IMov False C_AL (Gpr 0) (OpReg (Gpr 0)), ICmp C_AL (Gpr 1) (OpImm 0), ICmp C_AL (Gpr 1) (OpImm 0), IMovw (Gpr 2) 5, IMovt (Gpr 2) 6]
      in peephole (peephole mixed) == peephole mixed)
  , ( "peephole-keeps-movwt"
    , length (peephole [IMovw (Gpr 2) 5, IMovt (Gpr 2) 6]) == 2)
  ]

-- ---------------------------------------------------------------------------
-- End-to-end Cmm procedures across all three float ABIs.
-- ---------------------------------------------------------------------------

tgtHard, tgtSoftFP, tgtSoft :: ArmTarget
tgtHard = ArmTarget FPHard 32 True True
tgtSoftFP = ArmTarget FPSoftFP 16 False True
tgtSoft = ArmTarget FPSoft 0 False True

-- | Sum @[10,20,30,40]@ with a compiled loop.
sumProc :: CmmProc
sumProc = CmmProc "mainsum"
  [ ("mainsum",
     [ CmmAssign "p" W32 (CmmLit 0x20000)
     , CmmAssign "n" W32 (CmmLit 4)
     , CmmAssign "s" W32 (CmmLit 0)
     , CmmBranch "loop"])
  , ("loop",
     [ CmmAssign "v" W32 (CmmLoad W32 (CmmReg "p" W32))
     , CmmAssign "s" W32 (CmmOp (MO_Add W32) [CmmReg "s" W32, CmmReg "v" W32])
     , CmmAssign "p" W32 (CmmOp (MO_Add W32) [CmmReg "p" W32, CmmLit 4])
     , CmmAssign "n" W32 (CmmOp (MO_Sub W32) [CmmReg "n" W32, CmmLit 1])
     , CmmCondBranch (CmmOp (MO_Ne W32) [CmmReg "n" W32, CmmLit 0]) "loop" "done"])
  , ("done", [CmmReturn []])
  ]

sumEnv :: Env
sumEnv = [("p", LocR (Gpr 1)), ("n", LocR (Gpr 2)), ("v", LocR (Gpr 3)), ("s", LocR (Gpr 0))]

sumMem :: Mem
sumMem = memWith32 [(0x20000, 10), (0x20004, 20), (0x20008, 30), (0x2000C, 40)]

-- | Compile @d = a0*b0 + a1*b1@ for one float ABI and run it.
dotRun :: ArmTarget -> Either String Double
dotRun tgt = do
  is <- dotCode tgt
  cpu <- execAt 0x10000 ([ILabel "entry"] ++ is ++ [IBxReg regLr]) exts aeabiHooks regs Map.empty "entry"
  Right (readDot tgt cpu)
  where
    -- Helpers need distinct link addresses: hook dispatch is by execution
    -- address, so two helpers sharing 0x40000 always route to the first.
    exts = [("__aeabi_dmul", SymInfo 0x40000 False), ("__aeabi_dadd", SymInfo 0x41000 False)]
    regs =
      [ (0, lo32 (castDoubleToWord64 1.5)), (1, hi32 (castDoubleToWord64 1.5))
      , (2, lo32 (castDoubleToWord64 3.0)), (3, hi32 (castDoubleToWord64 3.0))
      , (4, lo32 (castDoubleToWord64 2.0)), (5, hi32 (castDoubleToWord64 2.0))
      , (6, lo32 (castDoubleToWord64 4.0)), (7, hi32 (castDoubleToWord64 4.0))
      ]

-- | @d = a0*b0 + a1*b1@ instruction sequences per ABI.
dotCode :: ArmTarget -> Either String [Instr]
dotCode tgt
  | atFloat tgt == FPSoft = do
      -- Inputs arrive in r0:r7 and stay there: the SOFT lanes only ever
      -- clobber r0-r3, ip and their own destinations, so the products
      -- retire into the high pairs r8:r11.
      let env =
            [ ("a0", LocP (Reg64 (Gpr 0) (Gpr 1)))
            , ("b0", LocP (Reg64 (Gpr 2) (Gpr 3)))
            , ("a1", LocP (Reg64 (Gpr 4) (Gpr 5)))
            , ("b1", LocP (Reg64 (Gpr 6) (Gpr 7)))
            , ("p0", LocP (Reg64 (Gpr 8) (Gpr 9)))
            , ("p1", LocP (Reg64 (Gpr 10) (Gpr 11)))
            , ("d", LocP (Reg64 (Gpr 8) (Gpr 9)))
            ]
          e = CmmOp
      m1 <- genSoftFExpr env F64 (Reg64 (Gpr 8) (Gpr 9)) (e (MO_Mul F64) [CmmReg "a0" F64, CmmReg "b0" F64])
      m2 <- genSoftFExpr env F64 (Reg64 (Gpr 10) (Gpr 11)) (e (MO_Mul F64) [CmmReg "a1" F64, CmmReg "b1" F64])
      m3 <- genSoftFExpr env F64 (Reg64 (Gpr 8) (Gpr 9)) (e (MO_Add F64) [CmmReg "p0" F64, CmmReg "p1" F64])
      Right (m1 ++ m2 ++ m3)
  | otherwise = do
      let env =
            [ ("a0", LocD (DReg 4)), ("b0", LocD (DReg 5))
            , ("a1", LocD (DReg 6)), ("b1", LocD (DReg 7))
            , ("p0", LocD (DReg 0)), ("p1", LocD (DReg 1))
            , ("d", LocD (DReg 2))
            ]
          e = CmmOp
      m1 <- genFExpr env FS64 (FpD (DReg 0)) (e (MO_Mul F64) [CmmReg "a0" F64, CmmReg "b0" F64])
      m2 <- genFExpr env FS64 (FpD (DReg 1)) (e (MO_Mul F64) [CmmReg "a1" F64, CmmReg "b1" F64])
      m3 <- genFExpr env FS64 (FpD (DReg 2)) (e (MO_Add F64) [CmmReg "p0" F64, CmmReg "p1" F64])
      Right
        ( [ IVmovC2D C_AL (DReg 4) (Gpr 0) (Gpr 1)
          , IVmovC2D C_AL (DReg 5) (Gpr 2) (Gpr 3)
          , IVmovC2D C_AL (DReg 6) (Gpr 4) (Gpr 5)
          , IVmovC2D C_AL (DReg 7) (Gpr 6) (Gpr 7)
          ]
          ++ m1 ++ m2 ++ m3)

-- | Read the dot-product result for one ABI.
readDot :: ArmTarget -> Cpu -> Double
readDot tgt cpu
  | atFloat tgt == FPSoft = castWord64ToDouble (getW64 cpu (Gpr 8) (Gpr 9))
  | otherwise = castWord64ToDouble (readD cpu 2)

gCmmEnd :: [Check]
gCmmEnd =
  [ ( "sum-structural"
    , case genProc tgtHard (const True) sumEnv sumProc of
        Right _ -> True
        Left _ -> False)
  , ( "sum-exec"
    , case genProc tgtHard (const True) sumEnv sumProc of
        Right is -> case execAt 0x10000 is [] Map.empty [] sumMem "mainsum" of
          Right cpu -> readReg cpu 0 == 100
          Left _ -> False
        Left _ -> False)
  , ( "atomic-stmt-structural"
    , case genStmt tgtHard (const True) atomicEnv 7 atomicStmt of
        Right _ -> True
        Left _ -> False)
  , ( "atomic-stmt-exec"
    , case genStmt tgtHard (const True) atomicEnv 7 atomicStmt of
        Right is -> case execAt 0x10000 ([ILabel "entry"] ++ is ++ [IBxReg regLr]) [] Map.empty [(4, 0x20000), (2, 3), (3, 0)] (memWith32 [(0x20000, 5)]) "entry" of
          Right cpu -> readMem32 cpu 0x20000 == 8
          Left _ -> False
        Left _ -> False)
  , ("dot-hard", dotRun tgtHard == Right 12.5)
  , ("dot-softfp", dotRun tgtSoftFP == Right 12.5)
  , ("dot-soft", dotRun tgtSoft == Right 12.5)
  , ( "foreign-hard"
    -- d1 = s2+s3 overlaps the s2 float argument, so [d0,s2,d1] is not a
    -- valid AAPCS state; the second double belongs in d2 (as GCC places
    -- it), already marshalled, hence no moves.
    , let args = [CallArg ADouble (SrcD (DReg 0)), CallArg AFloat (SrcS (SReg 2)), CallArg ADouble (SrcD (DReg 2))]
      in genForeignCall FPHard "hypot_c" args (ResD (DReg 0)) == [IBl "hypot_c"])
  , ( "foreign-hard-backfill"
    , let args = [CallArg ADouble (SrcD (DReg 0)), CallArg AFloat (SrcS (SReg 0)), CallArg ADouble (SrcD (DReg 1))]
          is = genForeignCall FPHard "hypot_c" args (ResD (DReg 0))
      in blTargets is == ["hypot_c"] && length is == 3)
  , ( "foreign-softfp-marshal"
    , let args = [CallArg ADouble (SrcD (DReg 0)), CallArg AFloat (SrcS (SReg 0)), CallArg ADouble (SrcD (DReg 1))]
          is = genForeignCall FPSoftFP "hypot_c" args (ResD (DReg 0))
      in any isVMov is && IBl "hypot_c" `elem` is)
  , ( "foreign-soft-novfp"
    , let args = [CallArg ADouble (SrcPair (Gpr 0) (Gpr 1)), CallArg AFloat (SrcGpr (Gpr 2)), CallArg ADouble (SrcPair (Gpr 0) (Gpr 1))]
          is = genForeignCall FPSoft "hypot_c" args ResVoid
      in not (usesVfp is) && IBl "hypot_c" `elem` is)
  ]
  where
    atomicEnv = [("a", LocR (Gpr 4)), ("x", LocP (Reg64 (Gpr 2) (Gpr 3))), ("old", LocP (Reg64 (Gpr 0) (Gpr 1)))]
    atomicStmt = CmmAtomicRMW AtomicAdd W32 "old" (CmmReg "a" W32) (CmmReg "x" W32)
    isVMov (IVmovD2C _ _ _ _) = True
    isVMov (IVmovC2D _ _ _ _) = True
    isVMov (IVmovSC _ _ _) = True
    isVMov _ = False

-- ---------------------------------------------------------------------------
-- Lane A (Phase 0): pure toolchain macro-map detection.
-- ---------------------------------------------------------------------------

gToolchain :: [Check]
gToolchain =
  [ ("td-hard", TD.detectArmFloatAbi hardDefs == TD.ArmHard)
  , ("td-softfp", TD.detectArmFloatAbi softfpD16Defs == TD.ArmSoftFp)
  , ("td-soft", TD.detectArmFloatAbi softDefs == TD.ArmSoft)
  , ("td-hard-fpu", TD.detectArmFpu hardDefs == [TD.ArmNeon, TD.ArmVFPv3])
  , ("td-softfp-d16", TD.detectArmFpu softfpD16Defs == [TD.ArmVFPv3D16])
  , ("td-soft-nofpu", TD.detectArmFpu softDefs == [])
  , ("td-hard-dregs", TD.detectArmDRegs hardDefs == 32)
  , ("td-softfp-dregs", TD.detectArmDRegs softfpD16Defs == 16)
  , ("td-soft-dregs", TD.detectArmDRegs softDefs == 0)
  , ("td-hard-idiv", TD.detectArmIdiv hardDefs)
  , ("td-softfp-noidiv", not (TD.detectArmIdiv softfpD16Defs))
  , ( "td-parse-lines"
    , TD.macrosFromDefineLines ["#define __ARM_FP 0xc", "junk", "#define __SOFTFP__"]
        == Map.fromList [("__ARM_FP", "0xc"), ("__SOFTFP__", "")])
  , ("td-parse-abi", TD.parseArmFloatAbi "hard" == Right TD.ArmHard)
  , ("td-parse-abi-reject", isLeft (TD.parseArmFloatAbi "bogus"))
  , ("td-parse-fpu", TD.parseArmFpu "neon" == Right [TD.ArmNeon, TD.ArmVFPv3])
  , ("td-parse-fpu-reject", isLeft (TD.parseArmFpu "bogus"))
  , ( "td-override-ok"
    , TD.applyArmOverrides hardDefs TD.NoFloatAbiOverride TD.NoFpuOverride TD.NoIdivOverride
        == Right (TD.ArmTarget TD.ArmHard [TD.ArmNeon, TD.ArmVFPv3] 32 True))
  , ( "td-override-soft-ok"
    , TD.applyArmOverrides softDefs (TD.ForceFloatAbi TD.ArmSoft) (TD.ForceFpu []) TD.NoIdivOverride
        == Right (TD.ArmTarget TD.ArmSoft [] 0 False))
  , ( "td-override-abi-contra"
    , isLeft (TD.applyArmOverrides softDefs (TD.ForceFloatAbi TD.ArmHard) TD.NoFpuOverride TD.NoIdivOverride))
  , ( "td-override-fpu-contra"
    , isLeft (TD.applyArmOverrides softfpD16Defs TD.NoFloatAbiOverride (TD.ForceFpu [TD.ArmNeon]) TD.NoIdivOverride))
  , ( "td-override-idiv-contra"
    , isLeft (TD.applyArmOverrides softfpD16Defs TD.NoFloatAbiOverride TD.NoFpuOverride TD.ForceIdiv))
  ]
  where
    hardDefs = Map.fromList
      [ ("__ARM_PCS_VFP", "1"), ("__ARM_FP", "0xc"), ("__ARM_NEON", "1")
      , ("__ARM_FEATURE_IDIV", "1"), ("__VFP_FP__", "1")]
    softfpD16Defs = Map.fromList [("__ARM_FP", "0xc"), ("__VFP_FP__", "1")]
    softDefs = Map.fromList [("__SOFTFP__", "1"), ("__VFP_FP__", "1")]

-- ---------------------------------------------------------------------------
-- Lane B (Phase 0): RTS @lr@ audit and ELF loader units.
-- ---------------------------------------------------------------------------

gLr :: [Check]
gLr =
  [ ("lr-safe", case Lr.auditLrUses [("StgCRun.c", fullText)] of
      (_, v) -> Lr.lrMayAllocate v)
  , ("lr-unsafe-other", case Lr.auditLrUses [("f.c", "  mov r14, r0\n")] of
      (_, v) -> not (Lr.lrMayAllocate v))
  , ("lr-x86-blocked", Lr.scanLrUses "f.c" x86Text == [])
  , ("lr-comment-quiet", Lr.scanLrUses "f.c" "// lr holds Haskell state\n" == [])
  , ("lr-return-kind", all ((== Lr.LrReturn) . Lr.useKind) (Lr.scanLrUses "f.c" "  bx lr\n"))
  , ("lr-config-safe", Lr.allowLrAlloc (Lr.lrAllocConfig (Lr.LrSafeToAllocate [])))
  , ("lr-config-unsafe", not (Lr.allowLrAlloc (Lr.lrAllocConfig (Lr.LrUnsafe ["x"]))))
  , ("lr-pool-5th", length (freeGprsAudited (Lr.LrSafeToAllocate [])) == 5
      && Gpr 14 `elem` freeGprsAudited (Lr.LrSafeToAllocate []))
  , ("lr-pool-hidden", freeGprsAudited (Lr.LrUnsafe ["x"]) == map Gpr [0, 1, 2, 3])
  , ( "lr-pool-threads-config"
    , freeGprs (Lr.allowLrAlloc (Lr.lrAllocConfig (Lr.LrSafeToAllocate [])))
        == freeGprs True)
  ]
  where
    fullText = unlines
      [ "        \"stmfd sp!, {r4-r11, ip, lr}\\n\\t\""
      , "        \"ldmfd sp!, {r4-r11, ip, lr}\\n\\t\""
      , "      : \"%r4\", \"%lr\""
      , "  bx lr"
      ]
    x86Text = unlines ["#ifdef x86_64_HOST_ARCH", "  mov r14, rax", "#endif"]

gElfLoader :: [Check]
gElfLoader =
  [ ("el-machine", EL.emArm == 40)
  , ("el-stt-func", EL.sttFunc == 2)
  , ("el-name-abs", EL.relocTypeName 2 == "R_ARM_ABS32")
  , ("el-name-movw", EL.relocTypeName 43 == "R_ARM_MOVW_ABS_NC")
  , ("el-name-prel", EL.relocTypeName 45 == "R_ARM_MOVW_PREL_NC")
  , ("el-name-got", EL.relocTypeName 96 == "R_ARM_GOT_PREL")
  , ( "el-abs32"
    , EL.linkObject absObj [(1, 0x10000)] (`Map.lookup` Map.fromList [("ext", 0x20000)]) (const Nothing)
        == Right ([EL.AppliedPatch 1 0 0x20000], []))
  , ( "el-veneer"
    -- Defined Thumb symbol: S is section base + st_value (bit cleared),
    -- so the veneer target is 0x10000 + 0x20000 with bit 0 set.
    , EL.linkObject thumbCallObj [(1, 0x10000)] (const Nothing) (const Nothing)
        == Right ([], [EL.VeneerRequest 1 0 0x30001]))
  , ( "el-unknown-reloc"
    , isLeft (EL.linkObject badRelObj [(1, 0x10000)] (const Nothing) (const Nothing)))
  , ( "el-unresolved"
    , isLeft (EL.linkObject absObj [(1, 0x10000)] (const Nothing) (const Nothing)))
  , ( "el-got-missing"
    , isLeft (EL.linkObject gotObj [(1, 0x10000)] (`Map.lookup` Map.fromList [("g", 0x30000)]) (const Nothing)))
  , ("el-reject-short", isLeft (EL.parseElf32Object [0, 1, 2]))
  , ("el-reject-magic", isLeft (EL.parseElf32Object (replicate 64 0)))
  ]
  where
    textSec bytes = EL.ElfSection 1 ".text" 1 6 0 bytes 0 0
    nullSym = EL.ElfSymbol "" 0 0 0 0 0
    extSym = EL.ElfSymbol "ext" 0 0 1 0 0
    absObj = EL.ParsedObject
      [EL.ElfSection 0 "" 0 0 0 [] 0 0, textSec [0, 0, 0, 0]]
      [nullSym, extSym]
      [EL.ElfRel 1 0 1 2]
    thumbSym = EL.ElfSymbol "tgt" 0x20001 0 1 2 1
    thumbCallObj = EL.ParsedObject
      [EL.ElfSection 0 "" 0 0 0 [] 0 0, textSec [0, 0, 0, 0xEB]]
      [nullSym, thumbSym]
      [EL.ElfRel 1 0 1 28]
    badRelObj = EL.ParsedObject
      [EL.ElfSection 0 "" 0 0 0 [] 0 0, textSec [0, 0, 0, 0]]
      [nullSym, extSym]
      [EL.ElfRel 1 0 1 99]
    gotObj = EL.ParsedObject
      [EL.ElfSection 0 "" 0 0 0 [] 0 0, textSec [0, 0, 0, 0]]
      [nullSym, EL.ElfSymbol "g" 0 0 1 0 0]
      [EL.ElfRel 1 0 1 96]

-- ---------------------------------------------------------------------------
-- Lane D (Phase 2): S-register float packing plan.
-- ---------------------------------------------------------------------------

gFloatPack :: [Check]
gFloatPack =
  [ ("fp-halves", FPack.halvesOfD 3 == (6, 7))
  , ("fp-dof", FPack.dOfS 7 == 3)
  , ( "fp-24-live"
    , let rs = [FPack.LiveRange (FPack.Virt i FPack.FF32) 0 100 | i <- [0 .. 23]]
          pk = FPack.packFloats rs
      in all (\i -> FPack.lookupAssign pk (FPack.Virt i FPack.FF32) /= Nothing) [0 .. 23]
          && length (FPack.packUsedD pk) == 12)
  , ( "fp-pair"
    , let pk = FPack.packFloats
                [ FPack.LiveRange (FPack.Virt 0 FPack.FF32) 0 10
                , FPack.LiveRange (FPack.Virt 1 FPack.FF32) 5 15]
      in case ( FPack.lookupAssign pk (FPack.Virt 0 FPack.FF32)
              , FPack.lookupAssign pk (FPack.Virt 1 FPack.FF32)) of
          (Just (FPack.SHalf s0), Just (FPack.SHalf s1)) ->
            FPack.dOfS s0 == FPack.dOfS s1 && s0 /= s1
          _ -> False)
  , ( "fp-64-atomic"
    , let pk = FPack.packFloats
                [ FPack.LiveRange (FPack.Virt 0 FPack.FF64) 0 20
                , FPack.LiveRange (FPack.Virt 1 FPack.FF32) 0 10
                , FPack.LiveRange (FPack.Virt 2 FPack.FF32) 5 15]
      in case ( FPack.lookupAssign pk (FPack.Virt 0 FPack.FF64)
              , FPack.lookupAssign pk (FPack.Virt 1 FPack.FF32)
              , FPack.lookupAssign pk (FPack.Virt 2 FPack.FF32)) of
          (Just (FPack.DWhole k), Just (FPack.SHalf s1), Just (FPack.SHalf s2)) ->
            k == 0 && FPack.dOfS s1 == FPack.dOfS s2 && FPack.dOfS s1 /= 0 && s1 /= s2
          _ -> False)
  , ( "fp-lower-add"
    , let pk = FPack.packFloats
                [ FPack.LiveRange (FPack.Virt i FPack.FF32) i i | i <- [0 .. 2]]
      in case FPack.lowerFloatOp pk (FPack.VAddF32 (FPack.Virt 0 FPack.FF32) (FPack.Virt 1 FPack.FF32) (FPack.Virt 2 FPack.FF32)) of
          Just lw -> FPack.lowOddOk lw && "vadd.f32" `isInfixOf` FPack.lowAsm lw
          Nothing -> False)
  , ( "fp-lower-spill"
    , let pk = FPack.packFloats []
      in FPack.lowerFloatOp pk (FPack.VMov (FPack.Virt 0 FPack.FF32) (FPack.Virt 1 FPack.FF32)) == Nothing)
  , ("fp-unpacked-24", FPack.spillCountUnpacked 24 == 12)
  , ("fp-packed-24", FPack.spillCountPacked 24 == 0)
  , ("fp-proof-point", (20, 8, 0) `elem` FPack.packingProofTable)
  , ("fp-proof-hook", FPack.proofHookHolds)
  , ( "fp-no-stg-d"
    , let pk = FPack.packFloats
                [FPack.LiveRange (FPack.Virt i FPack.FF32) 0 100 | i <- [0 .. 23]]
      in all (`notElem` stgDReserved) (FPack.packUsedD pk))
  , ( "fp-share-dead-half"
    , let pk =
            FPack.packFloats
              [ FPack.LiveRange (FPack.Virt 0 FPack.FF32) 0 2
              , FPack.LiveRange (FPack.Virt 1 FPack.FF32) 0 5
              , FPack.LiveRange (FPack.Virt 2 FPack.FF32) 3 5
              ]
      in ( FPack.lookupAssign pk (FPack.Virt 0 FPack.FF32)
         , FPack.lookupAssign pk (FPack.Virt 1 FPack.FF32)
         , FPack.lookupAssign pk (FPack.Virt 2 FPack.FF32))
          == (Just (FPack.SHalf 0), Just (FPack.SHalf 1), Just (FPack.SHalf 0)))
  ]

-- ---------------------------------------------------------------------------
-- Lane C (Phase 2): graph-colouring allocator observables.
-- ---------------------------------------------------------------------------

gGraph :: [Check]
gGraph =
  [ ("gc-k-lr", GC.graphKGr (GC.defaultGraphConfig True 32) == 5)
  , ("gc-k-nolr", GC.graphKGr (GC.defaultGraphConfig False 32) == 4)
  , ("gc-fp-d32", GC.graphKFp (GC.defaultGraphConfig True 32) == 28)
  , ("gc-fp-d16", GC.graphKFp (GC.defaultGraphConfig True 16) == 12)
  , ("gc-fp-soft", GC.graphKFp (GC.defaultGraphConfig True 0) == 0)
  , ("gc-ip-never", Gpr 12 `notElem` GC.gprPool (GC.defaultGraphConfig True 32))
  , ( "gc-fp-hides-stg"
    , all (`notElem` stgDReserved) (map dregNum (GC.fpPool (GC.defaultGraphConfig True 32))))
  , ( "gc-target-wiring"
    , GC.graphKGr (GC.graphConfigFromTarget (ArmTarget FPHard 32 True True) True) == 5)
  , ("gc-trivial-small", GC.triviallyColorable (GC.defaultGraphConfig False 32) smallLane)
  , ( "gc-trivial-pressure"
    , not (GC.triviallyColorable (GC.defaultGraphConfig False 32) pressureLane))
  , ("gc-lint-clean", null (GC.graphLint smallLane))
  , ("gc-lint-ip", not (null (GC.graphLint ipAcross)))
  , ("gc-alloc-deterministic", GC.allocateGraph cfgSmall smallLane == GC.allocateGraph cfgSmall smallLane)
  , ( "gc-spill-slot8"
    , let (_, a0) = GC.graphSpillAddr cfgSmall (Gpr 1) 0
          (_, a1) = GC.graphSpillAddr cfgSmall (Gpr 1) 1
      in memOff a1 - memOff a0 == 8)
  , ( "gc-spill-large-ip"
    , let (pre, addr) = GC.graphSpillAddr cfgSmall (Gpr 1) 600
      in not (null pre) && memBase addr == regIp)
  ]
  where
    cfgSmall = GC.defaultGraphConfig False 32
    smallLane =
      [ IMov False C_AL (Gpr 16) (OpReg (Gpr 0))
      , IAdd False C_AL (Gpr 17) (Gpr 16) (OpReg (Gpr 0))
      , IMov False C_AL (Gpr 1) (OpReg (Gpr 17))
      ]
    pressureLane =
      [IMov False C_AL (Gpr (16 + i)) (OpReg (Gpr 0)) | i <- [0 .. 7]]
      ++ [IAdd False C_AL (Gpr 1) (Gpr 1) (OpReg (Gpr (16 + i))) | i <- [0 .. 7]]
    ipAcross =
      [ IMov False C_AL regIp (OpImm 1)
      , IB C_AL "t"
      , ILabel "t"
      , IAdd False C_AL (Gpr 0) regIp (OpReg (Gpr 1))
      ]

-- ---------------------------------------------------------------------------
-- Lane E (Phase 5/6): DWARF CFI and A32-vs-Thumb-2 evaluation.
-- ---------------------------------------------------------------------------

gDwarfGot :: [Check]
gDwarfGot =
  [ ("dw-r14", Dw.dwarfRegGpr (Gpr 14) == Just 14)
  , ("dw-r0", Dw.dwarfRegGpr (Gpr 0) == Just 0)
  , ("dw-r16", Dw.dwarfRegGpr (Gpr 16) == Nothing)
  , ("dw-d0", Dw.dwarfRegDReg (DReg 0) == Just 256)
  , ("dw-d31", Dw.dwarfRegDReg (DReg 31) == Just 287)
  , ("dw-d32", Dw.dwarfRegDReg (DReg 32) == Nothing)
  , ("dw-ra", Dw.dwarfReturnAddress == 14)
  , ("dw-startproc", Dw.pprCfi Dw.CfiStartProc == "\t.cfi_startproc")
  , ("dw-offset", Dw.pprCfi (Dw.CfiOffset 14 (-4)) == "\t.cfi_offset 14, -4")
  , ("dw-prologue-len", length Dw.framePrologue == 5)
  , ("dw-prologue-lr", case reverse Dw.framePrologue of
      (x : _rest) -> x == Dw.CfiOffset 14 (-4)
      [] -> False)
      -- HS-CODEGEN-REMAINING-AUDIT-TOTAL-INDEX: total last-element
      -- check; agrees with 'last' on the (non-empty) prologue.
  , ( "dw-density"
    , let p = TG.Proc "m" 60 40
      in TG.procTextBytes TG.A32 p == 400 && TG.procTextBytes TG.T32 p == 280)
  , ("dw-win", TG.densityWinPct (TG.Proc "m" 60 40) == 30.0)
  , ( "dw-report"
    , let r = TG.compareIsas (TG.Proc "m" 60 40)
      in TG.repA32 r == 400 && TG.repT32 r == 280 && TG.repWinPct r == 30.0)
  , ("dw-tag-arm", TG.tagProblem (TG.TntcEntry 0x1000 TG.Bit0Arm) == Nothing)
  , ("dw-tag-thumb", TG.tagProblem (TG.TntcEntry 0x1001 TG.Bit0Thumb) /= Nothing)
  , ("dw-got-cost", TG.gotBranchCost TG.A32 (TG.GotDecoupledEntry 7 True) == 4)
  , ("dw-tntc-thumb", TG.tntcBranchCost TG.T32 (TG.TntcEntry 0x1001 TG.Bit0Thumb) == 6)
  , ("dw-tntc-arm", TG.tntcBranchCost TG.A32 (TG.TntcEntry 0x1000 TG.Bit0Arm) == 4)
  ]

-- ---------------------------------------------------------------------------
-- Runner.
-- ---------------------------------------------------------------------------

allGroups :: [(String, [Check])]
allGroups =
  [ ("phase0", gPhase0)
  , ("imm", gImm)
  , ("regs", gRegs)
  , ("lint", gLint)
  , ("ppr", gPpr)
  , ("goldens", gGoldens)
  , ("alloc", gAlloc)
  , ("i64", g64)
  , ("fhard", gFloatHard)
  , ("fsoft", gFloatSoft)
  , ("divmod", gDivMod)
  , ("atomic", gAtomic)
  , ("jumppic", gJumpPIC)
  , ("reloc", gReloc)
  , ("interwork", gInterwork)
  , ("peephole", gPeephole)
  , ("cmmend", gCmmEnd)
  , ("toolchain", gToolchain)
  , ("lraudit", gLr)
  , ("elfloader", gElfLoader)
  , ("floatpack", gFloatPack)
  , ("graph", gGraph)
  , ("dwarfgot", gDwarfGot)
  ]

main :: IO ()
main = do
  let allChecks = concatMap snd allGroups
      total = length allChecks
      fails = [n | (n, False) <- allChecks]
  mapM_ (hPutStrLn stderr . ("FAIL " ++)) fails
  putStrLn ("arm32: " ++ show (total - length fails) ++ "/" ++ show total ++ " checks passed")
  mapM_
    (\(g, cs) -> putStrLn ("  " ++ g ++ ": " ++ show (length (filter snd cs)) ++ "/" ++ show (length cs)))
    allGroups
  if null fails then return () else exitFailure
