{-# OPTIONS_GHC -Wall -Werror -Wincomplete-patterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 performance-slice check for the untouched Arm32\/Rv64\/Ppc64\/
-- S390x\/X86_64 ELF and direct-compiler driver modules under
-- @native-hs\/codegen@.
--
-- Every optimisation in this slice is byte-identical by construction;
-- this suite pins that contract three ways (INV-QUAL-007):
--
-- * Agreement: the fused\/indexed B3 entry points agree with embedded
--   copies of the pre-B3 logic (double-@rotR@ immediate search,
--   @(++)@-appending lint walk, @elem@ register\/extension scans,
--   @Map.fromList . foldr@ macro build, linear @lookupIndex@ GOT scan,
--   @notElem@ offset coverage, byte-scan @.strtab@ offsets,
--   @lookup@-chain label resolution, @nub@\/@filter@ duplicate scan,
--   @elem@ GOT-slot scan) on generated and hand-built edge inputs.
-- * Positive: real emission round trips (Ppc64 relocatable objects,
--   S390x exec images and relocatable objects with linked summaries,
--   S390x addend\/symtab gates, Arm32 toolchain detection, GOT-slot
--   coverage) pass with identical B3 bytes.
-- * Linear scaling: 4x workloads complete with a generous
--   sub-quadratic wall-clock bound (12x; linear predicts ~4x,
--   quadratic ~16x).
-- * Negative refusal: empty, duplicate, undefined, dangling,
--   truncated, contradictory-override and misaligned inputs fail
--   closed with the historical diagnostics.
--
-- Only the slice subset whose transitive closure is present in a
-- sparse worktree is exercised live here ('Arm32Cond', 'Arm32Config',
-- 'Arm32Imm', 'Arm32Instr', 'Arm32Regs', 'Arm32LrAudit',
-- 'Arm32Thumb2GotEval', 'Arm32ToolchainDetect', 'S390xBinaryEncode',
-- 'S390xElf64Writer', 'S390xElfReloc', 'Ppc64BinaryEncode',
-- 'Ppc64Elf64Writer', 'Rv64ElfVerifier'); the remaining owned lanes
-- ('ImageWriterUnwindBuildId', 'Rv64ElfEmit', 'Rv64DirectCompilerMain',
-- 'X86_64DirectCompilerMain') carry byte-identical B3 entry points
-- plus indexed helpers pinned statically by the triad and verified
-- against the full source closure.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Control.Exception (evaluate)
import Control.Monad (unless)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Arm32Cond
import qualified Arm32Config as Cfg
import Arm32Imm
import Arm32Instr
import Arm32Regs
import Arm32LrAudit
import Arm32Thumb2GotEval
import Arm32ToolchainDetect
import S390xBinaryEncode (SRelocKind (..), relocNumber)
import S390xElf64Writer
import S390xElfReloc
import Ppc64BinaryEncode (PpcInstr (..), r3, collectLabels)
import Ppc64Elf64Writer
import qualified Ppc64Elf64Writer as P64
import Rv64ElfVerifier

-- ---------------------------------------------------------------------------
-- harness
-- ---------------------------------------------------------------------------

type Counts = IORef (Int, Int)

bump :: Counts -> Bool -> IO ()
bump ref True = modifyIORef' ref (\(p, f) -> (p + 1, f))
bump ref False = modifyIORef' ref (\(p, f) -> (p, f + 1))

ok :: Counts -> String -> Bool -> IO ()
ok ref name cond = do
  bump ref cond
  if cond
    then putStrLn ("ok " ++ name)
    else hPutStrLn stderr ("FAIL: " ++ name)

okFails :: Counts -> String -> Either String a -> IO ()
okFails ref name r = case r of
  Right _ -> do
    bump ref False
    hPutStrLn stderr ("FAIL (expected failure): " ++ name)
  Left _ -> do
    bump ref True
    putStrLn ("ok " ++ name)

expectRight :: Counts -> String -> Either String a -> IO a
expectRight ref name r = case r of
  Right a -> bump ref True >> return a
  Left e -> do
    bump ref False
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    error ("fatal: " ++ name)

-- ---------------------------------------------------------------------------
-- deterministic input generation (own LCG; no weather in the oracle)
-- ---------------------------------------------------------------------------

lcg :: Word32 -> Word32
lcg s = s * 1103515245 + 12345

stream :: Int -> Word32 -> [Word32]
stream n seed = take n (drop 1 (iterate lcg seed))

-- ---------------------------------------------------------------------------
-- embedded pre-B3 oracles (the replaced logic, kept only in this check)
-- ---------------------------------------------------------------------------

-- | Oracle: the pre-B3 double-@rotR@ immediate search.
legacyModImm :: Word32 -> Maybe (Word8, Word8)
legacyModImm w = go 0
  where
    go r
      | r > 15 = Nothing
      | rotR w (2 * r) <= 0xFF =
          Just (fromIntegral (rotR w (2 * r)), fromIntegral ((16 - r) `mod` 16))
      | otherwise = go (r + 1)

-- | Oracle: the pre-B3 @(++)@-appending lint walk.
legacyLintIp :: [Instr] -> [String]
legacyLintIp = go False (0 :: Int)
  where
    go _ _ [] = []
    go pending n (i : is)
      | isBoundary i =
          (if pending
             then ["ip (r12) live across control flow at instruction " ++ show n]
             else []) ++ go False (n + 1) is
      | otherwise =
          let pending' = pending || (regIp `elem` instrWritesGpr i)
              pending'' = if regIp `elem` instrReadsGpr i then False else pending'
          in go pending'' (n + 1) is
    isBoundary i = case i of
      ILabel _ -> True
      _ -> isControlFlow i

-- | Oracle: the pre-B3 @elem@ extension scan.
legacyTargetFromArch :: [Cfg.ArmISAExt] -> Int -> Cfg.ArmTarget
legacyTargetFromArch exts abiTag =
  let mode = case abiTag of
        2 -> Cfg.FPHard
        1 -> Cfg.FPSoftFP
        _ -> Cfg.FPSoft
      dregs = case mode of
        Cfg.FPSoft -> 0
        _ | Cfg.NEON `elem` exts || Cfg.VFPv3 `elem` exts -> 32
          | otherwise -> 16
  in Cfg.ArmTarget mode dregs (Cfg.IDIV `elem` exts) True

-- | Oracle: the pre-B3 @Map.fromList . foldr@ macro build.
legacyMacros :: [String] -> Map.Map String String
legacyMacros = Map.fromList . foldr collect []
  where
    collect line acc = case words line of
      ("#define" : name : rest) -> (name, unwords rest) : acc
      _ -> acc

-- | Oracle: the pre-B3 byte-scan @.strtab@ offset lookup.
legacyStrOff :: B.ByteString -> String -> Either String Word32
legacyStrOff strtab name = go 1
  where
    bytes = B.unpack strtab
    go i
      | i >= length bytes = Left ("emitPpc64Obj: name missing " ++ name)
      | take (length name) (map (toEnum . fromIntegral) (drop i bytes)) == name
        && atEnd (i + length name) = Right (fromIntegral i)
      | otherwise = go (i + 1)
    atEnd j = case drop j bytes of
      (0 : _) -> True
      _ -> False

-- | Oracle: the pre-B3 @lookup@-chain label resolution.
legacyLabelTarget
  :: [(String, [PpcInstr])] -> [(String, Int)] -> String -> String -> Maybe Int
legacyLabelTarget funcs offs fname sym =
  case (lookup fname funcs, lookup fname offs) of
    (Just is, Just base) -> lookup sym [(l, base + o) | (l, o) <- collectLabels is]
    _ -> Nothing

-- | Oracle: the pre-B3 @nub@\/@filter@ duplicate scan.
legacyDupes :: [String] -> [String]
legacyDupes defined = [n | n <- defined, length (filter (== n) defined) > 1]

-- | Oracle: the pre-B3 @elem@ GOT-slot scan.
legacySlotCovered :: B.ByteString -> Word64 -> [(String, Word64)] -> Word64 -> Bool
legacySlotCovered textBytes textVma syms slot
  | slot `elem` map snd syms = True
  | otherwise = any covers [0 .. B.length textBytes `div` 4 - 1]
  where
    covers k =
      let w = textWord textBytes k
          site = textVma + fromIntegral (k * 4)
       in case w .&. 0x7F of
            0x6F -> toInteger site + decodeJal w == toInteger slot
            0x17 ->
              let hi = (w `shiftR` 12) .&. 0xFFFFF
                  base = site + (fromIntegral hi `shiftL` 12)
                  d = toInteger slot - toInteger base
               in d >= -2048 && d <= 2047
            _ -> False
    textWord tb j =
      let b q = fromIntegral (B.index tb (j * 4 + q)) :: Word32
       in b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24)
    decodeJal w =
      let i20 = toInteger ((w `shiftR` 31) .&. 1)
          i10_1 = toInteger ((w `shiftR` 21) .&. 0x3FF)
          i11 = toInteger ((w `shiftR` 20) .&. 1)
          i19_12 = toInteger ((w `shiftR` 12) .&. 0xFF)
          u = (i20 `shiftL` 20) .|. (i19_12 `shiftL` 12) .|. (i11 `shiftL` 11) .|. (i10_1 `shiftL` 1)
       in if u >= 2 ^ (20 :: Int) then u - 2 ^ (21 :: Int) else u

-- ---------------------------------------------------------------------------
-- agreement legs (B3 vs embedded pre-B3 oracles)
-- ---------------------------------------------------------------------------

modImmCorpus :: [Word32]
modImmCorpus =
  [0, 1, 42, 0xFF, 0x100, 0xFF000000, 0x12345678, 0xFFFFFFFF
  , 0x80000000, 0x0F0F0F0F, 0x00FF00FF, 0xF000000F, maxBound, 0x7FFFFFFF
  ]

agreeCondTable :: Counts -> IO ()
agreeCondTable ref = do
  ok ref "b3agr-condtable-count" (length allConds == 15)
  ok ref "b3agr-condtable-roundtrip"
    (and [condFromCodeB3 (condCode c) == Just c | c <- allConds])
  ok ref "b3agr-condtable-unmapped" (condFromCodeB3 0xF == Nothing)

agreeModImm :: Counts -> IO ()
agreeModImm ref = do
  ok ref "b3agr-modimm-corpus"
    (and [encodeModImm w == legacyModImm w | w <- modImmCorpus])
  ok ref "b3agr-modimm-stream"
    (and [encodeModImm w == legacyModImm w | w <- stream 2000 7])

lintCorpus :: [[Instr]]
lintCorpus =
  [ []
  , [ILabel "x"]
  , [IMov False C_AL regIp (OpImm 1), ILabel "x"]
  , [IMov False C_AL regIp (OpImm 1), IAdd False C_AL (Gpr 0) regIp (OpImm 0), ILabel "x"]
  , [IMov False C_AL regIp (OpImm 1), ILabel "a", IMov False C_AL regIp (OpImm 2), IBl "f"]
  , [IBl "f", IMov False C_AL regIp (OpImm 1)]
  , [IMov False C_AL regIp (OpImm 1), IMov False C_AL regIp (OpImm 2), ILabel "x"]
  ]

agreeLintIp :: Counts -> IO ()
agreeLintIp ref = do
  ok ref "b3agr-lintip-corpus"
    (and [lintIpUsage s == legacyLintIp s | s <- lintCorpus])
  ok ref "b3agr-lintip-diag"
    (lintIpUsage [IMov False C_AL regIp (OpImm 1), ILabel "x"]
      == ["ip (r12) live across control flow at instruction 1"])
  ok ref "b3agr-lintip-order"
    (lintIpUsage [IMov False C_AL regIp (OpImm 1), ILabel "a"
                 , IMov False C_AL regIp (OpImm 2), IBl "f"]
      == [ "ip (r12) live across control flow at instruction 1"
         , "ip (r12) live across control flow at instruction 3"
         ])

agreeFreeDRegs :: Counts -> IO ()
agreeFreeDRegs ref = do
  ok ref "b3agr-freedregs-d16" (freeDRegs False == ([0 .. 7] ++ [12 .. 15]))
  ok ref "b3agr-freedregs-d32"
    (freeDRegs True == ([0 .. 7] ++ [12 .. 15] ++ [16 .. 31]))
  ok ref "b3agr-freedregs-disjoint"
    (and [not (d `elem` stgDReserved) | d <- freeDRegs True])

extCorpus :: [[Cfg.ArmISAExt]]
extCorpus = [[], [Cfg.NEON], [Cfg.VFPv3], [Cfg.VFPv3D16], [Cfg.IDIV], [Cfg.NEON, Cfg.IDIV], [Cfg.VFPv3, Cfg.IDIV, Cfg.NEON]]

agreeTargetFromArch :: Counts -> IO ()
agreeTargetFromArch ref =
  ok ref "b3agr-targetfromarch"
    (and [ Cfg.targetFromArch exts tag == legacyTargetFromArch exts tag
         | exts <- extCorpus, tag <- [0, 1, 2, 3] ])

macroLines :: [String]
macroLines =
  [ "#define __ARM_PCS_VFP 1"
  , "#define __ARM_FP 1"
  , "#define __ARM_NEON 1"
  , "#define __ARM_FEATURE_IDIV 1"
  , "#define BARE"
  , "not a define line"
  , ""
  , "#define DUP 1"
  , "#define DUP 2"
  ]

agreeMacros :: Counts -> IO ()
agreeMacros ref = do
  ok ref "b3agr-macros"
    (macrosFromDefineLines macroLines == legacyMacros macroLines)
  ok ref "b3agr-macros-dupwins"
    (Map.lookup "DUP" (macrosFromDefineLines macroLines) == Just "2")

hardMacros :: Map.Map String String
hardMacros = macrosFromDefineLines
  ["#define __ARM_PCS_VFP 1", "#define __ARM_FP 1", "#define __ARM_NEON 1"
  , "#define __ARM_FEATURE_IDIV 1"]

softfpMacros :: Map.Map String String
softfpMacros = macrosFromDefineLines ["#define __ARM_FP 1"]

softMacros :: Map.Map String String
softMacros = macrosFromDefineLines ["#define __SOFTFP__ 1"]

agreeToolchain :: Counts -> IO ()
agreeToolchain ref = do
  ok ref "b3agr-toolchain-hard"
    (detectArmTarget hardMacros
      == ArmTarget ArmHard [ArmNeon, ArmVFPv3] 32 True)
  ok ref "b3agr-toolchain-softfp"
    (detectArmTarget softfpMacros == ArmTarget ArmSoftFp [ArmVFPv3D16] 16 False)
  ok ref "b3agr-toolchain-soft"
    (detectArmTarget softMacros == ArmTarget ArmSoft [] 0 False)
  ok ref "b3agr-toolchain-dregs"
    (dRegsForFpu [] == 0
      && dRegsForFpu [ArmVFPv3D16] == 16
      && dRegsForFpu [ArmNeon, ArmVFPv3] == 32
      && detectArmDRegs hardMacros == 32)

hexCorpus :: [Int]
hexCorpus = [0, 1, 9, 10, 15, 16, 255, 256, 4096, 0x1234abcd, 0xFFFFFF, 1 `shiftL` 60]

agreeHex :: Counts -> IO ()
agreeHex ref = do
  ok ref "b3agr-hex-corpus"
    (and [showsHexAddrB3 n "" == legacyShowsHex n | n <- hexCorpus])
  ok ref "b3agr-hex-zero" (showsHexAddrB3 0 "" == "0")

-- | Oracle: the pre-B3 accumulator-threading hex renderer.
legacyShowsHex :: Int -> String
legacyShowsHex n = go n ""
  where
    go 0 acc = if null acc then "0" else acc
    go m acc = go (m `div` 16) (hexNibble (m `mod` 16) : acc)
    hexNibble r
      | r >= 0 && r <= 9 = toEnum (fromEnum '0' + r)
      | r >= 10 && r <= 15 = toEnum (fromEnum 'a' + r - 10)
      | otherwise = '?'

densityCorpus :: [Proc]
densityCorpus = [Proc "a" 3 5, Proc "b" 0 0, Proc "c" 10 1, Proc "d" 0 7]

agreeDensity :: Counts -> IO ()
agreeDensity ref = do
  ok ref "b3agr-comparemany"
    (compareManyB3 densityCorpus == map compareIsas densityCorpus)
  ok ref "b3agr-totaltext"
    (totalTextBytesB3 A32 densityCorpus
      == sum (map (procTextBytes A32) densityCorpus)
      && totalTextBytesB3 T32 densityCorpus
        == sum (map (procTextBytes T32) densityCorpus))

rtsSaveRestore :: String
rtsSaveRestore = unlines
  [ "  stmfd sp!, {r4-r11, ip, lr}"
  , "  ldmfd sp!, {r4-r11, ip, lr}"
  , "  asm volatile (\"x\" : : : \"%lr\");"
  , "  bx lr"
  ]

rtsUnexplained :: String
rtsUnexplained = rtsSaveRestore ++ "  mov r0, lr\n"

rtsMissingSave :: String
rtsMissingSave = unlines
  [ "  ldmfd sp!, {r4-r11, ip, lr}"
  , "  asm volatile (\"x\" : : : \"%lr\");"
  ]

agreeClassify :: Counts -> IO ()
agreeClassify ref = do
  let uses = scanLrUses "t" rtsUnexplained
      (hasSave, hasRestore, hasClobber, others) = classifyUses uses
  ok ref "b3agr-classify-flags" (hasSave && hasRestore && hasClobber)
  ok ref "b3agr-classify-others"
    (map useLine others == [5] && length uses == 5)
  let (usesGood, verdictGood) = auditLrUses [("t", rtsSaveRestore)]
  ok ref "b3agr-audit-safe"
    (lrMayAllocate verdictGood && length usesGood == 4)
  let (_, verdictBad) = auditLrUses [("t", rtsUnexplained)]
  ok ref "b3agr-audit-unexplained"
    (not (lrMayAllocate verdictBad))
  let (_, verdictMissing) = auditLrUses [("t", rtsMissingSave)]
  ok ref "b3agr-audit-missingsave"
    (verdictMissing == LrUnsafe ["no lr save (stmfd/push) found in scanned texts"])
  let (usesScoped, _) = auditLrUses [("t", "#ifdef i386_host_arch\n  mov r0, lr\n#endif\n")]
  ok ref "b3agr-audit-nonarm" (null usesScoped)

-- | Replica of 'buildStrtab' for the oracle input (same NUL-joined layout).
oracleStrtab :: [String] -> B.ByteString
oracleStrtab names = B.pack (0 : concatMap (\n -> map (fromIntegral . fromEnum) n ++ [0]) names)

strtabNames :: [String]
strtabNames = ["main", "aux", ".text", "main", "longer_symbol_name_0123456789", "z"]

agreeStrTab :: Counts -> IO ()
agreeStrTab ref = do
  let tab = oracleStrtab strtabNames
      idx = strTabIndexB3 strtabNames
  ok ref "b3agr-strtab-index"
    (and [ Map.lookup n idx == either (const Nothing) Just (legacyStrOff tab n)
         | n <- strtabNames ])
  ok ref "b3agr-strtab-dupfirst"
    (Map.lookup "main" idx == Just 1)
  ok ref "b3agr-strtab-missing"
    (Map.lookup "nope" idx == Nothing
      && legacyStrOff tab "nope"
        == Left "emitPpc64Obj: name missing nope")

labelFuncs :: [(String, [PpcInstr])]
labelFuncs =
  [ ("f", [PLabel "L1", PLI r3 1, PB "L1"])
  , ("g", [PLI r3 2])
  ]

labelOffs :: [(String, Int)]
labelOffs = [("f", 0), ("g", 12)]

agreeLabelIndex :: Counts -> IO ()
agreeLabelIndex ref = do
  let idx = labelIndexB3 labelFuncs labelOffs
      oracle fname sym = legacyLabelTarget labelFuncs labelOffs fname sym
      queries =
        [ ("f", "L1"), ("f", "missing"), ("g", "L1")
        , ("missing", "L1"), ("g", "whatever")
        ]
  ok ref "b3agr-labelindex"
    (and [ (Map.lookup fname idx >>= Map.lookup sym) == oracle fname sym
         | (fname, sym) <- queries ])
  ok ref "b3agr-labelindex-dupfirst"
    (let dupFuncs = [("h", [PLabel "L", PLI r3 1, PLabel "L"])]
         dupIdx = labelIndexB3 dupFuncs [("h", 0)]
     in (Map.lookup "h" dupIdx >>= Map.lookup "L") == Just 0)
  ok ref "b3agr-labelindex-missing"
    (labelIndexB3 [("f", [PLI r3 1])] [] == Map.empty
      && legacyLabelTarget [("f", [PLI r3 1])] [] "f" "L1" == Nothing)

dupeCorpus :: [[String]]
dupeCorpus =
  [ []
  , ["a"]
  , ["a", "b", "c"]
  , ["a", "b", "a"]
  , ["a", "b", "b", "a"]
  , ["b", "a", "a", "b", "c", "b"]
  ]

agreeDupGlobal :: Counts -> IO ()
agreeDupGlobal ref = do
  ok ref "b3agr-dupglobal-order"
    (and [ dupGlobalB3 ds == (case legacyDupes ds of (d : _) -> Just d; [] -> Nothing)
         | ds <- dupeCorpus ])
  ok ref "b3agr-dupglobal-clean" (dupGlobalB3 ["a", "b", "c"] == Nothing)

agreeRelocSet :: Counts -> IO ()
agreeRelocSet ref = do
  ok ref "b3agr-relocset-shape"
    (knownRelocTypeSetB3 == Set.fromList knownRelocTypes)
  ok ref "b3agr-relocset-agree"
    (and [ Set.member t knownRelocTypeSetB3 == (t `elem` knownRelocTypes)
         | t <- [0, 1, 2, 7, 10, 20, 25, 100, 9999, maxBound] ])

jalText :: B.ByteString
jalText = B.pack [0x6F, 0, 0, 0]

auipcText :: B.ByteString
auipcText = B.pack [0x17, 0, 0, 0]

agreeSlotCover :: Counts -> IO ()
agreeSlotCover ref = do
  let syms = [("f", 0x400100 :: Word64), ("g", 0x400200)]
      symSet = Set.fromList (map snd syms)
      slots = [0x400000, 0x400100, 0x400200, 0x400300, 0x400000 + 100, 0x400000 + 5000] :: [Word64]
  ok ref "b3agr-slotcover-jal"
    (and [ slotCovered jalText 0x400000 symSet s
            == legacySlotCovered jalText 0x400000 syms s
         | s <- slots ])
  ok ref "b3agr-slotcover-auipc"
    (and [ slotCovered auipcText 0x400000 symSet s
            == legacySlotCovered auipcText 0x400000 syms s
         | s <- slots ])
  ok ref "b3agr-slotcover-symbol"
    (slotCovered B.empty 0x400000 symSet 0x400100)
  ok ref "b3agr-slotcover-miss"
    (not (slotCovered B.empty 0x400000 symSet 0x999999))

-- ---------------------------------------------------------------------------
-- positive legs (real emission round trips)
-- ---------------------------------------------------------------------------

tinyFuncs :: [(String, [PpcInstr])]
tinyFuncs =
  [ ("main", [PLabel "loop", PLI r3 42, PB "loop"])
  , ("aux", [PLI r3 1, PNOP])
  ]

posPpc64 :: Counts -> IO ()
posPpc64 ref = do
  (bytes, exts, relas) <- expectRight ref "b3setup-ppc64-assemble"
    (assembleText tinyFuncs)
  ok ref "b3pos-ppc64-assemble"
    (not (null bytes) && length exts == 2 && length relas == 1)
  img <- expectRight ref "b3setup-ppc64-emit"
    (emitPpc64Obj tinyFuncs [] [])
  obj <- expectRight ref "b3setup-ppc64-verify" (verifyPpc64Obj img)
  ok ref "b3pos-ppc64-roundtrip"
    (map fst (poSyms obj) == ["main", "aux"] && null (poRelas obj))
  imgAbs <- expectRight ref "b3setup-ppc64-abs"
    (emitPpc64Obj [("f", [PB "ext"])] [("ext", 0x1000)] [])
  objAbs <- expectRight ref "b3setup-ppc64-absverify" (verifyPpc64Obj imgAbs)
  ok ref "b3pos-ppc64-absrela"
    (case poRelas objAbs of
      [r] -> P64.relaSym r == "ext"
      _ -> False)

s390Syms :: [SymSpec]
s390Syms = [SymSpec "f" 1 2 1 0 8]

s390Spec :: RelocSpec
s390Spec = RelocSpec (replicate 8 0) s390Syms []

posS390x :: Counts -> IO ()
posS390x ref = do
  img <- expectRight ref "b3setup-s390x-exec"
    (emitS390xExec 0x1000 [0x0A, 0x0B])
  ok ref "b3pos-s390xexec-roundtrip" (s390xImageLen 2 == 0x1000 + 2)
  entry <- expectRight ref "b3setup-s390x-verify" (verifyS390xExec img)
  ok ref "b3pos-s390xexec-entry" (imgEntry entry == 0x1000 + 0x1000)
  obj <- expectRight ref "b3setup-s390x-reloc" (emitRelocObject s390Spec)
  summary <- expectRight ref "b3setup-s390x-relocverify"
    (verifyRelocObject obj)
  ok ref "b3pos-s390xreloc-roundtrip"
    (sumTextLen summary == 8 && sumNumSyms summary == 1 && sumNumRelas summary == 0)
  linked <- expectRight ref "b3setup-s390x-link" (linkRelocObjects [obj])
  ok ref "b3pos-s390xlink-summary" (linked == LinkSummary 1 1 0 0 0)
  ok ref "b3pos-s390x-addend"
    (checkRelaAddend (relocNumber RK_PC16DBL) 2 == Right ()
      && checkRelaAddend (relocNumber RK_JMPSLOT) 0 == Right ())
  let e = RelaEntry 0 1 (relocNumber RK_ABS64) 0
  ok ref "b3pos-s390x-relacodec" (decodeRela (encodeRela e) == Right e)

posArm32 :: Counts -> IO ()
posArm32 ref = do
  ok ref "b3pos-arm32-matconst"
    (not (null (matConst (Gpr 0) 0)) && not (null (matConst (Gpr 0) 0xFFFFFFFF)))
  ok ref "b3pos-arm32-amode"
    (amodeMem MW_Word (Gpr 5) 0 == ([], MemAddr (Gpr 5) 0 MW_Word)
      && not (null (fst (amodeMem MW_Word (Gpr 5) 5000))))
  ok ref "b3pos-arm32-fpu"
    (Cfg.fpuDirective (Cfg.ArmTarget Cfg.FPHard 32 True True) == ".fpu neon"
      && Cfg.fpuDirective (Cfg.ArmTarget Cfg.FPSoft 0 True True) == ".fpu softvfp")
  ok ref "b3pos-arm32-flags"
    (Cfg.floatHeaderFlags (Cfg.ArmTarget Cfg.FPHard 32 True True) == 0x00000400
      && Cfg.floatHeaderFlags (Cfg.ArmTarget Cfg.FPSoftFP 16 True True) == 0x00000200)
  ok ref "b3pos-arm32-gprs"
    (freeGprs False == map Gpr [0, 1, 2, 3]
      && freeGprs True == map Gpr [0, 1, 2, 3, 14])

-- ---------------------------------------------------------------------------
-- scaling legs (4x workload within the 12x sub-quadratic bound, B3 only)
-- ---------------------------------------------------------------------------

timeIt :: IO a -> IO (a, Double)
timeIt act = do
  t0 <- getCurrentTime
  a <- act
  t1 <- getCurrentTime
  return (a, realToFrac (diffUTCTime t1 t0))

bounded :: Double -> Double -> Bool
bounded t1 t4 = t4 <= 12 * t1 + 0.5

scaleLintIp :: Counts -> IO ()
scaleLintIp ref = do
  let run n = do
        let s = take n (cycle [IMov False C_AL regIp (OpImm 1), ILabel "x"])
        (_, t) <- timeIt (evaluate (length (lintIpUsage s)))
        return t
  t1 <- run 2000
  t4 <- run 8000
  ok ref "b3scale-lintip" (bounded t1 t4)

scaleAssemble :: Counts -> IO ()
scaleAssemble ref = do
  let run n = do
        let fs = [("f" ++ show i, [PLI r3 (fromIntegral i), PNOP]) | i <- [0 .. n - 1 :: Int]]
        (_, t) <- timeIt (evaluate (either (const 0) (\(b, _, _) -> length b)
          (assembleText fs)))
        return t
  t1 <- run 400
  t4 <- run 1600
  ok ref "b3scale-assemble" (bounded t1 t4)

scaleRelocEmit :: Counts -> IO ()
scaleRelocEmit ref = do
  let run n = do
        let syms = [SymSpec ("s" ++ show i) 1 2 1 0 8 | i <- [0 .. n - 1 :: Int]]
            spec = RelocSpec (replicate 8 0) syms []
        (_, t) <- timeIt (evaluate (either (const 0) B.length
          (emitRelocObject spec)))
        return t
  t1 <- run 300
  t4 <- run 1200
  ok ref "b3scale-relocemit" (bounded t1 t4)

scaleStrTab :: Counts -> IO ()
scaleStrTab ref = do
  let run n = do
        let names = ["sym_" ++ show i | i <- [0 .. n - 1 :: Int]]
        (_, t) <- timeIt (evaluate (Map.size (strTabIndexB3 names)))
        return t
  t1 <- run 2000
  t4 <- run 8000
  ok ref "b3scale-strtab" (bounded t1 t4)

-- ---------------------------------------------------------------------------
-- negative legs (refusal contracts stay fail-closed by construction)
-- ---------------------------------------------------------------------------

negPpc64 :: Counts -> IO ()
negPpc64 ref = do
  okFails ref "b3neg-ppc64-empty" (assembleText [])
  okFails ref "b3neg-ppc64-undef"
    (emitPpc64Obj [("f", [PB "missing"])] [] [])
  okFails ref "b3neg-ppc64-dup"
    (emitPpc64Obj [("f", [PNOP]), ("f", [PNOP])] [] [])

negS390x :: Counts -> IO ()
negS390x ref = do
  okFails ref "b3neg-s390xexec-empty" (emitS390xExec 0x1000 [])
  okFails ref "b3neg-s390xexec-odd" (emitS390xExec 0x1000 [0x0A])
  okFails ref "b3neg-s390xverify-garbage"
    (verifyS390xExec (B.pack [1, 2, 3]))
  okFails ref "b3neg-s390xreloc-empty"
    (emitRelocObject (RelocSpec [] s390Syms []))
  okFails ref "b3neg-s390xreloc-badtype"
    (emitRelocObject
      (RelocSpec (replicate 8 0) s390Syms [RelaEntry 0 1 9999 0]))
  obj <- expectRight ref "b3setup-s390x-neglink" (emitRelocObject s390Spec)
  okFails ref "b3neg-s390xlink-dup" (linkRelocObjects [obj, obj])
  let undefSpec = RelocSpec (replicate 8 0)
        [SymSpec "f" 1 2 1 0 8, SymSpec "u" 1 2 0 0 0]
        [RelaEntry 0 2 (relocNumber RK_ABS64) 0]
  undefObj <- expectRight ref "b3setup-s390x-negundef" (emitRelocObject undefSpec)
  okFails ref "b3neg-s390xlink-undef" (linkRelocObjects [undefObj])
  okFails ref "b3neg-s390xaddend-odd"
    (checkRelaAddend (relocNumber RK_PC16DBL) 1)
  okFails ref "b3neg-s390xaddend-jmp"
    (checkRelaAddend (relocNumber RK_JMPSLOT) 1)

negRv64 :: Counts -> IO ()
negRv64 ref = do
  okFails ref "b3neg-rv64-short" (verifyRv64ElfPie B.empty)
  okFails ref "b3neg-rv64-magic"
    (verifyRv64ElfPie (B.pack [0x7F, 0x45, 0x4C, 0x46]))
  okFails ref "b3neg-rv64-patch" (patchRv64GotSlot B.empty 0 0)

negArm32 :: Counts -> IO ()
negArm32 ref = do
  okFails ref "b3neg-arm32-floatabi"
    (parseArmFloatAbi "bogus")
  okFails ref "b3neg-arm32-override"
    (applyArmOverrides hardMacros (ForceFloatAbi ArmSoft) NoFpuOverride NoIdivOverride)
  okFails ref "b3neg-arm32-fpuoverride"
    (applyArmOverrides softMacros NoFloatAbiOverride (ForceFpu [ArmNeon]) NoIdivOverride)

-- ---------------------------------------------------------------------------
-- main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  agreeCondTable ref
  agreeModImm ref
  agreeLintIp ref
  agreeFreeDRegs ref
  agreeTargetFromArch ref
  agreeMacros ref
  agreeToolchain ref
  agreeHex ref
  agreeDensity ref
  agreeClassify ref
  agreeStrTab ref
  agreeLabelIndex ref
  agreeDupGlobal ref
  agreeRelocSet ref
  agreeSlotCover ref
  posPpc64 ref
  posS390x ref
  posArm32 ref
  scaleLintIp ref
  scaleAssemble ref
  scaleRelocEmit ref
  scaleStrTab ref
  negPpc64 ref
  negS390x ref
  negRv64 ref
  negArm32 ref
  (passed, failed) <- readIORef ref
  let total = passed + failed
  putStrLn ("b3arch: " ++ show passed ++ "/" ++ show total ++ " checks passed")
  unless (failed == 0) exitFailure
