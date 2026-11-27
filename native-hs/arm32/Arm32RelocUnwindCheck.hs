-- SPDX-License-Identifier: Apache-2.0
-- | Standalone ELF32 relocation/unwind verifier and instruction-encoding
-- simulator for the ARMv7-A NCG slice (Class M).
--
-- With no arguments this runs the internal @+@ \/ @-@ \/ regression
-- triad (see Note [ARM32 relocation bounds] in 'Arm32RelocEncode'):
-- exact binary word goldens and relocation outcomes that failed before
-- the fix (regression), valid boundary and real-corpus inputs
-- (positive @+@), and out-of-range \/ misaligned \/ corrupt inputs that
-- must fail closed deterministically (negative @-@).
--
-- With file arguments each file is classified through the real
-- section\/relocation verifier ('Elf32Verifier.verifyElf32'):
-- @VERIFY-OK@ or @VERIFY-REJECT@. @--dump-good PATH@ writes a
-- known-good image for differential harnesses.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits (shiftR)
import Data.Either (isLeft)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Arm32BinaryEncode (decodeMovwAddend, relocNumber)
import Arm32Cond (Cond (..))
import Arm32Dwarf (CfiDirective (..))
import Arm32ElfInterwork (LinkResult (..), SymInfo (..), applyReloc)
import Arm32Instr (Instr (..), RelocKind (..))
import Arm32Regs (Gpr (..), MemAddr (..), MemWidth (..), regLr)
import Arm32RelocEncode
import Arm32SimOracle (Mem, StopReason (..), loadProc, readReg, runProc)
import Arm32UnwindTables
import Elf32Verifier (eiEntry, parseElf32, verifyElf32)
import Elf32Writer (elf32BaseUnslid, emitElf32PIE)

-- | One named check.
type Check = (String, Bool)

-- | Pass iff the value is a 'Right' equal to the golden word.
isGolden :: String -> Either String Word32 -> Word32 -> Check
isGolden name got want = (name, got == Right want)

-- | Pass iff the value is a 'Left' (fails closed).
isReject :: String -> Either String a -> Check
isReject name got = (name, isLeft got)

-- Regression: exact binary word encodings (every word below was
-- cross-checked against the ARM ARM field layout; the signed MOVW
-- addend case is the Phase-0 unsigned-decode bug repro).
gRegression :: [Check]
gRegression =
  [ isGolden "regression: MOVW r0,#0x1234 word" (encodeMovAbs False (Gpr 0) 0x1234) 0xE3010234
  , isGolden "regression: MOVT r0,#0x5678 word" (encodeMovAbs True (Gpr 0) 0x56780000) 0xE3450678
  , isGolden "regression: MOVT r7,#0xDEAD word" (encodeMovAbs True (Gpr 7) 0xDEADBEEF) 0xE34D7EAD
  , isGolden "regression: BL +0 word" (encodeBranchReloc RK_CALL 0xE0000000 0x10000 0x10000 0) 0xEB000000
  , isGolden "regression: B loop -8 word" (encodeBranchReloc RK_JUMP24 0xE0000000 0x10008 0x10000 0) 0xEAFFFFFE
  , ("regression: signed MOVW addend -8 decodes", decodeMovwAddend 0xE30F0FF8 == -8)
  , ("regression: signed MOVW addend -1 decodes", decodeMovwAddend 0xE30FFFFF == -1)
  , ("regression: branch offset -8 decodes", decodeBranchOffset 0xEAFFFFFE == -8)
  , ("regression: AAELF32 relocation numbers", relocNumber RK_CALL == 28 && relocNumber RK_JUMP24 == 29 && relocNumber RK_MOVW_ABS_NC == 43 && relocNumber RK_MOVT_ABS == 44)
  , ("regression: applyReloc CALL agrees on range", case applyReloc RK_CALL (SymInfo 0x10000 False) 0x10000 0 0xEBFFFFFE of { Patched _ -> True; NeedsVeneer -> False; RelocError _ -> False })
  ]

-- Positive (+): valid boundary and real-corpus inputs across the
-- repaired paths.
gPositive :: [Check]
gPositive =
  [ isGolden "positive (+): branch +max (32MB-4)" (encodeBranchReloc RK_CALL 0xE0000000 0x10000 (0x10000 + 33554428) 0) 0xEB7FFFFF
  , ("positive (+): branch -max (32MB) low field", encodeBranchReloc RK_JUMP24 0xE0000000 0x2000000 (0x2000000 - 33554432) 0 == Right 0xEA800000)
  , ("positive (+): lit pool word +4095 reachable", litPoolOffset LP_Word 0x10000 (0x10008 + 4095) == Right 4095)
  , ("positive (+): lit pool word -4095 reachable", litPoolOffset LP_Word 0x10000 (0x10008 - 4095) == Right (-4095))
  , ("positive (+): lit pool half +255 reachable", litPoolOffset LP_Half 0x10000 (0x10008 + 255) == Right 255)
  , ("positive (+): lit pool vfp +1020 reachable", litPoolOffset LP_Vfp 0x10000 (0x10008 + 1020) == Right 1020)
  , ("positive (+): litPoolRange word boundary", litPoolRange LP_Word == (-4095, 4095))
  , ("positive (+): litPoolRange vfp boundary", litPoolRange LP_Vfp == (-1020, 1020))
  , isGolden "positive (+): MOVW_PREL slice" (encodeMovPrel False (Gpr 2) 0x20000 0x10000 0) 0xE3002000
  , isGolden "positive (+): MOVT_PREL slice" (encodeMovPrel True (Gpr 2) 0x20000 0x10000 0) 0xE3402001
  , ("positive (+): prel31 +max round-trips", roundTripPrel31 0x1000 (0x1000 + 0x3FFFFFFF))
  , ("positive (+): prel31 -max round-trips", roundTripPrel31 0x40001000 0x1000)
  , ("positive (+): exidx CANTUNWIND round-trips", roundTripExidx 0x20000 [ExCantUnwind 0x10000, ExCantUnwind 0x10020])
  , ("positive (+): exidx extab round-trips", roundTripExidx 0x20000 [ExExtab 0x10000 0x30000])
  , ("positive (+): CFI frame directives", cfiForFrame (FrameShape 8 [Gpr 4, Gpr 11, Gpr 14])
      == Right [CfiStartProc, CfiDefCfa 13 0, CfiDefCfaOffset 20, CfiOffset 4 (-20), CfiOffset 11 (-16), CfiOffset 14 (-12), CfiEndProc])
  , ("positive (+): ELF32 image verifies clean", goodImageVerifies)
  , ("positive (+): simulator MOVW+MOVT materialises", simMovwt == Right 0x12345678)
  , ("positive (+): simulator LDR literal loads", simLdrLiteral == Right 0xDEAD1234)
  ]
  where
    roundTripPrel31 :: Word32 -> Word32 -> Bool
    roundTripPrel31 place target = case encodePrel31 place target of
      Left _ -> False
      Right slot -> decodePrel31 place slot == Right target
    roundTripExidx :: Word32 -> [ExidxEntry] -> Bool
    roundTripExidx addr entries = case buildExidxSection addr entries of
      Left _ -> False
      Right ws -> decodeAll addr (pairs ws) == Right entries
    pairs :: [a] -> [(a, a)]
    pairs (a : b : rest) = (a, b) : pairs rest
    pairs _ = []
    decodeAll :: Word32 -> [(Word32, Word32)] -> Either String [ExidxEntry]
    decodeAll addr = mapM (\(i, w) -> decodeExidxEntry (addr + fromIntegral (i * 8)) w) . zip [0 :: Int ..]

-- Negative (-): corrupt, out-of-range and misaligned inputs fail closed.
gNegative :: [Check]
gNegative =
  [ isReject "negative (-): branch +32MB overflows" (encodeBranchReloc RK_CALL 0xE0000000 0x10000 (0x10000 + 33554432) 0)
  , isReject "negative (-): branch -32MB-4 overflows" (encodeBranchReloc RK_JUMP24 0xE0000000 0x2000000 (0x2000000 - 33554436) 0)
  , isReject "negative (-): misaligned branch target" (encodeBranchReloc RK_CALL 0xE0000000 0x10000 0x10002 0)
  , isReject "negative (-): non-branch kind rejected" (encodeBranchReloc RK_ABS32 0xE0000000 0x10000 0x10000 0)
  , isReject "negative (-): stray cond low bits" (encodeBranchReloc RK_CALL 0xE0000001 0x10000 0x10000 0)
  , isReject "negative (-): MOVW r15 unpredictable" (encodeMovAbs False (Gpr 15) 0x1234)
  , isReject "negative (-): MOVT r16 invalid" (encodeMovAbs True (Gpr 16) 0x1234)
  , isReject "negative (-): MOVW negative register" (encodeMovAbs False (Gpr (-1)) 0x1234)
  , isReject "negative (-): lit pool word +4096" (litPoolOffset LP_Word 0x10000 (0x10008 + 4096))
  , isReject "negative (-): lit pool half +256" (litPoolOffset LP_Half 0x10000 (0x10008 + 256))
  , isReject "negative (-): misaligned VLDR pool ref" (litPoolOffset LP_Vfp 0x10000 (0x10008 + 1018))
  , isReject "negative (-): misaligned pool base" (planLiteralPool 0x10001 [1, 2])
  , isReject "negative (-): truncated ELF rejected" (parseElf32 (B.pack [0x7F, 0x45, 0x4C]))
  , ("negative (-): bad magic rejected", isLeft (parseElf32 badMagic) && (not . null) (verifyElf32 badMagic))
  , isReject "negative (-): prel31 +1GB overflows" (encodePrel31 0x1000 (0x1000 + 0x40000000))
  , isReject "negative (-): prel31 bit31 decode" (decodePrel31 0x1000 0x80000000)
  , isReject "negative (-): exidx empty table" (buildExidxSection 0x20000 [])
  , isReject "negative (-): exidx unsorted table" (buildExidxSection 0x20000 [ExCantUnwind 0x10020, ExCantUnwind 0x10000])
  , isReject "negative (-): exidx duplicate fn" (buildExidxSection 0x20000 [ExCantUnwind 0x10000, ExCantUnwind 0x10000])
  , isReject "negative (-): extab collides CANTUNWIND" (encodeExidxEntry 0x20000 (ExExtab 0x10000 0x20005))
  , isReject "negative (-): frame negative adjust" (cfiForFrame (FrameShape (-4) [Gpr 4]))
  , isReject "negative (-): frame unaligned adjust" (cfiForFrame (FrameShape 6 [Gpr 4]))
  , isReject "negative (-): frame duplicate register" (cfiForFrame (FrameShape 0 [Gpr 4, Gpr 4]))
  , isReject "negative (-): frame r0 not savable" (cfiForFrame (FrameShape 0 [Gpr 0]))
  , isReject "negative (-): frame r15 not savable" (cfiForFrame (FrameShape 0 [Gpr 15]))
  ]

-- A known-good image shared by the positive check, @--dump-good@ and
-- the python triad's file-mode probes.
goodImage :: Either String B.ByteString
goodImage = emitElf32PIE [0xE12FFF1E, 0xE3A0002A] [] [0x11000] [("main", 0x11000)]

goodImageVerifies :: Bool
goodImageVerifies = case goodImage of
  Left _ -> False
  Right bs -> null (verifyElf32 bs) && either (const False) ((== elf32BaseUnslid + 0x1000) . eiEntry) (parseElf32 bs)

badMagic :: B.ByteString
badMagic = case goodImage of
  Left _ -> B.pack [0x00, 0x45, 0x4C, 0x46]
  Right bs -> B.cons 0x00 (B.drop 1 bs)

-- Instruction-encoding simulator probes through the real oracle.
-- The simulator executes the exact words under test; a wrong encoding
-- (bad field, bad offset) shows up as a wrong register, not a crash.
simMovwt :: Either String Word32
simMovwt = do
  prog <- loadProc 0x10000
    [ ILabel "entry"
    , IMovw (Gpr 0) 0x5678
    , IMovt (Gpr 0) 0x1234
    , IBxReg regLr
    ] [] Map.empty
  let (cpu, stop) = runProc prog "entry" 4000 [] Map.empty
  case stop of
    SR_Finished -> Right (readReg cpu 0)
    _ -> Left ("simMovwt stop: " ++ show stop)

-- | Little-endian 4-byte memory image of one word at an address.
wordMem :: Word32 -> Word32 -> Mem
wordMem addr w = Map.fromList
  [ (addr, fromIntegral w)
  , (addr + 1, fromIntegral (w `shiftR` 8))
  , (addr + 2, fromIntegral (w `shiftR` 16))
  , (addr + 3, fromIntegral (w `shiftR` 24))
  ]

simLdrLiteral :: Either String Word32
simLdrLiteral = do
  prog <- loadProc 0x10000
    [ ILabel "entry"
    , ILdr MW_Word C_AL (Gpr 0) (MemAddr (Gpr 15) 0 MW_Word)
    , IBxReg regLr
    ] [] Map.empty
  -- The LDR sits at 0x10000, so the ARM PC reads 0x10008 and offset 0
  -- lands exactly on the pool slot behind the BX.
  let mem = wordMem 0x10008 0xDEAD1234
      (cpu, stop) = runProc prog "entry" 4000 [] mem
  case stop of
    SR_Finished -> Right (readReg cpu 0)
    _ -> Left ("simLdrLiteral stop: " ++ show stop)

-- File classification mode: verify real images section by section.
classifyFile :: FilePath -> IO ()
classifyFile path = do
  bs <- B.readFile path
  case verifyElf32 bs of
    [] -> putStrLn ("VERIFY-OK " ++ path)
    (err : _) -> putStrLn ("VERIFY-REJECT " ++ path ++ ": " ++ err)

dumpGood :: FilePath -> IO Bool
dumpGood path = case goodImage of
  Left err -> do
    hPutStrLn stderr ("dump-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

allChecks :: [Check]
allChecks = gRegression ++ gPositive ++ gNegative

runSuite :: IO Bool
runSuite = do
  mapM_ reportFail fails
  putStrLn ("arm32-reloc-unwind: " ++ show (total - length fails) ++ "/" ++ show total ++ " checks passed")
  return (null fails)
  where
    total = length allChecks
    fails = [n | (n, False) <- allChecks]
    reportFail n = hPutStrLn stderr ("FAIL " ++ n)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("--dump-good" : path : _) -> do
      ok <- dumpGood path
      if ok then return () else exitFailure
    _ -> if any ("--" `isPrefixOf`) args
      then do
        hPutStrLn stderr "unknown flag (only --dump-good is supported)"
        exitFailure
      else case args of
        [] -> do
          ok <- runSuite
          if ok then return () else exitFailure
        files -> mapM_ classifyFile files
