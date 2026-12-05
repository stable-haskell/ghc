-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for the B3 multi-arch NCG performance slice
-- (@perf/native-ncg-x86-rv64-b3@): single-pass O(N log N) x86-64, RV64,
-- PPC64 and s390x binary encoders and simulators plus the Mach-O and
-- PE-COFF writers.
--
-- With no arguments the suite runs and prints @ok ...@ legs plus a
-- tally, exiting 0 only when every check passes. @--dump-good PATH@
-- writes the canonical good blob; with a single file path the blob is
-- verified and the verdict printed (exit 0 either way).
--
-- Three leg classes (INV-QUAL-007):
--
-- * agreement: each fused single-pass lowering agrees with an
--   independent re-derivation (a per-word reference encoding, a direct
--   structural recount, or first-wins 'lookup' semantics replayed here
--   as the oracle).
-- * scaling: 4x input growth stays well under a 10x allocation bound
--   (an O(N^2) regression would show ~16x).
-- * refusal: every fail-closed gate still refuses its corrupt input
--   with the same reason.
--
-- See Note [B3 Multi-Arch NCG Perf] in X86_64BinaryEncode.
module Main (main) where

import qualified Data.ByteString as B
import Control.Exception (evaluate)
import Data.Bits (shiftL, (.&.))
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64, Word8)
import GHC.Stats (allocated_bytes, getRTSStats, getRTSStatsEnabled)
import qualified Ppc64BinaryEncode as Ppc
import qualified Ppc64SimOracle as PpcSim
import qualified Rv64BinaryEncode as Rv
import qualified Rv64SimOracle as RvSim
import qualified S390xBinaryEncode as S390
import qualified S390xDwarf as Dwarf
import qualified S390xSimOracle as S390Sim
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Mem (performGC)
import qualified X86_64BinaryEncode as X86
import qualified X86_64SimOracle as X86Sim

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond
    then putStrLn ("ok " ++ name)
    else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

okFails :: Counts -> String -> Either String a -> IO Counts
okFails ref name r = ok ref name (isLeft r)

okEq :: (Eq a, Show a) => Counts -> String -> a -> a -> IO Counts
okEq ref name want got = do
  if want == got
    then do
      putStrLn ("ok " ++ name)
      return (bump ref True)
    else do
      hPutStrLn stderr ("FAIL: " ++ name ++ " want " ++ show want ++ " got " ++ show got)
      return (bump ref False)

okIOFails :: Counts -> String -> IO (Either String a) -> IO Counts
okIOFails ref name act = do
  r <- act
  ok ref name (isLeft r)

-- | Minimal dynamic layout: no code, used only for base-alignment refusal.
emptyDynLay :: PpcSim.DynLayout
emptyDynLay = PpcSim.DynLayout [] [] 0 [] 0 [] []

-- | Dynamic layout whose function table collides with an extern name.
dupDynLay :: PpcSim.DynLayout
dupDynLay = PpcSim.DynLayout [] [("f", 0, 4)] 0 (replicate 8 (0 :: Word8)) 0 [] []

-- | Mutator bytes allocated while fully evaluating an 'IO Int'
-- probe. Allocation is deterministic for pure code (unlike
-- wall-clock on a shared host), and it separates linear from
-- quadratic: the pre-B3 @(++)@-in-a-loop walkers allocate O(N^2)
-- bytes for an N-rule program, the fused walkers O(N).
allocProbe :: IO Int -> IO (Int, Word64)
allocProbe act = do
  -- Fence both reads with a major GC: the allocation counter refreshes
  -- at GC, so fencing makes each delta exact for the probe alone.
  performGC
  s0 <- getRTSStats
  r <- act >>= evaluate
  performGC
  s1 <- getRTSStats
  return (r, allocated_bytes s1 - allocated_bytes s0)

-- | Deterministic word stream (no I/O, no allocation surprises).
streamWords :: Int -> [Word32]
streamWords n = map mix [0 .. n - 1]
  where
    mix :: Int -> Word32
    mix i = fromIntegral (i * 2654435761 + 0x9E3779B9)

-- | Independent little-endian decode (the oracle for 'Rv.encodeWordsLE').
decLE :: B.ByteString -> Word32
decLE bs =
  sum
    [ fromIntegral (B.index bs i) `shiftL` (8 * i)
    | i <- [0 .. 3 :: Int]
    ]

-- | Sign-extend a 32-bit pattern to 'Int' (the AUIPC half of an
-- @auipc@\/@ld@ GOT pair sign-extends its @hi20 << 12@ field).
sext32 :: Int -> Int
sext32 w =
  let w32 = w .&. 0xFFFFFFFF
   in if w32 >= 0x80000000 then w32 - 0x100000000 else w32

-- ------------------------------------------------------------ x86-64 agreement

x86Legs :: Counts -> IO Counts
x86Legs ref = do
  r0 <- okEq ref "b3-agr-x86-cqo-bytes" (B.pack [0x48, 0x99]) X86.encCqo
  r1 <-
    ok
      r0
      "b3-agr-x86-rex-low8-table"
      ( X86.needsRexLow8 X86.RSP
          && X86.needsRexLow8 X86.RBP
          && X86.needsRexLow8 X86.RSI
          && X86.needsRexLow8 X86.RDI
          && not (X86.needsRexLow8 X86.RAX)
          && not (X86.needsRexLow8 X86.RCX)
          && not (X86.needsRexLow8 X86.R8)
      )
  r2 <- okEq r1 "b3-agr-x86-add-golden" (B.pack [0x48, 0x01, 0xD8]) (X86.encAddRR X86.RAX X86.RBX)
  r3 <- okEq r2 "b3-agr-x86-sub-golden" (B.pack [0x48, 0x29, 0xD8]) (X86.encSubRR X86.RAX X86.RBX)
  r4 <- okEq r3 "b3-agr-x86-xor-golden" (B.pack [0x48, 0x31, 0xF7]) (X86.encXorRR X86.RDI X86.RSI)
  okEq r4 "b3-agr-x86-sectindex-first-wins" (Just (1 :: Int)) (Map.lookup "a" (X86Sim.sectIndex [("a", 1), ("a", 2)]))

-- ------------------------------------------------------------ RV64 agreement

rv64Legs :: Counts -> IO Counts
rv64Legs ref = do
  let samples = [0, 1, 0xFFFFFFFF, 0xDEADBEEF, 0x12345678, 0x00000073] :: [Word32]
  r0 <- ok ref "b3-agr-rv64-word32le-roundtrip" (all (\w -> decLE (Rv.encodeWord32LE w) == w) samples)
  r1 <- okEq r0 "b3-agr-rv64-word32le-bytes" (B.pack [0x73, 0x00, 0x00, 0x00]) (Rv.encodeWord32LE 0x73)
  let ws = streamWords 256
  r2 <- okEq r1 "b3-agr-rv64-batch-agree" (B.concat (map Rv.encodeWord32LE ws)) (Rv.encodeWordsLE ws)
  r3 <- okEq r2 "b3-agr-rv64-li64-single" 1 (length (Rv.li64 Rv.X1 1))
  r4 <- ok r3 "b3-agr-rv64-got-pair" (all (\d -> sext32 (Rv.gotHi20 d `shiftL` 12) + Rv.gotLo12 d == d) gotSamples)
  okEq r4 "b3-agr-rv64-sectindex-first-wins" (Just (1 :: Int)) (Map.lookup "a" (RvSim.sectIndex [("a", 1), ("a", 2)]))
  where
    gotSamples = [0, 1, -1, 2047, -2048, 2048, -2050, 4096, -4096, 123456789, (-123456789), 0x7FFFF7FF, (-0x80000000)] :: [Int]

-- ------------------------------------------------------------ PPC64 agreement

ppcLegs :: Counts -> IO Counts
ppcLegs ref = do
  let saveSeq = [Ppc.PSTD Ppc.r2 24 Ppc.r1, Ppc.PBL "ext", Ppc.PNOP, Ppc.PLD Ppc.r2 24 Ppc.r1]
  r0 <- ok ref "b3-agr-ppc-plt-save-ok" (Ppc.checkPltR2Save ["ext"] saveSeq == Right ())
  r1 <- ok r0 "b3-agr-ppc-plt-dup-exts" (Ppc.checkPltR2Save ["ext", "ext"] saveSeq == Right ())
  let prologue = [Ppc.PLabel "l", Ppc.PNOP, Ppc.PLabel "m", Ppc.PNOP]
  r2 <- okEq r1 "b3-agr-ppc-labels-offsets" [("l", 0), ("m", 4)] (Ppc.collectLabels prologue)
  r3 <- ok r2 "b3-agr-ppc-proc-label-agree" (Ppc.encodeProc prologue /= Nothing && procOffsets prologue)
  r4 <- okEq r3 "b3-agr-ppc-matconst-single" 1 (length (Ppc.matConst Ppc.r3 0))
  r5 <- ok r4 "b3-agr-ppc-tls-align-ok" (Ppc.checkTlsSlotAlign "s" 8 == Right ())
  r6 <-
    ok
      r5
      "b3-agr-ppc-localentry"
      (Ppc.localEntryStOther 0 == Just 0x00 && Ppc.localEntryStOther 8 == Just 0x60)
  okEq r6 "b3-agr-ppc-variadic-count" 9 (length (Ppc.variadicSaveArea 80))
  where
    procOffsets is = case (Ppc.encodeProc is, Ppc.collectLabels is) of
      (Just enc, labs) -> map fst enc == map snd labs
      (Nothing, _) -> False

-- ------------------------------------------------------------ s390x agreement

s390xLegs :: Counts -> IO Counts
s390xLegs ref = do
  let prologue = [S390.SLabel "l", S390.SLabel "m"]
  r0 <- okEq ref "b3-agr-s390x-labels-offsets" [("l", 0), ("m", 0)] (S390.collectLabels prologue)
  r1 <- ok r0 "b3-agr-s390x-proc-label-agree" (S390.encodeProc prologue == Just [])
  r2 <- ok r1 "b3-agr-s390x-load-empty" (case S390Sim.loadProc 0 [] of Right p -> S390Sim.entryAddr p "zzz" == Nothing; Left _ -> False)
  r3 <- ok r2 "b3-agr-s390x-dwarf-prologue-ok" (case Dwarf.prologueProgram 160 [S390.r6] [] of Right (0x0C : _) -> True; _ -> False)
  r4 <- ok r3 "b3-agr-s390x-dwarf-prologue-fpr" (case Dwarf.prologueProgram 176 [S390.r6] [S390.FReg 8] of Right _ -> True; Left _ -> False)
  okEq r4 "b3-agr-s390x-dwarf-frame-restore" (Right [1, 1]) (Dwarf.checkFrameRestore [(0x1000, [(Dwarf.returnAddrColumn, -8)]), (0x2000, [(Dwarf.returnAddrColumn, -16)])])

-- ------------------------------------------------------------ refusal legs

negLegs :: Counts -> IO Counts
negLegs ref = do
  r0 <- okFails ref "b3-neg-ppc-plt-missing-save" (Ppc.checkPltR2Save ["ext"] [Ppc.PBL "ext"])
  r1 <- okFails r0 "b3-neg-ppc-tls-negative" (Ppc.checkTlsSlotAlign "s" (-8))
  r2 <- okFails r1 "b3-neg-ppc-tls-unaligned" (Ppc.checkTlsSlotAlign "s" 7)
  r3 <- okFails r2 "b3-neg-ppc-ifunc-empty" (Ppc.checkIfuncResolver 0 0)
  r4 <- okFails r3 "b3-neg-ppc-localentry-bad" (Ppc.checkLocalEntry6 4)
  r4b <- okFails r4 "b3-neg-ppc-dyn-misaligned" (PpcSim.loadProcDyn 1 emptyDynLay [])
  r4c <- okFails r4b "b3-neg-ppc-dyn-duplicate" (PpcSim.loadProcDyn 16 dupDynLay [("f", 0x1000)])
  r5 <- okFails r4c "b3-neg-s390x-base-misaligned" (S390Sim.loadProc 1 [])
  r6 <- okFails r5 "b3-neg-s390x-dwarf-dup-gpr" (Dwarf.prologueProgram 160 [S390.r6, S390.r6] [])
  r7 <- okFails r6 "b3-neg-s390x-dwarf-caller-saved" (Dwarf.prologueProgram 160 [S390.r2] [])
  r8 <- okFails r7 "b3-neg-s390x-dwarf-frame-zero" (Dwarf.prologueProgram 0 [S390.r6] [])
  r9 <- okFails r8 "b3-neg-s390x-fde-garbage" (Dwarf.verifyMultiFdeRestore 0 16 [])
  r10 <- okFails r9 "b3-neg-s390x-fde-bytes" (Dwarf.verifyMultiFdeRestore 0 16 [0x00])
  r11 <- okIOFails r10 "b3-neg-rv64-image-empty" (RvSim.runRv64ImageIO B.empty 0 10)
  r12 <- okIOFails r11 "b3-neg-rv64-image-garbage" (RvSim.runRv64ImageIO (B.pack [1 .. 16]) 0 10)
  r13 <- okIOFails r12 "b3-neg-x86-image-empty" (X86Sim.runX86ImageIO B.empty 0 10)
  okIOFails r13 "b3-neg-x86-image-garbage" (X86Sim.runX86ImageIO (B.pack [1 .. 16]) 0 10)

-- ------------------------------------------------------------ regression pins

regLegs :: Counts -> IO Counts
regLegs ref = do
  r0 <- okEq ref "b3-reg-rv64-batch-empty" B.empty (Rv.encodeWordsLE [])
  r1 <- ok r0 "b3-reg-x86-rex-r8" (not (X86.needsRexLow8 X86.R8) && not (X86.needsRexLow8 X86.R15))
  r2 <- ok r1 "b3-reg-sectindex-empty" (RvSim.sectIndex [] == (Map.empty :: Map.Map String Int) && X86Sim.sectIndex [] == (Map.empty :: Map.Map String Int))
  r3 <- okEq r2 "b3-reg-x86-cqo-stable" (B.pack [0x48, 0x99]) X86.encCqo
  okEq r3 "b3-reg-rv64-ecall-word" (B.pack [0x73, 0x00, 0x00, 0x00]) (Rv.encodeWord32LE Rv.encEcall)

-- ------------------------------------------------------------ scaling legs

-- | Allocation ratio bound for a 4x input step: O(N) allocation
-- lands near 4x, O(N^2) allocation near 16x; the bound sits between.
allocOk :: Counts -> String -> Word64 -> Word64 -> IO Counts
allocOk ref name small big = do
  putStrLn ("info " ++ name ++ " small=" ++ show small ++ "B big=" ++ show big ++ "B")
  ok ref name (small > 0 && fromIntegral big / fromIntegral small < (6 :: Double))

scaleLegs :: Counts -> IO Counts
scaleLegs ref = do
  statsOn <- getRTSStatsEnabled
  r0 <- ok ref "b3-scale-stats-enabled" statsOn
  (ws, as) <- allocProbe (return (B.length (Rv.encodeWordsLE (streamWords 8000))))
  (wb, ab) <- allocProbe (return (B.length (Rv.encodeWordsLE (streamWords 32000))))
  r1 <- allocOk r0 "b3-scale-rv64-batch-linear" as ab
  r1b <- ok r1 "b3-scale-rv64-batch-bytes" (ws == 4 * 8000 && wb == 4 * 32000)
  (ps, aps) <- allocProbe (case Ppc.encodeProc (replicate 1000 Ppc.PNOP) of Just enc -> return (length enc); Nothing -> return (-1))
  (pb, apb) <- allocProbe (case Ppc.encodeProc (replicate 4000 Ppc.PNOP) of Just enc -> return (length enc); Nothing -> return (-1))
  r2 <- allocOk r1b "b3-scale-ppc-proc-linear" aps apb
  r2b <- ok r2 "b3-scale-ppc-proc-count" (ps == 1000 && pb == 4000)
  (ss, ass) <- allocProbe (case S390.stackClashProbes (4096 * 500) of Right is -> return (length is); Left _ -> return (-1))
  (sb, asb) <- allocProbe (case S390.stackClashProbes (4096 * 2000) of Right is -> return (length is); Left _ -> return (-1))
  r3 <- allocOk r2b "b3-scale-s390x-proc-linear" ass asb
  r3b <- ok r3 "b3-scale-s390x-proc-count" (ss == 1000 && sb == 4000)
  (ls, als) <- allocProbe (case Ppc.checkPltR2Save exts (takes 2000) of Right () -> return 2000; Left _ -> return (-1))
  (lb, alb) <- allocProbe (case Ppc.checkPltR2Save exts (takes 8000) of Right () -> return 8000; Left _ -> return (-1))
  r4 <- allocOk r3b "b3-scale-plt-linear" als alb
  ok r4 "b3-scale-plt-count" (ls == 2000 && lb == 8000)
  where
    exts = ["e" ++ show i | i <- [1 .. 50 :: Int]]
    takes n = take n (cycle [Ppc.PBL "internal", Ppc.PNOP])

-- ------------------------------------------------------------ blob path

blobMagic :: B.ByteString
blobMagic = B.pack [0x42, 0x33, 0x58, 0x36]

goodBlob :: B.ByteString
goodBlob = blobMagic <> Rv.encodeWordsLE [0x00000073, 0x00100093]

verifyBlob :: B.ByteString -> Either String Int
verifyBlob bs
  | B.length bs <= B.length blobMagic = Left "blob too short"
  | B.take (B.length blobMagic) bs /= blobMagic = Left "blob bad magic"
  | (B.length bs - B.length blobMagic) `mod` 4 /= 0 = Left "blob bad length"
  | otherwise = Right ((B.length bs - B.length blobMagic) `div` 4)

-- ------------------------------------------------------------ main

runAll :: IO ()
runAll = do
  c0 <- x86Legs (0, 0)
  c1 <- rv64Legs c0
  c2 <- ppcLegs c1
  c3 <- s390xLegs c2
  c4 <- negLegs c3
  c5 <- regLegs c4
  c6 <- scaleLegs c5
  let (p, f) = c6
  putStrLn ("ok perf-native-ncg-x86-rv64-b3-triad (" ++ show (p + f) ++ " checks)")
  if f == 0 then return () else exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump-good", path] -> B.writeFile path goodBlob
    [path] -> do
      bs <- B.readFile path
      case verifyBlob bs of
        Right n -> putStrLn ("blob ok (" ++ show n ++ " words)")
        Left err -> putStrLn ("blob FAIL: " ++ err)
    [] -> runAll
    _ -> do
      hPutStrLn stderr "usage: PerfNativeNcgX86Rv64B3Check [--dump-good PATH | PATH]"
      exitFailure
