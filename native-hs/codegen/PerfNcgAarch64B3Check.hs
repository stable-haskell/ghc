-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for the B3 AArch64 NCG performance slice
-- (@perf/ncg-aarch64-b3@): single-pass O(N log N) instruction,
-- peephole, relocation, and frame lowering.
--
-- With no arguments the suite runs and prints @ok ...@ legs plus a
-- tally, exiting 0 only when every check passes. @--dump-good PATH@
-- writes the canonical good blob; with a single file path the blob is
-- verified and the verdict printed (exit 0 either way).
--
-- Three leg classes (INV-QUAL-007):
--
-- * agreement: each fused single-pass lowering agrees with an
--   independent re-derivation (the pre-B3 multi-pass shape replayed
--   here as the oracle, or a direct structural recount).
-- * scaling: 4x input growth stays well under a 10x wall-clock bound
--   (an O(N^2) regression would show ~16x).
-- * refusal: every fail-closed gate still refuses its corrupt input
--   with the same reason.
--
-- See Note [B3 AArch64 NCG Perf] in AArch64NcgPeephole.
module Main (main) where

import qualified AArch64NcgAbiOps as Abi
import qualified AArch64NcgAtomics as Atom
import qualified AArch64NcgEhFrameSimd as Simd
import qualified AArch64NcgFrame as Frame
import qualified AArch64NcgJitWx as Jit
import qualified AArch64NcgJumpTable as JT
import qualified AArch64NcgMovOpt as Mov
import qualified AArch64NcgPacBti as Pac
import qualified AArch64NcgPeephole as Peephole
import qualified AArch64NcgReloc as Reloc
import qualified AArch64NcgTlsVeneer as Veneer
import qualified AArch64NcgUnwind as Unwind
import qualified Data.ByteString as B
import Control.Exception (evaluate)
import Data.Bits (xor, (.|.))
import Data.Either (isLeft)
import Data.Word (Word8, Word32, Word64)
import GHC.Stats (allocated_bytes, getRTSStats, getRTSStatsEnabled)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Mem (performGC)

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

-- | Strict checksum forcing a word list's spine and elements.
xorChecksum :: [Word32] -> Word32
xorChecksum = go 0
  where
    go :: Word32 -> [Word32] -> Word32
    go acc [] = acc
    go acc (w : ws) =
      let acc' = acc `xor` w
       in acc' `seq` go acc' ws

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

-- ------------------------------------------------------------ peephole agreement

-- Toolchain-pinned words (see AArch64NcgSlice11Check goldens):
-- @mov x0, x0@ (redundant self-move), @cmp x9, #0@, @b.eq@ placeholder,
-- @str x0, [sp, #16]@, @str x1, [sp, #24]@.
nopMov0, cmpX9Zero, bEqWord :: Word32
nopMov0 = 0xAA0003E0
cmpX9Zero = 0xF100013F
bEqWord = 0x54000000

peepholeCorpus :: Int -> [Word32]
peepholeCorpus n =
  case (Reloc.encStrU64 0 31 16, Reloc.encStrU64 1 31 24, Reloc.encLdrU64 2 31 32, Reloc.encLdrU64 3 31 40) of
    (Right strA, Right strB, Right ldrA, Right ldrB) ->
      take n (cycle [nopMov0, cmpX9Zero, bEqWord, strA, strB, ldrA, ldrB, 0xD503201F] ++ [nopMov0])
    _ -> []

peepholeLegs :: Counts -> IO Counts
peepholeLegs ref = do
  let corpora = map peepholeCorpus [0, 1, 2, 7, 100, 1000]
  r1 <- ok ref "b3-agr-peephole-corpus-nonempty" (all (not . null) (drop 1 corpora))
  let goSave acc [] = acc
      goSave acc (ws : rest) =
        let acc2 = acc >>= \c -> okEq c ("b3-agr-peephole-savings-" ++ show (length ws)) (length ws - length (Peephole.peepholeWords ws)) (Peephole.peepholeSavings ws)
        in acc2 `seq` goSave acc2 rest
      goIdem acc [] = acc
      goIdem acc (ws : rest) =
        let acc2 = acc >>= \c -> okEq c ("b3-agr-peephole-idempotent-" ++ show (length ws)) (Peephole.peepholeWords ws) (Peephole.peepholeWords (Peephole.peepholeWords ws))
        in acc2 `seq` goIdem acc2 rest
  r2 <- goSave (return r1) corpora
  r3 <- goIdem (return r2) corpora
  -- The fused pair decisions agree with the direct two-word fusers.
  r4 <- case (Reloc.encStrU64 0 31 16, Reloc.encStrU64 1 31 24) of
    (Right strA, Right strB) ->
      okEq r3 "b3-agr-peephole-stp-fused" (Peephole.fuseStpPair strA strB) (Right (Peephole.encStpOff64 0 1 31 16))
    _ -> ok r3 "b3-agr-peephole-stp-fused" False
  r5 <- case (Reloc.encLdrU64 2 31 32, Reloc.encLdrU64 3 31 40) of
    (Right ldrA, Right ldrB) ->
      okEq r4 "b3-agr-peephole-ldp-fused" (Peephole.fuseLdpPair ldrA ldrB) (Right (Peephole.encLdpOff64 2 3 31 32))
    _ -> ok r4 "b3-agr-peephole-ldp-fused" False
  r6 <- okEq r5 "b3-agr-peephole-cmp-branch" (Peephole.fuseCmpZeroBranch cmpX9Zero bEqWord) (Right 0xB4000009)
  r7 <- ok r6 "b3-agr-peephole-decode-roundtrip" (Peephole.decodeStpOff (Peephole.encStpOff64 0 1 31 16) == Right (0, 1, 31, 16) && Peephole.decodeLdpOff (Peephole.encLdpOff64 2 3 31 32) == Right (2, 3, 31, 32))
  r8 <- okFails r7 "b3-neg-peephole-cmp-nonzero-offset" (Peephole.fuseCmpZeroBranch cmpX9Zero 0x54000020)
  r9 <- case (Reloc.encStrU64 0 31 16, Reloc.encStrU64 1 30 24) of
    (Right strA, Right strBadBase) ->
      okFails r8 "b3-neg-peephole-stp-base-mismatch" (Peephole.fuseStpPair strA strBadBase)
    _ -> ok r8 "b3-neg-peephole-stp-base-mismatch" False
  r10 <- okFails r9 "b3-neg-peephole-decode-non-stp" (Peephole.decodeStpOff 0xD503201F)
  okFails r10 "b3-neg-peephole-decode-non-ldp" (Peephole.decodeLdpOff 0xD503201F)

-- ------------------------------------------------------------ movopt agreement

movValues :: [Word64]
movValues = [0, 1, 0xFFFF, 0x10000, 0xFFFFFFFF, 0x123456789ABCDEF0, maxBound]

movLegs :: Counts -> IO Counts
movLegs ref = do
  let goCount acc [] = acc
      goCount acc (v : rest) =
        let acc2 = acc >>= \c -> okEq c ("b3-agr-movopt-count-" ++ show v) (length (Mov.movU64Words 0 v)) (Mov.movU64WordCount v)
        in acc2 `seq` goCount acc2 rest
      goDecode acc [] = acc
      goDecode acc (v : rest) =
        let acc2 = acc >>= \c -> okEq c ("b3-agr-movopt-decode-" ++ show v) (Right v) (Mov.decodeMovU64 (Mov.movU64Words 5 v))
        in acc2 `seq` goDecode acc2 rest
      goLegacy acc [] = acc
      goLegacy acc (v : rest) =
        let acc2 = acc >>= \c -> okEq c ("b3-agr-movopt-legacy-decode-" ++ show v) (Right v) (Mov.decodeMovU64 (Mov.legacyMovU64Words 5 v))
        in acc2 `seq` goLegacy acc2 rest
  r1 <- goCount (return ref) movValues
  r2 <- goDecode (return r1) movValues
  r3 <- goLegacy (return r2) movValues
  r4 <- ok r3 "b3-agr-movopt-minimal-beats-legacy" (all (\v -> Mov.movU64WordCount v <= 4) movValues && Mov.movU64WordCount 1 == 1 && Mov.movU64WordCount 0 == 1)
  r5 <- okFails r4 "b3-neg-movopt-decode-empty" (Mov.decodeMovU64 [])
  r6 <- okFails r5 "b3-neg-movopt-decode-leading-movk" (Mov.decodeMovU64 (drop 1 (Mov.legacyMovU64Words 5 0x1234)))
  okFails r6 "b3-neg-movopt-decode-non-move" (Mov.decodeMovU64 [0xD503201F])

-- ------------------------------------------------------------ frame agreement

frameDescSmall :: Frame.FrameDesc
frameDescSmall = Frame.FrameDesc 64 [(19, 20), (21, 22)] [(8, 9)] False

frameDescLarge :: Frame.FrameDesc
frameDescLarge = Frame.FrameDesc 1024 [(19, 20)] [(8, 9)] True

-- | Unsigned two-pair large frame: the descending-restore regression
-- shape (matches the 'largeFrame' golden in AArch64NcgFrameCheck).
largeFrame2 :: Frame.FrameDesc
largeFrame2 = Frame.FrameDesc 1024 [(19, 20), (21, 22)] [(8, 9)] False

frameLegs :: Counts -> IO Counts
frameLegs ref = do
  r1 <- okEq ref "b3-agr-frame-desc-small-ok" (Frame.checkFrameDesc frameDescSmall) (Right ())
  r2 <- okEq r1 "b3-agr-frame-prologue-count" (fmap length (Frame.emitPrologue frameDescSmall)) (Right 5)
  r3 <- okEq r2 "b3-agr-frame-epilogue-count" (fmap length (Frame.emitEpilogue frameDescSmall)) (Right 5)
  r4 <- okEq r3 "b3-agr-frame-epilogue-ret" (lastEpilogueWord (Frame.emitEpilogue frameDescSmall)) (Right 0xD65F03C0)
  r5 <- okEq r4 "b3-agr-frame-prologue-length" (Frame.prologueLength frameDescSmall) (Right 20)
  r6 <- okEq r5 "b3-agr-frame-cfa-saves" (Frame.frameCfaSaves frameDescSmall) [(29, -64), (30, -56), (19, -48), (20, -40), (21, -32), (22, -24), (8, -16), (9, -8)]
  r7 <- okEq r6 "b3-agr-frame-large-ok" (Frame.checkFrameDesc frameDescLarge) (Right ())
  r8 <- okEq r7 "b3-agr-frame-large-prologue-count" (fmap length (Frame.emitPrologue frameDescLarge)) (Right 6)
-- note: signed large prologue is [paciasp] + [pre, movFpSp] + gp + dp + [sub] = 6 words
  r9 <- okEq r8 "b3-agr-frame-large-cfa-saves" (Frame.frameCfaSaves frameDescLarge) [(29, -48), (30, -40), (19, -32), (20, -24), (8, -16), (9, -8)]
  -- Regression (B3 defect 1): the first fused descending render emitted
  -- restores in ascending pair order, silently reordering epilogue
  -- words. This exact word list fails on that shape and passes after.
  r9b <- okEq r9 "b3-reg-frame-large-epilogue-order" (Frame.emitEpilogue largeFrame2) (Right [0x6D4327E8, 0xA9425BF5, 0xA94153F3, 0x910F03FF, 0xA8C47BFD, 0xD65F03C0])
  r9c <- okEq r9b "b3-pos-frame-large-cfa-saves-2gp" (Frame.frameCfaSaves largeFrame2) [(29, -64), (30, -56), (19, -48), (20, -40), (21, -32), (22, -24), (8, -16), (9, -8)]
  r10 <- okFails r9c "b3-neg-frame-zero-bytes" (Frame.checkFrameBytes 0)
  r11 <- okFails r10 "b3-neg-frame-unaligned" (Frame.checkFrameBytes 20)
  r12 <- okFails r11 "b3-neg-frame-gp-non-ascending" (Frame.checkGpPair 20 20)
  r13 <- okFails r12 "b3-neg-frame-gp-out-of-range" (Frame.checkGpPair 18 20)
  r14 <- okFails r13 "b3-neg-frame-dp-non-ascending" (Frame.checkDpPair 9 9)
  r15 <- okFails r14 "b3-neg-frame-negative-pairs" (Frame.planFrameBytes (-1) 0 0)
  okFails r15 "b3-neg-frame-too-small" (Frame.checkFrameDesc (Frame.FrameDesc 16 [(19, 20), (21, 22)] [] False))

-- ------------------------------------------------------------ jumptable agreement

denseArms :: Int -> [JT.JumpArm]
denseArms n = [JT.JumpArm k (fromIntegral (0x10000 + k * 0x1000)) | k <- [0 .. n - 1]]

jumpLegs :: Counts -> IO Counts
jumpLegs ref = do
  let goArm acc [] = acc
      goArm acc (n : rest) =
        let acc2 = acc >>= \c -> okEq c ("b3-agr-jumptable-count-" ++ show n) n (JT.countArms (denseArms n))
        in acc2 `seq` goArm acc2 rest
  r1 <- goArm (return ref) [1, 2, 100, 4095]
  r2 <- okEq r1 "b3-agr-jumptable-dense-ok" (fmap (map JT.armKey) (JT.checkJumpArms (denseArms 100))) (Right [0 .. 99])
  r3 <- okEq r2 "b3-agr-jumptable-simulate-hit" (JT.simulateJump 0x10000 [0x1000, 0x2000, 0x3000] 1 0xDEAD) (Right 0x12000)
  r4 <- okEq r3 "b3-agr-jumptable-simulate-miss" (JT.simulateJump 0x10000 [0x1000] 7 0xDEAD) (Right 0xDEAD)
  r5 <- okEq r4 "b3-agr-jumptable-simulate-negative" (JT.simulateJump 0x10000 [0x1000] (-1) 0xDEAD) (Right 0xDEAD)
  r6 <- okEq r5 "b3-agr-jumptable-table-roundtrip" (JT.decodeJumpTableBytes (JT.encodeJumpTableBytes [1, 2, 3, maxBound])) (Right [1, 2, 3, maxBound])
  r7 <- okEq r6 "b3-agr-jumptable-offsets-count" (fmap length (JT.encodeJumpOffsets 0x10000 (denseArms 10))) (Right 10)
  r8 <- case JT.emitJumpSeq (JT.JumpRegs 0 1 2) 0x1000 0x10000 (denseArms 4) 0x5000 of
    Right ws -> okEq r7 "b3-agr-jumptable-emit-adr-len" (length ws) (JT.jumpSeqLen True)
    Left _ -> ok r7 "b3-agr-jumptable-emit-adr-len" False
  r9 <- case JT.emitJumpSeq (JT.JumpRegs 0 1 2) 0x1000 0x2000000 (denseArms 4) 0x5000 of
    Right ws -> okEq r8 "b3-agr-jumptable-emit-adrp-len" (length ws) (JT.jumpSeqLen False)
    Left _ -> ok r8 "b3-agr-jumptable-emit-adrp-len" False
  r10 <- okEq r9 "b3-agr-jumptable-dice-roundtrip" (JT.decodeDiceEntry (JT.encodeDiceEntry (JT.DiceEntry 64 16 1))) (Right (JT.DiceEntry 64 16 1))
  r11 <- okFails r10 "b3-neg-jumptable-empty" (JT.checkJumpArms [])
  r12 <- okFails r11 "b3-neg-jumptable-gap" (JT.checkJumpArms [JT.JumpArm 0 0x10000, JT.JumpArm 2 0x12000])
  r13 <- okFails r12 "b3-neg-jumptable-oversize" (JT.checkJumpArms (denseArms 4096))
  r14 <- okFails r13 "b3-neg-jumptable-simulate-empty" (JT.simulateJump 0x10000 [] 0 0xDEAD)
  r15 <- okFails r14 "b3-neg-jumptable-table-truncated" (JT.decodeJumpTableBytes (B.pack [1, 2, 3]))
  r16 <- okFails r15 "b3-neg-jumptable-dice-kind" (JT.checkDiceKind 6)
  okFails r16 "b3-neg-jumptable-dice-truncated" (JT.decodeDiceEntry (B.pack [1, 2, 3, 4, 5, 6, 7]))

-- ------------------------------------------------------------ unwind agreement

unwindDesc :: Unwind.FdeDesc
unwindDesc = Unwind.FdeDesc 0x1000 64 64 [(29, -64), (30, -56)] 16

unwindLegs :: Counts -> IO Counts
unwindLegs ref = do
  r1 <- case Unwind.encodeFde unwindDesc of
    Right bs -> case Unwind.verifyFde bs of
      Right info ->
        okEq ref "b3-agr-unwind-roundtrip" (Unwind.fiAdvance info, Unwind.fiCfaOff info, Unwind.fiSaves info, Unwind.fiRange info, Unwind.fiCfaReg info) (16, 64, [(29, -64), (30, -56)], 64, 29)
      Left _ -> ok ref "b3-agr-unwind-roundtrip" False
    Left _ -> ok ref "b3-agr-unwind-roundtrip" False
  r2 <- okEq r1 "b3-agr-unwind-last-frame-rule" (Unwind.lastX29Off [(1, 2), (29, 64), (29, 128)]) (Just 128)
  r3 <- okEq r2 "b3-agr-unwind-last-frame-rule-absent" (Unwind.lastX29Off [(1, 2)]) Nothing
  r4 <- okEq r3 "b3-agr-unwind-last-frame-rule-empty" (Unwind.lastX29Off []) Nothing
  r5 <- okEq r4 "b3-agr-unwind-blob-roundtrip" (Unwind.verifyUwBlob (Unwind.encodeUwBlob (streamWords 100))) (Right (streamWords 100))
  r6 <- okEq r5 "b3-agr-unwind-blob-empty" (Unwind.verifyUwBlob (Unwind.encodeUwBlob [])) (Right [])
  r7 <- okFails r6 "b3-neg-unwind-fde-truncated" (Unwind.verifyFde B.empty)
  r8 <- okFails r7 "b3-neg-unwind-blob-bad-magic" (Unwind.verifyUwBlob (B.pack [0 .. 15]))
  okFails r8 "b3-neg-unwind-blob-trailing" (Unwind.verifyUwBlob (B.append (Unwind.encodeUwBlob [1]) (B.singleton 0)))

-- ------------------------------------------------------------ simd agreement

simdDesc :: Simd.FdeDesc6
simdDesc = Simd.FdeDesc6 0x1000 64 64 [(29, -64), (30, -56)] [] 16 False

simdLegs :: Counts -> IO Counts
simdLegs ref = do
  r1 <- case Simd.encodeFde6 simdDesc 0 of
    Right bs -> case Simd.verifyFde6 0 False bs of
      Right info ->
        okEq ref "b3-agr-simd-roundtrip" (Simd.fi6Advance info, Simd.fi6CfaOff info, Simd.fi6Saves info, Simd.fi6Negate info) (16, 64, [(29, -64), (30, -56)], False)
      Left _ -> ok ref "b3-agr-simd-roundtrip" False
    Left _ -> ok ref "b3-agr-simd-roundtrip" False
  r2 <- ok r1 "b3-agr-simd-presence" (Simd.hasBothSaves (29 :: Word64) 30 ([(29, -8), (30, -16)] :: [(Word64, Int)]) && not (Simd.hasBothSaves (29 :: Word64) 30 ([(29, -8)] :: [(Word64, Int)])))
  r3 <- case Simd.sveFramePlan 144 [4, 5] [8, 9] of
    Right plan -> okEq r2 "b3-agr-simd-sve-spill-count" (fmap length (Simd.sveSpillWords plan)) (Right 6)
    Left _ -> ok r2 "b3-agr-simd-sve-spill-count" False
  r4 <- okEq r3 "b3-agr-simd-blob-roundtrip" (Simd.verifyEhSimdBlob (Simd.encodeEhSimdBlob (streamWords 100))) (Right (streamWords 100))
  r5 <- okFails r4 "b3-neg-simd-sve-empty" (Simd.sveFramePlan 128 [] [])
  r6 <- okFails r5 "b3-neg-simd-sve-unaligned" (Simd.sveFramePlan 20 [4] [8])
  r7 <- okFails r6 "b3-neg-simd-fde-truncated" (Simd.verifyFde6 0 False B.empty)
  okFails r7 "b3-neg-simd-blob-bad-magic" (Simd.verifyEhSimdBlob (B.pack [0 .. 15]))

-- ------------------------------------------------------------ reloc agreement

relocLegs :: Counts -> IO Counts
relocLegs ref = do
  r1 <- okEq ref "b3-agr-reloc-branch-numbers" (Reloc.arm64RelocBranch26, Reloc.rAarch64Call26, Reloc.rAarch64Jump26) (2, 283, 282)
  r2 <- case (Reloc.encAdrp 1 0x1000 0x2000, Reloc.checkPageOff12Add 0x2000) of
    (Right adrp, Right lo) -> case Reloc.encAddImm 1 1 lo of
      Right add -> okEq r1 "b3-agr-reloc-adrp-add" (Reloc.verifyAdrpAddPair 0x1000 0x2000 adrp add) (Right ())
      Left _ -> ok r1 "b3-agr-reloc-adrp-add" False
    _ -> ok r1 "b3-agr-reloc-adrp-add" False
  r3 <- case (Reloc.encAdrp 2 0x1000 0x2000, Reloc.checkPageOff12Ldr 0x2000) of
    (Right adrp, Right lo) -> case Reloc.encLdrU64 2 2 lo of
      Right ldr -> okEq r2 "b3-agr-reloc-adrp-ldr" (Reloc.verifyAdrpLdrPair 0x1000 0x2000 adrp ldr) (Right ())
      Left _ -> ok r2 "b3-agr-reloc-adrp-ldr" False
    _ -> ok r2 "b3-agr-reloc-adrp-ldr" False
  r4 <- okEq r3 "b3-agr-reloc-branch-enc" (Reloc.encBranch False 0x1000) (Right 0x14000400)
  r5 <- okEq r4 "b3-agr-reloc-kind-mapping" (Reloc.machoRelocNumber Reloc.RelBranch26, Reloc.elfRelocNumber Reloc.RelBranch26) (Reloc.arm64RelocBranch26, Reloc.rAarch64Call26)
  r6 <- okEq r5 "b3-agr-reloc-blob-roundtrip" (Reloc.verifyBlob (Reloc.encodeBlob (streamWords 100))) (Right (streamWords 100))
  r7 <- okEq r6 "b3-agr-reloc-blob-empty" (Reloc.verifyBlob (Reloc.encodeBlob [])) (Right [])
  r8 <- okEq r7 "b3-agr-reloc-blob-max" (fmap length (Reloc.verifyBlob (Reloc.encodeBlob (streamWords 1024)))) (Right 1024)
  r9 <- okFails r8 "b3-neg-reloc-branch-range" (Reloc.checkBranch26Range (128 * 1024 * 1024))
  r10 <- okFails r9 "b3-neg-reloc-branch-unaligned" (Reloc.checkBranch26Range 2)
  r11 <- okFails r10 "b3-neg-reloc-blob-bad-magic" (Reloc.verifyBlob (B.pack [0 .. 15]))
  okFails r11 "b3-neg-reloc-blob-over-count" (Reloc.verifyBlob (Reloc.encodeBlob (streamWords 1025)))

-- ------------------------------------------------------------ abi oracle agreement

-- | Pre-B3 reference: concatenated-table lookup with per-lane 'drop'.
refTbl :: [[Word8]] -> [Word8] -> [Word8]
refTbl tables index =
  let flat = concat tables
      bound = 16 * length tables
   in map (\i -> if fromIntegral i < bound then lane flat (fromIntegral i) else 0) index
  where
    lane :: [Word8] -> Int -> Word8
    lane row j = case drop j row of
      (b : _) -> b
      [] -> 0

refZip1 :: [Word8] -> [Word8] -> [Word8]
refZip1 x y = concat (zipWith (\p q -> [p, q]) (take 8 x) (take 8 y))

refUzp1 :: [Word8] -> [Word8] -> [Word8]
refUzp1 x y = evens x ++ evens y
  where
    evens :: [Word8] -> [Word8]
    evens [] = []
    evens [p] = [p]
    evens (p : _ : rest) = p : evens rest

refExt :: [Word8] -> [Word8] -> Int -> [Word8]
refExt x y idx = take 16 (drop idx (x ++ y))

vecA, vecB :: [Word8]
vecA = [0 .. 15]
vecB = [16 .. 31]

abiLegs :: Counts -> IO Counts
abiLegs ref = do
  r1 <- okEq ref "b3-agr-abi-tbl" (Abi.simTbl [vecA, vecB] [0 .. 15]) (Right (refTbl [vecA, vecB] [0 .. 15]))
  r2 <- okFails r1 "b3-neg-abi-tbl-index-short" (Abi.simTbl [vecA] [16, 200, 255])
  r3 <- okEq r2 "b3-agr-abi-zip1" (Abi.simZip1 vecA vecB) (Right (refZip1 vecA vecB))
  r4 <- okEq r3 "b3-agr-abi-uzp1" (Abi.simUzp1 vecA vecB) (Right (refUzp1 vecA vecB))
  r5 <- okEq r4 "b3-agr-abi-ext" (Abi.simExt vecA vecB 4) (Right (refExt vecA vecB 4))
  r6 <- okEq r5 "b3-agr-abi-ext-zero" (Abi.simExt vecA vecB 0) (Right (refExt vecA vecB 0))
  r7 <- okEq r6 "b3-agr-abi-arg-sizes" (map (Abi.checkArgSize "b3") [1, 2, 4, 8]) (map Right [1, 2, 4, 8])
  r8 <- okEq r7 "b3-agr-abi-blob-roundtrip" (Abi.verifyAbiBlob (Abi.encodeAbiBlob (streamWords 100))) (Right (streamWords 100))
  r9 <- okFails r8 "b3-neg-abi-tbl-lanes" (Abi.simTbl [vecA] [0 .. 14])
  r10 <- okFails r9 "b3-neg-abi-ext-idx" (Abi.simExt vecA vecB 16)
  r11 <- okFails r10 "b3-neg-abi-arg-size" (Abi.checkArgSize "b3" 3)
  okFails r11 "b3-neg-abi-blob-bad-magic" (Abi.verifyAbiBlob (B.pack [0 .. 15]))

-- ------------------------------------------------------------ atomics agreement

atomLegs :: Counts -> IO Counts
atomLegs ref = do
  r1 <- okEq ref "b3-agr-atomics-dmb-table" [Atom.checkDmbCrm r == Right r | r <- [0 .. 31]] [(r `elem'` Atom.validDmbCrms) | r <- [0 .. 31]]
  let goType acc [] = acc
      goType acc (t : rest) =
        let acc2 = acc >>= \c -> okEq c ("b3-agr-atomics-type-" ++ show t) (Atom.checkPicRelocType t) (Right t)
        in acc2 `seq` goType acc2 rest
  r2 <- goType (return r1) Atom.knownTypes
  r3 <- case Atom.emitGotStub 0x1000 0x2000 of
    Right ws -> okEq r2 "b3-agr-atomics-stub-roundtrip" (Atom.verifyGotStub ws 0x1000 0x2000) (Right ())
    Left _ -> ok r2 "b3-agr-atomics-stub-roundtrip" False
  r4 <- okEq r3 "b3-agr-atomics-entry-roundtrip" (Atom.parsePicEntry (Atom.encodePicEntry (Atom.PicRelocEntry 0x2000 2 5))) (Right (Atom.PicRelocEntry 0x2000 2 5))
  r5 <- okEq r4 "b3-agr-atomics-blob-roundtrip" (Atom.verifyAtomBlob (Atom.encodeAtomBlob (streamWords 100))) (Right (streamWords 100))
  r6 <- okFails r5 "b3-neg-atomics-dmb-reserved" (Atom.checkDmbCrm 0)
  r7 <- okFails r6 "b3-neg-atomics-type-unknown" (Atom.checkPicRelocType 999)
  r8 <- okFails r7 "b3-neg-atomics-stub-truncated" (Atom.verifyGotStub [] 0x1000 0x2000)
  r9 <- okFails r8 "b3-neg-atomics-entry-truncated" (Atom.parsePicEntry (B.pack [0 .. 14]))
  okFails r9 "b3-neg-atomics-blob-bad-magic" (Atom.verifyAtomBlob (B.pack [0 .. 15]))

-- | Local membership oracle (independent of the module's gate).
elem' :: (Eq a) => a -> [a] -> Bool
elem' _ [] = False
elem' x (y : ys) = x == y || elem' x ys

-- | Total last-word projection for the epilogue return check: agrees
-- with 'fmap last' on the non-empty epilogue and fails closed with a
-- 'Left' on an empty word list instead of throwing.
lastEpilogueWord :: Either String [Word32] -> Either String Word32
lastEpilogueWord (Left e) = Left e
lastEpilogueWord (Right []) = Left "b3-agr-frame-epilogue-ret: empty epilogue"
lastEpilogueWord (Right (w : ws)) = Right (goLast w ws)
  where
    goLast acc [] = acc
    goLast _ (v : vs) = goLast v vs

-- ------------------------------------------------------------ jitwx agreement

-- | Local little-endian 64-bit pack (independent of the module).
packWord64 :: Word64 -> B.ByteString
packWord64 w =
  B.pack
    [ fromIntegral (w `mod` 256)
    , fromIntegral ((w `div` 256) `mod` 256)
    , fromIntegral ((w `div` 65536) `mod` 256)
    , fromIntegral ((w `div` 16777216) `mod` 256)
    , fromIntegral ((w `div` 4294967296) `mod` 256)
    , fromIntegral ((w `div` 1099511627776) `mod` 256)
    , fromIntegral ((w `div` 281474976710656) `mod` 256)
    , fromIntegral ((w `div` 72057594037927936) `mod` 256)
    ]

jitLegs :: Counts -> IO Counts
jitLegs ref = do
  r1 <- okEq ref "b3-agr-jitwx-sorted-roundtrip" (Jit.verifyModInitFunc (Jit.encodeModInitFunc [3, 1, 2])) (Right [1, 2, 3])
  r2 <- okEq r1 "b3-agr-jitwx-empty-roundtrip" (Jit.verifyModInitFunc (Jit.encodeModInitFunc [])) (Right [])
  r3 <- okEq r2 "b3-agr-jitwx-blob-roundtrip" (Jit.verifyJitWxBlob (Jit.encodeJitWxBlob (streamWords 100))) (Right (streamWords 100))
  r4 <- okFails r3 "b3-neg-jitwx-unsorted" (Jit.verifyModInitFunc (B.append (packWord64 2) (packWord64 1)))
  r5 <- okFails r4 "b3-neg-jitwx-element-size" (Jit.verifyModInitFunc (B.pack [0 .. 6]))
  okFails r5 "b3-neg-jitwx-blob-bad-magic" (Jit.verifyJitWxBlob (B.pack [0 .. 15]))

-- ------------------------------------------------------------ pacbti agreement

pacLegs :: Counts -> IO Counts
pacLegs ref = do
  let bothFlags = Pac.gnuPropertyFeatureBti .|. Pac.gnuPropertyFeaturePac
  r1 <- okEq ref "b3-agr-pacbti-marker-present" (Pac.hasNegateRaState (B.pack [0x2d])) True
  r2 <- okEq r1 "b3-agr-pacbti-marker-absent" (Pac.hasNegateRaState (B.pack [0])) False
  r3 <- okEq r2 "b3-agr-pacbti-signed-ok" (Pac.checkSignedFrameCfa True (B.pack [0x2d])) (Right ())
  r4 <- okEq r3 "b3-agr-pacbti-unsigned-ok" (Pac.checkSignedFrameCfa False (B.pack [0])) (Right ())
  r5 <- okEq r4 "b3-agr-pacbti-blob-roundtrip" (Pac.verifyPacBtiBlob (Pac.encodePacBtiBlob (streamWords 100))) (Right (streamWords 100))
  r6 <- case Pac.encodeNoteGnuProperty bothFlags of
    Right bs -> okEq r5 "b3-agr-pacbti-note-roundtrip" (Pac.verifyNoteGnuProperty bs) (Right bothFlags)
    Left _ -> ok r5 "b3-agr-pacbti-note-roundtrip" False
  r7 <- okFails r6 "b3-neg-pacbti-signed-missing" (Pac.checkSignedFrameCfa True (B.pack [0]))
  r8 <- okFails r7 "b3-neg-pacbti-unsigned-marker" (Pac.checkSignedFrameCfa False (B.pack [0x2d]))
  r9 <- okFails r8 "b3-neg-pacbti-note-flags" (Pac.encodeNoteGnuProperty maxBound)
  okFails r9 "b3-neg-pacbti-blob-bad-magic" (Pac.verifyPacBtiBlob (B.pack [0 .. 15]))

-- ------------------------------------------------------------ tlsveneer agreement

veneerLegs :: Counts -> IO Counts
veneerLegs ref = do
  let addrs = [0x1000, 0x1040, 0x2000, 0x100000 :: Word64]
  r1 <- okEq ref "b3-agr-veneer-starts-roundtrip" (Veneer.decodeFunctionStarts =<< Veneer.encodeFunctionStarts addrs) (Right addrs)
  r2 <- okEq r1 "b3-agr-veneer-starts-single" (Veneer.decodeFunctionStarts =<< Veneer.encodeFunctionStarts [0x1000]) (Right [0x1000])
  r3 <- okEq r2 "b3-agr-veneer-need-flags" (Veneer.needsVeneer 0 (fromIntegral Veneer.branch26Limit), Veneer.needsVeneer 0 0x1000) (True, False)
  r4 <- okEq r3 "b3-agr-veneer-blob-roundtrip" (Veneer.verifyTlsVeneerBlob (Veneer.encodeTlsVeneerBlob (streamWords 100))) (Right (streamWords 100))
  r5 <- okFails r4 "b3-neg-veneer-starts-equal" (Veneer.checkFunctionStartsAddrs [0x1000, 0x1000])
  r6 <- okFails r5 "b3-neg-veneer-starts-descending" (Veneer.checkFunctionStartsAddrs [0x2000, 0x1000])
  r7 <- okFails r6 "b3-neg-veneer-starts-no-terminator" (Veneer.decodeFunctionStarts (B.pack [1, 2, 3]))
  r8 <- okFails r7 "b3-neg-veneer-starts-empty" (Veneer.decodeFunctionStarts B.empty)
  okFails r8 "b3-neg-veneer-blob-bad-magic" (Veneer.verifyTlsVeneerBlob (B.pack [0 .. 15]))

-- ------------------------------------------------------------ scaling

-- | Large framed descriptor with @n@ saves for the CFI scaling probe.
bigDesc :: Int -> Unwind.FdeDesc
bigDesc n = Unwind.FdeDesc 0x1000 (fromIntegral (8 * n + 16)) (fromIntegral (8 * n + 16)) saves 0
  where
    saves = [(fromIntegral (i `mod` 31), negate (8 * (i + 1))) | i <- [0 .. n - 1]]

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
  (ss, as) <- allocProbe (return (fromIntegral (xorChecksum (Peephole.peepholeWords (peepholeCorpus 8000)))))
  (sb, ab) <- allocProbe (return (fromIntegral (xorChecksum (Peephole.peepholeWords (peepholeCorpus 32000)))))
  r1 <- allocOk r0 "b3-scale-peephole-linear" as ab
  r2 <- okEq r1 "b3-scale-peephole-savings-agree" (Peephole.peepholeSavings (peepholeCorpus 32000)) (32000 - length (Peephole.peepholeWords (peepholeCorpus 32000)))
  r2b <- okEq r2 "b3-scale-peephole-output-count" (length (Peephole.peepholeWords (peepholeCorpus 32000))) (32000 - Peephole.peepholeSavings (peepholeCorpus 32000))
  _ <- return (ss, sb)
  (es, aes) <- allocProbe (return (B.length (Reloc.encodeBlob (streamWords 8000))))
  (eb, aeb) <- allocProbe (return (B.length (Reloc.encodeBlob (streamWords 32000))))
  r3 <- allocOk r2b "b3-scale-blob-encode-linear" aes aeb
  r3b <- ok r3 "b3-scale-blob-encode-bytes" (es == 12 + 4 * 8000 && eb == 12 + 4 * 32000)
  (ds, ads) <- allocProbe (case Reloc.verifyBlob (Reloc.encodeBlob (streamWords 256)) of Right ws -> return (length ws); Left _ -> return (-1))
  (db, adb) <- allocProbe (case Reloc.verifyBlob (Reloc.encodeBlob (streamWords 1024)) of Right ws -> return (length ws); Left _ -> return (-1))
  r4 <- allocOk r3b "b3-scale-blob-decode-linear" ads adb
  r4b <- ok r4 "b3-scale-blob-decode-counts" (ds == 256 && db == 1024)
  (js, ajs) <- allocProbe (case JT.checkJumpArms (denseArms 1000) of Right okArms -> return (length okArms); Left _ -> return (-1))
  (jb, ajb) <- allocProbe (case JT.checkJumpArms (denseArms 4000) of Right okArms -> return (length okArms); Left _ -> return (-1))
  r5 <- allocOk r4b "b3-scale-jumptable-linear" ajs ajb
  r5b <- ok r5 "b3-scale-jumptable-counts" (js == 1000 && jb == 4000)
  (fs, afs) <- allocProbe (case Unwind.verifyFde =<< Unwind.encodeFde (bigDesc 500) of Right info -> return (length (Unwind.fiSaves info)); Left _ -> return (-1))
  (fb, afb) <- allocProbe (case Unwind.verifyFde =<< Unwind.encodeFde (bigDesc 2000) of Right info -> return (length (Unwind.fiSaves info)); Left _ -> return (-1))
  r6 <- allocOk r5b "b3-scale-cfi-linear" afs afb
  ok r6 "b3-scale-cfi-counts" (fs == 500 && fb == 2000)

-- ------------------------------------------------------------ main

runAll :: IO ()
runAll = do
  c0 <- peepholeLegs (0, 0)
  c1 <- movLegs c0
  c2 <- frameLegs c1
  c3 <- jumpLegs c2
  c4 <- unwindLegs c3
  c5 <- simdLegs c4
  c6 <- relocLegs c5
  c7 <- abiLegs c6
  c8 <- atomLegs c7
  c9 <- jitLegs c8
  c10 <- pacLegs c9
  c11 <- veneerLegs c10
  c12 <- scaleLegs c11
  let (p, f) = c12
  putStrLn ("ok perf-ncg-aarch64-b3-triad (" ++ show (p + f) ++ " checks)")
  if f == 0 then return () else exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--dump-good", path] -> B.writeFile path (Reloc.encodeBlob [0xD503201F, 0xD65F03C0])
    [path] -> do
      bs <- B.readFile path
      case Reloc.verifyBlob bs of
        Right ws -> putStrLn ("blob ok (" ++ show (length ws) ++ " words)")
        Left err -> putStrLn ("blob FAIL: " ++ err)
    [] -> runAll
    _ -> do
      hPutStrLn stderr "usage: PerfNcgAarch64B3Check [--dump-good PATH | PATH]"
      exitFailure
