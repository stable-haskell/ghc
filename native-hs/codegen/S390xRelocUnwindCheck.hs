-- SPDX-License-Identifier: Apache-2.0
-- | Slot 9A check suite: s390x ELF64 relocations, long relative
-- branches, DWARF @.eh_frame@\/CFI frames, the section\/@RELA@
-- verifier, and the Slice 3 atomic\/TLS\/vector subset.
--
-- Groups:
--
-- * @gRelocNumbers@: System V relocation number pins, including the
--   PIC pair (See Note [s390x relocation numbers] in
--   S390xBinaryEncode) and the @PLT32DBL@\/@GOTENT@ resolution domains;
-- * @gAtomic@: @CS@\/@CDSG@\/@EAR@\/@AGFI@ byte goldens, the
--   @BCR 14,0@\/@BCR 15,0@ serialization idiom, oracle-executed
--   swap-taken and mismatch-reload paths, and fail-closed refusals
--   (odd @CDSG@ register pairs at encode and simulate time,
--   out-of-range displacements, bad access registers);
-- * @gTLS@: TLS relocation numbers (@49@, @51@) and resolution
--   domains, @LGRL@\/@AGFI@\/@EAR@ goldens, the PIC prologue golden
--   (@%r12@ GOT base + @IEENT@ + @EAR@), oracle-executed IE self-load
--   and LE thread-pointer computation, the TLS object round trip,
--   and fail-closed refusals (odd @IEENT@ delta, @LE64@ range);
-- * @gVector@: @VLEIB@\/@VLEIG@\/@VFA@\/@VFADB@ byte goldens
--   (including the two GAS goldens and the @M6=3@ equivalence),
--   oracle-executed inserts and BFP-long adds, and fail-closed
--   refusals (bad @v0@..@v31@ operands, @M3@\/@I2@\/@M6@ range,
--   hand-byte decode and unmodelled-@M6@ traps);
-- * @gBranch@: @JG@\/@BRASL@\/@LARL@ byte goldens, the shared
--   halfword PC-relative choke point ('halfwordReloc'), GOT\/PLT
--   dispatch bytes, an oracle-executed @JG@ skip, and fail-closed
--   refusals (odd deltas, 32-bit range, invalid registers);
-- * @gDwarf@: LEB128 goldens, CIE\/FDE goldens, @frameProgram@
--   goldens, round trips, and fail-closed unwind frames (see See Note
--   [s390x CFI contract] in S390xDwarf);
-- * @gElfReloc@: @RELA@ goldens, the good-object round trip, and
--   fail-closed section\/symbol\/relocation mutations (see See Note
--   [s390x verifiable relocatable subset] in S390xElfReloc).
--
-- CLI: no arguments runs the suite; @--dump-good PATH@ writes the
-- canonical good object and @--dump-tls-good PATH@ the canonical TLS
-- object, both shared with the python triads; any other non-flag
-- argument is a file to classify (@VERIFY-OK@ or @VERIFY-REJECT@,
-- never a crash).
module Main (main) where

import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word64)
import qualified Data.ByteString as B
import Control.Exception (IOException, catch)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import S390xBinaryEncode
import S390xDwarf
import S390xElf64Writer (emitS390xExec)
import S390xElfReloc
import S390xSimOracle

-- | One named check.
type Check = (String, Bool)

-- | Code base for the assembled probes.
codeBase :: Word64
codeBase = 0x10000

-- | Fails-closed assertion: the computation must fail with a message
-- containing the fragment.
failsWith :: Either String a -> String -> Bool
failsWith (Left msg) frag = frag `isInfixOf` msg
failsWith (Right _) _ = False

-- | Raw code bytes of an assembled image, in address order.
progBytes :: Prog -> [Word8]
progBytes prog =
  [b | (_, b) <- Map.toAscList (progCode prog)]

-- | Assemble @is@ at 'codeBase' and run @label@ with @regs@.
runEntry :: [S390xInstr] -> String -> [(Int, Word64)] -> Either String Cpu
runEntry is label regs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "s390x-check: no entry") Right (entryAddr prog label)
  runProcF prog entry regs [] 0x8000 2000000

-- | Run @label@ and return @%r2@.
runR2 :: [S390xInstr] -> String -> [(Int, Word64)] -> Either String Word64
runR2 is label regs = fmap (`readReg` 2) (runEntry is label regs)

-- | Assemble @is@ at 'codeBase' and run @label@ with an
-- access-register file.
runEntryAR :: [S390xInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Cpu
runEntryAR is label regs ars = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "s390x-check: no entry") Right (entryAddr prog label)
  runProcAR prog entry regs [] ars 0x8000 2000000

-- | Assemble @is@ at 'codeBase' and run @label@ with a
-- vector-register file.
runEntryV :: [S390xInstr] -> String -> [(Int, (Word64, Word64))]
  -> Either String Cpu
runEntryV is label vregs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "s390x-check: no entry") Right (entryAddr prog label)
  runProcV prog entry vregs 0x8000 2000000

-- | Run @label@ and return vector register @v@ as @(hi, lo)@.
runV :: [S390xInstr] -> String -> [(Int, (Word64, Word64))] -> Int
  -> Either String (Word64, Word64)
runV is label vregs v = fmap (`readVReg` v) (runEntryV is label vregs)

-- | Assemble @is@ at 'codeBase', seed data memory at @label@'s
-- address with @seed@ bytes, and run @entry@. Used for PC-relative
-- loads (@LGRL@) whose target is data, never code: the oracle keeps
-- code and data memories separate.
runEntrySeeded :: [S390xInstr] -> String -> String -> [Word8]
  -> Either String Cpu
runEntrySeeded is entry label seed = do
  prog <- loadProc codeBase is
  entryA <- maybe (Left "s390x-check: no entry") Right (entryAddr prog entry)
  base <- maybe (Left "s390x-check: no seed label") Right (entryAddr prog label)
  runProcFull prog entryA [] [] [] [] (zip [base ..] seed) 0x8000 2000000

-- | Run hand-assembled bytes from 'codeBase' (bypasses the encoder,
-- so the simulator's own fail-closed decode\/execute paths are
-- tested instead of the encoder's refusals).
runBytes :: [Word8] -> Either String Cpu
runBytes bs =
  runProc prog codeBase [] 0x8000 2000
  where
    prog = Prog (Map.fromList (zip [codeBase ..] bs))
      (Map.fromList [("go", codeBase)])

-- ---------------------------------------------------------------------------
-- Relocation numbers.
-- ---------------------------------------------------------------------------

gRelocNumbers :: [Check]
gRelocNumbers =
  [ ("reloc-pc16dbl", relocNumber RK_PC16DBL == 17)
  , ("reloc-pc32dbl", relocNumber RK_PC32DBL == 19)
  , ("reloc-plt32dbl", relocNumber RK_PLT32DBL == 20)
  , ("reloc-gotent", relocNumber RK_GOTENT == 26)
  , ("reloc-abs64", relocNumber RK_ABS64 == 22)
  , ("reloc-tls-ieent", relocNumber RK_TLS_IEENT == 49)
  , ("reloc-tls-le64", relocNumber RK_TLS_LE64 == 51)
  , ("reloc-tls-distinct",
      relocNumber RK_TLS_IEENT /= relocNumber RK_TLS_LE64
      && relocNumber RK_TLS_IEENT /= relocNumber RK_GOTENT
      && relocNumber RK_TLS_LE64 /= relocNumber RK_ABS64)
  , ("reloc-pic-distinct",
      relocNumber RK_PLT32DBL /= relocNumber RK_PC32DBL
      && relocNumber RK_GOTENT /= relocNumber RK_ABS64)
  , ("reloc-all-distinct",
      relocNumber RK_PC16DBL /= relocNumber RK_PC32DBL
      && relocNumber RK_PC32DBL /= relocNumber RK_PLT32DBL
      && relocNumber RK_PLT32DBL /= relocNumber RK_GOTENT
      && relocNumber RK_GOTENT /= relocNumber RK_ABS64
      && relocNumber RK_PC16DBL /= relocNumber RK_ABS64)
  ]

-- ---------------------------------------------------------------------------
-- Long relative branches and the halfword choke point.
-- ---------------------------------------------------------------------------

gBranch :: [Check]
gBranch =
  [ ("jg-len", instrLen (SJG "x") == 6)
  , ("jg-fwd", fmap progBytes (loadProc codeBase [SJG "t", SLabel "t"])
      == Right [0xC0, 0xF4, 0x00, 0x00, 0x00, 0x03])
  , ("jg-back", fmap progBytes (loadProc codeBase
      [SLabel "t", SLGHI r1 1, SJG "t"])
      == Right [0xA7, 0x19, 0x00, 0x01, 0xC0, 0xF4, 0xFF, 0xFF, 0xFF, 0xFE])
  , ("jg-brcl15-equiv",
      fmap progBytes (loadProc codeBase [SJG "t", SLabel "t"])
      == fmap progBytes (loadProc codeBase [SBRCL 15 "t", SLabel "t"]))
  , ("jg-exec", runR2
      [ SLabel "go", SJG "skip", SLGHI r2 99
      , SLabel "skip", SLGHI r2 7, SBR r14] "go" []
      == Right 7)
  , ("halfword-fwd-max",
      halfwordReloc "T" 0 4294967294 == Right 0x7FFFFFFF)
  , ("halfword-back-min",
      halfwordReloc "T" 4294967296 0 == Right 0x80000000)
  , ("halfword-one",
      halfwordReloc "T" 0x1000 0x1002 == Right 1)
  , ("gotent-bytes",
      resolveReloc RK_GOTENT 0x1000 0x2000 == Right [0, 0, 0x08, 0x00])
  , ("plt32dbl-bytes",
      resolveReloc RK_PLT32DBL 0x1000 0x1040 == Right [0, 0, 0x00, 0x20])
  , ("neg-jg-odd",
      resolveReloc RK_PC32DBL 0x10000 0x10001 `failsWith` "odd")
  , ("neg-gotent-odd",
      resolveReloc RK_GOTENT 0x1000 0x1001 `failsWith` "odd")
  , ("neg-plt-range",
      resolveReloc RK_PLT32DBL 0 0x100000000 `failsWith` "out of range")
  , ("neg-halfword-range",
      halfwordReloc "T" 0 0x100000000 `failsWith` "out of range")
  , ("neg-bad-reg-mk", mkReg 16 == Nothing && mkReg (-1) == Nothing)
  , ("neg-bad-reg-enc", encodeInstr (SLARL (Reg 16) "x") == Nothing)
  ]

-- ---------------------------------------------------------------------------
-- Slice 3 atomics: CS/CDSG/EAR/AGFI plus BCR serialization.
-- ---------------------------------------------------------------------------

-- | Scratch doubleword for the atomic kernels (fresh RAM per run,
-- so sharing one address across kernels is safe).
s3Word :: Word64
s3Word = 0x9000

gAtomic :: [Check]
gAtomic =
  [ ("cs-len", instrLen (SCS r1 r3 0 r4) == 4)
  , ("cdsg-len", instrLen (SCDSG r2 r4 0 r5) == 6)
  , ("ear-len", instrLen (SEAR r2 0) == 4)
  , ("agfi-len", instrLen (SAGFI r2 64) == 6)
  , ("cs-golden",
      fmap progBytes (loadProc codeBase [SCS r1 r3 16 r4])
        == Right [0xBA, 0x13, 0x40, 0x10])
  , ("cdsg-golden",
      fmap progBytes (loadProc codeBase [SCDSG r2 r4 32 r5])
        == Right [0xEB, 0x24, 0x50, 0x20, 0x00, 0x3E])
  , ("ear-golden",
      fmap progBytes (loadProc codeBase [SEAR r2 0])
        == Right [0xB2, 0x4F, 0x00, 0x20])
  , ("agfi-golden",
      fmap progBytes (loadProc codeBase [SAGFI r2 64])
        == Right [0xC2, 0x28, 0x00, 0x00, 0x00, 0x40])
  , ("bcr14-golden",
      fmap progBytes (loadProc codeBase [SBCR 14 r0])
        == Right [0x07, 0xE0])
  , ("bcr15-golden",
      fmap progBytes (loadProc codeBase [SBCR 15 r0])
        == Right [0x07, 0xF0])
  , ("cs-exec-taken", runR2
      [ SLabel "go"
      , SLGFI r6 (fromIntegral s3Word)
      , SLGHI r1 41
      , SSTG r1 0 r6
      , SLGHI r1 41
      , SLGHI r2 7
      , SCS r1 r2 4 r6
      , SBCR 14 r0
      , SLG r2 0 r6
      , SBR r14] "go" []
      == Right 7)
  , ("cs-exec-mismatch", runR2
      [ SLabel "go"
      , SLGFI r6 (fromIntegral s3Word)
      , SLGHI r1 41
      , SSTG r1 0 r6
      , SLGHI r1 999
      , SLGHI r2 7
      , SCS r1 r2 4 r6
      , SLGR r2 r1
      , SBR r14] "go" []
      == Right 41)
  , ("cdsg-exec-taken", runR2
      [ SLabel "go"
      , SLGFI r6 (fromIntegral s3Word)
      , SLGHI r7 1
      , SSTG r7 0 r6
      , SLGHI r7 2
      , SSTG r7 8 r6
      , SLGHI r2 1
      , SLGHI r3 2
      , SLGHI r4 3
      , SLGHI r5 4
      , SCDSG r2 r4 0 r6
      , SBCR 15 r0
      , SLG r2 0 r6
      , SBR r14] "go" []
      == Right 3)
  , ("cdsg-exec-mismatch",
      fmap (\c -> (readReg c 2, readReg c 3))
        (runEntry
          [ SLabel "go"
          , SLGFI r6 (fromIntegral s3Word)
          , SLGHI r7 1
          , SSTG r7 0 r6
          , SLGHI r7 2
          , SSTG r7 8 r6
          , SLGHI r2 9
          , SLGHI r3 9
          , SLGHI r4 3
          , SLGHI r5 4
          , SCDSG r2 r4 0 r6
          , SBR r14] "go" [])
      -- Mismatch reloads both halves (@r2:=1@, @r3:=2@); memory keeps
      -- @1:2@, so the taken path storing @3:4@ pins the opposite side.
      == Right (1, 2))
  , ("ear-exec",
      fmap (`readReg` 2)
        (runEntryAR [SLabel "go", SEAR r2 0, SBR r14] "go" [] [(0, 0x10000)])
        == Right 0x10000)
  , ("agfi-exec",
      fmap (`readReg` 2)
        (runEntryAR
          [SLabel "go", SEAR r2 0, SAGFI r2 0x40, SBR r14]
          "go" [] [(0, 0x10000)])
        == Right 0x10040)
  , ("neg-cdsg-odd-r1",
      encodeInstr (SCDSG (Reg 1) r3 0 r4) == Nothing)
  , ("neg-cdsg-odd-r3",
      encodeInstr (SCDSG r2 (Reg 3) 0 r4) == Nothing)
  , ("neg-cdsg-disp",
      encodeInstr (SCDSG r2 r4 4096 r5) == Nothing)
  , ("neg-cs-disp",
      encodeInstr (SCS r1 r3 4096 r4) == Nothing)
  , ("neg-ear-bad-ar",
      encodeInstr (SEAR r2 16) == Nothing)
  , ("neg-cdsg-sim-odd",
      runBytes [0xEB, 0x13, 0x50, 0x20, 0x00, 0x3E]
        `failsWith` "odd register pair")
  ]

-- ---------------------------------------------------------------------------
-- Slice 3 TLS: EAR thread pointer, IE (LGRL + IEENT) and LE (AGFI + LE64).
-- ---------------------------------------------------------------------------

gTLS :: [Check]
gTLS =
  [ ("ieent-bytes",
      resolveReloc RK_TLS_IEENT 0x1000 0x2000 == Right [0, 0, 0x08, 0x00])
  , ("le64-bytes",
      resolveReloc RK_TLS_LE64 0 0x40 == Right [0, 0, 0, 0x40])
  , ("le64-negative",
      resolveReloc RK_TLS_LE64 0 0xFFFFFFFFFFFFFFC0
        == Right [0xFF, 0xFF, 0xFF, 0xC0])
  , ("lgrl-golden",
      fmap progBytes (loadProc codeBase
        [SLabel "g", STLS_IE r1 "g", SBR r14])
        == Right [0xC4, 0x1C, 0x00, 0x00, 0x00, 0x00, 0x07, 0xFE])
  , ("lgrl-exec",
      fmap (`readReg` 1)
        (runEntrySeeded
          [SLabel "g", STLS_IE r1 "t", SBR r14, SLabel "t"]
          "g" "t"
          [0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88])
        == Right 0x1122334455667788)
  , ("tls-pic-prologue",
      fmap progBytes (loadProc codeBase
        [ SLabel "go"
        , SLARL r12 "got"
        , STLS_IE r1 "tv"
        , SEAR r3 0
        , SLabel "got"
        , SLabel "tv"])
        == Right
          [ 0xC0, 0xC0, 0x00, 0x00, 0x00, 0x08
          , 0xC4, 0x1C, 0x00, 0x00, 0x00, 0x05
          , 0xB2, 0x4F, 0x00, 0x30])
  , ("tls-good-verifies",
      fmap verifyRelocObject tlsGoodObject
        == Right (Right (RelocSummary 18 64 2 2)))
  , ("neg-ieent-odd",
      resolveReloc RK_TLS_IEENT 0x1000 0x1001 `failsWith` "odd")
  , ("neg-le64-range-hi",
      resolveReloc RK_TLS_LE64 0 0x80000000 `failsWith` "out of range")
  , ("neg-le64-range-lo",
      resolveReloc RK_TLS_LE64 0 0xFFFFFFFF7FFFFFFF `failsWith` "out of range")
  ]

-- ---------------------------------------------------------------------------
-- Slice 3 Vector Facility: VLEIB/VLEIG inserts and VFA BFP-long adds.
-- ---------------------------------------------------------------------------

gVector :: [Check]
gVector =
  [ ("vleib-len", instrLen (SVLEIB v0 0 0) == 6)
  , ("vleig-len", instrLen (SVLEIG v0 0 0) == 6)
  , ("vfa-len", instrLen (SVFA v0 v1 v2 3) == 6)
  , ("vfadb-len", instrLen (SVFADB v0 v1 v2) == 6)
  , ("vleib-golden",
      fmap progBytes (loadProc codeBase [SVLEIB v15 (-32765) 12])
        == Right [0xE7, 0xF0, 0x80, 0x03, 0xC0, 0x40])
  , ("vleig-golden",
      fmap progBytes (loadProc codeBase [SVLEIG v15 (-32765) 12])
        == Right [0xE7, 0xF0, 0x80, 0x03, 0xC0, 0x42])
  , ("vfadb-golden",
      fmap progBytes (loadProc codeBase [SVFADB v15 v17 v20])
        == Right [0xE7, 0xF1, 0x40, 0x00, 0x36, 0xE3])
  , ("vleib-ext-golden",
      fmap progBytes (loadProc codeBase [SVLEIB v20 1 0])
        == Right [0xE7, 0x40, 0x00, 0x01, 0x08, 0x40])
  , ("vfa-m6-equiv",
      fmap progBytes (loadProc codeBase [SVFA v1 v2 v3 3])
        == fmap progBytes (loadProc codeBase [SVFADB v1 v2 v3]))
  , ("vleib-exec",
      runV [SLabel "go", SVLEIB v1 0x41 0, SBR r14] "go" [] 1
        == Right (0x4100000000000000, 0))
  , ("vleig-exec",
      runV
        [ SLabel "go"
        , SVLEIG v2 (-1) 0
        , SVLEIG v2 0x0102 1
        , SBR r14] "go" [] 2
        == Right (0xFFFFFFFFFFFFFFFF, 0x0102))
  , ("vfadb-exec",
      runV [SLabel "go", SVFADB v1 v2 v3, SBR r14] "go"
        [ (2, (0x3FF8000000000000, 0x4002000000000000))
        , (3, (0x4004000000000000, 0x4008000000000000))] 1
        == Right (0x4010000000000000, 0x4015000000000000))
  , ("neg-vreg-mk", mkVReg 32 == Nothing && mkVReg (-1) == Nothing)
  , ("neg-vreg-enc",
      encodeInstr (SVLEIB (VReg 32) 0 0) == Nothing)
  , ("neg-vleib-m3",
      encodeInstr (SVLEIB v0 0 16) == Nothing)
  , ("neg-vleig-m3",
      encodeInstr (SVLEIG v0 0 16) == Nothing)
  , ("vleig-m3-sim-split",
      -- The assembler accepts @M3=2@ (any 4-bit mask), but only lanes
      -- 0..1 exist, so simulation traps: encode-accept versus
      -- execute-refuse, pinned end to end.
      fmap (`readVReg` 2)
        (runEntryV [SLabel "go", SVLEIG v2 0 2, SBR r14] "go" [])
        `failsWith` "bad VLEIG element")
  , ("neg-vleib-i2hi",
      encodeInstr (SVLEIB v0 32768 0) == Nothing)
  , ("neg-vleib-i2lo",
      encodeInstr (SVLEIB v0 (-32769) 0) == Nothing)
  , ("neg-vfa-m6",
      encodeInstr (SVFA v0 v1 v2 16) == Nothing)
  , ("neg-vx-decode",
      runBytes [0xE7, 0x00, 0x00, 0x00, 0x00, 0x99]
        `failsWith` "unknown vector op")
  , ("neg-vfa-m6-sim",
      runBytes [0xE7, 0x10, 0x20, 0x00, 0x70, 0xE3]
        `failsWith` "unmodelled VFA M6")
  , ("neg-vleig-m3-sim",
      runBytes [0xE7, 0x00, 0x00, 0x00, 0x20, 0x42]
        `failsWith` "bad VLEIG element")
  ]

-- ---------------------------------------------------------------------------
-- DWARF .eh_frame / CFI.
-- ---------------------------------------------------------------------------

-- | Canonical frame description: 160-byte frame, @%r14@ saved at the
-- top slot (@CFA-8@).
frameProg :: Either String [Word8]
frameProg = frameProgram 160 [(14, -8)]

-- | One FDE covering [@codeBase@, @codeBase@ + 8) with the canonical
-- program.
fdeBytes :: [Word8]
fdeBytes = case frameProg of
  Left _ -> []
  Right prog -> fdeRecord codeBase 8 prog

gDwarf :: [Check]
gDwarf =
  [ ("uleb-0", encodeUleb 0 == [0x00])
  , ("uleb-128", encodeUleb 128 == [0x80, 0x01])
  , ("uleb-160", encodeUleb 160 == [0xA0, 0x01])
  , ("uleb-max", decodeUleb (encodeUleb 0xFFFFFFFFFFFFFFFF)
      == Right (0xFFFFFFFFFFFFFFFF, 10))
  , ("sleb-neg8", encodeSleb (-8) == [0x78])
  , ("sleb-roundtrips",
      all (\n -> decodeSleb (encodeSleb n) == Right (n, length (encodeSleb n)))
        [-8, -1, 0, 63, 64, -129, 2147483647, -2147483648])
  , ("cie-golden", cieRecord ==
      [0x00, 0x00, 0x00, 0x0C, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00,
       0x02, 0x78, 0x0E, 0x00, 0x00, 0x00])
  , ("defcfa-golden",
      frameProgram 160 [] == Right [0x0C, 0x0F, 0xA0, 0x01])
  , ("frame-golden",
      frameProg == Right [0x0C, 0x0F, 0xA0, 0x01, 0x11, 0x0E, 0x01])
  , ("fde-roundtrip",
      verifyEhFrame codeBase 64 (cieRecord ++ fdeBytes) == Right [(codeBase, 8)])
  , ("ehframe-two",
      verifyEhFrame codeBase 64 (emitEhFrame
        [(codeBase, 8, progOr []), (codeBase + 8, 8, progOr [])])
        == Right [(codeBase, 8), (codeBase + 8, 8)])
  , ("neg-frame-size0",
      frameProgram 0 [] `failsWith` "frame size")
  , ("neg-frame-unaligned",
      frameProgram 12 [] `failsWith` "frame size")
  , ("neg-frame-badreg",
      frameProgram 160 [(16, -8)] `failsWith` "register")
  , ("neg-frame-outside",
      frameProgram 160 [(14, -168)] `failsWith` "outside frame")
  , ("neg-frame-unaligned-off",
      frameProgram 160 [(14, -4)] `failsWith` "multiple of 8")
  , ("neg-cie-ver",
      verifyEhFrame codeBase 64 (patchByte cieRecord 8 2 ++ fdeBytes)
        `failsWith` "bad CIE")
  , ("neg-cie-aug",
      verifyEhFrame codeBase 64 (patchByte cieRecord 9 0x78 ++ fdeBytes)
        `failsWith` "bad CIE")
  , ("neg-cie-codealign",
      verifyEhFrame codeBase 64 (patchByte cieRecord 10 1 ++ fdeBytes)
        `failsWith` "code alignment")
  , ("neg-cie-dataalign",
      verifyEhFrame codeBase 64 (patchByte cieRecord 11 0x7C ++ fdeBytes)
        `failsWith` "data alignment")
  , ("neg-cie-racol",
      verifyEhFrame codeBase 64 (patchByte cieRecord 12 0x0F ++ fdeBytes)
        `failsWith` "return column")
  , ("neg-fde-cieptr",
      verifyEhFrame codeBase 64 (cieRecord ++ patchByte fdeBytes 7 1)
        `failsWith` "unknown CIE")
  , ("neg-fde-outside",
      verifyEhFrame codeBase 64 (cieRecord ++ outsider)
        `failsWith` "outside .text")
  , ("neg-fde-empty-range",
      verifyEhFrame codeBase 64 (cieRecord ++ fdeRecord codeBase 0 (progOr []))
        `failsWith` "empty FDE range")
  , ("neg-fde-odd-loc",
      verifyEhFrame codeBase 64 (cieRecord ++ fdeRecord (codeBase + 1) 8 (progOr []))
        `failsWith` "misaligned")
  , ("neg-unsorted",
      verifyEhFrame codeBase 64 (emitEhFrame
        [(codeBase + 8, 8, progOr []), (codeBase, 8, progOr [])])
        `failsWith` "unsorted")
  , ("neg-overlap",
      verifyEhFrame codeBase 64 (emitEhFrame
        [(codeBase, 16, progOr []), (codeBase + 8, 16, progOr [])])
        `failsWith` "unsorted")
  , ("neg-empty-prog",
      verifyEhFrame codeBase 64 (cieRecord ++ fdeRecord codeBase 8 [])
        `failsWith` "empty FDE program")
  , ("neg-no-defcfa",
      verifyEhFrame codeBase 64 (cieRecord ++ fdeRecord codeBase 8 [0x00])
        `failsWith` "DW_CFA_def_cfa")
  , ("neg-bad-opcode",
      verifyEhFrame codeBase 64 (cieRecord ++ fdeRecord codeBase 8 (progOr [] ++ [0xFF]))
        `failsWith` "unknown CFI opcode")
  , ("neg-cfa-reg",
      verifyEhFrame codeBase 64 (cieRecord ++ fdeRecord codeBase 8 [0x0C, 0x0E, 0xA0, 0x01])
        `failsWith` "anchored at %r15")
  , ("neg-truncated",
      verifyEhFrame codeBase 64 (take (length (cieRecord ++ fdeBytes) - 3) (cieRecord ++ fdeBytes))
        `failsWith` "truncated")
  , ("neg-empty-section",
      verifyEhFrame codeBase 64 [] `failsWith` "empty .eh_frame")
  , ("neg-no-fde",
      verifyEhFrame codeBase 64 cieRecord `failsWith` "no FDE")
  , ("neg-second-cie",
      -- Positionally a second zero-id record is an FDE (see
      -- 'splitOne'): a 12-byte one cannot hold location+range and
      -- fails closed as a truncated FDE.
      verifyEhFrame codeBase 64 (cieRecord ++ cieRecord)
        `failsWith` "truncated FDE header")
  ]
  where
    progOr :: [Word8] -> [Word8]
    progOr fallback = case frameProg of
      Right prog -> prog
      Left _ -> fallback
    outsider :: [Word8]
    outsider = case frameProg of
      Right prog -> fdeRecord (codeBase + 0x1000) 8 prog
      Left _ -> []
    patchByte :: [Word8] -> Int -> Word8 -> [Word8]
    patchByte bs i v = take i bs ++ [v] ++ drop (i + 1) bs

-- ---------------------------------------------------------------------------
-- ELF64 section / RELA objects.
-- ---------------------------------------------------------------------------

-- | Canonical good object: three @LARL@ slots relocated by the three
-- 32-bit @*DBL@ kinds, then @BR %r14@. Shared with @--dump-good@ and
-- the python triad.
goodSpec :: RelocSpec
goodSpec = RelocSpec
  { specText =
      [0xC0, 0x50, 0x00, 0x00, 0x00, 0x06
      , 0xC0, 0x10, 0x00, 0x00, 0x00, 0x06
      , 0xC0, 0x10, 0x00, 0x00, 0x00, 0x06
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "main" 1 2 1 0 20
      , SymSpec "ext_fn" 1 2 0 0 0
      , SymSpec "ext_var" 1 1 0 0 8
      ]
  , specRelas =
      [ RelaEntry 2 1 19 0
      , RelaEntry 8 2 20 0
      , RelaEntry 14 3 26 0
      ]
  }

-- | The good object, or the emission error.
goodObject :: Either String B.ByteString
goodObject = emitRelocObject goodSpec

-- | Canonical TLS object: an @LGRL@ IE slot (patched by
-- @R_390_TLS_IEENT@), an @AGFI@ LE slot (patched by
-- @R_390_TLS_LE64@), @EAR %r2,%a0@, then @BR %r14@. Shared with
-- @--dump-tls-good@ and the python triad.
tlsGoodSpec :: RelocSpec
tlsGoodSpec = RelocSpec
  { specText =
      [0xC4, 0x1C, 0x00, 0x00, 0x00, 0x06
      , 0xC2, 0x28, 0x00, 0x00, 0x00, 0x06
      , 0xB2, 0x4F, 0x00, 0x20
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "main" 1 2 1 0 18
      , SymSpec "tlsvar" 1 1 0 0 8
      ]
  , specRelas =
      [ RelaEntry 2 2 49 0
      , RelaEntry 8 2 51 0
      ]
  }

-- | The TLS good object, or the emission error.
tlsGoodObject :: Either String B.ByteString
tlsGoodObject = emitRelocObject tlsGoodSpec

-- | File offset of the @.rela.text@ entries in the good object,
-- re-derived from the documented layout (@.text@ at 64, 8-aligned
-- @.rela.text@ after it).
goodRelaOff :: Int
goodRelaOff = alignUp8 (64 + length (specText goodSpec))

-- | Round @n@ up to a multiple of 8.
alignUp8 :: Int -> Int
alignUp8 n = ((n + 7) `div` 8) * 8

-- | Patch one byte of the good object (total: every mutation site is
-- checked against the good length first).
patchGood :: [(Int, Word8)] -> Either String B.ByteString
patchGood patches = do
  good <- goodObject
  let bytes = B.unpack good
  if any (\(i, _) -> i < 0 || i >= length bytes) patches
    then Left "s390x-check: patch site outside good object"
    else Right (B.pack (apply patches bytes))
  where
    apply :: [(Int, Word8)] -> [Word8] -> [Word8]
    apply [] bs = bs
    apply ((i, v) : rest) bs = apply rest (take i bs ++ [v] ++ drop (i + 1) bs)

-- | Section-header offset of the good object, re-derived from the
-- documented layout (64-byte header, then the padded sections).
goodShoff :: Int
goodShoff =
  let textLen = length (specText goodSpec)
      relaLen = 3 * 24
      symLen = 24 + 3 * 24
      strLen = 1 + (4 + 1) + (6 + 1) + (7 + 1)
      shstrLen = 44
      relaOff = alignUp8 (64 + textLen)
      symOff = relaOff + relaLen
      strOff = symOff + symLen
      shstrOff = strOff + strLen
  in alignUp8 (shstrOff + shstrLen)

gElfReloc :: [Check]
gElfReloc =
  [ ("rela-roundtrip",
      decodeRela (encodeRela (RelaEntry 8 2 20 0)) == Right (RelaEntry 8 2 20 0))
  , ("rela-golden",
      encodeRela (RelaEntry 2 1 19 0) ==
        [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x02
        , 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x13
        , 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
  , ("good-verifies",
      fmap verifyRelocObject goodObject
        == Right (Right (RelocSummary 20 64 3 3)))
  , ("good-summary-text",
      case fmap verifyRelocObject goodObject of
        Right (Right s) -> sumTextLen s == 20 && sumTextOff s == 64
        _ -> False)
  , ("neg-bad-magic",
      fmap verifyRelocObject (fmap (B.cons 0x00 . B.drop 1) goodObject)
        `failsWith2` "bad ELF magic")
  , ("neg-short",
      verifyRelocObject (B.pack [0x7F, 0x45, 0x4C, 0x46]) `failsWith` "too short")
  , ("neg-etexec",
      case emitS390xExec 0x10000 [0xC0, 0x50, 0x00, 0x00, 0x00, 0x03] of
        Left _ -> False
        Right exec -> verifyRelocObject exec `failsWith` "not ET_REL")
  , ("neg-shoff-outside",
      -- @e_shoff@ lives at 40 (@e_phoff@ at 32 stays zero); maxing it
      -- out pushes every section header outside the file.
      fmap verifyRelocObject (patchGood (zip [40 .. 47] (repeat 0xFF)))
        `failsWith2` "outside file")
  , ("neg-bad-shstrndx",
      fmap verifyRelocObject (patchGood [(62, 0), (63, 99)])
        `failsWith2` "bad shstrndx")
  , ("neg-unknown-type",
      fmap verifyRelocObject (patchGood [(goodRelaOff + 15, 0x63)])
        `failsWith2` "unknown relocation type")
  , ("neg-sym-oob",
      fmap verifyRelocObject (patchGood [(goodRelaOff + 11, 0x63)])
        `failsWith2` "symbol index out of range")
  , ("neg-offset-outside",
      fmap verifyRelocObject (patchGood [(goodRelaOff + 3, 0x01)])
        `failsWith2` "relocation outside target")
  , ("neg-odd-offset",
      fmap verifyRelocObject (patchGood [(goodRelaOff + 7, 0x03)])
        `failsWith2` "misaligned relocation offset")
  , ("neg-addend-range",
      fmap verifyRelocObject (patchGood [(goodRelaOff + 19, 0x01)])
        `failsWith2` "addend out of range")
  , ("neg-rela-bad-link",
      fmap verifyRelocObject (patchGood [(goodShoff + 2 * 64 + 43, 1)])
        `failsWith2` "non-symtab section")
  , ("neg-rela-bad-target",
      fmap verifyRelocObject (patchGood [(goodShoff + 2 * 64 + 47, 3)])
        `failsWith2` "not PROGBITS")
  , ("neg-null-sym",
      fmap verifyRelocObject (patchGood [(goodSymOff, 1)])
        `failsWith2` "null symbol not zero")
  , ("neg-symtab-entsize",
      fmap verifyRelocObject (patchGood [(goodShoff + 3 * 64 + 63, 16)])
        `failsWith2` "entsize")
  , ("neg-missing-symtab",
      fmap verifyRelocObject (patchGood [(goodShoff + 3 * 64 + 3, 0)])
        `failsWith2` "missing .symtab")
  , ("neg-bad-sym-name",
      fmap verifyRelocObject (patchGood [(goodSymOff + 24 + 3, 0xFF)])
        `failsWith2` "bad symbol name")
  ]
  where
    -- | Symbol-table file offset in the good object, re-derived from
    -- the documented layout.
    goodSymOff :: Int
    goodSymOff = goodRelaOff + 3 * 24
    -- | Nested-Either assertion for checks that patch the good object.
    failsWith2 :: Either String (Either String a) -> String -> Bool
    failsWith2 (Left err) frag = frag `isInfixOf` err
    failsWith2 (Right (Left msg)) frag = frag `isInfixOf` msg
    failsWith2 (Right (Right _)) _ = False

-- ---------------------------------------------------------------------------
-- File classification mode.
-- ---------------------------------------------------------------------------

-- | Classify one file on stdout: @VERIFY-OK@ with the summary, or
-- @VERIFY-REJECT@ with the first verifier complaint. Never crashes:
-- unreadable files and trailing garbage classify as rejects.
classifyFile :: FilePath -> IO ()
classifyFile path = readGo `catch` readReject
  where
    readGo = do
      bs <- B.readFile path
      case verifyRelocObject bs of
        Right s -> putStrLn ("VERIFY-OK " ++ path ++ " text=" ++ show (sumTextLen s)
          ++ " syms=" ++ show (sumNumSyms s) ++ " relas=" ++ show (sumNumRelas s))
        Left err -> putStrLn ("VERIFY-REJECT " ++ path ++ ": " ++ err)
    readReject :: IOException -> IO ()
    readReject _ = putStrLn ("VERIFY-REJECT " ++ path ++ ": unreadable file")

-- | Write the canonical good object for the python triad.
dumpGood :: FilePath -> IO Bool
dumpGood path = case goodObject of
  Left err -> do
    hPutStrLn stderr ("dump-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical TLS object for the python triad.
dumpTlsGood :: FilePath -> IO Bool
dumpTlsGood path = case tlsGoodObject of
  Left err -> do
    hPutStrLn stderr ("dump-tls-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

allChecks :: [Check]
allChecks = gRelocNumbers ++ gAtomic ++ gTLS ++ gVector
  ++ gBranch ++ gDwarf ++ gElfReloc

runSuite :: IO Bool
runSuite = do
  mapM_ reportFail fails
  putStrLn ("s390x-reloc-unwind: " ++ show (total - length fails)
    ++ "/" ++ show total ++ " checks passed")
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
    ("--dump-tls-good" : path : _) -> do
      ok <- dumpTlsGood path
      if ok then return () else exitFailure
    _ -> if any ("--" `isPrefixOf`) args
      then do
        hPutStrLn stderr "unknown flag (only --dump-good/--dump-tls-good are supported)"
        exitFailure
      else case args of
        [] -> do
          ok <- runSuite
          if ok then return () else exitFailure
        files -> mapM_ classifyFile files
