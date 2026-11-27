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
-- * @gFPReg@: Slice 4 register BFP byte goldens (@ADBR@-@DDBR@,
--   @AEBR@-@DEBR@, @CDFBR@, @CFDBR@, @LDGR@, @LGDR@), oracle-executed
--   double\/short arithmetic and conversion paths (including the
--   short low-word preservation rule), and fail-closed refusals
--   (@CFDBR@ @M3 > 7@ at encode time, unmodelled @M3@, non-finite and
--   out-of-range traps at simulate time, bad FPRs, unknown @B3@
--   decodes);
-- * @gFrame@: Slice 4 register-save frame goldens (@STMG@\/@LMG@,
--   including the wrapping @r14..r1@ range), the @mkPrologue@ \/
--   @mkEpilogue@ shape and slot pairing, the exact
--   'prologueProgram' CFI golden with its FDE round trip, and
--   fail-closed refusals (caller-saved GPRs, odd and even
--   caller-saved FPRs, duplicate rules, uncovered slots, truncated
--   FDE headers and programs);
-- * @gDispatch@: Slice 4 dynamic dispatch (@BRASL@ via
--   @R_390_PLT32DBL@, @LARL@ via @R_390_GOTENT@) byte goldens,
--   oracle-executed PLT call and GOT-address paths, the PLT object
--   round trip, and fail-closed refusals (odd deltas, bad registers);
-- * @gDwarf@: LEB128 goldens, CIE\/FDE goldens, @frameProgram@
--   goldens, round trips, and fail-closed unwind frames (see See Note
--   [s390x CFI contract] in S390xDwarf);
-- * @gElfReloc@: @RELA@ goldens, the good-object round trip, and
--   fail-closed section\/symbol\/relocation mutations (see See Note
--   [s390x verifiable relocatable subset] in S390xElfReloc);
-- * @gExtInt@: Slice 5 128-bit multiply\/divide (@MLG@\/@DLG@, RXY-a
--   @E3..86@\/@E3..87@) byte goldens, oracle-executed full-width
--   products and quotient\/remainder paths, and fail-closed refusals
--   (odd pairs at encode and simulate time, divide by zero,
--   quotient overflow, out-of-range displacements, unknown RXY ops);
-- * @gLink@: Slice 5 multi-object linking (caller plus callee across
--   @.rela.text@ @R_390_PLT32DBL@ and @R_390_GOTENT@ entries), the
--   sibling tail-call relaxation check, an oracle-executed
--   constant-stack tail-call loop, and fail-closed refusals
--   (duplicate globals, unresolved @UNDEF@ references, invalid
--   @R_390_*@ addends, non-sibling tail-call shapes);
-- * @gMultiFde@: Slice 5 multi-function @.eh_frame@ frame-restore
--   checks (caller plus callee FDEs with decoded @%r14@ restore
--   rules), and fail-closed refusals (single-FDE sections, missing
--   restore rules, duplicate columns, malformed CIE pointers,
--   unsorted or overlapping ranges);
-- * @gVec6@: Slice 6 z15 SIMD vector goldens (@VLM@\/@VSTM@ VRS-b,
--   @VAB@\/@VAF@\/@VAG@ integer lane adds, @VFMDB@ BFP-double lane
--   multiply), oracle-executed spills and lane arithmetic, and
--   fail-closed refusals (misaligned and out-of-range spill
--   displacements, bad vector registers, reserved RXB bit 0, nonzero
--   VRR-c M5, nonzero integer M6, bad VRS-b field\/mask nibbles,
--   misaligned spill addresses and truncated VRR-c bytes at simulate
--   time, unmodelled @VFMDB@ @M6@);
-- * @gTlsAr@: Slice 7 access-register thread pointer
--   (@(%a0 << 32) | %a1@ via @EAR@\/@EAR@\/@SLLG@\/@AGR@, exact to the
--   wrap bit) with the Local-Exec template (@tlsLETemplate@,
--   @R_390_TLS_LE64@) and the GOT-entry Initial-Exec template
--   (@tlsIE64Template@, @R_390_TLS_IE64=48@ absolute-64), the IE64
--   object round trip and link accounting, and fail-closed refusals
--   (misaligned IE64 targets and slots, bad access registers, corrupt
--   TLS relocation link indices, unresolved IE references);
-- * @gCond@: Slice 7 conditional load\/store (@LOCG@ RSY-b @EB..E2@,
--   @STOCG@ RSY-b @EB..E3@, mask in the second-byte low nibble per the
--   GAS goldens), oracle-executed taken\/skipped paths with the
--   condition code preserved, a branch-free maximum kernel, and
--   fail-closed refusals (bad masks, displacements and registers,
--   truncated 6-byte shapes, unknown @EB@ ops, bad @SLLG@ amounts);
-- * @gPool@: Slice 7 PC-relative literal pool (@LRL@ RIL-b @C4 0D@,
--   @STRL@ RIL-b @C4 0F@ via @R_390_PC32DBL@, low word only with the
--   high word preserved), the 4-byte entry-alignment gate
--   ('checkLiteralAlign'), the pool object round trip, and
--   fail-closed refusals (odd entry alignment at emission and simulate
--   time, out-of-range @PC32DBL@ offsets, bad registers, truncated
--   RIL-b bytes).
-- * @gCasPlt@: Slice 6 @CDSG@ CAS-loop shape (@casLoop128@: even-pair
--   @CDSG@, retry-on-@CC1@ @BRC@, @BCR 14,0@ fence) with an
--   oracle-executed taken path, the @R_390_JMP_SLOT@ lazy-binding
--   relocation (number, eager absolute resolution against the PLT
--   slot, @.got.plt@ object round trip and link accounting), and
--   fail-closed refusals (misaligned slot targets, nonzero lazy
--   addends, misaligned slot offsets, odd CAS pairs);
-- * @gSlice8@: Slice 8 variadic-ABI register-save prologue
--   (@variadicPrologue@: @STMG %r2,%r6@ plus @STD %f0\/%f2\/%f4\/%f6@
--   spill slots, the 160-byte backchain minimum, the ascending-range
--   gate, and the variadic CFI program), the @EXRL@\/@AGSI@\/@CGIJ@
--   compact sequences (byte goldens, oracle-executed hint, memory-add
--   and compare-and-branch paths), and multi-DSO GOT + @.got.plt@ +
--   TLS linking with an oracle-executed DSO call shape, plus
--   fail-closed refusals (sub-minimum and misaligned variadic frames,
--   reversed @STMG@ ranges, unaligned @EXRL@ targets, out-of-range
--   @EXRL@\/@CGIJ@ offsets, @EXRL@ OR-register and branch targets,
--   corrupt @R_390_JMP_SLOT@ resolver addends and offsets).
-- * @gSlice9@: Slice 9 vector packed\/SIMD and scalar FMA subset
--   (@VLR@\/@VZERO@\/@VPDI@\/@VPERM@\/@VLL@\/@VSTL@\/@WFADB@\/@WFMSB@
--   byte goldens with explicit @RXB@ extension-bit computation,
--   @CDFBRA@\/@CGDBRA@ rounding conversions, @DW_CFA_val_offset@\/
--   @DW_CFA_expression@ rules and the shared-CIE linked @.eh_frame@
--   merge), oracle-executed lane arithmetic, permutes, length-directed
--   moves and scalar FMA paths with RXB decode parity, the Slice 9
--   vector object round trip, and fail-closed refusals (wrong RXB
--   bits, illegal @ES >= 4@, bad rounding modes and masks, bad VLL
--   lengths and line-straddling accesses, FDEs past the shared CIE,
--   overlapping linked ranges, truncated vector and CFI bytes).
-- * @gSlice10@: Slice 10 4KiB stack-clash probes (@LAY@\/@BRCT@\/@XC@
--   byte goldens, the inline and loop probe generators with their
--   fail-closed stride invariants, oracle-executed probe loops with an
--   exhausted counter and exact frame teardown), the
--   @DW_CFA_def_cfa_expression@ dynamic CFA subset (@DW_OP_breg15@\/
--   @DW_OP_constu@\/@DW_OP_plus@\/@DW_OP_deref@ block builders with a
--   DWARF parser round trip), and the @R_390_TLS_GDCALL@\/
--   @R_390_TLS_LDCALL@ Local-Exec relaxation (relocation numbers and
--   domains, the GD\/LD caller\/provider multi-object link, the
--   @LARL@+@BRASL@ to @LGFI@+nop rewrite with simulator execution
--   parity), plus fail-closed refusals (sub-threshold and misaligned
--   frames, clobbering windows, corrupt expression blocks, nonzero
--   call addends, duplicate globals, unreadable inputs).
--
-- * @gSlice11@: Slice 11 @>= 4GB@ long-branch islands (@LARL@\/@LG@\/@BR@
--   via 'branchIsland' with the 'needsBranchIsland' planner), the
--   large-TOC spill sequences (@LGRL20@ via @R_390_GOT20@, the absolute
--   @SGOT64Slot@ via @R_390_GOT64@), and the ELF64 @.init_array@\/
--   @.fini_array@ constructor sections with their @DT_INIT_ARRAY@\/
--   @DT_INIT_ARRAYSZ@ dynamic entries (ordered execution verified by
--   'runInitArray'), plus fail-closed refusals (unaligned @GOT20@
--   long-displacement, @.init_array@ entry-count mismatch, @PC32DBL@
--   overflow without an island, odd @LARL@\/@LGRL@ symbol alignment,
--   truncated dynamic tag tables).
--
-- CLI: no arguments runs the suite; @--dump-good PATH@ writes the
-- canonical good object, @--dump-tls-good PATH@ the canonical TLS
-- object, @--dump-plt-good PATH@ the canonical PLT\/GOT dispatch
-- object, @--dump-caller-good PATH@ the canonical caller object,
-- @--dump-callee-good PATH@ the canonical callee object,
-- @--dump-gotplt-good PATH@ the canonical @.got.plt@ lazy-binding
-- object, @--dump-tlsie64-good PATH@ the canonical @R_390_TLS_IE64@
-- Initial-Exec object, @--dump-tlsext-good PATH@ its provider, and
-- @--dump-pool-good PATH@ the canonical literal-pool object,
-- @--dump-slice8caller-good@\/@--dump-slice8plt-good@\/
-- @--dump-slice8tls-good PATH@ the multi-DSO caller, resolver-slot and
-- provider objects, @--dump-slice9vec-good PATH@ the canonical
-- Slice 9 vector object, @--dump-slice10caller-good PATH@ the
-- canonical Slice 10 GD\/LD caller object and
-- @--dump-slice10provider-good PATH@ its provider,
-- @--dump-slice11got-good PATH@ the canonical Slice 11 large-TOC GOT
-- object and @--dump-slice11provider-good PATH@ its provider, all
-- shared with
-- the python triads; @--link
-- A B@
-- links two
-- objects (@LINK-OK@ or @LINK-REJECT@, never a crash); any other
-- non-flag argument is a file to classify (@VERIFY-OK@ or
-- @VERIFY-REJECT@, never a crash).
module Main (main) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word64)
import qualified Data.ByteString as B
import Control.Exception (IOException, catch)
import GHC.Float (castDoubleToWord64, castFloatToWord32)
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

-- | Nested-Either assertion for checks that patch an emitted object
-- and then verify it.
failsWith2 :: Either String (Either String a) -> String -> Bool
failsWith2 (Left err) frag = frag `isInfixOf` err
failsWith2 (Right (Left msg)) frag = frag `isInfixOf` msg
failsWith2 (Right (Right _)) _ = False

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

-- | Assemble @is@ at 'codeBase' and run @label@ with a GPR file and
-- an FPR file (raw IEEE-754 double bits).
runEntryF :: [S390xInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)]
  -> Either String Cpu
runEntryF is label regs fregs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "s390x-check: no entry") Right (entryAddr prog label)
  runProcF prog entry regs fregs 0x8000 2000000

-- | Run @label@ and return FPR @f@ as raw IEEE-754 double bits.
runF :: [S390xInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)] -> Int
  -> Either String Word64
runF is label regs fregs f = fmap (`readFReg` f) (runEntryF is label regs fregs)

-- | Run @label@ with GPR and FPR files and return GPR @r@ (for the
-- conversion ops, whose destination is a general register).
runRF :: [S390xInstr] -> String -> [(Int, Word64)] -> [(Int, Word64)] -> Int
  -> Either String Word64
runRF is label regs fregs r = fmap (`readReg` r) (runEntryF is label regs fregs)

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

-- | Assemble @is@ at 'codeBase' and run @label@ with a GPR file and a
-- vector-register file (Slice 9: @VLL@\/@VSTL@ take their length from
-- a GPR).
runEntryVL :: [S390xInstr] -> String -> [(Int, Word64)]
  -> [(Int, (Word64, Word64))] -> Either String Cpu
runEntryVL is label regs vregs = do
  prog <- loadProc codeBase is
  entry <- maybe (Left "s390x-check: no entry") Right (entryAddr prog label)
  runProcFull prog entry regs [] [] vregs [] 0x8000 2000000

-- | Assemble @is@ at 'codeBase' and run @entry@ with GPRs,
-- access registers, and absolute data-memory seeds (@(address, byte)@
-- pairs). Used for the Slice 7 TLS templates, whose thread-pointer
-- arithmetic lands outside any code label.
runEntryARAbs :: [S390xInstr] -> String -> [(Int, Word64)]
  -> [(Int, Word64)] -> [(Word64, Word8)] -> Either String Cpu
runEntryARAbs is entry regs ars seed = do
  prog <- loadProc codeBase is
  entryA <- maybe (Left "s390x-check: no entry") Right (entryAddr prog entry)
  runProcFull prog entryA regs [] ars [] seed 0x8000 2000000

-- | Big-endian 8-byte data seed at an absolute address.
seed64 :: Word64 -> Word64 -> [(Word64, Word8)]
seed64 addr v = zip [addr ..]
  [fromIntegral (v `shiftR` n) | n <- [56, 48 .. 0]]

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
  , ("reloc-tls-ie64", relocNumber RK_TLS_IE64 == 48)
  , ("reloc-tls-distinct",
      relocNumber RK_TLS_IEENT /= relocNumber RK_TLS_LE64
      && relocNumber RK_TLS_IEENT /= relocNumber RK_GOTENT
      && relocNumber RK_TLS_LE64 /= relocNumber RK_ABS64)
  , ("reloc-ie64-distinct",
      relocNumber RK_TLS_IE64 /= relocNumber RK_ABS64
      && relocNumber RK_TLS_IE64 /= relocNumber RK_JMPSLOT
      && relocNumber RK_TLS_IE64 /= relocNumber RK_GOTENT
      && relocNumber RK_TLS_IE64 /= relocNumber RK_TLS_IEENT
      && relocNumber RK_TLS_IE64 /= relocNumber RK_TLS_LE64)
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
-- Slice 4 register BFP: ADBR/AEBR arithmetic, CDFBR/CFDBR, LDGR/LGDR.
-- ---------------------------------------------------------------------------

-- | BFP-short golden: high 32 bits of the FPR image holding a 'Float'
-- datum (the low word is preserved by short register writes).
hiF :: Float -> Word64
hiF x = fromIntegral (castFloatToWord32 x) `shiftL` 32

gFPReg :: [Check]
gFPReg =
  [ ("adbr-len", instrLen (SADBR f0 f2) == 4)
  , ("aebr-len", instrLen (SAEBR f0 f2) == 4)
  , ("cdfbr-len", instrLen (SCDFBR f0 r2) == 4)
  , ("cfdbR-len", instrLen (SCFDBR r2 f0 5) == 4)
  , ("ldgr-len", instrLen (SLDGR f0 r2) == 4)
  , ("lgdr-len", instrLen (SLGDR r2 f0) == 4)
  , ("adbr-golden",
      fmap progBytes (loadProc codeBase [SADBR f6 f2])
        == Right [0xB3, 0x1A, 0x00, 0x62])
  , ("sdbr-golden",
      fmap progBytes (loadProc codeBase [SSDBR f6 f2])
        == Right [0xB3, 0x1B, 0x00, 0x62])
  , ("mdbr-golden",
      fmap progBytes (loadProc codeBase [SMDBR f6 f2])
        == Right [0xB3, 0x1C, 0x00, 0x62])
  , ("ddbr-golden",
      fmap progBytes (loadProc codeBase [SDDBR f6 f2])
        == Right [0xB3, 0x1D, 0x00, 0x62])
  , ("aebr-golden",
      fmap progBytes (loadProc codeBase [SAEBR f6 f2])
        == Right [0xB3, 0x0A, 0x00, 0x62])
  , ("sebr-golden",
      fmap progBytes (loadProc codeBase [SSEBR f6 f2])
        == Right [0xB3, 0x0B, 0x00, 0x62])
  , ("mebr-golden",
      fmap progBytes (loadProc codeBase [SMEBR f6 f2])
        == Right [0xB3, 0x0C, 0x00, 0x62])
  , ("debr-golden",
      fmap progBytes (loadProc codeBase [SDEBR f6 f2])
        == Right [0xB3, 0x0D, 0x00, 0x62])
  , ("cdfbr-golden",
      fmap progBytes (loadProc codeBase [SCDFBR f6 r9])
        == Right [0xB3, 0x95, 0x00, 0x69])
  , ("cfdbR-golden",
      fmap progBytes (loadProc codeBase [SCFDBR r9 f6 5])
        == Right [0xB3, 0x99, 0x50, 0x69])
  , ("ldgr-golden",
      fmap progBytes (loadProc codeBase [SLDGR f6 r9])
        == Right [0xB3, 0xC1, 0x00, 0x69])
  , ("lgdr-golden",
      -- @LGDR@ packs @(dstGPR, srcFPR)@: @9<<4|6 = 0x96@.
      fmap progBytes (loadProc codeBase [SLGDR r9 f6])
        == Right [0xB3, 0xCD, 0x00, 0x96])
  , ("adbr-exec",
      runF [SLabel "go", SADBR f6 f2, SBR r14] "go" []
        [(6, castDoubleToWord64 1.5), (2, castDoubleToWord64 2.25)] 6
        == Right (castDoubleToWord64 3.75))
  , ("sdbr-exec",
      runF [SLabel "go", SSDBR f6 f2, SBR r14] "go" []
        [(6, castDoubleToWord64 5.5), (2, castDoubleToWord64 2.25)] 6
        == Right (castDoubleToWord64 3.25))
  , ("mdbr-exec",
      runF [SLabel "go", SMDBR f6 f2, SBR r14] "go" []
        [(6, castDoubleToWord64 1.5), (2, castDoubleToWord64 2.0)] 6
        == Right (castDoubleToWord64 3.0))
  , ("ddbr-exec",
      runF [SLabel "go", SDDBR f6 f2, SBR r14] "go" []
        [(6, castDoubleToWord64 7.0), (2, castDoubleToWord64 2.0)] 6
        == Right (castDoubleToWord64 3.5))
  , ("aebr-exec",
      -- The short datum lands in the high word; the low word survives
      -- (the failing-first regression: a naive whole-image overwrite
      -- would clobber @0xDEADBEEF@).
      runF [SLabel "go", SAEBR f6 f2, SBR r14] "go" []
        [(6, hiF 1.5 .|. 0xDEADBEEF), (2, hiF 2.25)] 6
        == Right (hiF 3.75 .|. 0xDEADBEEF))
  , ("debr-exec",
      runF [SLabel "go", SDEBR f6 f2, SBR r14] "go" []
        [(6, hiF 7.0), (2, hiF 2.0)] 6
        == Right (hiF 3.5))
  , ("cdfbr-exec-pos",
      runF [SLabel "go", SCDFBR f6 r2, SBR r14] "go" [(2, 42)] [] 6
        == Right (castDoubleToWord64 42.0))
  , ("cdfbr-exec-neg",
      runF [SLabel "go", SCDFBR f6 r2, SBR r14] "go"
        [(2, 0xFFFFFFFFFFFFFFFF)] [] 6
        == Right (castDoubleToWord64 (-1.0)))
  , ("cfdbR-exec-trunc",
      -- @M3=5@ truncates; the GPR high word survives like the FPR
      -- low word does on short writes.
      runRF [SLabel "go", SCFDBR r2 f6 5, SBR r14] "go"
        [(2, 0x1234567800000000)]
        [(6, castDoubleToWord64 42.75)] 2
        == Right (0x1234567800000000 .|. 42))
  , ("cfdbR-exec-ceil",
      runRF [SLabel "go", SCFDBR r2 f6 6, SBR r14] "go" [(2, 0)]
        [(6, castDoubleToWord64 42.25)] 2
        == Right 43)
  , ("ldgr-lgdr-roundtrip",
      runR2 [SLabel "go", SLDGR f6 r9, SLGDR r2 f6, SBR r14] "go"
        [(9, 0x1122334455667788)]
        == Right 0x1122334455667788)
  , ("neg-cfdbR-m3hi",
      -- The failing-first regression: @M3@ is 3 bits wide here, so
      -- @M3 > 7@ is a specification violation the encoder refuses
      -- (unlike @CGDBR@, which carries a 4-bit mask).
      encodeInstr (SCFDBR r9 f6 8) == Nothing)
  , ("neg-cfdbR-m3neg",
      encodeInstr (SCFDBR r9 f6 (-1)) == Nothing)
  , ("neg-cfdbR-m3sim",
      runBytes [0xB3, 0x99, 0x10, 0x69] `failsWith` "unsupported M3")
  , ("neg-cfdbR-nonfinite",
      runF [SLabel "go", SCFDBR r2 f6 5, SBR r14] "go" [(2, 0)]
        [(6, 0x7FF0000000000000)] 2
        `failsWith` "non-finite trap")
  , ("neg-cfdbR-range",
      runF [SLabel "go", SCFDBR r2 f6 5, SBR r14] "go" [(2, 0)]
        [(6, castDoubleToWord64 2147483648.0)] 2
        `failsWith` "out-of-range trap")
  , ("neg-bad-freg-enc",
      encodeInstr (SADBR (FReg 16) f0) == Nothing)
  , ("neg-bad-b3-decode",
      runBytes [0xB3, 0x1E, 0x00, 0x00] `failsWith` "unknown BFP (B3) op")
  , ("neg-cdfbr-badreg",
      encodeInstr (SCDFBR f0 (Reg 16)) == Nothing)
  , ("neg-ldgr-badreg",
      encodeInstr (SLDGR (FReg 16) r2) == Nothing)
  ]

-- ---------------------------------------------------------------------------
-- Slice 4 register-save frames: STMG/LMG and the prologue CFI pairing.
-- ---------------------------------------------------------------------------

-- | A canonical-prologue @STD@ stores @%fN@ at exactly its
-- 'slotSavedFPR' extension slot against the unadjusted @%r15@.
isFprSlot :: S390xInstr -> Bool
isFprSlot (SSTD f d b) = b == r15 && slotSavedFPR f == Just d
isFprSlot _ = False

gFrame :: [Check]
gFrame =
  [ ("stmg-len", instrLen (SSTMG r6 r15 48 r15) == 6)
  , ("lmg-len", instrLen (SLMG r6 r15 48 r15) == 6)
  , ("stmg-golden",
      fmap progBytes (loadProc codeBase [SSTMG r6 r15 48 r15])
        == Right [0xEB, 0x6F, 0xF0, 0x30, 0x00, 0x24])
  , ("lmg-golden",
      fmap progBytes (loadProc codeBase [SLMG r6 r15 48 r15])
        == Right [0xEB, 0x6F, 0xF0, 0x30, 0x00, 0x04])
  , ("stmg-lmg-exec",
      fmap (\c -> map (readReg c) [6 .. 15])
        (runEntry
          ([SLabel "go", SSTMG r6 r15 48 r15]
            ++ [SLGHI (Reg k) 0 | k <- [6 .. 13]]
            ++ [SLMG r6 r15 48 r15, SBR r14]) "go"
          [(k, 0x1000 + fromIntegral k) | k <- [6 .. 13]])
      == Right ([0x1006 .. 0x100D] ++ [0xFFFFFFFFFFFFFFFE, 0x8000]))
  , ("stmg-wrap-exec",
      -- The @r1..r3@ range wraps through @%r0@: @r14..r1@ stores
      -- @r14,@r15,@r0,@r1@ in that order.
      fmap (\c -> map (readReg c) [2, 4, 5, 6])
        (runEntry
          [ SLabel "go", SSTMG r14 r1 48 r15
          , SLG r2 48 r15, SLG r4 56 r15
          , SLG r5 64 r15, SLG r6 72 r15
          , SBCR 15 r3] "go"
          [(0, 0xA0), (1, 0xB1), (3, 0xFFFFFFFFFFFFFFFE)])
      == Right [0xFFFFFFFFFFFFFFFE, 0x8000, 0xA0, 0xB1])
  , ("slots-fpr-ok",
      slotSavedFPR (FReg 8) == Just 160
      && slotSavedFPR (FReg 15) == Just 216)
  , ("slots-fpr-reject",
      slotSavedFPR f0 == Nothing && slotSavedFPR (FReg 7) == Nothing)
  , ("prologue-shape",
      mkPrologue 224
        == SSTMG r6 r15 48 r15
          : [SSTD (FReg k) (160 + 8 * (k - 8)) r15 | k <- [8 .. 15]]
          ++ [SAGHI r15 (-224)])
  , ("epilogue-shape",
      mkEpilogue 224
        == SLMG r6 r15 48 r15
          : [SLD (FReg k) (160 + 8 * (k - 8)) r15 | k <- [8 .. 15]]
          ++ [SAGHI r15 224])
  , ("prologue-golden",
      prologueProgram 224
        [r6, r7, r8, r9, r10, r11, r12, r13, r14, r15]
        [FReg 8, FReg 9, FReg 10, FReg 11, FReg 12, FReg 13, FReg 14, FReg 15]
        == Right
          [ 0x0C, 0x0F, 0xE0, 0x01
          , 0x11, 0x06, 0x16, 0x11, 0x07, 0x15, 0x11, 0x08, 0x14
          , 0x11, 0x09, 0x13, 0x11, 0x0A, 0x12, 0x11, 0x0B, 0x11
          , 0x11, 0x0C, 0x10, 0x11, 0x0D, 0x0F, 0x11, 0x0E, 0x0E
          , 0x11, 0x0F, 0x0D
          , 0x11, 0x18, 0x08, 0x11, 0x19, 0x07, 0x11, 0x1A, 0x06
          , 0x11, 0x1B, 0x05, 0x11, 0x1C, 0x04, 0x11, 0x1D, 0x03
          , 0x11, 0x1E, 0x02, 0x11, 0x1F, 0x01])
  , ("prologue-roundtrip",
      case prologueProgram 224 [r14] [FReg 8] of
        Left _ -> False
        Right prog ->
          verifyEhFrame codeBase 64 (cieRecord ++ fdeRecord codeBase 8 prog)
            == Right [(codeBase, 8)])
  , ("prologue-pairs-slots",
      case mkPrologue 224 of
        (SSTMG a b d c : rest) ->
          a == r6 && b == r15 && d == 48 && c == r15
          && length rest == 9 && all isFprSlot (take 8 rest)
        _ -> False)
  , ("neg-prologue-caller-gpr",
      prologueProgram 224 [r2] [] `failsWith` "callee-saved")
  , ("neg-prologue-odd-fpr",
      -- The odd caller-saved @%f1@ is never spilled by the prologue,
      -- so its (register, slot) pair is rejected.
      prologueProgram 224 [] [FReg 1] `failsWith` "callee-saved")
  , ("neg-prologue-even-fpr",
      prologueProgram 224 [] [f0] `failsWith` "callee-saved")
  , ("neg-prologue-small-frame",
      prologueProgram 160
        [r6, r7, r8, r9, r10, r11, r12, r13, r14, r15]
        [FReg 8, FReg 9, FReg 10, FReg 11, FReg 12, FReg 13, FReg 14, FReg 15]
        `failsWith` "outside frame")
  , ("neg-prologue-unaligned",
      prologueProgram 100 [] [] `failsWith` "multiple of 8")
  , ("neg-prologue-dup",
      prologueProgram 224 [r6, r6] [] `failsWith` "duplicate")
  , ("neg-stmg-disp",
      encodeInstr (SSTMG r6 r15 4096 r15) == Nothing)
  , ("neg-lmg-badreg",
      encodeInstr (SLMG (Reg 16) r15 48 r15) == Nothing)
  , ("neg-fde-trunc-uleb",
      -- Eight program bytes, so @fdeRecord@ adds no padding, and the
      -- final @0x81@ opens a ULEB the section does not finish.
      verifyEhFrame codeBase 64
        (cieRecord
          ++ fdeRecord codeBase 8 [0x0C, 0x0F, 0xA0, 0x01, 0x11, 0x0E, 0x01, 0x81])
        `failsWith` "truncated ULEB128")
  , ("neg-fde-trunc-hdr",
      verifyEhFrame codeBase 64
        (cieRecord
          ++ [0x00, 0x00, 0x00, 0x0C, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0])
        `failsWith` "truncated FDE header")
  ]

-- ---------------------------------------------------------------------------
-- Slice 4 dynamic dispatch: BRASL via PLT32DBL, LARL via GOTENT.
-- ---------------------------------------------------------------------------

gDispatch :: [Check]
gDispatch =
  [ ("pltcall-len", instrLen (SPLTCall r14 "x") == 6)
  , ("gotaddr-len", instrLen (SGOTAddr r12 "x") == 6)
  , ("pltcall-bytes",
      -- @r14<<4|5 = 0xE5@: @BRASL %r14,plt@.
      fmap progBytes (loadProc codeBase [SPLTCall r14 "t", SLabel "t"])
        == Right [0xC0, 0xE5, 0x00, 0x00, 0x00, 0x03])
  , ("gotaddr-bytes",
      fmap progBytes (loadProc codeBase [SGOTAddr r12 "t", SLabel "t"])
        == Right [0xC0, 0xC0, 0x00, 0x00, 0x00, 0x03])
  , ("pltcall-exec",
      -- After the call returns, halt through a sentinel register:
      -- falling through would re-enter the callee forever.
      runR2
        [ SLabel "go", SPLTCall r14 "tgt", SBCR 15 r3
        , SLabel "tgt", SLGHI r2 7, SBR r14] "go"
        [(3, 0xFFFFFFFFFFFFFFFE)]
        == Right 7)
  , ("gotaddr-exec",
      runR2
        [SLabel "go", SGOTAddr r2 "t", SBR r14, SLabel "t"] "go" []
        == Right (codeBase + 8))
  , ("plt-good-verifies",
      fmap verifyRelocObject pltGoodObject
        == Right (Right (RelocSummary 14 64 3 2)))
  , ("plt-got-domains",
      -- Both dispatch kinds halve the same way; their domains differ
      -- (@L@ = PLT slot vs @G@ = GOT entry), pinned by the Note.
      resolveReloc RK_PLT32DBL 0x1000 0x1040
        == resolveReloc RK_GOTENT 0x1000 0x1040)
  , ("neg-plt-odd",
      resolveReloc RK_PLT32DBL 0x1000 0x1001 `failsWith` "odd")
  , ("neg-plt-badreg",
      encodeInstr (SPLTCall (Reg 16) "x") == Nothing)
  , ("neg-got-badreg",
      encodeInstr (SGOTAddr (Reg 16) "x") == Nothing)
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

-- | Canonical PLT\/GOT dispatch object: an @LARL@ GOT-entry-address
-- slot (patched by @R_390_GOTENT@), a @BRASL@ PLT-call slot (patched
-- by @R_390_PLT32DBL@), then @BR %r14@. Shared with
-- @--dump-plt-good@ and the python triad.
pltGoodSpec :: RelocSpec
pltGoodSpec = RelocSpec
  { specText =
      [0xC0, 0xC0, 0x00, 0x00, 0x00, 0x06
      , 0xC0, 0xE5, 0x00, 0x00, 0x00, 0x06
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "main" 1 2 1 0 14
      , SymSpec "ext_fn" 1 2 0 0 0
      , SymSpec "ext_var" 1 1 0 0 8
      ]
  , specRelas =
      [ RelaEntry 2 3 26 0
      , RelaEntry 8 2 20 0
      ]
  }

-- | The PLT\/GOT dispatch object, or the emission error.
pltGoodObject :: Either String B.ByteString
pltGoodObject = emitRelocObject pltGoodSpec

-- | File offset of the @.rela.text@ entries in the good object,
-- re-derived from the documented layout (@.text@ at 64, 8-aligned
-- @.rela.text@ after it).
goodRelaOff :: Int
goodRelaOff = alignUp8 (64 + length (specText goodSpec))

-- | Round @n@ up to a multiple of 8.
alignUp8 :: Int -> Int
alignUp8 n = ((n + 7) `div` 8) * 8

-- | Patch bytes of an emitted object (total: every mutation site is
-- checked against the object length first).
patchBytes :: B.ByteString -> [(Int, Word8)] -> Either String B.ByteString
patchBytes obj patches = do
  let bytes = B.unpack obj
  if any (\(i, _) -> i < 0 || i >= length bytes) patches
    then Left "s390x-check: patch site outside object"
    else Right (B.pack (apply patches bytes))
  where
    apply :: [(Int, Word8)] -> [Word8] -> [Word8]
    apply [] bs = bs
    apply ((i, v) : rest) bs = apply rest (take i bs ++ [v] ++ drop (i + 1) bs)

-- | Patch one byte of the good object.
patchGood :: [(Int, Word8)] -> Either String B.ByteString
patchGood patches = do
  good <- goodObject
  patchBytes good patches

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

-- ---------------------------------------------------------------------------
-- Slice 5 128-bit extended-integer multiply/divide.
-- ---------------------------------------------------------------------------

-- | @MLG@\/@DLG@ byte goldens, oracle-executed full-width products
-- and quotient\/remainder paths, and fail-closed refusals.
gExtInt :: [Check]
gExtInt =
  [ ("mlg-bytes",
      fmap progBytes (loadProc codeBase
        [SLabel "g", SMLG r4 100 r8, SBR r14])
        == Right [0xE3, 0x40, 0x80, 0x64, 0x00, 0x86, 0x07, 0xFE])
  , ("dlg-bytes",
      fmap progBytes (loadProc codeBase
        [SLabel "g", SDLG r6 48 r15, SBR r14])
        == Right [0xE3, 0x60, 0xF0, 0x30, 0x00, 0x87, 0x07, 0xFE])
  , ("mlg-carry-hi",
      -- @(2^64-1)^2 = 0xFFFFFFFFFFFFFFFE_0000000000000001@.
      fmap (`readReg` 4) mlgMaxCpu == Right 0xFFFFFFFFFFFFFFFE)
  , ("mlg-carry-lo",
      fmap (`readReg` 5) mlgMaxCpu == Right 1)
  , ("mlg-small",
      -- @6 * 7@ stays in the low half; the high half is zero.
      let prog = [SLabel "go", SLARL r8 "pool"]
            ++ matConst r5 6
            ++ [SMLG r4 0 r8, SBR r14, SLabel "pool"]
          cpu = runEntrySeeded prog "go" "pool" (beWord 7)
      in fmap (`readReg` 4) cpu == Right 0
        && fmap (`readReg` 5) cpu == Right 42)
  , ("dlg-exec-quot",
      -- @2^64 div 2^32 = 2^32@, remainder zero.
      fmap (`readReg` 7) dlgCpu == Right 0x100000000)
  , ("dlg-exec-rem",
      fmap (`readReg` 6) dlgCpu == Right 0)
  , ("dlg-rem-path",
      -- @10 div 3@: quotient 3 in the odd register, remainder 1 in
      -- the even register.
      let prog = [SLabel "go", SLARL r8 "pool"]
            ++ matConst r7 10
            ++ [SDLG r6 0 r8, SBR r14, SLabel "pool"]
          cpu = runEntrySeeded prog "go" "pool" (beWord 3)
      in fmap (`readReg` 7) cpu == Right 3
        && fmap (`readReg` 6) cpu == Right 1)
  , ("neg-mlg-odd-enc",
      encodeInstr (SMLG r3 0 r8) == Nothing)
  , ("neg-dlg-odd-enc",
      encodeInstr (SDLG r7 0 r8) == Nothing)
  , ("neg-mlg-odd-exec",
      runBytes [0xE3, 0x50, 0x00, 0x00, 0x00, 0x86]
        `failsWith` "odd register pair")
  , ("neg-dlg-odd-exec",
      runBytes [0xE3, 0x70, 0x00, 0x00, 0x00, 0x87]
        `failsWith` "odd register pair")
  , ("neg-mlg-disp-range",
      encodeInstr (SMLG r4 4096 r8) == Nothing)
  , ("neg-dlg-disp-negative",
      encodeInstr (SDLG r6 (-1) r8) == Nothing)
  , ("neg-dlg-divzero",
      let prog = [SLabel "go", SLARL r8 "pool"]
            ++ matConst r7 10
            ++ [SDLG r6 0 r8, SBR r14, SLabel "pool"]
      in runEntrySeeded prog "go" "pool" (replicate 8 0)
        `failsWith` "divide by zero")
  , ("neg-dlg-overflow",
      -- @(2^128-1) div 1@ does not fit 64 quotient bits.
      let prog = [SLabel "go", SLARL r8 "pool"]
            ++ matConst r6 0xFFFFFFFFFFFFFFFF
            ++ matConst r7 0xFFFFFFFFFFFFFFFF
            ++ [SDLG r6 0 r8, SBR r14, SLabel "pool"]
      in runEntrySeeded prog "go" "pool" (beWord 1)
        `failsWith` "quotient overflow")
  , ("neg-unknown-rxy",
      runBytes [0xE3, 0x40, 0x00, 0x00, 0x00, 0xFF]
        `failsWith` "unknown RXY-a op")
  ]
  where
    -- | Big-endian 8-byte seed word for the data-memory multiplicand
    -- or divisor.
    beWord :: Word64 -> [Word8]
    beWord v = [fromIntegral (v `shiftR` n) | n <- [56, 48, 40, 32, 24, 16, 8, 0]]
    -- | @(2^64-1) * (2^64-1)@ through the oracle.
    mlgMaxCpu :: Either String Cpu
    mlgMaxCpu =
      let prog = [SLabel "go", SLARL r8 "pool"]
            ++ matConst r5 0xFFFFFFFFFFFFFFFF
            ++ [SMLG r4 0 r8, SBR r14, SLabel "pool"]
      in runEntrySeeded prog "go" "pool" (replicate 8 0xFF)
    -- | @2^64 div 2^32@ through the oracle (dividend pair @(1, 0)@).
    dlgCpu :: Either String Cpu
    dlgCpu =
      let prog = [SLabel "go", SLARL r8 "pool"]
            ++ matConst r6 1
            ++ [SDLG r6 0 r8, SBR r14, SLabel "pool"]
      in runEntrySeeded prog "go" "pool" [0, 0, 0, 1, 0, 0, 0, 0]

-- ---------------------------------------------------------------------------
-- Slice 5 multi-object linking and sibling tail calls.
-- ---------------------------------------------------------------------------

-- | Canonical caller object: a @LARL@ GOT-entry-address slot (patched
-- by @R_390_GOTENT@ naming @callee_var@), a @BRASL@ PLT-call slot
-- (patched by @R_390_PLT32DBL@ naming @callee_fn@), then @BR %r14@.
-- Shared with @--dump-caller-good@ and the python triad.
callerGoodSpec :: RelocSpec
callerGoodSpec = RelocSpec
  { specText =
      [0xC0, 0xC0, 0x00, 0x00, 0x00, 0x00
      , 0xC0, 0xE5, 0x00, 0x00, 0x00, 0x00
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "caller_fn" 1 2 1 0 14
      , SymSpec "callee_fn" 1 2 0 0 0
      , SymSpec "callee_var" 1 1 0 0 8
      ]
  , specRelas =
      [ RelaEntry 2 3 26 0
      , RelaEntry 8 2 20 0
      ]
  }

-- | The caller object, or the emission error.
callerGoodObject :: Either String B.ByteString
callerGoodObject = emitRelocObject callerGoodSpec

-- | Canonical callee object: defines @callee_fn@ (@LGHI %r2,42@,
-- then @BR %r14@) and the absolute @callee_var@ the caller's GOT
-- slot names. Shared with @--dump-callee-good@ and the python triad.
calleeGoodSpec :: RelocSpec
calleeGoodSpec = RelocSpec
  { specText = [0xA7, 0x29, 0x00, 0x2A, 0x07, 0xFE]
  , specSyms =
      [ SymSpec "callee_fn" 1 2 1 0 6
      , SymSpec "callee_var" 1 1 0xFFF1 0x2000 8
      ]
  , specRelas = []
  }

-- | The callee object, or the emission error.
calleeGoodObject :: Either String B.ByteString
calleeGoodObject = emitRelocObject calleeGoodSpec

-- | @.rela.text@ file offset of the caller object, re-derived from
-- the documented layout (@.text@ at 64, 8-aligned after it).
callerRelaOff :: Int
callerRelaOff = alignUp8 (64 + length (specText callerGoodSpec))

-- | Constant-stack tail-call loop: @main@ seeds the counter, each
-- @t@ iteration allocates 160 bytes and the tail call drops exactly
-- those 160 bytes, so @%r15@ is identical on every iteration and
-- fully restored at @done@.
linkTailKernel :: [S390xInstr]
linkTailKernel =
  [ SLabel "main", SLGHI r2 5, SLGHI r3 0 ] ++ mkFrame 160 ++ [SBRCL 15 "t"]
  ++ [ SLabel "t", SCGHI r2 0, SBRC 8 "done"
     , SAGHI r2 (-1), SAGHI r3 1 ] ++ mkFrame 160 ++ tailCall 160 "t"
  ++ [SLabel "done", SLGR r2 r3] ++ dropFrame 160 ++ [SBR r14]

-- | Multi-object linking, sibling tail-call relaxation, and the
-- constant-stack tail-call loop.
gLink :: [Check]
gLink =
  [ ("link-caller-verifies",
      fmap verifyRelocObject callerGoodObject
        == Right (Right (RelocSummary 14 64 3 2)))
  , ("link-callee-verifies",
      fmap verifyRelocObject calleeGoodObject
        == Right (Right (RelocSummary 6 64 2 0)))
  , ("link-ok",
      case (callerGoodObject, calleeGoodObject) of
        (Right caller, Right callee) ->
          linkRelocObjects [caller, callee]
            == Right (LinkSummary 2 3 2 1 1)
        _ -> False)
  , ("link-extract-caller",
      fmap extractLinkUnit callerGoodObject
        == Right (Right (LinkUnit 14
          [ LinkSym "caller_fn" 1 1 0
          , LinkSym "callee_fn" 1 0 0
          , LinkSym "callee_var" 1 0 0
          ]
          [RelaEntry 2 3 26 0, RelaEntry 8 2 20 0])))
  , ("link-unresolved",
      case callerGoodObject of
        Right caller -> linkRelocObjects [caller]
          `failsWith` "unresolved UNDEF reference `callee_var`"
        _ -> False)
  , ("link-dup-global",
      case calleeGoodObject of
        Right callee -> linkRelocObjects [callee, callee]
          `failsWith` "duplicate global symbol `callee_fn`"
        _ -> False)
  , ("link-no-inputs",
      linkRelocObjects [] `failsWith` "no input objects")
  , ("link-odd-addend-emit",
      emitRelocObject
        (callerGoodSpec { specRelas = [RelaEntry 2 3 26 1] })
        `failsWith` "invalid relocation addend")
  , ("link-odd-addend-file",
      case callerGoodObject of
        Right caller -> fmap verifyRelocObject
          (patchBytes caller [(callerRelaOff + 23, 0x01)])
          `failsWith2` "invalid relocation addend"
        _ -> False)
  , ("sibling-ok",
      checkSiblingTailCall 160 (tailCall 160 "t") == Right ())
  , ("sibling-zero-frame",
      checkSiblingTailCall 0 (tailCall 160 "t")
        `failsWith` "positive 8-aligned")
  , ("sibling-misaligned-frame",
      checkSiblingTailCall 100 (tailCall 100 "t")
        `failsWith` "positive 8-aligned")
  , ("sibling-conditional",
      checkSiblingTailCall 160 [SAGHI r15 160, SBRCL 8 "t"]
        `failsWith` "relaxed sibling")
  , ("sibling-missing-branch",
      checkSiblingTailCall 160 [SAGHI r15 160]
        `failsWith` "relaxed sibling")
  , ("sibling-partial-drop",
      checkSiblingTailCall 160 (tailCall 80 "t")
        `failsWith` "relaxed sibling")
  , ("sibling-brasl-tail",
      checkSiblingTailCall 160 [SAGHI r15 160, SBRASL r14 "t"]
        `failsWith` "relaxed sibling")
  , ("sibling-tailcall-count",
      fmap (`readReg` 2) (runEntry linkTailKernel "main" [])
        == Right 5)
  , ("sibling-tailcall-sp",
      fmap (`readReg` 15) (runEntry linkTailKernel "main" [])
        == Right 0x8000)
  ]

-- ---------------------------------------------------------------------------
-- Slice 5 multi-function .eh_frame frame restore.
-- ---------------------------------------------------------------------------

-- | Caller plus callee programs: both carry the @%r14@ restore rule
-- the unwinder needs to step across the call.
multiProgCaller, multiProgCallee :: Either String [Word8]
multiProgCaller = prologueProgram 224 [r6, r14, r15] []
multiProgCallee = prologueProgram 160 [r6, r14] []

-- | Caller plus callee @.eh_frame@: FDEs at @0x10000@\/64 and
-- @0x10040@\/32, ascending and non-overlapping.
multiEhFrame :: Either String [Word8]
multiEhFrame = do
  p1 <- multiProgCaller
  p2 <- multiProgCallee
  Right (emitEhFrame [(0x10000, 64, p1), (0x10040, 32, p2)])

-- | Multi-function frame-restore checks over two FDEs.
gMultiFde :: [Check]
gMultiFde =
  [ ("multifde-two-functions",
      case multiEhFrame of
        Right bytes -> verifyMultiFdeRestore 0x10000 0x60 bytes
          == Right
            [ (0x10000, (224, [(6, 22), (14, 14), (15, 13)]))
            , (0x10040, (160, [(6, 14), (14, 6)]))
            ]
        _ -> False)
  , ("multifde-decode-caller",
      fmap decodeProgram multiProgCaller
        == Right (Right (224, [(6, 22), (14, 14), (15, 13)])))
  , ("multifde-decode-callee",
      fmap decodeProgram multiProgCallee
        == Right (Right (160, [(6, 14), (14, 6)])))
  , ("multifde-single-rejected",
      case multiProgCaller of
        Right p1 -> verifyMultiFdeRestore 0x10000 0x40
          (emitEhFrame [(0x10000, 64, p1)])
          `failsWith` "at least two functions"
        _ -> False)
  , ("multifde-no-r14-rejected",
      case prologueProgram 224 [r6] [] of
        Right pNoRet ->
          let bytes = emitEhFrame
                [(0x10000, 64, pNoRet), (0x10040, 32, pNoRet)]
          in verifyMultiFdeRestore 0x10000 0x60 bytes
            `failsWith` "no %r14 restore rule"
        _ -> False)
  , ("multifde-dup-column",
      checkFrameRestore [(224, [(14, 1), (14, 2)]), (160, [(6, 14), (14, 6)])]
        `failsWith` "duplicate CFI column")
  , ("multifde-bad-cie-pointer",
      case multiEhFrame of
        Right bytes ->
          -- The FDE length prefix ends at @length cieRecord@; its
          -- 4-byte CIE pointer follows immediately after.
          let ptr = length cieRecord + 4
              bad = take ptr bytes ++ [0, 0, 0, 1] ++ drop (ptr + 4) bytes
          in verifyMultiFdeRestore 0x10000 0x60 bad
            `failsWith` "references unknown CIE"
        _ -> False)
  , ("multifde-unsorted",
      case (multiProgCaller, multiProgCallee) of
        (Right p1, Right p2) -> verifyMultiFdeRestore 0x10000 0x60
          (emitEhFrame [(0x10040, 32, p2), (0x10000, 64, p1)])
          `failsWith` "unsorted or overlapping"
        _ -> False)
  , ("multifde-overlapping",
      case (multiProgCaller, multiProgCallee) of
        (Right p1, Right p2) -> verifyMultiFdeRestore 0x10000 0x80
          (emitEhFrame [(0x10000, 64, p1), (0x10020, 32, p2)])
          `failsWith` "unsorted or overlapping"
        _ -> False)
  , ("multifde-outside-text",
      case (multiProgCaller, multiProgCallee) of
        (Right p1, Right p2) -> verifyMultiFdeRestore 0x20000 0x60
          (emitEhFrame [(0x10000, 64, p1), (0x10040, 32, p2)])
          `failsWith` "FDE outside .text"
        _ -> False)
  , ("multifde-truncated",
      -- A 28-byte record (8-aligned with its prefix) with a 1-byte
      -- tail truncates mid-record.
      verifyMultiFdeRestore 0x10000 0x60 [0x00, 0x00, 0x00, 0x1C, 0x00]
        `failsWith` "truncated")
  , ("multifde-cie-only",
      verifyMultiFdeRestore 0x10000 0x60 cieRecord
        `failsWith` "no FDE records")
  ]

-- ---------------------------------------------------------------------------
-- Slice 6 z15 SIMD vector: VLM/VSTM spills, VAB/VAF/VAG lane adds,
-- VFMDB lane multiply.
-- ---------------------------------------------------------------------------

gVec6 :: [Check]
gVec6 =
  [ ("vlm-len", instrLen (SVLM v1 0 r15) == 6)
  , ("vstm-len", instrLen (SVSTM v1 0 r15) == 6)
  , ("vab-len", instrLen (SVAB v0 v1 v2) == 6)
  , ("vaf-len", instrLen (SVAF v0 v1 v2) == 6)
  , ("vag-len", instrLen (SVAG v0 v1 v2) == 6)
  , ("vfmdB-len", instrLen (SVFMDB v0 v1 v2) == 6)
  , ("vlm-golden",
      fmap progBytes (loadProc codeBase [SVLM v20 256 r15])
        == Right [0xE7, 0x40, 0xF1, 0x00, 0x08, 0x96])
  , ("vstm-golden",
      fmap progBytes (loadProc codeBase [SVSTM v4 48 r15])
        == Right [0xE7, 0x40, 0xF0, 0x30, 0x00, 0x9E])
  , ("vab-golden",
      fmap progBytes (loadProc codeBase [SVAB v1 v2 v3])
        == Right [0xE7, 0x12, 0x30, 0x00, 0x00, 0xF8])
  , ("vaf-golden",
      fmap progBytes (loadProc codeBase [SVAF v5 v6 v7])
        == Right [0xE7, 0x56, 0x70, 0x00, 0x00, 0xFA])
  , ("vag-golden",
      fmap progBytes (loadProc codeBase [SVAG v17 v18 v19])
        == Right [0xE7, 0x12, 0x30, 0x00, 0x0E, 0xFB])
  , ("vfmdB-golden",
      fmap progBytes (loadProc codeBase [SVFMDB v1 v2 v3])
        == Right [0xE7, 0x12, 0x30, 0x00, 0x30, 0xE7])
  , ("vlm-vstm-roundtrip",
      runV [SLabel "go", SVSTM v1 16 r0, SVLM v2 16 r0, SBR r14] "go"
        [(1, (0x1122334455667788, 0x99AABBCCDDEEFF00))] 2
        == Right (0x1122334455667788, 0x99AABBCCDDEEFF00))
  , ("vab-exec-wrap",
      -- Every byte lane wraps: @0xFF+0x01 = 0x00@ in all eight
      -- lanes of each half.
      runV [SLabel "go", SVAB v1 v2 v3, SBR r14] "go"
        [ (2, (0xFFFFFFFFFFFFFFFF, 0))
        , (3, (0x0101010101010101, 0))] 1
        == Right (0, 0))
  , ("vaf-exec",
      runV [SLabel "go", SVAF v1 v2 v3, SBR r14] "go"
        [ (2, (0x0000000100000001, 0xFFFFFFFF00000000))
        , (3, (0x0000000200000003, 0x0000000100000000))] 1
        == Right (0x0000000300000004, 0))
  , ("vag-exec",
      runV [SLabel "go", SVAG v1 v2 v3, SBR r14] "go"
        [(2, (5, 7)), (3, (3, 4))] 1
        == Right (8, 11))
  , ("vfmdB-exec",
      runV [SLabel "go", SVFMDB v1 v2 v3, SBR r14] "go"
        [ (2, (castDoubleToWord64 1.5, castDoubleToWord64 2.0))
        , (3, (castDoubleToWord64 2.0, castDoubleToWord64 3.0))] 1
        == Right (castDoubleToWord64 3.0, castDoubleToWord64 6.0))
  , ("neg-vlm-misaligned",
      encodeInstr (SVLM v0 8 r15) == Nothing)
  , ("neg-vlm-disp-range",
      encodeInstr (SVLM v0 4096 r15) == Nothing)
  , ("neg-vstm-misaligned",
      encodeInstr (SVSTM v1 1 r2) == Nothing)
  , ("neg-vlm-badreg",
      encodeInstr (SVLM (VReg 32) 0 r15) == Nothing)
  , ("neg-vstm-badbase",
      encodeInstr (SVSTM v1 0 (Reg 16)) == Nothing)
  , ("neg-vab-badreg",
      encodeInstr (SVAB v0 v1 (VReg 32)) == Nothing)
  , ("neg-vrxb-bit0",
      runBytes [0xE7, 0x12, 0x30, 0x00, 0x01, 0xF8]
        `failsWith` "bad RXB")
  , ("neg-vrrc-m5",
      runBytes [0xE7, 0x12, 0x31, 0x00, 0x00, 0xF8]
        `failsWith` "bad VRR-c M5")
  , ("neg-vrrc-m6int",
      runBytes [0xE7, 0x12, 0x30, 0x00, 0x10, 0xF8]
        `failsWith` "bad VRR-c M6")
  , ("neg-vrsb-field",
      runBytes [0xE7, 0x41, 0xF0, 0x30, 0x00, 0x96]
        `failsWith` "bad VRS-b field")
  , ("neg-vrsb-mask",
      runBytes [0xE7, 0x40, 0xF0, 0x30, 0x10, 0x96]
        `failsWith` "bad VRS-b mask")
  , ("neg-spill-misaligned",
      runBytes [0xE7, 0x40, 0xF0, 0x08, 0x00, 0x96]
        `failsWith` "misaligned vector spill")
  , ("neg-vfmdB-m6sim",
      runBytes [0xE7, 0x12, 0x30, 0x00, 0x00, 0xE7]
        `failsWith` "unmodelled VFMDB M6")
  , ("neg-vrrc-trunc",
      runBytes [0xE7, 0x12, 0x30]
        `failsWith` "fetch outside code")
  ]

-- ---------------------------------------------------------------------------
-- Slice 6 CDSG CAS loop and .got.plt lazy binding (R_390_JMP_SLOT).
-- ---------------------------------------------------------------------------

-- | Canonical @.got.plt@ lazy-binding object: one 8-byte zero slot
-- (patched by @R_390_JMP_SLOT@ naming @ext_fn@) followed by
-- @BR %r14@. Shared with @--dump-gotplt-good@ and the python triad.
gotpltGoodSpec :: RelocSpec
gotpltGoodSpec = RelocSpec
  { specText =
      [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "main" 1 2 1 0 10
      , SymSpec "ext_fn" 1 2 0 0 0
      ]
  , specRelas =
      [ RelaEntry 0 2 11 0
      ]
  }

-- | The @.got.plt@ good object, or the emission error.
gotpltGoodObject :: Either String B.ByteString
gotpltGoodObject = emitRelocObject gotpltGoodSpec

-- | @.rela.text@ file offset of the @.got.plt@ object, re-derived
-- from the documented layout (@.text@ at 64, 8-aligned after it).
gotpltRelaOff :: Int
gotpltRelaOff = alignUp8 (64 + length (specText gotpltGoodSpec))

-- | Minimal provider of @ext_fn@ for the link-accounting check:
-- @LGHI %r2,42@, then @BR %r14@.
extFnSpec :: RelocSpec
extFnSpec = RelocSpec
  { specText = [0xA7, 0x29, 0x00, 0x2A, 0x07, 0xFE]
  , specSyms =
      [ SymSpec "ext_fn" 1 2 1 0 6
      ]
  , specRelas = []
  }

-- | The @ext_fn@ provider object, or the emission error.
extFnObject :: Either String B.ByteString
extFnObject = emitRelocObject extFnSpec

-- | Write the @ext_fn@ provider object for the python triad.
dumpExtFnGood :: FilePath -> IO Bool
dumpExtFnGood path = case extFnObject of
  Left err -> do
    hPutStrLn stderr ("dump-extfn-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

gCasPlt :: [Check]
gCasPlt =
  [ ("casloop-shape",
      casLoop128 "retry" r2 r4 0 r6
        == [SLabel "retry", SCDSG r2 r4 0 r6, SBRC 4 "retry", SBCR 14 r0])
  , ("casloop-exec-taken",
      runR2
        ([ SLabel "go"
        , SLGFI r6 (fromIntegral s3Word)
        , SLGHI r7 1
        , SSTG r7 0 r6
        , SLGHI r7 2
        , SSTG r7 8 r6
        , SLGHI r2 1
        , SLGHI r3 2
        , SLGHI r4 3
        , SLGHI r5 4
        ] ++ casLoop128 "retry" r2 r4 0 r6
        ++ [SLG r2 0 r6, SBR r14]) "go" []
        == Right 3)
  , ("jmpslot-number", relocNumber RK_JMPSLOT == 11)
  , ("jmpslot-distinct",
      relocNumber RK_JMPSLOT /= relocNumber RK_ABS64
      && relocNumber RK_JMPSLOT /= relocNumber RK_PLT32DBL
      && relocNumber RK_JMPSLOT /= relocNumber RK_GOTENT)
  , ("jmpslot-bytes",
      resolveReloc RK_JMPSLOT 0x1000 0x2000
        == Right [0, 0, 0, 0, 0, 0, 0x20, 0])
  , ("jmpslot-eager-abs",
      -- Eager binding resolves the PLT slot address absolutely,
      -- exactly like @R_390_64@ for the same target.
      resolveReloc RK_JMPSLOT 0x1000 0x2030
        == resolveReloc RK_ABS64 0x1000 0x2030)
  , ("gotplt-verifies",
      fmap verifyRelocObject gotpltGoodObject
        == Right (Right (RelocSummary 10 64 2 1)))
  , ("gotplt-extract",
      fmap extractLinkUnit gotpltGoodObject
        == Right (Right (LinkUnit 10
          [ LinkSym "main" 1 1 0
          , LinkSym "ext_fn" 1 0 0
          ]
          [RelaEntry 0 2 11 0])))
  , ("gotplt-link-plt",
      case (gotpltGoodObject, extFnObject) of
        (Right gotplt, Right extfn) ->
          linkRelocObjects [gotplt, extfn]
            == Right (LinkSummary 2 2 1 1 0)
        _ -> False)
  , ("gotplt-link-unresolved",
      case gotpltGoodObject of
        Right gotplt -> linkRelocObjects [gotplt]
          `failsWith` "unresolved UNDEF reference `ext_fn`"
        _ -> False)
  , ("neg-jmpslot-misaligned",
      resolveReloc RK_JMPSLOT 0x1000 0x1001 `failsWith` "misaligned")
  , ("neg-jmpslot-addend-emit",
      emitRelocObject
        (gotpltGoodSpec { specRelas = [RelaEntry 0 2 11 1] })
        `failsWith` "invalid relocation addend")
  , ("neg-jmpslot-addend-file",
      case gotpltGoodObject of
        Right gotplt -> fmap verifyRelocObject
          (patchBytes gotplt [(gotpltRelaOff + 23, 0x01)])
          `failsWith2` "invalid relocation addend"
        _ -> False)
  , ("neg-jmpslot-offset-misaligned",
      emitRelocObject
        (gotpltGoodSpec { specRelas = [RelaEntry 2 2 11 0] })
        `failsWith` "misaligned relocation offset")
  , ("neg-casloop-odd-enc",
      encodeProc (casLoop128 "retry" r3 r4 0 r6) == Nothing)
  ]

-- ---------------------------------------------------------------------------
-- Slice 7 access-register thread pointer and TLS templates.
-- ---------------------------------------------------------------------------

-- | Local-Exec kernel: the @tlsLETemplate@ sequence plus a load, with
-- the pool label trailing the return. @lePoolA@ is the pool address
-- the @STLS_LE@ tail folds into @AGFI@ as the TP-relative addend.
leKernel :: [S390xInstr]
leKernel =
  [SLabel "go"] ++ tlsLETemplate r1 r2 "pool"
  ++ [SLG r2 0 r1, SBR r14, SLabel "pool"]

-- | Pool address of the Local-Exec kernel (re-derived, never copied).
lePoolA :: Either String Word64
lePoolA = do
  prog <- loadProc codeBase leKernel
  maybe (Left "s390x-check: no pool") Right (entryAddr prog "pool")

-- | Run the Local-Exec kernel with @TP = (a0 << 32) | a1@ and the
-- variable word seeded at @TP + pool@. Returns the whole CPU so the
-- address and the value are pinned by one run.
runLE :: Word64 -> Word64 -> Either String Cpu
runLE a0 a1 = case lePoolA of
  Left err -> Left err
  Right poolA ->
    let tp = (a0 `shiftL` 32) .|. a1
    in runEntryARAbs leKernel "go" [] [(0, a0), (1, a1)]
      (seed64 (tp + poolA) 0x1122334455667788)

-- | Local-Exec store kernel: the template plus an immediate store, so
-- the written word is pinned through the same TP arithmetic.
leStoreKernel :: [S390xInstr]
leStoreKernel =
  [SLabel "go"] ++ tlsLETemplate r1 r2 "pool"
  ++ [SLGHI r2 0x1234, SSTG r2 0 r1, SBR r14, SLabel "pool"]

-- | Initial-Exec kernel: the @tlsIE64Template@ sequence plus a load.
-- @iePoolA@ is the pool slot holding the GOT-entry address.
ieKernel :: [S390xInstr]
ieKernel =
  [SLabel "go"] ++ tlsIE64Template r1 r2 r3 "pool"
  ++ [SLG r2 0 r1, SBR r14, SLabel "pool"]

-- | Pool address of the Initial-Exec kernel.
iePoolA :: Either String Word64
iePoolA = do
  prog <- loadProc codeBase ieKernel
  maybe (Left "s390x-check: no pool") Right (entryAddr prog "pool")

-- | GOT-entry address and TP-relative offset pinned for the
-- Initial-Exec run.
ieGotA, ieOff :: Word64
ieGotA = 0x9100
ieOff = 0x40

-- | Run the Initial-Exec kernel with @TP = 0x9000@: the pool seeds the
-- GOT-entry address, the entry seeds the offset, and the variable
-- word sits at @TP + off@.
runIE :: Either String Cpu
runIE = case iePoolA of
  Left err -> Left err
  Right poolA ->
    runEntryARAbs ieKernel "go" [] [(0, 0), (1, 0x9000)]
      (seed64 poolA ieGotA
        ++ seed64 ieGotA ieOff
        ++ seed64 (0x9000 + ieOff) 0x8877665544332211)

-- | Canonical Initial-Exec object: the 8-byte @R_390_TLS_IE64@ slot
-- opens @.text@ at offset 0 (8-aligned), followed by the template code
-- with its pool label at 0 (the @LARL@ delta is pre-folded; only the
-- IE64 slot carries a @RELA@ entry). Shared with
-- @--dump-tlsie64-good@ and the python triad.
tlsie64Code :: [Word8]
tlsie64Code =
  case loadProc codeBase ([SLabel "pool"] ++ tlsIE64Template r1 r2 r3 "pool") of
    Right prog -> progBytes prog
    Left _ -> []

-- | Canonical Initial-Exec object spec.
tlsie64GoodSpec :: RelocSpec
tlsie64GoodSpec = RelocSpec
  { specText = replicate 8 0 ++ tlsie64Code
  , specSyms =
      [ SymSpec "main" 1 2 1 0 48
      , SymSpec "tlsext" 1 2 0 0 0
      ]
  , specRelas =
      [ RelaEntry 0 2 48 0
      ]
  }

-- | The Initial-Exec good object, or the emission error.
tlsie64GoodObject :: Either String B.ByteString
tlsie64GoodObject = emitRelocObject tlsie64GoodSpec

-- | @.rela.text@ file offset of the Initial-Exec object, re-derived
-- from the documented layout (@.text@ at 64, 8-aligned after it).
tlsie64RelaOff :: Int
tlsie64RelaOff = alignUp8 (64 + length (specText tlsie64GoodSpec))

-- | Minimal provider of @tlsext@ for the link-accounting check:
-- @LGHI %r2,42@, then @BR %r14@. Shared with @--dump-tlsext-good@
-- and the python triad.
tlsextSpec :: RelocSpec
tlsextSpec = RelocSpec
  { specText = [0xA7, 0x29, 0x00, 0x2A, 0x07, 0xFE]
  , specSyms =
      [ SymSpec "tlsext" 1 2 1 0 6
      ]
  , specRelas = []
  }

-- | The @tlsext@ provider object, or the emission error.
tlsextObject :: Either String B.ByteString
tlsextObject = emitRelocObject tlsextSpec

-- | Write the @tlsext@ provider object for the python triad.
dumpTlsextGood :: FilePath -> IO Bool
dumpTlsextGood path = case tlsextObject of
  Left err -> do
    hPutStrLn stderr ("dump-tlsext-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical Initial-Exec object for the python triad.
dumpTlsie64Good :: FilePath -> IO Bool
dumpTlsie64Good path = case tlsie64GoodObject of
  Left err -> do
    hPutStrLn stderr ("dump-tlsie64-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

gTlsAr :: [Check]
gTlsAr =
  [ ("sllg-len", instrLen (SSLLG r1 32) == 6)
  , ("sllg-golden",
      fmap progBytes (loadProc codeBase [SSLLG r1 32])
        == Right [0xEB, 0x10, 0x00, 0x20, 0x00, 0x0D])
  , ("sllg-exec",
      runR2 [SLabel "go", SLGHI r2 1, SSLLG r2 32, SBR r14] "go" []
        == Right 0x100000000)
  , ("tlsle-shape",
      tlsLETemplate r1 r2 "pool"
        == [SEAR r1 0, SEAR r2 1, SSLLG r1 32, SAGR r1 r2, STLS_LE r1 "pool"])
  , ("tlsle-read",
      fmap (`readReg` 2) (runLE 0 0x9000) == Right 0x1122334455667788)
  , ("tlsle-addr",
      case lePoolA of
        Right poolA -> fmap (`readReg` 1) (runLE 0 0x9000)
          == Right (0x9000 + poolA)
        Left _ -> False)
  , ("tlsle-wrap",
      -- @TP = 0x9000 - pool@ wraps the low word into the high word:
      -- the combine and the addend are exact across @2^64@.
      case lePoolA of
        Right poolA ->
          let tp = 0x9000 - poolA
          in fmap (`readReg` 2)
            (runLE (tp `shiftR` 32) (tp .&. 0xFFFFFFFF))
            == Right 0x1122334455667788
            && fmap (`readReg` 1)
              (runLE (tp `shiftR` 32) (tp .&. 0xFFFFFFFF))
            == Right 0x9000
        Left _ -> False)
  , ("tlsle-write",
      case loadProc codeBase leStoreKernel of
        Right prog -> case entryAddr prog "pool" of
          Just poolA ->
            let varA = 0x9000 + poolA
            in case runEntryARAbs leStoreKernel "go" []
              [(0, 0), (1, 0x9000)] [] of
              Right cpu -> readMem64 cpu varA == 0x1234
              Left _ -> False
          Nothing -> False
        Left _ -> False)
  , ("tlsie-shape",
      tlsIE64Template r1 r2 r3 "pool"
        == [ SEAR r1 0, SEAR r2 1, SSLLG r1 32, SAGR r1 r2
           , SLARL r3 "pool", SLG r3 0 r3, SLG r3 0 r3, SAGR r1 r3 ])
  , ("tlsie-read",
      fmap (`readReg` 2) runIE == Right 0x8877665544332211)
  , ("tlsie-addr",
      fmap (`readReg` 1) runIE == Right (0x9000 + ieOff))
  , ("tlsie64-number", relocNumber RK_TLS_IE64 == 48)
  , ("tlsie64-bytes",
      resolveReloc RK_TLS_IE64 0x1000 0x2000
        == Right [0, 0, 0, 0, 0, 0, 0x20, 0])
  , ("tlsie64-verifies",
      fmap verifyRelocObject tlsie64GoodObject
        == Right (Right (RelocSummary 48 64 2 1)))
  , ("tlsie64-extract",
      fmap extractLinkUnit tlsie64GoodObject
        == Right (Right (LinkUnit 48
          [ LinkSym "main" 1 1 0
          , LinkSym "tlsext" 1 0 0
          ]
          [RelaEntry 0 2 48 0])))
  , ("tlsie64-link",
      case (tlsie64GoodObject, tlsextObject) of
        (Right ie, Right ext) ->
          linkRelocObjects [ie, ext]
            == Right (LinkSummary 2 2 1 0 1)
        _ -> False)
  , ("neg-ie64-misaligned",
      resolveReloc RK_TLS_IE64 0x1000 0x1001 `failsWith` "misaligned")
  , ("neg-ie64-offset-emit",
      emitRelocObject
        (tlsie64GoodSpec { specRelas = [RelaEntry 2 2 48 0] })
        `failsWith` "misaligned relocation offset")
  , ("neg-ie64-badlink",
      case tlsie64GoodObject of
        Right ie -> fmap verifyRelocObject
          (patchBytes ie [(tlsie64RelaOff + 11, 0x63)])
          `failsWith2` "symbol index out of range"
        _ -> False)
  , ("neg-ie64-unresolved",
      case tlsie64GoodObject of
        Right ie -> linkRelocObjects [ie]
          `failsWith` "unresolved UNDEF reference `tlsext`"
        _ -> False)
  , ("neg-ear16",
      encodeInstr (SEAR r2 16) == Nothing)
  , ("neg-le-badreg",
      loadProc codeBase [SEAR (Reg 16) 0, SBR r14]
        `failsWith` "unencodable")
  ]

-- ---------------------------------------------------------------------------
-- Slice 7 conditional load/store.
-- ---------------------------------------------------------------------------

-- | Scratch doubleword for the conditional kernels (fresh RAM per run).
condWord :: Word64
condWord = 0x9200

gCond :: [Check]
gCond =
  [ ("locg-len", instrLen (SLOCG r2 0 r3 8) == 6)
  , ("stocg-len", instrLen (SSTOCG r2 0 r3 8) == 6)
  , ("locg-golden",
      -- Mask 8 (equal only) rides in the second-byte low nibble; the
      -- fifth byte is @DH@, zero in the 12-bit subset (see Note [s390x
      -- conditional load and store] in S390xBinaryEncode; the @eb 61
      -- 7a 4d fe e2 locgo@ GAS golden pins the same layout with a
      -- 20-bit displacement).
      fmap progBytes (loadProc codeBase [SLOCG r2 16 r3 8])
        == Right [0xEB, 0x28, 0x30, 0x10, 0x00, 0xE2])
  , ("stocg-golden",
      fmap progBytes (loadProc codeBase [SSTOCG r4 32 r5 4])
        == Right [0xEB, 0x44, 0x50, 0x20, 0x00, 0xE3])
  , ("locg-taken",
      -- @CC0@ (equal) is in mask 8: the load fires.
      fmap (`readReg` 4)
        (runEntryARAbs
          [SLabel "go", SCGHI r2 7, SLOCG r4 0 r6 8, SBR r14] "go"
          [(2, 7), (4, 0xDEAD), (6, condWord)]
          []
          (seed64 condWord 0x5EED))
        == Right 0x5EED)
  , ("locg-skipped",
      -- @CC1@ (low) is outside mask 8: the register survives and CC
      -- survives with it.
      case runEntryARAbs
        [SLabel "go", SCGHI r2 8, SLOCG r4 0 r6 8, SBR r14] "go"
        [(2, 7), (4, 0xDEAD), (6, condWord)]
        []
        (seed64 condWord 0x5EED) of
        Right cpu -> readReg cpu 4 == 0xDEAD && cpuCc cpu == 1
        Left _ -> False)
  , ("locg-cc-preserved",
      case runEntryARAbs
        [SLabel "go", SCGHI r2 7, SLOCG r4 0 r6 8, SBR r14] "go"
        [(2, 7), (4, 0xDEAD), (6, condWord)]
        []
        (seed64 condWord 0x5EED) of
        Right cpu -> cpuCc cpu == 0
        Left _ -> False)
  , ("stocg-taken",
      case runEntryARAbs
        [SLabel "go", SCGHI r2 7, SSTOCG r4 0 r6 8, SBR r14] "go"
        [(2, 7), (4, 0xABCD), (6, condWord)]
        []
        (seed64 condWord 0) of
        Right cpu -> readMem64 cpu condWord == 0xABCD && cpuCc cpu == 0
        Left _ -> False)
  , ("stocg-skipped",
      case runEntryARAbs
        [SLabel "go", SCGHI r2 8, SSTOCG r4 0 r6 8, SBR r14] "go"
        [(2, 7), (4, 0xABCD), (6, condWord)]
        []
        (seed64 condWord 0) of
        Right cpu -> readMem64 cpu condWord == 0 && cpuCc cpu == 1
        Left _ -> False)
  , ("locg-max-lo",
      -- Branch-free maximum: @CGR@ sets CC, @LOCG@ with mask 12
      -- (@CC0@|@CC1@) loads the other operand exactly when
      -- @r1 <= r2@. No @BRC@ in the kernel.
      fmap (`readReg` 1)
        (runEntryARAbs
          [SLabel "go", SCGR r1 r2, SLOCG r1 0 r6 12, SBR r14] "go"
          [(1, 5), (2, 7), (6, condWord)]
          []
          (seed64 condWord 7))
        == Right 7)
  , ("locg-max-hi",
      fmap (`readReg` 1)
        (runEntryARAbs
          [SLabel "go", SCGR r1 r2, SLOCG r1 0 r6 12, SBR r14] "go"
          [(1, 9), (2, 7), (6, condWord)]
          []
          (seed64 condWord 7))
        == Right 9)
  , ("neg-locg-mask",
      encodeInstr (SLOCG r2 0 r3 16) == Nothing)
  , ("neg-stocg-mask",
      encodeInstr (SSTOCG r2 0 r3 (-1)) == Nothing)
  , ("neg-locg-disp",
      encodeInstr (SLOCG r2 4096 r3 8) == Nothing)
  , ("neg-locg-badreg",
      encodeInstr (SLOCG (Reg 16) 0 r3 8) == Nothing)
  , ("neg-stocg-badreg",
      encodeInstr (SSTOCG (Reg 16) 0 r3 8) == Nothing)
  , ("neg-cond-trunc",
      runBytes [0xEB, 0x28, 0x30, 0x10]
        `failsWith` "fetch outside code")
  , ("neg-cond-eb",
      runBytes [0xEB, 0x28, 0x30, 0x10, 0x00, 0xFF]
        `failsWith` "unknown EB op")
  , ("neg-sllg-amt-hi",
      encodeInstr (SSLLG r1 64) == Nothing)
  , ("neg-sllg-amt-neg",
      encodeInstr (SSLLG r1 (-1)) == Nothing)
  ]

-- ---------------------------------------------------------------------------
-- Slice 7 PC-relative literal pool.
-- ---------------------------------------------------------------------------

-- | Literal-pool kernel: two 32-bit entries addressed forward, with a
-- 6-byte filler keeping the trailing pool 4-aligned (See Note [s390x
-- literal pool] in S390xBinaryEncode).
poolKernel :: [S390xInstr]
poolKernel =
  [ SLabel "go", SLRL r2 "pa", SLRL r3 "pb", SSLLG r0 0, SBR r14
  , SLabel "pa", SLGHI r0 0, SLabel "pb"]

gPool :: [Check]
gPool =
  [ ("lrl-len", instrLen (SLRL r2 "p") == 6)
  , ("strl-len", instrLen (SSTRL r2 "p") == 6)
  , ("lrl-golden",
      fmap progBytes (loadProc codeBase [SLRL r2 "p", SLabel "p"])
        == Right [0xC4, 0x2D, 0x00, 0x00, 0x00, 0x03])
  , ("strl-golden",
      fmap progBytes (loadProc codeBase [SSTRL r3 "p", SLabel "p"])
        == Right [0xC4, 0x3F, 0x00, 0x00, 0x00, 0x03])
  , ("lrl-exec",
      -- The high word survives the 32-bit load (the failing-first
      -- regression: a naive whole-image overwrite would clobber it).
      fmap (`readReg` 2)
        (runEntrySeeded
          ([SLabel "go"] ++ matConst r2 0xDEADBEEF00000000
            ++ [SLRL r2 "pool", SBR r14, SLabel "pool"])
          "go" "pool"
          [0x11, 0x22, 0x33, 0x44])
        == Right 0xDEADBEEF11223344)
  , ("strl-exec",
      -- Only bits 32-63 hit memory: the high 32 bits of the source
      -- never leak into the pool entry. Big-endian layout puts the
      -- stored word at the high end of a 64-bit read of the entry.
      case loadProc codeBase
        [SLabel "go", SSTRL r2 "pool", SBR r14, SLabel "pool"] of
        Right prog -> case entryAddr prog "pool" of
          Just poolA ->
            case runEntryF
              [SLabel "go", SSTRL r2 "pool", SBR r14, SLabel "pool"]
              "go" [(2, 0x11223344AABBCCDD)] [] of
              Right cpu -> readMem64 cpu poolA == 0xAABBCCDD00000000
              Left _ -> False
          Nothing -> False
        Left _ -> False)
  , ("pool-two",
      case runEntrySeeded poolKernel "go" "pa"
        [0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88] of
        Right cpu -> readReg cpu 2 == 0x11223344
          && readReg cpu 3 == 0x55667788
        Left _ -> False)
  , ("pool-align-ok",
      checkLiteralAlign "LRL" 0x1000 == Right ()
      && checkLiteralAlign "STRL" 0x100C == Right ())
  , ("pool-verifies",
      fmap verifyRelocObject poolGoodObject
        == Right (Right (RelocSummary 20 64 2 2)))
  , ("neg-pool-lrl-align",
      checkLiteralAlign "LRL" 0x1002 `failsWith` "literal pool")
  , ("neg-pool-strl-align",
      checkLiteralAlign "STRL" 0x1003 `failsWith` "literal pool")
  , ("neg-lrl-misaligned",
      -- @PC + 2@ lands on an odd halfword: the execute-time half of
      -- the alignment gate.
      runBytes [0xC4, 0x2D, 0x00, 0x00, 0x00, 0x01]
        `failsWith` "literal pool")
  , ("neg-strl-misaligned",
      runBytes [0xC4, 0x2F, 0x00, 0x00, 0x00, 0x01]
        `failsWith` "literal pool")
  , ("neg-lrl-trunc",
      runBytes [0xC4, 0x2D, 0x00]
        `failsWith` "fetch outside code")
  , ("neg-lrl-range",
      resolveReloc RK_PC32DBL 0 0x100000000 `failsWith` "out of range")
  , ("neg-lrl-badreg",
      encodeInstr (SLRL (Reg 16) "p") == Nothing)
  ]

-- | Canonical literal-pool object: two RIL pool slots (patched by
-- @R_390_PC32DBL@) followed by two 4-byte zero entries at offsets 12
-- and 16 (both 4-aligned). Shared with @--dump-pool-good@ and the
-- python triad.
poolCode :: [Word8]
poolCode =
  case loadProc codeBase [SLRL r2 "p1", SSTRL r3 "p2", SLabel "p1", SLabel "p2"] of
    Right prog -> progBytes prog
    Left _ -> []

-- | Canonical literal-pool object spec.
poolGoodSpec :: RelocSpec
poolGoodSpec = RelocSpec
  { specText = poolCode ++ replicate 8 0
  , specSyms =
      [ SymSpec "main" 1 2 1 0 20
      , SymSpec "poolvar" 1 1 0xFFF1 0 8
      ]
  , specRelas =
      [ RelaEntry 2 2 19 0
      , RelaEntry 8 2 19 0
      ]
  }

-- | The literal-pool good object, or the emission error.
poolGoodObject :: Either String B.ByteString
poolGoodObject = emitRelocObject poolGoodSpec

-- | Write the canonical literal-pool object for the python triad.
dumpPoolGood :: FilePath -> IO Bool
dumpPoolGood path = case poolGoodObject of
  Left err -> do
    hPutStrLn stderr ("dump-pool-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- ---------------------------------------------------------------------------
-- Slice 8 variadic prologue, EXRL/AGSI/CGIJ, and multi-DSO dynamic linking.
-- ---------------------------------------------------------------------------

-- | Variadic spill\/restore kernel: spill the incoming register file,
-- then reload it into a disjoint register file through the
-- still-allocated frame, proving the spill slots alias nothing.
variadicKernel :: [S390xInstr]
variadicKernel = case variadicPrologue 224 of
  -- The prologue spills against the caller's stack pointer, so the
  -- test saves it in @%r12@ first and reloads through it (the
  -- epilogue shape), proving the spill slots alias nothing.
  Just pro -> [SLabel "go", SLGR r12 regSP] ++ pro
    ++ [ SLMG r7 r11 8 r12
       , SLD (FReg 8) 128 r12, SLD (FReg 10) 136 r12
       , SLD (FReg 12) 144 r12, SLD (FReg 14) 152 r12
       , SAGHI regSP 224, SBR r14 ]
  Nothing -> [SLabel "go", SBR r14]

-- | Execute-relative hint kernel: @EXRL %r0@ runs the @SLGHI %r2,7@
-- probe at @tgt@ inline and continues past the @EXRL@.
exrlKernel :: [S390xInstr]
exrlKernel =
  [ SLabel "go", SEXRL r0 "tgt", SBR r14, SLabel "tgt", SLGHI r2 7 ]

-- | DSO call-shape kernel: a link-setting call into a counter bump
-- (@AGSI@), a compact compare-and-branch on the argument count
-- (@CGIJ@), and the counter load. Mirrors the linked DSO image the
-- @slice8CallerSpec@\/@slice8PltSpec@\/@slice8TlsSpec@ trio resolves.
dsoExecKernel :: [S390xInstr]
dsoExecKernel =
  -- The outer call clobbers @%r14@, so it is parked in @%r13@ across
  -- the @SBRASL@; the inner return lands back at the restore.
  [ SLabel "go", SLGR r13 r14, SBRASL r14 "fn", SLGR r14 r13, SBR r14
  , SLabel "fn", SLGFI r6 (fromIntegral condWord), SAGSI 0 r6 7
  , SCGIJ r2 42 8 "done", SLGHI r2 0, SBR r14
  , SLabel "done", SLG r2 0 r6, SBR r14 ]

-- | Multi-DSO caller: a @BRASL@ via @R_390_PLT32DBL@, an @LARL@ via
-- @R_390_GOTENT@, and an @AGFI@ via @R_390_TLS_LE64@, then @BR %r14@.
-- Shared with @--dump-slice8caller-good@ and the python triad.
slice8CallerSpec :: RelocSpec
slice8CallerSpec = RelocSpec
  { specText =
      [0xC0, 0xE5, 0x00, 0x00, 0x00, 0x00
      , 0xC0, 0xC0, 0x00, 0x00, 0x00, 0x00
      , 0xC2, 0x28, 0x00, 0x00, 0x00, 0x00
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "dso_main" 1 2 1 0 20
      , SymSpec "dso_fn" 1 2 0 0 0
      , SymSpec "dso_var" 1 1 0 0 8
      , SymSpec "dso_tls" 1 1 0 0 8
      ]
  , specRelas =
      [ RelaEntry 2 2 20 0
      , RelaEntry 8 3 26 0
      , RelaEntry 14 4 51 0
      ]
  }

-- | The multi-DSO caller object, or the emission error.
slice8CallerObject :: Either String B.ByteString
slice8CallerObject = emitRelocObject slice8CallerSpec

-- | Multi-DSO resolver slot: an 8-byte @R_390_JMP_SLOT@ @.got.plt@
-- entry plus @BR %r14@. Shared with @--dump-slice8plt-good@ and the
-- python triad.
slice8PltSpec :: RelocSpec
slice8PltSpec = RelocSpec
  { specText =
      [0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "dso_stub" 1 2 1 0 10
      , SymSpec "dso_fn" 1 2 0 0 0
      ]
  , specRelas =
      [ RelaEntry 0 2 11 0
      ]
  }

-- | The multi-DSO resolver-slot object, or the emission error.
slice8PltObject :: Either String B.ByteString
slice8PltObject = emitRelocObject slice8PltSpec

-- | Multi-DSO provider: defines @dso_fn@ (@LGHI %r2,42@, then
-- @BR %r14@) and the absolute @dso_var@\/@dso_tls@ the caller names.
-- Shared with @--dump-slice8tls-good@ and the python triad.
slice8TlsSpec :: RelocSpec
slice8TlsSpec = RelocSpec
  { specText = [0xA7, 0x29, 0x00, 0x2A, 0x07, 0xFE]
  , specSyms =
      [ SymSpec "dso_fn" 1 2 1 0 6
      , SymSpec "dso_var" 1 1 0xFFF1 0x2000 8
      , SymSpec "dso_tls" 1 1 0xFFF1 0x3000 8
      ]
  , specRelas = []
  }

-- | The multi-DSO provider object, or the emission error.
slice8TlsObject :: Either String B.ByteString
slice8TlsObject = emitRelocObject slice8TlsSpec

-- | @.rela.text@ file offset of the resolver-slot object, re-derived
-- from the documented layout (@.text@ at 64, 8-aligned after it).
slice8PltRelaOff :: Int
slice8PltRelaOff = alignUp8 (64 + length (specText slice8PltSpec))

-- | Write the multi-DSO caller object for the python triad.
dumpSlice8CallerGood :: FilePath -> IO Bool
dumpSlice8CallerGood path = case slice8CallerObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice8caller-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the multi-DSO resolver-slot object for the python triad.
dumpSlice8PltGood :: FilePath -> IO Bool
dumpSlice8PltGood path = case slice8PltObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice8plt-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the multi-DSO provider object for the python triad.
dumpSlice8TlsGood :: FilePath -> IO Bool
dumpSlice8TlsGood path = case slice8TlsObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice8tls-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

gSlice8 :: [Check]
gSlice8 =
  [ ("variadic-frame-min",
      variadicFrameMin == 160 && saveAreaBytes == 160)
  , ("variadic-frame-ok",
      checkVariadicFrame 160 == Right ()
      && checkVariadicFrame 224 == Right ())
  , ("variadic-prologue-shape",
      variadicPrologue 224
        == Just [ SSTMG r2 r6 8 r15
                , SSTD f0 128 r15, SSTD f2 136 r15
                , SSTD f4 144 r15, SSTD f6 152 r15
                , SAGHI regSP (negate 224) ])
  , ("variadic-slot-pairing",
      case variadicPrologue 224 of
        Just (_ : SSTD _ a _ : SSTD _ b _ : SSTD _ c _ : SSTD _ d _ : _) ->
          all (\(slot, k) -> slotArgFPR k == Just slot)
            (zip [a, b, c, d] [0 .. 3])
        _ -> False)
  , ("variadic-stmg-bytes",
      fmap progBytes (loadProc codeBase [SSTMG r2 r6 8 r15])
        == Right [0xEB, 0x26, 0xF0, 0x08, 0x00, 0x24])
  , ("variadic-exec-gpr",
      case runEntry variadicKernel "go"
        [(2, 11), (3, 22), (4, 33), (5, 44), (6, 55)] of
        Right cpu -> all (\(r, v) -> readReg cpu r == v)
          (zip [7 .. 11] [11, 22, 33, 44, 55])
        Left _ -> False)
  , ("variadic-exec-fpr",
      case runEntryF variadicKernel "go" []
        (map (\(f, d) -> (f, castDoubleToWord64 d))
          [(0, 1.5), (2, 2.5), (4, 3.5), (6, 4.5)]) of
        Right cpu -> all (\(f, d) -> readFReg cpu f == castDoubleToWord64 d)
          [(8, 1.5), (10, 2.5), (12, 3.5), (14, 4.5)]
        Left _ -> False)
  , ("variadic-cfi-ok",
      case variadicPrologueProgram 224 of
        Right _ -> True
        Left _ -> False)
  , ("variadic-cfi-cfa",
      fmap (take 4) (variadicPrologueProgram 224)
        == Right [0x0C, 0x0F, 0xE0, 0x01])
  , ("variadic-cfi-rules",
      fmap decodeProgram (variadicPrologueProgram 224)
        == Right (Right (224,
          [(2, 27), (3, 26), (4, 25), (5, 24), (6, 23)
          , (16, 12), (18, 11), (20, 10), (22, 9)])))
  , ("variadic-order-ok", checkStmgRange r2 r6 == Right ())
  , ("neg-variadic-small",
      checkVariadicFrame 152 `failsWith` "backchain")
  , ("neg-variadic-zero",
      checkVariadicFrame 0 `failsWith` "backchain")
  , ("neg-variadic-misaligned",
      checkVariadicFrame 164 `failsWith` "multiple of 8")
  , ("neg-variadic-prologue", variadicPrologue 152 == Nothing)
  , ("neg-stmg-order",
      checkStmgRange r6 r2 `failsWith` "range order")
  , ("exrl-len", instrLen (SEXRL r0 "t") == 6)
  , ("exrl-golden",
      fmap progBytes (loadProc codeBase [SEXRL r0 "t", SLabel "t"])
        == Right [0xC6, 0x0D, 0x00, 0x00, 0x00, 0x03])
  , ("exrl-back",
      fmap progBytes (loadProc codeBase
        [SLabel "t", SLGHI r2 1, SEXRL r0 "t"])
        == Right [0xA7, 0x29, 0x00, 0x01, 0xC6, 0x0D, 0xFF, 0xFF, 0xFF, 0xFE])
  , ("exrl-site-ok", checkExrlTarget 0x1000 0x2000 == Right ())
  , ("exrl-exec", runR2 exrlKernel "go" [] == Right 7)
  , ("neg-exrl-odd-target",
      checkExrlTarget 0x1000 0x1001 `failsWith` "unaligned EXRL")
  , ("neg-exrl-range",
      checkExrlTarget 0 0x100000000 `failsWith` "out of range")
  , ("neg-exrl-or-reg",
      runBytes [0xC6, 0x1D, 0x00, 0x00, 0x00, 0x03, 0x07, 0xFE]
        `failsWith` "OR register")
  , ("neg-exrl-branch-target",
      runBytes [0xC6, 0x0D, 0x00, 0x00, 0x00, 0x03, 0x07, 0xFE]
        `failsWith` "EXRL branch target")
  , ("neg-exrl-trunc",
      runBytes [0xC6, 0x0D, 0x00] `failsWith` "fetch outside code")
  , ("neg-exrl-badop",
      runBytes [0xC6, 0x0E, 0x00, 0x00, 0x00, 0x03, 0x07, 0xFE]
        `failsWith` "unknown RIL-b")
  , ("neg-exrl-badreg", encodeInstr (SEXRL (Reg 16) "x") == Nothing)
  , ("agsi-len", instrLen (SAGSI 0 r6 1) == 6)
  , ("agsi-golden",
      fmap progBytes (loadProc codeBase [SAGSI 16 r3 5])
        == Right [0xEB, 0x05, 0x30, 0x10, 0x00, 0x7A])
  , ("agsi-exec",
      case runEntryARAbs
        [SLabel "go", SLGFI r6 (fromIntegral condWord), SAGSI 0 r6 5, SBR r14]
        "go" [] [] (seed64 condWord 100) of
        Right cpu -> readMem64 cpu condWord == 105 && cpuCc cpu == 2
        Left _ -> False)
  , ("agsi-exec-neg",
      case runEntryARAbs
        [SLabel "go", SLGFI r6 (fromIntegral condWord), SAGSI 0 r6 (-3), SBR r14]
        "go" [] [] (seed64 condWord 100) of
        Right cpu -> readMem64 cpu condWord == 97 && cpuCc cpu == 2
        Left _ -> False)
  , ("neg-agsi-disp",
      encodeInstr (SAGSI 4096 r3 1) == Nothing
      && encodeInstr (SAGSI (-1) r3 1) == Nothing)
  , ("neg-agsi-imm",
      encodeInstr (SAGSI 0 r3 128) == Nothing
      && encodeInstr (SAGSI 0 r3 (-129)) == Nothing)
  , ("neg-agsi-badreg", encodeInstr (SAGSI 0 (Reg 16) 1) == Nothing)
  , ("neg-agsi-eb",
      runBytes [0xEB, 0x05, 0x30, 0x10, 0x00, 0xFF]
        `failsWith` "unknown EB op")
  , ("cgij-len", instrLen (SCGIJ r2 5 8 "t") == 6)
  , ("cgij-golden",
      fmap progBytes (loadProc codeBase
        [SCGIJ r2 5 8 "t", SLGHI r2 99, SLabel "t", SBR r14])
        == Right [0xEC, 0x28, 0x00, 0x05, 0x05, 0x7C
                 , 0xA7, 0x29, 0x00, 0x63, 0x07, 0xFE])
  , ("cgij-taken",
      runR2 [ SLabel "go", SCGIJ r2 5 8 "t", SLGHI r2 99
            , SLabel "t", SBR r14 ] "go" [(2, 5)]
        == Right 5)
  , ("cgij-skipped",
      runR2 [ SLabel "go", SCGIJ r2 5 8 "t", SLGHI r2 99
            , SLabel "t", SBR r14 ] "go" [(2, 6)]
        == Right 99)
  , ("cgij-cc",
      case runEntry
        [ SLabel "go", SCGIJ r2 5 8 "t", SLGHI r2 99
        , SLabel "t", SBR r14 ] "go" [(2, 5)] of
        Right cpu -> cpuCc cpu == 0 && readReg cpu 2 == 5
        Left _ -> False)
  , ("cgij-neg-imm-taken",
      runR2 [ SLabel "go", SCGIJ r2 (-5) 8 "t", SLGHI r2 99
            , SLabel "t", SBR r14 ] "go" [(2, 0xFFFFFFFFFFFFFFFB)]
        == Right 0xFFFFFFFFFFFFFFFB)
  , ("neg-cgij-mask",
      encodeInstr (SCGIJ r2 5 16 "t") == Nothing
      && encodeInstr (SCGIJ r2 5 (-1) "t") == Nothing)
  , ("neg-cgij-imm",
      encodeInstr (SCGIJ r2 128 8 "t") == Nothing
      && encodeInstr (SCGIJ r2 (-129) 8 "t") == Nothing)
  , ("neg-cgij-badreg",
      encodeInstr (SCGIJ (Reg 16) 5 8 "t") == Nothing)
  , ("neg-cgij-range",
      loadProc codeBase
        ([SCGIJ r2 5 8 "far"] ++ replicate 20000 (SLGHI r0 0)
          ++ [SLabel "far", SBR r14])
        `failsWith` "out of range")
  , ("neg-cgij-ec",
      runBytes [0xEC, 0x28, 0x00, 0x06, 0x05, 0xFF]
        `failsWith` "unknown RIE (EC) op")
  , ("dso-caller-verifies",
      fmap verifyRelocObject slice8CallerObject
        == Right (Right (RelocSummary 20 64 4 3)))
  , ("dso-plt-verifies",
      fmap verifyRelocObject slice8PltObject
        == Right (Right (RelocSummary 10 64 2 1)))
  , ("dso-tls-verifies",
      fmap verifyRelocObject slice8TlsObject
        == Right (Right (RelocSummary 6 64 3 0)))
  , ("dso-extract-caller",
      fmap extractLinkUnit slice8CallerObject
        == Right (Right (LinkUnit 20
          [ LinkSym "dso_main" 1 1 0
          , LinkSym "dso_fn" 1 0 0
          , LinkSym "dso_var" 1 0 0
          , LinkSym "dso_tls" 1 0 0
          ]
          [ RelaEntry 2 2 20 0
          , RelaEntry 8 3 26 0
          , RelaEntry 14 4 51 0 ])))
  , ("dso-link-3way",
      case (slice8CallerObject, slice8PltObject, slice8TlsObject) of
        (Right caller, Right plt, Right tls) ->
          linkRelocObjects [caller, plt, tls]
            == Right (LinkSummary 3 5 4 2 1)
        _ -> False)
  , ("dso-exec-taken",
      fmap (`readReg` 2)
        (runEntryARAbs dsoExecKernel "go" [(2, 42)] []
          (seed64 condWord 100))
        == Right 107)
  , ("dso-exec-skipped",
      fmap (`readReg` 2)
        (runEntryARAbs dsoExecKernel "go" [(2, 0)] []
          (seed64 condWord 100))
        == Right 0)
  , ("neg-dso-unresolved",
      case slice8CallerObject of
        Right caller -> linkRelocObjects [caller]
          `failsWith` "unresolved UNDEF reference `dso_fn`"
        _ -> False)
  , ("neg-dso-dup",
      case slice8TlsObject of
        Right tls -> linkRelocObjects [tls, tls]
          `failsWith` "duplicate global symbol `dso_fn`"
        _ -> False)
  , ("neg-dso-plt-addend-emit",
      emitRelocObject
        (slice8PltSpec { specRelas = [RelaEntry 0 2 11 1] })
        `failsWith` "invalid relocation addend")
  , ("neg-dso-plt-addend-file",
      case slice8PltObject of
        Right plt -> fmap verifyRelocObject
          (patchBytes plt [(slice8PltRelaOff + 23, 0x01)])
          `failsWith2` "invalid relocation addend"
        _ -> False)
  , ("neg-dso-plt-offset-emit",
      emitRelocObject
        (slice8PltSpec { specRelas = [RelaEntry 2 2 11 0] })
        `failsWith` "misaligned relocation offset")
  ]

-- ---------------------------------------------------------------------------
-- Slice 9 vector packed/SIMD, scalar FMA and shared-CIE linked .eh_frame.
-- ---------------------------------------------------------------------------

-- | Slice 9 caller CFI program: the register-save prologue plus a
-- @DW_CFA_val_offset@ vector-spill rule and a @DW_CFA_expression@
-- rule, sharing the single CIE with the callee's section. See Note
-- [s390x shared-CIE linked eh_frame] in S390xDwarf.
slice9ProgA, slice9ProgB :: Either String [Word8]
slice9ProgA = do
  base <- prologueProgram 224 [r6, r14, r15] []
  vo <- valOffsetOp 6 16
  ex <- expressionOp 14 [0x92, 0x02]
  Right (base ++ vo ++ ex)
slice9ProgB = prologueProgram 160 [r6, r14] []

-- | Per-slice single-FDE sections the linker merges into one image
-- section with a single shared CIE.
slice9SecA, slice9SecB :: Either String [Word8]
slice9SecA = do
  pA <- slice9ProgA
  Right (emitEhFrame [(0x10000, 64, pA)])
slice9SecB = do
  pB <- slice9ProgB
  Right (emitEhFrame [(0x10040, 32, pB)])

-- | The linked image section, or the link error.
slice9Linked :: Either String [Word8]
slice9Linked = do
  secA <- slice9SecA
  secB <- slice9SecB
  linkEhFrame secA secB

-- | Canonical Slice 9 vector object: one @VLR %v1,%v2@ plus @BCR 15,%r14@
-- as global @vec_kernel@. Shared with @--dump-slice9vec-good@ and the
-- python triad.
slice9VecSpec :: RelocSpec
slice9VecSpec = RelocSpec
  { specText =
      [0xE7, 0x12, 0x00, 0x00, 0x00, 0x24
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "vec_kernel" 1 2 1 0 8
      ]
  , specRelas =
      []
  }

-- | The Slice 9 vector good object, or the emission error.
slice9VecObject :: Either String B.ByteString
slice9VecObject = emitRelocObject slice9VecSpec

gSlice9 :: [Check]
gSlice9 =
  [ ("vlr-len", instrLen (SVLR v1 v2) == 6)
  , ("vzero-len", instrLen (SVZERO v1) == 6)
  , ("vpdi-len", instrLen (SVPDI v1 v2 v3 1) == 6)
  , ("vperm-len", instrLen (SVPERM v1 v2 v3 v4) == 6)
  , ("vll-len", instrLen (SVLL v1 r2 0 r3) == 6)
  , ("vstl-len", instrLen (SVSTL v1 r2 0 r3) == 6)
  , ("wfadb-len", instrLen (SWFADB v1 v2 v3 5) == 6)
  , ("wfmsb-len", instrLen (SWFMSB v1 v2 v3 v4 5) == 6)
  , ("cdfbra-len", instrLen (SCDFBRA f6 r9 5) == 4)
  , ("cgdbra-len", instrLen (SCGDBRA r9 f6 5) == 4)
  , ("vlr-golden",
      fmap progBytes (loadProc codeBase [SVLR v1 v2])
        == Right [0xE7, 0x12, 0x00, 0x00, 0x00, 0x24])
  , ("vlr-ext-golden",
      -- @v17@ sets RXB bit 3, @v20@ sets bit 2: @RXB=0x0C@.
      fmap progBytes (loadProc codeBase [SVLR v17 v20])
        == Right [0xE7, 0x14, 0x00, 0x00, 0x0C, 0x24])
  , ("vzero-golden",
      fmap progBytes (loadProc codeBase [SVZERO v21])
        == Right [0xE7, 0x50, 0x00, 0x00, 0x08, 0x65])
  , ("vpdi-golden",
      -- The @ES@ selector rides in the M5 slot (byte 2 low nibble);
      -- the M6 nibble stays zero.
      fmap progBytes (loadProc codeBase [SVPDI v1 v2 v3 1])
        == Right [0xE7, 0x12, 0x31, 0x00, 0x00, 0x84])
  , ("vperm-golden",
      fmap progBytes (loadProc codeBase [SVPERM v1 v2 v3 v4])
        == Right [0xE7, 0x12, 0x34, 0x00, 0x00, 0x8C])
  , ("vperm-ext-golden",
      -- Four high registers set all four RXB bits: @RXB=0x0F@, the
      -- only form where bit 0 is legitimate (@v4x@).
      fmap progBytes (loadProc codeBase [SVPERM v17 v18 v19 v20])
        == Right [0xE7, 0x12, 0x34, 0x00, 0x0F, 0x8C])
  , ("vll-golden",
      fmap progBytes (loadProc codeBase [SVLL v1 r2 32 r3])
        == Right [0xE7, 0x12, 0x30, 0x20, 0x00, 0x12])
  , ("vstl-golden",
      fmap progBytes (loadProc codeBase [SVSTL v17 r2 32 r3])
        == Right [0xE7, 0x12, 0x30, 0x20, 0x08, 0x13])
  , ("wfadb-golden",
      fmap progBytes (loadProc codeBase [SWFADB v1 v2 v3 5])
        == Right [0xE7, 0x12, 0x30, 0x00, 0x50, 0xE5])
  , ("wfmsb-golden",
      fmap progBytes (loadProc codeBase [SWFMSB v1 v2 v3 v4 5])
        == Right [0xE7, 0x12, 0x34, 0x05, 0x00, 0xE2])
  , ("cdfbra-golden",
      fmap progBytes (loadProc codeBase [SCDFBRA f6 r9 5])
        == Right [0xB3, 0x95, 0x50, 0x69])
  , ("cgdbra-golden",
      fmap progBytes (loadProc codeBase [SCGDBRA r9 f6 5])
        == Right [0xB3, 0xA9, 0x50, 0x69])
  , ("rxbfor-low", rxbFor [v0, v1, v2, v3] == 0)
  , ("rxbfor-high", rxbFor [v17, v18, v19, v20] == 15)
  , ("rxbfor-mixed", rxbFor [v1, v17, v20] == 6)
  , ("rxbfor-single",
      rxbFor [v16] == 8 && rxbFor [v0] == 0 && rxbFor [] == 0)
  , ("rxb-parity-ok",
      checkRxbParity [v1, v17, v20] 6 == Right ()
      && checkRxbParity [v17, v18, v19, v20] 15 == Right ())
  , ("vlr-exec",
      runV [SLabel "go", SVLR v1 v2, SBR r14] "go"
        [(2, (0x1122334455667788, 0x99AABBCCDDEEFF00))] 1
        == Right (0x1122334455667788, 0x99AABBCCDDEEFF00))
  , ("vlr-ext-exec",
      -- The copy lands in @%v17@: RXB bit 3 decodes to the fifth
      -- vector bit at execution time.
      runV [SLabel "go", SVLR v17 v2, SBR r14] "go"
        [(2, (0xDEADBEEF01234567, 0x89ABCDEF76543210))] 17
        == Right (0xDEADBEEF01234567, 0x89ABCDEF76543210))
  , ("vzero-exec",
      runV [SLabel "go", SVZERO v1, SBR r14] "go"
        [(1, (0xFFFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF))] 1
        == Right (0, 0))
  , ("vpdi-exec",
      -- @ES=2@ selects @(aHi, bHi)@.
      runV [SLabel "go", SVPDI v1 v2 v3 2, SBR r14] "go"
        [(2, (0x1111111111111111, 0x2222222222222222))
        , (3, (0x3333333333333333, 0x4444444444444444))] 1
        == Right (0x1111111111111111, 0x3333333333333333))
  , ("vperm-id-exec",
      -- Identity indices rebuild @a@ byte for byte.
      runV [SLabel "go", SVPERM v1 v2 v3 v4, SBR r14] "go"
        [(2, (0x0001020304050607, 0x08090A0B0C0D0E0F))
        , (3, (0x1011121314151617, 0x18191A1B1C1D1E1F))
        , (4, (0x0001020304050607, 0x08090A0B0C0D0E0F))] 1
        == Right (0x0001020304050607, 0x08090A0B0C0D0E0F))
  , ("vperm-swap-exec",
      -- Indices @16..31@ select the whole second source.
      runV [SLabel "go", SVPERM v1 v2 v3 v4, SBR r14] "go"
        [(2, (0x0001020304050607, 0x08090A0B0C0D0E0F))
        , (3, (0x1011121314151617, 0x18191A1B1C1D1E1F))
        , (4, (0x1011121314151617, 0x18191A1B1C1D1E1F))] 1
        == Right (0x1011121314151617, 0x18191A1B1C1D1E1F))
  , ("vll-vstl-roundtrip",
      fmap (`readVReg` 2)
        (runEntryVL
          [SLabel "go", SVSTL v1 r2 0 r6, SVLL v2 r2 0 r6, SBR r14] "go"
          [(2, 16), (6, 0x9000)]
          [(1, (0x1122334455667788, 0x99AABBCCDDEEFF00))])
        == Right (0x1122334455667788, 0x99AABBCCDDEEFF00))
  , ("vll-partial-exec",
      -- A 5-byte load takes the first five big-endian bytes
      -- (@0x11,0x22,0x33,0x44,0x55@); the rest stays zero.
      fmap (`readVReg` 2)
        (runEntryVL
          [SLabel "go", SVSTL v1 r2 0 r6, SVLL v2 r3 0 r6, SBR r14] "go"
          [(2, 16), (3, 5), (6, 0x9000)]
          [(1, (0x1122334455667788, 0x99AABBCCDDEEFF00))])
        == Right (0x1122334455000000, 0))
  , ("wfadb-exec",
      -- Scalar add on lane 0 (@1.5 + 2.0 = 3.5@); lane 1 passes
      -- the first source through.
      runV [SLabel "go", SWFADB v1 v2 v3 5, SBR r14] "go"
        [ (2, (castDoubleToWord64 1.5, castDoubleToWord64 7.25))
        , (3, (castDoubleToWord64 2.0, castDoubleToWord64 9.5))] 1
        == Right (castDoubleToWord64 3.5, castDoubleToWord64 7.25))
  , ("wfmsb-exec",
      -- Scalar multiply-subtract on lane 0 (@2*3-1 = 5@); lane 1
      -- passes the first source through.
      runV [SLabel "go", SWFMSB v1 v2 v3 v4 5, SBR r14] "go"
        [ (2, (castDoubleToWord64 2.0, castDoubleToWord64 7.25))
        , (3, (castDoubleToWord64 3.0, castDoubleToWord64 0.0))
        , (4, (castDoubleToWord64 1.0, castDoubleToWord64 0.0))] 1
        == Right (castDoubleToWord64 5.0, castDoubleToWord64 7.25))
  , ("cdfbra-exec",
      runF [SLabel "go", SCDFBRA f6 r2 5, SBR r14] "go" [(2, 42)] [] 6
        == Right (castDoubleToWord64 42.0))
  , ("cdfbra-exec-neg",
      runF [SLabel "go", SCDFBRA f6 r2 5, SBR r14] "go"
        [(2, 0xFFFFFFFFFFFFFFFF)] [] 6
        == Right (castDoubleToWord64 (-1.0)))
  , ("cgdbra-exec",
      runRF [SLabel "go", SCGDBRA r2 f6 5, SBR r14] "go" [(2, 0)]
        [(6, castDoubleToWord64 3.75)] 2
        == Right 3)
  , ("vlr-rxb-parity",
      -- Encode-decode round trip: the extension bits decode back to
      -- the registers the encoder named.
      case loadProc codeBase [SLabel "go", SVLR v17 v20, SBR r14] of
        Right prog -> case entryAddr prog "go" of
          Nothing -> False
          Just entry ->
            decodeAt (progCode prog) entry == Right (MVLR 17 20, 6)
        Left _ -> False)
  , ("vperm-rxb-parity",
      case loadProc codeBase [SLabel "go", SVPERM v17 v18 v19 v20, SBR r14] of
        Right prog -> case entryAddr prog "go" of
          Nothing -> False
          Just entry ->
            decodeAt (progCode prog) entry == Right (MVPERM 17 18 19 20, 6)
        Left _ -> False)
  , ("bra-decode",
      case loadProc codeBase [SLabel "go", SCDFBRA f6 r9 5, SBR r14] of
        Right prog -> case entryAddr prog "go" of
          Nothing -> False
          Just entry ->
            decodeAt (progCode prog) entry == Right (MCDFBRA 6 9 5, 4)
        Left _ -> False)
  , ("valoff-op",
      valOffsetOp 6 16 == Right [0x14, 0x06, 0x10])
  , ("expr-op",
      expressionOp 14 [0x92, 0x02] == Right [0x10, 0x0E, 0x02, 0x92, 0x02])
  , ("slice9-extra-ops",
      fmap decodeExtraOps slice9ProgA
        == Right (Right ([(6, 16)], [(14, [0x92, 0x02])])))
  , ("slice9-prog-still-decodes",
      fmap decodeProgram slice9ProgA
        == Right (Right (224, [(6, 22), (14, 14), (15, 13)])))
  , ("slice9-link",
      case slice9Linked of
        Right merged ->
          verifyLinkedEhFrame 0x10000 0x60 merged
            == Right [(0x10000, 64), (0x10040, 32)]
        Left _ -> False)
  , ("slice9-link-order",
      -- Linking is order-independent: the merge sorts by location.
      case (slice9SecA, slice9SecB) of
        (Right secA, Right secB) ->
          linkEhFrame secB secA == linkEhFrame secA secB
        _ -> False)
  , ("slice9-multifde-restore",
      case slice9Linked of
        Right merged -> verifyMultiFdeRestore 0x10000 0x60 merged
          == Right
            [ (0x10000, (224, [(6, 22), (14, 14), (15, 13)]))
            , (0x10040, (160, [(6, 14), (14, 6)]))
            ]
        Left _ -> False)
  , ("vecobj-verifies",
      fmap verifyRelocObject slice9VecObject
        == Right (Right (RelocSummary 8 64 1 0)))
  , ("vecobj-extract",
      fmap extractLinkUnit slice9VecObject
        == Right (Right (LinkUnit 8 [LinkSym "vec_kernel" 1 1 0] [])))
  , ("vecobj-dup-link",
      case slice9VecObject of
        Right vec -> linkRelocObjects [vec, vec]
          `failsWith` "duplicate global symbol `vec_kernel`"
        _ -> False)
  , ("neg-vlr-badreg",
      encodeInstr (SVLR (VReg 32) v0) == Nothing
      && encodeInstr (SVLR v0 (VReg 33)) == Nothing)
  , ("neg-vzero-badreg",
      encodeInstr (SVZERO (VReg 32)) == Nothing)
  , ("neg-vpdi-es",
      encodeInstr (SVPDI v1 v2 v3 4) == Nothing
      && encodeInstr (SVPDI v1 v2 v3 16) == Nothing
      && encodeInstr (SVPDI v1 v2 v3 (-1)) == Nothing)
  , ("neg-vpdi-badreg",
      encodeInstr (SVPDI v1 v2 (VReg 32) 1) == Nothing)
  , ("neg-vpdi-es-sim",
      runBytes [0xE7, 0x12, 0x34, 0x00, 0x00, 0x84]
        `failsWith` "bad VPDI element size")
  , ("neg-vpdi-m6-sim",
      runBytes [0xE7, 0x12, 0x31, 0x00, 0x10, 0x84]
        `failsWith` "bad VRR-c M6")
  , ("neg-vpdi-m5-sim",
      runBytes [0xE7, 0x12, 0x31, 0x01, 0x00, 0x84]
        `failsWith` "bad VRR-c M5")
  , ("neg-wfadb-m",
      encodeInstr (SWFADB v1 v2 v3 8) == Nothing
      && encodeInstr (SWFADB v1 v2 v3 (-1)) == Nothing)
  , ("neg-wfadb-m-sim",
      runBytes [0xE7, 0x12, 0x30, 0x00, 0x80, 0xE5]
        `failsWith` "unmodelled WFADB M6")
  , ("neg-wfmsb-m",
      encodeInstr (SWFMSB v1 v2 v3 v4 8) == Nothing)
  , ("neg-wfmsb-m-sim",
      runBytes [0xE7, 0x12, 0x34, 0x08, 0x00, 0xE2]
        `failsWith` "unmodelled WFMSB M6")
  , ("neg-vperm-m6-sim",
      runBytes [0xE7, 0x12, 0x34, 0x01, 0x00, 0x8C]
        `failsWith` "bad VPERM M6")
  , ("neg-vperm-badreg",
      encodeInstr (SVPERM v1 v2 v3 (VReg 40)) == Nothing)
  , ("neg-rxb-hi",
      checkRxbParity [v16] 0 `failsWith` "wrong RXB bit")
  , ("neg-rxb-lo",
      checkRxbParity [v0] 8 `failsWith` "wrong RXB bit")
  , ("neg-rxb-reserved",
      checkRxbParity [v1, v2, v3] 1 `failsWith` "wrong RXB bit")
  , ("neg-rxb-range",
      checkRxbParity [v1] 16 `failsWith` "out of range")
  , ("neg-rxb-many",
      checkRxbParity [v1, v2, v3, v4, v5] 0
        `failsWith` "too many vector operands")
  , ("neg-vll-length-sim",
      runEntryVL [SLabel "go", SVLL v1 r2 0 r6, SBR r14] "go"
        [(2, 17), (6, 0x9000)] []
        `failsWith` "bad VLL length")
  , ("neg-vll-misaligned-sim",
      runEntryVL [SLabel "go", SVLL v1 r2 0 r6, SBR r14] "go"
        [(2, 16), (6, 0x9001)] []
        `failsWith` "misaligned VLL access")
  , ("neg-vstl-length-sim",
      runEntryVL [SLabel "go", SVSTL v1 r2 0 r6, SBR r14] "go"
        [(2, 17), (6, 0x9000)] [(1, (1, 2))]
        `failsWith` "bad VSTL length")
  , ("neg-vstl-misaligned-sim",
      runEntryVL [SLabel "go", SVSTL v1 r2 0 r6, SBR r14] "go"
        [(2, 16), (6, 0x9009)] [(1, (1, 2))]
        `failsWith` "misaligned VSTL access")
  , ("neg-vll-vrx-mask",
      runBytes [0xE7, 0x12, 0x30, 0x20, 0x10, 0x12]
        `failsWith` "bad VRX mask")
  , ("neg-vll-rxb",
      runBytes [0xE7, 0x12, 0x30, 0x20, 0x01, 0x12]
        `failsWith` "bad RXB")
  , ("neg-vll-trunc",
      runBytes [0xE7, 0x12, 0x30]
        `failsWith` "fetch outside code")
  , ("neg-vrra-field",
      runBytes [0xE7, 0x12, 0x01, 0x00, 0x00, 0x24]
        `failsWith` "bad VRR-a field")
  , ("neg-vrra-m5",
      runBytes [0xE7, 0x12, 0x00, 0x01, 0x00, 0x24]
        `failsWith` "bad VRR-a M5")
  , ("neg-vzero-field",
      runBytes [0xE7, 0x01, 0x00, 0x00, 0x00, 0x65]
        `failsWith` "bad VZERO field")
  , ("neg-bra-mask",
      runBytes [0xB3, 0x95, 0x51, 0x69]
        `failsWith` "bad BRA mask")
  , ("neg-bra-mask-a9",
      runBytes [0xB3, 0xA9, 0x5F, 0x69]
        `failsWith` "bad BRA mask")
  , ("neg-bra-m3-enc",
      encodeInstr (SCDFBRA f0 r2 8) == Nothing
      && encodeInstr (SCGDBRA r2 f6 8) == Nothing
      && encodeInstr (SCDFBRA f0 r2 (-1)) == Nothing)
  , ("neg-bra-m3-sim",
      runBytes [0xB3, 0x95, 0x90, 0x69]
        `failsWith` "unsupported M3")
  , ("neg-bra-m3-sim-a9",
      runBytes [0xB3, 0xA9, 0x10, 0x69]
        `failsWith` "unsupported M3")
  , ("neg-valoff-misaligned",
      valOffsetOp 6 4 `failsWith` "multiple of 8")
  , ("neg-valoff-range",
      valOffsetOp 6 0x100008 `failsWith` "out of range")
  , ("neg-expr-empty",
      expressionOp 6 [] `failsWith` "empty DWARF expression")
  , ("neg-expr-long",
      expressionOp 6 (replicate 33 0) `failsWith` "too long")
  , ("neg-valoff-unaligned-verify",
      checkProgram [0x0C, 0x0F, 0xE0, 0x01, 0x14, 0x06, 0x04]
        `failsWith` "multiple of 8")
  , ("neg-expr-trunc",
      checkProgram [0x0C, 0x0F, 0xE0, 0x01, 0x10, 0x0E]
        `failsWith` "truncated")
  , ("neg-link-cie-mismatch",
      case (slice9SecA, slice9SecB) of
        (Right secA, Right secB) ->
          let badB = take 8 secB ++ [2] ++ drop 9 secB
          in linkEhFrame secA badB `failsWith` "CIE mismatch"
        _ -> False)
  , ("neg-link-overlap",
      case (slice9ProgA, slice9ProgB) of
        (Right pA, Right pB) ->
          linkEhFrame
            (emitEhFrame [(0x10000, 64, pA)])
            (emitEhFrame [(0x10020, 32, pB)])
            `failsWith` "overlapping"
        _ -> False)
  , ("neg-link-fde-ptr",
      case (slice9SecA, slice9SecB) of
        (Right secA, Right secB) ->
          let badB = take 23 secB ++ [1] ++ drop 24 secB
          in linkEhFrame secA badB
            `failsWith` "past shared CIE bounds"
        _ -> False)
  , ("neg-verify-linked-ptr",
      case slice9SecB of
        Right secB ->
          let badB = take 23 secB ++ [1] ++ drop 24 secB
          in verifyLinkedEhFrame 0x10000 0x60 badB
            `failsWith` "past shared CIE bounds"
        _ -> False)
  , ("neg-link-trunc",
      case slice9SecB of
        Right secB ->
          linkEhFrame [0x00, 0x00, 0x00, 0x04] secB
            `failsWith` "truncated"
        _ -> False)
  ]

-- ---------------------------------------------------------------------------
-- Slice 10 4KiB stack-clash probes, dynamic CFA expressions and TLS
-- GD/LD relaxation.
-- ---------------------------------------------------------------------------

-- | Canonical Slice 10 CFA block for a 224-byte frame: @breg15 0,
-- constu 224, plus@.
slice10CfaBlock :: Either String [Word8]
slice10CfaBlock = cfaExprBlock 224

-- | Slice 10 dynamic-CFA FDE program: the @DW_CFA_def_cfa_expression@
-- anchor plus one @DW_CFA_val_offset@ and one @DW_CFA_expression@
-- rule. See Note [s390x dynamic CFA expressions] in S390xDwarf.
slice10Prog :: Either String [Word8]
slice10Prog = do
  blk <- slice10CfaBlock
  pre <- defCfaExpressionOp blk
  vo <- valOffsetOp 6 16
  ex <- expressionOp 14 [0x92, 0x02]
  Right (pre ++ vo ++ ex)

-- | The 12-byte General-Dynamic call window the relaxation consumes:
-- @LARL %r1,@ plus @BRASL %r14,@ (offsets patched at link time).
slice10GdWindow :: [Word8]
slice10GdWindow =
  [0xC0, 0x10, 0x00, 0x00, 0x00, 0x00
  , 0xC0, 0xE5, 0x00, 0x00, 0x00, 0x00]

-- | The relaxed Local-Exec window for TP offset @0x100@: @LGFI %r1,@
-- plus three @BCR 0,0@ nops. Shared with the python triad.
slice10Relaxed100 :: Either String [Word8]
slice10Relaxed100 = relaxTlsGdToLE slice10GdWindow 0x100

-- | Slice 10 GD\/LD caller: a @LARL@ via @R_390_GOTENT@ plus a
-- @BRASL@ via @R_390_TLS_GDCALL@ referencing @tls_var@, then the same
-- shape via @R_390_TLS_LDCALL@ referencing @tls_lvar@, then
-- @BR %r14@. Shared with @--dump-slice10caller-good@ and the python
-- triad.
slice10CallerSpec :: RelocSpec
slice10CallerSpec = RelocSpec
  { specText =
      [0xC0, 0x10, 0x00, 0x00, 0x00, 0x00
      , 0xC0, 0xE5, 0x00, 0x00, 0x00, 0x00
      , 0xC0, 0x20, 0x00, 0x00, 0x00, 0x00
      , 0xC0, 0xE5, 0x00, 0x00, 0x00, 0x00
      , 0x07, 0xFE]
  , specSyms =
      [ SymSpec "gd_kernel" 1 2 1 0 12
      , SymSpec "tls_var" 1 1 0 0 0
      , SymSpec "__tls_get_offset" 1 2 0 0 0
      , SymSpec "tls_lvar" 1 1 0 0 0
      , SymSpec "ld_kernel" 1 2 1 12 12
      ]
  , specRelas =
      [ RelaEntry 2 2 26 0
      , RelaEntry 8 3 38 0
      , RelaEntry 14 2 26 0
      , RelaEntry 20 4 39 0
      ]
  }

-- | The Slice 10 GD\/LD caller object, or the emission error.
slice10CallerObject :: Either String B.ByteString
slice10CallerObject = emitRelocObject slice10CallerSpec

-- | Slice 10 provider: defines @tls_var@, @tls_lvar@ and
-- @__tls_get_offset@ as absolute symbols the static link resolves.
-- Shared with @--dump-slice10provider-good@ and the python triad.
slice10ProviderSpec :: RelocSpec
slice10ProviderSpec = RelocSpec
  { specText = [0xA7, 0x29, 0x00, 0x2A, 0x07, 0xFE]
  , specSyms =
      [ SymSpec "tls_var" 1 1 0xFFF1 0x1000 8
      , SymSpec "tls_lvar" 1 1 0xFFF1 0x2000 8
      , SymSpec "__tls_get_offset" 1 2 0xFFF1 0x3000 8
      ]
  , specRelas = []
  }

-- | The Slice 10 provider object, or the emission error.
slice10ProviderObject :: Either String B.ByteString
slice10ProviderObject = emitRelocObject slice10ProviderSpec

gSlice10 :: [Check]
gSlice10 =
  [ ("gdcall-number", relocNumber RK_TLS_GDCALL == 38)
  , ("ldcall-number", relocNumber RK_TLS_LDCALL == 39)
  , ("gdld-distinct",
      relocNumber RK_TLS_GDCALL /= relocNumber RK_TLS_LDCALL
      && relocNumber RK_TLS_GDCALL /= relocNumber RK_PLT32DBL
      && relocNumber RK_TLS_LDCALL /= relocNumber RK_GOTENT
      && relocNumber RK_TLS_GDCALL /= relocNumber RK_TLS_IEENT
      && relocNumber RK_TLS_LDCALL /= relocNumber RK_TLS_LE64
      && relocNumber RK_TLS_GDCALL /= relocNumber RK_TLS_IE64
      && relocNumber RK_TLS_LDCALL /= relocNumber RK_JMPSLOT)
  , ("lay-len", instrLen (SLAY r2 32 r3) == 6)
  , ("brct-len", instrLen (SBRCT r3 "top") == 4)
  , ("xc-len", instrLen (SXC 8 0 r6 16 r7) == 6)
  , ("gdcall-len", instrLen (STLS_GDCall r14 "dst") == 6)
  , ("ldcall-len", instrLen (STLS_LDCall r14 "dst") == 6)
  , ("lay-golden",
      fmap progBytes (loadProc codeBase [SLAY r2 32 r3])
        == Right [0xE3, 0x20, 0x30, 0x20, 0x00, 0x71])
  , ("xc-golden",
      fmap progBytes (loadProc codeBase [SXC 8 0 r6 16 r7])
        == Right [0xD7, 0x07, 0x60, 0x00, 0x70, 0x10])
  , ("brct-golden",
      fmap progBytes
        (loadProc codeBase [SLabel "go", SBRCT r3 "go", SBR r14])
        == Right [0xA7, 0x36, 0x00, 0x00, 0x07, 0xFE])
  , ("gdcall-golden",
      fmap progBytes
        (loadProc codeBase
          [SLabel "go", STLS_GDCall r14 "dst", SBR r14, SLabel "dst"])
        == Right [0xC0, 0xE5, 0x00, 0x00, 0x00, 0x04, 0x07, 0xFE])
  , ("lay-exec",
      runR2 [SLabel "go", SLAY r2 32 r3, SBR r14] "go" [(3, 0x9000)]
        == Right 0x9020)
  , ("lay-decode",
      case loadProc codeBase [SLabel "go", SLAY r2 32 r3, SBR r14] of
        Right prog -> case entryAddr prog "go" of
          Nothing -> False
          Just entry ->
            decodeAt (progCode prog) entry == Right (MLAY 2 32 3, 6)
        Left _ -> False)
  , ("brct-decode",
      case loadProc codeBase [SLabel "go", SBRCT r3 "go", SBR r14] of
        Right prog -> case entryAddr prog "go" of
          Nothing -> False
          Just entry ->
            decodeAt (progCode prog) entry == Right (MBRCT 3 0, 4)
        Left _ -> False)
  , ("xc-decode",
      case loadProc codeBase [SLabel "go", SXC 8 0 r6 16 r7, SBR r14] of
        Right prog -> case entryAddr prog "go" of
          Nothing -> False
          Just entry ->
            decodeAt (progCode prog) entry == Right (MXC 7 0 6 16 7, 6)
        Left _ -> False)
  , ("xc-exec-zero",
      fmap cpuCc
        (runEntry [SLabel "go", SXC 8 0 r6 0 r7, SBR r14] "go"
          [(6, 0x9000), (7, 0x9000)])
        == Right 0)
  , ("xc-exec-nonzero",
      case runEntryARAbs [SLabel "go", SXC 8 0 r6 0 r7, SBR r14] "go"
        [(6, 0x9000), (7, 0x9010)] []
        (seed64 0x9000 0xFFFFFFFFFFFFFFFF) of
        Right cpu ->
          cpuCc cpu == 1 && readMem64 cpu 0x9000 == 0xFFFFFFFFFFFFFFFF
        Left _ -> False)
  , ("probe-pages",
      stackProbePages 4096 == Right 1
      && stackProbePages 8192 == Right 2
      && stackProbePages 5000 == Right 2)
  , ("probe-stride", probeStrideBytes == 4096)
  , ("probe-inline-shape",
      stackClashProbes 4096
        == Right [SAGHI regSP (negate 4096), SSTG r0 0 r15])
  , ("probe-inline-remainder",
      stackClashProbes 5000
        == Right
          [ SAGHI regSP (negate 4096), SSTG r0 0 r15
          , SAGHI regSP (negate 904), SSTG r0 0 r15])
  , ("probe-inline-bytes",
      case stackClashProbes 4096 of
        Right is ->
          fmap progBytes (loadProc codeBase is)
            == Right [0xA7, 0xFB, 0xF0, 0x00, 0xE3, 0x00, 0xF0, 0x00, 0x00, 0x24]
        Left _ -> False)
  , ("probe-loop-labels",
      case stackProbeLoop "p" r3 r4 4096 of
        Right is -> collectLabels is == [("p_probe", 18), ("p_probed", 32)]
        Left _ -> False)
  , ("probe-loop-exec",
      case stackProbeLoop "p" r3 r4 4096 of
        Right is ->
          case runEntry ([SLabel "go"] ++ is ++ [SBR r14]) "go" [] of
            Right cpu ->
              readReg cpu 15 == 0x7000
              && readReg cpu 3 == 0
              && readReg cpu 4 == 0x8000
            Left _ -> False
        Left _ -> False)
  , ("probe-loop-remainder-exec",
      case stackProbeLoop "q" r3 r4 5000 of
        Right is ->
          case runEntry ([SLabel "go"] ++ is ++ [SBR r14]) "go" [] of
            Right cpu ->
              readReg cpu 15 == 0x6C78
              && readReg cpu 3 == 0
              && readReg cpu 4 == 0x8000
            Left _ -> False
        Left _ -> False)
  , ("cfa-block",
      cfaExprBlock 224
        == Right [0x7F, 0x00, 0x10, 0xE0, 0x01, 0x22])
  , ("def-cfa-expr-op",
      case slice10CfaBlock of
        Right blk ->
          defCfaExpressionOp blk
            == Right [0x0F, 0x06, 0x7F, 0x00, 0x10, 0xE0, 0x01, 0x22]
        Left _ -> False)
  , ("expr-ops",
      dwarfExprBreg 15 0 == Right [0x7F, 0x00]
      && dwarfExprConstu 224 == [0x10, 0xE0, 0x01]
      && dwarfExprPlus == [0x22]
      && dwarfExprDeref == [0x06])
  , ("expr-roundtrip",
      case slice10CfaBlock of
        Right blk ->
          decodeDwarfExpr blk
            == Right [DOpBreg 15 0, DOpConstu 224, DOpPlus]
        Left _ -> False)
  , ("expr-deref-roundtrip",
      decodeDwarfExpr (dwarfExprPlus ++ dwarfExprDeref)
        == Right [DOpPlus, DOpDeref])
  , ("def-cfa-expr-decode",
      case slice10Prog of
        Right prog ->
          decodeDefCfaExpr prog
            == Right [[0x7F, 0x00, 0x10, 0xE0, 0x01, 0x22]]
        Left _ -> False)
  , ("def-cfa-expr-verify",
      case slice10Prog of
        Right prog ->
          verifyEhFrame 0x10000 0x60 (emitEhFrame [(0x10000, 64, prog)])
            == Right [(0x10000, 64)]
        Left _ -> False)
  , ("def-cfa-expr-program",
      case slice10Prog of
        Right prog -> decodeProgram prog == Right (0, [])
        Left _ -> False)
  , ("gdcall-resolve",
      resolveReloc RK_TLS_GDCALL 0x10000 0x10008
        == Right [0x00, 0x00, 0x00, 0x04])
  , ("ldcall-resolve",
      resolveReloc RK_TLS_LDCALL 0x10000 0x10008
        == Right [0x00, 0x00, 0x00, 0x04])
  , ("relax-gd-golden",
      slice10Relaxed100
        == Right
          [0xC0, 0x11, 0x00, 0x00, 0x01, 0x00
          , 0x07, 0x00, 0x07, 0x00, 0x07, 0x00])
  , ("relax-ld-golden",
      relaxTlsLdToLE slice10GdWindow 0x200
        == Right
          [0xC0, 0x11, 0x00, 0x00, 0x02, 0x00
          , 0x07, 0x00, 0x07, 0x00, 0x07, 0x00])
  , ("relax-exec-parity",
      case slice10Relaxed100 of
        Right win ->
          fmap (`readReg` 1) (runBytes (win ++ [0x07, 0xFE]))
            == Right 0x100
        Left _ -> False)
  , ("callerobj-verifies",
      fmap verifyRelocObject slice10CallerObject
        == Right (Right (RelocSummary 26 64 5 4)))
  , ("providerobj-verifies",
      fmap verifyRelocObject slice10ProviderObject
        == Right (Right (RelocSummary 6 64 3 0)))
  , ("gdld-link",
      case (slice10CallerObject, slice10ProviderObject) of
        (Right caller, Right provider) ->
          linkRelocObjects [caller, provider]
            == Right (LinkSummary 2 5 4 2 2)
        _ -> False)
  , ("neg-probe-threshold",
      stackProbePages 0 `failsWith` "below stack-probe threshold"
      && stackProbePages 4095 `failsWith` "below stack-probe threshold")
  , ("neg-probe-align",
      stackProbePages 4100 `failsWith` "multiple of 8"
      && stackClashProbes 4100 `failsWith` "multiple of 8")
  , ("neg-probe-loop-prefix",
      stackProbeLoop "" r3 r4 4096 `failsWith` "nonempty label prefix")
  , ("neg-probe-loop-counter",
      stackProbeLoop "p" r15 r4 4096 `failsWith` "must avoid %r15")
  , ("neg-probe-loop-temp",
      stackProbeLoop "p" r3 r15 4096 `failsWith` "temporary"
      && stackProbeLoop "p" r3 r3 4096 `failsWith` "temporary")
  , ("neg-probe-loop-frame",
      stackProbeLoop "p" r3 r4 0 `failsWith` "below stack-probe threshold"
      && stackProbeLoop "p" r3 r4 4100 `failsWith` "multiple of 8")
  , ("neg-lay-badreg",
      encodeInstr (SLAY (Reg 16) 0 r3) == Nothing
      && encodeInstr (SLAY r2 4096 r3) == Nothing
      && encodeInstr (SLAY r2 0 (Reg 16)) == Nothing)
  , ("neg-brct-badreg",
      encodeInstr (SBRCT (Reg 16) "top") == Nothing)
  , ("neg-xc-range",
      encodeInstr (SXC 0 0 r6 0 r7) == Nothing
      && encodeInstr (SXC 257 0 r6 0 r7) == Nothing
      && encodeInstr (SXC 8 4096 r6 0 r7) == Nothing
      && encodeInstr (SXC 8 0 r6 0 (Reg 16)) == Nothing)
  , ("neg-exrl-brct",
      runBytes [0xC6, 0x0D, 0x00, 0x00, 0x00, 0x03, 0xA7, 0x36, 0x00, 0x00]
        `failsWith` "EXRL branch target")
  , ("neg-cfa-block",
      cfaExprBlock 0 `failsWith` "positive multiple of 8"
      && cfaExprBlock 100 `failsWith` "positive multiple of 8")
  , ("neg-def-cfa-empty",
      defCfaExpressionOp [] `failsWith` "empty DWARF expression")
  , ("neg-def-cfa-long",
      defCfaExpressionOp (replicate 33 0) `failsWith` "too long")
  , ("neg-expr-opcode",
      decodeDwarfExpr [0xFF] `failsWith` "unknown DWARF expression opcode"
      && decodeDwarfExpr [0x7F] `failsWith` "truncated")
  , ("neg-expr-empty",
      decodeDwarfExpr [] `failsWith` "empty DWARF expression")
  , ("neg-expr-badreg",
      dwarfExprBreg 32 0 `failsWith` "out of range")
  , ("neg-def-cfa-trunc",
      checkProgram [0x0F, 0x06, 0x7F] `failsWith` "truncated")
  , ("neg-def-cfa-unknown",
      checkProgram [0x0F, 0x01, 0xFF] `failsWith` "unknown DWARF expression")
  , ("neg-gdcall-odd",
      resolveReloc RK_TLS_GDCALL 0x10000 0x10001 `failsWith` "odd TLS_GDCALL")
  , ("neg-ldcall-range",
      resolveReloc RK_TLS_LDCALL 0x10000 0x8000000000000000
        `failsWith` "out of range")
  , ("neg-call-addend",
      checkRelaAddend (relocNumber RK_TLS_GDCALL) 2
        `failsWith` "invalid relocation addend"
      && checkRelaAddend (relocNumber RK_TLS_LDCALL) 2
        `failsWith` "invalid relocation addend")
  , ("neg-relax-kind",
      relaxTlsCallToLE RK_PC32DBL slice10GdWindow 0x100
        `failsWith` "GD or LD call tag")
  , ("neg-relax-shape",
      relaxTlsGdToLE [0x00] 0x100 `failsWith` "not LARL+BRASL"
      && relaxTlsGdToLE (replicate 12 0) 0x100 `failsWith` "not LARL+BRASL")
  , ("neg-relax-clobber",
      relaxTlsGdToLE
        ([0xC0, 0xE0, 0x00, 0x00, 0x00, 0x00] ++ drop 6 slice10GdWindow)
        0x100
        `failsWith` "clobbers call or stack state"
      && relaxTlsGdToLE
        ([0xC0, 0xF0, 0x00, 0x00, 0x00, 0x00] ++ drop 6 slice10GdWindow)
        0x100
        `failsWith` "clobbers call or stack state")
  , ("neg-relax-range",
      relaxTlsGdToLE slice10GdWindow 0x80000000
        `failsWith` "out of range")
  , ("neg-gdld-dup-link",
      case (slice10CallerObject, slice10ProviderObject) of
        (Right caller, Right _) ->
          linkRelocObjects [caller, caller]
            `failsWith` "duplicate global symbol `gd_kernel`"
        _ -> False)
  , ("neg-gdld-unresolved-link",
      case slice10CallerObject of
        Right caller ->
          linkRelocObjects [caller]
            `failsWith` "unresolved UNDEF reference `tls_var`"
        _ -> False)
  ]

-- ---------------------------------------------------------------------------
-- Slice 11 long-branch islands, large-TOC GOT spills and constructors.
-- ---------------------------------------------------------------------------
--
-- See Note [s390x Slice 11 long-branch islands and large TOC] and
-- Note [s390x Slice 11 constructors and dynamic tags] in
-- S390xBinaryEncode.

-- | Slice 11 island probe: @LARL %r1,stub@ loads the stub address,
-- @LG %r1,0(%r1)@ loads the absolute target through the seeded GOT
-- slot, and @BR %r1@ transfers control to a kernel returning 42.
-- Shared with the python triad.
slice11IslandKernel :: [S390xInstr]
slice11IslandKernel =
  [ SLabel "go", SLARL r1 "stub", SLG r1 0 r1, SBR r1
  , SLabel "stub", SLabel "target", SLGHI r2 42, SBR r14
  ]

-- | The constructor pair the ordered-execution check runs: @c1@
-- returns 11, @c2@ returns 22, so the result list pins call order.
-- Shared with the python triad.
slice11CtorKernel :: [S390xInstr]
slice11CtorKernel =
  [ SLabel "c1", SLGHI r2 11, SBR r14
  , SLabel "c2", SLGHI r2 22, SBR r14
  ]

-- | Slice 11 large-TOC caller: an absolute @R_390_GOT64@ slot, an
-- @LGRL20@ load via @R_390_GOT20@ and an @LARL@ via @R_390_GOTENT@,
-- all naming @big_var@, then @BR %r14@. Shared with
-- @--dump-slice11got-good@ and the python triad.
slice11GOTSpec :: RelocSpec
slice11GOTSpec = RelocSpec
  { specText =
      [ 0, 0, 0, 0, 0, 0, 0, 0
      , 0xC4, 0x18, 0x00, 0x00, 0x00, 0x00
      , 0xC0, 0x10, 0x00, 0x00, 0x00, 0x00
      , 0x07, 0xFE
      ]
  , specSyms =
      [ SymSpec "big_kernel" 1 2 1 0 22
      , SymSpec "big_var" 1 1 0 0 0
      ]
  , specRelas =
      [ RelaEntry 0 2 24 0
      , RelaEntry 8 2 58 0
      , RelaEntry 14 2 26 0
      ]
  }

-- | The Slice 11 large-TOC GOT object, or the emission error.
slice11GOTObject :: Either String B.ByteString
slice11GOTObject = emitRelocObject slice11GOTSpec

-- | Slice 11 provider: defines @big_var@ as an 8-aligned absolute
-- symbol the static link resolves. Shared with
-- @--dump-slice11provider-good@ and the python triad.
slice11ProviderSpec :: RelocSpec
slice11ProviderSpec = RelocSpec
  { specText = [0xA7, 0x29, 0x00, 0x2A, 0x07, 0xFE]
  , specSyms =
      [ SymSpec "big_var" 1 1 0xFFF1 0x10000 8
      ]
  , specRelas = []
  }

-- | The Slice 11 provider object, or the emission error.
slice11ProviderObject :: Either String B.ByteString
slice11ProviderObject = emitRelocObject slice11ProviderSpec

gSlice11 :: [Check]
gSlice11 =
  [ ("s11-got20-number", relocNumber RK_GOT20 == 58)
  , ("s11-got64-number", relocNumber RK_GOT64 == 24)
  , ("s11-large-distinct",
      relocNumber RK_GOT20 /= relocNumber RK_GOTENT
      && relocNumber RK_GOT20 /= relocNumber RK_ABS64
      && relocNumber RK_GOT20 /= relocNumber RK_GOT64
      && relocNumber RK_GOT20 /= relocNumber RK_TLS_IEENT
      && relocNumber RK_GOT64 /= relocNumber RK_ABS64
      && relocNumber RK_GOT64 /= relocNumber RK_TLS_IE64
      && relocNumber RK_GOT64 /= relocNumber RK_GOTENT
      && relocNumber RK_GOT64 /= relocNumber RK_JMPSLOT)
  , ("s11-lgrl20-len", instrLen (SLGRL20 r1 "g") == 6)
  , ("s11-got64slot-len", instrLen (SGOT64Slot "g") == 8)
  , ("s11-lgrl20-golden",
      fmap progBytes (loadProc codeBase [SLabel "t", SLGRL20 r1 "t"])
        == Right [0xC4, 0x18, 0x00, 0x00, 0x00, 0x00])
  , ("s11-got64slot-golden",
      fmap progBytes (loadProc codeBase [SGOT64Slot "g", SLabel "g"])
        == Right [0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x08])
  , ("s11-got20-resolve",
      resolveReloc RK_GOT20 0x1000 0x1020
        == Right [0x00, 0x00, 0x00, 0x10])
  , ("s11-got20-max-range",
      got20Range 0 0xFFFFE == Right 0x7FFFF)
  , ("s11-got64-resolve",
      resolveReloc RK_GOT64 0 0x10008
        == Right [0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x08])
  , ("s11-island-shape",
      branchIsland r1 "stub"
        == Right [SLARL r1 "stub", SLG r1 0 r1, SBR r1])
  , ("s11-island-bytes",
      fmap progBytes
        (loadProc codeBase
          [ SLabel "go", SLARL r1 "stub", SLG r1 0 r1, SBR r1
          , SLabel "stub"])
        == Right
          [ 0xC0, 0x10, 0x00, 0x00, 0x00, 0x07
          , 0xE3, 0x10, 0x10, 0x00, 0x00, 0x04
          , 0x07, 0xF1])
  , ("s11-plan-direct",
      needsBranchIsland 0x1000 0x2000 == Right False)
  , ("s11-plan-max-direct",
      needsBranchIsland 0 0xFFFFFFFE == Right False
      && needsBranchIsland 0x100000000 0 == Right False
      && needsBranchIsland 0x100000002 0 == Right True)
  , ("s11-plan-island",
      needsBranchIsland 0 0x100000000 == Right True)
  , ("s11-branch-align-ok",
      checkBranchAlign "LARL/LGRL" 0x10000 == Right ()
      && checkBranchAlign "LARL/LGRL" 0 == Right ())
  , ("s11-island-exec",
      case runEntryARAbs slice11IslandKernel "go" [] []
        (seed64 (codeBase + 14) (codeBase + 14)) of
        Right cpu -> readReg cpu 2 == 42
        Left _ -> False)
  , ("s11-lgrl20-decode",
      case loadProc codeBase
        [SLabel "go", SLGRL20 r1 "go", SBR r14] of
        Right prog -> case entryAddr prog "go" of
          Nothing -> False
          Just entry ->
            decodeAt (progCode prog) entry == Right (MLGRL20 1 0, 6)
        Left _ -> False)
  , ("s11-lgrl20-exec",
      case runEntrySeeded
        [ SLabel "go", SLGRL20 r2 "pool", SBR r14, SLabel "pool"]
        "go" "pool" [0x12, 0x34, 0x56, 0x78, 0x9A, 0xBC, 0xDE, 0xF0] of
        Right cpu -> readReg cpu 2 == 0x123456789ABCDEF0
        Left _ -> False)
  , ("s11-dt-numbers",
      dtInitArray == 25
      && dtInitArrsz == 27
      && dtFiniArray == 26
      && dtFiniArrsz == 28
      && dtNull == 0)
  , ("s11-sht-numbers",
      shtInitArray == 14 && shtFiniArray == 15)
  , ("s11-initarray-golden",
      emitInitArray [0x10000, 0x20000]
        == [ 0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00
           , 0x00, 0x00, 0x00, 0x00, 0x00, 0x02, 0x00, 0x00])
  , ("s11-initarray-ok",
      checkInitArray 16 [0x10000, 0x20000] == Right ()
      && checkInitArray 0 [] == Right ())
  , ("s11-dyn-golden",
      encodeDyn (DynEntry 25 0x30000)
        == [ 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x19
           , 0x00, 0x00, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00])
  , ("s11-dyn-roundtrip",
      decodeDyn (encodeDyn (DynEntry 25 0x30000))
        == Right (DynEntry 25 0x30000)
      && decodeDyn (encodeDyn (DynEntry 0 0)) == Right (DynEntry 0 0)
      && decodeDyn (encodeDyn (DynEntry 27 16)) == Right (DynEntry 27 16))
  , ("s11-dyntable-ok",
      checkDynTable
        (encodeDyn (DynEntry 25 0x30000)
          ++ encodeDyn (DynEntry 27 16)
          ++ encodeDyn (DynEntry 0 0))
        == Right [DynEntry 25 0x30000, DynEntry 27 16, DynEntry 0 0])
  , ("s11-initarray-exec-order",
      case loadProc codeBase slice11CtorKernel of
        Right prog ->
          runInitArray prog ["c1", "c2"] [] 0x8000 2000000
            == Right [11, 22]
          && runInitArray prog ["c2", "c1"] [] 0x8000 2000000
            == Right [22, 11]
        Left _ -> False)
  , ("s11-gotobj-verifies",
      fmap verifyRelocObject slice11GOTObject
        == Right (Right (RelocSummary 22 64 2 3)))
  , ("s11-providerobj-verifies",
      fmap verifyRelocObject slice11ProviderObject
        == Right (Right (RelocSummary 6 64 1 0)))
  , ("s11-got-link",
      case (slice11GOTObject, slice11ProviderObject) of
        (Right got, Right provider) ->
          linkRelocObjects [got, provider]
            == Right (LinkSummary 2 2 3 0 3)
        _ -> False)
  , ("neg-s11-got20-odd",
      resolveReloc RK_GOT20 0x1000 0x1001
        `failsWith` "misaligned GOT20")
  , ("neg-s11-got20-range",
      got20Range 0 0x200000 `failsWith` "out of range"
      && resolveReloc RK_GOT20 0 0x200000 `failsWith` "out of range")
  , ("neg-s11-got20-addend",
      checkRelaAddend (relocNumber RK_GOT20) 3
        `failsWith` "invalid relocation addend")
  , ("neg-s11-got64-misaligned",
      resolveReloc RK_GOT64 0 0x10001 `failsWith` "misaligned GOT64")
  , ("neg-s11-pc32-without-island",
      resolveReloc RK_PC32DBL 0 0x100000000 `failsWith` "out of range")
  , ("neg-s11-branch-align",
      checkBranchAlign "LARL/LGRL" 0x10001 `failsWith` "odd"
      && needsBranchIsland 0x10000 0x10001 `failsWith` "odd")
  , ("neg-s11-island-clobber",
      branchIsland regLink "s" `failsWith` "link register"
      && branchIsland regSP "s" `failsWith` "stack pointer")
  , ("neg-s11-lgrl20-badreg",
      encodeInstr (SLGRL20 (Reg 16) "g") == Nothing)
  , ("neg-s11-dyn-trunc",
      checkDynTable (replicate 15 0) `failsWith` "truncated dynamic tag table"
      && decodeDyn (replicate 10 0) `failsWith` "truncated dynamic tag table"
      && checkDynTable (replicate 17 0)
        `failsWith` "truncated dynamic tag table")
  , ("neg-s11-initarrsz-remainder",
      checkInitArray 20 [0x10000, 0x20000]
        `failsWith` "entry count mismatch")
  , ("neg-s11-ctor-unknown",
      case loadProc codeBase slice11CtorKernel of
        Right prog ->
          runInitArray prog ["nope"] [] 0x8000 2000000
            `failsWith` "unknown constructor"
        Left _ -> False)
  ]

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

-- | Write the canonical PLT\/GOT dispatch object for the python triad.
dumpPltGood :: FilePath -> IO Bool
dumpPltGood path = case pltGoodObject of
  Left err -> do
    hPutStrLn stderr ("dump-plt-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical caller object for the python triad.
dumpCallerGood :: FilePath -> IO Bool
dumpCallerGood path = case callerGoodObject of
  Left err -> do
    hPutStrLn stderr ("dump-caller-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical callee object for the python triad.
dumpCalleeGood :: FilePath -> IO Bool
dumpCalleeGood path = case calleeGoodObject of
  Left err -> do
    hPutStrLn stderr ("dump-callee-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical @.got.plt@ lazy-binding object for the
-- python triad.
dumpGotpltGood :: FilePath -> IO Bool
dumpGotpltGood path = case gotpltGoodObject of
  Left err -> do
    hPutStrLn stderr ("dump-gotplt-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical Slice 9 vector object for the python triad.
dumpSlice9VecGood :: FilePath -> IO Bool
dumpSlice9VecGood path = case slice9VecObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice9vec-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical Slice 10 GD\/LD caller object for the python
-- triad.
dumpSlice10CallerGood :: FilePath -> IO Bool
dumpSlice10CallerGood path = case slice10CallerObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice10caller-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical Slice 10 provider object for the python triad.
dumpSlice10ProviderGood :: FilePath -> IO Bool
dumpSlice10ProviderGood path = case slice10ProviderObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice10provider-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical Slice 11 large-TOC GOT object for the python
-- triad.
dumpSlice11GotGood :: FilePath -> IO Bool
dumpSlice11GotGood path = case slice11GOTObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice11got-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Write the canonical Slice 11 provider object for the python triad.
dumpSlice11ProviderGood :: FilePath -> IO Bool
dumpSlice11ProviderGood path = case slice11ProviderObject of
  Left err -> do
    hPutStrLn stderr ("dump-slice11provider-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

-- | Link two object files on stdout: @LINK-OK@ with the summary, or
-- @LINK-REJECT@ with the first linker complaint. Never crashes:
-- unreadable files classify as rejects.
linkFiles :: FilePath -> FilePath -> IO ()
linkFiles a b = go `catch` readReject
  where
    go = do
      x <- B.readFile a
      y <- B.readFile b
      case linkRelocObjects [x, y] of
        Right s -> putStrLn ("LINK-OK " ++ a ++ " " ++ b
          ++ " units=" ++ show (linkUnits s)
          ++ " defined=" ++ show (linkDefined s)
          ++ " resolved=" ++ show (linkResolved s)
          ++ " plt=" ++ show (linkPltRefs s)
          ++ " got=" ++ show (linkGotRefs s))
        Left err -> putStrLn ("LINK-REJECT " ++ a ++ " " ++ b ++ ": " ++ err)
    readReject :: IOException -> IO ()
    readReject _ = putStrLn ("LINK-REJECT " ++ a ++ " " ++ b ++ ": unreadable file")

allChecks :: [Check]
allChecks = gRelocNumbers ++ gAtomic ++ gTLS ++ gVector
  ++ gBranch ++ gDwarf ++ gElfReloc
  ++ gFPReg ++ gFrame ++ gDispatch
  ++ gExtInt ++ gLink ++ gMultiFde
  ++ gVec6 ++ gCasPlt
  ++ gTlsAr ++ gCond ++ gPool
  ++ gSlice8
  ++ gSlice9
  ++ gSlice10
  ++ gSlice11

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
    ("--dump-plt-good" : path : _) -> do
      ok <- dumpPltGood path
      if ok then return () else exitFailure
    ("--dump-caller-good" : path : _) -> do
      ok <- dumpCallerGood path
      if ok then return () else exitFailure
    ("--dump-callee-good" : path : _) -> do
      ok <- dumpCalleeGood path
      if ok then return () else exitFailure
    ("--dump-gotplt-good" : path : _) -> do
      ok <- dumpGotpltGood path
      if ok then return () else exitFailure
    ("--dump-extfn-good" : path : _) -> do
      ok <- dumpExtFnGood path
      if ok then return () else exitFailure
    ("--dump-tlsie64-good" : path : _) -> do
      ok <- dumpTlsie64Good path
      if ok then return () else exitFailure
    ("--dump-tlsext-good" : path : _) -> do
      ok <- dumpTlsextGood path
      if ok then return () else exitFailure
    ("--dump-pool-good" : path : _) -> do
      ok <- dumpPoolGood path
      if ok then return () else exitFailure
    ("--dump-slice8caller-good" : path : _) -> do
      ok <- dumpSlice8CallerGood path
      if ok then return () else exitFailure
    ("--dump-slice8plt-good" : path : _) -> do
      ok <- dumpSlice8PltGood path
      if ok then return () else exitFailure
    ("--dump-slice8tls-good" : path : _) -> do
      ok <- dumpSlice8TlsGood path
      if ok then return () else exitFailure
    ("--dump-slice9vec-good" : path : _) -> do
      ok <- dumpSlice9VecGood path
      if ok then return () else exitFailure
    ("--dump-slice10caller-good" : path : _) -> do
      ok <- dumpSlice10CallerGood path
      if ok then return () else exitFailure
    ("--dump-slice10provider-good" : path : _) -> do
      ok <- dumpSlice10ProviderGood path
      if ok then return () else exitFailure
    ("--dump-slice11got-good" : path : _) -> do
      ok <- dumpSlice11GotGood path
      if ok then return () else exitFailure
    ("--dump-slice11provider-good" : path : _) -> do
      ok <- dumpSlice11ProviderGood path
      if ok then return () else exitFailure
    ("--link" : a : b : _) -> linkFiles a b
    _ -> if any ("--" `isPrefixOf`) args
      then do
        hPutStrLn stderr "unknown flag (only --dump-good/--dump-tls-good/--dump-plt-good/--dump-caller-good/--dump-callee-good/--dump-gotplt-good/--dump-extfn-good/--dump-tlsie64-good/--dump-tlsext-good/--dump-pool-good/--dump-slice8caller-good/--dump-slice8plt-good/--dump-slice8tls-good/--dump-slice9vec-good/--dump-slice10caller-good/--dump-slice10provider-good/--dump-slice11got-good/--dump-slice11provider-good/--link are supported)"
        exitFailure
      else case args of
        [] -> do
          ok <- runSuite
          if ok then return () else exitFailure
        files -> mapM_ classifyFile files
