-- SPDX-License-Identifier: Apache-2.0
-- | Strict self-check for 'AArch64NcgJumpTable': exact short-branch and
-- switch-sequence goldens, valid boundary inputs, trampoline
-- relaxation, @LC_DATA_IN_CODE@ versus @.rodata@ separation, simulated
-- execution, and fail-closed refusal vectors, plus a canonical word blob
-- container with @VERIFY-OK@\/@VERIFY-REJECT@ file verdicts.
--
-- With no arguments the suite runs and prints @P\/T checks passed@,
-- exiting 0 only when every check passes. @--dump-good PATH@ writes the
-- canonical good blob; with a single file path the blob is verified and
-- the verdict printed (exit 0 either way).
--
-- The short-branch contract composes with 'AArch64NcgReloc': relaxation
-- trampolines reuse 'AArch64NcgReloc.encBranch', and the jump-sequence
-- base reuses 'AArch64NcgReloc.encAdr'\/'AArch64NcgReloc.encAdrp'.
--
-- See Note [AArch64 NCG jump tables] in AArch64NcgJumpTable.
-- See Note [AArch64 NCG short-branch relaxation] in AArch64NcgJumpTable.
-- See Note [AArch64 NCG data in code] in AArch64NcgJumpTable.
module Main (main) where

import qualified Data.ByteString as B
import AArch64NcgJumpTable
import qualified AArch64NcgReloc as Reloc
import Data.Either (isLeft)
import Data.Word (Word8, Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p + 1, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

okFails :: Counts -> String -> Either String a -> IO Counts
okFails ref name r = do
  if isLeft r
    then return (bump ref True)
    else do
      hPutStrLn stderr ("FAIL (expected failure): " ++ name)
      return (bump ref False)

expectRight :: Counts -> String -> Either String a -> IO (Counts, a)
expectRight ref name r =
  case r of
    Right a -> return (bump ref True, a)
    Left e -> do
      hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
      exitFailure

-- ------------------------------------------------------------ fixtures

-- | Canonical text address, table address (+64, inside the @ADR@ span),
-- and default-block address.
goodPlace :: Word64
goodPlace = 0x100000000

goodTable :: Word64
goodTable = 0x100000040

goodDefault :: Word64
goodDefault = 0x100000800

-- | Canonical dispatch registers: base @x16@, index @x0@, temp @x2@.
goodRegs :: JumpRegs
goodRegs = JumpRegs 16 0 2

-- | Canonical dense arms: keys 0..3, targets @table+0x100@..@table+0x400@.
goodArms :: [JumpArm]
goodArms =
  [ JumpArm 0 (goodTable + 0x100)
  , JumpArm 1 (goodTable + 0x200)
  , JumpArm 2 (goodTable + 0x300)
  , JumpArm 3 (goodTable + 0x400)
  ]

-- | Canonical dispatch sequence (ADR base, six words).
goodSeq :: Either String [Word32]
goodSeq = emitJumpSeq goodRegs goodPlace goodTable goodArms goodDefault

-- | Canonical words: nine short-branch\/switch goldens plus the six
-- dispatch-sequence words.
goodWords :: Either String [Word32]
goodWords = do
  cb1 <- encCb True False 0 8
  cb2 <- encCb False True 1 12
  tb1 <- encTb False False 2 5 16
  tb2 <- encTb True True 3 40 (-32)
  cmp <- encCmpWImm 4 7
  bhi <- encBCond condHi 20
  ldrsw <- encLdrswReg 5 6 7
  add <- encAddReg 8 9 10
  br <- encBr 11
  seqWords <- goodSeq
  Right ([cb1, cb2, tb1, tb2, cmp, bhi, ldrsw, add, br] ++ seqWords)

-- | Canonical table offsets for 'goodArms'.
goodOffsets :: Either String [Word32]
goodOffsets = encodeJumpOffsets goodTable goodArms

-- | Canonical @data_in_code_entry@: table span at offset 64, length 16,
-- kind @DICE_KIND_DATA@.
goodDice :: DiceEntry
goodDice = DiceEntry 64 16 diceKindData

goodDiceBytes :: B.ByteString
goodDiceBytes =
  B.pack [0x40, 0x00, 0x00, 0x00, 0x10, 0x00, 0x01, 0x00]

-- | The Apple toolchain's own @.data_region jt32@ entry (offset 12,
-- length 8, kind 4), parsed from @otool -l@ on @clang -arch arm64@
-- output: same 8-byte shape, a kind the NCG never claims.
toolchainJt32Bytes :: B.ByteString
toolchainJt32Bytes =
  B.pack [0x0C, 0x00, 0x00, 0x00, 0x08, 0x00, 0x04, 0x00]

-- | Replace the byte at an index (negative-test mutations).
mutateByte :: B.ByteString -> Int -> Word8 -> B.ByteString
mutateByte bs idx byte =
  B.concat [B.take idx bs, B.singleton byte, B.drop (idx + 1) bs]

-- ------------------------------------------------------------ suite

runSuite :: IO ()
runSuite = do
  let ref0 = (0, 0) :: Counts
  -- Regression: exact words, re-derived from the ARM ARM field layout
  -- and pinned against the Apple toolchain disassembly.
  (ref1, wCb1) <- expectRight ref0 "reg-cbz-x0" (encCb True False 0 8)
  ref2 <- ok ref1 "reg-cbz-x0-word" (wCb1 == 0xB4000040)
  (ref3, wCb2) <- expectRight ref2 "reg-cbnz-w1" (encCb False True 1 12)
  ref4 <- ok ref3 "reg-cbnz-w1-word" (wCb2 == 0x35000061)
  (ref5, wTb1) <- expectRight ref4 "reg-tbz-w2" (encTb False False 2 5 16)
  ref6 <- ok ref5 "reg-tbz-w2-word" (wTb1 == 0x36280082)
  (ref7, wTb2) <- expectRight ref6 "reg-tbnz-x3" (encTb True True 3 40 (-32))
  ref8 <- ok ref7 "reg-tbnz-x3-word" (wTb2 == 0xB747FF03)
  (ref9, wCmp) <- expectRight ref8 "reg-cmp" (encCmpWImm 4 7)
  ref10 <- ok ref9 "reg-cmp-word" (wCmp == 0x71001C9F)
  (ref11, wBhi) <- expectRight ref10 "reg-bhi" (encBCond condHi 20)
  ref12 <- ok ref11 "reg-bhi-word" (wBhi == 0x540000A8)
  (ref13, wLdrsw) <- expectRight ref12 "reg-ldrsw" (encLdrswReg 5 6 7)
  ref14 <- ok ref13 "reg-ldrsw-word" (wLdrsw == 0xB8A778C5)
  (ref15, wAdd) <- expectRight ref14 "reg-add" (encAddReg 8 9 10)
  ref16 <- ok ref15 "reg-add-word" (wAdd == 0x8B0A0128)
  (ref17, wBr) <- expectRight ref16 "reg-br" (encBr 11)
  ref18 <- ok ref17 "reg-br-word" (wBr == 0xD61F0160)
  (ref19, seqWords) <- expectRight ref18 "reg-seq" goodSeq
  ref20 <- ok ref19 "reg-seq-words" (seqWords == [0x10000210, 0x7100101F, 0x54003FC8, 0xB8A07A02, 0x8B020202, 0xD61F0040])
  ref21 <- ok ref20 "reg-seq-len" (length seqWords == jumpSeqLen True)
  (ref22, wRelaxSkip) <- expectRight ref21 "reg-relax-skip" (encCb True True 0 8)
  ref23 <- ok ref22 "reg-relax-skip-word" (wRelaxSkip == 0xB5000040)
  (ref24, wRelaxFar) <- expectRight ref23 "reg-relax-far" (Reloc.encBranch False 0x1FFFFC)
  ref25 <- ok ref24 "reg-relax-far-word" (wRelaxFar == 0x1407FFFF)
  (ref26, relaxed) <- expectRight ref25 "reg-relax-cbz" (relaxCb True False 0 0x200000)
  ref27 <- ok ref26 "reg-relax-cbz-words" (relaxed == [0xB5000040, 0x1407FFFF])
  ref28 <- ok ref27 "reg-dice-bytes" (encodeDiceEntry goodDice == goodDiceBytes)
  (ref29, dice) <- expectRight ref28 "reg-dice-parse" (decodeDiceEntry goodDiceBytes)
  ref30 <- ok ref29 "reg-dice-facts" (dice == goodDice)
  (ref31, jt32) <- expectRight ref30 "reg-jt32-parse" (decodeDiceEntry toolchainJt32Bytes)
  ref32 <- ok ref31 "reg-jt32-facts" (jt32 == DiceEntry 12 8 4)
  ref33 <- ok ref32 "reg-dice-kind" (diceKindData == 1)
  ref34 <- ok ref33 "reg-const-secs" (jtConstSec JTMachO == "__const" && jtConstSec JTElf64 == ".rodata")
  ref35 <- ok ref34 "reg-const-seg" (jtConstSeg JTMachO == Just "__TEXT" && jtConstSeg JTElf64 == Nothing)
  -- Positive (+): valid boundary inputs and differential links.
  (ref36, wCbHi) <- expectRight ref35 "pos-cbz-hi" (encCb True True 30 8)
  ref37 <- ok ref36 "pos-cbz-hi-word" (wCbHi == 0xB500005E)
  (ref38, wCbMax) <- expectRight ref37 "pos-cbz-max" (encCb True False 0 1048572)
  ref39 <- ok ref38 "pos-cbz-max-word" (wCbMax == 0xB47FFFE0)
  (ref40, wCbMin) <- expectRight ref39 "pos-cbz-min" (encCb False False 0 (-1048576))
  ref41 <- ok ref40 "pos-cbz-min-word" (wCbMin == 0x34800000)
  (ref42, wTbMax) <- expectRight ref41 "pos-tbz-max" (encTb False False 2 5 32764)
  ref43 <- ok ref42 "pos-tbz-max-shape" (wTbMax == 0x362BFFE2)
  (ref44, wTbMin) <- expectRight ref43 "pos-tbz-min" (encTb True True 3 40 (-32768))
  ref45 <- ok ref44 "pos-tbz-min-shape" (wTbMin == 0xB7440003)
  (ref46, wInv) <- expectRight ref45 "pos-invert-hi" (invertCond condHi)
  ref47 <- ok ref46 "pos-invert-hi-word" (wInv == condLs)
  (ref48, wInv2) <- expectRight ref47 "pos-invert-eq" (invertCond condEq)
  ref49 <- ok ref48 "pos-invert-eq-word" (wInv2 == condNe)
  ref50 <- ok ref49 "pos-relax-inrange" (relaxCb True False 0 8 == Right [0xB4000040])
  ref51 <- ok ref50 "pos-relax-tb-inrange" (relaxTb False False 2 5 16 == Right [0x36280082])
  ref52 <- ok ref51 "pos-needs-relax" (cbNeedsRelax 0x200000 && not (cbNeedsRelax 8))
  ref53 <- ok ref52 "pos-needs-relax-tb" (tbNeedsRelax 0x10000 && not (tbNeedsRelax 16))
  (ref54, offsets) <- expectRight ref53 "pos-offsets" goodOffsets
  ref55 <- ok ref54 "pos-offsets-words" (offsets == [0x100, 0x200, 0x300, 0x400])
  ref56 <- ok ref55 "pos-table-roundtrip" (decodeJumpTableBytes (encodeJumpTableBytes offsets) == Right offsets)
  (ref57, simHit) <- expectRight ref56 "pos-sim-hit" (simulateJump goodTable offsets 2 goodDefault)
  ref58 <- ok ref57 "pos-sim-hit-addr" (simHit == goodTable + 0x300)
  (ref59, simMiss) <- expectRight ref58 "pos-sim-miss" (simulateJump goodTable offsets 9 goodDefault)
  ref60 <- ok ref59 "pos-sim-miss-default" (simMiss == goodDefault)
  (ref61, simNeg) <- expectRight ref60 "pos-sim-neg" (simulateJump goodTable offsets (-1) goodDefault)
  ref62 <- ok ref61 "pos-sim-neg-default" (simNeg == goodDefault)
  ref63 <- ok ref62 "pos-adr-base" (baseFitsAdr goodPlace goodTable)
  ref64 <- ok ref63 "pos-adrp-base" (not (baseFitsAdr goodPlace 0x102000000))
  (ref65, farSeq) <- expectRight ref64 "pos-adrp-seq" (emitJumpSeq goodRegs goodPlace 0x102000000 goodArms goodDefault)
  ref66 <- ok ref65 "pos-adrp-seq-len" (length farSeq == jumpSeqLen False)
  ref67 <- ok ref66 "pos-adrp-seq-words" (take 2 farSeq == [0x90010010, 0x91000210])
  ref68 <- ok ref67 "pos-placement-macho-text" (checkTablePlacement JTMachO True False True == Right ())
  ref69 <- ok ref68 "pos-placement-macho-const" (checkTablePlacement JTMachO False False True == Right ())
  ref70 <- ok ref69 "pos-placement-elf-rodata" (checkTablePlacement JTElf64 False False False == Right ())
  ref71 <- ok ref70 "pos-dice-kind-ok" (checkDiceKind 1 == Right 1)
  (ref72, gw) <- expectRight ref71 "pos-good-words" goodWords
  ref73 <- ok ref72 "pos-blob-roundtrip" (verifyJtBlob (encodeJtBlob gw) == Right gw)
  ref74 <- ok ref73 "pos-blob-deterministic" (encodeJtBlob gw == encodeJtBlob gw)
  -- Negative (-): refusal and adversarial inputs.
  ref75 <- okFails ref74 "neg-tb-bit-64" (encTb True True 0 64 8)
  ref76 <- okFails ref75 "neg-tb-bit-32-sf0" (encTb False False 0 32 8)
  ref77 <- okFails ref76 "neg-tb-sf-mismatch" (encTb True True 2 5 8)
  ref78 <- okFails ref77 "neg-cbz-overflow" (encCb True False 0 0x200000)
  ref79 <- okFails ref78 "neg-cbnz-overflow" (encCb False True 1 (-0x200000))
  ref80 <- okFails ref79 "neg-tbz-overflow" (encTb False False 2 5 0x10000)
  ref81 <- okFails ref80 "neg-tbnz-overflow" (encTb True True 3 40 (-0x10000))
  ref82 <- okFails ref81 "neg-relax-tb-bit" (relaxTb True False 2 64 8)
  ref83 <- okFails ref82 "neg-relax-cb-veneer" (relaxCb True False 0 0x10000000)
  ref84 <- okFails ref83 "neg-relax-tb-veneer" (relaxTb False False 2 5 0x10000000)
  ref85 <- okFails ref84 "neg-arms-empty" (checkJumpArms [])
  ref86 <- okFails ref85 "neg-arms-unsorted" (checkJumpArms [JumpArm 1 0, JumpArm 0 0])
  ref87 <- okFails ref86 "neg-arms-gapped" (checkJumpArms [JumpArm 0 0, JumpArm 2 0])
  ref88 <- okFails ref87 "neg-arms-dup" (checkJumpArms [JumpArm 0 0, JumpArm 0 0])
  ref89 <- okFails ref88 "neg-arms-huge" (checkJumpArms (map (\k -> JumpArm k 0) [0 .. 4095]))
  ref90 <- okFails ref89 "neg-table-unaligned" (encodeJumpOffsets 0x100000041 goodArms)
  ref91 <- okFails ref90 "neg-offset-overflow" (encodeJumpOffsets goodTable [JumpArm 0 (goodTable + 0x80000000)])
  ref92 <- okFails ref91 "neg-table-bytes-empty" (decodeJumpTableBytes B.empty)
  ref93 <- okFails ref92 "neg-table-bytes-trunc" (decodeJumpTableBytes (B.pack [0, 0, 0]))
  ref94 <- okFails ref93 "neg-dice-truncated" (decodeDiceEntry (B.take 7 goodDiceBytes))
  ref95 <- okFails ref94 "neg-dice-trailing" (decodeDiceEntry (B.snoc goodDiceBytes 0))
  ref96 <- okFails ref95 "neg-dice-kind-jt32" (checkDiceKind 4)
  ref97 <- okFails ref96 "neg-dice-kind-unknown" (decodeDiceEntry (mutateByte goodDiceBytes 7 42))
  ref98 <- okFails ref97 "neg-dice-kind-check-unknown" (checkDiceKind 42)
  ref99 <- okFails ref98 "neg-placement-macho-text" (checkTablePlacement JTMachO True False False)
  ref100 <- okFails ref99 "neg-placement-macho-wx" (checkTablePlacement JTMachO True True False)
  ref101 <- okFails ref100 "neg-placement-elf-text" (checkTablePlacement JTElf64 True False False)
  ref102 <- okFails ref101 "neg-placement-elf-wx" (checkTablePlacement JTElf64 True True False)
  ref103 <- okFails ref102 "neg-cmp-zero" (encCmpWImm 0 0)
  ref104 <- okFails ref103 "neg-cmp-huge" (encCmpWImm 0 4096)
  ref105 <- okFails ref104 "neg-cmp-sp" (encCmpWImm 31 4)
  ref106 <- okFails ref105 "neg-ldrsw-31" (encLdrswReg 31 6 7)
  ref107 <- okFails ref106 "neg-add-31" (encAddReg 8 31 10)
  ref108 <- okFails ref107 "neg-br-31" (encBr 31)
  ref109 <- okFails ref108 "neg-cond-nv" (encBCond 15 8)
  ref110 <- okFails ref109 "neg-invert-nv" (invertCond 15)
  ref111 <- okFails ref110 "neg-regs-dup" (checkJumpRegs (JumpRegs 1 1 2))
  ref112 <- okFails ref111 "neg-regs-31" (checkJumpRegs (JumpRegs 16 0 31))
  ref113 <- okFails ref112 "neg-default-far" (emitJumpSeq goodRegs goodPlace goodTable goodArms (goodPlace + 0x200000))
  ref114 <- okFails ref113 "neg-sim-empty" (simulateJump goodTable [] 0 goodDefault)
  ref115 <- okFails ref114 "neg-blob-truncated" (verifyJtBlob (B.take 10 (encodeJtBlob gw)))
  ref116 <- okFails ref115 "neg-blob-magic" (verifyJtBlob (B.pack [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]))
  ref117 <- okFails ref116 "neg-blob-trailing" (verifyJtBlob (B.snoc (encodeJtBlob gw) 0))
  let (passed, failed) = ref117
      total = passed + failed
  putStrLn (show passed ++ "/" ++ show total ++ " checks passed")
  if failed == 0 then return () else exitFailure

-- ------------------------------------------------------------ CLI

doDump :: String -> IO ()
doDump path =
  case goodWords of
    Right gw -> B.writeFile path (encodeJtBlob gw)
    Left e -> do
      hPutStrLn stderr ("FAIL: good-words: " ++ e)
      exitFailure

doVerify :: String -> IO ()
doVerify path = do
  bs <- B.readFile path
  case verifyJtBlob bs of
    Right ws -> putStrLn ("VERIFY-OK words=" ++ show (length ws))
    Left e -> putStrLn ("VERIFY-REJECT " ++ e)

usageFail :: IO ()
usageFail = do
  hPutStrLn stderr "usage: AArch64NcgSlice4Check [--dump-good PATH | PATH]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  if null args
    then runSuite
    else
      if args == ["--help"]
        then putStrLn "usage: AArch64NcgSlice4Check [--dump-good PATH | PATH]"
        else
          if take 1 args == ["--dump-good"] && length args == 2
            then doDump (concat (drop 1 args))
            else
              if length args == 1
                then doVerify (concat args)
                else usageFail
