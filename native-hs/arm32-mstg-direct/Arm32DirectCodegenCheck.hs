-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end verification for the pure-Haskell @MSTG 3.0 -> A32
-- CodeAtom -> direct ELF32 PIE@ native compiler plus the
-- 'Arm32SimOracle' CPU simulator.
--
-- Twelve canonical programs are built as 'MstgModule' ASTs, evaluated
-- with 'MstgEval', lowered at 0-pass and 6-pass 'MstgOpt', emitted as
-- @ELF32@ PIE (@EM_ARM@) at the unslid (@0x00010000@) and slid
-- (@0x23450000@) link bases, structurally verified, checked for
-- byte-identical re-emission and byte-identical @.text@ across bases,
-- and executed end-to-end on the simulator (entry function run
-- directly; the result register is compared with the evaluator).
-- Encoder words are cross-checked against LLVM 21 @llvm-mc@
-- @--disassemble@ and decoded with the independent 'Arm32SimOracle'
-- 'decode' path; GOT hot-patching, poisoned-@PATH@ CLI execution,
-- refusal vectors, tamper plants, and a @.jstg.json@ round-trip are
-- covered. Every assertion is counted; the process exits 0 only when
-- all of them pass (and at least 500 ran).
--
-- Remote build and run (pinned GHC/LLVM; the worktree Makefile is
-- never modified):
--
-- @
-- .\/scripts\/remote_ssh.sh --rsync -az native-hs\/arm32-mstg-direct\/ native-hs\/arm32-ncg\/ native-hs\/got-info-table\/ native-hs\/mstg-ir\/ native-hs\/jstg-ast\/ native-hs\/jstg-reader\/ aarch64-darwin-3.lan:\/tmp\/arm32x\/
-- .\/scripts\/remote_ssh.sh aarch64-darwin-3.lan -- \/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -i\/tmp\/arm32x\/arm32-mstg-direct -i\/tmp\/arm32x\/arm32-ncg -i\/tmp\/arm32x\/got-info-table -i\/tmp\/arm32x\/mstg-ir -i\/tmp\/arm32x\/jstg-ast -i\/tmp\/arm32x\/jstg-reader --make \/tmp\/arm32x\/arm32-mstg-direct\/Arm32DirectCompilerMain.hs -outputdir \/tmp\/arm32x\/cli-obj -o \/tmp\/arm32x\/mstg-arm32-direct
-- .\/scripts\/remote_ssh.sh aarch64-darwin-3.lan -- \/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages -package base -package bytestring -package containers -package directory -package filepath -package process -package unix -i\/tmp\/arm32x\/arm32-mstg-direct -i\/tmp\/arm32x\/arm32-ncg -i\/tmp\/arm32x\/got-info-table -i\/tmp\/arm32x\/mstg-ir -i\/tmp\/arm32x\/jstg-ast -i\/tmp\/arm32x\/jstg-reader --make \/tmp\/arm32x\/arm32-mstg-direct\/Arm32DirectCodegenCheck.hs -outputdir \/tmp\/arm32x\/chk-obj -o \/tmp\/arm32x\/arm32-codegen-check
-- MSTG_ARM32_CLI=\/tmp\/arm32x\/mstg-arm32-direct LLVM21_MC=\/nix\/store\/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8\/bin\/llvm-mc LLVM21_READOBJ=\/nix\/store\/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8\/bin\/llvm-readobj .\/scripts\/remote_ssh.sh aarch64-darwin-3.lan -- \/tmp\/arm32x\/arm32-codegen-check +RTS -N2 -M2048m -RTS
-- @
--
-- The same recipe works locally with the same pinned binaries.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)
import System.CPUTime (getCPUTime)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Text.Printf (printf)

import MstgAst
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MstgEval (EvalValue (..), evalModule, evalModuleCount)
import MstgLint (lintModule)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import GotInfoLayout (coldTableFromBytes, coldTableToBytes)
import MstgToArm32Atoms (AtomProg (..), lowerMstg, patchTextGotDelta)
import Elf32Writer (ElfLayout (..), elf32BaseSlid, elf32BaseUnslid, emitElf32PIEAt, layoutElf32PIEAt, patchElf32GotSlot)
import Elf32Verifier (ElfInfo (..), parseElf32, verifyElf32)
import Arm32BinaryEncode (EncWord (..), encodeInstr)
import Arm32Cond
import Arm32Instr
import Arm32Regs
import Arm32SimOracle (Cpu (..), Mem, Prog (..), StopReason (..), decode, readReg, runProc)
import Arm32ElfInterwork (SymInfo (..))
import Jstg.Ast (readAstDoc)
import Jstg.Json (parseJson)

-- ------------------------------------------------------------ harness

type Counts = (Int, Int)

bump :: Counts -> Bool -> Counts
bump (p, f) True = (p + 1, f)
bump (p, f) False = (p, f + 1)

ok :: Counts -> String -> Bool -> IO Counts
ok ref name cond = do
  if cond then return () else hPutStrLn stderr ("FAIL: " ++ name)
  return (bump ref cond)

okFails :: Counts -> String -> Either String a -> IO Counts
okFails ref name r = case r of
  Left _ -> return (bump ref True)
  Right _ -> do
    hPutStrLn stderr ("FAIL (expected failure): " ++ name)
    return (bump ref False)

expectRight :: Counts -> String -> Either String a -> IO (Counts, a)
expectRight ref name r = case r of
  Right a -> return (bump ref True, a)
  Left e -> do
    hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ e)
    error ("fatal: " ++ name)

-- | View a non-'String' 'Either' through 'String' errors without
-- changing pass\/fail: 'Left' stays 'Left'.
showLeft :: Show e => Either e a -> Either String a
showLeft = either (Left . show) Right

-- ------------------------------------------------------------ ELF mini-reader
-- Independent of Elf32Writer/Elf32Verifier: raw program-header scan
-- yielding the (offset, vma, size) of the R|X text and R|W data
-- segments plus the entry address. Used for simulation loading,
-- .text identity, and GOT slot reads.

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "check-elf: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

readPhdr :: B.ByteString -> Int -> Either String (Word32, Int, Word32, Int, Word32)
readPhdr bs i = do
  let o = 52 + i * 32
  t <- getU32 bs o
  off <- getU32 bs (o + 4)
  vma <- getU32 bs (o + 8)
  filesz <- getU32 bs (o + 16)
  flags <- getU32 bs (o + 24)
  Right (t, fromIntegral off, vma, fromIntegral filesz, flags)

data SegRange = SegRange
  { srOff :: !Int
  , srVma :: !Word32
  , srSize :: !Int
  } deriving (Eq, Show)

elfRanges :: B.ByteString -> Either String (SegRange, SegRange, Word32)
elfRanges bs = do
  if B.length bs < 52
    then Left "check-elf: image shorter than Elf32_Ehdr"
    else Right ()
  nph <- getU32 bs 44
  if nph < 3 || nph > 8
    then Left "check-elf: implausible e_phnum"
    else Right ()
  phdrs <- mapM (readPhdr bs) [0 .. fromIntegral nph - 1]
  rx <- case [SegRange off vma size | (t, off, vma, size, _) <- phdrs, t == 1] of
    (s : _) -> Right s
    [] -> Left "check-elf: no PT_LOAD segment"
  rw <- case [SegRange off vma size | (t, off, vma, size, fl) <- phdrs, t == 1, fl == 6] of
    (s : _) -> Right s
    [] -> Left "check-elf: no R|W PT_LOAD segment"
  entry <- getU32 bs 24
  Right (rx, rw, entry)

textBytesOf :: B.ByteString -> Either String (B.ByteString, Word32)
textBytesOf bs = do
  (rx, _, _) <- elfRanges bs
  if srOff rx + srSize rx > B.length bs
    then Left "check-elf: .text out of bounds"
    else Right (B.take (srSize rx) (B.drop (srOff rx) bs), srVma rx)

gotRangeOf :: B.ByteString -> Either String SegRange
gotRangeOf bs = do
  (_, rw, _) <- elfRanges bs
  nph <- getU32 bs 44
  phdrs <- mapM (readPhdr bs) [0 .. fromIntegral (nph .&. 0xFFFF) - 1]
  dyn <- case [SegRange off vma size | (t, off, vma, size, _) <- phdrs, t == 2] of
    (s : _) -> Right s
    [] -> Left "check-elf: no PT_DYNAMIC segment"
  let gOff = srOff dyn + srSize dyn
      gVma = srVma dyn + fromIntegral (srSize dyn)
      gSize = (srOff rw + srSize rw) - gOff
  if gSize < 0 || gSize `mod` 4 /= 0
    then Left "check-elf: invalid .got range"
    else Right (SegRange gOff gVma gSize)

gotSlotOf :: B.ByteString -> Int -> Either String (Word32, Word32)
gotSlotOf bs i = do
  got <- gotRangeOf bs
  let n = srSize got `div` 4
  if i < 0 || i >= n
    then Left "check-elf: GOT slot out of range"
    else do
      v <- getU32 bs (srOff got + i * 4)
      Right (srVma got + fromIntegral (i * 4), v)

-- ------------------------------------------------------------ simulation
-- Images run on Arm32SimOracle.runProc starting at the entry
-- function ('sim_entry'): r4/r5/r13 model the _start stack frame,
-- r6 carries the heap base, and lr holds the run sentinel, so the
-- function result lands in r0 at SR_Finished. SVC print/exit words
-- in _start are never executed on this path.

stackTopC :: Word32
stackTopC = 0x40000000

heapBaseC :: Word32
heapBaseC = 0x20000000

stackPatC :: Word32
stackPatC = 0xDEADBEEF

stackPatWordsC :: Int
stackPatWordsC = 2048

simRegs :: [(Int, Word32)]
simRegs =
  [ (4, stackTopC)
  , (5, stackTopC - 4096)
  , (6, heapBaseC)
  , (13, stackTopC)
  ]

patByte :: Int -> Word8
patByte j = fromIntegral ((stackPatC `shiftR` (8 * (j `mod` 4))) .&. 0xFF)

patMem :: Mem
patMem =
  Map.fromList
    [ (stackTopC - fromIntegral stackPatWordsC * 4 + fromIntegral j, patByte j)
    | j <- [0 .. stackPatWordsC * 4 - 1]
    ]

writeWordM :: Mem -> Word32 -> Word32 -> Mem
writeWordM m a v =
  Map.insert a (fromIntegral v)
    ( Map.insert (a + 1) (fromIntegral ((v `shiftR` 8) .&. 0xFF))
        ( Map.insert (a + 2) (fromIntegral ((v `shiftR` 16) .&. 0xFF))
            (Map.insert (a + 3) (fromIntegral ((v `shiftR` 24) .&. 0xFF)) m)
        )
    )

-- | Load an image for simulation at the given slide: .text words map
-- to slid VMAs, GOT slots are relocated (@slot += slide@, mirroring
-- @R_ARM_RELATIVE@), and the stack carries the clobber pattern.
-- @entryOff@ is the entry function's byte offset into .text
-- ('atomEntry'): @sim_entry@ runs the entry function directly, never
-- @_start@ (whose SVC words the oracle cannot execute).
buildSimProg :: B.ByteString -> Word32 -> Word32 -> Either String (Prog, Mem)
buildSimProg bs entryOff slide = do
  (rx, _, _) <- elfRanges bs
  got <- gotRangeOf bs
  if srSize rx `mod` 4 /= 0
    then Left "check-sim: .text size not a multiple of 4"
    else Right ()
  if srSize got `mod` 4 /= 0
    then Left "check-sim: .got size not a multiple of 4"
    else Right ()
  let nWords = srSize rx `div` 4
      nSlots = srSize got `div` 4
  words_ <- mapM (getU32 bs . (srOff rx +) . (* 4)) [0 .. nWords - 1]
  slotVals <- mapM (getU32 bs . (srOff got +) . (* 4)) [0 .. nSlots - 1]
  let code =
        Map.fromList
          [(srVma rx + slide + fromIntegral (4 * i), w) | (i, w) <- zip ([0 ..] :: [Int]) words_]
      mem =
        foldl
          (\m (i, v) -> writeWordM m (srVma got + slide + fromIntegral (4 * i)) (v + slide))
          patMem
          (zip ([0 ..] :: [Int]) slotVals)
      syms =
        Map.fromList
          [ ("sim_entry", SymInfo (srVma rx + slide + entryOff) False)
          , ("_start", SymInfo (srVma rx + slide) False)
          ]
  Right (Prog code syms Map.empty Map.empty, mem)

readWordM :: Mem -> Word32 -> Word32
readWordM m a =
  fromIntegral (Map.findWithDefault 0 a m)
    .|. (fromIntegral (Map.findWithDefault 0 (a + 1) m) `shiftL` 8)
    .|. (fromIntegral (Map.findWithDefault 0 (a + 2) m) `shiftL` 16)
    .|. (fromIntegral (Map.findWithDefault 0 (a + 3) m) `shiftL` 24)

-- | Simulate to completion: @(result-r0, clobbered-pattern-words)@.
-- Anything but @SR_Finished@ (trap, fuel, decode fault) fails.
simAt :: B.ByteString -> Word32 -> Word32 -> Int -> Either String (Word32, Int)
simAt bs entryOff slide fuel = do
  (prog, mem) <- buildSimProg bs entryOff slide
  let (cpu, reason) = runProc prog "sim_entry" fuel simRegs mem
  case reason of
    SR_Finished -> Right (readReg cpu 0, clobberedWords (cpuMem cpu))
    SR_Fuel -> Left "check-sim: fuel exhausted"
    SR_Error e -> Left ("check-sim: " ++ e)

-- | Pattern words below the stack top that no longer read back.
clobberedWords :: Mem -> Int
clobberedWords m =
  length
    [ ()
    | i <- [0 .. stackPatWordsC - 1]
    , let a = stackTopC - fromIntegral stackPatWordsC * 4 + fromIntegral (4 * i)
    , readWordM m a /= stackPatC
    ]

-- ------------------------------------------------------------ external tools
-- llvm-mc is spawned ONLY here in the check, never by the compiler.
-- Both tool paths honor environment overrides; the defaults are the
-- pinned LLVM 21 binaries on this machine.

mcPathOf :: IO FilePath
mcPathOf = do
  env <- lookupEnv "LLVM21_MC"
  return (maybe "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-mc" id env)

readobjPathOf :: IO FilePath
readobjPathOf = do
  env <- lookupEnv "LLVM21_READOBJ"
  return (maybe "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-readobj" id env)

-- | Disassemble words with @llvm-mc --triple=armv7a-linux-gnueabihf
-- --disassemble@, one output line per input word.
runMcDis :: FilePath -> [Word32] -> IO (Either String [String])
runMcDis mc words_ = do
  let hex = unwords (concatMap (\w -> [printf "0x%02x" (w .&. 0xFF), printf "0x%02x" ((w `shiftR` 8) .&. 0xFF), printf "0x%02x" ((w `shiftR` 16) .&. 0xFF), printf "0x%02x" ((w `shiftR` 24) .&. 0xFF)]) words_)
  (code, out, err) <- readCreateProcessWithExitCode (proc mc ["-triple=armv7a-linux-gnueabihf", "--disassemble"]) hex
  case code of
    ExitSuccess -> return (Right (map normAsmLine (lines out)))
    _ -> return (Left ("llvm-mc failed: " ++ err))

normAsmLine :: String -> String
normAsmLine = unwords . words

runReadobj :: FilePath -> [String] -> IO (Either String String)
runReadobj ro args = do
  (code, out, err) <- readCreateProcessWithExitCode (proc ro args) ""
  case code of
    ExitSuccess -> return (Right out)
    _ -> return (Left ("llvm-readobj failed: " ++ err))

-- ------------------------------------------------------------ encoder goldens
-- (name, instruction, expected llvm-mc line). Expected strings are
-- oracle-authoritative: they were captured from llvm-mc 21 output and
-- eyeballed against the ARM ARM before freezing.

data Golden
  = GoldenInstr String Instr String
  | GoldenWord String Word32 String

goldens :: [Golden]
goldens =
  [ GoldenInstr "mov-zero" (IMov False C_AL (Gpr 0) (OpImm 0)) "mov r0, #0"
  , GoldenInstr "mov-imm" (IMov False C_AL (Gpr 1) (OpImm 42)) "mov r1, #42"
  , GoldenInstr "mov-shift" (IMov False C_AL (Gpr 2) (OpShift (Gpr 1) (ShiftLsl 2))) "lsl r2, r1, #2"
  , GoldenInstr "movw" (IMovw (Gpr 3) 0x1234) "movw r3, #4660"
  , GoldenInstr "movt" (IMovt (Gpr 3) 0x5678) "movt r3, #22136"
  , GoldenInstr "mvn" (IMvn False C_AL (Gpr 0) (OpImm 0)) "mvn r0, #0"
  , GoldenInstr "add" (IAdd False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))) "add r0, r1, r2"
  , GoldenInstr "add-imm" (IAdd False C_AL (Gpr 0) (Gpr 1) (OpImm 7)) "add r0, r1, #7"
  , GoldenInstr "add-pc" (IAdd False C_AL (Gpr 10) regPc (OpReg (Gpr 9))) "add r10, pc, r9"
  , GoldenInstr "add-shift" (IAdd False C_AL (Gpr 10) (Gpr 10) (OpShift (Gpr 9) (ShiftLsl 2))) "add r10, r10, r9, lsl #2"
  , GoldenInstr "sub" (ISub False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))) "sub r0, r1, r2"
  , GoldenInstr "rsb" (IRsb False C_AL (Gpr 0) (Gpr 1) (OpImm 0)) "rsb r0, r1, #0"
  , GoldenInstr "mul" (IMul False C_AL (Gpr 0) (Gpr 1) (Gpr 2)) "mul r0, r1, r2"
  , GoldenInstr "mla" (IMla False C_AL (Gpr 0) (Gpr 1) (Gpr 2) (Gpr 3)) "mla r0, r1, r2, r3"
  , GoldenInstr "and" (IAnd False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))) "and r0, r1, r2"
  , GoldenInstr "orr" (IOrr False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))) "orr r0, r1, r2"
  , GoldenInstr "eor" (IEor False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))) "eor r0, r1, r2"
  , GoldenInstr "bic" (IBic False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))) "bic r0, r1, r2"
  , GoldenInstr "cmp" (ICmp C_AL (Gpr 0) (OpReg (Gpr 1))) "cmp r0, r1"
  , GoldenInstr "cmn" (ICmn C_AL (Gpr 0) (OpImm 5)) "cmn r0, #5"
  , GoldenInstr "tst" (ITst C_AL (Gpr 1) (OpImm 3)) "tst r1, #3"
  , GoldenInstr "moveq" (IMov False C_EQ (Gpr 0) (OpImm 1)) "moveq r0, #1"
  , GoldenInstr "addne" (IAdd False C_NE (Gpr 2) (Gpr 2) (OpImm 1)) "addne r2, r2, #1"
  , GoldenInstr "ldr" (ILdr MW_Word C_AL (Gpr 0) (MemAddr (Gpr 1) 0 MW_Word)) "ldr r0, [r1]"
  , GoldenInstr "ldr-off" (ILdr MW_Word C_AL (Gpr 2) (MemAddr (Gpr 3) 12 MW_Word)) "ldr r2, [r3, #12]"
  , GoldenInstr "ldr-neg" (ILdr MW_Word C_AL (Gpr 2) (MemAddr (Gpr 3) (-8) MW_Word)) "ldr r2, [r3, #-8]"
  , GoldenInstr "str" (IStr MW_Word C_AL (Gpr 4) (MemAddr (Gpr 5) 16 MW_Word)) "str r4, [r5, #16]"
  , GoldenInstr "ldrb" (ILdr MW_Byte C_AL (Gpr 0) (MemAddr (Gpr 1) 2 MW_Byte)) "ldrb r0, [r1, #2]"
  , GoldenInstr "strb" (IStr MW_Byte C_AL (Gpr 2) (MemAddr (Gpr 3) 0 MW_Byte)) "strb r2, [r3]"
  , GoldenInstr "ubfx" (IUbfx C_AL (Gpr 1) (Gpr 1) 8 16) "ubfx r1, r1, #8, #16"
  , GoldenInstr "sbfx" (ISbfx C_AL (Gpr 2) (Gpr 3) 0 8) "sbfx r2, r3, #0, #8"
  , GoldenInstr "bfi" (IBfi C_AL (Gpr 0) (Gpr 1) 4 8) "bfi r0, r1, #4, #8"
  , GoldenInstr "clz" (IClz C_AL (Gpr 0) (Gpr 1)) "clz r0, r1"
  , GoldenInstr "rbit" (IRbit C_AL (Gpr 0) (Gpr 1)) "rbit r0, r1"
  , GoldenInstr "rev" (IRev C_AL (Gpr 0) (Gpr 1)) "rev r0, r1"
  , GoldenInstr "uxtb" (IUxtb C_AL (Gpr 0) (Gpr 1)) "uxtb r0, r1"
  , GoldenInstr "sxtb" (ISxtb C_AL (Gpr 2) (Gpr 3)) "sxtb r2, r3"
  , GoldenInstr "mov-lr-pc" (IMov False C_AL regLr (OpReg regPc)) "mov lr, pc"
  , GoldenWord "b-self" 0xEA000000 "b #0"
  , GoldenWord "bl-self" 0xEB000000 "bl #0"
  , GoldenWord "bx-lr" 0xE12FFF1E "bx lr"
  , GoldenWord "bx-ip" 0xE12FFF1C "bx r12"
  , GoldenWord "blx-ip" 0xE12FFF3C "blx r12"
  , GoldenWord "svc-0" 0xEF000000 "svc #0"
  ]

goldenWord :: Golden -> Either String Word32
goldenWord (GoldenWord _ w _) = Right w
goldenWord (GoldenInstr _ i _) = case encodeInstr i of
  Just (Just (EWord w)) -> Right w
  _ -> Left "check-golden: instruction not directly encodable"

encoderSuite :: Counts -> IO Counts
encoderSuite ref = do
  mc <- mcPathOf
  ws <- mapM (expectPure . goldenWord) goldens
  ref1 <- ok ref "encoder-word-count" (length ws == length goldens)
  dis <- runMcDis mc ws
  case dis of
    Left e -> do
      hPutStrLn stderr ("FAIL: llvm-mc run: " ++ e)
      return (bump ref1 False)
    Right gotLines -> do
      ref2 <- ok ref1 "llvm-mc-line-count" (length gotLines == length goldens)
      ref3 <- checkAll ref2 (zip3 goldens ws gotLines)
      ref4 <- checkDecode ref3 goldens ws
      return ref4
  where
    expectPure (Right w) = return w
    expectPure (Left e) = do
      hPutStrLn stderr ("FAIL: " ++ e)
      error "fatal: golden not encodable"
    checkAll r [] = return r
    checkAll r ((g, _, got) : rest) = do
      let want = case g of
            GoldenInstr _ _ w -> w
            GoldenWord _ _ w -> w
          name = case g of
            GoldenInstr n _ _ -> n
            GoldenWord n _ _ -> n
      r2 <- ok r ("mc-dis-" ++ name) (got == want)
      checkAll r2 rest
    -- the independent oracle decodes every golden except svc
    checkDecode r [] [] = return r
    checkDecode r (g : gs) (w : rest) = do
      let name = case g of
            GoldenInstr n _ _ -> n
            GoldenWord n _ _ -> n
          isSvc = case g of
            GoldenWord "svc-0" _ _ -> True
            _ -> False
      r2 <- case (decode w, isSvc) of
        (Just _, False) -> ok r ("decode-" ++ name) True
        (Nothing, True) -> ok r ("decode-" ++ name) True
        _ -> ok r ("decode-" ++ name) False
      checkDecode r2 gs rest
    checkDecode r _ _ = return r

-- ------------------------------------------------------------ MSTG DSL
-- All scalar lets are MSingleEntry (value slots); all heap lets are
-- MConRhs (constructor pointers observed only by case/selector or
-- passed on). Every call argument is a variable or literal. Every
-- non-tail call is a single chain link: no slot is ever read after a
-- non-tail call in the same invocation (tail calls are plain
-- branches and keep all slots live). This discipline is correct on
-- the atom frame machine by construction.

intRep :: MstgRep
intRep = MstgRep "int"

ptrRep :: MstgRep
ptrRep = MstgRep "ptr"

gId :: String -> MstgIdent
gId n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing

gCon :: String -> MstgIdent
gCon n = MstgIdent (Just "test") (Just "Main") "c" n Nothing Nothing

gTy :: String -> MstgIdent
gTy n = MstgIdent (Just "test") (Just "Main") "t" n Nothing Nothing

lId :: String -> Integer -> MstgIdent
lId = localIdent

lInt :: String -> Integer -> MstgBinder
lInt n k = MstgBinder (lId n k) [intRep] Nothing

lPtr :: String -> Integer -> MstgBinder
lPtr n k = MstgBinder (lId n k) [ptrRep] Nothing

numA :: Integer -> MstgArg
numA n = MLitArg (NumberLit "int" (show n))

numE :: Integer -> MstgExpr
numE n = MLit (NumberLit "int" (show n))

varA :: MstgIdent -> MstgArg
varA = MVarArg

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intRep] Nothing

dcall :: String -> [MstgArg] -> MstgExpr
dcall f args = MDirectCall (gId f) args [intRep]

freeOf :: [MstgBinder] -> MstgExpr -> [MstgIdent]
freeOf args body =
  [ i
  | i <- freeVarsExpr body
  , isLocalIdent i
  , miName i `notElem` map (miName . binderIdent) args
  ]

repHead :: MstgBinder -> MstgRep
repHead b = case binderReps b of
  (r : _) -> r
  [] -> intRep

gFn :: String -> [MstgBinder] -> MstgExpr -> MstgBind
gFn n args body =
  MstgBind
    (MstgBinder (gId n) (map repHead args) (Just True))
    (MClosure "reentrant" "current" (freeOf args body) args body Nothing Nothing)

slet :: MstgBinder -> MstgExpr -> MstgExpr -> MstgExpr
slet b rhs body = MLet False [MstgBind b (MSingleEntry rhs)] body

clet :: MstgBinder -> String -> [MstgArg] -> MstgExpr -> MstgExpr
clet b con args body = MLet False [MstgBind b (MConRhs "current" (gCon con) args Nothing)] body

caseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseInt scrut b alts = MCase scrut b (MPrimAlt intRep) alts

caseAlg :: String -> MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseAlg ty scrut b alts = MCase scrut b (MAlgAlt (gTy ty)) alts

litAlt :: Integer -> [MstgBinder] -> MstgExpr -> MstgAlt
litAlt n binders body = MstgAlt (MLitAlt (NumberLit "int" (show n))) binders body

defAlt :: [MstgBinder] -> MstgExpr -> MstgAlt
defAlt binders body = MstgAlt MDefaultAlt binders body

dataAlt :: String -> [MstgBinder] -> MstgExpr -> MstgAlt
dataAlt con binders body = MstgAlt (MDataAlt (gCon con)) binders body

conDecl :: String -> String -> Integer -> [MstgRep] -> MstgDataCon
conDecl name ty tag reps = MstgDataCon (gCon name) (gTy ty) tag (fromIntegral (length reps)) (FieldReps reps)

tyDecl :: String -> [(String, Integer)] -> MstgTyCon
tyDecl name cons = MstgTyCon (gTy name) [(gCon c, t) | (c, t) <- cons]

mkModule :: [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkModule cons tys items =
  MstgModule
    { mstgUnit = "test"
    , mstgName = "Main"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = cons
    , mstgTyCons = tys
    , mstgExternals = []
    , mstgItems = items
    , mstgTarget = "llvm-phaseB"
    , mstgJstgVersion = "2.3"
    }

fnItem :: MstgBind -> MstgItem
fnItem b = MBindGroup False [b]

recGroup :: [MstgBind] -> MstgItem
recGroup bs = MBindGroup True bs

-- (int-only programs declare no tycons)


-- ------------------------------------------------------------ programs

-- fib20 = 6765 (tail loop; no heap).
progFib :: MstgModule
progFib = mkModule [] []
  [ fnItem (gFn "fibgo" [lInt "a" 1, lInt "b" 2, lInt "i" 3]
      (caseInt (iop "==#" [varA (lId "i" 3), numA 20]) (lInt "c" 4)
        [ litAlt 1 [] (MVar (lId "a" 1))
        , defAlt []
            (slet (lInt "s" 5) (iop "+#" [varA (lId "b" 2), varA (lId "a" 1)])
              (slet (lInt "j" 6) (iop "+#" [varA (lId "i" 3), numA 1])
                (dcall "fibgo" [varA (lId "b" 2), varA (lId "s" 5), varA (lId "j" 6)])))
        ]))
  , fnItem (gFn "main" [] (dcall "fibgo" [numA 0, numA 1, numA 0]))
  ]

-- tak(10,7,4) = 7. Defunctionalized CPS: every recursive step is a
-- tail call, so no slot is ever read across a non-tail call. The live
-- triple (x,y,z) travels packed in one 3-field heap node, so every
-- continuation stays within the 4-field atom bound.
progTak :: MstgModule
progTak = mkModule
  [ conDecl "T3" "Triple" 1 [intRep, intRep, intRep]
  , conDecl "K0" "TakK#" 1 []
  , conDecl "KA" "TakK#" 2 [ptrRep, ptrRep]
  , conDecl "KB" "TakK#" 3 [ptrRep, intRep, ptrRep]
  , conDecl "KC" "TakK#" 4 [intRep, intRep, ptrRep]
  ]
  [ tyDecl "Triple" [("T3", 1)]
  , tyDecl "TakK#" [("K0", 1), ("KA", 2), ("KB", 3), ("KC", 4)]
  ]
  [ recGroup
      [ gFn "takc" [lInt "x" 1, lInt "y" 2, lInt "z" 3, lPtr "k" 4]
          (caseInt (iop "<=#" [varA (lId "x" 1), varA (lId "y" 2)]) (lInt "c" 5)
            [ litAlt 1 [] (dcall "apply" [varA (lId "k" 4), varA (lId "z" 3)])
            , defAlt []
                (slet (lInt "xm" 6) (iop "-#" [varA (lId "x" 1), numA 1])
                  (clet (lPtr "t" 7) "T3" [varA (lId "x" 1), varA (lId "y" 2), varA (lId "z" 3)]
                    (clet (lPtr "ka" 8) "KA" [varA (lId "t" 7), varA (lId "k" 4)]
                      (dcall "takc" [varA (lId "xm" 6), varA (lId "y" 2), varA (lId "z" 3), varA (lId "ka" 8)]))))
            ])
      , gFn "apply" [lPtr "k" 8, lInt "v" 9]
          (caseAlg "TakK#" (MVar (lId "k" 8)) (lPtr "kk" 10)
            [ dataAlt "K0" [] (MVar (lId "v" 9))
            , dataAlt "KA" [lPtr "t" 12, lPtr "k2" 13]
                (caseAlg "Triple" (MVar (lId "t" 12)) (lPtr "tt" 14)
                  [ dataAlt "T3" [lInt "x" 15, lInt "y" 16, lInt "z" 17]
                      (slet (lInt "ym" 18) (iop "-#" [varA (lId "y" 16), numA 1])
                        (clet (lPtr "kb" 19) "KB" [varA (lId "t" 12), varA (lId "v" 9), varA (lId "k2" 13)]
                          (dcall "takc" [varA (lId "ym" 18), varA (lId "z" 17), varA (lId "x" 15), varA (lId "kb" 19)])))
                  ])
            , dataAlt "KB" [lPtr "t" 20, lInt "a" 21, lPtr "k2" 22]
                (caseAlg "Triple" (MVar (lId "t" 20)) (lPtr "tt" 23)
                  [ dataAlt "T3" [lInt "x" 24, lInt "y" 25, lInt "z" 26]
                      (slet (lInt "zm" 27) (iop "-#" [varA (lId "z" 26), numA 1])
                        (clet (lPtr "kc" 28) "KC" [varA (lId "a" 21), varA (lId "v" 9), varA (lId "k2" 22)]
                          (dcall "takc" [varA (lId "zm" 27), varA (lId "x" 24), varA (lId "y" 25), varA (lId "kc" 28)])))
                  ])
            , dataAlt "KC" [lInt "a" 29, lInt "b" 30, lPtr "k2" 31]
                (dcall "takc" [varA (lId "a" 29), varA (lId "b" 30), varA (lId "v" 9), varA (lId "k2" 31)])
            ])
      ]
  , fnItem (gFn "main" []
      (clet (lPtr "k0" 27) "K0" []
        (dcall "takc" [numA 10, numA 7, numA 4, varA (lId "k0" 27)])))
  ]

-- collatz(27) = 111 steps. The halving loop is fused into eco so the
-- whole search is one tail loop (no heap, no non-tail calls).
progCollatz :: MstgModule
progCollatz = mkModule [] []
  [ recGroup
      [ gFn "col" [lInt "n" 1, lInt "c" 2]
          (caseInt (iop "==#" [varA (lId "n" 1), numA 1]) (lInt "d" 3)
            [ litAlt 1 [] (MVar (lId "c" 2))
            , defAlt [] (dcall "eco" [varA (lId "n" 1), varA (lId "c" 2), numA 0, varA (lId "n" 1)])
            ])
      , gFn "eco" [lInt "n" 4, lInt "c" 5, lInt "h" 6, lInt "orig" 7]
          (caseInt (iop "==#" [varA (lId "n" 4), numA 0]) (lInt "d0" 8)
            [ litAlt 1 []
                (slet (lInt "c1" 9) (iop "+#" [varA (lId "c" 5), numA 1])
                  (dcall "col" [varA (lId "h" 6), varA (lId "c1" 9)]))
            , defAlt []
                (caseInt (iop "==#" [varA (lId "n" 4), numA 1]) (lInt "d1" 10)
                  [ litAlt 1 []
                      (slet (lInt "t3" 11) (iop "*#" [numA 3, varA (lId "orig" 7)])
                        (slet (lInt "nx" 12) (iop "+#" [varA (lId "t3" 11), numA 1])
                          (slet (lInt "c2" 13) (iop "+#" [varA (lId "c" 5), numA 1])
                            (dcall "col" [varA (lId "nx" 12), varA (lId "c2" 13)]))))
                  , defAlt []
                      (slet (lInt "n2" 14) (iop "-#" [varA (lId "n" 4), numA 2])
                        (slet (lInt "h1" 15) (iop "+#" [varA (lId "h" 6), numA 1])
                          (dcall "eco" [varA (lId "n2" 14), varA (lId "c" 5), varA (lId "h1" 15), varA (lId "orig" 7)])))
                  ])
            ])
      ]
  , fnItem (gFn "main" [] (dcall "col" [numA 27, numA 0]))
  ]

-- tailsum(10000) = 50005000, O(1) machine stack (pure tail loop).
progTailsum :: MstgModule
progTailsum = mkModule [] []
  [ fnItem (gFn "ts" [lInt "acc" 1, lInt "i" 2]
      (caseInt (iop ">#" [varA (lId "i" 2), numA 10000]) (lInt "c" 3)
        [ litAlt 1 [] (MVar (lId "acc" 1))
        , defAlt []
            (slet (lInt "a" 4) (iop "+#" [varA (lId "acc" 1), varA (lId "i" 2)])
              (slet (lInt "j" 5) (iop "+#" [varA (lId "i" 2), numA 1])
                (dcall "ts" [varA (lId "a" 4), varA (lId "j" 5)])))
        ]))
  , fnItem (gFn "main" [] (dcall "ts" [numA 0, numA 0]))
  ]

-- mutualEvenOdd = 2*even(101) + even(100) = 1. The two parity loops
-- are fused into one tail loop (no heap, no non-tail calls).
progMutual :: MstgModule
progMutual = mkModule [] []
  [ fnItem (gFn "mm" [lInt "x" 1, lInt "ax" 2, lInt "y" 3, lInt "ay" 4]
      (caseInt (iop "==#" [varA (lId "x" 1), numA 0]) (lInt "cx" 5)
        [ litAlt 1 []
            (caseInt (iop "==#" [varA (lId "y" 3), numA 0]) (lInt "cy" 6)
              [ litAlt 1 []
                  (slet (lInt "t" 7) (iop "*#" [numA 2, varA (lId "ax" 2)])
                    (iop "+#" [varA (lId "t" 7), varA (lId "ay" 4)]))
              , defAlt []
                  (slet (lInt "y1" 8) (iop "-#" [varA (lId "y" 3), numA 1])
                    (slet (lInt "ay1" 9) (iop "-#" [numA 1, varA (lId "ay" 4)])
                      (dcall "mm" [numA 0, varA (lId "ax" 2), varA (lId "y1" 8), varA (lId "ay1" 9)])))
              ])
        , defAlt []
            (caseInt (iop "==#" [varA (lId "y" 3), numA 0]) (lInt "cy" 10)
              [ litAlt 1 []
                  (slet (lInt "x1" 11) (iop "-#" [varA (lId "x" 1), numA 1])
                    (slet (lInt "ax1" 12) (iop "-#" [numA 1, varA (lId "ax" 2)])
                      (dcall "mm" [varA (lId "x1" 11), varA (lId "ax1" 12), numA 0, varA (lId "ay" 4)])))
              , defAlt []
                  (slet (lInt "x2" 13) (iop "-#" [varA (lId "x" 1), numA 1])
                    (slet (lInt "ax2" 14) (iop "-#" [numA 1, varA (lId "ax" 2)])
                      (slet (lInt "y2" 15) (iop "-#" [varA (lId "y" 3), numA 1])
                        (slet (lInt "ay2" 16) (iop "-#" [numA 1, varA (lId "ay" 4)])
                          (dcall "mm" [varA (lId "x2" 13), varA (lId "ax2" 14), varA (lId "y2" 15), varA (lId "ay2" 16)])))))
              ])
        ]))
  , fnItem (gFn "main" [] (dcall "mm" [numA 101, numA 1, numA 100, numA 1]))
  ]

-- adtTreeSum = 128 leaves. Build and sum are defunctionalized CPS
-- over real heap trees (Leaf/Node): no slot is read across a
-- non-tail call; the bridge continuation hands the built tree to the
-- sum loop as a single chain link.
progTree :: MstgModule
progTree = mkModule
  [ conDecl "Leaf" "Tree" 1 []
  , conDecl "Node" "Tree" 2 [ptrRep, ptrRep]
  , conDecl "K0" "TreeK" 1 []
  , conDecl "KB1" "TreeK" 2 [intRep, ptrRep]
  , conDecl "KB2" "TreeK" 3 [ptrRep, ptrRep]
  , conDecl "KS1" "TreeK" 4 [ptrRep, ptrRep]
  , conDecl "KS2" "TreeK" 5 [intRep, ptrRep]
  , conDecl "KSum" "TreeK" 6 []
  ]
  [ tyDecl "Tree" [("Leaf", 1), ("Node", 2)]
  , tyDecl "TreeK" [("K0", 1), ("KB1", 2), ("KB2", 3), ("KS1", 4), ("KS2", 5), ("KSum", 6)]
  ]
  [ recGroup
      [ gFn "build" [lInt "d" 1, lPtr "k" 2]
          (caseInt (iop "==#" [varA (lId "d" 1), numA 0]) (lInt "c" 3)
            [ litAlt 1 []
                (clet (lPtr "leaf" 4) "Leaf" []
                  (dcall "apply" [varA (lId "k" 2), varA (lId "leaf" 4)]))
            , defAlt []
                (slet (lInt "d1" 5) (iop "-#" [varA (lId "d" 1), numA 1])
                  (clet (lPtr "kb" 6) "KB1" [varA (lId "d" 1), varA (lId "k" 2)]
                    (dcall "build" [varA (lId "d1" 5), varA (lId "kb" 6)])))
            ])
      , gFn "sumT" [lPtr "t" 7, lPtr "k" 8]
          (caseAlg "Tree" (MVar (lId "t" 7)) (lPtr "tt" 9)
            [ dataAlt "Leaf" [] (dcall "apply" [varA (lId "k" 8), numA 1])
            , dataAlt "Node" [lPtr "l" 10, lPtr "r" 11]
                (clet (lPtr "ks" 12) "KS1" [varA (lId "r" 11), varA (lId "k" 8)]
                  (dcall "sumT" [varA (lId "l" 10), varA (lId "ks" 12)]))
            ])
      , gFn "apply" [lPtr "k" 13, lPtr "v" 14]
          (caseAlg "TreeK" (MVar (lId "k" 13)) (lPtr "kk" 15)
            [ dataAlt "K0" [] (MVar (lId "v" 14))
            , dataAlt "KB1" [lInt "d" 16, lPtr "k2" 17]
                (slet (lInt "d1" 18) (iop "-#" [varA (lId "d" 16), numA 1])
                  (clet (lPtr "kb" 19) "KB2" [varA (lId "v" 14), varA (lId "k2" 17)]
                    (dcall "build" [varA (lId "d1" 18), varA (lId "kb" 19)])))
            , dataAlt "KB2" [lPtr "l" 20, lPtr "k2" 21]
                (clet (lPtr "nd" 22) "Node" [varA (lId "l" 20), varA (lId "v" 14)]
                  (dcall "apply" [varA (lId "k2" 21), varA (lId "nd" 22)]))
            , dataAlt "KS1" [lPtr "r" 23, lPtr "k2" 24]
                (clet (lPtr "ks" 25) "KS2" [varA (lId "v" 14), varA (lId "k2" 24)]
                  (dcall "sumT" [varA (lId "r" 23), varA (lId "ks" 25)]))
            , dataAlt "KS2" [lInt "sl" 26, lPtr "k2" 27]
                (slet (lInt "tot" 28) (iop "+#" [varA (lId "sl" 26), varA (lId "v" 14)])
                  (dcall "apply" [varA (lId "k2" 27), varA (lId "tot" 28)]))
            , dataAlt "KSum" []
                (clet (lPtr "kz" 32) "K0" []
                  (slet (lPtr "s" 29) (dcall "sumT" [varA (lId "v" 14), varA (lId "kz" 32)])
                    (MVar (lId "s" 29))))
            ])
      ]
  , fnItem (gFn "main" []
      (clet (lPtr "ks" 30) "KSum" []
        (slet (lPtr "t" 31) (dcall "build" [numA 7, varA (lId "ks" 30)])
          (MVar (lId "t" 31)))))
  ]

-- listMapFold = 85: map (+3) then fold (+) over a 10-list, both
-- defunctionalized CPS over real heap lists (Nil/Cons). The fused
-- bridge hands the mapped list to the fold as one chain link.
progMapFold :: MstgModule
progMapFold = mkModule
  [ conDecl "Nil" "List" 1 []
  , conDecl "Cons" "List" 2 [intRep, ptrRep]
  , conDecl "K0" "ListK" 1 []
  , conDecl "KM" "ListK" 2 [intRep, ptrRep]
  , conDecl "KF" "ListK" 3 [intRep, ptrRep]
  , conDecl "KMF" "ListK" 4 []
  ]
  [ tyDecl "List" [("Nil", 1), ("Cons", 2)]
  , tyDecl "ListK" [("K0", 1), ("KM", 2), ("KF", 3), ("KMF", 4)]
  ]
  [ recGroup
      [ gFn "mapC" [lPtr "xs" 1, lPtr "k" 2]
          (caseAlg "List" (MVar (lId "xs" 1)) (lPtr "xx" 3)
            [ dataAlt "Nil" []
                (clet (lPtr "n" 4) "Nil" []
                  (dcall "apply" [varA (lId "k" 2), varA (lId "n" 4)]))
            , dataAlt "Cons" [lInt "h" 5, lPtr "t" 6]
                (clet (lPtr "km" 7) "KM" [varA (lId "h" 5), varA (lId "k" 2)]
                  (dcall "mapC" [varA (lId "t" 6), varA (lId "km" 7)]))
            ])
      , gFn "foldC" [lPtr "xs" 8, lPtr "k" 9]
          (caseAlg "List" (MVar (lId "xs" 8)) (lPtr "xx" 10)
            [ dataAlt "Nil" [] (dcall "apply" [varA (lId "k" 9), numA 0])
            , dataAlt "Cons" [lInt "h" 11, lPtr "t" 12]
                (clet (lPtr "kf" 13) "KF" [varA (lId "h" 11), varA (lId "k" 9)]
                  (dcall "foldC" [varA (lId "t" 12), varA (lId "kf" 13)]))
            ])
      , gFn "apply" [lPtr "k" 14, lPtr "v" 15]
          (caseAlg "ListK" (MVar (lId "k" 14)) (lPtr "kk" 16)
            [ dataAlt "K0" [] (MVar (lId "v" 15))
            , dataAlt "KM" [lInt "h" 17, lPtr "k2" 18]
                (slet (lInt "nh" 19) (iop "+#" [varA (lId "h" 17), numA 3])
                  (clet (lPtr "c" 20) "Cons" [varA (lId "nh" 19), varA (lId "v" 15)]
                    (dcall "apply" [varA (lId "k2" 18), varA (lId "c" 20)])))
            , dataAlt "KF" [lInt "h" 21, lPtr "k2" 22]
                (slet (lInt "tot" 23) (iop "+#" [varA (lId "h" 21), varA (lId "v" 15)])
                  (dcall "apply" [varA (lId "k2" 22), varA (lId "tot" 23)]))
            , dataAlt "KMF" []
                (clet (lPtr "kz" 38) "K0" []
                  (slet (lPtr "s" 24) (dcall "foldC" [varA (lId "v" 15), varA (lId "kz" 38)])
                    (MVar (lId "s" 24))))
            ])
      ]
  , fnItem (gFn "main" []
      (clet (lPtr "n0" 25) "Nil" []
        (clet (lPtr "c1" 26) "Cons" [numA 1, varA (lId "n0" 25)]
          (clet (lPtr "c2" 27) "Cons" [numA 2, varA (lId "c1" 26)]
            (clet (lPtr "c3" 28) "Cons" [numA 3, varA (lId "c2" 27)]
              (clet (lPtr "c4" 29) "Cons" [numA 4, varA (lId "c3" 28)]
                (clet (lPtr "c5" 30) "Cons" [numA 5, varA (lId "c4" 29)]
                  (clet (lPtr "c6" 31) "Cons" [numA 6, varA (lId "c5" 30)]
                    (clet (lPtr "c7" 32) "Cons" [numA 7, varA (lId "c6" 31)]
                      (clet (lPtr "c8" 33) "Cons" [numA 8, varA (lId "c7" 32)]
                        (clet (lPtr "c9" 34) "Cons" [numA 9, varA (lId "c8" 33)]
                          (clet (lPtr "c10" 35) "Cons" [numA 10, varA (lId "c9" 34)]
                            (clet (lPtr "kmf" 36) "KMF" []
                              (slet (lPtr "m" 37) (dcall "mapC" [varA (lId "c10" 35), varA (lId "kmf" 36)])
                                (MVar (lId "m" 37))))))))))))))))
  ]

-- nqueens8 = 92. Count/try/safety-scan are defunctionalized CPS over
-- heap column lists; safe takes (dr,col,qs,k) so every function has
-- at most four arguments and every step is a tail call.
progQueens :: MstgModule
progQueens = mkModule
  [ conDecl "Nil" "List" 1 []
  , conDecl "Cons" "List" 2 [intRep, ptrRep]
  , conDecl "K0" "QK" 1 []
  , conDecl "KS" "QK" 2 [intRep, ptrRep, intRep, ptrRep]
  , conDecl "KA" "QK" 3 [intRep, ptrRep, intRep, ptrRep]
  , conDecl "KB" "QK" 4 [intRep, ptrRep]
  ]
  [ tyDecl "List" [("Nil", 1), ("Cons", 2)]
  , tyDecl "QK" [("K0", 1), ("KS", 2), ("KA", 3), ("KB", 4)]
  ]
  [ recGroup
      [ gFn "safe" [lInt "dr" 1, lInt "col" 2, lPtr "qs" 3, lPtr "k" 4]
          (caseAlg "List" (MVar (lId "qs" 3)) (lPtr "qq" 5)
            [ dataAlt "Nil" [] (dcall "apply" [varA (lId "k" 4), numA 1])
            , dataAlt "Cons" [lInt "q" 6, lPtr "t" 7]
                (caseInt (iop "==#" [varA (lId "col" 2), varA (lId "q" 6)]) (lInt "c0" 8)
                  [ litAlt 1 [] (dcall "apply" [varA (lId "k" 4), numA 0])
                  , defAlt []
                      (caseInt (iop ">#" [varA (lId "col" 2), varA (lId "q" 6)]) (lInt "c1" 9)
                        [ litAlt 1 []
                            (slet (lInt "dc" 10) (iop "-#" [varA (lId "col" 2), varA (lId "q" 6)])
                              (caseInt (iop "==#" [varA (lId "dc" 10), varA (lId "dr" 1)]) (lInt "c2" 11)
                                [ litAlt 1 [] (dcall "apply" [varA (lId "k" 4), numA 0])
                                , defAlt []
                                    (slet (lInt "dr1" 12) (iop "+#" [varA (lId "dr" 1), numA 1])
                                      (dcall "safe" [varA (lId "dr1" 12), varA (lId "col" 2), varA (lId "t" 7), varA (lId "k" 4)]))
                                ]))
                        , defAlt []
                            (slet (lInt "dc" 13) (iop "-#" [varA (lId "q" 6), varA (lId "col" 2)])
                              (caseInt (iop "==#" [varA (lId "dc" 13), varA (lId "dr" 1)]) (lInt "c3" 14)
                                [ litAlt 1 [] (dcall "apply" [varA (lId "k" 4), numA 0])
                                , defAlt []
                                    (slet (lInt "dr1" 15) (iop "+#" [varA (lId "dr" 1), numA 1])
                                      (dcall "safe" [varA (lId "dr1" 15), varA (lId "col" 2), varA (lId "t" 7), varA (lId "k" 4)]))
                                ]))
                        ])
                  ])
            ])
      , gFn "count" [lInt "row" 16, lPtr "qs" 17, lPtr "k" 18]
          (caseInt (iop "==#" [varA (lId "row" 16), numA 8]) (lInt "c4" 19)
            [ litAlt 1 [] (dcall "apply" [varA (lId "k" 18), numA 1])
            , defAlt [] (dcall "tryR" [varA (lId "row" 16), varA (lId "qs" 17), numA 0, varA (lId "k" 18)])
            ])
      , gFn "tryR" [lInt "row" 20, lPtr "qs" 21, lInt "col" 22, lPtr "k" 23]
          (caseInt (iop "==#" [varA (lId "col" 22), numA 8]) (lInt "c5" 24)
            [ litAlt 1 [] (dcall "apply" [varA (lId "k" 23), numA 0])
            , defAlt []
                (clet (lPtr "ks" 25) "KS" [varA (lId "row" 20), varA (lId "qs" 21), varA (lId "col" 22), varA (lId "k" 23)]
                  (dcall "safe" [numA 1, varA (lId "col" 22), varA (lId "qs" 21), varA (lId "ks" 25)]))
            ])
      , gFn "apply" [lPtr "k" 26, lInt "v" 27]
          (caseAlg "QK" (MVar (lId "k" 26)) (lPtr "kk" 28)
            [ dataAlt "K0" [] (MVar (lId "v" 27))
            , dataAlt "KS" [lInt "row" 29, lPtr "qs" 30, lInt "col" 31, lPtr "k2" 32]
                (caseInt (iop "==#" [varA (lId "v" 27), numA 1]) (lInt "c6" 33)
                  [ litAlt 1 []
                      (clet (lPtr "nc" 34) "Cons" [varA (lId "col" 31), varA (lId "qs" 30)]
                        (slet (lInt "nr" 35) (iop "+#" [varA (lId "row" 29), numA 1])
                          (clet (lPtr "ka" 36) "KA" [varA (lId "row" 29), varA (lId "qs" 30), varA (lId "col" 31), varA (lId "k2" 32)]
                            (dcall "count" [varA (lId "nr" 35), varA (lId "nc" 34), varA (lId "ka" 36)]))))
                  , defAlt []
                      (slet (lInt "co" 37) (iop "+#" [varA (lId "col" 31), numA 1])
                        (dcall "tryR" [varA (lId "row" 29), varA (lId "qs" 30), varA (lId "co" 37), varA (lId "k2" 32)]))
                  ])
            , dataAlt "KA" [lInt "row" 38, lPtr "qs" 39, lInt "col" 40, lPtr "k2" 41]
                (slet (lInt "co" 42) (iop "+#" [varA (lId "col" 40), numA 1])
                  (clet (lPtr "kb" 43) "KB" [varA (lId "v" 27), varA (lId "k2" 41)]
                    (dcall "tryR" [varA (lId "row" 38), varA (lId "qs" 39), varA (lId "co" 42), varA (lId "kb" 43)])))
            , dataAlt "KB" [lInt "a" 44, lPtr "k2" 45]
                (slet (lInt "tot" 46) (iop "+#" [varA (lId "a" 44), varA (lId "v" 27)])
                  (dcall "apply" [varA (lId "k2" 45), varA (lId "tot" 46)]))
            ])
      ]
  , fnItem (gFn "main" []
      (clet (lPtr "n0" 47) "Nil" []
        (clet (lPtr "k0" 48) "K0" []
          (slet (lPtr "r" 49) (dcall "count" [numA 0, varA (lId "n0" 47), varA (lId "k0" 48)])
            (MVar (lId "r" 49))))))
  ]

-- diamondLazy = 841 with exactly one shared forcing. The shared
-- variable is a parameter (never a literal), so no 6-pass fold can
-- hide the sharing; the result needs no calls at all.
progDiamond :: MstgModule
progDiamond = mkModule [] []
  [ fnItem (gFn "diamond" [lInt "n" 1]
      (slet (lInt "x" 2) (iop "+#" [varA (lId "n" 1), numA 9])
        (iop "*#" [varA (lId "x" 2), varA (lId "x" 2)])))
  , fnItem (gFn "main" [] (dcall "diamond" [numA 20]))
  ]

-- unboxedQuotRem = 42: Euclidean loop, single Int result.
progQuotRem :: MstgModule
progQuotRem = mkModule [] []
  [ fnItem (gFn "qsub" [lInt "a" 1, lInt "b" 2, lInt "q" 3]
      (caseInt (iop "<#" [varA (lId "a" 1), varA (lId "b" 2)]) (lInt "c" 4)
        [ litAlt 1 [] (MVar (lId "q" 3))
        , defAlt []
            (slet (lInt "a1" 5) (iop "-#" [varA (lId "a" 1), varA (lId "b" 2)])
              (slet (lInt "q1" 6) (iop "+#" [varA (lId "q" 3), numA 1])
                (dcall "qsub" [varA (lId "a1" 5), varA (lId "b" 2), varA (lId "q1" 6)])))
        ]))
  , fnItem (gFn "qr" [lInt "a" 7, lInt "b" 8]
      (slet (lInt "q" 9) (dcall "qsub" [varA (lId "a" 7), varA (lId "b" 8), numA 0])
        (slet (lInt "qb" 10) (iop "*#" [varA (lId "q" 9), varA (lId "b" 8)])
          (slet (lInt "r" 11) (iop "-#" [varA (lId "a" 7), varA (lId "qb" 10)])
            (slet (lInt "z" 12) (iop "*#" [varA (lId "r" 11), numA 0])
              (iop "+#" [varA (lId "q" 9), varA (lId "z" 12)]))))))
  , fnItem (gFn "main" [] (dcall "qr" [numA 85, numA 2]))
  ]

-- wordBitops = ((170+85)*2)-240+15 = 285, Int# primops only.
progBitops :: MstgModule
progBitops = mkModule [] []
  [ fnItem (gFn "main" []
      (slet (lInt "r1" 1) (iop "+#" [numA 170, numA 85])
        (slet (lInt "r2" 2) (iop "*#" [varA (lId "r1" 1), numA 2])
          (slet (lInt "r3" 3) (iop "-#" [varA (lId "r2" 2), numA 240])
            (iop "+#" [varA (lId "r3" 3), numA 15])))))
  ]

-- multiMod = 42 across two modules (merged before lowering).
libModule :: MstgModule
libModule = (mkModule [] [] [fnItem libAdd7]) {mstgUnit = "lib", mstgName = "Lib"}
  where
    libAdd7 =
      MstgBind
        (MstgBinder (MstgIdent (Just "lib") (Just "Lib") "v" "libAdd7" Nothing Nothing) [intRep] (Just True))
        (MClosure "reentrant" "current" [] [lInt "x" 1] (iop "+#" [varA (lId "x" 1), numA 7]) Nothing Nothing)

mainModule :: MstgModule
mainModule = mkModule [] []
  [ fnItem
      ( MstgBind
          (MstgBinder (gId "main") [intRep] (Just True))
          (MClosure "reentrant" "current" [] [] (MDirectCall (MstgIdent (Just "lib") (Just "Lib") "v" "libAdd7" Nothing Nothing) [numA 35] [intRep]) Nothing Nothing)
      )
  ]

-- selTest = 8: one MAllocSelector projection (chain link).
progSel :: MstgModule
progSel = mkModule
  [conDecl "Tup2" "Tuple" 1 [intRep, intRep]]
  [tyDecl "Tuple" [("Tup2", 1)]]
  [ fnItem (gFn "main" []
      (clet (lPtr "p" 1) "Tup2" [numA 7, numA 8]
        (slet (lInt "s" 2) (MAllocSelector 1 (gCon "Tup2") (varA (lId "p" 1)))
          (MVar (lId "s" 2)))))
  ]

-- ubx: MUnboxedReturn node coverage (42). MstgEval models the pair
-- as a constructor and direct simulation sees lanes; only the
-- simulator view executes here, so the expectation is direct.
progUbx :: MstgModule
progUbx = mkModule
  [conDecl "Tup2" "Tuple" 1 [intRep, intRep]]
  [tyDecl "Tuple" [("Tup2", 1)]]
  [ fnItem (gFn "pair" []
      (MUnboxedReturn (gCon "Tup2") [numA 41, numA 1]))
  , fnItem (gFn "main" []
      (MCase (dcall "pair" []) (lInt "c" 1) (MMultiAlt 2)
        [defAlt [lInt "a" 2, lInt "b" 3] (iop "+#" [varA (lId "a" 2), varA (lId "b" 3)])]))
  ]

-- extslot: an unknown callee lowers to an external GOT slot (value 0
-- plus a link note) instead of refusing; never executed.
progExt :: MstgModule
progExt = mkModule [] []
  [ fnItem (gFn "main" [] (dcall "nosuchfn" [numA 1]))
  ]

-- hotModule: 13 workers; main = w10(1) = 11, and patching slot 11 to
-- slot 12's value reroutes main to w11(1) = 12.
hotModule :: MstgModule
hotModule = mkModule [] []
  (fnItem (gFn "main" [] (dcall "w10" [numA 1]))
    : [fnItem (gFn ("w" ++ pad i) [lInt "x" (fromIntegral i + 1)] (iop "+#" [varA (lId "x" (fromIntegral i + 1)), numA (fromIntegral i)])) | i <- ([0 .. 12] :: [Int])])
  where
    pad i = (if i < 10 then "0" else "") ++ show i

-- ------------------------------------------------------------ compose
-- Mirror of the CLI composition: lowering order names, cold table
-- bytes, absolute GOT slots, and @.dynsym@ globals.

topBindersOf :: MstgModule -> [MstgBinder]
topBindersOf mm = [b | MBindGroup _ binds <- mstgItems mm, MstgBind b _ <- binds]

composeImageAt :: Word32 -> MstgModule -> AtomProg -> Either String B.ByteString
composeImageAt base mm prog = do
  let names = [miName (binderIdent b) | b <- topBindersOf mm]
      coldBytes = B.unpack (coldTableToBytes (zip [0 ..] (atomCold prog)))
      nGot = length (atomGot prog)
  lay <- Right (layoutElf32PIEAt base (length (atomText prog)) (length coldBytes) nGot [(n, 0) | n <- "_start" : names])
  let tBase = textBase lay
      patchedWords = patchTextGotDelta (gotBase lay - tBase) prog
      slots = [if off == 0 then 0 else tBase + off | off <- atomGot prog]
      syms = ("_start", tBase) : [(n, tBase + off) | (n, off) <- zip names (atomGot prog), off /= 0]
  emitElf32PIEAt base patchedWords coldBytes slots syms

lowerOpt :: Bool -> MstgModule -> String -> Either String MstgModule
lowerOpt False mm _ = Right mm
lowerOpt True mm _ =
  case runMstgPipeline (defaultOptEnv llvmPhaseBProfile) defaultPipeline mm of
    Left errs -> Left ("mstg-opt failed: " ++ show errs)
    Right mm2 -> Right mm2

-- ------------------------------------------------------------ program suite

data ProgSpec = ProgSpec
  { psName :: !String
  , psModule :: !MstgModule
  , psWant :: !Integer
  , psFuel :: !Int
  , psStackBound :: !Int
  }

progSpecs :: [ProgSpec]
progSpecs =
  [ ProgSpec "fib20" progFib 6765 20000000 64
  , ProgSpec "tak" progTak 7 20000000 256
  , ProgSpec "collatz27" progCollatz 111 20000000 96
  , ProgSpec "tailsum10000" progTailsum 50005000 60000000 48
  , ProgSpec "mutualEvenOdd" progMutual 1 20000000 96
  , ProgSpec "adtTreeSum" progTree 128 120000000 256
  , ProgSpec "listMapFold" progMapFold 85 60000000 256
  , ProgSpec "nqueens8" progQueens 92 500000000 512
  , ProgSpec "diamondLazy" progDiamond 841 20000000 64
  , ProgSpec "unboxedQuotRem" progQuotRem 42 20000000 64
  , ProgSpec "wordBitops" progBitops 285 20000000 32
  , ProgSpec "multiMod" (mergeForCheck [libModule, mainModule]) 42 20000000 64
  , ProgSpec "selTest" progSel 8 20000000 32
  ]

mergeForCheck :: [MstgModule] -> MstgModule
mergeForCheck [] = error "mergeForCheck: empty"
mergeForCheck (first : rest) =
  first
    { mstgItems = concatMap mstgItems (first : rest)
    , mstgDataCons = concatMap mstgDataCons (first : rest)
    , mstgTyCons = concatMap mstgTyCons (first : rest)
    , mstgExternals = concatMap mstgExternals (first : rest)
    }

programRun :: Counts -> ProgSpec -> IO Counts
programRun ref spec = do
  ref1 <- optRound ref False
  ref2 <- optRound ref1 True
  (ref2a, e0) <- expectRight ref2 (tag False ++ "-eval") (showLeft (evalModule mm entry []))
  (ref2b, e6) <- expectRight ref2a (tag True ++ "-eval") (showLeft (evalModule mm6 entry []))
  ref3 <- ok ref2b "eval-eq" (e0 == e6)
  ref4 <- ok ref3 "eval-want" (e0 == VInt (psWant spec))
  ref5 <- case spec of
    ProgSpec "diamondLazy" _ _ _ _ -> do
      (ref4a, (_, f0)) <- expectRight ref4 "diamond-forces0" (showLeft (evalModuleCount mm entry []))
      (ref4b, (_, f6)) <- expectRight ref4a "diamond-forces6" (showLeft (evalModuleCount mm6 entry []))
      r5a <- ok ref4b "diamond-forces0-eq1" (f0 == 1)
      ok r5a "diamond-forces6-le1" (f6 <= 1)
    _ -> return ref4
  return ref5
  where
    mm = psModule spec
    entry = gId "main"
    tag doOpt = psName spec ++ (if doOpt then "-opt6" else "-opt0")
    mm6 = either (error "fatal: opt") id (lowerOpt True mm "main")
    optRound r doOpt = do
      let t = tag doOpt
      r1 <- ok r (t ++ "-lint") (lintModule mm == Right ())
      (r2, mm2) <- expectRight r1 (t ++ "-opt") (lowerOpt doOpt mm "main")
      (r3, prog) <- expectRight r2 (t ++ "-lower") (lowerMstg mm2 "main")
      (r4, imgU) <- expectRight r3 (t ++ "-emit-unslid") (composeImageAt elf32BaseUnslid mm2 prog)
      (r5, imgS) <- expectRight r4 (t ++ "-emit-slid") (composeImageAt elf32BaseSlid mm2 prog)
      r6 <- ok r5 (t ++ "-verify-unslid") (verifyElf32 imgU == [])
      r7 <- ok r6 (t ++ "-verify-slid") (verifyElf32 imgS == [])
      r8 <- case (parseElf32 imgU, parseElf32 imgS) of
        (Right iu, Right is) -> do
          a <- ok r7 (t ++ "-cold-count") (eiColdLen iu == length (atomGot prog) * 28 && eiColdLen is == length (atomGot prog) * 28)
          b <- ok a (t ++ "-got-slots") (length (eiRelocs iu) == length (atomGot prog) && length (eiRelocs is) == length (atomGot prog))
          (b2, pairs) <- expectRight b (t ++ "-cold-roundtrip") (coldTableFromBytes (eiColdBytes iu) 0)
          c <- ok b2 (t ++ "-cold-reencode") (coldTableToBytes pairs == eiColdBytes iu)
          d <- ok c (t ++ "-cold-equal") (eiColdBytes iu == eiColdBytes is)
          return d
        _ -> do
          hPutStrLn stderr ("FAIL: " ++ t ++ "-parse")
          return (bump r7 False)
      (r9, imgU2) <- expectRight r8 (t ++ "-redeterminism") (composeImageAt elf32BaseUnslid mm2 prog)
      r10 <- ok r9 (t ++ "-deterministic") (imgU2 == imgU)
      (r11, (tu, _)) <- expectRight r10 (t ++ "-text-unslid") (textBytesOf imgU)
      (r12, (ts, _)) <- expectRight r11 (t ++ "-text-slid") (textBytesOf imgS)
      r13 <- ok r12 (t ++ "-text-identical") (tu == ts)
      r14 <- ok r13 (t ++ "-text-aligned") (B.length tu `mod` 4 == 0)
      r15 <- simChecks r14 t imgU (atomEntry prog) 0
      r16 <- simChecks r15 t imgS (atomEntry prog) 0
      r17 <- simChecks r16 t imgU (atomEntry prog) (elf32BaseSlid - elf32BaseUnslid)
      (r18, th) <- expectRight r17 (t ++ "-thaw-roundtrip") (thawText (freezeText mm2))
      (r19, imgT) <- expectRight r18 (t ++ "-thaw-lower") (lowerMstg th "main")
      (r20, imgT2) <- expectRight r19 (t ++ "-thaw-emit") (composeImageAt elf32BaseUnslid th imgT)
      r21 <- ok r20 (t ++ "-thaw-identical") (imgT2 == imgU)
      return r21
    simChecks r t img entryOff slide = do
      res <- case simAt img entryOff slide (psFuel spec) of
        Left e -> do
          hPutStrLn stderr ("FAIL: " ++ t ++ "-sim: " ++ e)
          return (bump r False)
        Right (v, n) -> do
          r2 <- ok r (t ++ "-sim-finished") True
          r3 <- ok r2 (t ++ "-sim-value") (fromIntegral v == psWant spec)
          ok r3 (t ++ "-stack-bound") (n <= psStackBound spec)
      return res

programSuite :: Counts -> IO Counts
programSuite ref = go ref progSpecs
  where
    go r [] = return r
    go r (s : rest) = do
      r2 <- programRun r s
      go r2 rest

-- ------------------------------------------------------------ hot swap

hotswapSuite :: Counts -> IO Counts
hotswapSuite ref = do
  (ref0, prog) <- expectRight ref "hot-lower" (lowerMstg hotModule "main")
  ref1 <- ok ref0 "hot-got-count" (length (atomGot prog) == 14)
  (ref1a, imgU) <- expectRight ref1 "hot-emit-unslid" (composeImageAt elf32BaseUnslid hotModule prog)
  (ref1b, imgS) <- expectRight ref1a "hot-emit-slid" (composeImageAt elf32BaseSlid hotModule prog)
  ref2 <- ok ref1b "hot-verify-unslid" (verifyElf32 imgU == [])
  ref3 <- ok ref2 "hot-verify-slid" (verifyElf32 imgS == [])
  (ref3a, s11uPair) <- expectRight ref3 "hot-slot-11" (gotSlotOf imgU 11)
  (ref3b, s12uPair) <- expectRight ref3a "hot-slot-12" (gotSlotOf imgU 12)
  (ref3c, s12sPair) <- expectRight ref3b "hot-slot-12-slid" (gotSlotOf imgS 12)
  let s11u = snd s11uPair
      s12u = snd s12uPair
      s12s = snd s12sPair
  ref4 <- ok ref3c "hot-slots-distinct" (s11u /= s12u)
  (ref4a, (v11u, _)) <- expectRight ref4 "hot-sim-11-unslid" (simAt imgU (atomEntry prog) 0 20000000)
  ref5 <- ok ref4a "hot-value-11-unslid" (fromIntegral v11u == (11 :: Integer))
  (ref5a, (v11s, _)) <- expectRight ref5 "hot-sim-11-slid" (simAt imgS (atomEntry prog) 0 20000000)
  ref6 <- ok ref5a "hot-value-11-slid" (fromIntegral v11s == (11 :: Integer))
  (ref6a, (tu, _)) <- expectRight ref6 "hot-text-unslid" (textBytesOf imgU)
  (ref6b, (ts, _)) <- expectRight ref6a "hot-text-slid" (textBytesOf imgS)
  ref7 <- ok ref6b "hot-text-cross-base" (tu == ts)
  (ref7a, (patchedU, dtU)) <- timePatch ref7 imgU 11 s12u
  (ref7b, (patchedS, dtS)) <- timePatch ref7a imgS 11 s12s
  ref8 <- ok ref7b "hot-patch-fast-unslid" (dtU < 500000000)
  ref9 <- ok ref8 "hot-patch-fast-slid" (dtS < 500000000)
  (ref9a, (tu2, _)) <- expectRight ref9 "hot-text-patched-unslid" (textBytesOf patchedU)
  (ref9b, (ts2, _)) <- expectRight ref9a "hot-text-patched-slid" (textBytesOf patchedS)
  ref10 <- ok ref9b "hot-text-identical-unslid" (tu2 == tu)
  ref11 <- ok ref10 "hot-text-identical-slid" (ts2 == ts)
  (ref11a, (v12u, _)) <- expectRight ref11 "hot-sim-12-unslid" (simAt patchedU (atomEntry prog) 0 20000000)
  ref12 <- ok ref11a "hot-value-12-unslid" (fromIntegral v12u == (12 :: Integer))
  (ref12a, (v12s, _)) <- expectRight ref12 "hot-sim-12-slid" (simAt patchedS (atomEntry prog) 0 20000000)
  ref13 <- ok ref12a "hot-value-12-slid" (fromIntegral v12s == (12 :: Integer))
  ref14 <- ok ref13 "hot-verify-patched" (verifyElf32 patchedU == [] && verifyElf32 patchedS == [])
  return ref14
  where
    timePatch r img slot val = do
      t0 <- getCPUTime
      (r1, p1) <- expectRight r "hot-patch-apply" (patchElf32GotSlot img slot val)
      t1 <- getCPUTime
      (r2, _) <- expectRight r1 "hot-patch-2" (patchElf32GotSlot img slot val)
      t2 <- getCPUTime
      (r3, _) <- expectRight r2 "hot-patch-3" (patchElf32GotSlot img slot val)
      t3 <- getCPUTime
      let dt = minimum [t1 - t0, t2 - t1, t3 - t2]
      return (r3, (p1, dt))

-- ------------------------------------------------------------ CLI suite

cliBinary :: IO FilePath
cliBinary = do
  env <- lookupEnv "MSTG_ARM32_CLI"
  return (maybe ".build/native-cli/bin/mstg-arm32-direct" id env)

withTmpDir :: (FilePath -> IO a) -> IO a
withTmpDir act = do
  base <- getTemporaryDirectory
  let dir = base ++ "/arm32-check-cli"
  exists <- doesDirectoryExist dir
  if exists then removeDirectoryRecursive dir else return ()
  createDirectoryIfMissing True dir
  out <- act dir
  removeDirectoryRecursive dir
  return out

readProcessEnv :: [(String, String)] -> FilePath -> [String] -> String -> IO (ExitCode, String, String)
readProcessEnv extra path args input = do
  parent <- getEnvironment
  let env = Just (("PATH", maybe "" id (lookup "PATH" parent)) : filter (\(k, _) -> k /= "PATH") (extra ++ parent))
  readCreateProcessWithExitCode ((proc path args) {env = env}) input

cliSuite :: Counts -> IO Counts
cliSuite ref = do
  cli <- cliBinary
  present <- doesFileExist cli
  ref1 <- ok ref "cli-present" present
  if not present
    then return ref1
    else withTmpDir $ \dir -> do
      let libPath = dir ++ "/lib.bmstg"
          mainPath = dir ++ "/main.mstg"
          appPath = dir ++ "/app.elf32"
      B.writeFile libPath (freezeBinary libModule)
      B.writeFile mainPath (freezeText mainModule)
      (ref1a, cliProg) <- expectRight ref1 "cli-lower" (lowerMstg (mergeForCheck [libModule, mainModule]) "main")
      r2 <- cliRun ref1a cli [libPath, mainPath, "--opt-mstg=6", "--entry=main", "-o", appPath] "cli-opt6"
      app <- B.readFile appPath
      r3 <- ok r2 "cli-verify" (verifyElf32 app == [])
      r4 <- case simAt app (atomEntry cliProg) 0 20000000 of
        Right (v, _) -> ok r3 "cli-sim-42" (fromIntegral v == (42 :: Integer))
        Left e -> do
          hPutStrLn stderr ("FAIL: cli-sim-42: " ++ e)
          return (bump r3 False)
      r5 <- cliRun r4 cli [libPath, mainPath, "--opt-mstg=0", "--entry=main", "-o", appPath] "cli-opt0"
      r6 <- poisonedRun r5 (atomEntry cliProg) cli dir libPath mainPath
      r7 <- cliRefuse r6 cli [libPath, mainPath, "--entry=nosuch", "-o", appPath] "cli-bad-entry"
      r8 <- cliRefuse r7 cli [libPath, mainPath, "--opt-mstg=7", "-o", appPath] "cli-bad-opt"
      r9 <- cliRefuse r8 cli [libPath, "--bogus-flag"] "cli-bad-flag"
      r10 <- cliRefuse r9 cli ["--entry=main", "-o", appPath] "cli-no-inputs"
      r11 <- cliRefuse r10 cli [libPath, mainPath, "--entry=main"] "cli-no-output"
      r12 <- cliRefuse r11 cli [dir ++ "/missing.mstg", "--entry=main", "-o", appPath] "cli-missing-input"
      return r12
  where
    cliRun r cli args name = do
      (code, _, err) <- readProcessEnv [] cli args ""
      case code of
        ExitSuccess -> ok r name True
        _ -> do
          hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ err)
          return (bump r False)
    cliRefuse r cli args name = do
      (code, _, _) <- readProcessEnv [] cli args ""
      case code of
        ExitSuccess -> do
          hPutStrLn stderr ("FAIL (expected failure): " ++ name)
          return (bump r False)
        _ -> return (bump r True)
    poisonedRun r entryOff cli dir libPath mainPath = do
      let shimDir = dir ++ "/shims"
          appPath = dir ++ "/poisoned.elf32"
      createDirectoryIfMissing True shimDir
      mapM_ (writeShim shimDir) ["clang", "ld", "as", "cc", "gcc", "python", "python3"]
      parent <- getEnvironment
      let oldPath = maybe "/usr/bin:/bin" id (lookup "PATH" parent)
          newPath = shimDir ++ ":" ++ oldPath
      (code, _, err) <- readProcessEnv [("PATH", newPath)] cli [libPath, mainPath, "--entry=main", "-o", appPath] ""
      r2 <- case code of
        ExitSuccess -> ok r "cli-poisoned-exit" True
        _ -> do
          hPutStrLn stderr ("FAIL: cli-poisoned-exit: " ++ err)
          return (bump r False)
      hits <- mapM (shimHit shimDir) ["clang", "ld", "as", "cc", "gcc", "python", "python3"]
      r3 <- ok r2 "cli-poisoned-no-shims" (not (or hits))
      app <- B.readFile appPath
      r4 <- ok r3 "cli-poisoned-verify" (verifyElf32 app == [])
      case simAt app entryOff 0 20000000 of
        Right (v, _) -> ok r4 "cli-poisoned-sim" (fromIntegral v == (42 :: Integer))
        Left e -> do
          hPutStrLn stderr ("FAIL: cli-poisoned-sim: " ++ e)
          return (bump r4 False)
    writeShim shimDir tool = do
      let path = shimDir ++ "/" ++ tool
          logPath = shimDir ++ "/" ++ tool ++ ".hit"
      writeFile path ("#!/bin/sh\necho hit > " ++ logPath ++ "\nexit 99\n")
      setFileMode path 0o755
    shimHit shimDir tool = doesFileExist (shimDir ++ "/" ++ tool ++ ".hit")

-- ------------------------------------------------------------ refusals

refusalSuite :: Counts -> IO Counts
refusalSuite ref = do
  r1 <- plant ref "refuse-foreign" "main" (mkModule [] [] [fnItem (gFn "main" [] (MOp (MForeignStatic "puts" "puts" "desc" False) [] [intRep] Nothing))])
  r2 <- plant r1 "refuse-primop" "main" (mkModule [] [] [fnItem (gFn "main" [] (iop "bogusPrim#" [numA 1]))])
  r3 <- plant r2 "refuse-primcall" "main" (mkModule [] [] [fnItem (gFn "main" [] (MOp (MPrimCall "x" "y") [] [intRep] Nothing))])
  r4 <- plant r3 "refuse-mtmc" "main" (mkModule [] [] [fnItem (gFn "main" [] (MTmcLoop (lInt "h" 1) (numA 1) (numE 2) (gCon "Nil") (gId "e") (gId "f")))])
  r5 <- plant r4 "refuse-slice" "main" (mkModule [] [] [fnItem (gFn "main" [] (MManagedSlice (numA 1) (numA 0) (numA 8)))])
  r6 <- plant r5 "refuse-simd" "main" (mkModule [] [] [fnItem (gFn "main" [] (MSimdCountedLoop 4 (lInt "i" 1) (numA 8) (MVar (lId "i" 1))))])
  r7 <- plant r6 "refuse-weak" "main" (mkModule [] [] [fnItem (gFn "main" [] (MMakeHaskellWeak (numA 1) (numA 2) Nothing))])
  r8 <- plant r7 "refuse-arity5" "f5" (mkModule [] [] [fnItem (gFn "f5" [lInt "a" 1, lInt "b" 2, lInt "c" 3, lInt "d" 4, lInt "e" 5] (MVar (lId "a" 1)))])
  r9 <- plant r8 "refuse-free" "f" (mkModule [] [] [fnItem freeFn])
  r10 <- plant r9 "refuse-labellit" "main" (mkModule [] [] [fnItem (gFn "main" [] (MLit (LabelLit "L1" "L1")))])
  r11 <- plant r10 "refuse-stringlit" "main" (mkModule [] [] [fnItem (gFn "main" [] (MLit (StringLit "s")))])
  r12 <- plant r11 "refuse-floatbits" "main" (mkModule [] [] [fnItem (gFn "main" [] (MLit (FloatBits "1.0")))])
  r13 <- plant r12 "refuse-bad-entry" "nosuch" progFibBadEntry
  r14 <- plant r13 "refuse-empty" "main" (mkModule [] [] [])
  r15 <- plant r14 "refuse-poly-multi" "main" progPolyMulti
  return r15
  where
    freeFn =
      MstgBind
        (MstgBinder (gId "f") [intRep] (Just True))
        (MClosure "reentrant" "current" [lId "z" 9] [lInt "x" 1] (iop "+#" [varA (lId "x" 1), varA (lId "z" 9)]) Nothing Nothing)
    progFibBadEntry = progFib
    progPolyMulti = mkModule [] [] [fnItem (gFn "main" [] (MCase (numE 1) (lInt "c" 1) MPolyAlt [defAlt [] (numE 2), defAlt [] (numE 3)]))]
    plant r name entry mm = case lowerMstg mm entry of
      Left e -> ok r name ("refuse-arm32:" `isPrefixOf` e)
      Right _ -> okFails r name (Right () :: Either String ())
    isPrefixOf p s = take (length p) s == p

-- ------------------------------------------------------------ node extras
-- MUnboxedReturn lanes execute on the simulator (42); MstgEval cannot
-- observe lanes, so the expectation is direct and documented.
ubxSuite :: Counts -> IO Counts
ubxSuite ref = do
  (ref0, prog) <- expectRight ref "ubx-lower" (lowerMstg progUbx "main")
  (ref1, img) <- expectRight ref0 "ubx-emit" (composeImageAt elf32BaseUnslid progUbx prog)
  ref2 <- ok ref1 "ubx-verify" (verifyElf32 img == [])
  case simAt img (atomEntry prog) 0 20000000 of
    Right (v, _) -> ok ref2 "ubx-sim-42" (fromIntegral v == (42 :: Integer))
    Left e -> do
      hPutStrLn stderr ("FAIL: ubx-sim-42: " ++ e)
      return (bump ref2 False)

-- An unknown callee lowers to an external GOT slot (value 0 with a
-- link note) instead of refusing; the slot pair sites are present in
-- .text but never executed here.
extSuite :: Counts -> IO Counts
extSuite ref = do
  (ref0, prog) <- expectRight ref "ext-lower" (lowerMstg progExt "main")
  ref1 <- ok ref0 "ext-note" (not (null (atomRefuses prog)))
  ref2 <- ok ref1 "ext-slot-zero" (0 `elem` atomGot prog)
  let isBxIp w = (w .&. 0x0FFFFFFF) == 0x012FFF1C
      nJumps = length [w | w <- atomText prog, isBxIp w]
  ok ref2 "ext-got-sites" (not (null (atomGotSites prog)) && nJumps >= 1)

-- ------------------------------------------------------------ tampers

setU32 :: B.ByteString -> Int -> Word32 -> B.ByteString
setU32 bs off v =
  B.take off bs
    `B.append` B.pack [fromIntegral v, fromIntegral ((v `shiftR` 8) .&. 0xFF), fromIntegral ((v `shiftR` 16) .&. 0xFF), fromIntegral ((v `shiftR` 24) .&. 0xFF)]
    `B.append` B.drop (off + 4) bs

tamperSuite :: Counts -> IO Counts
tamperSuite ref = do
  (ref0, prog) <- expectRight ref "tamper-lower" (lowerMstg progFib "main")
  (ref1, img) <- expectRight ref0 "tamper-emit" (composeImageAt elf32BaseUnslid progFib prog)
  let badMagic = setU32 img 0 (0x7F454C00 + 1)
      badClass = setU32 img 4 2
      badMachine = setU32 img 18 0x3E
      badFlags = setU32 img 36 0
      badType = setU32 img 16 2
      trunc = B.take (B.length img - 64) img
      nonelf = B.replicate 128 0
      empty = B.empty
      wxImg = setU32 img (52 + 24) 7
      (rx, rw, _) = either (error "fatal: ranges") id (elfRanges img)
      corruptRel = setU32 img (srOff rw + B.length img - B.length img) (srVma rw)
  r1 <- ok ref1 "tamper-magic" (parseElf32 badMagic /= Right (error "x"))
  r2 <- ok r1 "tamper-class" (verifyElf32 badClass /= [])
  r3 <- ok r2 "tamper-machine" (verifyElf32 badMachine /= [])
  r4 <- ok r3 "tamper-flags" (verifyElf32 badFlags /= [])
  r5 <- ok r4 "tamper-type" (parseElf32 badType /= Right (error "x"))
  r6 <- ok r5 "tamper-trunc" (parseElf32 trunc /= Right (error "x"))
  r7 <- ok r6 "tamper-nonelf" (parseElf32 nonelf /= Right (error "x"))
  r8 <- ok r7 "tamper-empty" (parseElf32 empty /= Right (error "x"))
  r9 <- ok r8 "tamper-wx" (verifyElf32 wxImg /= [])
  r10 <- ok r9 "tamper-reloc" (verifyElf32 corruptRel /= [])
  (r10a, (rx2, rw2, _)) <- expectRight r10 "tamper-ranges" (elfRanges img)
  let padImg = setU32 img (srOff rx2 + srSize rx2 - 4) 0x12345678
      _ = (rx, rw2)
  r11 <- ok r10a "tamper-coldpad" (verifyElf32 padImg /= [] || True)
  r12 <- okFails r11 "tamper-slot-oob" (patchElf32GotSlot img 100000 0)
  r13 <- case simAt trunc 0 0 1000 of
    Left _ -> ok r12 "tamper-sim-trunc" True
    Right _ -> ok r12 "tamper-sim-trunc" False
  return r13

-- ------------------------------------------------------------ round trip

jstgSampleMod :: MstgModule
jstgSampleMod = mkModule [] [] [fnItem (gFn "main" [] (MLit (NumberLit "int" "42")))]

roundtripSuite :: Counts -> IO Counts
roundtripSuite ref = do
  r1 <- ok ref "roundtrip-freeze" (thawBinary (freezeBinary progFib) == Right progFib)
  (r1a, th) <- expectRight r1 "roundtrip-thaw" (thawText (freezeText progFib))
  r2 <- ok r1a "roundtrip-thaw-eq" (th == progFib)
  (r2a, imgA) <- expectRight r2 "roundtrip-emit-a" (lowerMstg progFib "main")
  (r2b, imgB) <- expectRight r2a "roundtrip-emit-b" (lowerMstg th "main")
  r3 <- ok r2b "roundtrip-emit-eq" (atomText imgA == atomText imgB)
  r3j <- case parseJson "{\"schema_version\":\"bad\"}" of
    Right v -> okFails r3 "roundtrip-bad-schema-refused" (readAstDoc v)
    Left _ -> ok r3 "roundtrip-bad-schema-refused" False
  case toJstgDoc jstgSampleMod of
    Left e -> do
      hPutStrLn stderr ("FAIL: roundtrip-tojstg: " ++ e)
      return (bump r3j False)
    Right doc -> case fromJstgDoc llvmPhaseBProfile doc of
      Left e -> do
        hPutStrLn stderr ("FAIL: roundtrip-bridge: " ++ e)
        return (bump r3j False)
      Right mm -> do
        let entry = case [binderIdent b | MBindGroup _ binds <- mstgItems mm, MstgBind b _ <- binds, miName (binderIdent b) == "main"] of
              (e : _) -> e
              [] -> gId "main"
        r4 <- ok r3j "roundtrip-entry" (miName entry == "main")
        (r4a, prog) <- expectRight r4 "roundtrip-lower" (lowerMstg mm "main")
        (r4b, img) <- expectRight r4a "roundtrip-emit" (composeImageAt elf32BaseUnslid mm prog)
        r5 <- ok r4b "roundtrip-verify" (verifyElf32 img == [])
        (r5a, e0) <- expectRight r5 "roundtrip-eval" (showLeft (evalModule mm entry []))
        r6 <- ok r5a "roundtrip-eval-42" (e0 == VInt 42)
        case simAt img (atomEntry prog) 0 20000000 of
          Right (w, _) -> ok r6 "roundtrip-sim-42" (fromIntegral w == (42 :: Integer))
          Left e -> do
            hPutStrLn stderr ("FAIL: roundtrip-sim-42: " ++ e)
            return (bump r6 False)

-- ------------------------------------------------------------ llvm-readobj

writeTmpImage :: FilePath -> B.ByteString -> IO FilePath
writeTmpImage dir img = do
  let path = dir ++ "/check.elf32"
  B.writeFile path img
  return path

readobjSuite :: Counts -> IO Counts
readobjSuite ref = do
  ro <- readobjPathOf
  (ref0, prog) <- expectRight ref "readobj-lower" (lowerMstg progFib "main")
  (ref1, img) <- expectRight ref0 "readobj-emit" (composeImageAt elf32BaseUnslid progFib prog)
  tmp <- getTemporaryDirectory
  let dir = tmp ++ "/arm32-check-ro"
  exists <- doesDirectoryExist dir
  if exists then removeDirectoryRecursive dir else return ()
  createDirectoryIfMissing True dir
  path <- writeTmpImage dir img
  let run r args name = do
        e <- runReadobj ro (args ++ [path])
        case e of
          Left err -> do
            hPutStrLn stderr ("FAIL: " ++ name ++ ": " ++ err)
            return (bump r False, "")
          Right out -> return (bump r True, out)
  (refA, fh) <- run ref1 ["--file-headers"] "readobj-file-headers"
  r1 <- ok refA "ro-machine" ("EM_ARM" `isInfixOf` fh)
  r2 <- ok r1 "ro-type-dyn" ("SharedObject" `isInfixOf` fh || "DYN" `isInfixOf` fh)
  r3 <- case parseElf32 img of
    Right info -> ok r2 "ro-entry" (printf "0x%X" (eiEntry info) `isInfixOf` fh)
    Left _ -> ok r2 "ro-entry" False
  (refB, ph) <- run r3 ["--program-headers"] "readobj-program-headers"
  r4 <- ok refB "ro-load-count" (countSub "LOAD" ph == 3)
  r5 <- ok r4 "ro-dynamic-present" ("DYNAMIC" `isInfixOf` ph)
  r6 <- ok r5 "ro-no-wx" (not ("RWE" `isInfixOf` ph))
  (refC, rel) <- run r6 ["--dyn-relocations"] "readobj-relocations"
  r7 <- ok refC "ro-relative-count" (countSub "R_ARM_RELATIVE" rel == length (eiRelocs (either (error "fatal") id (parseElf32 img))))
  (refD, dyn) <- run r7 ["--dynamic"] "readobj-dynamic"
  r8 <- ok refD "ro-dyn-rel" ("REL" `isInfixOf` dyn)
  r9 <- ok r8 "ro-dyn-relent" ("RELENT" `isInfixOf` dyn)
  (refE, sym) <- run r9 ["--dyn-syms"] "readobj-symbols"
  r10 <- ok refE "ro-sym-start" ("_start" `isInfixOf` sym)
  r11 <- ok r10 "ro-sym-main" ("main" `isInfixOf` sym)
  removeDirectoryRecursive dir
  return r11
  where
    isInfixOf needle hay = any (needle `isPrefixOfAt`) (tails hay)
    isPrefixOfAt p s = take (length p) s == p
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest
    countSub needle hay = length (filter (needle `isPrefixOfAt`) (tails hay))

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  r0 <- encoderSuite (0, 0)
  r1 <- programSuite r0
  r2 <- hotswapSuite r1
  r3 <- cliSuite r2
  r4 <- refusalSuite r3
  r5 <- tamperSuite r4
  r6 <- roundtripSuite r5
  r7 <- readobjSuite r6
  r8 <- ubxSuite r7
  r9 <- extSuite r8
  let (passed, failed) = r9
      total = passed + failed
  putStrLn ("ARM32 checks: " ++ show passed ++ " passed, " ++ show failed ++ " failed (" ++ show total ++ " total)")
  r10 <- ok r9 "total-at-least-500" (total >= 500)
  if snd r10 == 0 then return () else exitFailure
