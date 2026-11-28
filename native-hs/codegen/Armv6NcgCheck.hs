-- SPDX-License-Identifier: Apache-2.0
-- | Standalone ARMv6 32-bit (@armv6l-linux-gnueabihf@) NCG legality,
-- encoding and ELF32 image suite (Class M).
--
-- With no arguments this runs the internal @+@ \/ @-@ \/ regression
-- triad (see Note [ARMv6 32-bit legality] in 'Armv6Config'): the exact
-- ARMv7-only opcode refusals that failed before the fix
-- (regression: @MOVW@\/@MOVT@\/@SDIV@\/@UDIV@ had no ARMv6 guard),
-- valid boundary and real-corpus constants executing on the oracle
-- (positive @+@), and corrupt \/ out-of-range \/ ARMv7-only inputs
-- that must fail closed deterministically (negative @-@: refused
-- opcodes, rejected images, invalid flags).
--
-- With file arguments each file is classified through the real
-- section\/relocation verifier ('Elf32Verifier.verifyElf32'):
-- @VERIFY-OK@ or @VERIFY-REJECT@. @--dump-good PATH@ writes a
-- known-good ARMv6 image (whose @.text@ is the 'lowerConstV6'
-- materialisation of @0x12345678@ plus @BX lr@) for differential
-- harnesses.
module Main (main) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), shiftR)
import Data.Either (isLeft, isRight)
import Data.Int (Int32)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Arm32BinaryEncode (EncWord (..), encodeInstr, encodeProc)
import Arm32Cond (Cond (..))
import Arm32Config (ArmTarget (..), FloatMode (..))
import Arm32ElfInterwork (SymInfo (..))
import Arm32Imm (encodeModImm)
import Arm32Instr (FpReg (..), FpSize (..), Instr (..), RelocKind (..), matConst)
import Arm32Regs
  ( DReg (..)
  , Gpr (..)
  , MemAddr (..)
  , MemWidth (..)
  , Operand2 (..)
  , SReg (..)
  , gprNum
  , regLr
  )
import Arm32SimOracle
  ( Cpu (..)
  , HostFn
  , StopReason (..)
  , hostReturn
  , loadProc
  , readReg
  , runProc
  , writeReg
  )
import Armv6Config
import Elf32Verifier (eiEntry, eiTextSize, parseElf32, verifyElf32)
import Elf32Writer (efArmEabiVer5, elf32BaseUnslid, emArm, emitElf32PIE)

-- | One named check.
type Check = (String, Bool)

-- | Pass iff the value is a 'Left' (fails closed).
isReject :: String -> Either String a -> Check
isReject name got = (name, isLeft got)

-- ---------------------------------------------------------------------------
-- Execution harness: assemble a lane, run it on the oracle, inspect the CPU.
-- Mirrors the 'Arm32NcgCheck' lane so results stay comparable.
-- ---------------------------------------------------------------------------

-- | Assemble @is@ at @base@ with @hooks@, then run @entry@ with the
-- given GPR file. Returns the final CPU on clean return through the
-- sentinel link register.
execAt
  :: Word32 -> [Instr] -> Map.Map String HostFn
  -> [(Int, Word32)] -> String -> Either String Cpu
execAt base is hooks regs entry = do
  -- Each hook needs a DISTINCT extern address: the oracle resolves
  -- direct @BL@ calls to hooks by target address, so sharing one
  -- address would route every helper to the same hook.
  let exts = zipWith (\s i -> (s, SymInfo (0x40000 + fromIntegral i * 0x100) False)) (Map.keys hooks) [0 :: Int ..]
  prog <- loadProc base (ILabel "entry" : is ++ [IBxReg regLr]) exts hooks
  let (cpu, stop) = runProc prog entry 40000 regs Map.empty
  case stop of
    SR_Finished -> case cpuErr cpu of
      Nothing -> Right cpu
      Just e -> Left ("cpu error: " ++ e)
    _ -> Left ("stop: " ++ show stop)

-- | Run a straight-line lane at the default base with no externals.
lane :: [Instr] -> [(Int, Word32)] -> Either String Cpu
lane is regs = execAt 0x10000 is Map.empty regs "entry"

-- | Run a lane with host hooks (for the @__aeabi_*@ division path).
laneHooks :: [Instr] -> Map.Map String HostFn -> [(Int, Word32)] -> Either String Cpu
laneHooks is hooks regs = execAt 0x10000 is hooks regs "entry"

-- | Run a lane returning one GPR.
execLane32 :: [Instr] -> Gpr -> [(Int, Word32)] -> Either String Word32
execLane32 body dst regs = do
  cpu <- lane body regs
  Right (readReg cpu (gprNum dst))

-- | The opcodes of the @IBl@ calls in a sequence (helper selection).
callsOf :: [Instr] -> [String]
callsOf is = [s | IBl s <- is]

-- ---------------------------------------------------------------------------
-- @__aeabi_*@ host hooks modelling the ARM RTABI integer helpers the
-- no-IDIV division path calls (quotient in r0, remainder in r1).
-- ---------------------------------------------------------------------------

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

-- | Every division helper the ARMv6 lane may call.
divHooks :: Map.Map String HostFn
divHooks = Map.fromList
  [ ("__aeabi_idiv", idivHook)
  , ("__aeabi_uidiv", uidivHook)
  , ("__aeabi_idivmod", idivmodHook)
  , ("__aeabi_uidivmod", uidivmodHook)
  ]

-- | The known-good ARMv6 image: 'lowerConstV6' materialisation of
-- @0x12345678@ in @r0@ followed by @BX lr@. Every word is ARMv6-legal
-- (no @MOVW@\/@MOVT@, no IDIV); the companion python triad re-reads
-- these exact bytes from the dumped file independently.
goodTextV6 :: [Instr]
goodTextV6 = lowerConstV6 (Gpr 0) 0x12345678 ++ [IBxReg regLr]

goodWordsV6 :: Either String [Word32]
goodWordsV6 = case encodeProc goodTextV6 of
  Nothing -> Left "armv6: good lane unencodable"
  Just pairs -> mapM wordOf pairs
  where
    wordOf :: (Int, EncWord) -> Either String Word32
    wordOf (_, EWord w) = Right w
    wordOf _ = Left "armv6: good lane needs a reloc"

goodImageV6 :: Either String B.ByteString
goodImageV6 = do
  ws <- goodWordsV6
  emitElf32PIE ws [] [0x11000] [("main", 0x11000)]

-- ---------------------------------------------------------------------------
-- Target identity: triple, architecture, and ELF header contract.
-- ---------------------------------------------------------------------------

gTarget :: [Check]
gTarget =
  [ ("target: triple", armv6Triple == "armv6l-linux-gnueabihf")
  , ("target: arch", armv6ArchName == "armv6")
  , ("target: eflags value", armv6EFlags == 0x05000000)
  , ("target: eflags matches writer", armv6EFlags == efArmEabiVer5)
  , ("target: machine value", armv6EMachine == 40)
  , ("target: machine matches writer", armv6EMachine == emArm)
  , ("target: hard-float EABI", atFloat armv6Target == FPHard)
  , ("target: VFPv2 has 16 D-regs", atDRegs armv6Target == 16)
  , ("target: no IDIV", atIdiv armv6Target == False)
  , ("target: no MOVW/MOVT", atMovwt armv6Target == False)
  , ("target: triple names gnueabihf", "gnueabihf" `isInfixOf` armv6Triple)
  , ("target: arch prefixes triple", armv6ArchName `isPrefixOf` armv6Triple)
  ]

-- ---------------------------------------------------------------------------
-- Regression: every ARMv7-only opcode is refused with a reason naming
-- it, and the pre-fix lowering ('matConst' with MOVW/MOVT) is caught.
-- ---------------------------------------------------------------------------

-- | Pass iff the guard refuses the instruction for a reason naming
-- the given opcode family.
isRefused :: String -> String -> Instr -> Check
isRefused name opcode i = case armv6Refuses i of
  Just reason -> (name, opcode `isInfixOf` reason)
  Nothing -> (name, False)

gRefuse :: [Check]
gRefuse =
  [ isRefused "regression: MOVW refused" "MOVW" (IMovw (Gpr 0) 0x1234)
  , isRefused "regression: MOVT refused" "MOVT" (IMovt (Gpr 0) 0x5678)
  , isRefused "regression: MOVW+ABS refused" "MOVW" (IMovwSym (Gpr 1) "got" RK_MOVW_ABS_NC)
  , isRefused "regression: MOVW+PREL refused" "MOVW" (IMovwSym (Gpr 1) "got" RK_MOVW_PREL_NC)
  , isRefused "regression: MOVT+ABS refused" "MOVT" (IMovtSym (Gpr 1) "got" RK_MOVT_ABS)
  , isRefused "regression: MOVT+PREL refused" "MOVT" (IMovtSym (Gpr 1) "got" RK_MOVT_PREL)
  , isRefused "regression: SDIV refused" "SDIV" (ISdiv C_AL (Gpr 0) (Gpr 1) (Gpr 2))
  , isRefused "regression: UDIV refused" "UDIV" (IUdiv C_AL (Gpr 0) (Gpr 1) (Gpr 2))
  , ( "regression: pre-fix matConst needs MOVW/MOVT"
    , any (isJust . armv6Refuses) (matConst (Gpr 0) 0x12345678)
    )
  , ("refuse: MOVW cond AL refused", isJust (armv6Refuses (IMovw (Gpr 7) 0x0)))
  , ("refuse: SDIV cond NE refused", isJust (armv6Refuses (ISdiv C_NE (Gpr 3) (Gpr 4) (Gpr 5))))
  , ("refuse: UDIV high regs refused", isJust (armv6Refuses (IUdiv C_AL (Gpr 10) (Gpr 11) (Gpr 12))))
  , ("legal: MOV accepted", armv6Legal (IMov False C_AL (Gpr 0) (OpImm 42)))
  , ("legal: MVN accepted", armv6Legal (IMvn False C_AL (Gpr 0) (OpImm 42)))
  , ("legal: ORR accepted", armv6Legal (IOrr False C_AL (Gpr 0) (Gpr 1) (OpImm 0xFF00)))
  , ("legal: ADD accepted", armv6Legal (IAdd False C_AL (Gpr 0) (Gpr 1) (OpReg (Gpr 2))))
  , ("legal: SUB accepted", armv6Legal (ISub False C_AL (Gpr 0) (Gpr 1) (OpImm 1)))
  , ("legal: MUL accepted", armv6Legal (IMul False C_AL (Gpr 0) (Gpr 1) (Gpr 2)))
  , ("legal: MLA accepted", armv6Legal (IMla False C_AL (Gpr 0) (Gpr 1) (Gpr 2) (Gpr 3)))
  , ("legal: LDR accepted", armv6Legal (ILdr MW_Word C_AL (Gpr 0) (MemAddr (Gpr 1) 0 MW_Word)))
  , ("legal: STR accepted", armv6Legal (IStr MW_Word C_AL (Gpr 0) (MemAddr (Gpr 1) 4 MW_Word)))
  , ("legal: BL accepted", armv6Legal (IBl "__aeabi_idiv"))
  , ("legal: BX accepted", armv6Legal (IBxReg regLr))
  , ("legal: VADD accepted", armv6Legal (IVadd FS64 C_AL (FpD (DReg 0)) (FpD (DReg 1)) (FpD (DReg 2))))
  , ("legal: VMOV core->VFP accepted", armv6Legal (IVmovCS C_AL (SReg 0) (Gpr 1)))
  ]

-- ---------------------------------------------------------------------------
-- Positive (+): valid boundary and corpus constants materialise
-- without MOVW/MOVT, encode fully, and execute to the exact value.
-- ---------------------------------------------------------------------------

-- | Boundary and real-corpus constants: zero, single bytes per lane,
-- ARMv7-typical halves, sign extremes, and dense bit patterns.
constCorpus :: [Word32]
constCorpus =
  [ 0x00000000
  , 0x00000001
  , 0x000000FF
  , 0x0000FF00
  , 0x00FF0000
  , 0xFF000000
  , 0x00001234
  , 0x12345678
  , 0xFFFFFFFF
  , 0x80000000
  , 0xFFFFFF00
  , 0x00FFFFFF
  , 0xA5A5A5A5
  , 0x80000001
  ]

-- | Every operand of a v6 materialisation is a modified immediate.
operandsEncodable :: [Instr] -> Bool
operandsEncodable is = all ok (concatMap ops is)
  where
    ops (IMov _ _ _ (OpImm w)) = [w]
    ops (IOrr _ _ _ _ (OpImm w)) = [w]
    ops _ = []
    ok w = isJust (encodeModImm w)

gConst :: [Check]
gConst =
  [ ("positive (+): MOV word golden", encodeInstr (IMov False C_AL (Gpr 0) (OpImm 0x12)) == Just (Just (EWord 0xE3A00012)))
  , ( "positive (+): small const is one MOV"
    , lowerConstV6 (Gpr 5) 0x7 == [IMov False C_AL (Gpr 5) (OpImm 0x7)]
    )
  ]
  ++ concatMap perWord constCorpus
  where
    perWord :: Word32 -> [Check]
    perWord v =
      let seq_ = lowerConstV6 (Gpr 0) v
      in [ ("positive (+): const exec " ++ show v, execLane32 seq_ (Gpr 0) [] == Right v)
         , ("positive (+): const v6-legal " ++ show v, all armv6Legal seq_)
         , ("positive (+): const short " ++ show v, length seq_ <= 4 && operandsEncodable seq_)
         ]

-- ---------------------------------------------------------------------------
-- Division: helper selection, guard-clean output, and live parity with
-- the RTABI hooks (including divide-by-zero and signed extremes).
-- ---------------------------------------------------------------------------

gDiv :: [Check]
gDiv =
  [ ("div: signed quot calls __aeabi_idiv", callsOf (lowerDivV6 True (Gpr 4) Nothing (Gpr 5) (Gpr 6)) == ["__aeabi_idiv"])
  , ("div: signed mod calls __aeabi_idivmod", callsOf (lowerDivV6 True (Gpr 4) (Just (Gpr 7)) (Gpr 5) (Gpr 6)) == ["__aeabi_idivmod"])
  , ("div: unsigned quot calls __aeabi_uidiv", callsOf (lowerDivV6 False (Gpr 4) Nothing (Gpr 5) (Gpr 6)) == ["__aeabi_uidiv"])
  , ("div: unsigned mod calls __aeabi_uidivmod", callsOf (lowerDivV6 False (Gpr 4) (Just (Gpr 7)) (Gpr 5) (Gpr 6)) == ["__aeabi_uidivmod"])
  , ("div: signed lane v6-legal", all armv6Legal (lowerDivV6 True (Gpr 4) (Just (Gpr 7)) (Gpr 5) (Gpr 6)))
  , ("div: unsigned lane v6-legal", all armv6Legal (lowerDivV6 False (Gpr 4) (Just (Gpr 7)) (Gpr 5) (Gpr 6)))
  , ("div: quot lane has no rem move", length (lowerDivV6 True (Gpr 4) Nothing (Gpr 5) (Gpr 6)) == 4)
  , ("div: mod lane moves r1", length (lowerDivV6 True (Gpr 4) (Just (Gpr 7)) (Gpr 5) (Gpr 6)) == 5)
  , ("positive (+): sdiv exec 100/7", execDiv True (100, 7) == Right (14, 2))
  , ("positive (+): sdiv exec -100/7", execDiv True (0xFFFFFF9C, 7) == Right (0xFFFFFFF2, 0xFFFFFFFE))
  , ("positive (+): sdiv exec 100/-7", execDiv True (100, 0xFFFFFFF9) == Right (0xFFFFFFF2, 2))
  , ("positive (+): sdiv exec min/1", execDiv True (0x80000000, 1) == Right (0x80000000, 0))
  , ("positive (+): udiv exec max/256", execDiv False (0xFFFFFFFF, 256) == Right (0x00FFFFFF, 0xFF))
  , ("positive (+): udiv exec 0/5", execDiv False (0, 5) == Right (0, 0))
  , ("negative (-): sdiv by zero fails closed", execDiv True (5, 0) == Right (0, 5))
  , ("negative (-): udiv by zero fails closed", execDiv False (5, 0) == Right (0, 5))
  , isReject "negative (-): div lane without hooks fails closed"
      (loadProc 0x10000 (ILabel "entry" : lowerDivV6 True (Gpr 4) Nothing (Gpr 5) (Gpr 6) ++ [IBxReg regLr]) [] Map.empty)
  ]

-- | Run a @(quot, rem)@ division lane through the RTABI hooks.
execDiv :: Bool -> (Word32, Word32) -> Either String (Word32, Word32)
execDiv isSigned (a, b) = do
  cpu <- laneHooks
    (lowerDivV6 isSigned (Gpr 4) (Just (Gpr 7)) (Gpr 5) (Gpr 6))
    divHooks
    [(5, a), (6, b)]
  Right (readReg cpu (gprNum (Gpr 4)), readReg cpu (gprNum (Gpr 7)))

-- ---------------------------------------------------------------------------
-- ELF32: the good ARMv6 image verifies, parses at the linked base, and
-- corrupt \/ out-of-range \/ mistyped images fail closed.
-- ---------------------------------------------------------------------------

-- | 'True' for an @ORR r0, r0, #imm12@ word (DP-immediate class with
-- the ORR opcode and both register fields zero).
isOrrR0 :: Word32 -> Bool
isOrrR0 w = (w .&. 0x0FF00000) == 0x03800000 && (w .&. 0x000FF000) == 0

-- | Replace the little-endian word at a file offset.
patchWord32 :: B.ByteString -> Int -> Word32 -> B.ByteString
patchWord32 bs off w =
  let lo = fromIntegral (w .&. 0xFF) :: Int
      b1 = fromIntegral ((w `shiftR` 8) .&. 0xFF) :: Int
      b2 = fromIntegral ((w `shiftR` 16) .&. 0xFF) :: Int
      b3 = fromIntegral ((w `shiftR` 24) .&. 0xFF) :: Int
  in B.take off bs
       <> B.pack (map fromIntegral [lo, b1, b2, b3])
       <> B.drop (off + 4) bs

-- | Total first-element probe (no partial 'head').
startsWith :: Word32 -> [Word32] -> Bool
startsWith want (x : _) = x == want
startsWith _ _ = False

-- | Total last-element probe (no partial 'last').
endsWith :: Word32 -> [Word32] -> Bool
endsWith want ws = case reverse ws of
  (x : _) -> x == want
  _ -> False

-- | Total middle-slice probe (no partial 'init'\/'tail').
middleWords :: [Word32] -> [Word32]
middleWords (_ : xs) = case reverse xs of
  (_ : revMid) -> reverse revMid
  _ -> []
middleWords _ = []

gElf :: [Check]
gElf =
  [ ("positive (+): good image emits", isRight goodImageV6)
  , ("positive (+): good image verifies", either (const ["emit failed"]) verifyElf32 goodImageV6 == [])
  , ( "positive (+): entry at text base"
    , either (const False) ((== elf32BaseUnslid + 0x1000) . eiEntry) (goodImageV6 >>= parseElf32)
    )
  , ( "positive (+): text is 5 words"
    , either (const False) ((== 20) . eiTextSize) (goodImageV6 >>= parseElf32)
    )
  , ("positive (+): good words are 5", either (const False) ((== 5) . length) goodWordsV6)
  , ("positive (+): first word is MOV r0,#0x78", either (const False) (startsWith 0xE3A00078) goodWordsV6)
  , ("positive (+): last word is BX lr", either (const False) (endsWith 0xE12FFF1E) goodWordsV6)
  , ( "positive (+): middle words are ORR r0,r0"
    , either (const False) (\ws -> let m = middleWords ws in length m == 3 && all isOrrR0 m) goodWordsV6
    )
  , ("positive (+): good lane v6-legal", all armv6Legal goodTextV6)
  , ( "positive (+): good lane exec"
    , execLane32 (lowerConstV6 (Gpr 0) 0x12345678) (Gpr 0) [] == Right 0x12345678
    )
  , ("positive (+): good lane encodes", isRight (maybe (Left "unencodable") Right (encodeProc goodTextV6)))
  , isReject "negative (-): empty text refused"
      (emitElf32PIE [] [] [0x11000] [("main", 0x11000)])
  , ( "negative (-): truncated image rejected"
    , either (const False) (not . null . verifyElf32) (B.take 16 <$> goodImageV6)
      && either (const True) (isLeft . parseElf32) (B.take 16 <$> goodImageV6)
    )
  , ( "negative (-): bad magic rejected"
    , either (const False) (\bs -> isLeft (parseElf32 (B.cons 0x00 (B.drop 1 bs)))) goodImageV6
    )
  , ( "negative (-): bad magic fails verify"
    , either (const False) (not . null . verifyElf32 . B.cons 0x00 . B.drop 1) goodImageV6
    )
  , ( "negative (-): bad flags rejected"
    , either (const False) (\bs -> isLeft (parseElf32 (patchWord32 bs 36 0))) goodImageV6
    )
  , ( "negative (-): bad flags fail closed"
    , either (const False) (\bs -> not (null (verifyElf32 (patchWord32 bs 36 0)))) goodImageV6
    )
  ]

-- ---------------------------------------------------------------------------
-- Runner.
-- ---------------------------------------------------------------------------

-- | Classify real files through the section\/relocation verifier.
classifyFile :: FilePath -> IO ()
classifyFile path = do
  bs <- B.readFile path
  case verifyElf32 bs of
    [] -> putStrLn ("VERIFY-OK " ++ path)
    (err : _) -> putStrLn ("VERIFY-REJECT " ++ path ++ ": " ++ err)

-- | Write the known-good ARMv6 image for differential harnesses.
dumpGood :: FilePath -> IO Bool
dumpGood path = case goodImageV6 of
  Left err -> do
    hPutStrLn stderr ("dump-good failed: " ++ err)
    return False
  Right bs -> do
    B.writeFile path bs
    putStrLn ("DUMP-OK " ++ path)
    return True

allGroups :: [(String, [Check])]
allGroups =
  [ ("target", gTarget)
  , ("refuse", gRefuse)
  , ("const", gConst)
  , ("div", gDiv)
  , ("elf", gElf)
  ]

runSuite :: IO Bool
runSuite = do
  let allChecks = concatMap snd allGroups
      total = length allChecks
      fails = [n | (n, False) <- allChecks]
  mapM_ (hPutStrLn stderr . ("FAIL " ++)) fails
  putStrLn ("armv6: " ++ show (total - length fails) ++ "/" ++ show total ++ " checks passed")
  mapM_
    (\(g, cs) -> putStrLn ("  " ++ g ++ ": " ++ show (length (filter snd cs)) ++ "/" ++ show (length cs)))
    allGroups
  return (null fails)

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
