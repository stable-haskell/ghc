-- SPDX-License-Identifier: Apache-2.0
-- | Slices 1-2: pure-Haskell z/Architecture execution oracle.
--
-- The oracle decodes the exact big-endian byte stream emitted by
-- 'S390xBinaryEncode' through an independent field-level decode path
-- and executes it with an explicit 16x64-bit register file, condition
-- code, big-endian RAM and a link stack. @CSG@ follows read-modify
-- semantics (single-threaded: no spurious failure); @BCR@ with @R2=0@
-- is a serialization no-op.
--
-- Slice 2 adds the 16-entry FPR file (raw IEEE-754 double bits),
-- @LD@\/@STD@, the RXE @ADB@\/@SDB@\/@MDB@\/@DDB@ memory ops executed
-- with Haskell 'Double' semantics (round-to-nearest-even, FPC default),
-- @CDBR@ (CC 3 on unordered), @CDGBR@, @CGDBR@ with the @M3@ rounding
-- modes 0\/4 (nearest-even), 5 (toward zero), 6 (toward +inf) and 7
-- (toward -inf), and @BRCL@. @CGDBR@ traps (fails closed) on
-- unmodelled @M3@ values and on non-finite or out-of-range inputs,
-- matching a trapping FPC mask model.
--
-- Slice 3 adds the 16-entry access-register file (@EAR@), the
-- 32-entry 128-bit vector file (@VLEIB@\/@VLEIG@ inserts,
-- @VFA@-family BFP-long adds in Haskell 'Double' semantics), word and
-- double-wide compare-and-swap (@CS@ 32-bit, @CDSG@ 128-bit via
-- 'Integer', CC 0 on swap taken and 1 with the first operand(s)
-- reloaded on mismatch), @AGFI@ immediates, and @LGRL@ IE GOT-entry
-- loads. @CDSG@ traps on odd register pairs and @VFA@ traps on
-- unmodelled @M6@ values, matching specification-exception hardware
-- behaviour.
--
-- Slice 4 adds register BFP execution: double arithmetic in Haskell
-- 'Double' semantics, short arithmetic in Haskell 'Float' semantics
-- (short datum in FPR bits 0-31, bits 32-63 preserved), @CDFBR@
-- (signed-32 to double) and @CFDBR@ (double to signed-32 with the
-- @M3@ rounding modes 0\/4, 5, 6, 7, trapping like @CGDBR@),
-- @LDGR@\/@LGDR@ raw bit moves, and @STMG@\/@LMG@ register-save
-- sequences (wrapping @r1..r3@ ranges). @CFDBR@ traps on unmodelled
-- @M3@ values and on non-finite or out-of-range inputs.
--
-- Slice 6 adds @VLM@\/@VSTM@ 16-byte vector spills (trapping on
-- misaligned effective addresses), @VAB@\/@VAF@\/@VAG@ wrapping lane
-- adds (byte\/word\/doubleword) and @VFMDB@ BFP-double lane multiply
-- in Haskell arithmetic semantics. The VRR-c M5 nibble and reserved
-- RXB bit 0 trap like unmodelled @M6@ values, matching
-- specification-exception hardware behaviour.
--
-- Slice 7 adds @SLLG@ shifts, @LOCG@\/@STOCG@ conditional 64-bit
-- loads\/stores (taken exactly when the @M3@ mask selects the current
-- condition code, CC itself unchanged; See Note [s390x conditional
-- load and store] in S390xBinaryEncode), and @LRL@\/@STRL@ 32-bit
-- PC-relative literal-pool access (low word only, high word preserved;
-- misaligned pool addresses trap; See Note [s390x literal pool] in
-- S390xBinaryEncode). The access-register thread pointer (@(%a0 <<
-- 32) | %a1@) needs no new operation: two @EAR@ reads plus @SLLG@
-- combine it with full 64-bit wrap semantics.
--
-- Slice 8 adds @EXRL@ (the target instruction executes inline with the
-- return address past the @EXRL@; branch and nested-@EXRL@ targets trap
-- like specification exceptions), @AGSI@ (signed-8 memory add with
-- @AGFI@ condition-code semantics), and @CGIJ@ (signed compare of a GPR
-- against a sign-extended 8-bit immediate, branching on the @BRC@ mask
-- rule; See Note [s390x variadic prologue and compact sequences] in
-- S390xBinaryEncode).
--
-- Slice 9 adds the vector packed\/SIMD execution: @VLR@\/@VZERO@
-- register moves, @VPDI@ doubleword permutes (the @ES@ selector 0..3;
-- anything else traps), @VPERM@ byte permutes over the 32-byte
-- concatenation of two sources, @VLL@\/@VSTL@ length-directed moves
-- (lengths above 16 bytes trap, line-straddling accesses trap like
-- misaligned spills), scalar @WFADB@ lane-0 adds and @WFMSB@ lane-0
-- multiply-subtracts in Haskell arithmetic semantics with the BFP
-- rounding mode range-checked, and the @CDFBRA@\/@CGDBRA@ conversions
-- (a nonzero @M4@ mask and, at execution, an unmodelled @M3@ each
-- trap). The VRR-b decoders accept RXB bit 0 as @v4x@; every other
-- family rejects it as reserved.
-- See Note [s390x Slice 9 vector packed extension] in S390xBinaryEncode.
--
-- Slice 10 adds the stack-clash probe and TLS relaxation execution:
-- @LAY@ (address snapshot with full 20-bit displacement),
-- @BRCT@ (32-bit decrement-and-branch with wrap semantics, CC
-- unchanged), and @XC@ (byte-at-a-time exclusive-or with CC 0 on an
-- all-zero result, 1 otherwise). The probe loop shape
-- ('S390xBinaryEncode.stackProbeLoop') executes to exactly the probed
-- frame with an exhausted counter, and the relaxed Local-Exec window
-- executes to the loaded TP-relative offset.
-- See Note [s390x Slice 10 stack clash probes] and Note [s390x Slice 10
-- TLS GD/LD relaxation] in S390xBinaryEncode.
--
-- Slice 11 adds the long-branch island and large-TOC execution: the
-- island shape (@LARL@\/@LG@\/@BR@) resolves through the seeded GOT
-- stub to the absolute target, @LGRL20@ loads through a 20-bit
-- GOT-offset entry exactly like @LGRL@, and 'runInitArray' runs the
-- @.init_array@ constructor addresses in index order collecting each
-- result, so ordered constructor execution verifies end to end.
-- See Note [s390x Slice 11 long-branch islands and large TOC] and
-- Note [s390x Slice 11 constructors and dynamic
-- tags] in S390xBinaryEncode.
module S390xSimOracle
  ( Mem
  , Cpu (..)
  , Prog (..)
  , StopReason (..)
  , MicroOp (..)
  , initCpu
  , decodeAt
  , instrLength
  , loadProc
  , entryAddr
  , runProc
  , runProcF
  , runProcAR
  , runProcV
  , runProcFull
  , runInitArray
  , readReg
  , writeReg
  , readFReg
  , writeFReg
  , readAReg
  , writeAReg
  , readVReg
  , writeVReg
  , readMem64
  , writeMem64
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR, testBit, xor)
import Data.Int (Int8, Int16, Int32, Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float
  (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)

import S390xBinaryEncode
  ( S390xInstr
  , SEnc (..)
  , checkVllLine
  , collectLabels
  , encodeProc
  , resolveReloc
  )

-- | Byte-addressed RAM.
type Mem = Map Word64 Word8

-- | CPU state: 16 GPRs, 16 FPRs (raw double bits), 16 access
-- registers, 32 128-bit vector registers @(hi, lo)@, condition code,
-- PC, RAM, link stack.
data Cpu = Cpu
  { cpuR :: !(Map Int Word64)
  , cpuF :: !(Map Int Word64)
  , cpuA :: !(Map Int Word64)
  , cpuV :: !(Map Int (Word64, Word64))
  , cpuCc :: !Int
  , cpuMem :: !Mem
  , cpuPc :: !Word64
  , cpuLrStack :: ![Word64]
  , cpuErr :: !(Maybe String)
  } deriving (Eq, Show)

-- | Assembled program: byte-addressed code plus entry symbols.
data Prog = Prog
  { progCode :: !(Map Word64 Word8)
  , progSyms :: !(Map String Word64)
  } deriving (Eq, Show)

data StopReason
  = SR_Finished -- ^ returned through the sentinel link register
  | SR_Fuel -- ^ fuel exhausted
  | SR_Error !String
  deriving (Eq, Show)

-- | Sentinel return address: branching here finishes the run.
sentinelLr :: Word64
sentinelLr = 0xFFFFFFFFFFFFFFFE

initCpu :: Cpu
initCpu = Cpu
  { cpuR = Map.empty
  , cpuF = Map.empty
  , cpuA = Map.empty
  , cpuV = Map.empty
  , cpuCc = 0
  , cpuMem = Map.empty
  , cpuPc = 0
  , cpuLrStack = []
  , cpuErr = Nothing
  }

readReg :: Cpu -> Int -> Word64
readReg cpu r = Map.findWithDefault 0 r (cpuR cpu)

writeReg :: Cpu -> Int -> Word64 -> Cpu
writeReg cpu r v = cpu{cpuR = Map.insert r v (cpuR cpu)}

-- | Read an FPR as raw IEEE-754 double bits (zero if untouched).
readFReg :: Cpu -> Int -> Word64
readFReg cpu f = Map.findWithDefault 0 f (cpuF cpu)

-- | Write an FPR's raw IEEE-754 double bits.
writeFReg :: Cpu -> Int -> Word64 -> Cpu
writeFReg cpu f v = cpu{cpuF = Map.insert f v (cpuF cpu)}

-- | Read an access register (zero if untouched). @%a0@ carries the
-- thread pointer in the TLS sequences the Slice 3 tests exercise.
readAReg :: Cpu -> Int -> Word64
readAReg cpu a = Map.findWithDefault 0 a (cpuA cpu)

-- | Write an access register.
writeAReg :: Cpu -> Int -> Word64 -> Cpu
writeAReg cpu a v = cpu{cpuA = Map.insert a v (cpuA cpu)}

-- | Read a vector register as big-endian @(hi, lo)@ halves (zeroes
-- if untouched).
readVReg :: Cpu -> Int -> (Word64, Word64)
readVReg cpu v = Map.findWithDefault (0, 0) v (cpuV cpu)

-- | Write a vector register from big-endian @(hi, lo)@ halves.
writeVReg :: Cpu -> Int -> (Word64, Word64) -> Cpu
writeVReg cpu v w = cpu{cpuV = Map.insert v w (cpuV cpu)}

-- | View an FPR as a Haskell 'Double' (BFP long).
readFRegDbl :: Cpu -> Int -> Double
readFRegDbl cpu f = castWord64ToDouble (readFReg cpu f)

-- | Write a Haskell 'Double' to an FPR (BFP long).
writeFRegDbl :: Cpu -> Int -> Double -> Cpu
writeFRegDbl cpu f d = writeFReg cpu f (castDoubleToWord64 d)

-- | View an FPR's BFP-short datum as a Haskell 'Float': the short
-- value lives in FPR bits 0-31 (the high 32 bits of the 64-bit
-- image), matching hardware @AEBR@-family operand placement.
readFRegFlt :: Cpu -> Int -> Float
readFRegFlt cpu f =
  castWord32ToFloat (fromIntegral (readFReg cpu f `shiftR` 32))

-- | Write a Haskell 'Float' to an FPR's BFP-short position, preserving
-- bits 32-63 (hardware leaves the low word untouched on short
-- register writes).
writeFRegFlt :: Cpu -> Int -> Float -> Cpu
writeFRegFlt cpu f x = writeFReg cpu f
  ((fromIntegral (castFloatToWord32 x) `shiftL` 32)
    .|. (readFReg cpu f .&. 0xFFFFFFFF))

-- | The @STMG@\/@LMG@ register range: @r1..r3@ wrapping through @%r0@
-- when @r1 > r3@, exactly like hardware (so @r14..r1@ stores
-- @r14,@r15,@r0,@r1@ in that order).
wrapRange :: Int -> Int -> [Int]
wrapRange r1 r3
  | r1 <= r3 = [r1 .. r3]
  | otherwise = [r1 .. 15] ++ [0 .. r3]

-- | View 8 bytes of big-endian RAM as a Haskell 'Double' (BFP long).
readMemDbl :: Cpu -> Word64 -> Double
readMemDbl cpu a = castWord64ToDouble (readMem64 cpu a)

-- Note [INV-QUAL-004 Total strict folds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every accumulation in this module is an explicit total, strict,
-- tail-recursive loop, never a partial 'foldl': 'foldStrict' threads a
-- bang-pattern accumulator over a pattern-matched list, giving results
-- identical to the old 'Data.List.foldl'' on every input;
-- 'foldEitherStrict' does the same for 'Either'-threading loader steps,
-- failing fast on the first 'Left' (every step below short-circuits on
-- 'Left' before any other work, so the first error is exactly what the
-- old fold reported); 'insertBytes' strictly threads byte insertion.
-- Long procedure and memory images therefore cannot pile up O(N)
-- pending thunks.

-- | Total strict left fold with a strict accumulator.
foldStrict :: (b -> a -> b) -> b -> [a] -> b
foldStrict _ !acc [] = acc
foldStrict f !acc (x : xs) =
  let !acc' = f acc x
  in foldStrict f acc' xs

-- | Total strict left fold threading 'Either': fails fast on the first
-- 'Left', matching the old 'foldl'' observable results.
foldEitherStrict :: (Either String b -> a -> Either String b)
  -> Either String b -> [a] -> Either String b
foldEitherStrict _ !acc [] = acc
foldEitherStrict f !acc (x : xs) = case f acc x of
  Left e -> Left e
  Right !acc' -> foldEitherStrict f (Right acc') xs

-- | Strictly insert @(address, byte)@ pairs into a memory map.
insertBytes :: Map Word64 Word8 -> [(Word64, Word8)] -> Map Word64 Word8
insertBytes !m [] = m
insertBytes !m ((a, b) : rest) =
  let !m' = Map.insert a b m
  in insertBytes m' rest

-- | Big-endian 64-bit RAM load.
readMem64 :: Cpu -> Word64 -> Word64
readMem64 cpu a = foldStrict step 0 [0 .. 7]
  where
    step :: Word64 -> Word64 -> Word64
    step acc k = (acc `shiftL` 8)
      .|. fromIntegral (Map.findWithDefault 0 (a + k) (cpuMem cpu))

-- | Big-endian 64-bit RAM store.
writeMem64 :: Cpu -> Word64 -> Word64 -> Cpu
writeMem64 cpu a v = cpu{cpuMem = mem'}
  where
    mem' = foldStrict step (cpuMem cpu) [0 .. 7]
    step :: Mem -> Int -> Mem
    step m k = Map.insert (a + fromIntegral k)
      (fromIntegral (v `shiftR` (8 * (7 - k)))) m

-- | Big-endian 32-bit RAM load (for @CS@).
readMem32 :: Cpu -> Word64 -> Word32
readMem32 cpu a = foldStrict step 0 [0 .. 3]
  where
    step :: Word32 -> Word64 -> Word32
    step acc k = (acc `shiftL` 8)
      .|. fromIntegral (Map.findWithDefault 0 (a + k) (cpuMem cpu))

-- | Big-endian 128-bit RAM load (for @VLM@): two big-endian
-- doublewords, high half first.
readMem128 :: Cpu -> Word64 -> (Word64, Word64)
readMem128 cpu a = (readMem64 cpu a, readMem64 cpu (a + 8))

-- | Big-endian 64-bit RAM store at an absolute address (for @VSTM@
-- halves and the generic spill path).
writeMem128 :: Cpu -> Word64 -> Word64 -> Cpu
writeMem128 cpu a v = writeMem64 cpu a v

-- | Effective spill address for @VLM@\/@VSTM@: base plus unsigned
-- displacement, trapping on a misaligned (non-16-byte) address.
-- Register 0 means "no base", matching hardware @B2=0@.
spillAddr :: Cpu -> Int -> Int -> Either String Word64
spillAddr c b disp = do
  let a = (if b == 0 then 0 else readReg c b) + fromIntegral disp
  if a `mod` 16 /= 0
    then Left "s390x: misaligned vector spill"
    else Right a

-- | Wrapping per-lane add of width @w@ bits (8 = byte lanes, 32 =
-- word lanes) across a 64-bit doubleword half.
laneAddW :: Int -> Word64 -> Word64 -> Word64
laneAddW w x y = foldStrict step 0 [0 .. 64 `div` w - 1]
  where
    mask :: Word64
    mask = (1 `shiftL` w) - 1
    step :: Word64 -> Int -> Word64
    step acc k =
      let s = ((x `shiftR` (k * w)) .&. mask) + ((y `shiftR` (k * w)) .&. mask)
      in acc .|. ((s .&. mask) `shiftL` (k * w))

-- | Big-endian 32-bit RAM store (for @CS@).
writeMem32 :: Cpu -> Word64 -> Word32 -> Cpu
writeMem32 cpu a v = cpu{cpuMem = mem'}
  where
    mem' = foldStrict step (cpuMem cpu) [0 .. 3]
    step :: Mem -> Int -> Mem
    step m k = Map.insert (a + fromIntegral k)
      (fromIntegral (v `shiftR` (8 * (3 - k)))) m

-- | A vector register as 16 big-endian bytes (byte 0 most significant).
vToBytes :: (Word64, Word64) -> [Word8]
vToBytes (hi, lo) =
  [fromIntegral (w `shiftR` n) | w <- [hi, lo], n <- [56, 48 .. 0]]

-- | 16 big-endian bytes back to a vector register. Fails closed on
-- short input (cannot arise from 'vToBytes').
bytesToV :: [Word8] -> Either String (Word64, Word64)
bytesToV bs
  | length bs /= 16 = Left "s390x: bad vector byte length"
  | otherwise = Right (foldStrict step 0 (take 8 bs), foldStrict step 0 (drop 8 bs))
  where
    step :: Word64 -> Word8 -> Word64
    step acc b = (acc `shiftL` 8) .|. fromIntegral b

-- | Instruction length from the first byte. 'Nothing' = unknown opcode.
instrLength :: Word8 -> Maybe Int
instrLength b
  | b == 0x07 = Just 2
  | b == 0x60 = Just 4
  | b == 0x68 = Just 4
  | b == 0xB2 = Just 4
  | b == 0xB3 = Just 4
  | b == 0xB9 = Just 4
  | b == 0xBA = Just 4
  | b == 0xA7 = Just 4
  | b == 0xC0 = Just 6
  | b == 0xC2 = Just 6
  | b == 0xC4 = Just 6
  | b == 0xE3 = Just 6
  | b == 0xE7 = Just 6
  | b == 0xEB = Just 6
  | b == 0xC6 = Just 6
  | b == 0xD7 = Just 6
  | b == 0xEC = Just 6
  | b == 0xED = Just 6
  | otherwise = Nothing

-- | Decoded micro-operations: an independent path over the Slice 1
-- byte fields. Covers exactly the emitted subset.
data MicroOp
  = MIIHF !Int !Word32
  | MIILF !Int !Word32
  | MLGFI !Int !Int32
  | MLGHI !Int !Int
  | MLARL !Int !Int32
  | MBRASL !Int !Int32
  | MBRC !Int !Int
  | MBCR !Int !Int
  | MAGR !Int !Int
  | MSGR !Int !Int
  | MLGR !Int !Int
  | MCGR !Int !Int
  | MMSGR !Int !Int
  | MAGHI !Int !Int
  | MCGHI !Int !Int
  | MMGHI !Int !Int
  | MSRLG !Int !Int !Int !Int -- ^ dst, r3, disp, base
  | MSLLG !Int !Int !Int !Int -- ^ dst, r3, disp, base (shift left)
  | MLOCG !Int !Int !Int !Int -- ^ dst, mask, disp, base (load if CC in mask)
  | MSTOCG !Int !Int !Int !Int -- ^ src, mask, disp, base (store if CC in mask)
  | MLRL !Int !Int32 -- ^ dst GPR, PC-relative halfword offset (32-bit pool load)
  | MSTRL !Int !Int32 -- ^ src GPR, PC-relative halfword offset (32-bit pool store)
  | MSTG !Int !Int !Int
  | MLG !Int !Int !Int
  | MMLG !Int !Int !Int -- ^ @MLG r,disp(base)@: 128-bit multiply, even pair
  | MDLG !Int !Int !Int -- ^ @DLG r,disp(base)@: 128-bit divide, even pair
  | MCSG !Int !Int !Int !Int
  | MCS !Int !Int !Int !Int -- ^ r1, r3, disp, base (word CAS)
  | MCDSG !Int !Int !Int !Int -- ^ r1, r3, disp, base (double-wide CAS)
  | MEAR !Int !Int -- ^ dst GPR, access register
  | MAGFI !Int !Int32 -- ^ dst GPR, signed-32 immediate
  | MLGRL !Int !Int32 -- ^ dst GPR, PC-relative halfword offset
  | MLGRL20 !Int !Int32 -- ^ dst GPR, 20-bit GOT-offset halfword (large TOC)
  | MVLEIB !Int !Int !Int -- ^ dst VR, signed-16 immediate, byte index
  | MVLEIG !Int !Int !Int -- ^ dst VR, signed-16 immediate, doubleword index
  | MVFA !Int !Int !Int !Int -- ^ dst VR, src VRs, M6 size selector
  | MVLM !Int !Int !Int -- ^ dst VR, disp, base (VRS-b vector load)
  | MVSTM !Int !Int !Int -- ^ src VR, disp, base (VRS-b vector store)
  | MVAB !Int !Int !Int -- ^ dst VR, src VRs (byte-lane add)
  | MVAF !Int !Int !Int -- ^ dst VR, src VRs (word-lane add)
  | MVAG !Int !Int !Int -- ^ dst VR, src VRs (doubleword-lane add)
  | MVFMDB !Int !Int !Int !Int -- ^ dst VR, src VRs, M6 (must be 3)
  | MVLR !Int !Int -- ^ dst VR, src VR (register copy)
  | MVZERO !Int -- ^ dst VR (zeroing form)
  | MVPDI !Int !Int !Int !Int -- ^ dst VR, src VRs, ES selector (0..3)
  | MVPERM !Int !Int !Int !Int -- ^ dst VR, src VRs, index VR
  | MVLL !Int !Int !Int !Int -- ^ dst VR, length GPR, disp, base
  | MVSTL !Int !Int !Int !Int -- ^ src VR, length GPR, disp, base
  | MWFADB !Int !Int !Int !Int -- ^ dst VR, src VRs, rounding M (0..7)
  | MWFMSB !Int !Int !Int !Int !Int -- ^ dst VR, 3 src VRs, rounding M (0..7)
  | MLD !Int !Int !Int
  | MSTD !Int !Int !Int
  | MADB !Int !Int !Int
  | MSDB !Int !Int !Int
  | MMDB !Int !Int !Int
  | MDDB !Int !Int !Int
  | MCDBR !Int !Int
  | MCDGBR !Int !Int
  | MCGDBR !Int !Int !Int
  | MADBR !Int !Int
  | MSDBR !Int !Int
  | MMDBR !Int !Int
  | MDDBR !Int !Int
  | MAEBR !Int !Int
  | MSEBR !Int !Int
  | MMEBR !Int !Int
  | MDEBR !Int !Int
  | MCDFBR !Int !Int
  | MCDFBRA !Int !Int !Int -- ^ dst FPR, src GPR, rounding M3 (0..7)
  | MCGDBRA !Int !Int !Int -- ^ dst GPR, src FPR, rounding M3 (0..7)
  | MCFDBR !Int !Int !Int
  | MLDGR !Int !Int
  | MLGDR !Int !Int
  | MSTMG !Int !Int !Int !Int
  | MLMG !Int !Int !Int !Int
  | MBRCL !Int !Int
  | MEXRL !Int !Int32 -- ^ dst-OR register, PC-relative halfword offset
  | MAGSI !Int !Int !Int -- ^ disp, base, signed-8 immediate (SIY memory add)
  | MCGIJ !Int !Int !Int !Int -- ^ reg, signed-8 immediate, mask, halfword offset
  | MLAY !Int !Int !Int -- ^ dst GPR, 20-bit disp, base (load address)
  | MBRCT !Int !Int -- ^ counter GPR, halfword offset (32-bit decrement-and-branch)
  | MXC !Int !Int !Int !Int !Int -- ^ length byte, disp1, base1, disp2, base2 (exclusive-or)
  deriving (Eq, Show)

-- | Read a big-endian 16-bit field.
get16 :: [Word8] -> Word16
get16 [a, b] = (fromIntegral a `shiftL` 8) .|. fromIntegral b
get16 _ = 0

-- | Read a big-endian 32-bit field.
get32 :: [Word8] -> Word32
get32 [a, b, c, d] =
  (fromIntegral a `shiftL` 24) .|. (fromIntegral b `shiftL` 16)
    .|. (fromIntegral c `shiftL` 8) .|. fromIntegral d
get32 _ = 0

-- | Sign-extend a 16-bit field.
sx16 :: [Word8] -> Int
sx16 bs = fromIntegral (fromIntegral (get16 bs) :: Int16)

-- | Sign-extend an 8-bit field.
sx8 :: Word8 -> Int
sx8 w = fromIntegral (fromIntegral w :: Int8)

-- | Decode the instruction at @pc@. 'Left' = unknown opcode or a
-- truncated fetch.
decodeAt :: Map Word64 Word8 -> Word64 -> Either String (MicroOp, Int)
decodeAt code pc = do
  b0 <- fetchByte 0
  len <- maybe (Left ("s390x: unknown opcode " ++ show b0)) Right (instrLength b0)
  bs <- mapM fetchByte [0 .. fromIntegral (len - 1)]
  -- Total byte window: 'mapM' above yields exactly 'len' bytes and
  -- 'instrLength' only returns 2, 4, or 6, so each arm below
  -- destructures its proven shape. Anything else fails closed with
  -- 'Left' instead of throwing a partial list-index exception
  -- (INV-QUAL-004).
  case (b0, len) of
    (0x07, 2) -> case bs of
      (_ : x1 : _) -> Right
        (MBCR (fromIntegral (x1 `shiftR` 4)) (fromIntegral (x1 .&. 0xF)), 2)
      _ -> Left "s390x: truncated instruction"
    -- RRE is 4 bytes: @B9@, op, unused @00@, @(r1, r2)@. The
    -- unused third byte is ignored (hardware ignores it too).
    (0xB9, 4) -> case bs of
      (_ : x1 : _ : x3 : _) ->
        decodeRRE x1 (fromIntegral ((x3) `shiftR` 4))
          (fromIntegral ((x3) .&. 0xF))
      _ -> Left "s390x: truncated instruction"
    (0xA7, 4) -> case bs of
      (_ : x1 : _) -> decodeRIA
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x1) .&. 0xF))
        (sx16 (drop 2 bs))
      _ -> Left "s390x: truncated instruction"
    (0xC0, 6) -> case bs of
      (_ : x1 : _) -> decodeRIL
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x1) .&. 0xF))
        (fromIntegral (get32 (drop 2 bs)) :: Int32)
      _ -> Left "s390x: truncated instruction"
    (0xC2, 6) -> case bs of
      (_ : x1 : _) -> decodeRILC2
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x1) .&. 0xF))
        (fromIntegral (get32 (drop 2 bs)) :: Int32)
      _ -> Left "s390x: truncated instruction"
    (0xC4, 6) -> case bs of
      (_ : x1 : _) -> decodeRILC4
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x1) .&. 0xF))
        (fromIntegral (get32 (drop 2 bs)) :: Int32)
      _ -> Left "s390x: truncated instruction"
    (0xC6, 6) -> case bs of
      (_ : x1 : _) -> decodeEXRL
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x1) .&. 0xF))
        (fromIntegral (get32 (drop 2 bs)) :: Int32)
      _ -> Left "s390x: truncated instruction"
    (0xEC, 6) -> case bs of
      (_ : x1 : _ : _ : x4 : x5 : _) -> decodeCGIJ
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x1) .&. 0xF))
        (sx16 (take 2 (drop 2 bs)))
        x5
        (sx8 x4)
      _ -> Left "s390x: truncated instruction"
    (0x60, 4) -> case bs of
      (_ : x1 : x2 : x3 : _) -> decodeRXA MSTD
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x2) `shiftR` 4))
        (disp12 x2 x3)
      _ -> Left "s390x: truncated instruction"
    (0x68, 4) -> case bs of
      (_ : x1 : x2 : x3 : _) -> decodeRXA MLD
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x2) `shiftR` 4))
        (disp12 x2 x3)
      _ -> Left "s390x: truncated instruction"
    (0xB2, 4) -> case bs of
      (_ : x1 : _ : x3 : _) -> decodeB2 x1
        (fromIntegral ((x3) `shiftR` 4))
        (fromIntegral ((x3) .&. 0xF))
      _ -> Left "s390x: truncated instruction"
    (0xB3, 4) -> case bs of
      (_ : x1 : x2 : x3 : _) -> decodeB3 x1 x2
        (fromIntegral ((x3) `shiftR` 4))
        (fromIntegral ((x3) .&. 0xF))
      _ -> Left "s390x: truncated instruction"
    (0xBA, 4) -> case bs of
      (_ : x1 : x2 : x3 : _) -> Right
        (MCS
          (fromIntegral ((x1) `shiftR` 4))
          (fromIntegral ((x1) .&. 0xF))
          (disp12 x2 x3)
          (fromIntegral ((x2) `shiftR` 4)), 4)
      _ -> Left "s390x: truncated instruction"
    (0xE3, 6) -> case bs of
      (_ : x1 : x2 : x3 : x4 : x5 : _) -> decodeRXY x5
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x2) `shiftR` 4))
        (rxyDisp x5 x2 x3 x4)
      _ -> Left "s390x: truncated instruction"
    -- SS-a @D7@ group: only @XC@ (length byte plus two 12-bit
    -- displacement\/base pairs) in the Slice 10 subset.
    (0xD7, 6) -> case bs of
      (_ : x1 : x2 : x3 : x4 : x5 : _) -> Right
        (MXC
          (fromIntegral x1)
          (disp12 x2 x3)
          (fromIntegral ((x2) `shiftR` 4))
          (disp12 x4 x5)
          (fromIntegral ((x4) `shiftR` 4)), 6)
      _ -> Left "s390x: truncated instruction"
    (0xED, 6) -> case bs of
      (_ : x1 : x2 : x3 : x4 : x5 : _) -> decodeRXE x5
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x2) `shiftR` 4))
        (disp20 x2 x3 x4)
      _ -> Left "s390x: truncated instruction"
    (0xE7, 6) -> case bs of
      (_ : x1 : x2 : _ : x4 : x5 : _) -> decodeVX x5
        (fromIntegral ((x1) `shiftR` 4))
        (fromIntegral ((x1) .&. 0xF))
        (fromIntegral ((x2) `shiftR` 4))
        (sx16 (drop 2 (take 4 bs)))
        (fromIntegral ((x4) `shiftR` 4))
        (fromIntegral ((x4) .&. 0xF))
      _ -> Left "s390x: truncated instruction"
    (0xEB, 6) -> case bs of
      (_ : x1 : x2 : x3 : x4 : x5 : _)
        | x5 == 0x0C -> Right
            (MSRLG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp20 x2 x3 x4)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0x0D -> Right
            (MSLLG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp20 x2 x3 x4)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0xE2 -> Right
            (MLOCG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp20 x2 x3 x4)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0xE3 -> Right
            (MSTOCG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp20 x2 x3 x4)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0x30 -> Right
            (MCSG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp12 x2 x3)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0x3E -> Right
            (MCDSG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp12 x2 x3)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0x24 -> Right
            (MSTMG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp12 x2 x3)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0x04 -> Right
            (MLMG
              (fromIntegral ((x1) `shiftR` 4))
              (fromIntegral ((x1) .&. 0xF))
              (disp12 x2 x3)
              (fromIntegral ((x2) `shiftR` 4)), 6)
        | x5 == 0x7A -> Right
            (MAGSI
              (disp20 x2 x3 x4)
              (fromIntegral ((x2) `shiftR` 4))
              (sx8 x1), 6)
        | otherwise -> Left "s390x: unknown EB op"
      _ -> Left "s390x: truncated instruction"
    _ -> Left "s390x: unknown opcode shape"
  where
    fetchByte :: Word64 -> Either String Word8
    fetchByte k = maybe
      (Left "s390x: fetch outside code")
      Right
      (Map.lookup (pc + k) code)
    -- RXY-a displacement: the Slice 10 @LAY@ form carries the full
    -- architectural 20-bit field; every other form uses the 12-bit
    -- subset field.
    rxyDisp :: Word8 -> Word8 -> Word8 -> Word8 -> Int
    rxyDisp op hi lo dh
      | op == 0x71 = disp20 hi lo dh
      | otherwise = disp12 hi lo
    disp12 :: Word8 -> Word8 -> Int
    disp12 hi lo =
      (fromIntegral (hi .&. 0xF) `shiftL` 8) .|. fromIntegral lo
    disp20 :: Word8 -> Word8 -> Word8 -> Int
    disp20 hi lo dh =
      fromIntegral dh `shiftL` 12
        .|. (fromIntegral (hi .&. 0xF) `shiftL` 8)
        .|. fromIntegral lo
    -- RRE second byte selects the arithmetic op (4 bytes each).
    decodeRRE :: Word8 -> Int -> Int -> Either String (MicroOp, Int)
    decodeRRE b1 d s = case b1 of
      0x04 -> Right (MLGR d s, 4)
      0x08 -> Right (MAGR d s, 4)
      0x09 -> Right (MSGR d s, 4)
      0x0C -> Right (MMSGR d s, 4)
      0x20 -> Right (MCGR d s, 4)
      _ -> Left "s390x: unknown RRE op"
    -- RI-a low nibble selects the halfword-immediate op; op 6 is
    -- the Slice 10 @BRCT@ decrement-and-branch close.
    decodeRIA :: Int -> Int -> Int -> Either String (MicroOp, Int)
    decodeRIA m op i2 = case op of
      4 -> Right (MBRC m i2, 4)
      6 -> Right (MBRCT m i2, 4)
      9 -> Right (MLGHI m i2, 4)
      11 -> Right (MAGHI m i2, 4)
      13 -> Right (MMGHI m i2, 4)
      15 -> Right (MCGHI m i2, 4)
      _ -> Left "s390x: unknown RI-a op"
    -- RIL low nibble selects the long-immediate op. @BRCL@ reuses
    -- the @BRC@ mask semantics with a 32-bit halfword offset.
    decodeRIL :: Int -> Int -> Int32 -> Either String (MicroOp, Int)
    decodeRIL r op i2 = case op of
      0 -> Right (MLARL r i2, 6)
      1 -> Right (MLGFI r i2, 6)
      4 -> Right (MBRCL r (fromIntegral i2), 6)
      5 -> Right (MBRASL r i2, 6)
      8 -> Right (MIIHF r (fromIntegral i2), 6)
      9 -> Right (MIILF r (fromIntegral i2), 6)
      _ -> Left "s390x: unknown RIL-a op"
    -- RIL @C2@ group: only @AGFI@ (op2 8) in the Slice 3 subset.
    decodeRILC2 :: Int -> Int -> Int32 -> Either String (MicroOp, Int)
    decodeRILC2 r op i2 = case op of
      8 -> Right (MAGFI r i2, 6)
      _ -> Left "s390x: unknown RIL (C2) op"
    -- RIL-b @C6@ group: only @EXRL@ (op2 13) in the Slice 8 subset.
    decodeEXRL :: Int -> Int -> Int32 -> Either String (MicroOp, Int)
    decodeEXRL r op2 i2 = case op2 of
      0x0D -> Right (MEXRL r i2, 6)
      _ -> Left "s390x: unknown RIL-b (C6) op"
    -- RIE @EC@ group: only @CGIJ@ (op2 124) in the Slice 8 subset.
    -- Bytes 2-3 are the signed-16 @RI4@ halfword offset, byte 4 the
    -- signed-8 @I2@ immediate (See Note [s390x variadic prologue and
    -- compact sequences] in S390xBinaryEncode).
    decodeCGIJ :: Int -> Int -> Int -> Word8 -> Int
      -> Either String (MicroOp, Int)
    decodeCGIJ r m ri4 op2 imm = case op2 of
      0x7C -> Right (MCGIJ r imm m ri4, 6)
      _ -> Left "s390x: unknown RIE (EC) op"
    -- RIL @C4@ group: @LGRL@ (op2 12, Slice 3) plus @LRL@
    -- (op2 13) and @STRL@ (op2 15, Slice 7) plus the Slice 11
    -- large-TOC @LGRL20@ (op2 8, via @R_390_GOT20@).
    decodeRILC4 :: Int -> Int -> Int32 -> Either String (MicroOp, Int)
    decodeRILC4 r op i2 = case op of
      8 -> Right (MLGRL20 r i2, 6)
      12 -> Right (MLGRL r i2, 6)
      13 -> Right (MLRL r i2, 6)
      15 -> Right (MSTRL r i2, 6)
      _ -> Left "s390x: unknown RIL (C4) op"
    -- @B2@-group RRE: only @EAR@ (0x4F) in the Slice 3 subset.
    decodeB2 :: Word8 -> Int -> Int -> Either String (MicroOp, Int)
    decodeB2 op2 r a = case op2 of
      0x4F -> Right (MEAR r a, 4)
      _ -> Left "s390x: unknown B2 op"
    -- Vector decode: VRI-a (@VLEIB@ 0x40, @VLEIG@ 0x42) reads
    -- @(v1, i2, m3)@; VRR-a (@VLR@ 0x24, @VZERO@ 0x65) reads @(v1, v2)@
    -- with bytes 2-3 pinned to zero; VRR-c (@VFA@ 0xE3, @VFMDB@ 0xE7,
    -- @VAB@ 0xF8, @VAF@ 0xFA, @VAG@ 0xFB, @VPDI@ 0x84, @WFADB@ 0xE5)
    -- reads @(v1, v2, v3, m6)@ with the M5 nibble pinned to zero;
    -- VRR-b (@VPERM@ 0x8C, @WFMSB@ 0xE2) reads @(v1, v2, v3, v4, m)@;
    -- VRS-b (@VLM@ 0x96, @VSTM@ 0x9E) reads @(v1, disp, base)@ with the
    -- @R3@ nibble pinned to zero; VRX (@VLL@ 0x12, @VSTL@ 0x13) reads
    -- @(v1, lenReg, disp, base)@ with the RXB high nibble pinned to
    -- zero. RXB extension bits: bit 3 = v1x, bit 2 = v2x, bit 1 = v3x;
    -- bit 0 is reserved and fails closed ('bad RXB') except in the
    -- four-operand VRR-b forms, where it carries v4x.
    -- See Note [s390x Slice 9 vector packed extension] in S390xBinaryEncode.
    decodeVX :: Word8 -> Int -> Int -> Int -> Int -> Int -> Int
      -> Either String (MicroOp, Int)
    decodeVX op2 v1lo v2lo v3lo i2 m3 rxb
      | rxb `testBit` 0 && op2 `notElem` [0x8C, 0xE2] =
          Left "s390x: bad RXB"
      | otherwise = case op2 of
          0x40 -> Right (MVLEIB (v1lo + v1x * 16) i2 m3, 6)
          0x42 ->
            if m3 > 1
              then Left "s390x: bad VLEIG element"
              else Right (MVLEIG (v1lo + v1x * 16) i2 m3, 6)
          0x24 -> vrra (\d a -> MVLR d a)
          0x65 ->
            if v2lo /= 0 || v2x /= 0
              then Left "s390x: bad VZERO field"
              else vrra (\d _ -> MVZERO d)
          0x84 ->
            let es = (i2 `shiftR` 8) .&. 0xF
                b3 = i2 .&. 0xFF
            in if b3 /= 0
              then Left "s390x: bad VRR-c M5"
              else if m3 /= 0
                then Left "s390x: bad VRR-c M6"
                else if es > 3
                  then Left "s390x: bad VPDI element size"
                  else Right
                    (MVPDI (v1lo + v1x * 16) (v2lo + v2x * 16)
                      (v3lo + v3x * 16) es, 6)
          0x8C ->
            if m8 /= 0
              then Left "s390x: bad VPERM M6"
              else Right (MVPERM v1 v2 v3 v4, 6)
          0xE2 ->
            if m8 > 7
              then Left ("s390x: unmodelled WFMSB M6 " ++ show m8)
              else Right (MWFMSB v1 v2 v3 v4 m8, 6)
          0xE5 ->
            if i2 .&. 0x0FFF /= 0
              then Left "s390x: bad VRR-c M5"
              else if m3 > 7
                then Left ("s390x: unmodelled WFADB M6 " ++ show m3)
                else Right
                  (MWFADB (v1lo + v1x * 16) (v2lo + v2x * 16)
                    (v3lo + v3x * 16) m3, 6)
          0x12 -> vrx MVLL
          0x13 -> vrx MVSTL
          0xE3 -> vrrc (\d a b m -> MVFA d a b m)
          0xE7 -> vrrc (\d a b m -> MVFMDB d a b m)
          0xF8 -> vint (\d a b -> MVAB d a b)
          0xFA -> vint (\d a b -> MVAF d a b)
          0xFB -> vint (\d a b -> MVAG d a b)
          0x96 -> vrsb (\v d b -> MVLM v d b)
          0x9E -> vrsb (\v d b -> MVSTM v d b)
          _ -> Left "s390x: unknown vector op"
      where
        v1x = if rxb `testBit` 3 then 1 else 0
        v2x = if rxb `testBit` 2 then 1 else 0
        v3x = if rxb `testBit` 1 then 1 else 0
        -- The fourth RXB bit carries @v4x@ for the four-operand VRR-b
        -- forms only (the guard above rejects it everywhere else).
        v4x = if rxb `testBit` 0 then 1 else 0
        v1 = v1lo + v1x * 16
        v2 = v2lo + v2x * 16
        v3 = v3lo + v3x * 16
        -- VRR-b reuses the same byte positions with a fourth vector
        -- register in the low nibble of byte 2 and @M@ in byte 3:
        -- @v4@ is the low nibble of the @i2@ view's high byte and @m8@
        -- is the whole low byte.
        v4 = ((i2 `shiftR` 8) .&. 0xF) + v4x * 16
        m8 = i2 .&. 0xFF
        -- VRR-a register moves share the VRI-a byte positions: bytes
        -- 2-3 must vanish (byte 3 is M5) and the M6 nibble (high half
        -- of byte 4) with them.
        vrra mk =
          if ((i2 `shiftR` 8) .&. 0xFF) /= 0
            then Left "s390x: bad VRR-a field"
            else if (i2 .&. 0xFF) /= 0
              then Left "s390x: bad VRR-a M5"
              else if m3 /= 0
                then Left "s390x: bad VRR-a M6"
                else Right (mk v1 v2, 6)
        -- VRX length-directed form: @v2lo@ is the length GPR, the
        -- low 12 bits of the reused @i2@ view are the displacement,
        -- @v3lo@ is the base, and the high nibble of byte 4 (the
        -- @m3@ view) must vanish.
        vrx mk =
          if m3 /= 0
            then Left "s390x: bad VRX mask"
            else Right (mk v1 v2lo (i2 .&. 0x0FFF) v3lo, 6)
        -- VRR-c shares the VRI-a byte positions: byte 3 must be zero
        -- and the M5 nibble (low half of byte 2) with it, so the
        -- 12 low bits of the reused @i2@ view must vanish.
        vrrc mk =
          if i2 .&. 0x0FFF /= 0
            then Left "s390x: bad VRR-c M5"
            else Right
              (mk (v1lo + v1x * 16) (v2lo + v2x * 16) (v3lo + v3x * 16) m3, 6)
        -- Integer lane adds carry @M6=0@ (no FP size selector).
        vint mk =
          if i2 .&. 0x0FFF /= 0
            then Left "s390x: bad VRR-c M5"
            else if m3 /= 0
              then Left "s390x: bad VRR-c M6"
              else Right
                (mk (v1lo + v1x * 16) (v2lo + v2x * 16) (v3lo + v3x * 16), 6)
        -- VRS-b single-register form: @v2lo@ is the unused @R3@
        -- nibble (must be zero), @m3@ is the unused high nibble of
        -- the RXB byte (must be zero), and the 12-bit displacement
        -- is the low 12 bits of the reused @i2@ view.
        vrsb mk =
          if v2lo /= 0
            then Left "s390x: bad VRS-b field"
            else if m3 /= 0
              then Left "s390x: bad VRS-b mask"
              else Right (mk (v1lo + v1x * 16) (i2 .&. 0x0FFF) v3lo, 6)
    -- RXY-a last byte selects load vs store; 0x71 is the Slice 10
    -- @LAY@ load-address form (decoded with the full 20-bit field).
    decodeRXY :: Word8 -> Int -> Int -> Int -> Either String (MicroOp, Int)
    decodeRXY op r b d = case op of
      0x04 -> Right (MLG r d b, 6)
      0x24 -> Right (MSTG r d b, 6)
      0x71 -> Right (MLAY r d b, 6)
      0x86 -> Right (MMLG r d b, 6)
      0x87 -> Right (MDLG r d b, 6)
      _ -> Left "s390x: unknown RXY-a op"
    -- RX-a float op arrives decoded; the X2 index nibble is ignored
    -- (the Slice 2 subset never emits a nonzero index).
    decodeRXA :: (Int -> Int -> Int -> MicroOp) -> Int -> Int -> Int
      -> Either String (MicroOp, Int)
    decodeRXA mk f b d = Right (mk f d b, 4)
    -- RXE last byte selects the BFP memory arithmetic op.
    decodeRXE :: Word8 -> Int -> Int -> Int -> Either String (MicroOp, Int)
    decodeRXE op f b d = case op of
      0x1A -> Right (MADB f d b, 6)
      0x1B -> Right (MSDB f d b, 6)
      0x1C -> Right (MMDB f d b, 6)
      0x1D -> Right (MDDB f d b, 6)
      _ -> Left "s390x: unknown RXE op"
    -- @B3@ second byte selects the BFP register op. @CGDBR@\/@CFDBR@
    -- pack @(srcF, dstR)@ in the last byte with @M3@ in the third
    -- byte's high nibble; a zero third byte keeps the legacy
    -- @CDFBR@\/@CGDBR@ decode, while a nonzero one selects the Slice 9
    -- @CDFBRA@\/@CGDBRA@ rounding forms (which pin the @M4@ exception
    -- mask to zero). See Note [s390x Slice 9 vector packed extension]
    -- in S390xBinaryEncode.
    decodeB3 :: Word8 -> Word8 -> Int -> Int -> Either String (MicroOp, Int)
    decodeB3 op m3m4 r1 r2 = case op of
      0x19 -> Right (MCDBR r1 r2, 4)
      0xA5 -> Right (MCDGBR r1 r2, 4)
      0xA9 ->
        if m3m4 == 0
          then Right (MCGDBR r2 r1 0, 4)
          else bra MCGDBRA r2 r1
      0x95 ->
        if m3m4 == 0
          then Right (MCDFBR r1 r2, 4)
          else bra MCDFBRA r1 r2
      0x1A -> Right (MADBR r1 r2, 4)
      0x1B -> Right (MSDBR r1 r2, 4)
      0x1C -> Right (MMDBR r1 r2, 4)
      0x1D -> Right (MDDBR r1 r2, 4)
      0x0A -> Right (MAEBR r1 r2, 4)
      0x0B -> Right (MSEBR r1 r2, 4)
      0x0C -> Right (MMEBR r1 r2, 4)
      0x0D -> Right (MDEBR r1 r2, 4)
      0x99 -> Right (MCFDBR r2 r1 (fromIntegral (m3m4 `shiftR` 4)), 4)
      0xC1 -> Right (MLDGR r1 r2, 4)
      0xCD -> Right (MLGDR r1 r2, 4)
      _ -> Left "s390x: unknown BFP (B3) op"
      where
        -- Slice 9 rounding form: the @M3@ rounding field rides in the
        -- third byte's high nibble and the @M4@ exception mask is
        -- pinned to zero (anything else is a malformed rounding form,
        -- not a truncatable mask).
        bra :: (Int -> Int -> Int -> MicroOp) -> Int -> Int
          -> Either String (MicroOp, Int)
        bra mk a b =
          let m3 = fromIntegral (m3m4 `shiftR` 4) :: Int
              m4 = m3m4 .&. 0xF
          in if m4 /= 0
            then Left "s390x: bad BRA mask"
            else Right (mk a b m3, 4)

-- | Assemble @is@ at @base@: resolve labels, patch PC-relative
-- relocations. Fails closed on unencodable instructions, unknown or
-- out-of-range relocations, and misaligned bases.
--
-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every simulator in
-- this slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated
-- chunk copying with strict 'Map'\/'Set' single-pass folds. Here every
-- loader fold is an explicit total strict tail-recursive fold (the
-- procedure-image fold and the per-instruction byte-insertion fold
-- alike), so loading a large procedure cannot pile up O(N) pending
-- thunks.
loadProc :: Word64 -> [S390xInstr] -> Either String Prog
loadProc base is
  | base `mod` 2 /= 0 = Left "s390x: misaligned code base"
  | otherwise = do
      enc <- maybe (Left "s390x: unencodable instruction") Right (encodeProc is)
      let labelOffs = collectLabels is
          syms = Map.fromList
            [ (l, base + fromIntegral off) | (l, off) <- labelOffs ]
      code <- foldEitherStrict (step syms) (Right Map.empty) enc
      Right (Prog code syms)
  where
    step :: Map String Word64 -> Either String (Map Word64 Word8)
      -> (Int, SEnc) -> Either String (Map Word64 Word8)
    step syms acc (off, ew) = do
      m <- acc
      let site = base + fromIntegral off
      bytes <- case ew of
        SWord bs -> Right bs
        SReloc kind sym ph -> case Map.lookup sym syms of
          Nothing -> Left ("s390x: unresolved symbol " ++ sym)
          Just target -> do
            patch <- resolveReloc kind site target
            if length patch > length ph
              then Left "s390x: relocation size mismatch"
              else Right (take (length ph - length patch) ph ++ patch)
        SRelocAt kind sym at ph -> case Map.lookup sym syms of
          Nothing -> Left ("s390x: unresolved symbol " ++ sym)
          Just target -> do
            patch <- resolveReloc kind site target
            if at < 0 || at + length patch > length ph
              then Left "s390x: relocation size mismatch"
              else Right (take at ph ++ patch ++ drop (at + length patch) ph)
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (insertBytes m (zip addrs bytes))

-- | Look up an entry label.
entryAddr :: Prog -> String -> Maybe Word64
entryAddr prog l = Map.lookup l (progSyms prog)

-- | Condition-code test for a @BCR@\/@BRC@ mask: bit @(3-CC)@ set.
maskTakes :: Int -> Int -> Bool
maskTakes m cc = ((m `shiftR` (3 - cc)) .&. 1) == 1

-- | Signed 64-bit view of a register for compare\/add CC logic.
sx64 :: Word64 -> Int64
sx64 = fromIntegral

-- | CC for a wrapped add: 3 on signed overflow, else sign of result.
addCc :: Word64 -> Word64 -> Int
addCc a b =
  let s = toInteger (sx64 a) + toInteger (sx64 b)
      lo = toInteger (minBound :: Int64)
      hi = toInteger (maxBound :: Int64)
  in if s < lo || s > hi
     then 3
     else case compare (fromInteger s :: Int64) 0 of
       EQ -> 0
       LT -> 1
       GT -> 2

-- | CC for a wrapped subtract: 3 on signed overflow, else sign.
subCc :: Word64 -> Word64 -> Int
subCc a b =
  let s = toInteger (sx64 a) - toInteger (sx64 b)
      lo = toInteger (minBound :: Int64)
      hi = toInteger (maxBound :: Int64)
  in if s < lo || s > hi
     then 3
     else case compare (fromInteger s :: Int64) 0 of
       EQ -> 0
       LT -> 1
       GT -> 2

-- | Run from @entry@ with the given register file and stack pointer.
-- @r14@ starts at the sentinel; branching there finishes the run.
runProc :: Prog -> Word64 -> [(Int, Word64)] -> Word64 -> Int
  -> Either String Cpu
runProc prog entry regs sp fuel = runProcF prog entry regs [] sp fuel

-- | Run with general and floating-point register files. FPR values
-- are raw IEEE-754 double bits (see 'GHC.Float.castDoubleToWord64').
runProcF :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)]
  -> Word64 -> Int -> Either String Cpu
runProcF prog entry regs fregs sp fuel =
  runProcFull prog entry regs fregs [] [] [] sp fuel

-- | Run with an additional access-register file (Slice 3: @EAR@
-- reads, e.g. the thread pointer in @%a0@ for TLS sequences).
runProcAR :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)]
  -> [(Int, Word64)] -> Word64 -> Int -> Either String Cpu
runProcAR prog entry regs fregs ars sp fuel =
  runProcFull prog entry regs fregs ars [] [] sp fuel

-- | Run with an additional vector-register file (Slice 3: 128-bit
-- @(hi, lo)@ big-endian halves, e.g. pre-seeded BFP-long lanes).
runProcV :: Prog -> Word64 -> [(Int, (Word64, Word64))] -> Word64 -> Int
  -> Either String Cpu
runProcV prog entry vregs sp fuel =
  runProcFull prog entry [] [] [] vregs [] sp fuel

-- | Run with every register file plus pre-seeded data memory (sparse
-- @(address, byte)@ writes over empty RAM, e.g. the GOT entry an
-- @LGRL@ IE load reads). @r14@ starts at the sentinel; branching
-- there finishes the run. Code bytes are never visible to data
-- loads: the oracle models separate code and data memories.
runProcFull :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)]
  -> [(Int, Word64)] -> [(Int, (Word64, Word64))] -> [(Word64, Word8)]
  -> Word64 -> Int -> Either String Cpu
-- | Run the @.init_array@ constructors in index order and collect
-- each result register (@%r2@): every named constructor runs from its
-- entry label with the given register file and stack pointer, so the
-- returned list pins the loader's ordered execution. Fails closed on
-- an unknown constructor label.
-- See Note [s390x Slice 11 constructors and dynamic tags] in
-- S390xBinaryEncode.
runInitArray :: Prog -> [String] -> [(Int, Word64)] -> Word64 -> Int
  -> Either String [Word64]
runInitArray prog ctors regs sp fuel = mapM runOne ctors
  where
    runOne :: String -> Either String Word64
    runOne ctor = case entryAddr prog ctor of
      Nothing -> Left ("s390x: unknown constructor " ++ ctor)
      Just entry -> case runProc prog entry regs sp fuel of
        Left err -> Left err
        Right cpu -> Right (readReg cpu 2)

runProcFull prog entry regs fregs ars vregs memSeed sp fuel = go cpu0 fuel
  where
    cpu0 = (initCpu{cpuPc = entry})
      { cpuR = Map.fromList ((14, sentinelLr) : (15, sp) : regs)
      , cpuF = Map.fromList fregs
      , cpuA = Map.fromList ars
      , cpuV = Map.fromList vregs
      , cpuMem = Map.fromList memSeed
      }
    go :: Cpu -> Int -> Either String Cpu
    go cpu n
      | n <= 0 = Left "s390x: fuel exhausted"
      | otherwise = case stepCpu prog cpu of
          Left e -> Left e
          Right (cpu', done) -> if done then Right cpu' else go cpu' (n - 1)

-- | One step. The 'Bool' is 'True' when the run finished.
stepCpu :: Prog -> Cpu -> Either String (Cpu, Bool)
stepCpu prog cpu = do
  let pc = cpuPc cpu
  (op, len) <- decodeAt (progCode prog) pc
  cpu' <- execOp prog op len cpu
  if cpuPc cpu' == sentinelLr
    then Right (cpu', True)
    else Right (cpu', False)

-- | Execute one decoded operation; @len@ is the current PC advance
-- unless the operation sets @cpuPc@ itself. The program image travels
-- along so @EXRL@ can fetch its target instruction.
execOp :: Prog -> MicroOp -> Int -> Cpu -> Either String Cpu
execOp prog op len cpu = case op of
  MIIHF r w ->
    let old = readReg cpu r
        v = (fromIntegral w `shiftL` 32) .|. (old .&. 0xFFFFFFFF)
    in Right (advance (writeReg cpu r v))
  MIILF r w ->
    let old = readReg cpu r
        v = (old .&. 0xFFFFFFFF00000000) .|. fromIntegral w
    in Right (advance (writeReg cpu r v))
  MLGFI r n -> Right (advance (writeReg cpu r (fromIntegral n)))
  MLGHI r n -> Right (advance (writeReg cpu r (fromIntegral (fromIntegral n :: Int16))))
  MLARL r i2 ->
    Right (advance (writeReg cpu r (cpuPc cpu + 2 * fromIntegral i2)))
  MBRASL r i2 ->
    let ret = cpuPc cpu + 6
        target = cpuPc cpu + 2 * fromIntegral i2
    in Right (cpu{cpuPc = target, cpuR = Map.insert r ret (cpuR cpu)})
  MBRC m i2 ->
    if m < 0 || m > 15
      then Left "s390x: bad BRC mask"
      else if maskTakes m (cpuCc cpu)
        then Right cpu{cpuPc = cpuPc cpu + 2 * fromIntegral i2}
        else Right (advance cpu)
  MBCR m r ->
    if m < 0 || m > 15 || r < 0 || r > 15
      then Left "s390x: bad BCR field"
      else if r == 0
        then Right (advance cpu) -- serialization no-op
        else if maskTakes m (cpuCc cpu)
          then Right cpu{cpuPc = readReg cpu r}
          else Right (advance cpu)
  MAGR d s ->
    let a = readReg cpu d
        b = readReg cpu s
        v = a + b
    in Right (advance (cpu{cpuR = Map.insert d v (cpuR cpu), cpuCc = addCc a b}))
  MSGR d s ->
    let a = readReg cpu d
        b = readReg cpu s
        v = a - b
    in Right (advance (cpu{cpuR = Map.insert d v (cpuR cpu), cpuCc = subCc a b}))
  MLGR d s -> Right (advance (writeReg cpu d (readReg cpu s)))
  MCGR d s ->
    let cc = case compare (sx64 (readReg cpu d)) (sx64 (readReg cpu s)) of
          EQ -> 0
          LT -> 1
          GT -> 2
    in Right (advance cpu{cpuCc = cc})
  MMSGR d s ->
    let v = fromIntegral
          (sx64 (readReg cpu d) * sx64 (readReg cpu s)) :: Word64
    in Right (advance (writeReg cpu d v))
  MAGHI d n ->
    let a = readReg cpu d
        b = fromIntegral (fromIntegral n :: Int16) :: Word64
        v = a + b
    in Right (advance (cpu{cpuR = Map.insert d v (cpuR cpu), cpuCc = addCc a b}))
  MCGHI d n ->
    let cc = case compare (sx64 (readReg cpu d)) (fromIntegral n :: Int64) of
          EQ -> 0
          LT -> 1
          GT -> 2
    in Right (advance cpu{cpuCc = cc})
  MMGHI d n ->
    let v = fromIntegral
          (sx64 (readReg cpu d) * fromIntegral n) :: Word64
    in Right (advance (writeReg cpu d v))
  MSRLG d r3 disp b ->
    let base = if b == 0 then 0 else readReg cpu b
        extra = if r3 == 0 then 0 else readReg cpu r3
        amt = fromIntegral
          ((toInteger disp + toInteger base + toInteger extra) `mod` 64) :: Int
        v = readReg cpu d `shiftR` amt
    in Right (advance (writeReg cpu d v))
  MSLLG d r3 disp b ->
    let base = if b == 0 then 0 else readReg cpu b
        extra = if r3 == 0 then 0 else readReg cpu r3
        amt = fromIntegral
          ((toInteger disp + toInteger base + toInteger extra) `mod` 64) :: Int
        v = readReg cpu d `shiftL` amt
    in Right (advance (writeReg cpu d v))
  MLOCG d m disp b ->
    -- The mask tests CC with the @BRC@ bit rule; CC survives both
    -- paths (See Note [s390x conditional load and store] in
    -- S390xBinaryEncode).
    if maskTakes m (cpuCc cpu)
    then let a = effAddr cpu b disp
         in Right (advance (writeReg cpu d (readMem64 cpu a)))
    else Right (advance cpu)
  MSTOCG s m disp b ->
    if maskTakes m (cpuCc cpu)
    then let a = effAddr cpu b disp
         in Right (advance (writeMem64 cpu a (readReg cpu s)))
    else Right (advance cpu)
  MSTG s disp b ->
    let a = readReg cpu b + fromIntegral disp
    in Right (advance (writeMem64 cpu a (readReg cpu s)))
  MLG d disp b ->
    let a = readReg cpu b + fromIntegral disp
    in Right (advance (writeReg cpu d (readMem64 cpu a)))
  MLAY d disp b ->
    -- Load-address: the effective address itself lands in @d@ with
    -- full 64-bit wrap semantics (See Note [s390x Slice 10 stack clash
    -- probes] in S390xBinaryEncode).
    let a = effAddr cpu b disp
    in Right (advance (writeReg cpu d a))
  MBRCT r i2 ->
    -- 32-bit decrement-and-branch: the low word wraps, the branch is
    -- taken unless the wrapped result is zero, and CC is unchanged
    -- (See Note [s390x Slice 10 stack clash probes] in
    -- S390xBinaryEncode).
    if r < 0 || r > 15
      then Left "s390x: bad BRCT register"
      else
        let v = readReg cpu r
            lo = (fromIntegral v :: Word32) - 1
            cpu' = writeReg cpu r
              ((v .&. 0xFFFFFFFF00000000) .|. fromIntegral lo)
        in if lo == 0
          then Right (advance cpu')
          else Right cpu'{cpuPc = cpuPc cpu + 2 * fromIntegral i2}
  MXC l d1 b1 d2 b2 ->
    -- Exclusive-or: @1 + l@ bytes at @a1@ are xored with the bytes at
    -- @a2@ one byte at a time (so overlapping operands fold like
    -- hardware), CC 0 on an all-zero result, 1 otherwise (See Note
    -- [s390x Slice 10 stack clash probes] in S390xBinaryEncode).
    let n = l + 1
        a1 = effAddr cpu b1 d1
        a2 = effAddr cpu b2 d2
        go m zero k
          | k >= n = (m, zero)
          | otherwise =
              let x = Map.findWithDefault 0 (a1 + fromIntegral k) m
                  y = Map.findWithDefault 0 (a2 + fromIntegral k) m
                  z = x `xor` y
              in go (Map.insert (a1 + fromIntegral k) z m)
                (zero && z == 0) (k + 1)
        (mem', allZero) = go (cpuMem cpu) True (0 :: Int)
        cc = if allZero then 0 else 1
    in Right (advance cpu{cpuMem = mem', cpuCc = cc})
  MMLG r disp b -> do
    -- Even-odd pair only: an odd @R1@ is a specification exception,
    -- not a shifted pair (mirrors the encoder and the CDSG rule).
    if odd r
      then Left "s390x: MLG odd register pair"
      else Right ()
    let a = effAddr cpu b disp
        prod = toInteger (readReg cpu (r + 1)) * toInteger (readMem64 cpu a)
        hi = fromInteger (prod `shiftR` 64) :: Word64
        lo = fromInteger prod :: Word64
    Right (advance (writeReg (writeReg cpu r hi) (r + 1) lo))
  MDLG r disp b -> do
    if odd r
      then Left "s390x: DLG odd register pair"
      else Right ()
    let a = effAddr cpu b disp
        divisor = toInteger (readMem64 cpu a)
    if divisor == 0
      then Left "s390x: DLG divide by zero"
      else Right ()
    let dividend = toInteger (readReg cpu r) `shiftL` 64
          .|. toInteger (readReg cpu (r + 1))
        (q, m) = dividend `quotRem` divisor
    -- Hardware raises a fixed-point-divide exception when the
    -- quotient does not fit 64 bits; the oracle fails closed the
    -- same way instead of wrapping.
    if q > toInteger (maxBound :: Word64)
      then Left "s390x: DLG quotient overflow"
      else Right ()
    Right (advance
      (writeReg (writeReg cpu (r + 1) (fromInteger q)) r (fromInteger m)))
  MCSG r1 r3 disp b ->
    let a = readReg cpu b + fromIntegral disp
        old = readMem64 cpu a
    in if old == readReg cpu r1
       then Right (advance (writeMem64 cpu{cpuCc = 0} a (readReg cpu r3)))
       else Right (advance
         ((writeReg cpu r1 old){cpuCc = 1}))
  MCS r1 r3 disp b ->
    let a = (if b == 0 then 0 else readReg cpu b) + fromIntegral disp
        old = readMem32 cpu a
        want = fromIntegral (readReg cpu r1) :: Word32
    in if old == want
       then Right (advance
         (writeMem32 cpu{cpuCc = 0} a
           (fromIntegral (readReg cpu r3) :: Word32)))
       else Right (advance
         ((writeReg cpu r1 (fromIntegral old)){cpuCc = 1}))
  MCDSG r1 r3 disp b -> do
    if odd r1 || odd r3
      then Left "s390x: CDSG odd register pair"
      else Right ()
    let a = (if b == 0 then 0 else readReg cpu b) + fromIntegral disp
        memHi = readMem64 cpu a
        memLo = readMem64 cpu (a + 8)
        mem128 = toInteger memHi `shiftL` 64 .|. toInteger memLo
        op128 = toInteger (readReg cpu r1) `shiftL` 64
          .|. toInteger (readReg cpu (r1 + 1))
    if mem128 == op128
      then Right (advance
        ((writeMem64 (writeMem64 cpu{cpuCc = 0} a (readReg cpu r3))
          (a + 8) (readReg cpu (r3 + 1)))))
      else Right (advance
        ((writeReg (writeReg cpu r1 memHi) (r1 + 1) memLo){cpuCc = 1}))
  MEAR r a -> Right (advance (writeReg cpu r (readAReg cpu a)))
  MAGFI r n ->
    let addend = fromIntegral n :: Word64
        v = readReg cpu r + addend
    in Right (advance
      (cpu{cpuR = Map.insert r v (cpuR cpu), cpuCc = addCc (readReg cpu r) addend}))
  MLGRL r i2 ->
    let a = cpuPc cpu + 2 * fromIntegral i2
    in Right (advance (writeReg cpu r (readMem64 cpu a)))
  MLGRL20 r i2 ->
    -- Large-TOC GOT load: same PC-relative data-memory shape as
    -- @LGRL@, reached through the 20-bit @R_390_GOT20@ field (See Note
    -- [s390x Slice 11 long-branch islands and large TOC] in
    -- S390xBinaryEncode).
    let a = cpuPc cpu + 2 * fromIntegral i2
    in Right (advance (writeReg cpu r (readMem64 cpu a)))
  MLRL r i2 -> do
    -- Like @L@, only bits 32-63 are replaced; bits 0-31 survive (See
    -- Note [s390x literal pool] in S390xBinaryEncode).
    a <- poolAddr cpu i2
    let old = readReg cpu r
        v = (old .&. 0xFFFFFFFF00000000)
          .|. fromIntegral (readMem32 cpu a)
    Right (advance (writeReg cpu r v))
  MSTRL r i2 -> do
    a <- poolAddr cpu i2
    let w = fromIntegral (readReg cpu r .&. 0xFFFFFFFF) :: Word32
    Right (advance (writeMem32 cpu a w))
  MVLEIB v i m -> do
    if m < 0 || m > 15
      then Left "s390x: bad VLEIB element"
      else Right ()
    let bytes = vToBytes (readVReg cpu v)
        patched = take m bytes ++ [fromIntegral (i .&. 0xFF)] ++ drop (m + 1) bytes
    w <- bytesToV patched
    Right (advance (writeVReg cpu v w))
  MVLEIG v i m ->
    if m < 0 || m > 1
      then Left "s390x: bad VLEIG element"
      else Right (advance (writeVReg cpu v placed))
    where
      ext = fromIntegral (fromIntegral i :: Int16) :: Word64
      (hi, lo) = readVReg cpu v
      placed = if m == 0 then (ext, lo) else (hi, ext)
  MVFA d a b m6 ->
    if m6 /= 3
      then Left ("s390x: unmodelled VFA M6 " ++ show m6)
      else Right (advance (writeVReg cpu d (laneAdd aHi bHi, laneAdd aLo bLo)))
    where
      (aHi, aLo) = readVReg cpu a
      (bHi, bLo) = readVReg cpu b
      laneAdd :: Word64 -> Word64 -> Word64
      laneAdd x y = castDoubleToWord64 (castWord64ToDouble x + castWord64ToDouble y)
  MVLM v disp b -> do
    a <- spillAddr cpu b disp
    Right (advance (writeVReg cpu v (readMem128 cpu a)))
  MVSTM v disp b -> do
    a <- spillAddr cpu b disp
    let (hi, lo) = readVReg cpu v
    Right (advance (writeMem128 (writeMem128 cpu a hi) (a + 8) lo))
  MVAB d a b ->
    Right (advance (writeVReg cpu d (laneAddW 8 aHi bHi, laneAddW 8 aLo bLo)))
    where
      (aHi, aLo) = readVReg cpu a
      (bHi, bLo) = readVReg cpu b
  MVAF d a b ->
    Right (advance (writeVReg cpu d (laneAddW 32 aHi bHi, laneAddW 32 aLo bLo)))
    where
      (aHi, aLo) = readVReg cpu a
      (bHi, bLo) = readVReg cpu b
  MVAG d a b ->
    Right (advance (writeVReg cpu d (aHi + bHi, aLo + bLo)))
    where
      (aHi, aLo) = readVReg cpu a
      (bHi, bLo) = readVReg cpu b
  MVFMDB d a b m6 ->
    if m6 /= 3
      then Left ("s390x: unmodelled VFMDB M6 " ++ show m6)
      else Right (advance (writeVReg cpu d (laneMul aHi bHi, laneMul aLo bLo)))
    where
      (aHi, aLo) = readVReg cpu a
      (bHi, bLo) = readVReg cpu b
      laneMul :: Word64 -> Word64 -> Word64
      laneMul x y = castDoubleToWord64 (castWord64ToDouble x * castWord64ToDouble y)
  MVLR d a ->
    Right (advance (writeVReg cpu d (readVReg cpu a)))
  MVZERO d -> Right (advance (writeVReg cpu d (0, 0)))
  MVPDI d a b es ->
    let (aHi, aLo) = readVReg cpu a
        (bHi, bLo) = readVReg cpu b
    in case es of
      0 -> Right (advance (writeVReg cpu d (aHi, aLo)))
      1 -> Right (advance (writeVReg cpu d (bHi, bLo)))
      2 -> Right (advance (writeVReg cpu d (aHi, bHi)))
      3 -> Right (advance (writeVReg cpu d (aLo, bLo)))
      _ -> Left "s390x: bad VPDI element size"
  MVPERM d a b c ->
    let (aHi, aLo) = readVReg cpu a
        (bHi, bLo) = readVReg cpu b
        wordAt :: Int -> Word64
        wordAt k = case k `div` 8 of
          0 -> aHi
          1 -> aLo
          2 -> bHi
          _ -> bLo
        byteAt :: Int -> Word8
        byteAt k =
          let w = wordAt k
              s = (7 - (k `mod` 8)) * 8
          in fromIntegral ((w `shiftR` s) .&. 0xFF)
        out = map (byteAt . (.&. 31) . fromIntegral) (vToBytes (readVReg cpu c))
    in case bytesToV out of
      Left err -> Left err
      Right w -> Right (advance (writeVReg cpu d w))
  MVLL v l disp b -> do
    let vlen = readReg cpu l
        a = (if b == 0 then 0 else readReg cpu b) + fromIntegral disp
    checkVllLine "VLL" a vlen
    let n = fromIntegral vlen :: Int
        got = [Map.findWithDefault 0 (a + fromIntegral k) (cpuMem cpu)
              | k <- [0 .. n - 1]]
    w <- bytesToV (got ++ replicate (16 - n) 0)
    Right (advance (writeVReg cpu v w))
  MVSTL v l disp b -> do
    let vlen = readReg cpu l
        a = (if b == 0 then 0 else readReg cpu b) + fromIntegral disp
    checkVllLine "VSTL" a vlen
    let n = fromIntegral vlen :: Int
        bytes = vToBytes (readVReg cpu v)
        step c (k, byte) =
          c{cpuMem = Map.insert (a + fromIntegral k) byte (cpuMem c)}
        cpu' = foldStrict step cpu (zip [0 .. n - 1] bytes)
    Right (advance cpu')
  MWFADB d a b m ->
    if m > 7
      then Left ("s390x: unmodelled WFADB M6 " ++ show m)
      else
        let (aHi, aLo) = readVReg cpu a
            (bHi, _) = readVReg cpu b
            hi = castDoubleToWord64 (castWord64ToDouble aHi + castWord64ToDouble bHi)
        in Right (advance (writeVReg cpu d (hi, aLo)))
  MWFMSB d a b c m ->
    if m > 7
      then Left ("s390x: unmodelled WFMSB M6 " ++ show m)
      else
        let (aHi, aLo) = readVReg cpu a
            (bHi, _) = readVReg cpu b
            (cHi, _) = readVReg cpu c
            hi = castDoubleToWord64
              (castWord64ToDouble aHi * castWord64ToDouble bHi - castWord64ToDouble cHi)
        in Right (advance (writeVReg cpu d (hi, aLo)))
  MLD f disp b ->
    let a = effAddr cpu b disp
    in Right (advance (writeFReg cpu f (readMem64 cpu a)))
  MSTD f disp b ->
    let a = effAddr cpu b disp
    in Right (advance (writeMem64 cpu a (readFReg cpu f)))
  MADB f disp b ->
    let a = effAddr cpu b disp
    in Right (advance (writeFRegDbl cpu f
      (readFRegDbl cpu f + readMemDbl cpu a)))
  MSDB f disp b ->
    let a = effAddr cpu b disp
    in Right (advance (writeFRegDbl cpu f
      (readFRegDbl cpu f - readMemDbl cpu a)))
  MMDB f disp b ->
    let a = effAddr cpu b disp
    in Right (advance (writeFRegDbl cpu f
      (readFRegDbl cpu f * readMemDbl cpu a)))
  MDDB f disp b ->
    let a = effAddr cpu b disp
    in Right (advance (writeFRegDbl cpu f
      (readFRegDbl cpu f / readMemDbl cpu a)))
  MCDBR a b ->
    let x = readFRegDbl cpu a
        y = readFRegDbl cpu b
        cc = case compare x y of
          EQ -> 0
          LT -> 1
          GT -> 2
    in if isNaN x || isNaN y
       then Right (advance cpu{cpuCc = 3})
       else Right (advance cpu{cpuCc = cc})
  MCDGBR f r ->
    Right (advance (writeFRegDbl cpu f
      (fromIntegral (sx64 (readReg cpu r)) :: Double)))
  MCGDBR r f m3 -> do
    w <- cgdbrConvert (readFRegDbl cpu f) m3
    Right (advance (writeReg cpu r w))
  MADBR d s ->
    Right (advance (writeFRegDbl cpu d
      (readFRegDbl cpu d + readFRegDbl cpu s)))
  MSDBR d s ->
    Right (advance (writeFRegDbl cpu d
      (readFRegDbl cpu d - readFRegDbl cpu s)))
  MMDBR d s ->
    Right (advance (writeFRegDbl cpu d
      (readFRegDbl cpu d * readFRegDbl cpu s)))
  MDDBR d s ->
    Right (advance (writeFRegDbl cpu d
      (readFRegDbl cpu d / readFRegDbl cpu s)))
  MAEBR d s ->
    Right (advance (writeFRegFlt cpu d
      (readFRegFlt cpu d + readFRegFlt cpu s)))
  MSEBR d s ->
    Right (advance (writeFRegFlt cpu d
      (readFRegFlt cpu d - readFRegFlt cpu s)))
  MMEBR d s ->
    Right (advance (writeFRegFlt cpu d
      (readFRegFlt cpu d * readFRegFlt cpu s)))
  MDEBR d s ->
    Right (advance (writeFRegFlt cpu d
      (readFRegFlt cpu d / readFRegFlt cpu s)))
  MCDFBR f r ->
    Right (advance (writeFRegDbl cpu f
      (fromIntegral (fromIntegral (readReg cpu r .&. 0xFFFFFFFF) :: Int32))))
  MCDFBRA f r m ->
    -- The fixed-32 to BFP-long conversion is exact, so every @M3@ in
    -- 0..7 behaves identically; anything else is a malformed rounding
    -- form (the encoder refuses it, the oracle traps hand bytes).
    if m < 0 || m > 7
      then Left ("s390x: CDFBRA unsupported M3 " ++ show m)
      else Right (advance (writeFRegDbl cpu f
        (fromIntegral (fromIntegral (readReg cpu r .&. 0xFFFFFFFF) :: Int32))))
  MCGDBRA r f m -> do
    w <- cgdbrConvert (readFRegDbl cpu f) m
    Right (advance (writeReg cpu r w))
  MCFDBR r f m3 -> do
    w32 <- cfdbrConvert (readFRegDbl cpu f) m3
    let old = readReg cpu r
        v = (old .&. 0xFFFFFFFF00000000) .|. fromIntegral w32
    Right (advance (writeReg cpu r v))
  MLDGR f r -> Right (advance (writeFReg cpu f (readReg cpu r)))
  MLGDR r f -> Right (advance (writeReg cpu r (readFReg cpu f)))
  MSTMG r1 r3 disp b ->
    let a = (if b == 0 then 0 else readReg cpu b) + fromIntegral disp
        regs = wrapRange r1 r3
        cpu' = foldStrict
          (\c (k, r) -> writeMem64 c (a + 8 * fromIntegral k) (readReg c r))
          cpu (zip [(0 :: Int) ..] regs)
    in Right (advance cpu')
  MLMG r1 r3 disp b ->
    let a = (if b == 0 then 0 else readReg cpu b) + fromIntegral disp
        regs = wrapRange r1 r3
        cpu' = foldStrict
          (\c (k, r) -> writeReg c r (readMem64 c (a + 8 * fromIntegral k)))
          cpu (zip [(0 :: Int) ..] regs)
    in Right (advance cpu')
  MBRCL m i2 ->
    if m < 0 || m > 15
      then Left "s390x: bad BRCL mask"
      else if maskTakes m (cpuCc cpu)
        then Right cpu{cpuPc = cpuPc cpu + 2 * fromIntegral i2}
        else Right (advance cpu)
  MEXRL r i2 -> do
    -- Execute-relative: run the single target instruction inline and
    -- continue past the @EXRL@. The oracle subset pins the OR register
    -- to @%r0@ (no OR effect, matching the NCG hint emission) and
    -- rejects branch and nested-@EXRL@ targets the way hardware
    -- raises a specification exception for them.
    if r /= 0
      then Left "s390x: EXRL OR register outside subset"
      else Right ()
    let exrlPc = cpuPc cpu
        t = exrlPc + 2 * fromIntegral i2
    if t `mod` 2 /= 0
      then Left "s390x: unaligned EXRL halfword target"
      else Right ()
    (top, _) <- decodeAt (progCode prog) t
    case top of
      MBRCL _ _ -> Left "s390x: EXRL branch target"
      MBRC _ _ -> Left "s390x: EXRL branch target"
      MBRCT _ _ -> Left "s390x: EXRL branch target"
      MBCR _ _ -> Left "s390x: EXRL branch target"
      MBRASL _ _ -> Left "s390x: EXRL branch target"
      MCGIJ _ _ _ _ -> Left "s390x: EXRL branch target"
      MEXRL _ _ -> Left "s390x: EXRL branch target"
      _ -> do
        cpu' <- execOp prog top 0 cpu{cpuPc = t}
        Right cpu'{cpuPc = exrlPc + fromIntegral len}
  MAGSI disp b imm -> do
    -- Memory add of a signed-8 immediate with @AGFI@ condition-code
    -- semantics (See Note [s390x variadic prologue and compact
    -- sequences] in S390xBinaryEncode).
    let a = (if b == 0 then 0 else readReg cpu b) + fromIntegral disp
        old = readMem64 cpu a
        addend = fromIntegral imm :: Word64
        v = old + addend
    Right (advance (writeMem64 cpu{cpuCc = addCc old addend} a v))
  MCGIJ r imm m off -> do
    -- Signed compare of @r@ against the sign-extended immediate,
    -- branching on the @BRC@ mask rule and leaving CC set.
    if m < 0 || m > 15
      then Left "s390x: bad CGIJ mask"
      else Right ()
    let cc = case compare (sx64 (readReg cpu r)) (fromIntegral imm :: Int64) of
          EQ -> 0
          LT -> 1
          GT -> 2
    if maskTakes m cc
      then Right cpu{cpuCc = cc, cpuPc = cpuPc cpu + fromIntegral (2 * off)}
      else Right cpu{cpuCc = cc, cpuPc = cpuPc cpu + fromIntegral len}
  where
    advance :: Cpu -> Cpu
    advance c = c{cpuPc = cpuPc c + fromIntegral len}
    -- | Effective address: base register plus unsigned displacement.
    -- Register 0 means "no base", matching hardware @B2=0@.
    effAddr :: Cpu -> Int -> Int -> Word64
    effAddr c b disp =
      (if b == 0 then 0 else readReg c b) + fromIntegral disp
    -- | PC-relative literal-pool address: @PC + 2*i2@, fail-closed
    -- unless 4-byte aligned (See Note [s390x literal pool] in
    -- S390xBinaryEncode; 'S390xBinaryEncode.checkLiteralAlign' is the
    -- static half of the same gate).
    poolAddr :: Cpu -> Int32 -> Either String Word64
    poolAddr c i2 = do
      let a = cpuPc c + 2 * fromIntegral i2
      if a `mod` 4 /= 0
        then Left "s390x: misaligned literal pool access"
        else Right a

-- | BFP-to-fixed conversion for @CGDBR@: Haskell 'Double' to signed
-- 64-bit with the @M3@ rounding mode. Modes 0 and 4 round to nearest
-- (ties to even, matching the FPC default the oracle pins); 5 rounds
-- toward zero, 6 toward +inf, 7 toward -inf. Fails closed on
-- unmodelled @M3@ values and — matching a trapping FPC mask model —
-- on non-finite or out-of-range inputs (hardware would raise an IEEE
-- exception instead of producing a wrapped value).
cgdbrConvert :: Double -> Int -> Either String Word64
cgdbrConvert d m3 = do
  toInt <- case m3 of
    0 -> Right (round :: Double -> Int64)
    4 -> Right (round :: Double -> Int64)
    5 -> Right (truncate :: Double -> Int64)
    6 -> Right (ceiling :: Double -> Int64)
    7 -> Right (floor :: Double -> Int64)
    _ -> Left ("s390x: CGDBR unsupported M3 " ++ show m3)
  if isNaN d || isInfinite d
    then Left "s390x: CGDBR non-finite trap"
    else Right ()
  if d < negTwo63 || d >= two63
    then Left "s390x: CGDBR out-of-range trap"
    else Right ()
  Right (fromIntegral (toInt d) :: Word64)
  where
    negTwo63 :: Double
    negTwo63 = -9223372036854775808.0
    two63 :: Double
    two63 = 9223372036854775808.0

-- | BFP-long to signed-32 conversion for @CFDBR@: the same rounding
-- modes and trapping FPC mask model as 'cgdbrConvert', narrowed to
-- the 32-bit range. Fails closed on unmodelled @M3@ values and on
-- non-finite or out-of-range inputs.
cfdbrConvert :: Double -> Int -> Either String Word32
cfdbrConvert d m3 = do
  toInt <- case m3 of
    0 -> Right (round :: Double -> Int32)
    4 -> Right (round :: Double -> Int32)
    5 -> Right (truncate :: Double -> Int32)
    6 -> Right (ceiling :: Double -> Int32)
    7 -> Right (floor :: Double -> Int32)
    _ -> Left ("s390x: CFDBR unsupported M3 " ++ show m3)
  if isNaN d || isInfinite d
    then Left "s390x: CFDBR non-finite trap"
    else Right ()
  if d < negTwo31 || d >= two31
    then Left "s390x: CFDBR out-of-range trap"
    else Right ()
  Right (fromIntegral (toInt d) :: Word32)
  where
    negTwo31 :: Double
    negTwo31 = -2147483648.0
    two31 :: Double
    two31 = 2147483648.0
