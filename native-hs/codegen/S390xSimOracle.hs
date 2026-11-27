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
  , readReg
  , writeReg
  , readFReg
  , writeFReg
  , readMem64
  , writeMem64
  ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Int (Int16, Int32, Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

import S390xBinaryEncode
  ( S390xInstr
  , SEnc (..)
  , collectLabels
  , encodeProc
  , resolveReloc
  )

-- | Byte-addressed RAM.
type Mem = Map Word64 Word8

-- | CPU state: 16 GPRs, 16 FPRs (raw double bits), condition code,
-- PC, RAM, link stack.
data Cpu = Cpu
  { cpuR :: !(Map Int Word64)
  , cpuF :: !(Map Int Word64)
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
initCpu = Cpu Map.empty Map.empty 0 Map.empty 0 [] Nothing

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

-- | View an FPR as a Haskell 'Double' (BFP long).
readFRegDbl :: Cpu -> Int -> Double
readFRegDbl cpu f = castWord64ToDouble (readFReg cpu f)

-- | Write a Haskell 'Double' to an FPR (BFP long).
writeFRegDbl :: Cpu -> Int -> Double -> Cpu
writeFRegDbl cpu f d = writeFReg cpu f (castDoubleToWord64 d)

-- | View 8 bytes of big-endian RAM as a Haskell 'Double' (BFP long).
readMemDbl :: Cpu -> Word64 -> Double
readMemDbl cpu a = castWord64ToDouble (readMem64 cpu a)

-- | Big-endian 64-bit RAM load.
readMem64 :: Cpu -> Word64 -> Word64
readMem64 cpu a = foldl step 0 [0 .. 7]
  where
    step :: Word64 -> Word64 -> Word64
    step acc k = (acc `shiftL` 8)
      .|. fromIntegral (Map.findWithDefault 0 (a + k) (cpuMem cpu))

-- | Big-endian 64-bit RAM store.
writeMem64 :: Cpu -> Word64 -> Word64 -> Cpu
writeMem64 cpu a v = cpu{cpuMem = mem'}
  where
    mem' = foldl step (cpuMem cpu) [0 .. 7]
    step :: Mem -> Int -> Mem
    step m k = Map.insert (a + fromIntegral k)
      (fromIntegral (v `shiftR` (8 * (7 - k)))) m

-- | Instruction length from the first byte. 'Nothing' = unknown opcode.
instrLength :: Word8 -> Maybe Int
instrLength b
  | b == 0x07 = Just 2
  | b == 0x60 = Just 4
  | b == 0x68 = Just 4
  | b == 0xB3 = Just 4
  | b == 0xB9 = Just 4
  | b == 0xA7 = Just 4
  | b == 0xC0 = Just 6
  | b == 0xE3 = Just 6
  | b == 0xEB = Just 6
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
  | MSTG !Int !Int !Int
  | MLG !Int !Int !Int
  | MCSG !Int !Int !Int !Int
  | MLD !Int !Int !Int
  | MSTD !Int !Int !Int
  | MADB !Int !Int !Int
  | MSDB !Int !Int !Int
  | MMDB !Int !Int !Int
  | MDDB !Int !Int !Int
  | MCDBR !Int !Int
  | MCDGBR !Int !Int
  | MCGDBR !Int !Int !Int
  | MBRCL !Int !Int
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

-- | Decode the instruction at @pc@. 'Left' = unknown opcode or a
-- truncated fetch.
decodeAt :: Map Word64 Word8 -> Word64 -> Either String (MicroOp, Int)
decodeAt code pc = do
  b0 <- fetchByte 0
  len <- maybe (Left ("s390x: unknown opcode " ++ show b0)) Right (instrLength b0)
  bs <- mapM fetchByte [0 .. fromIntegral (len - 1)]
  case (b0, len) of
    (0x07, 2) -> Right (MBCR reg4 reg0, 2)
      where
        reg4 = fromIntegral ((bs !! 1) `shiftR` 4)
        reg0 = fromIntegral ((bs !! 1) .&. 0xF)
    -- RRE is 4 bytes: @B9@, op, unused @00@, @(r1, r2)@. The
    -- unused third byte is ignored (hardware ignores it too).
    (0xB9, 4) -> decodeRRE (bs !! 1) (fromIntegral ((bs !! 3) `shiftR` 4))
      (fromIntegral ((bs !! 3) .&. 0xF))
    (0xA7, 4) -> decodeRIA
      (fromIntegral ((bs !! 1) `shiftR` 4))
      (fromIntegral ((bs !! 1) .&. 0xF))
      (sx16 (drop 2 bs))
    (0xC0, 6) -> decodeRIL
      (fromIntegral ((bs !! 1) `shiftR` 4))
      (fromIntegral ((bs !! 1) .&. 0xF))
      (fromIntegral (get32 (drop 2 bs)) :: Int32)
    (0x60, 4) -> decodeRXA MSTD
      (fromIntegral ((bs !! 1) `shiftR` 4))
      (fromIntegral ((bs !! 2) `shiftR` 4))
      (disp12 (bs !! 2) (bs !! 3))
    (0x68, 4) -> decodeRXA MLD
      (fromIntegral ((bs !! 1) `shiftR` 4))
      (fromIntegral ((bs !! 2) `shiftR` 4))
      (disp12 (bs !! 2) (bs !! 3))
    (0xB3, 4) -> decodeB3 (bs !! 1) (bs !! 2)
      (fromIntegral ((bs !! 3) `shiftR` 4))
      (fromIntegral ((bs !! 3) .&. 0xF))
    (0xE3, 6) -> decodeRXY (bs !! 5)
      (fromIntegral ((bs !! 1) `shiftR` 4))
      (fromIntegral ((bs !! 2) `shiftR` 4))
      (disp12 (bs !! 2) (bs !! 3))
    (0xED, 6) -> decodeRXE (bs !! 5)
      (fromIntegral ((bs !! 1) `shiftR` 4))
      (fromIntegral ((bs !! 2) `shiftR` 4))
      (disp20 (bs !! 2) (bs !! 3) (bs !! 4))
    (0xEB, 6)
      | bs !! 5 == 0x0C -> Right
          (MSRLG
            (fromIntegral ((bs !! 1) `shiftR` 4))
            (fromIntegral ((bs !! 1) .&. 0xF))
            (disp20 (bs !! 2) (bs !! 3) (bs !! 4))
            (fromIntegral ((bs !! 2) `shiftR` 4)), 6)
      | bs !! 5 == 0x30 -> Right
          (MCSG
            (fromIntegral ((bs !! 1) `shiftR` 4))
            (fromIntegral ((bs !! 1) .&. 0xF))
            (disp12 (bs !! 2) (bs !! 3))
            (fromIntegral ((bs !! 2) `shiftR` 4)), 6)
      | otherwise -> Left "s390x: unknown EB op"
    _ -> Left "s390x: unknown opcode shape"
  where
    fetchByte :: Word64 -> Either String Word8
    fetchByte k = maybe
      (Left "s390x: fetch outside code")
      Right
      (Map.lookup (pc + k) code)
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
    -- RI-a low nibble selects the halfword-immediate op.
    decodeRIA :: Int -> Int -> Int -> Either String (MicroOp, Int)
    decodeRIA m op i2 = case op of
      4 -> Right (MBRC m i2, 4)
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
    -- RXY-a last byte selects load vs store.
    decodeRXY :: Word8 -> Int -> Int -> Int -> Either String (MicroOp, Int)
    decodeRXY op r b d = case op of
      0x04 -> Right (MLG r d b, 6)
      0x24 -> Right (MSTG r d b, 6)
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
    -- @B3@ second byte selects the BFP register op. @M4@ (low nibble
    -- of the third byte) is ignored; @CGDBR@ packs @(srcF, dstR)@ in
    -- the last byte with @M3@ in the third byte's high nibble.
    decodeB3 :: Word8 -> Word8 -> Int -> Int -> Either String (MicroOp, Int)
    decodeB3 op m3m4 r1 r2 = case op of
      0x19 -> Right (MCDBR r1 r2, 4)
      0xA5 -> Right (MCDGBR r1 r2, 4)
      0xA9 -> Right (MCGDBR r2 r1 (fromIntegral (m3m4 `shiftR` 4)), 4)
      _ -> Left "s390x: unknown BFP (B3) op"

-- | Assemble @is@ at @base@: resolve labels, patch PC-relative
-- relocations. Fails closed on unencodable instructions, unknown or
-- out-of-range relocations, and misaligned bases.
loadProc :: Word64 -> [S390xInstr] -> Either String Prog
loadProc base is
  | base `mod` 2 /= 0 = Left "s390x: misaligned code base"
  | otherwise = do
      enc <- maybe (Left "s390x: unencodable instruction") Right (encodeProc is)
      let labelOffs = collectLabels is
          syms = Map.fromList
            [ (l, base + fromIntegral off) | (l, off) <- labelOffs ]
      code <- foldl (step syms) (Right Map.empty) enc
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
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (foldl (\m' (a, b) -> Map.insert a b m') m (zip addrs bytes))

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
runProcF prog entry regs fregs sp fuel = go cpu0 fuel
  where
    cpu0 = (initCpu{cpuPc = entry})
      { cpuR = Map.fromList ((14, sentinelLr) : (15, sp) : regs)
      , cpuF = Map.fromList fregs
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
  cpu' <- execOp op len cpu
  if cpuPc cpu' == sentinelLr
    then Right (cpu', True)
    else Right (cpu', False)

-- | Execute one decoded operation; @len@ is the current PC advance
-- unless the operation sets @cpuPc@ itself.
execOp :: MicroOp -> Int -> Cpu -> Either String Cpu
execOp op len cpu = case op of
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
  MSTG s disp b ->
    let a = readReg cpu b + fromIntegral disp
    in Right (advance (writeMem64 cpu a (readReg cpu s)))
  MLG d disp b ->
    let a = readReg cpu b + fromIntegral disp
    in Right (advance (writeReg cpu d (readMem64 cpu a)))
  MCSG r1 r3 disp b ->
    let a = readReg cpu b + fromIntegral disp
        old = readMem64 cpu a
    in if old == readReg cpu r1
       then Right (advance (writeMem64 cpu{cpuCc = 0} a (readReg cpu r3)))
       else Right (advance
         ((writeReg cpu r1 old){cpuCc = 1}))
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
  MBRCL m i2 ->
    if m < 0 || m > 15
      then Left "s390x: bad BRCL mask"
      else if maskTakes m (cpuCc cpu)
        then Right cpu{cpuPc = cpuPc cpu + 2 * fromIntegral i2}
        else Right (advance cpu)
  where
    advance :: Cpu -> Cpu
    advance c = c{cpuPc = cpuPc c + fromIntegral len}
    -- | Effective address: base register plus unsigned displacement.
    -- Register 0 means "no base", matching hardware @B2=0@.
    effAddr :: Cpu -> Int -> Int -> Word64
    effAddr c b disp =
      (if b == 0 then 0 else readReg c b) + fromIntegral disp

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
