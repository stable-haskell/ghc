-- SPDX-License-Identifier: Apache-2.0
-- | Slices 1--2: pure-Haskell PowerPC64 little-endian execution oracle.
--
-- The oracle decodes the exact little-endian byte stream emitted by
-- 'Ppc64BinaryEncode' through an independent field-level decode path and
-- executes it with an explicit 32x64-bit register file, a 32-entry
-- floating-point register file (raw IEEE-754 double bits), link register,
-- 8-field condition register and little-endian RAM. Branches resolve
-- through the same 'Ppc64BinaryEncode.resolveReloc' the linker uses, so
-- the oracle executes real machine code rather than mocked ASTs. A
-- tail-call @B@ after an ELFv2 frame tear-down needs no special case: it
-- is an ordinary link-less branch that keeps the caller's return address
-- in @LR@ while the torn-down frame restores @%r1@.
--
-- Note [PowerPC64 deterministic Slices 1--2 choices]:
-- Unsigned 64-bit division by zero fails closed ('Left'); the
-- @0x8000000000000000 \/ -1@ overflow quotient wraps to @0x8000000000000000@
-- (a conforming pick: hardware leaves it undefined without @OE@).
-- @SRAD@ amounts use the low 7 bits and saturate past 63 to the sign fill.
-- @Rc=1@ record forms, @AA@\/@LK@-decorated branches and @XO@ variants
-- outside the Slices 1--2 subset fail closed as unsupported.
-- Floating-point arithmetic follows the host IEEE-754 double semantics
-- bit-for-bit through 'GHC.Float.castWord64ToDouble' round trips, so
-- @FADD@\/@FSUB@\/@FMUL@\/@FDIV@ (including @Inf@\/@NaN@ results) agree with
-- hardware; @FCMPU@ reports unordered (@UN=1@) when either operand is @NaN@.
-- @FCTIDZ@ on @NaN@, infinities, or doubles outside the @int64@ range fails
-- closed (hardware leaves the result undefined there).
module Ppc64SimOracle
  ( Mem
  , Cpu (..)
  , Prog (..)
  , MicroOp (..)
  , initCpu
  , decodeAt
  , loadProc
  , loadProcFull
  , entryAddr
  , runProc
  , runProcF
  , runProcFMem
  , readReg
  , writeReg
  , readFReg
  , writeFReg
  , readMem64
  , writeMem64
  ) where

import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR, xor)
import Data.Int (Int16, Int32, Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

import Ppc64BinaryEncode
  ( PpcInstr
  , PEnc (..)
  , PRelocKind (..)
  , collectLabels
  , encodeProc
  , resolveReloc
  )

-- | Byte-addressed RAM.
type Mem = Map Word64 Word8

-- | CPU state: 32 GPRs, 32 FPRs (raw double bits), link register,
-- condition register, RAM, PC.
data Cpu = Cpu
  { cpuR :: !(Map Int Word64)
  , cpuF :: !(Map Int Word64)
  , cpuLr :: !Word64
  , cpuCr :: !Word32
  , cpuMem :: !Mem
  , cpuPc :: !Word64
  } deriving (Eq, Show)

-- | Assembled program: byte-addressed code plus entry symbols.
data Prog = Prog
  { progCode :: !(Map Word64 Word8)
  , progSyms :: !(Map String Word64)
  } deriving (Eq, Show)

-- | Sentinel return address: branching here finishes the run.
sentinelLr :: Word64
sentinelLr = 0xFFFFFFFFFFFFFFFC

initCpu :: Cpu
initCpu = Cpu Map.empty Map.empty sentinelLr 0 Map.empty 0

readReg :: Cpu -> Int -> Word64
readReg cpu r = Map.findWithDefault 0 r (cpuR cpu)

writeReg :: Cpu -> Int -> Word64 -> Cpu
writeReg cpu r v = cpu{cpuR = Map.insert r v (cpuR cpu)}

-- | Raw double bits in floating-point register @fN@ (missing = @+0.0@).
readFReg :: Cpu -> Int -> Word64
readFReg cpu r = Map.findWithDefault 0 r (cpuF cpu)

writeFReg :: Cpu -> Int -> Word64 -> Cpu
writeFReg cpu r v = cpu{cpuF = Map.insert r v (cpuF cpu)}

-- | Little-endian 64-bit RAM load.
readMem64 :: Cpu -> Word64 -> Word64
readMem64 cpu a = foldl step 0 [0 .. 7]
  where
    step :: Word64 -> Word64 -> Word64
    step acc k = acc
      .|. (fromIntegral (Map.findWithDefault 0 (a + k) (cpuMem cpu)) `shiftL` (8 * fromIntegral k))

-- | Little-endian 64-bit RAM store.
writeMem64 :: Cpu -> Word64 -> Word64 -> Cpu
writeMem64 cpu a v = cpu{cpuMem = mem'}
  where
    mem' = foldl step (cpuMem cpu) [0 .. 7]
    step :: Mem -> Word64 -> Mem
    step m k = Map.insert (a + k)
      (fromIntegral ((v `shiftR` (8 * fromIntegral k)) .&. 0xFF)) m

-- | Decoded micro-operations: an independent path over the Slice 1
-- byte fields. Every word is 4 bytes; @MBlr@ carries no operand.
data MicroOp
  = MAddi !Int !Int !Int -- ^ RT, RA (0 = literal zero), signed SI
  | MAddis !Int !Int !Int -- ^ RT, RA (0 = literal zero), signed SI
  | MOri !Int !Int !Int -- ^ RA, RS, unsigned UI
  | MOris !Int !Int !Int -- ^ RA, RS, unsigned UI
  | MAdd !Int !Int !Int -- ^ RT, RA, RB
  | MSubf !Int !Int !Int -- ^ RT, RA, RB (@RB-RA@)
  | MMulld !Int !Int !Int
  | MDivd !Int !Int !Int
  | MAnd !Int !Int !Int
  | MOr !Int !Int !Int
  | MXor !Int !Int !Int
  | MSld !Int !Int !Int
  | MSrd !Int !Int !Int
  | MSrad !Int !Int !Int
  | MLd !Int !Int !Int -- ^ RT, RA (0 = literal zero), signed D
  | MStd !Int !Int !Int -- ^ RS, RA (0 = literal zero), signed D
  | MLfd !Int !Int !Int -- ^ FRT, RA (0 = literal zero), signed D
  | MStfd !Int !Int !Int -- ^ FRS, RA (0 = literal zero), signed D
  | MFadd !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFsub !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFmul !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFdiv !Int !Int !Int -- ^ FRT, FRA, FRB
  | MFcmpu !Int !Int !Int -- ^ BF, FRA, FRB
  | MFcfid !Int !Int -- ^ FRT, FRB
  | MFctidz !Int !Int -- ^ FRT, FRB
  | MCmpd !Int !Int !Int -- ^ BF, RA, RB
  | MBc !Int !Int !Word64 -- ^ BO, BI, target
  | MB !Word64 !Bool -- ^ target, link?
  | MBlr
  | MMflr !Int
  | MMtlr !Int
  deriving (Eq, Show)

-- | Read a little-endian 32-bit word.
get32 :: [Word8] -> Word32
get32 bs = case bs of
  [a, b, c, d] ->
    fromIntegral a .|. (fromIntegral b `shiftL` 8)
      .|. (fromIntegral c `shiftL` 16) .|. (fromIntegral d `shiftL` 24)
  _ -> 0

-- | Sign-extend a 16-bit field.
sx16 :: Word16 -> Int
sx16 w = fromIntegral (fromIntegral w :: Int16)

-- | Sign-extend a 24-bit branch field.
sx24 :: Word32 -> Integer
sx24 w =
  let v = toInteger (w .&. 0xFFFFFF)
  in if v >= 8388608 then v - 16777216 else v

-- | Sign-extend a 14-bit branch field.
sx14 :: Word32 -> Integer
sx14 w =
  let v = toInteger (w .&. 0x3FFF)
  in if v >= 8192 then v - 16384 else v

-- | Decode the instruction at @pc@. 'Left' = misaligned PC, truncated
-- fetch, unknown opcode\/XO, or an out-of-contract field (record bit,
-- address override, unsupported branch variant, non-CMPD compare).
decodeAt :: Map Word64 Word8 -> Word64 -> Either String MicroOp
decodeAt code pc = do
  if pc `mod` 4 /= 0
    then Left "ppc64: misaligned PC"
    else Right ()
  bs <- mapM fetchByte [0 .. 3]
  let w = get32 bs
      op = w `shiftR` 26
  case op of
    14 -> Right (MAddi (field w 21) (field w 16) (sx16 (fromIntegral (w .&. 0xFFFF))))
    15 -> Right (MAddis (field w 21) (field w 16) (sx16 (fromIntegral (w .&. 0xFFFF))))
    24 -> Right (MOri (field w 16) (field w 21) (fromIntegral (w .&. 0xFFFF)))
    25 -> Right (MOris (field w 16) (field w 21) (fromIntegral (w .&. 0xFFFF)))
    31 -> decodeX w
    58 -> decodeDS MLd w
    62 -> decodeDS MStd w
    50 -> decodeDF MLfd w
    54 -> decodeDF MStfd w
    63 -> decodeF w
    16 -> do
      let bo = field w 21
          bi = field w 16
          aa = fromIntegral ((w `shiftR` 1) .&. 1) :: Int
          lk = w .&. 1
      if aa /= 0 || lk /= 0
        then Left "ppc64: BC with AA/LK unsupported"
        else Right ()
      if bo /= 4 && bo /= 12 && bo /= 20
        then Left "ppc64: unsupported BC BO"
        else Right ()
      let target = pcOffset pc (sx14 ((w `shiftR` 2) .&. 0x3FFF) * 4)
      Right (MBc bo bi target)
    18 -> do
      let aa = fromIntegral ((w `shiftR` 1) .&. 1) :: Int
          lk = w .&. 1
      if aa /= 0
        then Left "ppc64: B with AA unsupported"
        else Right ()
      let target = pcOffset pc (sx24 ((w `shiftR` 2) .&. 0xFFFFFF) * 4)
      Right (MB target (lk == 1))
    19 -> do
      let bo = field w 21
          bi = field w 16
          xo = fromIntegral ((w `shiftR` 1) .&. 0x3FF) :: Int
          lk = w .&. 1
      if xo /= 16 || lk /= 0 || bo /= 20 || bi /= 0
        then Left "ppc64: unsupported XL form (want BLR)"
        else Right MBlr
    _ -> Left "ppc64: unknown opcode"
  where
    fetchByte :: Word64 -> Either String Word8
    fetchByte k = maybe
      (Left "ppc64: fetch outside code")
      Right
      (Map.lookup (pc + k) code)
    field :: Word32 -> Int -> Int
    field w n = fromIntegral ((w `shiftR` n) .&. 31)
    pcOffset :: Word64 -> Integer -> Word64
    pcOffset base d = fromInteger (toInteger base + d)
    -- | X-form dispatch on the 10-bit @XO@ field.
    decodeX :: Word32 -> Either String MicroOp
    decodeX w = do
      let xo = fromIntegral ((w `shiftR` 1) .&. 0x3FF) :: Int
          rc = w .&. 1
          rt = field w 21
          ra = field w 16
          rb = field w 11
      if rc /= 0
        then Left "ppc64: record (@Rc=1@) form unsupported"
        else Right ()
      case xo of
        266 -> Right (MAdd rt ra rb)
        40 -> Right (MSubf rt ra rb)
        233 -> Right (MMulld rt ra rb)
        489 -> Right (MDivd rt ra rb)
        28 -> Right (MAnd rt ra rb)
        444 -> Right (MOr rt ra rb)
        316 -> Right (MXor rt ra rb)
        27 -> Right (MSld rt ra rb)
        539 -> Right (MSrd rt ra rb)
        794 -> Right (MSrad rt ra rb)
        0 -> do
          let bf = fromIntegral ((w `shiftR` 23) .&. 7) :: Int
              l = fromIntegral ((w `shiftR` 21) .&. 1) :: Int
          if l /= 1
            then Left "ppc64: CMPW (L=0) unsupported"
            else Right (MCmpd bf ra rb)
        339 -> do
          let spr = fromIntegral ((w `shiftR` 11) .&. 0x3FF) :: Int
          if spr /= 256
            then Left "ppc64: MFLR with bad SPR"
            else Right (MMflr rt)
        467 -> do
          let spr = fromIntegral ((w `shiftR` 11) .&. 0x3FF) :: Int
          if spr /= 256
            then Left "ppc64: MTLR with bad SPR"
            else Right (MMtlr rt)
        _ -> Left "ppc64: unknown X-form XO"
    -- | D-form floating-point dispatch (@LFD@\/@STFD@: the low 16
    -- bits are all displacement, with no @XO@ sub-field).
    decodeDF :: (Int -> Int -> Int -> MicroOp) -> Word32 -> Either String MicroOp
    decodeDF con w =
      Right (con (field w 21) (field w 16)
        (sx16 (fromIntegral (w .&. 0xFFFF))))
    -- | @PO=63@ floating-point dispatch on the 10-bit @XO@ field.
    decodeF :: Word32 -> Either String MicroOp
    decodeF w = do
      let xo = fromIntegral ((w `shiftR` 1) .&. 0x3FF) :: Int
          rc = w .&. 1
          frt = field w 21
          fra = field w 16
          frb = field w 11
      if rc /= 0
        then Left "ppc64: FP record (@Rc=1@) form unsupported"
        else Right ()
      case xo of
        21 -> Right (MFadd frt fra frb)
        20 -> Right (MFsub frt fra frb)
        25 -> Right (MFmul frt fra frb)
        18 -> Right (MFdiv frt fra frb)
        0 -> do
          if frt `mod` 4 /= 0
            then Left "ppc64: FCMPU with nonzero reserved bits"
            else Right (MFcmpu (frt `div` 4) fra frb)
        846 -> do
          if fra /= 0
            then Left "ppc64: FCFID with nonzero FRA"
            else Right (MFcfid frt frb)
        815 -> do
          if fra /= 0
            then Left "ppc64: FCTIDZ with nonzero FRA"
            else Right (MFctidz frt frb)
        _ -> Left "ppc64: unknown FP XO"
    -- | DS-form dispatch (LD\/STD share the field layout).
    decodeDS :: (Int -> Int -> Int -> MicroOp) -> Word32 -> Either String MicroOp
    decodeDS con w = do
      let xo = w .&. 3
      if xo /= 0
        then Left "ppc64: DS-form with nonzero XO"
        else Right ()
      let ds = sx14 ((w `shiftR` 2) .&. 0x3FFF) * 4
      if ds < -32768 || ds > 32767
        then Left "ppc64: DS offset out of range"
        else Right ()
      Right (con (field w 21) (field w 16) (fromInteger ds))

-- | Assemble @is@ at @base@: resolve @R_PPC64_REL24@ relocations
-- PC-relatively. Fails closed on unencodable instructions, unknown or
-- out-of-range relocations, misaligned bases and @TOC16@ relocations
-- (which need a TOC base; see Slice 2).
loadProc :: Word64 -> [PpcInstr] -> Either String Prog
loadProc base is
  | base `mod` 4 /= 0 = Left "ppc64: misaligned code base"
  | otherwise = do
      enc <- maybe (Left "ppc64: unencodable instruction") Right (encodeProc is)
      let labelOffs = collectLabels is
          syms = Map.fromList
            [ (l, base + fromIntegral off) | (l, off) <- labelOffs ]
      code <- foldl (step syms) (Right Map.empty) enc
      Right (Prog code syms)
  where
    step :: Map String Word64 -> Either String (Map Word64 Word8)
      -> (Int, PEnc) -> Either String (Map Word64 Word8)
    step syms acc (off, ew) = do
      m <- acc
      let site = base + fromIntegral off
      bytes <- case ew of
        PWord bs -> Right bs
        PReloc RK_REL24 sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24 tmpl site target
        PReloc _ sym _ ->
          Left ("ppc64: TOC relocation needs a TOC base: " ++ sym)
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (foldl (\m' (a, b) -> Map.insert a b m') m (zip addrs bytes))

-- | Assemble @is@ at @base@ with a TOC base and extra absolute symbols.
-- @R_PPC64_REL24@ resolves against labels first, then @extras@ (external
-- PLT targets; See Note [PowerPC64 PLT calls are REL24 to UNDEF]). The
-- @RK_TOC16_*@ pair (See Note [PowerPC64 TOC access sequence]) resolves
-- against labels or @extras@ with @tocBase@ as the relocation site. Fails
-- closed on unencodable instructions, dangling symbols, misaligned or
-- out-of-range relocations and misaligned bases.
loadProcFull :: Word64 -> Word64 -> [(String, Word64)] -> [PpcInstr]
  -> Either String Prog
loadProcFull base tocBase extras is
  | base `mod` 4 /= 0 = Left "ppc64: misaligned code base"
  | otherwise = do
      enc <- maybe (Left "ppc64: unencodable instruction") Right (encodeProc is)
      let labelOffs = collectLabels is
          syms = Map.fromList
            (extras
              ++ [(l, base + fromIntegral off) | (l, off) <- labelOffs])
      code <- foldl (step syms) (Right Map.empty) enc
      Right (Prog code syms)
  where
    step :: Map String Word64 -> Either String (Map Word64 Word8)
      -> (Int, PEnc) -> Either String (Map Word64 Word8)
    step syms acc (off, ew) = do
      m <- acc
      let site = base + fromIntegral off
      bytes <- case ew of
        PWord bs -> Right bs
        PReloc RK_REL24 sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_REL24 tmpl site target
        PReloc RK_TOC16_HA sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TOC16_HA tmpl tocBase target
        PReloc RK_TOC16_LO_DS sym tmpl -> case Map.lookup sym syms of
          Nothing -> Left ("ppc64: unresolved symbol " ++ sym)
          Just target -> resolveReloc RK_TOC16_LO_DS tmpl tocBase target
      let addrs = [site .. site + fromIntegral (length bytes - 1)]
      Right (foldl (\m' (a, b) -> Map.insert a b m') m (zip addrs bytes))

-- | Look up an entry label.
entryAddr :: Prog -> String -> Maybe Word64
entryAddr prog l = Map.lookup l (progSyms prog)

-- | Signed 64-bit view of a register for compare\/divide logic.
sx64 :: Word64 -> Int64
sx64 = fromIntegral

-- | Binary IEEE-754 double operation over two FPRs' raw bits.
fop :: Int -> Int -> (Double -> Double -> Double) -> Cpu -> Double
fop a b f cpu =
  f (castWord64ToDouble (readFReg cpu a)) (castWord64ToDouble (readFReg cpu b))

-- | Set condition-register field @bf@ to @LT=8\/GT=4\/EQ=2@ (@SO=0@).
setCr :: Cpu -> Int -> Word64 -> Word64 -> Cpu
setCr cpu bf a b =
  let f = case compare (sx64 a) (sx64 b) of
        LT -> 8
        GT -> 4
        EQ -> 2
      sh = 4 * (7 - bf)
      cleared = cpuCr cpu .&. complement (0xF `shiftL` sh)
  in cpu{cpuCr = cleared .|. (f `shiftL` sh)}

-- | Set condition-register field @bf@ to the @FCMPU@ result:
-- @LT=8\/GT=4\/EQ=2@, or unordered @UN=1@ when either operand is @NaN@.
setCrFpu :: Cpu -> Int -> Double -> Double -> Cpu
setCrFpu cpu bf a b =
  let f
        | isNaN a || isNaN b = 1
        | a < b = 8
        | a > b = 4
        | otherwise = 2
      sh = 4 * (7 - bf)
      cleared = cpuCr cpu .&. complement (0xF `shiftL` sh)
  in cpu{cpuCr = cleared .|. (f `shiftL` sh)}

-- | Test condition-register bit @bi@ (@bi = 4*bf+bit@).
crBit :: Cpu -> Int -> Bool
crBit cpu bi =
  let bf = bi `div` 4
      bit = bi `mod` 4
      f = (cpuCr cpu `shiftR` (4 * (7 - bf))) .&. 0xF
  in ((f `shiftR` (3 - bit)) .&. 1) == 1

-- | Run from @entry@ with the given register file and stack pointer.
-- @LR@ starts at the sentinel; branching there finishes the run.
runProc :: Prog -> Word64 -> [(Int, Word64)] -> Word64 -> Int
  -> Either String Cpu
runProc prog entry regs sp fuel = runProcF prog entry regs [] sp fuel

-- | Run from @entry@ with general and floating-point register files.
runProcF :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)] -> Word64
  -> Int -> Either String Cpu
runProcF prog entry regs fregs sp fuel =
  runProcFMem prog entry regs fregs [] sp fuel

-- | Run with a preloaded 64-bit little-endian data image (@mem@ maps
-- addresses to doublewords, e.g. TOC slots and their targets).
runProcFMem :: Prog -> Word64 -> [(Int, Word64)] -> [(Int, Word64)]
  -> [(Word64, Word64)] -> Word64 -> Int -> Either String Cpu
runProcFMem prog entry regs fregs mem sp fuel = go cpu0 fuel
  where
    cpu0 = (initCpu{cpuPc = entry})
      { cpuR = Map.fromList ((1, sp) : regs)
      , cpuF = Map.fromList fregs
      , cpuLr = sentinelLr
      , cpuMem = foldl storeWord Map.empty mem
      }
    storeWord :: Mem -> (Word64, Word64) -> Mem
    storeWord m (a, v) = foldl
      (\m' k -> Map.insert (a + k)
        (fromIntegral ((v `shiftR` (8 * fromIntegral k)) .&. 0xFF)) m')
      m
      [0 .. 7]
    go :: Cpu -> Int -> Either String Cpu
    go cpu n
      | n <= 0 = Left "ppc64: fuel exhausted"
      | otherwise = case stepCpu prog cpu of
          Left e -> Left e
          Right (cpu', done) -> if done then Right cpu' else go cpu' (n - 1)

-- | One step. The 'Bool' is 'True' when the run finished.
stepCpu :: Prog -> Cpu -> Either String (Cpu, Bool)
stepCpu prog cpu = do
  let pc = cpuPc cpu
  op <- decodeAt (progCode prog) pc
  cpu' <- execOp op cpu
  if cpuPc cpu' == sentinelLr
    then Right (cpu', True)
    else Right (cpu', False)

-- | Execute one decoded operation; @cpuPc@ is advanced by 4 unless the
-- operation sets it itself.
execOp :: MicroOp -> Cpu -> Either String Cpu
execOp op cpu = case op of
  MAddi t a si ->
    let base = if a == 0 then 0 else readReg cpu a
    in Right (advance (writeReg cpu t (base + fromIntegral si)))
  MAddis t a si ->
    let base = if a == 0 then 0 else readReg cpu a
        u = fromIntegral (si .&. 0xFFFF) :: Word32
        imm = fromIntegral (fromIntegral (u `shiftL` 16) :: Int32) :: Word64
    in Right (advance (writeReg cpu t (base + imm)))
  MOri t s ui ->
    Right (advance (writeReg cpu t (readReg cpu s .|. fromIntegral ui)))
  MOris t s ui ->
    Right (advance (writeReg cpu t
      (readReg cpu s .|. (fromIntegral ui `shiftL` 16))))
  MAdd t a b ->
    Right (advance (writeReg cpu t (readReg cpu a + readReg cpu b)))
  MSubf t a b ->
    Right (advance (writeReg cpu t (readReg cpu b - readReg cpu a)))
  MMulld t a b ->
    let v = fromIntegral (sx64 (readReg cpu a) * sx64 (readReg cpu b)) :: Word64
    in Right (advance (writeReg cpu t v))
  MDivd t a b ->
    let x = sx64 (readReg cpu a)
        y = sx64 (readReg cpu b)
    in if y == 0
      then Left "ppc64: division by zero"
      else if x == minBound && y == -1
        then Right (advance (writeReg cpu t (fromIntegral (minBound :: Int64))))
        else Right (advance (writeReg cpu t (fromIntegral (x `quot` y))))
  MAnd t s b ->
    Right (advance (writeReg cpu t (readReg cpu s .&. readReg cpu b)))
  MOr t s b ->
    Right (advance (writeReg cpu t (readReg cpu s .|. readReg cpu b)))
  MXor t s b ->
    Right (advance (writeReg cpu t (readReg cpu s `xor` readReg cpu b)))
  MSld t s b ->
    let n = fromIntegral ((readReg cpu b) .&. 63) :: Int
    in Right (advance (writeReg cpu t (readReg cpu s `shiftL` n)))
  MSrd t s b ->
    let n = fromIntegral ((readReg cpu b) .&. 63) :: Int
    in Right (advance (writeReg cpu t (readReg cpu s `shiftR` n)))
  MSrad t s b ->
    let n = fromIntegral ((readReg cpu b) .&. 127) :: Int
        x = sx64 (readReg cpu s)
        v = if n >= 64
          then if x < 0 then maxBound else 0
          else fromIntegral (x `shiftR` n) :: Word64
    in Right (advance (writeReg cpu t v))
  MLd t a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (writeReg cpu t (readMem64 cpu ea)))
  MStd s a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (writeMem64 cpu ea (readReg cpu s)))
  MLfd t a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (writeFReg cpu t (readMem64 cpu ea)))
  MStfd s a d ->
    let base = if a == 0 then 0 else readReg cpu a
        ea = base + fromIntegral d
    in Right (advance (writeMem64 cpu ea (readFReg cpu s)))
  MFadd t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (+) cpu))))
  MFsub t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (-) cpu))))
  MFmul t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (*) cpu))))
  MFdiv t a b -> Right (advance (writeFReg cpu t
    (castDoubleToWord64 (fop a b (/) cpu))))
  MFcmpu bf a b -> Right (advance
    (setCrFpu cpu bf (castWord64ToDouble (readFReg cpu a))
      (castWord64ToDouble (readFReg cpu b))))
  MFcfid t b ->
    let v = fromIntegral (sx64 (readFReg cpu b)) :: Double
    in Right (advance (writeFReg cpu t (castDoubleToWord64 v)))
  MFctidz t b -> do
    let d = castWord64ToDouble (readFReg cpu b)
    if isNaN d || isInfinite d
      then Left "ppc64: FCTIDZ of NaN or infinity"
      else Right ()
    -- Below @2^63@ every finite double truncates into @int64@ range;
    -- hardware leaves the out-of-range result undefined, so fail closed.
    if d >= 9223372036854775808.0 || d < -9223372036854775808.0
      then Left "ppc64: FCTIDZ out of int64 range"
      else Right ()
    let v = fromIntegral (truncate d :: Integer) :: Word64
    Right (advance (writeFReg cpu t v))
  MCmpd bf a b -> Right (advance (setCr cpu bf (readReg cpu a) (readReg cpu b)))
  MBc bo bi target ->
    if bo /= 4 && bo /= 12 && bo /= 20
      then Left "ppc64: unsupported BC BO"
      else if bo == 20 || (bo == 12 && crBit cpu bi) || (bo == 4 && not (crBit cpu bi))
        then Right cpu{cpuPc = target}
        else Right (advance cpu)
  MB target link ->
    if link
      then Right cpu{cpuPc = target, cpuLr = cpuPc cpu + 4}
      else Right cpu{cpuPc = target}
  MBlr -> Right cpu{cpuPc = cpuLr cpu}
  MMflr t -> Right (advance (writeReg cpu t (cpuLr cpu)))
  MMtlr s -> Right (advance cpu{cpuLr = readReg cpu s})
  where
    advance :: Cpu -> Cpu
    advance c = c{cpuPc = cpuPc c + 4}
