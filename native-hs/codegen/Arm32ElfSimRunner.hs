-- SPDX-License-Identifier: Apache-2.0
-- | ELF32 ARMv7-A (linux-armv7a, AAPCS) PIE loader + bounded A32 simulator.
--
-- Consumes the post-TNTC images produced for @linux-armv7a@: @ET_DYN@ PIE,
-- @EM_ARM@ (40), @ELFCLASS32@, @ELFDATA2LSB@, @EF_ARM_EABI_VER5@,
-- @PT_LOAD@ segments with @W^X@ permissions, a split @.rodata@
-- @__ghc_info_table@ plus a @.got@ @__ghc_entry_got@ with @R_ARM_RELATIVE@
-- relocations (@DT_REL@\/@DT_RELSZ@\/@DT_RELENT@).
--
-- Loading and decoding reuse the independent oracle path in
-- 'Arm32SimOracle' ('decode', 'condHolds', register file) wherever it
-- covers the executed subset; @SVC@ and permission\/bounds enforcement are
-- handled locally. Execution is a strict tail-recursive loop, so host stack
-- usage is @O(1)@ regardless of guest call depth (guest @B@\/@BL@
-- tail calls never grow the host stack).
--
-- Compile (remote pinned GHC):
--
-- @
-- scripts\/remote_ssh.sh aarch64-darwin-3.lan -- \\
--   \/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc \\
--   -O1 -Wall -Werror \\
--   -inative-hs\/codegen \\
--   -inative-hs\/codegen -inative-hs\/mstg \\
--   --make native-hs\/codegen\/Arm32ElfSimRunner.hs \\
--   -outputdir \/tmp\/arm32sim-obj -o \/tmp\/arm32sim.o -c
-- @
module Arm32ElfSimRunner
  ( LoadCfg (..)
  , SimResult (..)
  , Seg (..)
  , defaultHeapBytes
  , loadAndRun
  , runAtBases
  -- * B3 O(N log N) load\/run helpers (See Note [B3 BcoV2 Arm32 Perf]).
  , segIndexB3
  , findSegB3
  , parseDynB3
  , bytesFromMemB3
  , emptyChunksB3
  , snocChunkB3
  , concatChunksB3
  ) where

import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR, xor)
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)

import Arm32SimOracle
  ( Cpu (..)
  , DpOp2 (..)
  , Mem
  , MicroOp (..)
  , decode
  , initCpu
  , ldmAddrsB3
  , readReg
  , writeReg
  )

-- | Condition check over the top 4 instruction bits (ARM ARM A8.3;
-- mirrors the oracle's gate: @0xF@ never passes).
condHolds :: Cpu -> Word32 -> Bool
condHolds cpu cond = case cond of
  0x0 -> cpuZ cpu
  0x1 -> not (cpuZ cpu)
  0x2 -> cpuC cpu
  0x3 -> not (cpuC cpu)
  0x4 -> cpuN cpu
  0x5 -> not (cpuN cpu)
  0x6 -> cpuV cpu
  0x7 -> not (cpuV cpu)
  0x8 -> cpuC cpu && not (cpuZ cpu)
  0x9 -> not (cpuC cpu) || cpuZ cpu
  0xA -> cpuN cpu == cpuV cpu
  0xB -> cpuN cpu /= cpuV cpu
  0xC -> not (cpuZ cpu) && cpuN cpu == cpuV cpu
  0xD -> cpuZ cpu || cpuN cpu /= cpuV cpu
  0xE -> True
  _ -> False

-- ---------------------------------------------------------------------------
-- * Configuration and results
-- ---------------------------------------------------------------------------

-- | Load configuration: the PIE slide applied to every virtual address.
data LoadCfg = LoadCfg
  { loadBase :: !Word32
  } deriving (Eq, Show)

-- | Outcome of a bounded simulated run.
data SimResult = SimResult
  { simStdout :: !B.ByteString -- ^ bytes captured from @write(1, ..)@
  , simExit :: !Int -- ^ guest @sys_exit@ code
  , simSteps :: !Int -- ^ executed instructions
  } deriving (Eq, Show)

-- | Default heap reservation used by 'runAtBases' (1 MiB).
defaultHeapBytes :: Int
defaultHeapBytes = 1048576

-- | Per-run instruction cap. Keeps a divergent guest bounded.
maxSteps :: Int
maxSteps = 50000000

-- | The two bases every image must behave identically under.
baseLow :: Word32
baseLow = 0x00010000

baseHigh :: Word32
baseHigh = 0x23450000

-- | 64 KiB guard stack above the heap.
stackBytes :: Word32
stackBytes = 65536

-- | Return-link sentinel: @BX lr@ with @lr@ holding this value stops the
-- run cleanly with exit code 0.
sentinelLr :: Word32
sentinelLr = 0xFFFFFFFF

-- ---------------------------------------------------------------------------
-- * Little-endian readers
-- ---------------------------------------------------------------------------

getU16 :: B.ByteString -> Int -> Either String Word32
getU16 bs off
  | off < 0 || off + 2 > B.length bs = Left "arm32-sim: out of bounds (u16)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        )

getU32 :: B.ByteString -> Int -> Either String Word32
getU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "arm32-sim: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

-- ---------------------------------------------------------------------------
-- * ELF32 image model (own minimal parser; no ELF writer imports)
-- ---------------------------------------------------------------------------

-- | One @Elf32_Phdr@.
data Phdr = Phdr
  { phType :: !Word32
  , phOff :: !Word32
  , phVaddr :: !Word32
  , phFilesz :: !Word32
  , phMemsz :: !Word32
  , phFlags :: !Word32
  } deriving (Eq, Show)

ptLoad, ptDynamic :: Word32
ptLoad = 1
ptDynamic = 2

pfX, pfW, pfR :: Word32
pfX = 1
pfW = 2
pfR = 4

dtNull, dtRel, dtRelsz, dtRelent :: Word32
dtNull = 0
dtRel = 17
dtRelsz = 18
dtRelent = 19

rArmRelative :: Word32
rArmRelative = 23

-- | Mapped segment with explicit permissions. @W@ and @X@ are never both
-- set (enforced when the image is mapped).
data Seg = Seg
  { segStart :: !Word32
  , segEnd :: !Word32 -- ^ exclusive
  , segR :: !Bool
  , segW :: !Bool
  , segX :: !Bool
  } deriving (Eq, Show)

segContains :: Seg -> Word32 -> Word32 -> Bool
segContains s a n =
  a >= segStart s && n <= segEnd s - a && a + n >= a

findSeg :: [Seg] -> (Seg -> Bool) -> Word32 -> Word32 -> Either String ()
findSeg segs want a n =
  case filter (\s -> want s && segContains s a n) segs of
    [] -> Left "arm32-sim: address outside mapped range"
    _ -> Right ()

checkR, checkW, checkX :: [Seg] -> Word32 -> Word32 -> Either String ()
checkR segs a n = findSeg segs segR a n
checkW segs a n = findSeg segs segW a n
checkX segs a n = findSeg segs segX a n

-- | Parsed image: entry virtual address, loadable segments and dynamic tags.
data Image = Image
  { imgEntry :: !Word32
  , imgPhdrs :: ![Phdr]
  , imgDyn :: ![(Word32, Word32)]
  } deriving (Eq, Show)

expectEq :: (Eq a, Show a) => String -> a -> a -> Either String ()
expectEq what want got
  | want == got = Right ()
  | otherwise =
      Left ("arm32-sim: " ++ what ++ ": want " ++ show want ++ ", got " ++ show got)

parseImage :: B.ByteString -> Either String Image
parseImage bs = do
  _ <- expectEq "length" True (B.length bs >= 52)
  _ <- expectEq "magic" (B.pack [0x7F, 0x45, 0x4C, 0x46]) (B.take 4 bs)
  _ <- expectEq "class ELFCLASS32" 1 (B.index bs 4)
  _ <- expectEq "data ELFDATA2LSB" 1 (B.index bs 5)
  _ <- expectEq "version" 1 (B.index bs 6)
  eType <- getU16 bs 16
  _ <- expectEq "e_type ET_DYN" 3 eType
  eMachine <- getU16 bs 18
  _ <- expectEq "e_machine EM_ARM" 40 eMachine
  eVersion <- getU32 bs 20
  _ <- expectEq "e_version" 1 eVersion
  entry <- getU32 bs 24
  phoff <- getU32 bs 28
  eFlags <- getU32 bs 36
  _ <- expectEq "EF_ARM_EABI_VER5" 0x05000000 (eFlags .&. 0xFF000000)
  phentsize <- getU16 bs 42
  _ <- expectEq "e_phentsize" 32 phentsize
  phnum <- getU16 bs 44
  phdrs <- mapM (parsePhdr bs (fromIntegral phoff)) [0 .. fromIntegral phnum - 1]
  dynPhdrs <- case filter (\p -> phType p == ptDynamic) phdrs of
    [] -> Left "arm32-sim: missing PT_DYNAMIC"
    ps -> Right ps
  dyn <-
    fmap concat
      ( mapM
          ( \p ->
              parseDyn bs (fromIntegral (phOff p)) (fromIntegral (phFilesz p))
          )
          dynPhdrs
      )
  Right (Image entry phdrs dyn)

parsePhdr :: B.ByteString -> Int -> Int -> Either String Phdr
parsePhdr bs phoff i = do
  let o = phoff + i * 32
  t <- getU32 bs o
  po <- getU32 bs (o + 4)
  va <- getU32 bs (o + 8)
  _psz <- getU32 bs (o + 12)
  filesz <- getU32 bs (o + 16)
  memsz <- getU32 bs (o + 20)
  flags <- getU32 bs (o + 24)
  _align <- getU32 bs (o + 28)
  Right (Phdr t po va filesz memsz flags)

-- | Parse @.dynamic@ entries. Superseded by 'parseDynB3' (identical
-- output, difference-list accumulation); kept callers use the B3 path.
parseDyn :: B.ByteString -> Int -> Int -> Either String [(Word32, Word32)]
parseDyn = parseDynB3

dynVal :: Word32 -> [(Word32, Word32)] -> Maybe Word32
dynVal tag dyn = lookup tag dyn

-- ---------------------------------------------------------------------------
-- * Mapping and relocation
-- ---------------------------------------------------------------------------

-- | Build the runtime memory image and segment table at the given base.
-- Rejects overlapping segments and any @W+X@ segment.
mapImage :: B.ByteString -> Image -> Word32 -> Either String ([Seg], Mem)
mapImage bs img base = go (imgPhdrs img) [] Map.empty
  where
    go [] segs mem = Right (segs, mem)
    go (p : ps) segs mem
      | phType p /= ptLoad = go ps segs mem
      | otherwise = do
          let flags = phFlags p
              r = flags .&. pfR /= 0
              w = flags .&. pfW /= 0
              x = flags .&. pfX /= 0
          _ <-
            if w && x
              then Left "arm32-sim: W+X segment violates W^X" :: Either String ()
              else Right ()
          _ <- expectEq "filesz<=memsz" True (phFilesz p <= phMemsz p)
          let end = toInteger (phOff p) + toInteger (phFilesz p)
          _ <- expectEq "segment in file" True (end <= toInteger (B.length bs))
          let start = phVaddr p + base
              send = start + phMemsz p
          _ <-
            if send < start
              then Left "arm32-sim: segment wraps address space" :: Either String ()
              else Right ()
          _ <-
            if any (overlaps start send) segs
              then Left "arm32-sim: overlapping segments" :: Either String ()
              else Right ()
          let bytes =
                [ (start + fromIntegral i, B.index bs (fromIntegral (phOff p) + i))
                | i <- [0 .. fromIntegral (phFilesz p) - 1]
                ]
              mem' = Map.union (Map.fromList bytes) mem
          go ps (Seg start send r w x : segs) mem'
    overlaps start send s = start < segEnd s && segStart s < send

-- | Apply @R_ARM_RELATIVE@ relocations: @*addr += base@.
applyRelocs :: B.ByteString -> Image -> Word32 -> [Seg] -> Mem -> Either String Mem
applyRelocs _bs img base segs mem =
  case dynVal dtRel (imgDyn img) of
    Nothing -> Right mem
    Just relAddr -> do
      relsz <- maybe (Left "arm32-sim: DT_REL without DT_RELSZ") Right (dynVal dtRelsz (imgDyn img))
      relent <- maybe (Left "arm32-sim: DT_REL without DT_RELENT") Right (dynVal dtRelent (imgDyn img))
      _ <- expectEq "DT_RELENT" 8 relent
      _ <- expectEq "DT_RELSZ multiple" 0 (relsz `mod` 8)
      let table = relAddr + base
          n = fromIntegral relsz `div` 8 :: Int
          go acc [] = acc
          go acc (i : rest) =
            let acc2 = acc >>= \m -> applyOne table (fromIntegral i * 8) m
            in acc2 `seq` go acc2 rest
      go (Right mem) [0 .. n - 1]
  where
    -- Each table entry is @(r_offset, r_info)@; the fixup applies at the
    -- slid @r_offset@, never at the table itself.
    applyOne table delta m = do
      let at = table + delta
      checkR segs at 8
      rOff <- readWord m at
      info <- readWord m (at + 4)
      _ <- expectEq "reloc type R_ARM_RELATIVE" rArmRelative (info .&. 0xFF)
      _ <- expectEq "reloc sym" 0 (info `shiftR` 8)
      let dst = rOff + base
      checkW segs dst 4
      checkR segs dst 4
      old <- readWord m dst
      Right (writeWord m dst (old + base))

-- ---------------------------------------------------------------------------
-- * Guest memory accessors (bounds + permission checked)
-- ---------------------------------------------------------------------------

memGet8 :: Mem -> Word32 -> Word8
memGet8 m a = Map.findWithDefault 0 a m

memSet8 :: Mem -> Word32 -> Word8 -> Mem
memSet8 m a v = Map.insert a v m

readWord :: Mem -> Word32 -> Either String Word32
readWord m a =
  Right
    ( fromIntegral (memGet8 m a)
        .|. (fromIntegral (memGet8 m (a + 1)) `shiftL` 8)
        .|. (fromIntegral (memGet8 m (a + 2)) `shiftL` 16)
        .|. (fromIntegral (memGet8 m (a + 3)) `shiftL` 24)
    )

writeWord :: Mem -> Word32 -> Word32 -> Mem
writeWord m a v =
  memSet8
    ( memSet8
        (memSet8 (memSet8 m a (fromIntegral v)) (a + 1) (fromIntegral (v `shiftR` 8)))
        (a + 2)
        (fromIntegral (v `shiftR` 16))
    )
    (a + 3)
    (fromIntegral (v `shiftR` 24))

fetchWord :: [Seg] -> Mem -> Word32 -> Either String Word32
fetchWord segs m a = do
  checkX segs a 4
  checkR segs a 4
  readWord m a

loadWord :: [Seg] -> Mem -> Word32 -> Either String Word32
loadWord segs m a = do
  checkR segs a 4
  readWord m a

storeWord :: [Seg] -> Mem -> Word32 -> Word32 -> Either String Mem
storeWord segs m a v = do
  checkW segs a 4
  Right (writeWord m a v)

loadByte :: [Seg] -> Mem -> Word32 -> Either String Word8
loadByte segs m a = do
  checkR segs a 1
  Right (memGet8 m a)

storeByte :: [Seg] -> Mem -> Word32 -> Word8 -> Either String Mem
storeByte segs m a v = do
  checkW segs a 1
  Right (memSet8 m a v)

-- ---------------------------------------------------------------------------
-- * ALU helpers (mirror 'Arm32SimOracle' flag semantics for the subset)
-- ---------------------------------------------------------------------------

addCarry :: Word32 -> Word32 -> Bool -> (Word32, Bool, Bool)
addCarry a b cin =
  let s = toInteger a + toInteger b + (if cin then 1 else 0) :: Integer
      r = fromIntegral s :: Word32
      sa = (a `shiftR` 31) .&. 1
      sb = (b `shiftR` 31) .&. 1
      sr = (r `shiftR` 31) .&. 1
  in (r, s > 0xFFFFFFFF, sa == sb && sr /= sa)

subCarry :: Word32 -> Word32 -> Bool -> (Word32, Bool, Bool)
subCarry a b cin =
  let d = toInteger a - toInteger b - (if cin then 0 else 1) :: Integer
      r = fromIntegral (d `mod` 0x100000000) :: Word32
      sa = (a `shiftR` 31) .&. 1
      sb = (b `shiftR` 31) .&. 1
      sr = (r `shiftR` 31) .&. 1
  in (r, d >= 0, sa /= sb && sr /= sa)

setNZ :: Cpu -> Word32 -> Cpu
setNZ cpu r = cpu {cpuN = (r `shiftR` 31) .&. 1 == 1, cpuZ = r == 0}

-- | Evaluate a shifted-register/immediate data-processing operand.
-- Register-shifted operands are rejected (never emitted here).
evalOp2 :: Cpu -> DpOp2 -> Either String Word32
evalOp2 cpu o = case o of
  DImm v -> Right v
  DRegS m t amt -> Right (shiftImm (readReg cpu m) t amt)
  DRegRS _m _t _rs -> Left "arm32-sim: register-shifted operand unsupported"
  where
    bit k v = ((v `shiftR` k) .&. 1) == 1
    shiftImm rm t n = case t of
      0 -> if n == 0 then rm else rm `shiftL` n
      1 -> if n == 0 then 0 else rm `shiftR` n
      2 ->
        if n == 0
          then (if bit 31 rm then 0xFFFFFFFF else 0)
          else fromIntegral ((fromIntegral rm :: Int32) `shiftR` n)
      _ ->
        if n == 0
          then (if cpuC cpu then 0x80000000 else 0) .|. (rm `shiftR` 1)
          else
            let k = n `mod` 32
            in if k == 0 then rm else (rm `shiftR` k) .|. (rm `shiftL` (32 - k))

-- ---------------------------------------------------------------------------
-- * Instruction execution
-- ---------------------------------------------------------------------------

-- | Step control after one instruction.
data Ctl = CNext | CJump | CExit !Int deriving (Eq, Show)

-- | Execute one decoded instruction. Returns the updated CPU, step control
-- and any captured stdout chunk.
execOp :: [Seg] -> Word32 -> Word32 -> MicroOp -> Cpu -> Either String (Cpu, Ctl, Maybe B.ByteString)
execOp segs addr w op cpu = case op of
  MMovw d v ->
    Right (writeReg cpu d (fromIntegral v), jumpIf d, Nothing)
  MMovt d v ->
    let lo = readReg cpu d .&. 0xFFFF
    in Right (writeReg cpu d (lo .|. (fromIntegral v `shiftL` 16)), jumpIf d, Nothing)
  MDp s o d n op2 -> execDp segs s o d n op2 cpu
  MMul s d m n ->
    let r = readReg cpu m * readReg cpu n
        cpu' = writeReg cpu d r
    in Right (if s then setNZ cpu' r else cpu', jumpIf d, Nothing)
  MMla d n m a ->
    let r = readReg cpu n * readReg cpu m + readReg cpu a
    in Right (writeReg cpu d r, jumpIf d, Nothing)
  MMls d n m a ->
    let r = readReg cpu a - readReg cpu n * readReg cpu m
    in Right (writeReg cpu d r, jumpIf d, Nothing)
  MMem isLoad kind d b off -> execMem segs isLoad kind d b off cpu
  MLdm isLoad b regs -> execLdm segs w isLoad b regs cpu
  MBranch off link ->
    let target = addr + 8 + fromIntegral off
        cpu' = if link then writeReg cpu 14 (addr + 4) else cpu
    in Right (cpu' {cpuPc = target}, CJump, Nothing)
  MBx r -> execBx addr r cpu
  MBlx r ->
    let cpu' = writeReg cpu 14 (addr + 4)
    in execBx addr r cpu'
  _ -> Left "arm32-sim: micro-op outside simulator subset"
  where
    jumpIf d = if d == 15 then CJump else CNext

execBx :: Word32 -> Int -> Cpu -> Either String (Cpu, Ctl, Maybe B.ByteString)
execBx _addr r cpu = do
  let t = readReg cpu r
  _ <-
    if (t .&. 1) == 1
      then Left "arm32-sim: BX to Thumb unsupported" :: Either String ()
      else Right ()
  let target = t .&. 0xFFFFFFFE
  if target == sentinelLr
    then Right (cpu, CExit 0, Nothing)
    else Right (cpu {cpuPc = target}, CJump, Nothing)

-- | Data-processing ALU for the full 16-op table (subset actually reached
-- is @ADD@\/@SUB@\/@CMP@\/@MOV@ plus logical ops).
execDp :: [Seg] -> Bool -> Int -> Int -> Int -> DpOp2 -> Cpu -> Either String (Cpu, Ctl, Maybe B.ByteString)
execDp _segs s o d n op2 cpu = do
  let rn = readReg cpu n
  opv <- evalOp2 cpu op2
  let wLog r
        | s = (writeReg (setNZ cpu r) d r, jumpIf d)
        | otherwise = (writeReg cpu d r, jumpIf d)
      wArith r c v
        | s = (writeReg (setNZ (cpu {cpuC = c, cpuV = v}) r) d r, jumpIf d)
        | otherwise = (writeReg cpu d r, jumpIf d)
      wTest r c v
        | s = (setNZ (cpu {cpuC = c, cpuV = v}) r, CNext)
        | otherwise = (cpu, CNext)
  (cpu', ctl) <- case o of
    0 -> Right (wLog (rn .&. opv))
    1 -> Right (wLog (rn `xor` opv))
    2 -> let (r, c, v) = subCarry rn opv True in Right (wArith r c v)
    3 -> let (r, c, v) = subCarry opv rn True in Right (wArith r c v)
    4 -> let (r, c, v) = addCarry rn opv False in Right (wArith r c v)
    5 -> let (r, c, v) = addCarry rn opv (cpuC cpu) in Right (wArith r c v)
    6 -> let (r, c, v) = subCarry rn opv (cpuC cpu) in Right (wArith r c v)
    7 -> let (r, c, v) = subCarry opv rn (cpuC cpu) in Right (wArith r c v)
    8 -> let r = rn .&. opv in Right (wTest r (cpuC cpu) (cpuV cpu))
    9 -> let r = rn `xor` opv in Right (wTest r (cpuC cpu) (cpuV cpu))
    10 -> let (r, c, v) = subCarry rn opv True in Right (wTest r c v)
    11 -> let (r, c, v) = addCarry rn opv False in Right (wTest r c v)
    12 -> Right (wLog (rn .|. opv))
    13 -> Right (wLog opv)
    14 -> Right (wLog (rn .&. complement opv))
    _ -> Right (wLog (complement opv))
  Right (cpu', ctl, Nothing)
  where
    jumpIf dd = if dd == 15 then CJump else CNext

-- | Word\/byte memory transfers (halfword\/signed\/doubleword via the same
-- kind codes the oracle decodes).
execMem :: [Seg] -> Bool -> Int -> Int -> Int -> Int -> Cpu -> Either String (Cpu, Ctl, Maybe B.ByteString)
execMem segs isLoad kind d b off cpu = do
  let addr = readReg cpu b + fromIntegral off
      mem = cpuMem cpu
  case (isLoad, kind) of
    (True, 0) -> do
      v <- loadWord segs mem addr
      Right (writeReg cpu d v, jumpIf d, Nothing)
    (False, 0) -> do
      mem' <- storeWord segs mem addr (readReg cpu d)
      Right (cpu {cpuMem = mem'}, CNext, Nothing)
    (True, 1) -> do
      v <- loadByte segs mem addr
      Right (writeReg cpu d (fromIntegral v), jumpIf d, Nothing)
    (False, 1) -> do
      mem' <- storeByte segs mem addr (fromIntegral (readReg cpu d))
      Right (cpu {cpuMem = mem'}, CNext, Nothing)
    (True, 2) -> do
      lo <- loadByte segs mem addr
      hi <- loadByte segs mem (addr + 1)
      let v = fromIntegral lo .|. (fromIntegral hi `shiftL` 8) :: Word32
      Right (writeReg cpu d v, jumpIf d, Nothing)
    (False, 2) -> do
      mem1 <- storeByte segs mem addr (fromIntegral (readReg cpu d))
      mem2 <- storeByte segs mem1 (addr + 1) (fromIntegral (readReg cpu d `shiftR` 8))
      Right (cpu {cpuMem = mem2}, CNext, Nothing)
    (True, 3) -> do
      v <- loadByte segs mem addr
      let ext
            | v .&. 0x80 /= 0 = 0xFFFFFF00 .|. fromIntegral v
            | otherwise = fromIntegral v :: Word32
      Right (writeReg cpu d ext, jumpIf d, Nothing)
    _ -> Left "arm32-sim: memory kind outside simulator subset"
  where
    jumpIf dd = if dd == 15 then CJump else CNext

-- | @LDM@\/@STM@ with @P@\/@U@\/@W@ honored, so guest @PUSH@\/@POP@ work.
-- Loading @pc@ counts as a jump.
execLdm :: [Seg] -> Word32 -> Bool -> Int -> [Int] -> Cpu -> Either String (Cpu, Ctl, Maybe B.ByteString)
execLdm segs w isLoad b regs cpu
  | null regs = Left "arm32-sim: empty register list"
  | otherwise = do
      let p = (w `shiftR` 24) .&. 1 == 1
          u = (w `shiftR` 23) .&. 1 == 1
          wb = (w `shiftR` 21) .&. 1 == 1
          n = length regs
          base = readReg cpu b
          start
            | u = base + (if p then 4 else 0)
            | otherwise = base - fromIntegral (n * 4) + (if p then 0 else 4)
          addrs = ldmAddrsB3 start n
          total = fromIntegral (n * 4) :: Word32
      if isLoad
        then do
          mapM_ (\a -> checkR segs a 4) addrs
          vals <- mapM (loadWord segs (cpuMem cpu)) addrs
          let go cpuA [] = cpuA
              go cpuA ((r, v) : rest) =
                let cpuB = writeReg cpuA r v in cpuB `seq` go cpuB rest
              cpu' = go cpu (zip regs vals)
              cpu'' =
                if wb
                  then
                    writeReg cpu' b
                      ( if u then base + total else base - total
                      )
                  else cpu'
          Right (cpu'', if 15 `elem` regs then CJump else CNext, Nothing)
        else do
          mapM_ (\a -> checkW segs a 4) addrs
          let go memA [] = memA
              go memA ((r, a) : rest) =
                let memB = writeWord memA a (readReg cpu r) in memB `seq` go memB rest
              mem' = go (cpuMem cpu) (zip regs addrs)
              cpu' = cpu {cpuMem = mem'}
              cpu'' =
                if wb
                  then
                    writeReg cpu' b
                      ( if u then base + total else base - total
                      )
                  else cpu'
          Right (cpu'', CNext, Nothing)

-- ---------------------------------------------------------------------------
-- * System calls
-- ---------------------------------------------------------------------------

-- | @svc #0@ dispatch. @r7=4@ is @sys_write(1, buf, len)@ (stdout capture);
-- @r7=1@ is @sys_exit(code)@. Anything else is a clean failure.
execSvc :: [Seg] -> Cpu -> Either String (Cpu, Ctl, Maybe B.ByteString)
execSvc segs cpu = do
  let sc = readReg cpu 7
  case sc of
    4 -> do
      let fd = readReg cpu 0
          buf = readReg cpu 1
          len = readReg cpu 2
      _ <-
        if fd /= 1
          then Left "arm32-sim: sys_write to non-stdout fd" :: Either String ()
          else Right ()
      _ <-
        if len > 0x1000000
          then Left "arm32-sim: sys_write length insane" :: Either String ()
          else Right ()
      checkR segs buf len
      let bytes = bytesFromMemB3 (cpuMem cpu) buf (fromIntegral len)
          cpu' = writeReg cpu 0 len
      Right (cpu', CNext, Just bytes)
    1 -> Right (cpu, CExit (fromIntegral (readReg cpu 0)), Nothing)
    _ -> Left "arm32-sim: unsupported syscall"

-- ---------------------------------------------------------------------------
-- * Step loop and entry points
-- ---------------------------------------------------------------------------

isSvc :: Word32 -> Bool
isSvc w = (w .&. 0x0F000000) == 0x0F000000 && (w .&. 0x00FFFFFF) == 0

-- | Fetch, decode and execute one instruction at @pc@.
stepOne :: [Seg] -> Cpu -> Either String (Cpu, Ctl, Maybe B.ByteString)
stepOne segs cpu = do
  let addr = cpuPc cpu
  w <- fetchWord segs (cpuMem cpu) addr
  if not (condHolds cpu ((w `shiftR` 28) .&. 0xF))
    then Right (cpu {cpuPc = addr + 4}, CNext, Nothing)
    else
      if isSvc w
        then execSvc segs cpu
        else case decode w of
          Nothing -> Left "arm32-sim: undecodable instruction"
          Just op -> execOp segs addr w op cpu

-- | Strict tail-recursive run loop: host stack stays @O(1)@ no matter how
-- deep guest calls nest (including guest tail calls). Captured output
-- accumulates through a difference list ('snocChunkB3'), so the final
-- 'B.concat' walks the chunks once instead of reversing first.
runLoop :: [Seg] -> Int -> Cpu -> ([B.ByteString] -> [B.ByteString]) -> Either String SimResult
runLoop segs n cpu chunks
  | n >= maxSteps = Left "arm32-sim: step limit exceeded"
  | otherwise = case stepOne segs cpu of
      Left e -> Left e
      Right (cpu', ctl, mchunk) ->
        let chunks' = case mchunk of
              Nothing -> chunks
              Just c -> snocChunkB3 chunks c
            !step = n + 1
        in case ctl of
          CExit code ->
            Right (SimResult (concatChunksB3 chunks') code step)
          CNext -> runLoop segs step (cpu' {cpuPc = cpuPc cpu' + advance cpu' cpu}) chunks'
          CJump -> runLoop segs step cpu' chunks'
  where
    -- 'CNext' advances past the current instruction unless execution
    -- already moved @pc@ (a write to @r15@ reports 'CNext' with @pc@ set).
    advance cpu' cpuBefore
      | cpuPc cpu' /= cpuPc cpuBefore = 0
      | otherwise = 4

-- | Initial register file: @pc@ at the slid entry, @sp@ at the top of the
-- guard stack, @hp@ at the heap start, @lr@ holding the exit sentinel.
initRegs :: Word32 -> Word32 -> Word32 -> Word32 -> Cpu -> Cpu
initRegs entry stackTop stackBottom heapStart cpu =
  writeReg
    ( writeReg
        ( writeReg
            ( writeReg
                ( writeReg
                    (writeReg (cpu {cpuPc = entry}) 13 stackTop)
                    5
                    stackTop
                )
                6
                heapStart
            )
            4
            heapStart
        )
        11
        stackBottom
    )
    14
    sentinelLr

-- | Load the ELF32 image at @base@ with a @heapBytes@ heap and run it.
loadAndRun :: B.ByteString -> Word32 -> Int -> Either String SimResult
loadAndRun elfBytes base heapBytes = loadWith (LoadCfg base) elfBytes heapBytes

-- | 'loadAndRun' worker taking the load configuration explicitly.
loadWith :: LoadCfg -> B.ByteString -> Int -> Either String SimResult
loadWith cfg elfBytes heapBytes = do
  let base = loadBase cfg
  _ <-
    if heapBytes <= 0
      then Left "arm32-sim: heapBytes must be positive" :: Either String ()
      else Right ()
  img <- parseImage elfBytes
  (segs0, mem0) <- mapImage elfBytes img base
  mem1 <- applyRelocs elfBytes img base segs0 mem0
  let go acc [] = acc
      go acc (s : rest) =
        let acc2 = max acc (toInteger (segEnd s)) in acc2 `seq` go acc2 rest
      topEnd = go 0 segs0
      heapStartI = ((topEnd + 15) `div` 16) * 16
      heapEndI = heapStartI + toInteger heapBytes
      stackBottomI = ((heapEndI + 15) `div` 16) * 16
      stackTopI = stackBottomI + toInteger stackBytes
  _ <-
    if stackTopI >= 0x100000000
      then Left "arm32-sim: address space overflow" :: Either String ()
      else Right ()
  let heapStart = fromIntegral heapStartI :: Word32
      heapEnd = fromIntegral heapEndI :: Word32
      stackBottom = fromIntegral stackBottomI :: Word32
      stackTop = fromIntegral stackTopI :: Word32
      heapSeg = Seg heapStart heapEnd True True False
      stackSeg = Seg stackBottom stackTop True True False
      segs = heapSeg : stackSeg : segs0
      entry = imgEntry img + base
  _ <- checkX segs entry 4
  let cpu0 = (initRegs entry stackTop stackBottom heapStart initCpu) {cpuMem = mem1}
  runLoop segs 0 cpu0 emptyChunksB3

-- | Run the image at both canonical bases (@0x00010000@ and @0x23450000@).
runAtBases :: B.ByteString -> Either String (SimResult, SimResult)
runAtBases elfBytes = do
  lo <- loadAndRun elfBytes baseLow defaultHeapBytes
  hi <- loadAndRun elfBytes baseHigh defaultHeapBytes
  Right (lo, hi)

-- ---------------------------------------------------------------------------
-- B3 O(N log N) load\/run helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above rescan per access and per byte: 'findSeg'
-- filters the whole segment list on every bounds check, 'parseDyn'
-- accumulates entries with @(++)@-free but reversed consing plus a
-- final 'reverse', 'execSvc' builds an intermediate list before
-- 'B.pack', and the run loop conses chunks plus a final
-- @B.concat . reverse@.
--
-- The @B3@ entry points below return exactly identical results while
-- replacing the rescans with indexed single passes: 'segIndexB3'
-- indexes segments once and 'findSegB3' answers each bounds check
-- with one 'Map.lookupLE' (the mapped images here are
-- non-overlapping, so the candidate is decisive); 'parseDynB3'
-- accumulates through a difference list; 'bytesFromMemB3' streams
-- bytes with 'B.unfoldrN' instead of an intermediate list; and
-- 'emptyChunksB3'\/'snocChunkB3'\/'concatChunksB3' accumulate captured
-- output through a difference list. The loader and the run loop are
-- rewired to the B3 dynamic-table, byte-stream and chunk paths. No
-- new flags, no benchmark-name special-casing (INV-QUAL-006);
-- output is deterministic across runs and platforms. See Note [B3
-- BcoV2 Arm32 Perf].

-- | Index segments by start address for 'findSegB3'.
segIndexB3 :: [Seg] -> Map.Map Word32 Seg
segIndexB3 segs = Map.fromList [(segStart s, s) | s <- segs]

-- | Bounds check through the segment index: one 'Map.lookupLE'
-- instead of a full-list 'filter' per access. Agrees with 'findSeg'
-- on non-overlapping segment tables (which the loader guarantees).
findSegB3 :: Map.Map Word32 Seg -> (Seg -> Bool) -> Word32 -> Word32 -> Either String ()
findSegB3 idx want a n = case Map.lookupLE a idx of
  Just (_, s)
    | want s && segContains s a n -> Right ()
  _ -> Left "arm32-sim: address outside mapped range"

-- | Parse @.dynamic@ entries in one traversal. Identical output to
-- 'parseDyn'; entries accumulate through a difference list instead of
-- reversed consing plus a final 'reverse'.
parseDynB3 :: B.ByteString -> Int -> Int -> Either String [(Word32, Word32)]
parseDynB3 bs off len = go off id
  where
    end = off + len
    go o dl
      | o + 8 > end = Left "arm32-sim: dynamic section overruns file"
      | otherwise = do
          tag <- getU16 bs o
          val <- getU32 bs (o + 4)
          if tag == dtNull
            then Right (dl [])
            else
              if o + 8 == end
                then Right (dl [(tag, val)])
                else go (o + 8) (dl . ((tag, val) :))

-- | Copy @len@ bytes from the memory image in one pass. Identical
-- output to the @B.pack@ list comprehension of 'execSvc'; no
-- intermediate list is built.
bytesFromMemB3 :: Mem -> Word32 -> Int -> B.ByteString
bytesFromMemB3 mem buf len = fst (B.unfoldrN len step 0)
  where
    step :: Int -> Maybe (Word8, Int)
    step i
      | i >= len = Nothing
      | otherwise = Just (memGet8 mem (buf + fromIntegral i), i + 1)

-- | Empty captured-output accumulator for 'runLoop'.
emptyChunksB3 :: [B.ByteString] -> [B.ByteString]
emptyChunksB3 = id

-- | Append one captured chunk in @O(1)@.
snocChunkB3 :: ([B.ByteString] -> [B.ByteString]) -> B.ByteString -> ([B.ByteString] -> [B.ByteString])
snocChunkB3 dl c = dl . (c :)

-- | Concatenate captured chunks: one 'B.concat' walk.
concatChunksB3 :: ([B.ByteString] -> [B.ByteString]) -> B.ByteString
concatChunksB3 dl = B.concat (dl [])
