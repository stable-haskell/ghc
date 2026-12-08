-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic RV64IM user-mode ELF64 loader + CPU/syscall simulator.
--
-- Loads images produced by the RV64 backend (@ET_DYN@, @EM_RISCV@) at an
-- arbitrary slide, applies @R_RISCV_RELATIVE@ relocations, and executes
-- from the entry point with a bounded instruction fuel budget over a
-- three-region guest memory model (image span, stack, mmap pool). Only the
-- instruction forms emitted by the code generator are supported, plus the
-- @mmap@/@write@/@exit@ syscalls the runtime needs. Anything else fails
-- closed with @Left@. Same bytes + slide + fuel always give the same result.
--
-- Integer divide/remainder follow RISC-V semantics (no traps): division by
-- zero yields all-ones for @DIV@/@DIVU@ and the dividend for @REM@/@REMU@;
-- signed overflow (@minBound@ divided by @-1@) yields @minBound@ for @DIV@
-- and @0@ for @REM@. Register @x0@ is hardwired to zero: reads always
-- return @0@ and writes are discarded.
module Rv64SimOracle
  ( SimResult (..)
  , runRv64ImageIO
  , simSlideUnslid
  , simSlideAslr
  , sectIndex
  , rv64SpanBoundsB3
  ) where

import qualified Data.ByteString as B
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR, testBit, xor)
import Data.Int (Int64)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word64)

-- ------------------------------------------------------------ result types

-- | Outcome of a simulated run: low 8 bits of the @exit@ code, bytes
-- written to fd 1, and the number of executed instructions.
data SimResult = SimResult
  { srExitCode :: Word64
  , srStdout :: B.ByteString
  , srStepsUsed :: Int
  } deriving (Eq, Show)

-- | Unslid load: guest VMAs are used as emitted.
simSlideUnslid :: Word64
simSlideUnslid = 0

-- | ASLR slide moving the link base 0x400000 to 0x7F0012340000.
simSlideAslr :: Word64
simSlideAslr = 0x7F0012340000 - 0x400000

-- ------------------------------------------------------------ guest layout

-- | Guest top of stack. Initial SP (x2) is @stackTopC - 8@.
stackTopC :: Word64
stackTopC = 0x7ffffffff000

-- | 8 MiB stack.
stackSizeC :: Word64
stackSizeC = 8 * 1024 * 1024

-- | Harness-chosen anonymous mapping base. NOT slid: like a kernel picking
-- an address, the guest image slide does not move this pool.
mmapBaseC :: Word64
mmapBaseC = 0x30000000

-- | 64 MiB usable mmap pool plus 1 MiB slack for 4K alignment.
mmapPoolC :: Word64
mmapPoolC = 65 * 1024 * 1024

-- | Largest single mmap length accepted.
mmapUsableC :: Word64
mmapUsableC = 64 * 1024 * 1024

-- | Cap on the image span so a corrupt @p_memsz@ cannot blow up allocation.
imageSpanCapI :: Integer
imageSpanCapI = 1073741824

-- ------------------------------------------------------------ hex rendering

hexDig :: Word8 -> Char
hexDig n
  | v < 10 = toEnum (fromEnum '0' + v)
  | otherwise = toEnum (fromEnum 'a' + v - 10)
  where
    v = fromIntegral (n .&. 0xF) :: Int

hex8 :: Word8 -> String
hex8 w = [hexDig (w `shiftR` 4), hexDig (w .&. 0xF)]

hex64 :: Word64 -> String
hex64 w = concatMap (\i -> hex8 (fromIntegral ((w `shiftR` (8 * i)) .&. 0xFF))) [7, 6, 5, 4, 3, 2, 1, 0 :: Int]

-- ------------------------------------------------------------ sim carrier

-- | Simulation action: @IO@ for the mutable guest memory/CPU plus
-- fail-closed @String@ errors.
newtype SimIO a = SimIO { runSimIO :: IO (Either String a) }

instance Functor SimIO where
  fmap f (SimIO m) = SimIO (fmap (fmap f) m)

instance Applicative SimIO where
  pure x = SimIO (return (Right x))
  SimIO mf <*> SimIO mx = SimIO $ do
    ef <- mf
    case ef of
      Left e -> return (Left e)
      Right f -> do
        ex <- mx
        case ex of
          Left e -> return (Left e)
          Right x -> return (Right (f x))

instance Monad SimIO where
  (>>=) (SimIO m) f = SimIO $ do
    e <- m
    case e of
      Left s -> return (Left s)
      Right x -> runSimIO (f x)

simFail :: String -> SimIO a
simFail s = SimIO (return (Left s))

simLift :: IO a -> SimIO a
simLift m = SimIO (fmap Right m)

hoistE :: Either String a -> SimIO a
hoistE (Left s) = simFail s
hoistE (Right x) = return x

-- ------------------------------------------------------------ ELF readers

eLen :: B.ByteString -> Int
eLen = B.length

g16 :: B.ByteString -> Int -> Either String Word64
g16 bs off
  | off < 0 || off + 2 > eLen bs = Left "sim: ELF truncated (u16)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8))

g32 :: B.ByteString -> Int -> Either String Word64
g32 bs off
  | off < 0 || off + 4 > eLen bs = Left "sim: ELF truncated (u32)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
        .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24))

g64 :: B.ByteString -> Int -> Either String Word64
g64 bs off
  | off < 0 || off + 8 > eLen bs = Left "sim: ELF truncated (u64)"
  | otherwise =
      Right (fromIntegral (B.index bs off)
        .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
        .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
        .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        .|. (fromIntegral (B.index bs (off + 4)) `shiftL` 32)
        .|. (fromIntegral (B.index bs (off + 5)) `shiftL` 40)
        .|. (fromIntegral (B.index bs (off + 6)) `shiftL` 48)
        .|. (fromIntegral (B.index bs (off + 7)) `shiftL` 56))

getCStr :: B.ByteString -> Int -> Either String String
getCStr bs off = go off 0
  where
    go :: Int -> Int -> Either String String
    go i n
      | n > 512 = Left "sim: section name too long"
      | i < 0 || i >= eLen bs = Left "sim: unterminated section name"
      | B.index bs i == 0 = Right ""
      | otherwise = fmap ((toEnum (fromIntegral (B.index bs i)) :: Char) :) (go (i + 1) (n + 1))

-- | Overflow-safe file-range check with exact integer arithmetic.
checkRange :: Int -> Integer -> Integer -> String -> Either String ()
checkRange fileLen off len what =
  if off < 0 || len < 0 || off + len > toInteger fileLen
    then Left ("sim: " ++ what ++ " out of bounds")
    else Right ()

data ElfHead = ElfHead
  { ehEntry :: Word64
  , ehPhoff :: Word64
  , ehPhnum :: Word64
  , ehShoff :: Word64
  , ehShnum :: Word64
  , ehShstrndx :: Word64
  } deriving (Eq, Show)

parseHeader :: B.ByteString -> Either String ElfHead
parseHeader bs = do
  if eLen bs < 64 then Left "sim: ELF too small" else Right ()
  if B.take 4 bs /= B.pack [0x7F, 0x45, 0x4C, 0x46] then Left "sim: bad ELF magic" else Right ()
  if B.index bs 4 /= 2 then Left "sim: bad ELF class (want ELF64)" else Right ()
  if B.index bs 5 /= 1 then Left "sim: bad ELF data (want LSB)" else Right ()
  if B.index bs 6 /= 1 then Left "sim: bad ELF version" else Right ()
  et <- g16 bs 16
  if et /= 3 then Left "sim: bad e_type (want ET_DYN)" else Right ()
  em <- g16 bs 18
  if em /= 243 then Left "sim: bad e_machine (want EM_RISCV)" else Right ()
  entry <- g64 bs 24
  phoff <- g64 bs 32
  shoff <- g64 bs 40
  phentsize <- g16 bs 54
  phnum <- g16 bs 56
  shentsize <- g16 bs 58
  shnum <- g16 bs 60
  shstrndx <- g16 bs 62
  if phentsize /= 56 then Left "sim: bad e_phentsize (want 56)" else Right ()
  if shentsize /= 64 then Left "sim: bad e_shentsize (want 64)" else Right ()
  return (ElfHead entry phoff phnum shoff shnum shstrndx)

data ProgHead = ProgHead
  { phType :: Word64
  , phOff :: Word64
  , phVaddr :: Word64
  , phFilesz :: Word64
  , phMemsz :: Word64
  } deriving (Eq, Show)

parseProg :: B.ByteString -> Int -> Either String ProgHead
parseProg bs off = do
  ty <- g32 bs off
  po <- g64 bs (off + 8)
  va <- g64 bs (off + 16)
  fs <- g64 bs (off + 32)
  ms <- g64 bs (off + 40)
  return (ProgHead ty po va fs ms)

parseProgAt :: B.ByteString -> Word64 -> Word64 -> Either String ProgHead
parseProgAt bs phoff i = parseProg bs (fromIntegral phoff + fromIntegral i * 56)

data SectHead = SectHead
  { shNameI :: Word64
  , shAddrI :: Word64
  , shOffI :: Word64
  , shSizeI :: Word64
  } deriving (Eq, Show)

parseSect :: B.ByteString -> Int -> Either String SectHead
parseSect bs off = do
  nm <- g32 bs off
  ad <- g64 bs (off + 16)
  so <- g64 bs (off + 24)
  ss <- g64 bs (off + 32)
  return (SectHead nm ad so ss)

parseSectAt :: B.ByteString -> Word64 -> Word64 -> Either String SectHead
parseSectAt bs shoff i = parseSect bs (fromIntegral shoff + fromIntegral i * 64)

-- | Word64 index list without underflow on zero.
idxs :: Word64 -> [Word64]
idxs n = if n == 0 then [] else [0 .. n - 1]

-- ------------------------------------------------------------ guest memory

-- | One host byte array covering three guest regions:
-- @(guestBase, hostBase, length)@ triples for the image span, the stack,
-- and the mmap pool. Translation fails closed on out-of-range access.
data SimMem = SimMem
  { smArr :: IOUArray Int Word8
  , smRegions :: [(Word64, Word64, Word64)]
  }

findRegion :: [(Word64, Word64, Word64)] -> Word64 -> Word64 -> Maybe Int
findRegion regs addr n = go regs
  where
    go :: [(Word64, Word64, Word64)] -> Maybe Int
    go [] = Nothing
    go ((gb, hb, ln) : rest)
      | addr >= gb && n <= ln && (addr - gb) <= ln - n =
          Just (fromIntegral (hb + (addr - gb)))
      | otherwise = go rest

memOffset :: SimMem -> Word64 -> Word64 -> SimIO Int
memOffset mem addr n =
  case findRegion (smRegions mem) addr n of
    Nothing -> simFail ("sim: guest address out of range 0x" ++ hex64 addr ++ " size " ++ show n)
    Just ho -> return ho

readU8m :: SimMem -> Word64 -> SimIO Word8
readU8m mem a = do
  ho <- memOffset mem a 1
  simLift (readArray (smArr mem) ho)

writeU8m :: SimMem -> Word64 -> Word8 -> SimIO ()
writeU8m mem a v = do
  ho <- memOffset mem a 1
  simLift (writeArray (smArr mem) ho v)

readU32m :: SimMem -> Word64 -> SimIO Word64
readU32m mem a = do
  ho <- memOffset mem a 4
  simLift (go ho 0 0)
  where
    go :: Int -> Int -> Word64 -> IO Word64
    go base i acc
      | i >= 4 = return acc
      | otherwise = do
          b <- readArray (smArr mem) (base + i)
          go base (i + 1) (acc .|. (fromIntegral b `shiftL` (8 * i)))

readU64m :: SimMem -> Word64 -> SimIO Word64
readU64m mem a = do
  ho <- memOffset mem a 8
  simLift (go ho 0 0)
  where
    go :: Int -> Int -> Word64 -> IO Word64
    go base i acc
      | i >= 8 = return acc
      | otherwise = do
          b <- readArray (smArr mem) (base + i)
          go base (i + 1) (acc .|. (fromIntegral b `shiftL` (8 * i)))

writeU64m :: SimMem -> Word64 -> Word64 -> SimIO ()
writeU64m mem a v = do
  ho <- memOffset mem a 8
  simLift (go ho 0)
  where
    go :: Int -> Int -> IO ()
    go base i
      | i >= 8 = return ()
      | otherwise = do
          writeArray (smArr mem) (base + i) (fromIntegral ((v `shiftR` (8 * i)) .&. 0xFF))
          go base (i + 1)

-- | Whole-range pre-checked guest byte load (fail-closed before reading).
readGuestBytes :: SimMem -> Word64 -> Word64 -> SimIO B.ByteString
readGuestBytes mem addr n = do
  _ <- memOffset mem addr n
  fmap (B.pack . reverse) (go 0 [])
  where
    go :: Word64 -> [Word8] -> SimIO [Word8]
    go i acc
      | i >= n = return acc
      | otherwise = do
          b <- readU8m mem (addr + i)
          go (i + 1) (b : acc)

-- ------------------------------------------------------------ CPU state

-- | Register file (indices 0..31 = x0..x31), program counter, mmap bump
-- pointer, and captured stdout chunks (newest first).
data SimCpu = SimCpu
  { scRegs :: IOUArray Int Word64
  , scPc :: IORef Word64
  , scMmapNext :: IORef Word64
  , scChunks :: IORef [B.ByteString]
  }

-- | x0 reads always return 0, even if the array were ever disturbed.
getReg :: SimCpu -> Int -> SimIO Word64
getReg cpu i
  | i == 0 = return 0
  | otherwise = simLift (readArray (scRegs cpu) i)

-- | Writes to x0 are discarded, enforcing the hardwired-zero invariant.
setReg :: SimCpu -> Int -> Word64 -> SimIO ()
setReg cpu i v
  | i == 0 = return ()
  | otherwise = simLift (writeArray (scRegs cpu) i v)

setPc :: SimCpu -> Word64 -> SimIO ()
setPc cpu v = simLift (writeIORef (scPc cpu) v)

-- ------------------------------------------------------------ immediates

-- | Sign-extend the low @n@ bits of @v@ to a full 64-bit value.
signExt :: Int -> Word64 -> Word64
signExt n v
  | testBit masked (n - 1) = masked .|. complement mask
  | otherwise = masked
  where
    mask :: Word64
    mask = (1 `shiftL` n) - 1
    masked :: Word64
    masked = v .&. mask

-- | I-type immediate: bits[31:20], sign-extended from 12 bits.
iImm :: Word64 -> Word64
iImm w = signExt 12 ((w `shiftR` 20) .&. 0xFFF)

-- | S-type immediate: bits[31:25] ++ bits[11:7], sign-extended.
sImm :: Word64 -> Word64
sImm w = signExt 12 ((((w `shiftR` 25) .&. 0x7F) `shiftL` 5) .|. ((w `shiftR` 7) .&. 0x1F))

-- | B-type immediate: bit31 -> 12, bit7 -> 11, bits30:25 -> 10:5,
-- bits11:8 -> 4:1, bit0 is zero; sign-extended from 13 bits.
bImm :: Word64 -> Word64
bImm w = signExt 13
  ((((w `shiftR` 31) .&. 0x1) `shiftL` 12)
    .|. (((w `shiftR` 7) .&. 0x1) `shiftL` 11)
    .|. (((w `shiftR` 25) .&. 0x3F) `shiftL` 5)
    .|. (((w `shiftR` 8) .&. 0xF) `shiftL` 1))

-- | U-type immediate: bits[31:12] placed high, sign-extended from 32 bits.
uImm :: Word64 -> Word64
uImm w = signExt 32 (w .&. 0xFFFFF000)

-- | J-type immediate: bit31 -> 20, bits19:12 -> 19:12, bit20 -> 11,
-- bits30:21 -> 10:1, bit0 is zero; sign-extended from 21 bits.
jImm :: Word64 -> Word64
jImm w = signExt 21
  ((((w `shiftR` 31) .&. 0x1) `shiftL` 20)
    .|. (((w `shiftR` 12) .&. 0xFF) `shiftL` 12)
    .|. (((w `shiftR` 20) .&. 0x1) `shiftL` 11)
    .|. (((w `shiftR` 21) .&. 0x3FF) `shiftL` 1))

-- ------------------------------------------------------------ ALU semantics

-- | Signed RISC-V division: by zero yields all-ones, @minBound@ divided by
-- @-1@ yields @minBound@; otherwise truncated @quot@. No traps.
riscvDiv :: Word64 -> Word64 -> Word64
riscvDiv a b
  | b == 0 = complement 0
  | a == 0x8000000000000000 && b == complement 0 = a
  | otherwise = fromIntegral ((fromIntegral a :: Int64) `quot` (fromIntegral b :: Int64))

-- | Unsigned RISC-V division: by zero yields all-ones. No traps.
riscvDivU :: Word64 -> Word64 -> Word64
riscvDivU a b
  | b == 0 = complement 0
  | otherwise = a `div` b

-- | Signed RISC-V remainder: by zero yields the dividend, overflow yields
-- @0@; otherwise truncated @rem@. No traps.
riscvRem :: Word64 -> Word64 -> Word64
riscvRem a b
  | b == 0 = a
  | a == 0x8000000000000000 && b == complement 0 = 0
  | otherwise = fromIntegral ((fromIntegral a :: Int64) `rem` (fromIntegral b :: Int64))

-- | Unsigned RISC-V remainder: by zero yields the dividend. No traps.
riscvRemU :: Word64 -> Word64 -> Word64
riscvRemU a b
  | b == 0 = a
  | otherwise = a `rem` b

-- | R-type ALU (OP opcode): base integer ops plus the M extension.
aluReg :: Word64 -> Word64 -> Word64 -> Word64 -> Either String Word64
aluReg funct7 funct3 a b =
  let sh = fromIntegral (b .&. 63) :: Int
  in case (funct7, funct3) of
    (0x00, 0x0) -> Right (a + b)
    (0x20, 0x0) -> Right (a - b)
    (0x00, 0x1) -> Right (a `shiftL` sh)
    (0x00, 0x2) -> Right (if (fromIntegral a :: Int64) < (fromIntegral b :: Int64) then 1 else 0)
    (0x00, 0x3) -> Right (if a < b then 1 else 0)
    (0x00, 0x4) -> Right (a `xor` b)
    (0x00, 0x5) -> Right (a `shiftR` sh)
    (0x00, 0x6) -> Right (a .|. b)
    (0x00, 0x7) -> Right (a .&. b)
    (0x20, 0x5) -> Right (fromIntegral ((fromIntegral a :: Int64) `shiftR` sh))
    (0x01, 0x0) -> Right (a * b)
    (0x01, 0x4) -> Right (riscvDiv a b)
    (0x01, 0x5) -> Right (riscvDivU a b)
    (0x01, 0x6) -> Right (riscvRem a b)
    (0x01, 0x7) -> Right (riscvRemU a b)
    _ -> Left "sim: unsupported R-type funct7/funct3"

-- | I-type ALU (OP-IMM opcode), including 64-bit shift-immediate forms.
aluImm :: Word64 -> Word64 -> Word64 -> Either String Word64
aluImm funct3 w a =
  let imm = iImm w
      sh = fromIntegral ((w `shiftR` 20) .&. 0x3F) :: Int
      f6 = (w `shiftR` 26) .&. 0x3F :: Word64
  in case funct3 of
    0x0 -> Right (a + imm)
    0x2 -> Right (if (fromIntegral a :: Int64) < (fromIntegral imm :: Int64) then 1 else 0)
    0x3 -> Right (if a < imm then 1 else 0)
    0x4 -> Right (a `xor` imm)
    0x6 -> Right (a .|. imm)
    0x7 -> Right (a .&. imm)
    0x1 -> if f6 == 0 then Right (a `shiftL` sh) else Left "sim: bad SLLI encoding"
    0x5 -> if f6 == 0 then Right (a `shiftR` sh)
           else if f6 == 0x10 then Right (fromIntegral ((fromIntegral a :: Int64) `shiftR` sh))
           else Left "sim: bad SRLI/SRAI encoding"
    _ -> Left "sim: unsupported OP-IMM funct3"

-- | Branch condition from funct3 over (rs1, rs2).
branchTaken :: Word64 -> Word64 -> Word64 -> Either String Bool
branchTaken funct3 a b = case funct3 of
  0x0 -> Right (a == b)
  0x1 -> Right (a /= b)
  0x4 -> Right ((fromIntegral a :: Int64) < (fromIntegral b :: Int64))
  0x5 -> Right ((fromIntegral a :: Int64) >= (fromIntegral b :: Int64))
  0x6 -> Right (a < b)
  0x7 -> Right (a >= b)
  _ -> Left "sim: unsupported branch funct3"

-- ------------------------------------------------------------ decode+execute

data ExecOut = ExecNext | ExecHalt Word64
  deriving (Eq, Show)

execOne :: SimMem -> SimCpu -> Word64 -> SimIO ExecOut
execOne mem cpu pc
  | pc .&. 3 /= 0 = simFail ("sim: misaligned PC 0x" ++ hex64 pc)
  | pc == 0 = simFail "sim: PC is zero"
  | otherwise = do
      w <- readU32m mem pc
      execInsn mem cpu pc w

execInsn :: SimMem -> SimCpu -> Word64 -> Word64 -> SimIO ExecOut
execInsn mem cpu pc w = do
  let opcode = w .&. 0x7F
      rd = fromIntegral ((w `shiftR` 7) .&. 0x1F) :: Int
      funct3 = (w `shiftR` 12) .&. 0x7 :: Word64
      rs1 = fromIntegral ((w `shiftR` 15) .&. 0x1F) :: Int
      rs2 = fromIntegral ((w `shiftR` 20) .&. 0x1F) :: Int
      funct7 = (w `shiftR` 25) .&. 0x7F :: Word64
      next = pc + 4
  case opcode of
    0x33 -> do
      a <- getReg cpu rs1
      b <- getReg cpu rs2
      v <- hoistE (aluReg funct7 funct3 a b)
      finishRd rd v next
    0x13 -> do
      a <- getReg cpu rs1
      v <- hoistE (aluImm funct3 w a)
      finishRd rd v next
    0x03 -> do
      a <- getReg cpu rs1
      let addr = a + iImm w
      case funct3 of
        0x3 -> do
          v <- readU64m mem addr
          finishRd rd v next
        0x4 -> do
          bv <- readU8m mem addr
          finishRd rd (fromIntegral bv) next
        _ -> bad "load funct3"
    0x23 -> do
      a <- getReg cpu rs1
      b <- getReg cpu rs2
      let addr = a + sImm w
      case funct3 of
        0x0 -> do
          writeU8m mem addr (fromIntegral (b .&. 0xFF))
          advance next
        0x3 -> do
          writeU64m mem addr b
          advance next
        _ -> bad "store funct3"
    0x63 -> do
      a <- getReg cpu rs1
      b <- getReg cpu rs2
      taken <- hoistE (branchTaken funct3 a b)
      setPc cpu (if taken then pc + bImm w else next)
      return ExecNext
    0x67 -> case funct3 of
      0x0 -> do
        a <- getReg cpu rs1
        let target = (a + iImm w) .&. complement (1 :: Word64)
        finishRd rd next target
      _ -> bad "jalr funct3"
    0x6F -> finishRd rd next (pc + jImm w)
    0x37 -> finishRd rd (uImm w) next
    0x17 -> finishRd rd (pc + uImm w) next
    0x73 -> if w == 0x00000073 then doEcall mem cpu next else bad "system instruction"
    _ -> bad ("opcode 0x" ++ hex8 (fromIntegral opcode))
  where
    bad :: String -> SimIO ExecOut
    bad msg = simFail ("sim: unsupported " ++ msg ++ " at PC 0x" ++ hex64 pc ++ " word 0x" ++ hex64 w)

    finishRd :: Int -> Word64 -> Word64 -> SimIO ExecOut
    finishRd rd val npc = do
      setReg cpu rd val
      setPc cpu npc
      return ExecNext

    advance :: Word64 -> SimIO ExecOut
    advance npc = do
      setPc cpu npc
      return ExecNext

-- ------------------------------------------------------------ syscalls

-- | ECALL dispatch on a7 (x17): @mmap@ (222) bump-allocates from the pool,
-- @write@ (64) captures fd-1 output, @exit@ (93) halts. Anything else is a
-- closed failure.
doEcall :: SimMem -> SimCpu -> Word64 -> SimIO ExecOut
doEcall mem cpu next = do
  num <- getReg cpu 17
  case num of
    64 -> do
      fd <- getReg cpu 10
      buf <- getReg cpu 11
      n <- getReg cpu 12
      if fd /= 1
        then simFail ("sim: unsupported write fd " ++ show fd)
        else do
          if n /= 0
            then do
              bytes <- readGuestBytes mem buf n
              simLift (modifyIORef (scChunks cpu) (bytes :))
            else return ()
          setReg cpu 10 n
          setPc cpu next
          return ExecNext
    93 -> do
      code <- getReg cpu 10
      return (ExecHalt (code .&. 0xFF))
    222 -> do
      addrHint <- getReg cpu 10
      len <- getReg cpu 11
      prot <- getReg cpu 12
      flags <- getReg cpu 13
      fd <- getReg cpu 14
      off <- getReg cpu 15
      if addrHint /= 0 || len == 0 || len > mmapUsableC
           || prot /= 3 || flags /= 0x22 || fd /= complement 0 || off /= 0
        then simFail "sim: unsupported mmap args"
        else do
          nxt <- simLift (readIORef (scMmapNext cpu))
          let aligned = (nxt + 4095) .&. complement 4095
              lenA = (len + 4095) .&. complement 4095
              endA = aligned + lenA
          if endA < aligned || endA - mmapBaseC > mmapPoolC
            then simFail "sim: mmap out of memory"
            else do
              simLift (writeIORef (scMmapNext cpu) endA)
              setReg cpu 10 aligned
              setPc cpu next
              return ExecNext
    _ -> simFail ("sim: unsupported syscall " ++ show num)

-- ------------------------------------------------------------ loader

-- | Copy one PT_LOAD file range into the host image region. Bounds are
-- established by the caller; the copy itself is total.
copyLoad :: B.ByteString -> IOUArray Int Word8 -> Word64 -> Word64 -> ProgHead -> IO ()
copyLoad bs arr minGuest slide ld = go 0
  where
    destI = toInteger (phVaddr ld) + toInteger slide - toInteger minGuest
    ho0 = fromIntegral destI :: Int
    fo0 = fromIntegral (phOff ld) :: Int
    n = fromIntegral (phFilesz ld) :: Int
    go :: Int -> IO ()
    go i
      | i >= n = return ()
      | otherwise = do
          writeArray arr (ho0 + i) (B.index bs (fo0 + i))
          go (i + 1)

runLoop :: SimMem -> SimCpu -> Int -> Int -> SimIO SimResult
runLoop mem cpu fuel steps
  | steps >= fuel = simFail "sim: out of fuel"
  | otherwise = do
      pc <- simLift (readIORef (scPc cpu))
      out <- execOne mem cpu pc
      case out of
        ExecHalt code -> do
          chunks <- simLift (readIORef (scChunks cpu))
          return (SimResult code (B.concat (reverse chunks)) (steps + 1))
        ExecNext -> runLoop mem cpu fuel (steps + 1)

-- | Load the given ELF64 bytes with the given slide added to every guest
-- VMA, then execute from @e_entry + slide@ with the given instruction
-- fuel budget. Returns the exit code and captured stdout on @exit(2)@.
--
-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every simulator in
-- this slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated
-- chunk copying with strict 'Map'\/'Set' single-pass folds. Here the
-- section-name probe goes through 'sectIndex', a single strict index
-- build with first-occurrence wins (the exact 'lookup' semantics) and
-- O(log N) probes, instead of a linear scan per named section.
--
-- Totality (INV-QUAL-004, w247): 'sectIndex' is explicit strict tail
-- recursion (the accumulator forced at every step, first occurrence
-- wins, exactly the retired strict left-fold semantics), and
-- 'rv64SpanBoundsB3' below takes both image extrema in one strict
-- pass, replacing the partial 'minimum'\/'maximum' pair.
sectIndex :: [(String, a)] -> Map.Map String a
sectIndex = goSectB3 Map.empty
  where
    -- Total strict tail recursion (INV-QUAL-004; See Note
    -- [B3 Multi-Arch NCG Perf]): no thunk chain can build across a
    -- large section table, and first occurrence wins as before.
    goSectB3 m [] = m
    goSectB3 m ((k, v) : rest) =
      let m' = Map.insertWith (\_ old -> old) k v m
      in m' `seq` goSectB3 m' rest

-- | Total image-span bounds over @PT_LOAD@ segments: one strict pass
-- keeps the lowest start and the highest end (@(0, 0)@ on @[]@,
-- identical extrema on non-empty inputs as the old partial pair).
-- See Note [B3 Multi-Arch NCG Perf].
rv64SpanBoundsB3 :: [(Integer, Integer)] -> (Integer, Integer)
rv64SpanBoundsB3 [] = (0, 0)
rv64SpanBoundsB3 ((s, e) : rest) = goSpanB3 s e rest
  where
    goSpanB3 mn mx [] = (mn, mx)
    goSpanB3 mn mx ((s', e') : rs) =
      let mn' = min mn s'
          mx' = max mx e'
      in mn' `seq` mx' `seq` goSpanB3 mn' mx' rs

runRv64ImageIO :: B.ByteString -> Word64 -> Int -> IO (Either String SimResult)
runRv64ImageIO bs slide fuel = runSimIO $ do
  eh <- hoistE (parseHeader bs)
  let fileLen = eLen bs
  hoistE (checkRange fileLen (toInteger (ehPhoff eh)) (toInteger (ehPhnum eh) * 56) "ELF program headers")
  hoistE (checkRange fileLen (toInteger (ehShoff eh)) (toInteger (ehShnum eh) * 64) "ELF section headers")
  phdrs <- hoistE (mapM (parseProgAt bs (ehPhoff eh)) (idxs (ehPhnum eh)))
  let loads = filter (\p -> phType p == 1) phdrs
  if null loads then simFail "sim: no PT_LOAD segments" else return ()
  spans <- mapM (loadSpan slide fileLen) loads
  let (minStartI, maxEndI) = rv64SpanBoundsB3 spans
      imageLenI = maxEndI - minStartI
  if imageLenI > imageSpanCapI then simFail "sim: image span too large" else return ()
  let minGuest = fromInteger minStartI :: Word64
      imageLen = fromInteger imageLenI :: Int
  secs <- hoistE (mapM (parseSectAt bs (ehShoff eh)) (idxs (ehShnum eh)))
  if ehShstrndx eh >= ehShnum eh then simFail "sim: bad e_shstrndx" else return ()
  shstrSec <- case drop (fromIntegral (ehShstrndx eh)) secs of
    (s : _) -> return s
    [] -> simFail "sim: bad e_shstrndx"
  hoistE (checkRange fileLen (toInteger (shOffI shstrSec)) (toInteger (shSizeI shstrSec)) "shstrtab")
  let shstr = B.take (fromIntegral (shSizeI shstrSec)) (B.drop (fromIntegral (shOffI shstrSec)) bs)
  named <- mapM (\s -> do nm <- hoistE (getCStr shstr (fromIntegral (shNameI s))); return (nm, s)) secs
  let secIdx = sectIndex named
  relaSec <- case Map.lookup ".rela.dyn" secIdx of
    Nothing -> simFail "sim: missing .rela.dyn section"
    Just s -> return s
  let relaSize = shSizeI relaSec
      relaOff = shOffI relaSec
  if relaSize `mod` 24 /= 0 then simFail "sim: bad .rela.dyn size" else return ()
  hoistE (checkRange fileLen (toInteger relaOff) (toInteger relaSize) ".rela.dyn")
  let nRela = fromIntegral relaSize `div` 24 :: Int
      relaFileOff = fromIntegral relaOff :: Int
      stackGuest = stackTopC - stackSizeC
      imageHost = 0
      stackHost = imageLen
      mmapHost = imageLen + fromIntegral stackSizeC
      totalHost = mmapHost + fromIntegral mmapPoolC
  arr <- simLift (newArray (0, totalHost - 1) 0 :: IO (IOUArray Int Word8))
  let mem = SimMem arr
              [ (minGuest, imageHost, fromIntegral imageLen)
              , (stackGuest, fromIntegral stackHost, stackSizeC)
              , (mmapBaseC, fromIntegral mmapHost, mmapPoolC)
              ]
  simLift (mapM_ (\ld -> copyLoad bs arr minGuest slide ld) loads)
  mapM_ (\j -> applyRela bs mem relaFileOff slide j) [0 .. nRela - 1]
  let entryI = toInteger (ehEntry eh) + toInteger slide
  if entryI > toInteger (maxBound :: Word64) then simFail "sim: entry address overflow" else return ()
  let entry = fromInteger entryI :: Word64
  regs <- simLift (newArray (0, 31) 0 :: IO (IOUArray Int Word64))
  pcR <- simLift (newIORef entry)
  mmR <- simLift (newIORef mmapBaseC)
  chR <- simLift (newIORef [])
  let cpu = SimCpu regs pcR mmR chR
  simLift (writeArray regs 2 (stackTopC - 8))
  runLoop mem cpu fuel 0
  where
    loadSpan :: Word64 -> Int -> ProgHead -> SimIO (Integer, Integer)
    loadSpan sl flen ld = do
      hoistE (checkRange flen (toInteger (phOff ld)) (toInteger (phFilesz ld)) "PT_LOAD file range")
      if phMemsz ld < phFilesz ld then simFail "sim: bad PT_LOAD (memsz < filesz)" else return ()
      let startI = toInteger (phVaddr ld) + toInteger sl
          endI = startI + toInteger (phMemsz ld)
      if endI > toInteger (maxBound :: Word64) then simFail "sim: PT_LOAD address overflow" else return ()
      return (startI, endI)

    applyRela :: B.ByteString -> SimMem -> Int -> Word64 -> Int -> SimIO ()
    applyRela img mem relaBase sl j = do
      ro <- hoistE (g64 img (relaBase + j * 24))
      ri <- hoistE (g64 img (relaBase + j * 24 + 8))
      ra <- hoistE (g64 img (relaBase + j * 24 + 16))
      let lo = ri .&. 0xFFFFFFFF
          hi = ri `shiftR` 32
      if lo /= 3
        then simFail ("sim: unsupported rela type " ++ show lo)
        else if hi /= 0
          then simFail "sim: RELATIVE rela with nonzero symbol"
          else do
            let tI = toInteger ro + toInteger sl
                vI = toInteger ra + toInteger sl
            if tI > toInteger (maxBound :: Word64) || vI > toInteger (maxBound :: Word64)
              then simFail "sim: rela address overflow"
              else writeU64m mem (fromInteger tI) (fromInteger vI)
