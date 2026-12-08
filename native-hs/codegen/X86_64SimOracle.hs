-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic x86-64 user-mode ELF64 loader + CPU/syscall simulator.
--
-- Loads images produced by @emitElfWithGot@ (@ET_DYN@, @EM_X86_64@) at an
-- arbitrary slide, applies @R_X86_64_RELATIVE@ relocations, and executes
-- from the entry point with a bounded instruction fuel budget over a
-- three-region guest memory model (image span, stack, mmap pool). Only the
-- instruction forms emitted by the code generator are supported, plus the
-- @write@/@exit@/@mmap@ syscalls the runtime needs. Anything else fails
-- closed with @Left@. Same bytes + slide + fuel always give the same result.
module X86_64SimOracle
  ( SimResult (..)
  , runX86ImageIO
  , simSlideUnslid
  , simSlideAslr
  , SimCpuError (..)
  , sectIndex
  , x86SpanBoundsB3
  ) where

import qualified Data.ByteString as B
import Data.Array.IO (IOUArray, newArray, readArray, writeArray)
import Data.Bits ((.&.), (.|.), complement, countLeadingZeros, countTrailingZeros, popCount, shiftL, shiftR, testBit, xor)
import Data.Int (Int8, Int32, Int64)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32, Word64, byteSwap64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

-- ------------------------------------------------------------ result types

-- | Outcome of a simulated run: low 8 bits of the @exit@ code, bytes
-- written to fd 1, and the number of executed instructions.
data SimResult = SimResult
  { srExitCode :: Word64
  , srStdout :: B.ByteString
  , srStepsUsed :: Int
  } deriving (Eq, Show)

-- | Internal CPU failure tag. All failures surface as @Left String@.
newtype SimCpuError = SimCpuError String
  deriving (Eq, Show)

-- | Unslid load: guest VMAs are used as emitted.
simSlideUnslid :: Word64
simSlideUnslid = 0

-- | ASLR slide moving the link base 0x400000 to 0x7F0012340000.
simSlideAslr :: Word64
simSlideAslr = 0x7F0012340000 - 0x400000

-- ------------------------------------------------------------ guest layout

-- | Guest top of stack. Initial RSP is @stackTopC - 8@.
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

-- Total over all 256 inputs with no partial list indexing: the nibble
-- mask keeps the offset inside @0..15@, and both results land in ASCII.
hexDig :: Word8 -> Char
hexDig n
  | nib < 10 = toEnum (fromEnum '0' + fromIntegral nib)
  | otherwise = toEnum (fromEnum 'a' + fromIntegral nib - 10)
  where
    nib = n .&. 0xF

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
  if em /= 62 then Left "sim: bad e_machine (want EM_X86_64)" else Right ()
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

-- | Register file (indices 0..15 = RAX..RDI,R8..R15), XMM file
-- (@Word64@ bit patterns, indices 0..15 = XMM0..XMM15), RIP, flags
-- word, mmap bump pointer, and captured stdout chunks (newest first).
data SimCpu = SimCpu
  { scRegs :: IOUArray Int Word64
  , scXmm :: IOUArray Int Word64
  , scRip :: IORef Word64
  , scFlags :: IORef Word64
  , scMmapNext :: IORef Word64
  , scChunks :: IORef [B.ByteString]
  }

getReg :: SimCpu -> Int -> SimIO Word64
getReg cpu i = simLift (readArray (scRegs cpu) i)

setReg :: SimCpu -> Int -> Word64 -> SimIO ()
setReg cpu i v = simLift (writeArray (scRegs cpu) i v)

getXmm :: SimCpu -> Int -> SimIO Word64
getXmm cpu i = simLift (readArray (scXmm cpu) i)

setXmm :: SimCpu -> Int -> Word64 -> SimIO ()
setXmm cpu i v = simLift (writeArray (scXmm cpu) i v)

setRip :: SimCpu -> Word64 -> SimIO ()
setRip cpu v = simLift (writeIORef (scRip cpu) v)

-- ------------------------------------------------------------ flags

flagCF, flagPF, flagZF, flagSF, flagOF :: Word64
flagCF = 1
flagPF = 4
flagZF = 0x40
flagSF = 0x80
flagOF = 0x800

mkFlags :: Bool -> Bool -> Bool -> Bool -> Bool -> Word64
mkFlags z s o c p =
  (if z then flagZF else 0) .|. (if s then flagSF else 0) .|. (if o then flagOF else 0)
    .|. (if c then flagCF else 0) .|. (if p then flagPF else 0)

-- | Full five-flag update: ZF/SF from the result, PF parity of the low
-- byte, plus explicit carry/overflow.
putArith :: SimCpu -> Word64 -> Bool -> Bool -> SimIO ()
putArith cpu res cf of_ =
  simLift (writeIORef (scFlags cpu)
    (mkFlags (res == 0) (testBit res 63) of_ cf
      (even (popCount (fromIntegral res :: Word8)))))

-- | Logical update: CF=0, OF=0, rest from the result.
putLogic :: SimCpu -> Word64 -> SimIO ()
putLogic cpu res = putArith cpu res False False

-- | 65-bit-exact add with carry and signed overflow.
addC :: Word64 -> Word64 -> (Word64, Bool, Bool)
addC a b =
  let res = a + b
   in (res, res < a, testBit ((a `xor` res) .&. (b `xor` res)) 63)

-- | 65-bit-exact subtract with borrow and signed overflow.
subC :: Word64 -> Word64 -> (Word64, Bool, Bool)
subC a b =
  let res = a - b
   in (res, a < b, testBit ((a `xor` b) .&. (a `xor` res)) 63)

-- | Condition-code evaluation from the flag bits (O,NO,B,AE,E,NE,BE,A,
-- S,NS,P,NP,L,GE,LE,G).
condHolds :: SimCpu -> Word8 -> SimIO Bool
condHolds cpu cc = do
  fl <- simLift (readIORef (scFlags cpu))
  let z = fl .&. flagZF /= 0
      s = fl .&. flagSF /= 0
      o = fl .&. flagOF /= 0
      c = fl .&. flagCF /= 0
      p = fl .&. flagPF /= 0
  return $ case cc of
    0 -> o
    1 -> not o
    2 -> c
    3 -> not c
    4 -> z
    5 -> not z
    6 -> c || z
    7 -> not c && not z
    8 -> s
    9 -> not s
    10 -> p
    11 -> not p
    12 -> s /= o
    13 -> s == o
    14 -> z || (s /= o)
    _ -> not z && (s == o)

sx8 :: Word8 -> Word64
sx8 w = fromIntegral (fromIntegral w :: Int8)

sx32 :: Word32 -> Word64
sx32 w = fromIntegral (fromIntegral w :: Int32)

-- ------------------------------------------------------------ effective addresses

-- | Resolved address or a RIP-relative displacement awaiting @ripNext@.
data EffAddr = EADirect Word64 | EARipRel Word64
  deriving (Eq, Show)

splitRm :: Word8 -> (Word8, Word8, Word8)
splitRm mb = (mb `shiftR` 6, (mb `shiftR` 3) .&. 7, mb .&. 7)

-- ------------------------------------------------------------ fetch

-- | Fetch up to 15 bytes at RIP; empty only when RIP itself is out of range.
fetchBytes :: SimMem -> Word64 -> SimIO [Word8]
fetchBytes mem rip = go 0
  where
    go :: Int -> SimIO [Word8]
    go i
      | i >= 15 = return []
      | otherwise =
          let a = rip + fromIntegral i
           in if a < rip
                then return []
                else case findRegion (smRegions mem) a 1 of
                  Nothing ->
                    if i == 0
                      then simFail ("sim: RIP out of bounds 0x" ++ hex64 rip)
                      else return []
                  Just ho -> do
                    b <- simLift (readArray (smArr mem) ho)
                    rest <- go (i + 1)
                    return (b : rest)

-- ------------------------------------------------------------ decode+execute

data ExecOut = ExecNext | ExecHalt Word64
  deriving (Eq, Show)

execOne :: SimMem -> SimCpu -> Word64 -> Word64 -> Word64 -> SimIO ExecOut
execOne mem cpu textOff textSize rip = do
  bytes <- fetchBytes mem rip
  execInsn mem cpu textOff textSize rip bytes

execInsn :: SimMem -> SimCpu -> Word64 -> Word64 -> Word64 -> [Word8] -> SimIO ExecOut
execInsn mem cpu textOff textSize rip raw =
  case raw of
    [] -> simFail ("sim: truncated instruction at RIP 0x" ++ hex64 rip)
    (pfx : _)
      | pfx == 0xF3 -> bitOpDispatch (drop 1 raw) 1
      | pfx == 0xF2 -> sseF2Dispatch (drop 1 raw) 1
      | pfx == 0x66 -> sse66Dispatch (drop 1 raw) 1
      | pfx >= 0x40 && pfx <= 0x4F ->
          dispatch (testBit pfx 3) (testBit pfx 2) (testBit pfx 1) (testBit pfx 0) (drop 1 raw) 1
      | otherwise -> dispatch False False False False raw 0
  where
    bad :: String -> SimIO ExecOut
    bad msg =
      simFail ("sim: unsupported opcode " ++ msg ++ " at RIP 0x" ++ hex64 rip
        ++ " bytes [" ++ unwords (map hex8 (take 8 raw)) ++ "]"
        ++ " (text file off 0x" ++ hex64 textOff ++ " size 0x" ++ hex64 textSize ++ ")")

    atB :: [Word8] -> Int -> SimIO Word8
    atB xs i =
      case drop i xs of
        (y : _) -> return y
        [] -> simFail ("sim: truncated instruction at RIP 0x" ++ hex64 rip)

    atU32s :: [Word8] -> Int -> SimIO Word64
    atU32s xs i = do
      b0 <- atB xs i
      b1 <- atB xs (i + 1)
      b2 <- atB xs (i + 2)
      b3 <- atB xs (i + 3)
      let w = fromIntegral b0 .|. (fromIntegral b1 `shiftL` 8)
                .|. (fromIntegral b2 `shiftL` 16) .|. (fromIntegral b3 `shiftL` 24) :: Word32
      return (sx32 w)

    atU32z :: [Word8] -> Int -> SimIO Word64
    atU32z xs i = do
      b0 <- atB xs i
      b1 <- atB xs (i + 1)
      b2 <- atB xs (i + 2)
      b3 <- atB xs (i + 3)
      let w = fromIntegral b0 .|. (fromIntegral b1 `shiftL` 8)
                .|. (fromIntegral b2 `shiftL` 16) .|. (fromIntegral b3 `shiftL` 24) :: Word32
      return (fromIntegral w)

    atU64 :: [Word8] -> Int -> SimIO Word64
    atU64 xs i = go 0 0
      where
        go :: Int -> Word64 -> SimIO Word64
        go j acc
          | j >= 8 = return acc
          | otherwise = do
              b <- atB xs (i + j)
              go (j + 1) (acc .|. (fromIntegral b `shiftL` (8 * j)))

    -- | ModRM/SIB effective address. Returns the address (or a RIP-relative
    -- displacement) and the position past modrm/sib/disp in @xs@.
    eaOf :: [Word8] -> Bool -> Bool -> Word8 -> Word8 -> SimIO (EffAddr, Int)
    eaOf xs x bb md rm
      | rm == 4 = do
          sib <- atB xs 1
          let sc = sib `shiftR` 6
              ixF = (sib `shiftR` 3) .&. 7
              bnF = sib .&. 7
              noBase = md == 0 && bnF == 5
          dpair <- case md of
            0 | noBase -> do d <- atU32s xs 2; return (d, 6)
            0 -> return (0, 2)
            1 -> do d <- atB xs 2; return (sx8 d, 3)
            _ -> do d <- atU32s xs 2; return (d, 6)
          let (disp, pos) = dpair
          idx <- if ixF == 4 && not x
                   then return 0
                   else do
                     v <- getReg cpu (fromIntegral ixF + (if x then 8 else 0))
                     return (v `shiftL` fromIntegral sc)
          base <- if noBase then return 0 else getReg cpu (fromIntegral bnF + (if bb then 8 else 0))
          return (EADirect (base + idx + disp), pos)
      | otherwise =
          case md of
            0 | rm == 5 -> do d <- atU32s xs 1; return (EARipRel d, 5)
            0 -> do
              v <- getReg cpu (fromIntegral rm + (if bb then 8 else 0))
              return (EADirect v, 1)
            1 -> do
              d <- atB xs 1
              v <- getReg cpu (fromIntegral rm + (if bb then 8 else 0))
              return (EADirect (v + sx8 d), 2)
            _ -> do
              d <- atU32s xs 1
              v <- getReg cpu (fromIntegral rm + (if bb then 8 else 0))
              return (EADirect (v + d), 5)

    resolveEA :: EffAddr -> Word64 -> SimIO Word64
    resolveEA (EADirect a) _ = return a
    resolveEA (EARipRel d) ripNext = return (ripNext + d)

    -- | @F3 + [REX] + 0F B8\/BD\/BC \/r@: BMI bit-count forms.
    -- See Note [Word bit-count and byteswap] in X86_64BinaryEncode.
    -- @LZCNT@\/@TZCNT@ of zero yield 64 (matching @i64.clz@\/@i64.ctz@
    -- and hardware); flags follow the logic convention. Generated code
    -- always sets flags explicitly before branching, so they stay
    -- unobserved here.
    bitOpDispatch :: [Word8] -> Int -> SimIO ExecOut
    bitOpDispatch xs rx = do
      b0 <- atB xs 0
      (w, r, bb, rest, rx1) <-
        if b0 >= 0x40 && b0 <= 0x4F
          then return (testBit b0 3, testBit b0 2, testBit b0 0, drop 1 xs, rx + 1)
          else return (False, False, False, xs, rx)
      esc <- atB rest 0
      if esc /= 0x0F
        then bad "F3 without 0F escape"
        else do
          op2 <- atB rest 1
          if op2 /= 0xB8 && op2 /= 0xBC && op2 /= 0xBD
            then bad ("F3-0F escape 0x" ++ hex8 op2)
            else if not w
              then bad "F3 bit-count without REX.W"
              else do
                mb <- atB rest 2
                let (md, regF, rmF) = splitRm mb
                if md /= 3
                  then bad "F3 bit-count memory form"
                  else do
                    let dst = fromIntegral regF + (if r then 8 else 0)
                        src = fromIntegral rmF + (if bb then 8 else 0)
                        ripNext = rip + fromIntegral rx1 + 3
                    v <- getReg cpu src
                    let res = case op2 of
                          0xB8 -> fromIntegral (popCount v)
                          0xBD -> fromIntegral (countLeadingZeros v)
                          _ -> fromIntegral (countTrailingZeros v)
                    setReg cpu dst res
                    putLogic cpu res
                    setRip cpu ripNext
                    return ExecNext

    -- | @F2 + [REX] + 0F op \/r@: scalar-double arithmetic, square
    -- root, and 64-bit conversions.
    -- See Note [Double-precision floating point] in X86_64BinaryEncode.
    -- @REX.W@ is refused on the pure arithmetic forms and required on
    -- the conversion forms, so an emitter slip fails closed instead of
    -- simulating a different width. Haskell 'Double' arithmetic is
    -- IEEE-754 correctly rounded like hardware; @sqrt@ likewise.
    sseF2Dispatch :: [Word8] -> Int -> SimIO ExecOut
    sseF2Dispatch xs rx = do
      b0 <- atB xs 0
      (w, r, bb, rest, rx1) <-
        if b0 >= 0x40 && b0 <= 0x4F
          then return (testBit b0 3, testBit b0 2, testBit b0 0, drop 1 xs, rx + 1)
          else return (False, False, False, xs, rx)
      esc <- atB rest 0
      if esc /= 0x0F
        then bad "F2 without 0F escape"
        else do
          op2 <- atB rest 1
          mb <- atB rest 2
          let (md, regF, rmF) = splitRm mb
          if md /= 3
            then bad "F2 SSE memory form"
            else do
              let ripNext = rip + fromIntegral rx1 + 3
                  xd = fromIntegral regF + (if r then 8 else 0)
                  xn = fromIntegral rmF + (if bb then 8 else 0)
              case op2 of
                0x58 -> if w then bad "addsd with REX.W" else sseArith (+) xd xn ripNext
                0x5C -> if w then bad "subsd with REX.W" else sseArith (-) xd xn ripNext
                0x59 -> if w then bad "mulsd with REX.W" else sseArith (*) xd xn ripNext
                0x5E -> if w then bad "divsd with REX.W" else sseArith (/) xd xn ripNext
                0x51 ->
                  if w
                    then bad "sqrtsd with REX.W"
                    else do
                      v <- getXmm cpu xn
                      setXmm cpu xd (castDoubleToWord64 (sqrt (castWord64ToDouble v)))
                      setRip cpu ripNext
                      return ExecNext
                0x2A ->
                  if not w
                    then bad "cvtsi2sd without REX.W"
                    else do
                      v <- getReg cpu xn
                      setXmm cpu xd (castDoubleToWord64 (fromIntegral (fromIntegral v :: Int64) :: Double))
                      setRip cpu ripNext
                      return ExecNext
                0x2C ->
                  if not w
                    then bad "cvttsd2si without REX.W"
                    else do
                      v <- getXmm cpu xn
                      setReg cpu xd (cvtSD2SI (castWord64ToDouble v))
                      setRip cpu ripNext
                      return ExecNext
                _ -> bad ("F2-0F escape 0x" ++ hex8 op2)
      where
        sseArith :: (Double -> Double -> Double) -> Int -> Int -> Word64 -> SimIO ExecOut
        sseArith f xd xn ripNext = do
          a <- getXmm cpu xd
          b <- getXmm cpu xn
          setXmm cpu xd (castDoubleToWord64 (f (castWord64ToDouble a) (castWord64ToDouble b)))
          setRip cpu ripNext
          return ExecNext
        -- | Truncate toward zero with the hardware indefinite value
        -- (@0x8000000000000000@) on NaN and out-of-range inputs,
        -- matching @CVTTSD2SI r64@ (out of contract like GHC).
        cvtSD2SI :: Double -> Word64
        cvtSD2SI d
          | isNaN d = 0x8000000000000000
          | d >= 9223372036854775808.0 = 0x8000000000000000
          | d < -9223372036854775808.0 = 0x8000000000000000
          | otherwise = fromIntegral (truncate d :: Int64)

    -- | @66 + [REX] + 0F op \/r@: @MOVQ@ bit moves, @XORPD@, and
    -- @UCOMISD@. See Note [Double-precision floating point] in
    -- X86_64BinaryEncode. @UCOMISD@ sets @ZF=PF=CF=1@ on unordered
    -- inputs and clears @OF@\/@SF@, matching hardware.
    sse66Dispatch :: [Word8] -> Int -> SimIO ExecOut
    sse66Dispatch xs rx = do
      b0 <- atB xs 0
      (w, r, bb, rest, rx1) <-
        if b0 >= 0x40 && b0 <= 0x4F
          then return (testBit b0 3, testBit b0 2, testBit b0 0, drop 1 xs, rx + 1)
          else return (False, False, False, xs, rx)
      esc <- atB rest 0
      if esc /= 0x0F
        then bad "66 without 0F escape"
        else do
          op2 <- atB rest 1
          mb <- atB rest 2
          let (md, regF, rmF) = splitRm mb
          if md /= 3
            then bad "66 SSE memory form"
            else do
              let ripNext = rip + fromIntegral rx1 + 3
                  xd = fromIntegral regF + (if r then 8 else 0)
                  xn = fromIntegral rmF + (if bb then 8 else 0)
              case op2 of
                0x6E ->
                  if not w
                    then bad "movq-to-xmm without REX.W"
                    else do
                      v <- getReg cpu xn
                      setXmm cpu xd v
                      setRip cpu ripNext
                      return ExecNext
                0x7E ->
                  if not w
                    then bad "movq-from-xmm without REX.W"
                    else do
                      v <- getXmm cpu xn
                      setReg cpu xd v
                      setRip cpu ripNext
                      return ExecNext
                0x57 ->
                  if w
                    then bad "xorpd with REX.W"
                    else do
                      a <- getXmm cpu xd
                      b <- getXmm cpu xn
                      setXmm cpu xd (a `xor` b)
                      setRip cpu ripNext
                      return ExecNext
                0x2E ->
                  if w
                    then bad "ucomisd with REX.W"
                    else do
                      a <- getXmm cpu xd
                      b <- getXmm cpu xn
                      putUcomisd a b
                      setRip cpu ripNext
                      return ExecNext
                _ -> bad ("66-0F escape 0x" ++ hex8 op2)
      where
        putUcomisd :: Word64 -> Word64 -> SimIO ()
        putUcomisd a b = do
          let da = castWord64ToDouble a
              db = castWord64ToDouble b
              fl
                | isNaN da || isNaN db = flagCF .|. flagPF .|. flagZF
                | da > db = 0
                | da < db = flagCF
                | otherwise = flagZF
          simLift (writeIORef (scFlags cpu) fl)

    dispatch :: Bool -> Bool -> Bool -> Bool -> [Word8] -> Int -> SimIO ExecOut
    dispatch w r x bb xs rx = do
      op <- atB xs 0
      case op of
        _ | op >= 0x50 && op <= 0x57 ->
              if w
                then bad "REX.W push"
                else do
                  let rd = fromIntegral (op .&. 7) + (if bb then 8 else 0)
                  v <- getReg cpu rd
                  rsp <- getReg cpu 4
                  writeU64m mem (rsp - 8) v
                  setReg cpu 4 (rsp - 8)
                  setRip cpu (rip + fromIntegral rx + 1)
                  return ExecNext
          | op >= 0x58 && op <= 0x5F ->
              if w
                then bad "REX.W pop"
                else do
                  let rd = fromIntegral (op .&. 7) + (if bb then 8 else 0)
                  rsp <- getReg cpu 4
                  v <- readU64m mem rsp
                  setReg cpu rd v
                  setReg cpu 4 (rsp + 8)
                  setRip cpu (rip + fromIntegral rx + 1)
                  return ExecNext
          | op >= 0xB8 && op <= 0xBF -> do
              let rd = fromIntegral (op .&. 7) + (if bb then 8 else 0)
              if w
                then do
                  imm <- atU64 xs 1
                  setReg cpu rd imm
                  setRip cpu (rip + fromIntegral rx + 9)
                  return ExecNext
                else do
                  imm <- atU32z xs 1
                  setReg cpu rd imm
                  setRip cpu (rip + fromIntegral rx + 5)
                  return ExecNext
          | op >= 0x70 && op <= 0x7F -> do
              d <- atB xs 1
              let ripNext = rip + fromIntegral rx + 2
              c <- condHolds cpu (op .&. 0xF)
              setRip cpu (if c then ripNext + sx8 d else ripNext)
              return ExecNext
          | otherwise -> case op of
              0x89 ->
                if not w then bad "mov without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                      src = fromIntegral regF + (if r then 8 else 0)
                  v <- getReg cpu src
                  if md == 3
                    then do
                      let dst = fromIntegral rmF + (if bb then 8 else 0)
                      setReg cpu dst v
                      setRip cpu (rip + fromIntegral rx + 2)
                      return ExecNext
                    else do
                      eap <- eaOf (drop 1 xs) x bb md rmF
                      case eap of
                        (EARipRel _, _) -> bad "RIP-relative store"
                        (EADirect a, pos) -> do
                          writeU64m mem a v
                          setRip cpu (rip + fromIntegral rx + 1 + fromIntegral pos)
                          return ExecNext
              0x8B ->
                if not w then bad "mov without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                      dst = fromIntegral regF + (if r then 8 else 0)
                  if md == 3
                    then do
                      let src = fromIntegral rmF + (if bb then 8 else 0)
                      v <- getReg cpu src
                      setReg cpu dst v
                      setRip cpu (rip + fromIntegral rx + 2)
                      return ExecNext
                    else do
                      (ea, pos) <- eaOf (drop 1 xs) x bb md rmF
                      let ripNext = rip + fromIntegral rx + 1 + fromIntegral pos
                      a <- resolveEA ea ripNext
                      v <- readU64m mem a
                      setReg cpu dst v
                      setRip cpu ripNext
                      return ExecNext
              0x8D ->
                if not w then bad "lea without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                      dst = fromIntegral regF + (if r then 8 else 0)
                  if md == 3 then bad "lea of register"
                  else do
                    (ea, pos) <- eaOf (drop 1 xs) x bb md rmF
                    let ripNext = rip + fromIntegral rx + 1 + fromIntegral pos
                    a <- resolveEA ea ripNext
                    setReg cpu dst a
                    setRip cpu ripNext
                    return ExecNext
              0x88 -> do
                mb <- atB xs 1
                let (md, regF, rmF) = splitRm mb
                    src = fromIntegral regF + (if r then 8 else 0)
                sv <- getReg cpu src
                let sb = fromIntegral (sv .&. 0xFF) :: Word8
                if md == 3
                  then do
                    let dst = fromIntegral rmF + (if bb then 8 else 0)
                    dv <- getReg cpu dst
                    setReg cpu dst ((dv .&. complement 0xFF) .|. fromIntegral sb)
                    setRip cpu (rip + fromIntegral rx + 2)
                    return ExecNext
                  else do
                    eap <- eaOf (drop 1 xs) x bb md rmF
                    case eap of
                      (EARipRel _, _) -> bad "RIP-relative byte store"
                      (EADirect a, pos) -> do
                        writeU8m mem a sb
                        setRip cpu (rip + fromIntegral rx + 1 + fromIntegral pos)
                        return ExecNext
              0x01 -> aluRR op
              0x29 -> aluRR op
              0x39 -> aluRR op
              0x85 -> aluRR op
              0x31 -> aluRR op
              0x21 -> aluRR op
              0x09 -> aluRR op
              0x0F -> do
                op2 <- atB xs 1
                case op2 of
                  0xAF ->
                    if not w then bad "imul without REX.W"
                    else do
                      mb <- atB xs 2
                      let (md, regF, rmF) = splitRm mb
                      if md /= 3 then bad "imul memory form"
                      else do
                        let dst = fromIntegral regF + (if r then 8 else 0)
                            src = fromIntegral rmF + (if bb then 8 else 0)
                        a <- getReg cpu dst
                        bval <- getReg cpu src
                        let full = toInteger (fromIntegral a :: Int64)
                                     * toInteger (fromIntegral bval :: Int64)
                            res = fromInteger full :: Word64
                            ov = full /= toInteger (fromIntegral res :: Int64)
                        setReg cpu dst res
                        fl <- simLift (readIORef (scFlags cpu))
                        simLift (writeIORef (scFlags cpu)
                          (if ov then fl .|. flagCF .|. flagOF
                           else fl .&. complement (flagCF .|. flagOF)))
                        setRip cpu (rip + fromIntegral rx + 3)
                        return ExecNext
                  0xB6 ->
                    if not w then bad "movzx without REX.W"
                    else do
                      mb <- atB xs 2
                      let (md, regF, rmF) = splitRm mb
                          dst = fromIntegral regF + (if r then 8 else 0)
                      if md == 3
                        then do
                          let src = fromIntegral rmF + (if bb then 8 else 0)
                          v <- getReg cpu src
                          setReg cpu dst (v .&. 0xFF)
                          setRip cpu (rip + fromIntegral rx + 3)
                          return ExecNext
                        else do
                          eap <- eaOf (drop 2 xs) x bb md rmF
                          case eap of
                            (EARipRel _, _) -> bad "movzx RIP-relative"
                            (EADirect a, pos) -> do
                              v <- readU8m mem a
                              setReg cpu dst (fromIntegral v)
                              setRip cpu (rip + fromIntegral rx + 2 + fromIntegral pos)
                              return ExecNext
                  0x05 -> doSyscall (rip + fromIntegral rx + 2)
                  _ | op2 >= 0xC8 && op2 <= 0xCF -> do
                        -- @BSWAP r64@: the register rides in the opcode
                        -- byte; flags are unmodified.
                        -- See Note [Word bit-count and byteswap] in
                        -- X86_64BinaryEncode.
                        if not w
                          then bad "bswap without REX.W"
                          else do
                            let dst = fromIntegral (op2 .&. 7) + (if bb then 8 else 0)
                                ripNext = rip + fromIntegral rx + 2
                            v <- getReg cpu dst
                            setReg cpu dst (byteSwap64 v)
                            setRip cpu ripNext
                            return ExecNext
                  _ | op2 >= 0x80 && op2 <= 0x8F -> do
                        d <- atU32s xs 2
                        let ripNext = rip + fromIntegral rx + 6
                        c <- condHolds cpu (op2 .&. 0xF)
                        setRip cpu (if c then ripNext + d else ripNext)
                        return ExecNext
                    | op2 >= 0x90 && op2 <= 0x9F -> do
                        mb <- atB xs 2
                        let (md, _regF, rmF) = splitRm mb
                        if md /= 3 then bad "setcc memory form"
                        else do
                          let dst = fromIntegral rmF + (if bb then 8 else 0)
                          c <- condHolds cpu (op2 .&. 0xF)
                          dv <- getReg cpu dst
                          setReg cpu dst ((dv .&. complement 0xFF) .|. (if c then 1 else 0))
                          setRip cpu (rip + fromIntegral rx + 3)
                          return ExecNext
                    | otherwise -> bad ("0F escape 0x" ++ hex8 op2)
              0x81 ->
                if not w then bad "81 group without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                  if md /= 3 then bad "81 memory form"
                  else do
                    imm <- atU32s xs 2
                    let dst = fromIntegral rmF + (if bb then 8 else 0)
                    aluImm dst regF imm (rx + 6)
              0x83 ->
                if not w then bad "83 group without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                  if md /= 3 then bad "83 memory form"
                  else if regF /= 7 then bad "83 group"
                  else do
                    is8 <- atB xs 2
                    let dst = fromIntegral rmF + (if bb then 8 else 0)
                    aluImm dst 7 (sx8 is8) (rx + 3)
              0xC1 ->
                if not w then bad "C1 group without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                  if md /= 3 then bad "C1 memory form"
                  else if regF /= 4 && regF /= 5 && regF /= 7 then bad "C1 group"
                  else do
                    cnt <- atB xs 2
                    let dst = fromIntegral rmF + (if bb then 8 else 0)
                        ripNext = rip + fromIntegral rx + 3
                        c = fromIntegral (cnt .&. 63) :: Int
                    a <- getReg cpu dst
                    if c == 0
                      then do
                        setRip cpu ripNext
                        return ExecNext
                      else do
                        let trio = case regF of
                              4 ->
                                let rs4 = a `shiftL` c
                                    cf4 = testBit a (64 - c)
                                 in (rs4, cf4, if c == 1 then testBit rs4 63 /= cf4 else False)
                              5 ->
                                (a `shiftR` c, testBit a (c - 1),
                                  if c == 1 then testBit a 63 else False)
                              _ ->
                                (fromIntegral (shiftR (fromIntegral a :: Int64) c) :: Word64,
                                  testBit a (c - 1), False)
                            (res, cfS, of_) = trio
                        setReg cpu dst res
                        putArith cpu res cfS of_
                        setRip cpu ripNext
                        return ExecNext
              0xD3 ->
                if not w then bad "D3 group without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                  if md /= 3 then bad "D3 memory form"
                  else if regF /= 4 && regF /= 5 && regF /= 7 then bad "D3 group"
                  else do
                    cl <- getReg cpu 1
                    let dst = fromIntegral rmF + (if bb then 8 else 0)
                        ripNext = rip + fromIntegral rx + 2
                        c = fromIntegral (cl .&. 63) :: Int
                    a <- getReg cpu dst
                    if c == 0
                      then do
                        setRip cpu ripNext
                        return ExecNext
                      else do
                        let trio = case regF of
                              4 ->
                                let rs4 = a `shiftL` c
                                    cf4 = testBit a (64 - c)
                                 in (rs4, cf4, if c == 1 then testBit rs4 63 /= cf4 else False)
                              5 ->
                                (a `shiftR` c, testBit a (c - 1),
                                  if c == 1 then testBit a 63 else False)
                              _ ->
                                (fromIntegral (shiftR (fromIntegral a :: Int64) c) :: Word64,
                                  testBit a (c - 1), False)
                            (res, cfS, of_) = trio
                        setReg cpu dst res
                        putArith cpu res cfS of_
                        setRip cpu ripNext
                        return ExecNext
              0xF7 ->
                if not w then bad "F7 group without REX.W"
                else do
                  mb <- atB xs 1
                  let (md, regF, rmF) = splitRm mb
                  if md /= 3 then bad "F7 memory form"
                  else do
                    let dst = fromIntegral rmF + (if bb then 8 else 0)
                        ripNext = rip + fromIntegral rx + 2
                    a <- getReg cpu dst
                    case regF of
                      3 -> do
                        let res = 0 - a
                        setReg cpu dst res
                        putArith cpu res (a /= 0) (a == 0x8000000000000000)
                        setRip cpu ripNext
                        return ExecNext
                      6 -> doDivUnsigned dst ripNext
                      7 -> doDivSigned dst ripNext
                      _ -> bad "F7 group"
              0x99 ->
                if not w then bad "cqo without REX.W"
                else do
                  a <- getReg cpu 0
                  setReg cpu 2 (if testBit a 63 then complement 0 else 0)
                  setRip cpu (rip + fromIntegral rx + 1)
                  return ExecNext
              0xE9 -> do
                d <- atU32s xs 1
                let ripNext = rip + fromIntegral rx + 5
                setRip cpu (ripNext + d)
                return ExecNext
              0xEB -> do
                d <- atB xs 1
                let ripNext = rip + fromIntegral rx + 2
                setRip cpu (ripNext + sx8 d)
                return ExecNext
              0xE8 -> do
                d <- atU32s xs 1
                let ripNext = rip + fromIntegral rx + 5
                rsp <- getReg cpu 4
                writeU64m mem (rsp - 8) ripNext
                setReg cpu 4 (rsp - 8)
                setRip cpu (ripNext + d)
                return ExecNext
              0xFF -> do
                mb <- atB xs 1
                let (md, regF, rmF) = splitRm mb
                if regF /= 2 then bad "FF group"
                else case md of
                  3 -> do
                    tgt <- getReg cpu (fromIntegral rmF + (if bb then 8 else 0))
                    doCall tgt (rip + fromIntegral rx + 2)
                  0 | rmF == 5 -> do
                    d <- atU32s xs 2
                    let ripNext = rip + fromIntegral rx + 6
                    tgt <- readU64m mem (ripNext + d)
                    doCall tgt ripNext
                  0 | rmF == 4 -> do
                    eap <- eaOf (drop 1 xs) x bb md rmF
                    case eap of
                      (EARipRel _, _) -> bad "RIP-relative indirect call"
                      (EADirect a, pos) -> do
                        let ripNext = rip + fromIntegral rx + 1 + fromIntegral pos
                        tgt <- readU64m mem a
                        doCall tgt ripNext
                  _ -> bad "FF form"
              0xC3 -> do
                rsp <- getReg cpu 4
                tgt <- readU64m mem rsp
                setReg cpu 4 (rsp + 8)
                if tgt == 0
                  then simFail ("sim: ret to zero (entry frame has no return address) at RIP 0x" ++ hex64 rip)
                  else do
                    setRip cpu tgt
                    return ExecNext
              _ -> bad ("opcode 0x" ++ hex8 op)
      where
        done2 :: SimIO ExecOut
        done2 = do
          setRip cpu (rip + fromIntegral rx + 2)
          return ExecNext

        fin :: Word64 -> SimIO ExecOut
        fin rn = do
          setRip cpu rn
          return ExecNext

        aluRR :: Word8 -> SimIO ExecOut
        aluRR opc =
          if not w then bad "ALU without REX.W"
          else do
            mb <- atB xs 1
            let (md, regF, rmF) = splitRm mb
            if md /= 3 then bad "ALU memory form"
            else do
              let dst = fromIntegral rmF + (if bb then 8 else 0)
                  src = fromIntegral regF + (if r then 8 else 0)
              a <- getReg cpu dst
              bval <- getReg cpu src
              case opc of
                0x01 -> do
                  let (res, cf, of_) = addC a bval
                  setReg cpu dst res
                  putArith cpu res cf of_
                  done2
                0x29 -> do
                  let (res, cf, of_) = subC a bval
                  setReg cpu dst res
                  putArith cpu res cf of_
                  done2
                0x39 -> do
                  let (res, cf, of_) = subC a bval
                  putArith cpu res cf of_
                  done2
                0x85 -> do
                  putLogic cpu (a .&. bval)
                  done2
                0x31 -> do
                  let res = a `xor` bval
                  setReg cpu dst res
                  putLogic cpu res
                  done2
                0x21 -> do
                  let res = a .&. bval
                  setReg cpu dst res
                  putLogic cpu res
                  done2
                0x09 -> do
                  let res = a .|. bval
                  setReg cpu dst res
                  putLogic cpu res
                  done2
                _ -> bad "ALU group"

        aluImm :: Int -> Word8 -> Word64 -> Int -> SimIO ExecOut
        aluImm dst digit imm len = do
          a <- getReg cpu dst
          let ripNext = rip + fromIntegral len
          case digit of
            0 -> do
              let (res, cf, of_) = addC a imm
              setReg cpu dst res
              putArith cpu res cf of_
              fin ripNext
            1 -> do
              let res = a .|. imm
              setReg cpu dst res
              putLogic cpu res
              fin ripNext
            4 -> do
              let res = a .&. imm
              setReg cpu dst res
              putLogic cpu res
              fin ripNext
            5 -> do
              let (res, cf, of_) = subC a imm
              setReg cpu dst res
              putArith cpu res cf of_
              fin ripNext
            6 -> do
              let res = a `xor` imm
              setReg cpu dst res
              putLogic cpu res
              fin ripNext
            7 -> do
              let (res, cf, of_) = subC a imm
              putArith cpu res cf of_
              fin ripNext
            _ -> bad "81 group"

        doCall :: Word64 -> Word64 -> SimIO ExecOut
        doCall tgt ripNext = do
          rsp <- getReg cpu 4
          writeU64m mem (rsp - 8) ripNext
          setReg cpu 4 (rsp - 8)
          setRip cpu tgt
          return ExecNext

        doDivUnsigned :: Int -> Word64 -> SimIO ExecOut
        doDivUnsigned dst ripNext = do
          d <- getReg cpu dst
          if d == 0 then simFail "sim: divide error"
          else do
            hi <- getReg cpu 2
            lo <- getReg cpu 0
            let n = toInteger hi * 18446744073709551616 + toInteger lo
                qr = n `divMod` toInteger d
                (q, rr) = qr
            if q > toInteger (maxBound :: Word64)
              then simFail "sim: divide error"
              else do
                setReg cpu 0 (fromInteger q)
                setReg cpu 2 (fromInteger rr)
                setRip cpu ripNext
                return ExecNext

        doDivSigned :: Int -> Word64 -> SimIO ExecOut
        doDivSigned dst ripNext = do
          d <- getReg cpu dst
          if d == 0 then simFail "sim: divide error"
          else do
            hi <- getReg cpu 2
            lo <- getReg cpu 0
            let raw128 = toInteger hi * 18446744073709551616 + toInteger lo
                num = if testBit hi 63 then raw128 - 340282366920938463463374607431768211456 else raw128
                di = toInteger (fromIntegral d :: Int64)
                (q, rr) = num `quotRem` di
            if q < (-9223372036854775808) || q > 9223372036854775807
              then simFail "sim: divide error"
              else do
                setReg cpu 0 (fromInteger q)
                setReg cpu 2 (fromInteger rr)
                setRip cpu ripNext
                return ExecNext

        doSyscall :: Word64 -> SimIO ExecOut
        doSyscall ripNext = do
          num <- getReg cpu 0
          case num of
            1 -> do
              fd <- getReg cpu 7
              n <- getReg cpu 2
              buf <- getReg cpu 6
              if fd == 1
                then do
                  if n /= 0
                    then do
                      bytes <- readGuestBytes mem buf n
                      simLift (modifyIORef (scChunks cpu) (bytes :))
                    else return ()
                  setReg cpu 0 n
                  clobber
                else if fd == 2
                  then do
                    setReg cpu 0 n
                    clobber
                  else simFail ("sim: unsupported write fd " ++ show fd)
            60 -> do
              code <- getReg cpu 7
              return (ExecHalt (code .&. 0xFF))
            9 -> do
              rdi <- getReg cpu 7
              rsi <- getReg cpu 6
              rdx <- getReg cpu 2
              r10 <- getReg cpu 10
              r8 <- getReg cpu 8
              r9 <- getReg cpu 9
              if rdi /= 0 || rsi == 0 || rsi > mmapUsableC || rdx /= 3
                   || r10 /= 0x22 || r8 /= 0xFFFFFFFFFFFFFFFF || r9 /= 0
                then simFail "sim: unsupported mmap args"
                else do
                  nxt <- simLift (readIORef (scMmapNext cpu))
                  let aligned = (nxt + 4095) .&. complement 4095
                      lenA = (rsi + 4095) .&. complement 4095
                      endA = aligned + lenA
                  if endA < aligned || endA - mmapBaseC > mmapPoolC
                    then simFail "sim: mmap out of memory"
                    else do
                      simLift (writeIORef (scMmapNext cpu) endA)
                      setReg cpu 0 aligned
                      clobber
            _ -> simFail ("sim: unsupported syscall " ++ show num)
          where
            clobber :: SimIO ExecOut
            clobber = do
              setReg cpu 1 ripNext
              fl <- simLift (readIORef (scFlags cpu))
              setReg cpu 11 fl
              setRip cpu ripNext
              return ExecNext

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

runLoop :: SimMem -> SimCpu -> Word64 -> Word64 -> Int -> Int -> SimIO SimResult
runLoop mem cpu textOff textSize fuel steps
  | steps >= fuel = simFail "sim: out of fuel"
  | otherwise = do
      rip <- simLift (readIORef (scRip cpu))
      if rip == 0
        then simFail "sim: RIP is zero"
        else do
          out <- execOne mem cpu textOff textSize rip
          case out of
            ExecHalt code -> do
              chunks <- simLift (readIORef (scChunks cpu))
              return (SimResult code (B.concat (reverse chunks)) (steps + 1))
            ExecNext -> runLoop mem cpu textOff textSize fuel (steps + 1)

-- | Load the given ELF64 bytes with the given slide added to every guest
-- VMA, then execute from @e_entry + slide@ with the given instruction
-- fuel budget. Returns the exit code and captured stdout on @exit(2)@.
--
-- Note [B3 Multi-Arch NCG Perf]
-- Single-pass O(N log N) multi-arch NCG emission: every simulator in
-- this slice replaces quadratic @(++)@\/'nub'\/'elem' scans and repeated
-- chunk copying with strict 'Map'\/'Set' single-pass folds. Here the
-- three section-name probes go through 'sectIndex', a single strict
-- index build with first-occurrence wins (the exact 'lookup' semantics)
-- and O(log N) probes, instead of three linear scans per image.
--
-- Totality (INV-QUAL-004, w247): 'sectIndex' is explicit strict tail
-- recursion (the accumulator forced at every step, first occurrence
-- wins, exactly the retired strict left-fold semantics), and
-- 'x86SpanBoundsB3' below takes both image extrema in one strict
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
x86SpanBoundsB3 :: [(Integer, Integer)] -> (Integer, Integer)
x86SpanBoundsB3 [] = (0, 0)
x86SpanBoundsB3 ((s, e) : rest) = goSpanB3 s e rest
  where
    goSpanB3 mn mx [] = (mn, mx)
    goSpanB3 mn mx ((s', e') : rs) =
      let mn' = min mn s'
          mx' = max mx e'
      in mn' `seq` mx' `seq` goSpanB3 mn' mx' rs

runX86ImageIO :: B.ByteString -> Word64 -> Int -> IO (Either String SimResult)
runX86ImageIO bs slide fuel = runSimIO $ do
  eh <- hoistE (parseHeader bs)
  let fileLen = eLen bs
  hoistE (checkRange fileLen (toInteger (ehPhoff eh)) (toInteger (ehPhnum eh) * 56) "ELF program headers")
  hoistE (checkRange fileLen (toInteger (ehShoff eh)) (toInteger (ehShnum eh) * 64) "ELF section headers")
  phdrs <- hoistE (mapM (parseProgAt bs (ehPhoff eh)) (idxs (ehPhnum eh)))
  let loads = filter (\p -> phType p == 1) phdrs
  if null loads then simFail "sim: no PT_LOAD segments" else return ()
  spans <- mapM (loadSpan slide fileLen) loads
  let (minStartI, maxEndI) = x86SpanBoundsB3 spans
      imageLenI = maxEndI - minStartI
  if imageLenI > imageSpanCapI then simFail "sim: image span too large" else return ()
  let minGuest = fromInteger minStartI :: Word64
      imageLen = fromInteger imageLenI :: Int
  secs <- hoistE (mapM (parseSectAt bs (ehShoff eh)) (idxs (ehShnum eh)))
  if ehShstrndx eh >= ehShnum eh then simFail "sim: bad e_shstrndx" else return ()
  -- Total: the bounds check above plus the 'drop' pattern keep section
  -- selection total with no partial list indexing.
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
  case Map.lookup ".got" secIdx of
    Nothing -> simFail "sim: missing .got section"
    Just _ -> return ()
  let textPair = case Map.lookup ".text" secIdx of
        Nothing -> (0, 0)
        Just s -> (shOffI s, shSizeI s)
      (textOff, textSize) = textPair
      relaSize = shSizeI relaSec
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
  regs <- simLift (newArray (0, 15) 0 :: IO (IOUArray Int Word64))
  xmm <- simLift (newArray (0, 15) 0 :: IO (IOUArray Int Word64))
  ripR <- simLift (newIORef entry)
  flR <- simLift (newIORef 0)
  mmR <- simLift (newIORef mmapBaseC)
  chR <- simLift (newIORef [])
  let cpu = SimCpu regs xmm ripR flR mmR chR
  simLift (writeArray regs 4 (stackTopC - 8))
  runLoop mem cpu textOff textSize fuel 0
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
      if lo /= 8
        then simFail ("sim: unsupported rela type " ++ show lo)
        else if hi /= 0
          then simFail "sim: RELATIVE rela with nonzero symbol"
          else do
            let tI = toInteger ro + toInteger sl
                vI = toInteger ra + toInteger sl
            if tI > toInteger (maxBound :: Word64) || vI > toInteger (maxBound :: Word64)
              then simFail "sim: rela address overflow"
              else writeU64m mem (fromInteger tI) (fromInteger vI)
