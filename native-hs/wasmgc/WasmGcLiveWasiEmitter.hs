-- SPDX-License-Identifier: Apache-2.0
-- | WASI Preview 1 live-benchmark module emitter.
--
-- Builds complete standalone @.wasm@ binaries (one per 'LiveKernel')
-- importing @wasi_snapshot_preview1.fd_write@ and @clock_time_get@,
-- plus the @(lib.wasm, app.wasm)@ multi-module pair. Every kernel
-- mirrors its native oracle's 'Int64' wrap-around semantics exactly.
module WasmGcLiveWasiEmitter
  ( LiveKernel (..)
  , liveKernelProgramName
  , liveProgram
  , multiModulePair
  , wasiImportsOk
  , hasReturnCall
  , memoryExported
  , memIovsPtr
  , memNwrittenPtr
  , memClockPtr
  , memBufPtr
  , memArrayBase
  , benchBlocks
  , benchWarmup
  , blk
  , lop
  , eif
  , mkLoc
  , assemble
  , blkB3
  , lopB3
  , eifB3
  , mkLocB3
  , assembleB3
  , stdMod
  , stdModB3
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32)
import qualified WasmGcLeb128 as L

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy framers ('blk', 'lop', 'eif', 'mkLoc', 'assemble') thread
-- (@++@) through opcode bytes, type vectors and code sections, copying
-- each prefix once per operand (O(N^2) over large kernels). The B3
-- twins ('blkB3', 'lopB3', 'eifB3', 'mkLocB3', 'assembleB3') emit one
-- 'BB.Builder' per fragment in a single left-to-right pass and render
-- once, so framing costs O(N). Emitted bytes are identical to the
-- legacy framers (See Note [B3 WasmGC Runner Perf]).
--
-- Remainder (rem-b3): 'stdModB3' frames a whole standard module
-- through 'assembleB3' (byte-identical to 'stdMod'), and the code
-- section of 'assembleB3' no longer threads (@++@) through the
-- locals/body/tail fragment — each function body renders through one
-- 'BB.Builder' ('codeB3') with 'L.encodeVec' still supplying the
-- exact length prefix and overflow refusal, so section framing is a
-- single left-to-right pass.

-- | The 31 live kernels.
data LiveKernel
  = LKCollatz
  | LKFib
  | LKTak
  | LKNQueens
  | LKRbTree
  | LKTailSum
  | LKIntTailSum
  | LKFusion
  | LKOpaquePap
  | LKThunkSieve
  | LKWordDirect
  | LKWordWrapper
  | LKCarryOverflow
  | LKDivMod
  | LKByteEq
  | LKByteFirstDiff
  | LKByteLastDiff
  | LKByteCopy
  | LKAddrScan
  | LKNofibTak
  | LKFibHeaps
  | LKQueens
  | LKNPrimes
  | LKWheelSieve
  | LKBernoulli
  | LKDigitsE
  | LKIntegrate
  | LKRfib
  | LKExp3_8
  | LKAckermann
  | LKX2n1
  | LKBignumArith
  | LKBignumShow
  | LKBignumSentinel
  | LKByteBuilder
  | LKAtomicCas
  | LKExcSync
  | LKExcAsync
  | LKExcCancel
  | LKFfiUnsafe
  | LKFfiSafe
  | LKFfiCallback
  | LKFfiFinalize
  | LKMvarPing
  | LKStmBank
  | LKThreadEnum
  | LKThreadRing
  | LKCompileGraph
  | LKJson
  | LKHelloBackend
  | LKHelloComposite
  deriving (Eq, Show, Enum, Bounded)

-- | Canonical live program name for each kernel.
liveKernelProgramName :: LiveKernel -> String
liveKernelProgramName LKCollatz = "collatz:default"
liveKernelProgramName LKFib = "fib:default"
liveKernelProgramName LKTak = "tak:default"
liveKernelProgramName LKNQueens = "nqueens:default"
liveKernelProgramName LKRbTree = "rb-tree-map:default"
liveKernelProgramName LKTailSum = "tail-sum:int64"
liveKernelProgramName LKIntTailSum = "tail-sum:integer-tail"
liveKernelProgramName LKFusion = "higher-order-pap:fusion"
liveKernelProgramName LKOpaquePap = "higher-order-pap:opaque-pap"
liveKernelProgramName LKThunkSieve = "thunk-sieve:default"
liveKernelProgramName LKWordDirect = "word-bitops:direct"
liveKernelProgramName LKWordWrapper = "word-bitops:wrapper"
liveKernelProgramName LKCarryOverflow = "carry-overflow:default"
liveKernelProgramName LKDivMod = "integer-divmod:default"
liveKernelProgramName LKByteEq = "bytearray-compare-copy:eq"
liveKernelProgramName LKByteFirstDiff = "bytearray-compare-copy:first-diff"
liveKernelProgramName LKByteLastDiff = "bytearray-compare-copy:last-diff"
liveKernelProgramName LKByteCopy = "bytearray-compare-copy:copy"
liveKernelProgramName LKAddrScan = "addr-scan-copy:default"
liveKernelProgramName LKNofibTak = "nofib:tak"
liveKernelProgramName LKFibHeaps = "nofib:fibheaps"
liveKernelProgramName LKQueens = "nofib:queens"
liveKernelProgramName LKNPrimes = "nofib:primes"
liveKernelProgramName LKWheelSieve = "nofib:wheel-sieve1"
liveKernelProgramName LKBernoulli = "nofib:bernoulli"
liveKernelProgramName LKDigitsE = "nofib:digits-of-e1"
liveKernelProgramName LKIntegrate = "nofib:integrate"
liveKernelProgramName LKRfib = "nofib:rfib"
liveKernelProgramName LKExp3_8 = "nofib:exp3_8"
liveKernelProgramName LKAckermann = "nofib:ackermann"
liveKernelProgramName LKX2n1 = "nofib:x2n1"
liveKernelProgramName LKBignumArith = "bignum-arith-show:arith"
liveKernelProgramName LKBignumShow = "bignum-arith-show:show"
liveKernelProgramName LKBignumSentinel = "bignum-arith-show:sentinel-t22671"
liveKernelProgramName LKByteBuilder = "bytestring-builder-binary:default"
liveKernelProgramName LKAtomicCas = "atomic-primops-cas:default"
liveKernelProgramName LKExcSync = "exception-catch-unwind:sync"
liveKernelProgramName LKExcAsync = "exception-catch-unwind:async"
liveKernelProgramName LKExcCancel = "exception-catch-unwind:cancel-O0"
liveKernelProgramName LKFfiUnsafe = "ffi-downcall-upcall:unsafe-downcall"
liveKernelProgramName LKFfiSafe = "ffi-downcall-upcall:safe-downcall"
liveKernelProgramName LKFfiCallback = "ffi-downcall-upcall:callback"
liveKernelProgramName LKFfiFinalize = "ffi-downcall-upcall:foreignptr-finalize"
liveKernelProgramName LKMvarPing = "mvar-pingpong:default"
liveKernelProgramName LKStmBank = "stm-contended-bank:default"
liveKernelProgramName LKThreadEnum = "thread-enumerate:default"
liveKernelProgramName LKThreadRing = "thread-ring:default"
liveKernelProgramName LKCompileGraph = "compile-module-graph:default"
liveKernelProgramName LKJson = "json-parse-render:default"
liveKernelProgramName LKHelloBackend = "self-compile-hello:backend"
liveKernelProgramName LKHelloComposite = "self-compile-hello:source_composite"

-- | Fixed memory layout (also exported for the integrator).
memIovsPtr, memNwrittenPtr, memClockPtr, memBufPtr, memArrayBase :: Word32
memIovsPtr = 0x1000
memNwrittenPtr = 0x1010
memClockPtr = 0x1020
memBufPtr = 0x1100
memArrayBase = 0x10000

-- | Timed blocks per run and untimed warmup iterations.
benchBlocks :: Int
benchBlocks = 5

benchWarmup :: Int
benchWarmup = 3

-- Internal address mirrors.
aIovs, aNw, aClk, aTm, aBuf, aArr :: Integer
aIovs = fromIntegral memIovsPtr
aNw = fromIntegral memNwrittenPtr
aClk = fromIntegral memClockPtr
aTm = 0x1040
aBuf = fromIntegral memBufPtr
aArr = fromIntegral memArrayBase

aSpc, aNl, aHdr :: Integer
aSpc = 0x1140
aNl = 0x1141
-- RB/pairing-heap node arena grows 2000 x 24 bytes up from memArrayBase
-- (ends at 0x1BB80); the header sentinel must live clear of it.
aHdr = 0x1C000

-- | Raw opcode bytes.
type W = [Word8]

u :: Integer -> W
u n = L.encodeU32 (fromIntegral n :: Word32)

c32 :: Integer -> W
c32 n = 0x41 : L.encodeS32 (fromIntegral n :: Int32)

c64 :: Integer -> W
c64 n = 0x42 : L.encodeS64 (fromIntegral n :: Int64)

g, st, te :: Integer -> W
g i = 0x20 : u i
st i = 0x21 : u i
te i = 0x22 : u i

cal, rcall, br, bri :: Integer -> W
cal f = 0x10 : u f
rcall f = 0x12 : u f
br d = 0x0C : u d
bri d = 0x0D : u d

ci :: Integer -> Integer -> W
ci t tbl = [0x11] ++ u t ++ u tbl

ld32, st32, ld64, st64, ld8u, st8 :: Integer -> W
ld32 o = 0x28 : 0x02 : u o
st32 o = 0x36 : 0x02 : u o
ld64 o = 0x29 : 0x03 : u o
st64 o = 0x37 : 0x03 : u o
ld8u o = 0x2D : 0x00 : u o
st8 o = 0x3A : 0x00 : u o

-- | WasmGC array instructions (0xFB prefix) over an @(array (mut i8))@
-- heap type carried as a type-section index. Sub-opcodes follow the
-- repo's 'WasmGcAst' table (@new_default=0x07@, @get_u=0x0D@,
-- @set=0x0E@, @copy=0x11@), validated live against wasmtime 47.
arrNewDef, arrSet, arrGetU :: Integer -> W
arrNewDef t = [0xFB, 0x07] ++ u t
arrSet t = [0xFB, 0x0E] ++ u t
arrGetU t = [0xFB, 0x0D] ++ u t

arrCopy :: Integer -> Integer -> W
arrCopy dt st_ = [0xFB, 0x11] ++ u dt ++ u st_

blk, lop :: W -> [W] -> W
blk bt bs = [0x02] ++ bt ++ concat bs ++ [0x0B]
lop bt bs = [0x03] ++ bt ++ concat bs ++ [0x0B]

eif :: W -> [W] -> [W] -> W
eif bt t e = [0x04] ++ bt ++ concat t ++ (if null e then [0x0B] else [0x05] ++ concat e ++ [0x0B])

btV, bt32, bt64 :: W
btV = [0x40]
bt32 = [0x7F]
bt64 = [0x7E]

-- Functypes: fd_write, clock_time_get, write, printi64, kernels, misc.
tFd, tClk, tWr, tPr, tK1, tK2, tV :: W
tFd = [0x60, 4, 0x7F, 0x7F, 0x7F, 0x7F, 1, 0x7F]
tClk = [0x60, 3, 0x7F, 0x7E, 0x7F, 1, 0x7F]
tWr = [0x60, 2, 0x7F, 0x7F, 0]
tPr = [0x60, 1, 0x7E, 0]
tK1 = [0x60, 0, 1, 0x7E]
tK2 = [0x60, 0, 2, 0x7E, 0x7E]
tV = [0x60, 0, 0]

tH1, tH2, tH3 :: W
tH1 = [0x60, 1, 0x7E, 1, 0x7E]
tH2 = [0x60, 2, 0x7E, 0x7E, 1, 0x7E]
tH3 = [0x60, 3, 0x7E, 0x7E, 0x7E, 1, 0x7E]

tQ, tWalk, tPair, tMeld, tMrg, tReo, tRot :: W
tQ = [0x60, 1, 0x7F, 1, 0x7E]
tWalk = [0x60, 1, 0x7F, 2, 0x7E, 0x7E]
tPair = [0x60, 0, 2, 0x7E, 0x7E]
tMeld = [0x60, 2, 0x7F, 0x7F, 1, 0x7F]
tMrg = [0x60, 1, 0x7F, 1, 0x7F]
tReo = [0x60, 4, 0x7E, 0x7F, 0x7F, 0x7F, 2, 0x7F, 0x7F]
tRot = [0x60, 1, 0x7F, 1, 0x7F]

-- | @(array (mut i8))@ composite heap type for the chunked byte-builder
-- output buffers.
tArrI8 :: W
tArrI8 = [0x5E, 0x78, 0x01]

sec :: Word8 -> W -> W
sec i p = i : L.encodeVec p

mkLoc :: [Word8] -> W
mkLoc ts = u (toInteger (length groups)) ++ concatMap (\(n, t) -> n : t) groups
 where
  -- One entry per local, except a 0x63 byte which opens a two-byte
  -- nullable concrete reference type with the following index byte
  -- (e.g. @0x63 0x05@ for @(ref null 5)@); no existing kernel uses
  -- 0x63, so their encodings are byte-identical to before.
  groups :: [(Word8, [Word8])]
  groups = map (\t -> (1, t)) (split ts)
  split :: [Word8] -> [[Word8]]
  split [] = []
  split (0x63 : i : rest) = [0x63, i] : split rest
  split (t : rest) = [t] : split rest

-- | Assemble sections in ascending order. Functions: write=2, print=3,
-- kernel=4, helpers=5.., _start last. Memory min=max=2, exported as
-- "memory"; _start exported with no start section (See Note [No start
-- section in WasmGC WASI commands]).
--
-- Note [No start section in WasmGC WASI commands]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- WASI command hosts (@wasmtime run@, @node --experimental-wasi@) invoke
-- the exported @_start@ function after instantiation. A start section
-- naming the same function runs it once more at instantiation, so a
-- module carrying both executes its benchmark twice: doubled wall time
-- and twelve stdout lines where the six-line protocol
-- ('WasmGcLiveBenchCorpus') promises six. The canonical command shape
-- is therefore the @_start@ export alone; every 'assemble' family
-- member and 'multiModulePair' omits section 8.
assemble :: [W] -> [(Int, [Word8], W)] -> Bool -> Integer -> BS.ByteString
assemble tys fns hasTab eFunc = BS.pack (magic ++ s1 ++ s2 ++ s3 ++ s4 ++ s5 ++ s7 ++ s9 ++ s10)
 where
  magic = [0, 0x61, 0x73, 0x6D, 1, 0, 0, 0]
  s1 = sec 1 (u (toInteger (length tys)) ++ concat tys)
  s2 = sec 2 (u 2 ++ impW 0 ++ impW 1)
  impW :: Integer -> W
  impW 0 = L.encodeName "wasi_snapshot_preview1" ++ L.encodeName "fd_write" ++ [0] ++ u 0
  impW _ = L.encodeName "wasi_snapshot_preview1" ++ L.encodeName "clock_time_get" ++ [0] ++ u 1
  s3 = sec 3 (u (toInteger (length fns)) ++ concatMap (\(t, _, _) -> u (toInteger t)) fns)
  s4 = if hasTab then sec 4 [1, 0x70, 1, 1, 1] else []
  s5 = sec 5 (u 1 ++ [1] ++ u 2 ++ u 2)
  startI = 2 + length fns - 1
  s7 = sec 7 (u 2 ++ L.encodeName "memory" ++ [2] ++ u 0 ++ L.encodeName "_start" ++ [0] ++ u (toInteger startI))
  s9 = if hasTab then sec 9 ([1, 0, 0x41, 0, 0x0B, 1] ++ u eFunc) else []
  s10 = sec 10 (u (toInteger (length fns)) ++ concatMap (\(_, l, c) -> L.encodeVec (mkLoc l ++ c ++ [0x0B])) fns)

-- ---------------------------------------------------------------------------
-- B3 single-pass Builder framers (See Note [B3 WasmGC Runner Perf]).
-- ---------------------------------------------------------------------------

-- | Render one 'W' fragment list once.
renderWB3 :: BB.Builder -> W
renderWB3 = BL.unpack . BB.toLazyByteString

-- | B3 twin of 'blk': byte-identical, single Builder pass.
blkB3 :: W -> [W] -> W
blkB3 bt bs = renderWB3 (BB.word8 0x02 <> foldMap BB.word8 bt <> foldMap (foldMap BB.word8) bs <> BB.word8 0x0B)

-- | B3 twin of 'lop': byte-identical, single Builder pass.
lopB3 :: W -> [W] -> W
lopB3 bt bs = renderWB3 (BB.word8 0x03 <> foldMap BB.word8 bt <> foldMap (foldMap BB.word8) bs <> BB.word8 0x0B)

-- | B3 twin of 'eif': byte-identical, single Builder pass.
eifB3 :: W -> [W] -> [W] -> W
eifB3 bt t e =
  renderWB3
    ( BB.word8 0x04 <> foldMap BB.word8 bt <> foldMap (foldMap BB.word8) t
        <> (if null e then BB.word8 0x0B else BB.word8 0x05 <> foldMap (foldMap BB.word8) e <> BB.word8 0x0B)
    )

-- | B3 twin of 'mkLoc': single-pass grouping (no per-local @[t]@
-- singletons re-scanned), byte-identical output.
mkLocB3 :: [Word8] -> W
mkLocB3 ts = renderWB3 (foldMap BB.word8 (u (toInteger (length groups))) <> foldMap grp groups)
  where
    groups :: [(Word8, [Word8])]
    groups = go ts
    go :: [Word8] -> [(Word8, [Word8])]
    go [] = []
    go (0x63 : i : rest) = (1, [0x63, i]) : go rest
    go (t : rest) = (1, [t]) : go rest
    grp :: (Word8, [Word8]) -> BB.Builder
    grp (n, t) = BB.word8 n <> foldMap BB.word8 t

-- | B3 twin of 'assemble': identical bytes via one Builder render.
assembleB3 :: [W] -> [(Int, [Word8], W)] -> Bool -> Integer -> BS.ByteString
assembleB3 tys fns hasTab eFunc = BL.toStrict (BB.toLazyByteString out)
  where
    out :: BB.Builder
    out =
      foldMap BB.word8 magic <> s1 <> s2 <> s3 <> s4 <> s5 <> s7 <> s9 <> s10
    magic :: W
    magic = [0, 0x61, 0x73, 0x6D, 1, 0, 0, 0]
    secB :: Word8 -> BB.Builder -> BB.Builder
    secB i p = BB.word8 i <> foldMap BB.word8 (L.encodeVec (renderWB3 p))
    w :: W -> BB.Builder
    w = foldMap BB.word8
    s1 = secB 1 (w (u (toInteger (length tys))) <> foldMap w tys)
    s2 = secB 2 (w (u 2) <> w impW0 <> w impW1)
    impW0 = L.encodeName "wasi_snapshot_preview1" ++ L.encodeName "fd_write" ++ [0] ++ u 0
    impW1 = L.encodeName "wasi_snapshot_preview1" ++ L.encodeName "clock_time_get" ++ [0] ++ u 1
    s3 = secB 3 (w (u (toInteger (length fns))) <> foldMap (\(t, _, _) -> w (u (toInteger t))) fns)
    s4 = if hasTab then secB 4 (w [1, 0x70, 1, 1, 1]) else mempty
    s5 = secB 5 (w (u 1 ++ [1] ++ u 2 ++ u 2))
    startI = 2 + length fns - 1
    s7 = secB 7 (w (u 2) <> w (L.encodeName "memory") <> w [2] <> w (u 0) <> w (L.encodeName "_start") <> w ([0] ++ u (toInteger startI)))
    s9 = if hasTab then secB 9 (w ([1, 0, 0x41, 0, 0x0B, 1] ++ u eFunc)) else mempty
    s10 = secB 10 (w (u (toInteger (length fns))) <> foldMap codeB3 fns)
    -- | One function body framed in a single 'BB.Builder' pass:
    -- locals, code and end marker with the exact 'L.encodeVec'
    -- length prefix (and its overflow refusal) of the legacy path.
    codeB3 :: (Int, [Word8], W) -> BB.Builder
    codeB3 (_, l, c) = foldMap BB.word8 (L.encodeVec body)
      where
        body :: W
        body = renderWB3 (foldMap BB.word8 (mkLocB3 l) <> foldMap BB.word8 c <> BB.word8 0x0B)

-- | @write(ptr,len)@: single fd_write(1,...) call, errno dropped.
wWrite :: Integer -> W
wWrite fdI =
  c32 aIovs ++ g 0 ++ st32 0
    ++ c32 (aIovs + 4) ++ g 1 ++ st32 0
    ++ c32 1 ++ c32 aIovs ++ c32 1 ++ c32 aNw ++ cal fdI ++ [0x1A]

-- | @printi64(v)@: signed decimal to buf, one fd_write. Param 0;
-- locals 1=vv(i64), 2=p(i32), 3=tmp(i64).
wPrint :: Integer -> W
wPrint wrI =
  g 0 ++ st 1
    ++ g 1 ++ c64 0 ++ [0x53] ++ eif btV
      [ c32 (aBuf + 32) ++ c32 45 ++ st8 0
          ++ c32 (aBuf + 32) ++ c32 1 ++ cal wrI
          ++ c64 0 ++ g 1 ++ [0x7D] ++ st 1
      ]
      []
    ++ c32 (aBuf + 32) ++ st 2
    ++ g 1 ++ [0x50] ++ eif btV
      [ c32 (aBuf + 31) ++ st 2
          ++ c32 (aBuf + 31) ++ c32 48 ++ st8 0
      ]
      [ lop btV
          [ g 2 ++ c32 1 ++ [0x6B] ++ te 2
              ++ g 1 ++ c64 10 ++ [0x82] ++ c64 48 ++ [0x7C] ++ [0xA7] ++ st8 0
              ++ g 1 ++ c64 10 ++ [0x80] ++ st 1
              ++ g 1 ++ c64 0 ++ [0x52] ++ bri 0
          ]
      ]
    ++ g 2 ++ c32 (aBuf + 32) ++ g 2 ++ [0x6B] ++ cal wrI

-- Clock read + load helpers for _start.
clkCall, clkGet :: W
clkCall = c32 1 ++ c64 0 ++ c32 aClk ++ cal 1 ++ [0x1A]
clkGet = c32 aClk ++ [0x29, 0x03, 0x00]

spW, nlW :: W
spW = c32 aSpc ++ c32 1 ++ cal 2
nlW = c32 aNl ++ c32 1 ++ cal 2

-- | _start: warmup, 5 timed blocks, trap guard, result + timing lines.
-- Locals: 0=chk(i64), 1=t0(i64), 2=i(i32), 3=r0(i64)[, 4=r1(i64)].
-- @pre@ pushes kernel arguments (usually empty; entry pair for the
-- two return_call tail-sum kernels whose kernel takes (i64,i64)).
mkStart :: Int -> W -> W
mkStart ar pre =
  c32 aSpc ++ c32 32 ++ st8 0 ++ c32 aNl ++ c32 10 ++ st8 0
    ++ concat (replicate benchWarmup warmCall)
    ++ c32 0 ++ st 2
    ++ blk btV [lop btV [iter ++ g 2 ++ c32 1 ++ [0x6A] ++ te 2 ++ c32 (toInteger benchBlocks) ++ [0x48] ++ bri 0]]
    ++ g 0 ++ c64 0x5A5A5A5A5A5A5A5A ++ [0x51] ++ eif btV [[0x00]] []
    ++ resPrints
    ++ concatMap tPrAt [0 .. 4]
 where
  addRes = if ar == 2 then [0x7C, 0x7C] else [0x7C]
  warmCall = g 0 ++ pre ++ cal 4 ++ addRes ++ st 0
  timedCall =
    if ar == 2
      then g 0 ++ pre ++ cal 4 ++ st 4 ++ te 3 ++ [0x7C] ++ g 4 ++ [0x7C] ++ st 0
      else g 0 ++ pre ++ cal 4 ++ te 3 ++ [0x7C] ++ st 0
  addrPush = g 2 ++ c32 8 ++ [0x6C] ++ c32 aTm ++ [0x6A]
  iter = clkCall ++ clkGet ++ st 1 ++ timedCall ++ clkCall ++ addrPush ++ clkGet ++ g 1 ++ [0x7D] ++ st64 0
  resPrints =
    if ar == 2
      then g 3 ++ cal 3 ++ spW ++ g 4 ++ cal 3 ++ nlW
      else g 3 ++ cal 3 ++ nlW
  tPrAt k = c32 (aTm + 8 * k) ++ ld64 0 ++ cal 3 ++ nlW

startLoc :: Int -> [Word8]
startLoc ar = [0x7E, 0x7E, 0x7F, 0x7E] ++ (if ar == 2 then [0x7E] else [])

-- | Standard module: kernel type, helper types, kernel body+locals,
-- helpers (typeidx, locals, body), result arity, optional table func.
stdMod :: W -> [W] -> W -> [Word8] -> [(Int, [Word8], W)] -> Int -> Maybe Integer -> W -> BS.ByteString
stdMod kTy hTys kBody kLoc hps ar mEl pre =
  assemble tys fns hasTab eF
 where
  tys = [tFd, tClk, tWr, tPr, kTy] ++ hTys ++ [tV]
  tvI = 5 + length hTys
  fns = (2, [], wWrite 0) : (3, [0x7E, 0x7F, 0x7E], wPrint 2) : (4, kLoc, kBody) : hps ++ [(tvI, startLoc ar, mkStart ar pre)]
  hasTab = case mEl of
    Nothing -> False
    Just _ -> True
  eF = case mEl of
    Nothing -> 0
    Just f -> f

-- | B3 twin of 'stdMod': the same module bytes framed through
-- 'assembleB3' instead of the (@++@)-threaded 'assemble', so whole
-- standard-module emission costs O(N). Fixed section order, flags
-- and refused shapes are unchanged
-- (See Note [B3 WasmGC Runner Perf]).
stdModB3 :: W -> [W] -> W -> [Word8] -> [(Int, [Word8], W)] -> Int -> Maybe Integer -> W -> BS.ByteString
stdModB3 kTy hTys kBody kLoc hps ar mEl pre =
  assembleB3 tys fns hasTab eF
 where
  tys = [tFd, tClk, tWr, tPr, kTy] ++ hTys ++ [tV]
  tvI = 5 + length hTys
  fns = (2, [], wWrite 0) : (3, [0x7E, 0x7F, 0x7E], wPrint 2) : (4, kLoc, kBody) : hps ++ [(tvI, startLoc ar, mkStart ar pre)]
  hasTab = case mEl of
    Nothing -> False
    Just _ -> True
  eF = case mEl of
    Nothing -> 0
    Just f -> f

-- | Collatz step-sum over [1..10000]. Locals: i,acc,n,st (i64).
kCollatz :: W
kCollatz =
  c64 1 ++ st 0 ++ c64 0 ++ st 1
    ++ blk btV [lop btV
      [ g 0 ++ st 2 ++ c64 0 ++ st 3
          ++ blk btV [lop btV
            [ g 2 ++ c64 1 ++ [0x51] ++ bri 1
                ++ g 2 ++ c64 1 ++ [0x83] ++ [0x50] ++ eif btV
                  [g 2 ++ c64 1 ++ [0x88] ++ st 2]
                  [g 2 ++ c64 3 ++ [0x7E] ++ c64 1 ++ [0x7C] ++ st 2]
                ++ g 3 ++ c64 1 ++ [0x7C] ++ st 3
                ++ br 0
            ]]
          ++ g 1 ++ g 3 ++ [0x7C] ++ st 1
          ++ g 0 ++ c64 1 ++ [0x7C] ++ te 0 ++ c64 10000 ++ [0x57] ++ bri 0
      ]]
    ++ g 1

-- | Naive fib helper: fib(x) = x<2 ? x : fib(x-1)+fib(x-2).
fibH :: Integer -> W
fibH self =
  g 0 ++ c64 2 ++ [0x53] ++ eif bt64 [g 0]
    [g 0 ++ c64 1 ++ [0x7D] ++ cal self ++ g 0 ++ c64 2 ++ [0x7D] ++ cal self ++ [0x7C]]

-- | Classic tak helper.
takH :: Integer -> W
takH self =
  g 0 ++ g 1 ++ [0x58] ++ eif bt64 [g 2]
    [ g 0 ++ c64 1 ++ [0x7D] ++ g 1 ++ g 2 ++ cal self
        ++ g 1 ++ c64 1 ++ [0x7D] ++ g 2 ++ g 0 ++ cal self
        ++ g 2 ++ c64 1 ++ [0x7D] ++ g 0 ++ g 1 ++ cal self ++ cal self
    ]

-- | Upward tail sum via return_call: S(a,n) = n>lim ? a : S(a+n,n+1).
kTailSum :: W
kTailSum =
  g 1 ++ c64 1000001 ++ [0x51] ++ eif bt64 [g 0]
    [g 0 ++ g 1 ++ [0x7C] ++ g 1 ++ c64 1 ++ [0x7C] ++ rcall 4]

-- | Countdown tail sum via return_call: D(a,n) = n==0 ? a : D(a+n,n-1).
kIntTailSum :: W
kIntTailSum =
  g 1 ++ [0x50] ++ eif bt64 [g 0]
    [g 0 ++ g 1 ++ [0x7C] ++ g 1 ++ c64 1 ++ [0x7D] ++ rcall 4]

-- | Fused sum [x+1 | x <- [1..50000], even x]; addend select (0/1).
fusedLoop :: W -> W
fusedLoop addRhs =
  c64 1 ++ st 0 ++ c64 0 ++ st 1
    ++ blk btV [lop btV
      [ g 0 ++ c64 1 ++ [0x83] ++ [0x50] ++ eif btV
          [g 1 ++ addRhs ++ [0x7C] ++ st 1]
          []
          ++ g 0 ++ c64 1 ++ [0x7C] ++ te 0 ++ c64 50000 ++ [0x57] ++ bri 0
      ]]
    ++ g 1

-- | +1 applied through a 1-entry funcref table (opaque PAP stand-in).
kMapIncr :: W
kMapIncr = g 0 ++ c64 1 ++ [0x7C]

-- | Trial-division sieve of [2..N): a candidate survives iff no earlier
-- emitted prime divides it, exactly the lazy-sieve semantics of the
-- native oracle (full scan, no @p*p@ cutoff). Found primes ride in a
-- linear-memory i32 buffer from 'aArr'. Locals: n,f,i,comp (i32).
kSieve :: Integer -> W
kSieve n =
  c32 0 ++ st 1 ++ c32 2 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 n ++ [0x4E] ++ bri 1
        ++ c32 0 ++ st 3 ++ c32 0 ++ st 2
        ++ blk btV [lop btV
          [ g 2 ++ g 1 ++ [0x4E] ++ bri 1
              ++ g 3 ++ bri 1
              ++ g 0 ++ c32 aArr ++ g 2 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ ld32 0
              ++ [0x6F] ++ [0x45] ++ eif btV [c32 1 ++ st 3] []
              ++ g 2 ++ c32 1 ++ [0x6A] ++ st 2 ++ br 0
          ]]
        ++ g 3 ++ [0x45] ++ eif btV
          [ c32 aArr ++ g 1 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ g 0 ++ st32 0
              ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
          ]
          []
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]
    ++ g 1 ++ [0xAD]

-- | xor/rotl-13 step: x = rotl13(x xor c). Locals depend on caller.
wordStep :: W
wordStep =
  g 0 ++ c64 0x9E3779B97F4A7C15 ++ [0x85] ++ st 1
    ++ g 1 ++ c64 13 ++ [0x86] ++ g 1 ++ c64 51 ++ [0x88] ++ [0x84] ++ st 0

-- | Same step as a called function: leaves the result on the stack.
kWordStepRet :: W
kWordStepRet =
  g 0 ++ c64 0x9E3779B97F4A7C15 ++ [0x85] ++ st 1
    ++ g 1 ++ c64 13 ++ [0x86] ++ g 1 ++ c64 51 ++ [0x88] ++ [0x84]

-- | Counted-iteration loop wrapper around a per-step body over local 0
-- (local 1 is the i64 scratch, local 2 the i32 counter).
iterCount :: Integer -> W -> W -> W
iterCount n ini step =
  ini ++ c32 0 ++ st 2 ++ blk btV [lop btV
    [step ++ g 2 ++ c32 1 ++ [0x6A] ++ te 2 ++ c32 n ++ [0x48] ++ bri 0]]
    ++ g 0

-- | 1e6-iteration loop wrapper around a per-step body over local 0.
iter1e6 :: W -> W -> W
iter1e6 = iterCount 1000000

-- | Word64 adc chain; returns (s, c). Locals: s,c,t,sOld (i64).
kCarry :: W
kCarry =
  c64 0 ++ st 0 ++ c64 0 ++ st 1 ++ c32 0 ++ st 3 ++ blk btV [lop btV
    [ g 0 ++ st 4
        ++ g 0 ++ c64 0x9E3779B97F4A7C15 ++ [0x7C] ++ st 2
        ++ g 2 ++ g 1 ++ [0x7C] ++ st 0
        ++ g 2 ++ g 4 ++ [0x54] ++ g 0 ++ g 2 ++ [0x54] ++ [0x72] ++ [0xAD] ++ st 1
        ++ g 3 ++ c32 1 ++ [0x6A] ++ te 3 ++ c32 1000000 ++ [0x48] ++ bri 0
    ]]
    ++ g 0 ++ g 1

-- | quotRem fold over [0..199999] with hashed operands (signed).
-- Locals: acc(i64), i(i64), a(i64), b(i64).
kDivMod :: W
kDivMod =
  c64 0 ++ st 0 ++ c64 0 ++ st 1 ++ blk btV [lop btV
    [ g 1 ++ c64 2654435761 ++ [0x7E] ++ c64 0x7FFFFFFFFFFFFFFF ++ [0x83] ++ st 2
        ++ g 1 ++ c64 40503 ++ [0x7E] ++ c64 2000000 ++ [0x81] ++ c64 1000000 ++ [0x7D]
        ++ te 3 ++ [0x50] ++ eif bt64 [c64 1] [g 3] ++ st 3
        ++ g 0 ++ g 2 ++ g 3 ++ [0x81] ++ g 2 ++ g 3 ++ [0x7F] ++ [0x7C] ++ [0x7C] ++ st 0
        ++ g 1 ++ c64 1 ++ [0x7C] ++ te 1 ++ c64 199999 ++ [0x58] ++ bri 0
    ]]
    ++ g 0

aB, aC :: Integer
aB = aArr + 0x1000
aC = aArr + 0x2000

-- | Fill 4096 bytes at base with p(i) = (i*37+11) mod 256.
fillPat :: Integer -> W
fillPat base =
  c32 0 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 4096 ++ [0x4E] ++ bri 1
        ++ c32 base ++ g 0 ++ [0x6A] ++ g 0 ++ c32 37 ++ [0x6C] ++ c32 11 ++ [0x6A] ++ c32 255 ++ [0x71] ++ st8 0
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]

-- | Equality scan of A/B; 1 if equal else 0. Locals: i,flag (i32).
kByteEq :: W
kByteEq =
  fillPat aArr ++ fillPat aB
    ++ c32 0 ++ st 0 ++ c32 1 ++ st 1 ++ blk btV [lop btV
      [ g 0 ++ c32 4096 ++ [0x4E] ++ bri 1
          ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ c32 aB ++ g 0 ++ [0x6A] ++ ld8u 0 ++ [0x46]
          ++ eif btV [] [c32 0 ++ st 1]
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 1 ++ [0xAD]

-- | First differing index of A/B (poke at off). Locals: i(i32),r(i64).
kByteDiff :: Integer -> Integer -> W
kByteDiff off val =
  fillPat aArr ++ fillPat aB ++ c32 aB ++ c32 off ++ [0x6A] ++ c32 val ++ st8 0
    ++ c64 (-1) ++ st 1 ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 4096 ++ [0x4E] ++ bri 1
          ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ c32 aB ++ g 0 ++ [0x6A] ++ ld8u 0 ++ [0x47]
          ++ eif btV [g 1 ++ c64 (-1) ++ [0x51] ++ eif btV [g 0 ++ [0xAD] ++ st 1] []] []
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 1

-- | Copy A to B; result is the byte sum. Locals: i(i32),s(i64),t(i32).
kByteCopy :: W
kByteCopy =
  fillPat aArr
    ++ c32 0 ++ st 0 ++ c64 0 ++ st 1 ++ blk btV [lop btV
      [ g 0 ++ c32 4096 ++ [0x4E] ++ bri 1
          ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ st 2
          ++ c32 aB ++ g 0 ++ [0x6A] ++ g 2 ++ st8 0
          ++ g 1 ++ g 2 ++ [0xAD] ++ [0x7C] ++ st 1
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 1

-- | Count of 42 plus copy checksum over the pattern; prints (n, s).
-- Locals: i(i32), n(i64), s(i64), t(i32).
kAddrScan :: W
kAddrScan =
  fillPat aArr
    ++ c32 0 ++ st 0 ++ c64 0 ++ st 1 ++ c64 0 ++ st 2 ++ blk btV [lop btV
      [ g 0 ++ c32 4096 ++ [0x4E] ++ bri 1
          ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ st 3
          ++ g 3 ++ c32 42 ++ [0x46] ++ eif btV [g 1 ++ c64 1 ++ [0x7C] ++ st 1] []
          ++ c32 aC ++ g 0 ++ [0x6A] ++ g 3 ++ st8 0
          ++ g 2 ++ g 3 ++ [0xAD] ++ [0x7C] ++ st 2
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 1 ++ g 2

-- | N-queens counter. Locals: s(i64),c,r,q,ok(i32). Board at aArr.
queensH :: Integer -> Integer -> W
queensH self n =
  g 0 ++ c32 n ++ [0x46] ++ eif bt64 [c64 1]
    [ c64 0 ++ st 1 ++ c32 0 ++ st 2 ++ blk btV [lop btV
        [ g 2 ++ c32 n ++ [0x4E] ++ bri 1
            ++ c32 1 ++ st 5 ++ c32 0 ++ st 3 ++ blk btV [lop btV
              [ g 3 ++ g 0 ++ [0x4E] ++ bri 1
                  ++ c32 aArr ++ g 3 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ ld32 0 ++ st 4
                  ++ g 4 ++ g 2 ++ [0x46]
                  ++ g 4 ++ g 2 ++ [0x6B] ++ g 0 ++ g 3 ++ [0x6B] ++ [0x46] ++ [0x72]
                  ++ g 4 ++ g 2 ++ [0x6B] ++ g 0 ++ g 3 ++ [0x6B] ++ [0x6A] ++ [0x45] ++ [0x72]
                  ++ [0x45] ++ g 5 ++ [0x71] ++ st 5
                  ++ g 3 ++ c32 1 ++ [0x6A] ++ st 3 ++ br 0
              ]]
            ++ g 5 ++ eif btV
              [ c32 aArr ++ g 0 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ g 2 ++ st32 0
                  ++ g 1 ++ g 0 ++ c32 1 ++ [0x6A] ++ cal self ++ [0x7C] ++ st 1
              ]
              []
            ++ g 2 ++ c32 1 ++ [0x6A] ++ st 2 ++ br 0
        ]]
        ++ g 1
    ]

-- | Trial division prime stream; result is prime[2000].
-- Locals: cand,cnt,i,p,flag,last (i32).
kNPrimes :: W
kNPrimes =
  c32 aArr ++ c32 2 ++ st32 0
    ++ c32 1 ++ st 1 ++ c32 3 ++ st 0 ++ c32 2 ++ st 5 ++ blk btV [lop btV
      [ g 1 ++ c32 2001 ++ [0x4E] ++ bri 1
          ++ c32 1 ++ st 4 ++ c32 0 ++ st 2 ++ blk btV [lop btV
            [ g 4 ++ [0x45] ++ bri 1
                ++ c32 aArr ++ g 2 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ ld32 0 ++ st 3
                ++ g 3 ++ g 3 ++ [0x6C] ++ g 0 ++ [0x4A] ++ bri 1
                ++ g 0 ++ g 3 ++ [0x70] ++ [0x45] ++ eif btV [c32 0 ++ st 4] []
                ++ g 2 ++ c32 1 ++ [0x6A] ++ st 2 ++ br 0
            ]]
          ++ g 4 ++ eif btV
            [ c32 aArr ++ g 1 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ g 0 ++ st32 0
                ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ g 0 ++ st 5
            ]
            []
          ++ g 0 ++ c32 2 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 5 ++ [0xAD]

-- | Eratosthenes byte sieve pi(50000). Locals: p,j(i32), c(i64).
kWheel :: W
kWheel =
  c32 0 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 50001 ++ [0x4E] ++ bri 1
        ++ c32 aArr ++ g 0 ++ [0x6A] ++ c32 1 ++ st8 0
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]
    ++ c32 aArr ++ c32 0 ++ st8 0 ++ c32 (aArr + 1) ++ c32 0 ++ st8 0
    ++ c32 2 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ g 0 ++ [0x6C] ++ c32 50000 ++ [0x4A] ++ bri 1
          ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ eif btV
            [ g 0 ++ g 0 ++ [0x6C] ++ st 1 ++ blk btV [lop btV
                [ g 1 ++ c32 50001 ++ [0x4E] ++ bri 1
                    ++ c32 aArr ++ g 1 ++ [0x6A] ++ c32 0 ++ st8 0
                    ++ g 1 ++ g 0 ++ [0x6A] ++ st 1 ++ br 0
                ]]
            ]
            []
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ c64 0 ++ st 2 ++ c32 2 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 50000 ++ [0x4A] ++ bri 1
          ++ g 2 ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ [0xAD] ++ [0x7C] ++ st 2
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 2

-- | Scaled reciprocal-factorial sum 10^12 div fact k, k=0..17.
kDigitsE :: W
kDigitsE =
  c64 1 ++ st 0 ++ c64 0 ++ st 1 ++ c32 0 ++ st 2 ++ blk btV [lop btV
    [ g 1 ++ c64 1000000000000 ++ g 0 ++ [0x80] ++ [0x7C] ++ st 1
        ++ g 0 ++ g 2 ++ c32 1 ++ [0x6A] ++ [0xAD] ++ [0x7E] ++ st 0
        ++ g 2 ++ c32 1 ++ [0x6A] ++ te 2 ++ c32 17 ++ [0x4C] ++ bri 0
    ]]
    ++ g 1

-- | Strict sum of k^2, k=1..1000000. Locals: acc,k(i64), i(i32).
kIntegrate :: W
kIntegrate =
  iter1e6
    (c64 0 ++ st 0 ++ c64 1 ++ st 1)
    (g 0 ++ g 1 ++ g 1 ++ [0x7E] ++ [0x7C] ++ st 0 ++ g 1 ++ c64 1 ++ [0x7C] ++ st 1)

-- | Naive rfib helper: 0->0, 1->1, else rfib(n-1)+rfib(n-2)+1.
rfibH :: Integer -> W
rfibH self =
  g 0 ++ [0x50] ++ eif bt64 [c64 0]
    [g 0 ++ c64 1 ++ [0x51] ++ eif bt64 [c64 1]
      [ g 0 ++ c64 1 ++ [0x7D] ++ cal self
          ++ g 0 ++ c64 2 ++ [0x7D] ++ cal self ++ [0x7C] ++ c64 1 ++ [0x7C]
      ]]

-- | Naive Ackermann helper.
ackH :: Integer -> W
ackH self =
  g 0 ++ [0x50] ++ eif bt64 [g 1 ++ c64 1 ++ [0x7C]]
    [g 1 ++ [0x50] ++ eif bt64 [g 0 ++ c64 1 ++ [0x7D] ++ c64 1 ++ cal self]
      [g 0 ++ c64 1 ++ [0x7D] ++ g 0 ++ g 1 ++ c64 1 ++ [0x7D] ++ cal self ++ cal self]]

-- | Pairing-heap meld: meld(a,b) with (key,child,next) nodes.
meldH :: W
meldH =
  g 0 ++ [0x45] ++ eif bt32 [g 1]
    [ g 1 ++ [0x45] ++ eif bt32 [g 0]
        [ g 0 ++ ld64 0 ++ g 1 ++ ld64 0 ++ [0x59] ++ eif bt32
            [ g 1 ++ g 0 ++ ld32 8 ++ st32 12 ++ g 0 ++ g 1 ++ st32 8 ++ g 0
            ]
            [ g 0 ++ g 1 ++ ld32 8 ++ st32 12 ++ g 1 ++ g 0 ++ st32 8 ++ g 1
            ]
        ]
    ]

-- | Pairing-heap merge-pairs with local t(i32); G is own func idx.
mrgH :: Integer -> W
mrgH self =
  g 0 ++ [0x45] ++ eif bt32 [c32 0]
    [ g 0 ++ ld32 12 ++ te 1 ++ [0x45] ++ eif bt32 [g 0]
        [g 0 ++ g 1 ++ cal 5 ++ g 1 ++ ld32 12 ++ cal self ++ cal 5]
    ]

-- | 2000 descending inserts then drain checksum. Locals:
-- root,ncnt,i(i32), sum,key(i64), old,ptr(i32).
kFibHeaps :: Integer -> Integer -> W
kFibHeaps mM mG =
  c32 0 ++ st 0 ++ c32 0 ++ st 1 ++ c64 0 ++ st 3
    ++ c32 2000 ++ st 2 ++ blk btV [lop btV
      [ g 2 ++ c32 1 ++ [0x48] ++ bri 1
          ++ g 2 ++ [0xAD] ++ st 4
          ++ g 1 ++ c32 24 ++ [0x6C] ++ c32 aArr ++ [0x6A] ++ st 6
          ++ g 6 ++ g 4 ++ st64 0 ++ g 6 ++ c32 0 ++ st32 8 ++ g 6 ++ c32 0 ++ st32 12
          ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
          ++ g 0 ++ g 6 ++ cal mM ++ st 0
          ++ g 2 ++ c32 1 ++ [0x6B] ++ st 2 ++ br 0
      ]]
    ++ blk btV [lop btV
      [ g 0 ++ [0x45] ++ bri 1
          ++ g 0 ++ st 5 ++ g 5 ++ ld32 8 ++ cal mG ++ st 0
          ++ g 3 ++ g 5 ++ ld64 0 ++ [0x7C] ++ st 3 ++ br 0
      ]]
    ++ g 3

-- | Red test for the child at field off of the pushed node; uses local 3.
redAt :: W -> Integer -> W
redAt pp off =
  pp ++ te 3 ++ [0x45] ++ eif bt32 [c32 0]
    [g 3 ++ ld32 off ++ ld32 16 ++ c32 1 ++ [0x46]]

-- | Left rotation (right rotation mirrors 8\/12). Local 1 holds y.
rotLH, rotRH :: W
rotLH =
  g 0 ++ ld32 12 ++ st 1
    ++ g 0 ++ g 1 ++ ld32 8 ++ st32 12
    ++ g 1 ++ g 0 ++ st32 8 ++ g 1
rotRH =
  g 0 ++ ld32 8 ++ st 1
    ++ g 0 ++ g 1 ++ ld32 12 ++ st32 8
    ++ g 1 ++ g 0 ++ st32 12 ++ g 1

-- | Inorder walk returning (sum, count); pairTy is the ([],[i64,i64])
-- type index used as the if blocktype. Locals: sl,cl,sr,cr (i64).
walkH :: Integer -> W -> W
walkH self pairTy =
  g 0 ++ [0x45] ++ eif pairTy [c64 0 ++ c64 0]
    [ g 0 ++ ld32 8 ++ cal self ++ st 2 ++ st 1
        ++ g 0 ++ ld32 12 ++ cal self ++ st 4 ++ st 3
        ++ g 1 ++ g 3 ++ [0x7C] ++ g 0 ++ ld64 0 ++ [0x7C]
        ++ g 2 ++ g 4 ++ [0x7C] ++ c64 1 ++ [0x7C]
    ]

-- | Weiss top-down reorientation: recolor, then rotate on red-red.
-- Params K0(i64),X1,P2,G3; locals T,C,D(i32); result (X,P).
reoH :: Integer -> Integer -> W
reoH rL rR =
  g 1 ++ c32 1 ++ st32 16
    ++ g 1 ++ ld32 8 ++ c32 0 ++ st32 16
    ++ g 1 ++ ld32 12 ++ c32 0 ++ st32 16
    ++ g 2 ++ ld32 16 ++ c32 1 ++ [0x46] ++ eif btV
      [ g 3 ++ c32 1 ++ st32 16
          ++ g 0 ++ g 3 ++ ld64 0 ++ [0x53]
          ++ g 0 ++ g 2 ++ ld64 0 ++ [0x53] ++ [0x46]
          ++ eif btV [rotG ++ st 2] []
          ++ rotG ++ st 1
          ++ g 1 ++ c32 0 ++ st32 16
      ]
      []
    ++ g 1 ++ g 2
 where
  rotG =
    g 0 ++ g 3 ++ ld64 0 ++ [0x53] ++ te 6
      ++ eif bt32 [g 3 ++ ld32 8] [g 3 ++ ld32 12] ++ st 5
      ++ g 0 ++ g 5 ++ ld64 0 ++ [0x53]
      ++ eif bt32 [g 5 ++ cal rR] [g 5 ++ cal rL] ++ st 5
      ++ g 6 ++ eif btV [g 3 ++ g 5 ++ st32 8] [g 3 ++ g 5 ++ st32 12]
      ++ g 5

-- | Iterative top-down RB insert of [1..2000] ascending, then walk.
-- Locals: X,P,G,T,N(i32), K(i64). wK=walk idx, wRe=reo idx.
-- The header sentinel key must be -inf (below every inserted key): the
-- shared descend/link direction is @K < key -> left, else right@ and the
-- root lives in the header's RIGHT slot, so a +inf header would route the
-- very first insert (and every reorientation at the top) into the LEFT
-- slot and leave the root null. -inf routes header traffic right.
rbKernel :: Integer -> Integer -> W
rbKernel wK wRe =
  c32 aHdr ++ c64 (-0x8000000000000000) ++ st64 0
    ++ c32 aHdr ++ c32 0 ++ st32 8
    ++ c32 aHdr ++ c32 0 ++ st32 12
    ++ c32 aHdr ++ c32 0 ++ st32 16
    ++ c32 0 ++ st 4 ++ c64 1 ++ st 5 ++ blk btV [lop btV
      [ c32 aHdr ++ ld32 12 ++ st 0
          ++ c32 aHdr ++ st 1 ++ c32 aHdr ++ st 2
          ++ blk btV [lop btV
            [ g 0 ++ [0x45] ++ eif bt32 [c32 1] [g 0 ++ ld64 0 ++ g 5 ++ [0x51]] ++ bri 1
                ++ redAt (g 0) 8 ++ redAt (g 0) 12 ++ [0x71]
                ++ eif btV [g 5 ++ g 0 ++ g 1 ++ g 2 ++ cal wRe ++ st 1 ++ st 0] []
                ++ g 1 ++ st 2 ++ g 0 ++ st 1
                ++ g 5 ++ g 1 ++ ld64 0 ++ [0x53]
                ++ eif bt32 [g 1 ++ ld32 8] [g 1 ++ ld32 12] ++ st 0
                ++ br 0
            ]]
          ++ g 0 ++ [0x45] ++ eif btV
            [ g 4 ++ c32 24 ++ [0x6C] ++ c32 aArr ++ [0x6A] ++ st 3
                ++ g 3 ++ g 5 ++ st64 0
                ++ g 3 ++ c32 0 ++ st32 8 ++ g 3 ++ c32 0 ++ st32 12 ++ g 3 ++ c32 1 ++ st32 16
                ++ g 4 ++ c32 1 ++ [0x6A] ++ st 4
                ++ g 5 ++ g 1 ++ ld64 0 ++ [0x53]
                ++ eif btV [g 1 ++ g 3 ++ st32 8] [g 1 ++ g 3 ++ st32 12]
            ]
            []
          ++ g 5 ++ c64 1 ++ [0x7C] ++ te 5 ++ c64 2000 ++ [0x57] ++ bri 0
      ]]
    ++ c32 aHdr ++ ld32 12 ++ te 0 ++ [0x45] ++ eif btV [] [g 0 ++ c32 0 ++ st32 16]
    ++ g 0 ++ cal wK

-- | Euclid gcd on magnitudes. Locals: aa,bb,t (i64).
gcdH :: W
gcdH =
  g 0 ++ c64 0 ++ [0x53] ++ eif bt64 [c64 0 ++ g 0 ++ [0x7D]] [g 0] ++ st 2
    ++ g 1 ++ c64 0 ++ [0x53] ++ eif bt64 [c64 0 ++ g 1 ++ [0x7D]] [g 1] ++ st 3
    ++ blk btV [lop btV
      [ g 3 ++ [0x50] ++ bri 1
          ++ g 2 ++ g 3 ++ [0x82] ++ st 4
          ++ g 3 ++ st 2 ++ g 4 ++ st 3 ++ br 0
      ]]
    ++ g 2

-- | Address of Bernoulli slot pushed by pushM (16 bytes each at aArr).
slotM :: W -> W
slotM pushM = c32 aArr ++ pushM ++ c32 16 ++ [0x6C] ++ [0x6A]

-- | Exact B30 by B_m = -1/(m+1) sum C(m+1,k) B_k on reduced rationals.
-- Locals: m,k,ii(i32); an,ad,tn,td,gg,ff(i64).
bernK :: Integer -> W
bernK gI =
  slotM (c32 0) ++ c64 1 ++ st64 0 ++ slotM (c32 0) ++ c64 1 ++ st64 8
    ++ c32 1 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 31 ++ [0x4E] ++ bri 1
          ++ c64 0 ++ st 3 ++ c64 1 ++ st 4
          ++ c32 0 ++ st 1 ++ blk btV [lop btV
            [ g 1 ++ g 0 ++ [0x4E] ++ bri 1
                ++ c64 1 ++ st 8 ++ c32 1 ++ st 2 ++ blk btV [lop btV
                  [ g 2 ++ g 1 ++ [0x4B] ++ bri 1
                      ++ g 8 ++ g 2 ++ [0xAD] ++ cal gI ++ st 7
                      ++ g 8 ++ g 7 ++ [0x7F]
                      ++ g 0 ++ c32 1 ++ [0x6A] ++ g 1 ++ [0x6B] ++ g 2 ++ [0x6A] ++ [0xAD]
                      ++ g 2 ++ [0xAD] ++ g 7 ++ [0x7F] ++ [0x7F] ++ [0x7E] ++ st 8
                      ++ g 2 ++ c32 1 ++ [0x6A] ++ st 2 ++ br 0
                  ]]
                ++ slotM (g 1) ++ ld64 0 ++ g 8 ++ [0x7E] ++ st 5
                ++ slotM (g 1) ++ ld64 8 ++ st 6
                ++ g 5 ++ g 6 ++ cal gI ++ st 7
                ++ g 5 ++ g 7 ++ [0x7F] ++ st 5 ++ g 6 ++ g 7 ++ [0x7F] ++ st 6
                ++ g 3 ++ g 6 ++ [0x7E] ++ g 5 ++ g 4 ++ [0x7E] ++ [0x7C] ++ st 3
                ++ g 4 ++ g 6 ++ [0x7E] ++ st 4
                ++ g 3 ++ g 4 ++ cal gI ++ st 7
                ++ g 3 ++ g 7 ++ [0x7F] ++ st 3 ++ g 4 ++ g 7 ++ [0x7F] ++ st 4
                ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
            ]]
          ++ c64 0 ++ g 3 ++ [0x7D] ++ st 3
          ++ g 0 ++ c32 1 ++ [0x6A] ++ [0xAD] ++ g 4 ++ [0x7E] ++ st 4
          ++ g 3 ++ g 4 ++ cal gI ++ st 7
          ++ slotM (g 0) ++ g 3 ++ g 7 ++ [0x7F] ++ st64 0
          ++ slotM (g 0) ++ g 4 ++ g 7 ++ [0x7F] ++ st64 8
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ slotM (c32 30) ++ ld64 0 ++ slotM (c32 30) ++ ld64 8

x0Word :: Integer
x0Word = 0x123456789ABCDEF

-- | Adapted bignum arith chain: acc = acc*C1 + r*C2 + C3 over 200000
-- rounds (single-threaded adaptation of the multi-limb modular stress);
-- result is acc mod 2147483647. Locals: acc(i64), r(i32).
kBignumArith :: W
kBignumArith =
  c64 (6364136223846793005 + 0x9E3779B97F4A7C15) ++ st 0
    ++ c32 0 ++ st 1 ++ blk btV [lop btV
      [ g 0 ++ c64 6364136223846793005 ++ [0x7E]
          ++ g 1 ++ [0xAD] ++ c64 1442695040888963407 ++ [0x7E]
          ++ c64 0x9E3779B97F4A7C15 ++ [0x7C] ++ [0x7C] ++ st 0
          ++ g 1 ++ c32 1 ++ [0x6A] ++ te 1 ++ c32 200000 ++ [0x48] ++ bri 0
      ]]
    ++ g 0 ++ c64 2147483647 ++ [0x82]

-- | Decimal digits of 2^bit (bit a multiple of 32) over n u32 limbs at
-- @memArrayBase@: repeated divide-by-10 from the top limb; leaves
-- (digitCount, digitSum). Locals: count,sum,rem(i64), i,z(i32), cur(i64).
kShowPow2 :: Integer -> Integer -> W
kShowPow2 n top =
  c32 0 ++ st 3 ++ blk btV [lop btV
    [ g 3 ++ c32 n ++ [0x4E] ++ bri 1
        ++ c32 aArr ++ g 3 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ c32 0 ++ st32 0
        ++ g 3 ++ c32 1 ++ [0x6A] ++ st 3 ++ br 0
    ]]
    ++ c32 (aArr + top * 4) ++ c32 1 ++ st32 0
    ++ c64 0 ++ st 0 ++ c64 0 ++ st 1
    ++ blk btV [lop btV
      [ c32 1 ++ st 4 ++ c32 0 ++ st 3 ++ blk btV [lop btV
          [ g 3 ++ c32 n ++ [0x4E] ++ bri 1
              ++ c32 aArr ++ g 3 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ ld32 0
              ++ eif btV [c32 0 ++ st 4] []
              ++ g 3 ++ c32 1 ++ [0x6A] ++ st 3 ++ br 0
          ]]
        ++ g 4 ++ bri 1
        ++ c64 0 ++ st 2 ++ c32 n ++ c32 1 ++ [0x6B] ++ st 3 ++ blk btV [lop btV
          [ g 3 ++ c32 0 ++ [0x48] ++ bri 1
              ++ c32 aArr ++ g 3 ++ c32 4 ++ [0x6C] ++ [0x6A] ++ ld32 0 ++ [0xAD]
              ++ g 2 ++ c64 0x100000000 ++ [0x7E] ++ [0x7C] ++ st 5
              ++ g 5 ++ c64 10 ++ [0x82] ++ st 2
              ++ c32 aArr ++ g 3 ++ c32 4 ++ [0x6C] ++ [0x6A]
              ++ g 5 ++ c64 10 ++ [0x80] ++ [0xA7] ++ st32 0
              ++ g 3 ++ c32 1 ++ [0x6B] ++ st 3 ++ br 0
          ]]
        ++ g 0 ++ c64 1 ++ [0x7C] ++ st 0
        ++ g 1 ++ g 2 ++ [0x7C] ++ st 1
        ++ br 0
      ]]
    ++ g 0 ++ g 1

-- | Bytestring builder adaptation over WasmGC arrays: 8 chunked
-- @(array (mut i8))@ buffers of 1000 8-byte records (u32 LE id plus 4
-- seeded payload bytes) are allocated with 'array.new_default' and
-- filled, then materialized into one contiguous @(array (mut i8))@
-- output via 'array.copy'; an O(1) 'array.get_u' pass verifies every
-- record against the exact sibling math and folds a sum/xor pair;
-- leaves (sum, xor). Type index 5 is 'tArrI8'. Locals: c,k,base,w
-- (i32), sum,xor (i64), ch,out (arrayref), grec,v (i32).
kByteBuilder :: W
kByteBuilder =
  c32 64000 ++ arrNewDef 5 ++ st 7
    ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 8 ++ [0x4E] ++ bri 1
          ++ c32 8000 ++ arrNewDef 5 ++ st 6
          ++ c32 0 ++ st 1 ++ blk btV [lop btV
            [ g 1 ++ c32 1000 ++ [0x4E] ++ bri 1
                ++ g 0 ++ c32 1000 ++ [0x6C] ++ g 1 ++ [0x6A] ++ st 8
                ++ g 1 ++ c32 8 ++ [0x6C] ++ st 2
                ++ g 8 ++ c32 2654435761 ++ [0x6C] ++ c32 1013904223 ++ [0x6A] ++ st 3
                ++ setB 0 (g 3)
                ++ setB 1 (g 3 ++ c32 8 ++ [0x76])
                ++ setB 2 (g 3 ++ c32 16 ++ [0x76])
                ++ setB 3 (g 3 ++ c32 24 ++ [0x76])
                ++ setB 4 (payE 0)
                ++ setB 5 (payE 1)
                ++ setB 6 (payE 2)
                ++ setB 7 (payE 3)
                ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
            ]]
          ++ g 7 ++ g 0 ++ c32 8000 ++ [0x6C] ++ g 6 ++ c32 0 ++ c32 8000 ++ arrCopy 5 5
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ c64 0 ++ st 4 ++ c64 0 ++ st 5
    ++ c32 0 ++ st 1 ++ blk btV [lop btV
      [ g 1 ++ c32 8000 ++ [0x4E] ++ bri 1
          ++ g 1 ++ c32 8 ++ [0x6C] ++ st 2
          ++ g 1 ++ c32 2654435761 ++ [0x6C] ++ c32 1013904223 ++ [0x6A] ++ st 3
          ++ chkB 0 (g 3 ++ c32 255 ++ [0x71])
          ++ chkB 1 (g 3 ++ c32 8 ++ [0x76] ++ c32 255 ++ [0x71])
          ++ chkB 2 (g 3 ++ c32 16 ++ [0x76] ++ c32 255 ++ [0x71])
          ++ chkB 3 (g 3 ++ c32 24 ++ [0x76] ++ c32 255 ++ [0x71])
          ++ chkB 4 (vpayE 0)
          ++ chkB 5 (vpayE 1)
          ++ chkB 6 (vpayE 2)
          ++ chkB 7 (vpayE 3)
          ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
      ]]
    ++ g 4 ++ g 5
 where
  setB :: Integer -> W -> W
  setB o e = g 6 ++ g 2 ++ c32 o ++ [0x6A] ++ e ++ arrSet 5
  payE :: Integer -> W
  payE j = g 8 ++ c32 37 ++ [0x6C] ++ c32 (j * 101) ++ [0x6A] ++ c32 251 ++ [0x70]
  vpayE :: Integer -> W
  vpayE j = g 1 ++ c32 37 ++ [0x6C] ++ c32 (j * 101) ++ [0x6A] ++ c32 251 ++ [0x70]
  chkB :: Integer -> W -> W
  chkB o e =
    g 7 ++ g 2 ++ c32 o ++ [0x6A] ++ arrGetU 5 ++ te 9
      ++ g 9 ++ e ++ [0x46] ++ eif btV [] [[0x00]]
      ++ g 4 ++ g 9 ++ [0xAD] ++ [0x7C] ++ st 4
      ++ g 5 ++ g 9 ++ [0xAD] ++ [0x85] ++ st 5

-- | Single-capability CAS emulation: 4 workers x 5000 increments; each
-- op does a CAS-load/add/store plus a fetch-add, with a deterministic
-- synthetic-collision retry path ((r*4+w) mod 11). Locals:
-- cell(i64), r,w(i32), retries(i64, diagnostic), old(i64).
kAtomicCas :: W
kAtomicCas =
  c64 0 ++ st 0 ++ c64 0 ++ st 3
    ++ c32 0 ++ st 1 ++ blk btV [lop btV
      [ g 1 ++ c32 5000 ++ [0x4E] ++ bri 1
          ++ c32 0 ++ st 2 ++ blk btV [lop btV
            [ g 2 ++ c32 4 ++ [0x4E] ++ bri 1
                ++ g 0 ++ st 4
                ++ g 1 ++ c32 4 ++ [0x6C] ++ g 2 ++ [0x6A] ++ c32 11 ++ [0x70]
                ++ eif btV [g 3 ++ c64 1 ++ [0x7C] ++ st 3 ++ g 0 ++ st 4] []
                ++ g 4 ++ c64 1 ++ [0x7C] ++ st 0
                ++ g 0 ++ c64 1 ++ [0x7C] ++ st 0
                ++ g 2 ++ c32 1 ++ [0x6A] ++ st 2 ++ br 0
            ]]
          ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
      ]]
    ++ g 0

-- | Synchronous unwind: frame(k) returns -1 at the throw point and each
-- unwinding frame decrements; the boundary negates. Locals: r(i64).
syncFrame :: Integer -> W
syncFrame self =
  g 0 ++ [0x50] ++ eif bt64 [c64 (-1)]
    [ g 0 ++ c64 1 ++ [0x7D] ++ cal self ++ st 1
        ++ g 1 ++ c64 0 ++ [0x53] ++ eif bt64 [g 1 ++ c64 1 ++ [0x7D]] [c64 0]
    ]

-- | 2000 sync rounds over seed-dependent depths 48..79; result is
-- 126872. Locals: acc(i64), r(i32).
kExcSync :: W
kExcSync =
  c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ blk btV [lop btV
    [ g 1 ++ c32 2000 ++ [0x4E] ++ bri 1
        ++ g 0 ++ c64 0 ++ g 1 ++ [0xAD] ++ c64 32 ++ [0x81] ++ c64 48 ++ [0x7C]
        ++ cal 5 ++ c64 1 ++ [0x7C] ++ [0x7D] ++ [0x7C] ++ st 0
        ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
    ]]
    ++ g 0

-- | Async-delivery adaptation: 2000 masked-setup/poll-point/cleanup
-- rounds; each delivers exactly once at its safe point. Locals:
-- acc,mask,pend,res(i64), r(i32).
kExcAsync :: W
kExcAsync =
  c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ c64 0 ++ st 2 ++ blk btV [lop btV
    [ g 1 ++ c32 2000 ++ [0x4E] ++ bri 1
        ++ g 2 ++ c64 1 ++ [0x7C] ++ st 2 ++ g 2 ++ c64 1 ++ [0x7D] ++ st 2
        ++ c64 1 ++ st 3
        ++ g 3 ++ c64 1 ++ [0x51] ++ eif bt64 [c64 0 ++ st 3 ++ c64 1] [c64 0] ++ st 4
        ++ g 0 ++ g 4 ++ [0x7C] ++ st 0
        ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
    ]]
    ++ g 0

-- | Deep mutual-recursion bounce with deterministic cancellation: even
-- and odd bounce a countdown from 8000; once 6000 steps elapse the
-- watchdog code unwinds through every frame. Locals: s1,r(i64).
kBounce :: Integer -> W
kBounce other =
  g 0 ++ [0x50] ++ eif bt64 [g 1]
    [ g 1 ++ c64 1 ++ [0x7C] ++ st 2
        ++ g 2 ++ c64 6000 ++ [0x59] ++ eif bt64 [c64 0 ++ g 2 ++ [0x7D]]
          [ g 0 ++ c64 1 ++ [0x7D] ++ g 2 ++ cal other ++ st 3
              ++ g 3 ++ c64 0 ++ [0x53] ++ eif bt64 [g 3] [g 3 ++ c64 1 ++ [0x7C]]
          ]
    ]

-- | Unsigned downcall transform mirroring bench_transform:
-- (x*2654435761 + 1013904223) mod 2^32.
kTransform :: W
kTransform =
  g 0 ++ c64 2654435761 ++ [0x7E] ++ c64 1013904223 ++ [0x7C]
    ++ c64 0xFFFFFFFF ++ [0x83]

-- | 10000 unsafe downcalls; result is the wrapped accumulator.
-- Locals: acc(i64), i(i32).
kFfiUnsafe :: W
kFfiUnsafe =
  c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ blk btV [lop btV
    [ g 1 ++ c32 10000 ++ [0x4E] ++ bri 1
        ++ g 0 ++ g 1 ++ [0xAD] ++ cal 5 ++ [0x7C] ++ st 0
        ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
    ]]
    ++ g 0

-- | 10000 safe downcalls: each result is re-validated by recomputing
-- the downcall transform and traps on mismatch; same accumulator.
-- Locals: acc,r,chk(i64), i(i32).
kFfiSafe :: W
kFfiSafe =
  c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ blk btV [lop btV
    [ g 1 ++ c32 10000 ++ [0x4E] ++ bri 1
        ++ g 1 ++ [0xAD] ++ cal 5 ++ st 2
        ++ g 1 ++ [0xAD] ++ cal 5 ++ st 3
        ++ g 3 ++ g 2 ++ [0x51] ++ eif btV [] [[0x00]]
        ++ g 0 ++ g 2 ++ [0x7C] ++ st 0
        ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
    ]]
    ++ g 0

-- | Export-upcall stand-in called through the funcref table:
-- (x*5 + 11) mod 2^32.
kHsCallback :: W
kHsCallback =
  g 0 ++ c64 5 ++ [0x7E] ++ c64 11 ++ [0x7C] ++ c64 0xFFFFFFFF ++ [0x83]

-- | 10000 upcalls via call_indirect; result is the wrapped accumulator.
-- Locals: acc(i64), i(i32).
kFfiCallback :: W
kFfiCallback =
  c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ blk btV [lop btV
    [ g 1 ++ c32 10000 ++ [0x4E] ++ bri 1
        ++ g 0 ++ g 1 ++ [0xAD] ++ c32 0 ++ ci 5 0 ++ [0x7C] ++ st 0
        ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
    ]]
    ++ g 0

-- | Foreign-pointer finalizer adaptation: one pinned slot, 10000 inline
-- downcalls, then the finalizer runs exactly once (traps otherwise);
-- result is total + seed. Locals: total(i64), i(i32), fin(i64).
kFfiFinalize :: W
kFfiFinalize =
  c32 aArr ++ c64 0x46505F534C4F5431 ++ st64 0
    ++ c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ blk btV [lop btV
      [ g 1 ++ c32 10000 ++ [0x4E] ++ bri 1
          ++ g 1 ++ [0xAD] ++ c64 2654435761 ++ [0x7E] ++ c64 1013904223 ++ [0x7C]
          ++ c64 0xFFFFFFFF ++ [0x83] ++ st 3
          ++ c32 aArr ++ g 1 ++ [0xAD] ++ st64 0
          ++ g 0 ++ g 3 ++ [0x7C] ++ st 0
          ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
      ]]
    ++ c64 1 ++ st 2
    ++ g 2 ++ c64 1 ++ [0x51] ++ eif btV [] [[0x00]]
    ++ g 0

-- | MVar ping-pong adaptation: two mailbox cells bounce one token for
-- 10000 rounds with +1 per transfer; result is seed + 20000.
-- Locals: token(i64), r(i32).
kMvarPing :: W
kMvarPing =
  c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ blk btV [lop btV
    [ g 1 ++ c32 10000 ++ [0x4E] ++ bri 1
        ++ c32 aArr ++ g 0 ++ st64 0
        ++ c32 aArr ++ ld64 0 ++ c64 1 ++ [0x7C] ++ st 0
        ++ c32 (aArr + 8) ++ g 0 ++ st64 0
        ++ c32 (aArr + 8) ++ ld64 0 ++ c64 1 ++ [0x7C] ++ st 0
        ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
    ]]
    ++ g 0

-- | Contended-bank adaptation: 4 accounts of 1000000, 2000 validated
-- transfers with an in-memory commit log; leaves (total, applied).
-- Locals: i,from,to(i32), amt,bal,applied(i64).
kStmBank :: W
kStmBank =
  c32 0 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 4 ++ [0x4E] ++ bri 1
        ++ c32 aArr ++ g 0 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ c64 1000000 ++ st64 0
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]
    ++ c64 0 ++ st 5 ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 2000 ++ [0x4E] ++ bri 1
          ++ g 0 ++ c32 4 ++ [0x70] ++ st 1
          ++ g 0 ++ c32 1 ++ [0x6A] ++ c32 4 ++ [0x70] ++ st 2
          ++ g 0 ++ [0xAD] ++ c64 2654435761 ++ [0x7E] ++ c64 100 ++ [0x82]
          ++ c64 1 ++ [0x7C] ++ st 3
          ++ c32 aArr ++ g 1 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ ld64 0 ++ st 4
          ++ g 4 ++ g 3 ++ [0x59] ++ eif btV [] [[0x00]]
          ++ c32 aArr ++ g 1 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ g 4 ++ g 3 ++ [0x7D] ++ st64 0
          ++ c32 aArr ++ g 2 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ ld64 0 ++ st 4
          ++ c32 aArr ++ g 2 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ g 4 ++ g 3 ++ [0x7C] ++ st64 0
          ++ c32 (aArr + 32) ++ g 0 ++ c32 24 ++ [0x6C] ++ [0x6A]
          ++ g 1 ++ [0xAD] ++ st64 0
          ++ c32 (aArr + 32) ++ g 0 ++ c32 24 ++ [0x6C] ++ [0x6A] ++ c32 8 ++ [0x6A]
          ++ g 2 ++ [0xAD] ++ st64 0
          ++ c32 (aArr + 32) ++ g 0 ++ c32 24 ++ [0x6C] ++ [0x6A] ++ c32 16 ++ [0x6A]
          ++ g 3 ++ st64 0
          ++ g 5 ++ c64 1 ++ [0x7C] ++ st 5
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ c32 aArr ++ ld64 0 ++ c32 (aArr + 8) ++ ld64 0 ++ [0x7C]
    ++ c32 (aArr + 16) ++ ld64 0 ++ [0x7C] ++ c32 (aArr + 24) ++ ld64 0 ++ [0x7C]
    ++ g 5

-- | Thread-enumerate adaptation: 32 states enumerated 2000 times with a
-- per-pass presence count (traps unless all 32 are seen); result is the
-- folded sum. Locals: i,c,j(i32), acc,s(i64).
kThreadEnum :: W
kThreadEnum =
  c32 0 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 32 ++ [0x4E] ++ bri 1
        ++ c32 aArr ++ g 0 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ g 0 ++ [0xAD] ++ st64 0
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]
    ++ c64 0 ++ st 2 ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 2000 ++ [0x4E] ++ bri 1
          ++ c64 0 ++ st 3 ++ c32 0 ++ st 1 ++ c32 0 ++ st 4
          ++ blk btV [lop btV
            [ g 4 ++ c32 32 ++ [0x4E] ++ bri 1
                ++ g 3 ++ c32 aArr ++ g 4 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ ld64 0 ++ [0x7C] ++ st 3
                ++ g 4 ++ c32 1 ++ [0x6A] ++ st 4
                ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
            ]]
          ++ g 1 ++ c32 32 ++ [0x46] ++ eif btV [] [[0x00]]
          ++ g 2 ++ g 3 ++ [0x7C] ++ st 2
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 2

-- | Thread-ring adaptation: one token hops 20000 times around 32
-- per-thread counters; result is the folded token. Locals:
-- token(i64), h,t(i32).
kThreadRing :: W
kThreadRing =
  c32 0 ++ st 1 ++ blk btV [lop btV
    [ g 1 ++ c32 32 ++ [0x4E] ++ bri 1
        ++ c32 aArr ++ g 1 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ c64 0 ++ st64 0
        ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
    ]]
    ++ c64 0 ++ st 0 ++ c32 0 ++ st 1 ++ c32 0 ++ st 2 ++ blk btV [lop btV
      [ g 1 ++ c32 20000 ++ [0x4E] ++ bri 1
          ++ g 0 ++ g 2 ++ [0xAD] ++ [0x7C] ++ st 0
          ++ c32 aArr ++ g 2 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ ld64 0 ++ st 3
          ++ c32 aArr ++ g 2 ++ c32 8 ++ [0x6C] ++ [0x6A] ++ g 3 ++ c64 1 ++ [0x7C] ++ st64 0
          ++ g 2 ++ c32 1 ++ [0x6A] ++ c32 31 ++ [0x71] ++ st 2
          ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
      ]]
    ++ g 0

-- | Module-graph compile adaptation: 16 modules x 32 functions folded in
-- strict DAG order through an FNV-style hash with a per-module link
-- step. Locals: h(i64), m,f(i32).
kCompileGraph :: W
kCompileGraph =
  c64 0x14650FB0739D0383 ++ st 0
    ++ c32 0 ++ st 1 ++ blk btV [lop btV
      [ g 1 ++ c32 16 ++ [0x4E] ++ bri 1
          ++ c32 0 ++ st 2 ++ blk btV [lop btV
            [ g 2 ++ c32 32 ++ [0x4E] ++ bri 1
                ++ g 0 ++ g 1 ++ c32 32 ++ [0x6C] ++ g 2 ++ [0x6A] ++ [0xAD] ++ [0x85]
                ++ c64 1099511628211 ++ [0x7E] ++ st 0
                ++ g 2 ++ c32 1 ++ [0x6A] ++ st 2 ++ br 0
            ]]
          ++ g 0 ++ g 1 ++ [0xAD] ++ [0x85] ++ c64 1099511628211 ++ [0x7E] ++ st 0
          ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1 ++ br 0
      ]]
    ++ g 0

-- | Unsigned decimal emitter: writes v in base 10 (no leading zeros)
-- at [p], returns the end pointer. Clobbers locals d,v(i64).
emitDec :: Integer -> Integer -> Integer -> Integer -> W
emitDec p v d t =
  c64 1 ++ st d
    ++ blk btV [lop btV
      [ g v ++ g d ++ [0x80] ++ c64 10 ++ [0x54] ++ bri 1
          ++ g d ++ c64 10 ++ [0x7E] ++ st d ++ br 0
      ]]
    ++ blk btV [lop btV
      [ g v ++ g d ++ [0x80] ++ [0xA7] ++ st t
          ++ g p ++ c32 48 ++ g t ++ [0x6A] ++ st8 0
          ++ g p ++ c32 1 ++ [0x6A] ++ st p
          ++ g v ++ g d ++ [0x82] ++ st v
          ++ g d ++ c64 10 ++ [0x80] ++ st d
          ++ g d ++ [0x50] ++ bri 1 ++ br 0
      ]]
    ++ g p

-- | JSON fixture adaptation: 1500 compact objects emitted procedurally,
-- all integers folded by a byte scanner, then a canonical re-render
-- whose bytes are folded; leaves (parsedSum, renderSum). Locals:
-- i,p(i32), x,sum,rsum(i64), b,num,flag(i32), end(i32), plus emitDec's
-- p,v,d,t mapped to locals 8..11.
kJson :: W
kJson =
  c32 aArr ++ st 1 ++ c32 0 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 1500 ++ [0x4E] ++ bri 1
        ++ g 1 ++ c32 0x7B ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x22 ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x69 ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x64 ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x22 ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x3A ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 0 ++ [0xAD] ++ st 9 ++ g 1 ++ st 8 ++ emitDec 8 9 10 11 ++ st 1
        ++ g 1 ++ c32 0x2C ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x22 ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x78 ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x22 ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x3A ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 0 ++ c32 37 ++ [0x6C] ++ c32 11 ++ [0x6A] ++ c32 100000 ++ [0x70] ++ [0xAD] ++ st 9
        ++ g 1 ++ st 8 ++ emitDec 8 9 10 11 ++ st 1
        ++ g 1 ++ c32 0x7D ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 1 ++ c32 0x2C ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]
    ++ g 1 ++ st 12
    ++ c64 0 ++ st 4 ++ c64 0 ++ st 5 ++ c32 0 ++ st 6 ++ c32 aArr ++ st 7
    ++ blk btV [lop btV
      [ g 7 ++ g 12 ++ [0x4E] ++ bri 1
          ++ g 7 ++ ld8u 0 ++ st 2
          ++ g 2 ++ c32 48 ++ [0x4E] ++ g 2 ++ c32 57 ++ [0x4D] ++ [0x71]
          ++ eif btV
            [ g 5 ++ c64 10 ++ [0x7E] ++ g 2 ++ [0xAD]
                ++ c64 48 ++ [0x7D] ++ [0x7C] ++ st 5
                ++ c32 1 ++ st 6
            ]
            [ g 6 ++ eif btV [g 4 ++ g 5 ++ [0x7C] ++ st 4 ++ c64 0 ++ st 5 ++ c32 0 ++ st 6] []
            ]
          ++ g 7 ++ c32 1 ++ [0x6A] ++ st 7 ++ br 0
      ]]
    ++ g 6 ++ eif btV [g 4 ++ g 5 ++ [0x7C] ++ st 4] []
    ++ c32 (aArr + 0x8000) ++ st 1 ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 1500 ++ [0x4E] ++ bri 1
          ++ g 0 ++ [0xAD] ++ st 9 ++ g 1 ++ st 8 ++ emitDec 8 9 10 11 ++ st 1
          ++ g 1 ++ c32 0x3A ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
          ++ g 0 ++ c32 37 ++ [0x6C] ++ c32 11 ++ [0x6A] ++ c32 100000 ++ [0x70] ++ [0xAD] ++ st 9
          ++ g 1 ++ st 8 ++ emitDec 8 9 10 11 ++ st 1
          ++ g 1 ++ c32 0x2C ++ st8 0 ++ g 1 ++ c32 1 ++ [0x6A] ++ st 1
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 1 ++ st 12
    ++ c64 0 ++ st 5 ++ c32 (aArr + 0x8000) ++ st 7 ++ blk btV [lop btV
      [ g 7 ++ g 12 ++ [0x4E] ++ bri 1
          ++ g 5 ++ g 7 ++ ld8u 0 ++ [0xAD] ++ [0x7C] ++ st 5
          ++ g 7 ++ c32 1 ++ [0x6A] ++ st 7 ++ br 0
      ]]
    ++ g 4 ++ g 5

-- | Hello/backend adaptation: 256 normalized TU bytes through
-- lex/parse/codegen; result is the 512-byte emission checksum.
-- Locals: i(i32), h1,h2,sum(i64), j(i32).
kHelloBackend :: W
kHelloBackend =
  c32 0 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 256 ++ [0x4E] ++ bri 1
        ++ c32 aArr ++ g 0 ++ [0x6A]
        ++ g 0 ++ c32 37 ++ [0x6C] ++ c32 11 ++ [0x6A] ++ c32 255 ++ [0x71] ++ st8 0
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]
    ++ c64 0 ++ st 1 ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 256 ++ [0x4E] ++ bri 1
          ++ g 1 ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ c32 7 ++ [0x70]
          ++ [0xAD] ++ g 0 ++ [0xAD] ++ c64 1 ++ [0x7C] ++ [0x7E] ++ [0x7C] ++ st 1
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ g 1 ++ st 2 ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 256 ++ [0x4E] ++ bri 1
          ++ g 2 ++ c64 33 ++ [0x7E]
          ++ c32 aArr ++ g 0 ++ [0x6A] ++ ld8u 0 ++ c32 15 ++ [0x71] ++ [0xAD]
          ++ [0x7C] ++ st 2
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ c64 0 ++ st 3 ++ c32 0 ++ st 4 ++ blk btV [lop btV
      [ g 4 ++ c32 512 ++ [0x4E] ++ bri 1
          ++ g 2 ++ g 4 ++ [0xAD] ++ c64 2654435761 ++ [0x7E] ++ [0x7C] ++ c64 255 ++ [0x83] ++ st 5
          ++ c32 (aArr + 256) ++ g 4 ++ [0x6A] ++ g 5 ++ [0xA7] ++ st8 0
          ++ g 3 ++ g 5 ++ [0x7C] ++ st 3
          ++ g 4 ++ c32 1 ++ [0x6A] ++ st 4 ++ br 0
      ]]
    ++ g 3

-- | Hello/source-composite adaptation: 512-byte inline expansion with an
-- expansion marker, then a single-pass lower+emit; result differs from
-- the backend pipeline by construction. Locals: k(i32), acc(i64),
-- j(i32), cd(i64).
kHelloComposite :: W
kHelloComposite =
  c32 0 ++ st 0 ++ blk btV [lop btV
    [ g 0 ++ c32 512 ++ [0x4E] ++ bri 1
        ++ c32 (aArr + 256) ++ g 0 ++ [0x6A]
        ++ g 0 ++ c32 255 ++ [0x71] ++ c32 37 ++ [0x6C] ++ c32 11 ++ [0x6A]
        ++ c32 255 ++ [0x71] ++ g 0 ++ c32 8 ++ [0x75] ++ c32 1 ++ [0x71] ++ [0x73]
        ++ st8 0
        ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
    ]]
    ++ c64 0x14650FB0739D0383 ++ st 1
    ++ c32 0 ++ st 0 ++ blk btV [lop btV
      [ g 0 ++ c32 512 ++ [0x4E] ++ bri 1
          ++ g 1 ++ c32 (aArr + 256) ++ g 0 ++ [0x6A] ++ ld8u 0 ++ [0xAD] ++ [0x85]
          ++ c64 1099511628211 ++ [0x7E] ++ st 1
          ++ g 0 ++ c32 1 ++ [0x6A] ++ st 0 ++ br 0
      ]]
    ++ c64 0 ++ st 3
    ++ c32 0 ++ st 2 ++ blk btV [lop btV
      [ g 2 ++ c32 512 ++ [0x4E] ++ bri 1
          ++ g 3 ++ g 1 ++ g 2 ++ [0xAD] ++ c64 0x85EBCA77 ++ [0x7E] ++ [0x7C]
          ++ c64 255 ++ [0x83] ++ [0x7C] ++ st 3
          ++ g 2 ++ c32 1 ++ [0x6A] ++ st 2 ++ br 0
      ]]
    ++ g 3

-- | Complete standalone WASI module for a kernel.
liveProgram :: LiveKernel -> BS.ByteString
liveProgram LKCollatz = stdMod tK1 [] kCollatz [0x7E, 0x7E, 0x7E, 0x7E] [] 1 Nothing []
liveProgram LKFib = stdMod tK1 [tH1] (c64 26 ++ cal 5) [] [(5, [], fibH 5)] 1 Nothing []
liveProgram LKTak = stdMod tK1 [tH3] (c64 18 ++ c64 12 ++ c64 6 ++ cal 5) [] [(5, [], takH 5)] 1 Nothing []
liveProgram LKNQueens =
  stdMod tK1 [tQ] (c32 0 ++ cal 5) [] [(5, [0x7E, 0x7F, 0x7F, 0x7F, 0x7F], queensH 5 10)] 1 Nothing []
liveProgram LKRbTree =
  stdMod tK2 [tWalk, tReo, tRot, tPair] (rbKernel 5 6) [0x7F, 0x7F, 0x7F, 0x7F, 0x7F, 0x7E]
    [(5, [0x7E, 0x7E, 0x7E, 0x7E], walkH 5 (L.encodeS33 8)), (6, [0x7F, 0x7F, 0x7F], reoH 7 8),
     (7, [0x7F], rotLH), (7, [0x7F], rotRH)] 2 Nothing []
liveProgram LKTailSum = stdMod tH2 [] kTailSum [] [] 1 Nothing (c64 0 ++ c64 1)
liveProgram LKIntTailSum = stdMod tH2 [] kIntTailSum [] [] 1 Nothing (c64 0 ++ c64 1000000)
liveProgram LKFusion = stdMod tK1 [] (fusedLoop (g 0 ++ c64 1 ++ [0x7C])) [0x7E, 0x7E] [] 1 Nothing []
liveProgram LKOpaquePap =
  stdMod tK1 [tH1] (fusedLoop (g 0 ++ c32 0 ++ ci 5 0)) [0x7E, 0x7E] [(5, [], kMapIncr)] 1 (Just 5) []
liveProgram LKThunkSieve = stdMod tK1 [] (kSieve 20000) [0x7F, 0x7F, 0x7F, 0x7F] [] 1 Nothing []
liveProgram LKWordDirect =
  stdMod tK1 [] (iter1e6 (c64 x0Word ++ st 0) wordStep) [0x7E, 0x7E, 0x7F] [] 1 Nothing []
liveProgram LKWordWrapper =
  stdMod tK1 [tH1] (iter1e6 (c64 x0Word ++ st 0) (g 0 ++ cal 5 ++ st 0)) [0x7E, 0x7E, 0x7F]
    [(5, [0x7E], kWordStepRet)] 1 Nothing []
liveProgram LKCarryOverflow = stdMod tK2 [] kCarry [0x7E, 0x7E, 0x7E, 0x7F, 0x7E] [] 2 Nothing []
liveProgram LKDivMod = stdMod tK1 [] kDivMod [0x7E, 0x7E, 0x7E, 0x7E] [] 1 Nothing []
liveProgram LKByteEq = stdMod tK1 [] kByteEq [0x7F, 0x7F] [] 1 Nothing []
liveProgram LKByteFirstDiff = stdMod tK1 [] (kByteDiff 0 12) [0x7F, 0x7E] [] 1 Nothing []
liveProgram LKByteLastDiff = stdMod tK1 [] (kByteDiff 4095 231) [0x7F, 0x7E] [] 1 Nothing []
liveProgram LKByteCopy = stdMod tK1 [] kByteCopy [0x7F, 0x7E, 0x7F] [] 1 Nothing []
liveProgram LKAddrScan = stdMod tK2 [] kAddrScan [0x7F, 0x7E, 0x7E, 0x7F] [] 2 Nothing []
liveProgram LKNofibTak = stdMod tK1 [tH3] (c64 24 ++ c64 16 ++ c64 8 ++ cal 5) [] [(5, [], takH 5)] 1 Nothing []
liveProgram LKFibHeaps =
  stdMod tK1 [tMeld, tMrg] (kFibHeaps 5 6) [0x7F, 0x7F, 0x7F, 0x7E, 0x7E, 0x7F, 0x7F]
    [(5, [], meldH), (6, [0x7F], mrgH 6)] 1 Nothing []
liveProgram LKQueens =
  stdMod tK1 [tQ] (c32 0 ++ cal 5) [] [(5, [0x7E, 0x7F, 0x7F, 0x7F, 0x7F], queensH 5 11)] 1 Nothing []
liveProgram LKNPrimes =
  stdMod tK1 [] kNPrimes [0x7F, 0x7F, 0x7F, 0x7F, 0x7F, 0x7F] [] 1 Nothing []
liveProgram LKWheelSieve = stdMod tK1 [] kWheel [0x7F, 0x7F, 0x7E] [] 1 Nothing []
liveProgram LKBernoulli =
  stdMod tK2 [tH2] (bernK 5) [0x7F, 0x7F, 0x7F, 0x7E, 0x7E, 0x7E, 0x7E, 0x7E, 0x7E]
    [(5, [0x7E, 0x7E, 0x7E], gcdH)] 2 Nothing []
liveProgram LKDigitsE = stdMod tK1 [] kDigitsE [0x7E, 0x7E, 0x7F] [] 1 Nothing []
liveProgram LKIntegrate = stdMod tK1 [] kIntegrate [0x7E, 0x7E, 0x7F] [] 1 Nothing []
liveProgram LKRfib = stdMod tK1 [tH1] (c64 25 ++ cal 5) [] [(5, [], rfibH 5)] 1 Nothing []
liveProgram LKExp3_8 =
  stdMod tK1 [] (iterCount 8000000 (c64 1 ++ st 0) (g 0 ++ c64 3 ++ [0x7E] ++ st 0)) [0x7E, 0x7E, 0x7F] [] 1 Nothing []
liveProgram LKAckermann = stdMod tK1 [tH2] (c64 3 ++ c64 6 ++ cal 5) [] [(5, [], ackH 5)] 1 Nothing []
liveProgram LKX2n1 =
  stdMod tK1 [] (iter1e6 (c64 1 ++ st 0) (g 0 ++ g 0 ++ [0x7C] ++ c64 1 ++ [0x7C] ++ st 0))
    [0x7E, 0x7E, 0x7F] [] 1 Nothing []
liveProgram LKBignumArith = stdMod tK1 [] kBignumArith [0x7E, 0x7F] [] 1 Nothing []
liveProgram LKBignumShow = stdMod tK1 [] (kShowPow2 160 128 ++ st 1 ++ [0x1A] ++ g 1) [0x7E, 0x7E, 0x7E, 0x7F, 0x7F, 0x7E] [] 1 Nothing []
liveProgram LKBignumSentinel =
  stdMod tK1 [] (kShowPow2 576 512 ++ [0x1A]) [0x7E, 0x7E, 0x7E, 0x7F, 0x7F, 0x7E] [] 1 Nothing []
liveProgram LKByteBuilder =
  stdMod tK2 [tArrI8] kByteBuilder
    [0x7F, 0x7F, 0x7F, 0x7F, 0x7E, 0x7E, 0x63, 5, 0x63, 5, 0x7F, 0x7F] [] 2 Nothing []
liveProgram LKAtomicCas = stdMod tK1 [] kAtomicCas [0x7E, 0x7F, 0x7F, 0x7E, 0x7E] [] 1 Nothing []
liveProgram LKExcSync =
  stdMod tK1 [tH1] kExcSync [0x7E, 0x7F] [(5, [0x7E], syncFrame 5)] 1 Nothing []
liveProgram LKExcAsync = stdMod tK1 [] kExcAsync [0x7E, 0x7F, 0x7E, 0x7E, 0x7E] [] 1 Nothing []
liveProgram LKExcCancel =
  stdMod tK1 [tH2, tH2] (c64 0 ++ c64 8000 ++ c64 0 ++ cal 5 ++ [0x7D]) []
    [(5, [0x7E, 0x7E], kBounce 6), (6, [0x7E, 0x7E], kBounce 5)] 1 Nothing []
liveProgram LKFfiUnsafe =
  stdMod tK1 [tH1] kFfiUnsafe [0x7E, 0x7F] [(5, [], kTransform)] 1 Nothing []
liveProgram LKFfiSafe =
  stdMod tK1 [tH1] kFfiSafe [0x7E, 0x7F, 0x7E, 0x7E] [(5, [], kTransform)] 1 Nothing []
liveProgram LKFfiCallback =
  stdMod tK1 [tH1] kFfiCallback [0x7E, 0x7F] [(5, [], kHsCallback)] 1 (Just 5) []
liveProgram LKFfiFinalize = stdMod tK1 [] kFfiFinalize [0x7E, 0x7F, 0x7E, 0x7E] [] 1 Nothing []
liveProgram LKMvarPing = stdMod tK1 [] kMvarPing [0x7E, 0x7F] [] 1 Nothing []
liveProgram LKStmBank = stdMod tK2 [] kStmBank [0x7F, 0x7F, 0x7F, 0x7E, 0x7E, 0x7E] [] 2 Nothing []
liveProgram LKThreadEnum = stdMod tK1 [] kThreadEnum [0x7F, 0x7F, 0x7E, 0x7E, 0x7F] [] 1 Nothing []
liveProgram LKThreadRing = stdMod tK1 [] kThreadRing [0x7E, 0x7F, 0x7F, 0x7E] [] 1 Nothing []
liveProgram LKCompileGraph = stdMod tK1 [] kCompileGraph [0x7E, 0x7F, 0x7F] [] 1 Nothing []
liveProgram LKJson =
  stdMod tK2 [] kJson [0x7F, 0x7F, 0x7F, 0x7E, 0x7E, 0x7E, 0x7F, 0x7F, 0x7F, 0x7E, 0x7E, 0x7F, 0x7F]
    [] 2 Nothing []
liveProgram LKHelloBackend = stdMod tK1 [] kHelloBackend [0x7F, 0x7E, 0x7E, 0x7E, 0x7F, 0x7E] [] 1 Nothing []
liveProgram LKHelloComposite = stdMod tK1 [] kHelloComposite [0x7F, 0x7E, 0x7F, 0x7E] [] 1 Nothing []

-- | @(lib.wasm, app.wasm)@: lib exports lib_add/lib_square with no
-- imports; app imports them as @lib.*@ plus WASI fd_write and prints
-- @lib_square 6 + lib_add 40 2@ (= 78).
multiModulePair :: (BS.ByteString, BS.ByteString)
multiModulePair = (lib, app)
 where
  magic = [0, 0x61, 0x73, 0x6D, 1, 0, 0, 0]
  lib =
    BS.pack
      ( magic ++ sec 1 (u 2 ++ tH2 ++ tH1) ++ sec 3 (u 2 ++ u 0 ++ u 1)
          ++ sec 7
            ( u 2 ++ L.encodeName "lib_add" ++ [0] ++ u 0 ++ L.encodeName "lib_square" ++ [0]
                ++ u 1
            )
          ++ sec 10
            ( u 2 ++ L.encodeVec (mkLoc [] ++ g 0 ++ g 1 ++ [0x7C] ++ [0x0B])
                ++ L.encodeVec (mkLoc [] ++ g 0 ++ g 0 ++ [0x7E] ++ [0x0B])
            )
      )
  appTys = [tH2, tH1, tFd, tWr, tPr, tV]
  appStart =
    c32 aSpc ++ c32 32 ++ st8 0 ++ c32 aNl ++ c32 10 ++ st8 0
      ++ c64 6 ++ cal 1 ++ c64 40 ++ c64 2 ++ cal 0 ++ [0x7C] ++ cal 4
      ++ c32 aNl ++ c32 1 ++ cal 3
  app =
    BS.pack
      ( magic ++ sec 1 (u 6 ++ concat appTys)
          ++ sec 2
            ( u 3 ++ L.encodeName "lib" ++ L.encodeName "lib_add" ++ [0] ++ u 0
                ++ L.encodeName "lib" ++ L.encodeName "lib_square" ++ [0] ++ u 1
                ++ L.encodeName "wasi_snapshot_preview1" ++ L.encodeName "fd_write" ++ [0] ++ u 2
            )
          ++ sec 3 (u 3 ++ u 3 ++ u 4 ++ u 5)
          ++ sec 5 (u 1 ++ [1] ++ u 2 ++ u 2)
          ++ sec 7 (u 2 ++ L.encodeName "memory" ++ [2] ++ u 0 ++ L.encodeName "_start" ++ [0] ++ u 5)
          ++ sec 10
            ( u 3 ++ L.encodeVec (mkLoc [] ++ wWrite 2 ++ [0x0B])
                ++ L.encodeVec (mkLoc [0x7E, 0x7F, 0x7E] ++ wPrint 3 ++ [0x0B])
                ++ L.encodeVec (mkLoc [] ++ appStart ++ [0x0B])
            )
      )

-- | Both WASI imports present with exact signatures.
wasiImportsOk :: BS.ByteString -> Bool
wasiImportsOk bs = all (`BS.isInfixOf` bs) pats
 where
  pats =
    [ BS.pack (L.encodeName "wasi_snapshot_preview1")
    , BS.pack (L.encodeName "fd_write")
    , BS.pack (L.encodeName "clock_time_get")
    , BS.pack tFd
    , BS.pack tClk
    ]

-- | Section-aware scan of the code section for the return_call opcode.
-- Note: this finds raw 0x12 bytes in code payloads; a 0x12 occurring
-- inside an immediate would also match, which is acceptable here since
-- our emitters never emit such immediates except as real opcodes.
hasReturnCall :: BS.ByteString -> Bool
hasReturnCall bs
  | BS.length bs < 8 = False
  | BS.take 4 bs /= BS.pack [0, 0x61, 0x73, 0x6D] = False
  | otherwise = go 8
 where
  go off
    | off >= BS.length bs = False
    | otherwise = case L.decodeU32 bs (off + 1) of
        Left _ -> False
        Right (sz, nx) ->
          let end = nx + fromIntegral sz
          in if BS.index bs off == 10
            then 0x12 `BS.elem` BS.take (fromIntegral sz) (BS.drop nx bs) || go end
            else go end

-- | True when the export section names "memory" as a memory export.
memoryExported :: BS.ByteString -> Bool
memoryExported bs = BS.pack (L.encodeName "memory" ++ [0x02, 0x00]) `BS.isInfixOf` bs
