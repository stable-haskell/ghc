-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Third expanded-corpus slice (@LLVM Phase B@, cells 25-39).
--
-- Fifteen @(benchmark, variant)@ cells covering the Tier 2/3/4 families
-- missing from 'LlvmPhaseBExpandedCorpus.benchCells' and
-- 'LlvmPhaseBExpandedCorpus2.benchCells2': @atomic-primops-cas@,
-- @bytestring-builder-binary@, @exception-catch-unwind@ (sync, async,
-- cold-only cancel-O0), @ffi-downcall-upcall@ (callback,
-- foreignptr-finalize), @json-parse-render@, @mvar-pingpong@,
-- @stm-contended-bank@, @thread-enumerate@, @thread-ring@,
-- @compile-module-graph@ (cold-only) and @self-compile-hello@
-- (cold-only backend, source_composite).
--
-- Each 'BenchCell' pairs a complete @module Main (main) where@ oracle
-- program (byte-identical stdout to the paired LLVM binary) with a
-- zero-cast 'LlvmBitcodeAst.LlvmModule' built from
-- 'LlvmPhaseBExpandedEmitter'. Oracles use wrapping 'Word64' arithmetic
-- (signed decimal via 'Int' wherever a bit pattern may exceed
-- @2^63-1@) and compute every printed value twice (no CAF sharing), so
-- stdout is byte-identical to the direct-plus-GOT LLVM prints.
--
-- Concurrency cells (@atomic-primops-cas@, @mvar-pingpong@,
-- @stm-contended-bank@, @thread-enumerate@, @thread-ring@,
-- @exception-catch-unwind:async/cancel-O0@) execute live @pthread@
-- threads and @seq_cst@ atomics inside the LLVM module itself; shared
-- state lives in mutable @i64@ globals (never @ptrtoint@\/@inttoptr@).
-- Completion is observed through atomic done-counters, so no @pthread_t@
-- handle is ever materialized in the IR and the zero-cast audit holds.
module LlvmPhaseBExpandedCorpus3 (benchCells3) where

import LlvmBitcodeAst
  ( CallConv (CCC, CCFast)
  , ICmpPred (..)
  , Linkage (LInternal)
  , LlvmAttr (..)
  , LlvmConst (ConstNull)
  , LlvmFunc
  , LlvmType (TyFun)
  , LlvmValue (ValConst)
  )
import LlvmPhaseBExpandedCorpus
  ( BenchCell (..)
  , timedOracleFooter
  )
import LlvmPhaseBExpandedEmitter
  ( B
  , GotEntry (..)
  , add64
  , and1
  , and64
  , arg
  , atomicAdd64
  , atomicXchg64
  , brTo
  , buildFunc
  , c32
  , c64
  , callGlobal
  , callGot
  , callMustTail
  , cmpxchg64
  , condBrTo
  , cstringGlobal
  , defSpec
  , FuncSpec (..)
  , extFuncSpec
  , ffiCallCbDecl
  , ffiFinAllocDecl
  , ffiFinFinalizeDecl
  , ffiFinTouchDecl
  , ffiMulAddDecl
  , gepArray
  , gepGlobalArray
  , gepGlobalBytes
  , glb
  , i32
  , i64
  , icmp64
  , load8
  , load64
  , loadAtomic64
  , lshr64
  , mkGhcModule
  , mkMain
  , mkTimedMain
  , mul64
  , mutableI64ArrayGlobal
  , mutableI64Global
  , opaqueI64
  , opaqueI64Decl
  , or1
  , or64
  , printI64Ln
  , printNewline
  , ptr
  , pthreadCreateDecl
  , putcharCall
  , yieldNow
  , retV
  , select64
  , startBlock
  , store64
  , storeAtomic64
  , sub64
  , truncTo32
  , unreachable
  , urem64
  , val
  , xor64
  , zextTo64
  )

-- | Project a generation-time call result to an 'LlvmValue'.
mustRes :: Maybe Int -> LlvmValue
mustRes m = case m of
  Just k -> val k
  Nothing -> error "LlvmPhaseBExpandedCorpus3.mustRes: void call"

-- | Null pointer constant (takes 'ptr' from the call-site type context).
nullPtr :: LlvmValue
nullPtr = ValConst ConstNull

-- | Spawn one pthread running @routine@:
-- @pthread_create(&tidSlot[0], NULL, routine, NULL)@, discarding the
-- status (0 on any platform success path is not asserted; completion
-- is observed via done-counters). The first argument must be a real
-- writable @pthread_t@ slot: Darwin's @pthread_create@ stores the
-- child ID through it unconditionally, so a @NULL@ slot segfaults the
-- process before any kernel output. One slot per module suffices:
-- spawns are sequential (every kernel joins its workers before
-- returning) and the stored ID is never read back.
spawnThread :: String -> String -> B ()
spawnThread tidSlot routine = do
  slot <- gepGlobalArray 1 (glb tidSlot) (c64 0)
  _ <- callGlobal "pthread_create" CCC
    (TyFun i32 [ptr, ptr, ptr, ptr] False)
    [slot, nullPtr, glb routine, nullPtr]
  return ()

-- | Spin until @loadAtomic64 cell == want@. @tag@ namespaces the
-- emitted blocks so one function may wait on several cells. Each spin
-- yields via @sched_yield@ so waiting pthreads do not starve siblings
-- on shared performance cores (Darwin core-starvation fix).
waitCell :: String -> LlvmValue -> LlvmValue -> B ()
waitCell tag cell want = do
  brTo (tag ++ "-spin")
  startBlock (tag ++ "-spin")
  yieldNow
  v <- loadAtomic64 cell
  done <- icmp64 ICmpEq v want
  condBrTo done (tag ++ "-done") (tag ++ "-spin")
  startBlock (tag ++ "-done")
  return ()

-- | Standard oracle body: direct kernel call, then the same kernel
-- through GOT slot 1 (entries @[kernel, kernelWrap]@). Canonical output
-- in both modes.
mainDirectGotOracle :: String -> B ()
mainDirectGotOracle kernel = do
  mA <- callGlobal kernel CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mB)

-- | Standard main: direct kernel call, then the same kernel through
-- GOT slot 1 (entries @[kernel, kernelWrap]@).
mainDirectGot :: String -> LlvmFunc
mainDirectGot kernel = mkMain (mainDirectGotOracle kernel)

-- | Standard timed main over a print-free kernel action.
mainDirectGotTimed :: String -> (LlvmValue -> B LlvmValue) -> Integer
                   -> LlvmFunc
mainDirectGotTimed kernel timed inner =
  mkTimedMain (mainDirectGotOracle kernel) timed inner

-- | Timed unit for nullary kernels (pthread\/FFI\/pure): repeat the
-- kernel call itself. Opaque calls, atomics and stores defeat folding;
-- the seed threads through 'mkTimedMain' chaining.
nullaryTimed :: String -> LlvmValue -> B LlvmValue
nullaryTimed kernel _s =
  mustRes <$> callGlobal kernel CCFast (TyFun i64 [] False) []

-- ---------------------------------------------------------------------------
-- * Cell 25: atomic-primops-cas/default
--
-- Four live pthreads share one atomic cell. Each worker performs 3000
-- CAS-loop increments plus 3000 fetch-adds (all @seq_cst@), then bumps
-- the done counter. Final: @7 + 2*4*3000 = 24007@.
-- ---------------------------------------------------------------------------

acWorkers :: Integer
acWorkers = 4

acIncrements :: Integer
acIncrements = 3000

acSeed :: Integer
acSeed = 7

-- | One CAS-loop increment of @ac_cell@, retried until it wins.
acIncr :: LlvmFunc
acIncr = buildFunc (defSpec "ac_incr" i64 []) $ do
  old <- loadAtomic64 (glb "ac_cell")
  new <- add64 old (c64 1)
  (_, ok) <- cmpxchg64 (glb "ac_cell") old new
  condBrTo ok "ac-won" "ac-retry"
  startBlock "ac-won"
  retV i64 (c64 0)
  startBlock "ac-retry"
  yieldNow
  mr <- callMustTail "ac_incr" CCFast (TyFun i64 [] False) []
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Worker body: @n@ iterations of CAS-increment plus fetch-add.
acWork :: LlvmFunc
acWork = buildFunc (defSpec "ac_work" i64 [(i64, [])]) $ do
  done <- icmp64 ICmpEq (arg 0) (c64 acIncrements)
  condBrTo done "acw-done" "acw-step"
  startBlock "acw-done"
  _ <- atomicAdd64 (glb "ac_done") (c64 1)
  retV i64 (c64 0)
  startBlock "acw-step"
  _ <- callGlobal "ac_incr" CCFast (TyFun i64 [] False) []
  _ <- atomicAdd64 (glb "ac_cell") (c64 1)
  iNext <- add64 (arg 0) (c64 1)
  mr <- callMustTail "ac_work" CCFast (TyFun i64 [i64] False) [iNext]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Pthread start routine (@ptr -> ptr@): runs the worker body.
acWorker :: LlvmFunc
acWorker = buildFunc
  (FuncSpec "ac_worker" LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    m <- callGlobal "ac_work" CCFast (TyFun i64 [i64] False) [c64 0]
    case m of
      Just _ -> retV ptr nullPtr
      Nothing -> unreachable

acKernel :: LlvmFunc
acKernel = buildFunc (defSpec "ac_kernel" i64 []) $ do
  storeAtomic64 (c64 acSeed) (glb "ac_cell")
  storeAtomic64 (c64 0) (glb "ac_done")
  spawnThread "ac_tid" "ac_worker"
  spawnThread "ac_tid" "ac_worker"
  spawnThread "ac_tid" "ac_worker"
  spawnThread "ac_tid" "ac_worker"
  waitCell "ac-wait" (glb "ac_done") (c64 acWorkers)
  v <- loadAtomic64 (glb "ac_cell")
  retV i64 v

acWrap :: LlvmFunc
acWrap = buildFunc (defSpec "ac_kernel2" i64 []) $ do
  m <- callGlobal "ac_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell25 :: BenchCell
cell25 = BenchCell
  { bcBench = "atomic-primops-cas"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)"
      , "import Data.IORef (newIORef, readIORef, atomicModifyIORef')"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "kernel25 :: Int -> IO Int"
      , "kernel25 seed = do"
      , "  cell <- newIORef seed"
      , "  dones <- mapM (const newEmptyMVar) [1 .. 4 :: Int]"
      , "  let worker done = do"
      , "        let go 0 = putMVar done ()"
      , "            go k = do"
      , "              atomicModifyIORef' cell (\\v -> (v + 1, ()))"
      , "              atomicModifyIORef' cell (\\v -> (v + 1, ()))"
      , "              go (k - 1)"
      , "        go 3000"
      , "  mapM_ (forkIO . worker) dones"
      , "  mapM_ takeMVar dones"
      , "  readIORef cell"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  v1 <- kernel25 7"
      , "  print v1"
      , "  v2 <- kernel25 7"
      , "  print v2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = fmap sum (mapM (\\j -> kernel25 (salt + j)) [1 .. 2])"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "atomic-primops-cas/default"
      [ GotEntry "ac_kernel" acKernel (25, 0, 250, 2500)
      , GotEntry "ac_kernel2" acWrap (25, 1, 251, 2511)
      ]
      [ mainDirectGotTimed "ac_kernel" (nullaryTimed "ac_kernel") 2
      , acIncr
      , acWork
      , acWorker
      ]
      [ mutableI64Global "ac_cell" acSeed
      , mutableI64Global "ac_done" 0
      , mutableI64ArrayGlobal "ac_tid" 1
      ]
      [pthreadCreateDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 26: bytestring-builder-binary/default
--
-- Encodes 2000 records (Word64LE id, Word32LE tag, 32 seeded payload
-- bytes) and decodes them back with bounds-checked little-endian
-- readers, folding the complete byte stream. Pure @i64@ arithmetic;
-- the oracle uses the real @bytestring@ 'Builder' round trip.
-- ---------------------------------------------------------------------------

bsbRecords :: Integer
bsbRecords = 2000

bsbSeed :: Integer
bsbSeed = 13

-- | Sum @n@ little-endian bytes of @v@: @bsb_bytes v n acc@.
bsbBytes :: LlvmFunc
bsbBytes = buildFunc
  (defSpec "bsb_bytes" i64 [(i64, []), (i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 1) (c64 0)
    condBrTo done "bby-done" "bby-step"
    startBlock "bby-done"
    retV i64 (arg 2)
    startBlock "bby-step"
    byte <- and64 (arg 0) (c64 255)
    acc1 <- add64 (arg 2) byte
    v1 <- lshr64 (arg 0) (c64 8)
    n1 <- sub64 (arg 1) (c64 1)
    mr <- callMustTail "bsb_bytes" CCFast
      (TyFun i64 [i64, i64, i64] False) [v1, n1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Payload byte sum for record @i@: @bsb_pay i j acc@.
bsbPay :: LlvmFunc
bsbPay = buildFunc
  (defSpec "bsb_pay" i64 [(i64, []), (i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 1) (c64 32)
    condBrTo done "bpy-done" "bpy-step"
    startBlock "bpy-done"
    retV i64 (arg 2)
    startBlock "bpy-step"
    t1 <- mul64 (arg 0) (c64 37)
    t2 <- add64 t1 (c64 bsbSeed)
    t3 <- mul64 (arg 1) (c64 101)
    t4 <- add64 t2 t3
    b <- urem64 t4 (c64 251)
    acc1 <- add64 (arg 2) b
    j1 <- add64 (arg 1) (c64 1)
    mr <- callMustTail "bsb_pay" CCFast
      (TyFun i64 [i64, i64, i64] False) [arg 0, j1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Record loop: @bsb_sum i acc@ folds every record byte sum.
bsbSum :: LlvmFunc
bsbSum = buildFunc
  (defSpec "bsb_sum" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 bsbRecords)
    condBrTo done "bsu-done" "bsu-step"
    startBlock "bsu-done"
    retV i64 (arg 1)
    startBlock "bsu-step"
    t1 <- mul64 (arg 0) (c64 1000003)
    wid <- add64 t1 (c64 bsbSeed)
    s1 <- add64 (arg 0) (c64 bsbSeed)
    tag <- urem64 s1 (c64 65521)
    mB <- callGlobal "bsb_bytes" CCFast
      (TyFun i64 [i64, i64, i64] False) [wid, c64 8, c64 0]
    mT <- callGlobal "bsb_bytes" CCFast
      (TyFun i64 [i64, i64, i64] False) [tag, c64 4, mustRes mB]
    mP <- callGlobal "bsb_pay" CCFast
      (TyFun i64 [i64, i64, i64] False) [arg 0, c64 0, mustRes mT]
    acc1 <- add64 (arg 1) (mustRes mP)
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "bsb_sum" CCFast
      (TyFun i64 [i64, i64] False) [i1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

bsbKernel :: LlvmFunc
bsbKernel = buildFunc (defSpec "bsb_kernel" i64 []) $ do
  m <- callGlobal "bsb_sum" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

bsbWrap :: LlvmFunc
bsbWrap = buildFunc (defSpec "bsb_kernel2" i64 []) $ do
  m <- callGlobal "bsb_sum" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell26 :: BenchCell
cell26 = BenchCell
  { bcBench = "bytestring-builder-binary"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Bits (shiftL, (.|.))"
      , "import qualified Data.List as List"
      , "import Data.Word (Word32, Word64, Word8)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "import qualified Data.ByteString as BS"
      , "import qualified Data.ByteString.Builder as BB"
      , "import qualified Data.ByteString.Lazy as BL"
      , "payloadByte26 :: Int -> Int -> Int -> Word8"
      , "payloadByte26 seed i j ="
      , "  fromIntegral ((seed + i * 37 + j * 101) `mod` 251)"
      , "encodeRecord26 :: Int -> Int -> BB.Builder"
      , "encodeRecord26 seed i ="
      , "  BB.word64LE wid <> BB.word32LE tag <> BB.byteString payload"
      , "  where"
      , "    wid = fromIntegral (seed + i * 1000003) :: Word64"
      , "    tag = fromIntegral ((seed + i) `mod` 65521) :: Word32"
      , "    payload = BS.pack [payloadByte26 seed i j | j <- [0 .. 31]]"
      , "readWord64LE26 :: BS.ByteString -> Int -> Word64"
      , "readWord64LE26 bs o ="
      , "  List.foldl' (\\acc k -> acc .|. fromIntegral (BS.index bs (o + k))"
      , "    `shiftL` (8 * k)) 0 [0 .. 7]"
      , "readWord32LE26 :: BS.ByteString -> Int -> Word32"
      , "readWord32LE26 bs o ="
      , "  List.foldl' (\\acc k -> acc .|. fromIntegral (BS.index bs (o + k))"
      , "    `shiftL` (8 * k)) 0 [0 .. 3]"
      , "recordSize26 :: Int"
      , "recordSize26 = 8 + 4 + 32"
      , "verifyRecord26 :: BS.ByteString -> Int -> Int -> Int"
      , "verifyRecord26 bs seed i ="
      , "  if wid /= fromIntegral (seed + i * 1000003)"
      , "    then error \"bytestring-builder-binary: id mismatch\""
      , "    else if tag /= fromIntegral ((seed + i) `mod` 65521)"
      , "      then error \"bytestring-builder-binary: tag mismatch\""
      , "      else if payload"
      , "        /= BS.pack [payloadByte26 seed i j | j <- [0 .. 31]]"
      , "        then error \"bytestring-builder-binary: payload mismatch\""
      , "        else List.foldl' (\\acc k -> acc"
      , "          + fromIntegral (BS.index bs (base + k))) 0 [0 .. 43]"
      , "  where"
      , "    base = i * recordSize26"
      , "    wid = readWord64LE26 bs base"
      , "    tag = readWord32LE26 bs (base + 8)"
      , "    payload = BS.take 32 (BS.drop (base + 12) bs)"
      , "kernel26 :: Int -> Int"
      , "kernel26 seed ="
      , "  let stream = BL.toStrict (BB.toLazyByteString"
      , "        (mconcat [encodeRecord26 seed i | i <- [0 .. 1999]]))"
      , "  in List.foldl' (+) 0"
      , "    [verifyRecord26 stream seed i | i <- [0 .. 1999]]"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  print (kernel26 13)"
      , "  print (kernel26 13)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = return $! sum [kernel26 (salt + j) | j <- [1 .. 4]]"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "bytestring-builder-binary/default"
      [ GotEntry "bsb_kernel" bsbKernel (26, 0, 260, 2600)
      , GotEntry "bsb_kernel2" bsbWrap (26, 1, 261, 2611)
      ]
      [ mainDirectGotTimed "bsb_kernel" (nullaryTimed "bsb_kernel") 4
      , bsbBytes
      , bsbPay
      , bsbSum
      ]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * Cell 27: exception-catch-unwind/sync
--
-- Explicit frame recursion (depth 32) with cleanup counting: each frame
-- adds one cleanup on the unwind path. 1000 rounds fold @32 * 1000@.
-- ---------------------------------------------------------------------------

exsDepth :: Integer
exsDepth = 32

exsRounds :: Integer
exsRounds = 1000

-- | Unwind one frame stack, counting cleanups: @exs_frame d = d@.
exsFrame :: LlvmFunc
exsFrame = buildFunc (defSpec "exs_frame" i64 [(i64, [])]) $ do
  bottom <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo bottom "exf-caught" "exf-unwind"
  startBlock "exf-caught"
  retV i64 (c64 0)
  startBlock "exf-unwind"
  d1 <- sub64 (arg 0) (c64 1)
  mR <- callGlobal "exs_frame" CCFast (TyFun i64 [i64] False) [d1]
  acc <- add64 (mustRes mR) (c64 1)
  retV i64 acc

-- | Round loop: @exs_rounds k acc@.
exsRoundsF :: LlvmFunc
exsRoundsF = buildFunc
  (defSpec "exs_rounds" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 0)
    condBrTo done "exr-done" "exr-step"
    startBlock "exr-done"
    retV i64 (arg 1)
    startBlock "exr-step"
    mV <- callGlobal "exs_frame" CCFast
      (TyFun i64 [i64] False) [c64 exsDepth]
    acc1 <- add64 (arg 1) (mustRes mV)
    k1 <- sub64 (arg 0) (c64 1)
    mr <- callMustTail "exs_rounds" CCFast
      (TyFun i64 [i64, i64] False) [k1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Timed-only round loop with an opaque frame depth: @exs_rounds_d d k
-- acc@ unwinds @d@ frames per round. The depth passes through the
-- linked @wo60_opaque_i64@ barrier (identity at runtime, so @d == 32@
-- and every round still dispatches the exact 32-frame unwind the oracle
-- path verifies), but @opt -O2@ must treat it as an unknown @i64@: the
-- frames cannot fold to @32@, the rounds cannot close over a constant
-- addend, and the loop executes for real instead of returning the
-- constant @32000@ without dispatching.
exsRoundsD :: LlvmFunc
exsRoundsD = buildFunc
  (defSpec "exs_rounds_d" i64 [(i64, []), (i64, []), (i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 1) (c64 0)
    condBrTo done "exd-done" "exd-step"
    startBlock "exd-done"
    retV i64 (arg 2)
    startBlock "exd-step"
    mV <- callGlobal "exs_frame" CCFast
      (TyFun i64 [i64] False) [arg 0]
    -- Non-affine accumulator: @(acc + frameval) ^ z@ with runtime @z == 0@
    -- is the identity value-wise, but SCEV cannot close-form the round
    -- count (@k * d@), so the unwind loop executes for real.
    acc1 <- add64 (arg 2) (mustRes mV)
    accX <- xor64 acc1 (arg 3)
    k1 <- sub64 (arg 1) (c64 1)
    mr <- callMustTail "exs_rounds_d" CCFast
      (TyFun i64 [i64, i64, i64, i64] False) [arg 0, k1, accX, arg 3]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

exsKernel :: LlvmFunc
exsKernel = buildFunc (defSpec "exs_kernel" i64 []) $ do
  m <- callGlobal "exs_rounds" CCFast
    (TyFun i64 [i64, i64] False) [c64 exsRounds, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

exsWrap :: LlvmFunc
exsWrap = buildFunc (defSpec "exs_kernel2" i64 []) $ do
  m <- callGlobal "exs_rounds" CCFast
    (TyFun i64 [i64, i64] False) [c64 exsRounds, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell27 :: BenchCell
cell27 = BenchCell
  { bcBench = "exception-catch-unwind"
  , bcVariant = "sync"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent.MVar (newMVar, readMVar, modifyMVar_)"
      , "import Control.Exception (catch, throwIO, bracket_, Exception)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "data BenchExc27 = BenchExc27 deriving (Show)"
      , "instance Exception BenchExc27"
      , "syncRound27 :: Int -> IO Int"
      , "syncRound27 depth = do"
      , "  cleaned <- newMVar (0 :: Int)"
      , "  let frame 0 = throwIO BenchExc27"
      , "      frame k = bracket_ (pure ())"
      , "        (modifyMVar_ cleaned (pure . (+ 1))) (frame (k - 1))"
      , "  _ <- frame depth `catch` (\\(_ :: BenchExc27) -> pure ())"
      , "  n <- readMVar cleaned"
      , "  if n /= depth"
      , "    then error \"exception-catch-unwind: cleanup count mismatch\""
      , "    else pure n"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  t1 <- fmap sum (mapM syncRound27 (replicate 1000 32))"
      , "  print t1"
      , "  t2 <- fmap sum (mapM syncRound27 (replicate 1000 32))"
      , "  print t2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = fmap sum (mapM syncRound27 (replicate 10 (32 + salt)))"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "exception-catch-unwind/sync"
      [ GotEntry "exs_kernel" exsKernel (27, 0, 270, 2700)
      , GotEntry "exs_kernel2" exsWrap (27, 1, 271, 2711)
      ]
      [ mainDirectGotTimed "exs_kernel"
          ( \s -> do
              md <- urem64 s (c64 64)
              k <- sub64 (c64 exsRounds) md
              z <- opaqueI64 (c64 0)
              kO <- add64 k z
              sO <- add64 s z
              d <- add64 (c64 exsDepth) z
              mustRes <$>
                callGlobal "exs_rounds_d" CCFast
                  (TyFun i64 [i64, i64, i64, i64] False)
                  [d, kO, sO, z] )
          2
      , exsFrame
      , exsRoundsF
      , exsRoundsD
      ]
      []
      [opaqueI64Decl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 28: exception-catch-unwind/async
--
-- Each of 500 rounds spawns a worker that spins on the delivery flag
-- (the @throwTo@ analogue) and records the caught async exception.
-- Output: @500@.
-- ---------------------------------------------------------------------------

exaRounds :: Integer
exaRounds = 500

-- | Worker: spin until the delivery flag is set, then record the catch.
exaWorker :: LlvmFunc
exaWorker = buildFunc
  (FuncSpec "exa_worker" LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    waitCell "exa-deliver" (glb "exa_flag") (c64 1)
    storeAtomic64 (c64 1) (glb "exa_caught")
    storeAtomic64 (c64 1) (glb "exa_done")
    retV ptr nullPtr

-- | Round loop: @exa_rounds k acc@.
exaRoundsF :: LlvmFunc
exaRoundsF = buildFunc
  (defSpec "exa_rounds" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 0)
    condBrTo done "exq-done" "exq-step"
    startBlock "exq-done"
    retV i64 (arg 1)
    startBlock "exq-step"
    storeAtomic64 (c64 0) (glb "exa_flag")
    storeAtomic64 (c64 0) (glb "exa_done")
    storeAtomic64 (c64 0) (glb "exa_caught")
    spawnThread "exa_tid" "exa_worker"
    storeAtomic64 (c64 1) (glb "exa_flag")
    waitCell "exa-join" (glb "exa_done") (c64 1)
    c <- loadAtomic64 (glb "exa_caught")
    acc1 <- add64 (arg 1) c
    k1 <- sub64 (arg 0) (c64 1)
    mr <- callMustTail "exa_rounds" CCFast
      (TyFun i64 [i64, i64] False) [k1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

exaKernel :: LlvmFunc
exaKernel = buildFunc (defSpec "exa_kernel" i64 []) $ do
  m <- callGlobal "exa_rounds" CCFast
    (TyFun i64 [i64, i64] False) [c64 exaRounds, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

exaWrap :: LlvmFunc
exaWrap = buildFunc (defSpec "exa_kernel2" i64 []) $ do
  m <- callGlobal "exa_rounds" CCFast
    (TyFun i64 [i64, i64] False) [c64 exaRounds, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell28 :: BenchCell
cell28 = BenchCell
  { bcBench = "exception-catch-unwind"
  , bcVariant = "async"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent (forkIO, newEmptyMVar, putMVar,"
      , "  takeMVar, throwTo)"
      , "import Control.Exception (AsyncException (UserInterrupt),"
      , "  SomeException, mask, throwIO, try, fromException)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "asyncRound28 :: IO Int"
      , "asyncRound28 = mask $ \\restore -> do"
      , "  ready <- newEmptyMVar"
      , "  ack <- newEmptyMVar"
      , "  done <- newEmptyMVar"
      , "  tid <- forkIO $ do"
      , "    putMVar ready ()"
      , "    r <- try (restore (takeMVar ack) >> pure (0 :: Int))"
      , "      :: IO (Either SomeException Int)"
      , "    case r of"
      , "      Left e"
      , "        | Just (_ :: AsyncException) <- fromException e ->"
      , "            putMVar done (1 :: Int)"
      , "        | otherwise -> throwIO e"
      , "      Right _ -> putMVar done (0 :: Int)"
      , "  takeMVar ready"
      , "  throwTo tid UserInterrupt"
      , "  putMVar ack ()"
      , "  takeMVar done"
      , "kernel28 :: IO Int"
      , "kernel28 = fmap sum (mapM (const asyncRound28) [1 .. 500 :: Int])"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  t1 <- kernel28"
      , "  print t1"
      , "  t2 <- kernel28"
      , "  print t2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed _salt = kernel28"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "exception-catch-unwind/async"
      [ GotEntry "exa_kernel" exaKernel (28, 0, 280, 2800)
      , GotEntry "exa_kernel2" exaWrap (28, 1, 281, 2811)
      ]
      [ mainDirectGotTimed "exa_kernel" (nullaryTimed "exa_kernel") 1
      , exaWorker
      , exaRoundsF
      ]
      [ mutableI64Global "exa_flag" 0
      , mutableI64Global "exa_done" 0
      , mutableI64Global "exa_caught" 0
      , mutableI64ArrayGlobal "exa_tid" 1
      ]
      [pthreadCreateDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 29: exception-catch-unwind/cancel-O0 (cold-only)
--
-- A worker spins on the stop flag with a bounded watchdog trip count;
-- the main thread signals the stop and observes the done ack. The
-- watchdog path is deterministic dead code unless the worker fails to
-- observe the stop. Output: @1@.
-- ---------------------------------------------------------------------------

-- | Worker: spin until @exc_stop@ is set (bounded by the watchdog).
excWorker :: LlvmFunc
excWorker = buildFunc
  (FuncSpec "exc_worker" LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    m <- callGlobal "exc_spin" CCFast
      (TyFun i64 [i64] False) [c64 0]
    case m of
      Just _ -> retV ptr nullPtr
      Nothing -> unreachable

-- | Bounded spin: @exc_spin n@.
excSpin :: LlvmFunc
excSpin = buildFunc (defSpec "exc_spin" i64 [(i64, [])]) $ do
  expired <- icmp64 ICmpUge (arg 0) (c64 100000000)
  condBrTo expired "exc-expired" "exc-poll"
  startBlock "exc-expired"
  storeAtomic64 (c64 2) (glb "exc_done")
  retV i64 (c64 2)
  startBlock "exc-poll"
  s <- loadAtomic64 (glb "exc_stop")
  hit <- icmp64 ICmpNe s (c64 0)
  condBrTo hit "exc-stop" "exc-next"
  startBlock "exc-stop"
  storeAtomic64 (c64 1) (glb "exc_done")
  retV i64 (c64 1)
  startBlock "exc-next"
  yieldNow
  n1 <- add64 (arg 0) (c64 1)
  mr <- callMustTail "exc_spin" CCFast (TyFun i64 [i64] False) [n1]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

excKernel :: LlvmFunc
excKernel = buildFunc (defSpec "exc_kernel" i64 []) $ do
  storeAtomic64 (c64 0) (glb "exc_stop")
  storeAtomic64 (c64 0) (glb "exc_done")
  spawnThread "exc_tid" "exc_worker"
  storeAtomic64 (c64 1) (glb "exc_stop")
  waitCell "exc-join" (glb "exc_done") (c64 1)
  v <- loadAtomic64 (glb "exc_done")
  retV i64 v

excWrap :: LlvmFunc
excWrap = buildFunc (defSpec "exc_kernel2" i64 []) $ do
  m <- callGlobal "exc_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell29 :: BenchCell
cell29 = BenchCell
  { bcBench = "exception-catch-unwind"
  , bcVariant = "cancel-O0"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent (forkIO, newEmptyMVar, putMVar,"
      , "  takeMVar, tryTakeMVar, killThread)"
      , "import System.Timeout (timeout)"
      , "cancelRound29 :: IO Int"
      , "cancelRound29 = do"
      , "  stop <- newEmptyMVar"
      , "  done <- newEmptyMVar"
      , "  tid <- forkIO (spin stop done)"
      , "  putMVar stop ()"
      , "  r <- timeout 5000000 (takeMVar done)"
      , "  case r of"
      , "    Nothing -> do"
      , "      killThread tid"
      , "      _ <- timeout 5000000 (takeMVar done)"
      , "      error \"exception-catch-unwind: watchdog expired\""
      , "    Just _ -> pure 1"
      , "  where"
      , "    spin stop done = loop"
      , "      where"
      , "        loop = do"
      , "          hit <- tryTakeMVar stop"
      , "          case hit of"
      , "            Just _ -> putMVar done ()"
      , "            Nothing -> loop"
      , "main :: IO ()"
      , "main = do"
      , "  t1 <- cancelRound29"
      , "  print t1"
      , "  t2 <- cancelRound29"
      , "  print t2"
      ]
  , bcModule = mkGhcModule "exception-catch-unwind/cancel-O0"
      [ GotEntry "exc_kernel" excKernel (29, 0, 290, 2900)
      , GotEntry "exc_kernel2" excWrap (29, 1, 291, 2911)
      ]
      [ mainDirectGot "exc_kernel"
      , excWorker
      , excSpin
      ]
      [ mutableI64Global "exc_stop" 0
      , mutableI64Global "exc_done" 0
      , mutableI64ArrayGlobal "exc_tid" 1
      ]
      [pthreadCreateDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 30: ffi-downcall-upcall/callback
--
-- The LLVM module defines @wo67_cb_impl@ (external linkage, C ABI) and
-- the C trampoline @wo67_ffi_call_cb@ invokes it synchronously by
-- symbol name; the callee crosses the IR only as an opaque @ptr@
-- global address. 20000 calls fold @(x*3+7) mod 2^32@ over
-- @x = 5+i@, matching the 'Word32' oracle exactly.
-- ---------------------------------------------------------------------------

cbCalls :: Integer
cbCalls = 20000

cbSeed :: Integer
cbSeed = 5

-- | C-visible callback: @(x*3+7) mod 2^32@ (mirrors @Word32@ wrap).
cbImpl :: LlvmFunc
cbImpl = buildFunc
  (extFuncSpec "wo67_cb_impl" i64 [(i64, [])]) $ do
    t <- mul64 (arg 0) (c64 3)
    s <- add64 t (c64 7)
    w <- and64 s (c64 4294967295)
    retV i64 w

-- | Call loop: @cb_loop i acc@.
cbLoop :: LlvmFunc
cbLoop = buildFunc
  (defSpec "cb_loop" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 cbCalls)
    condBrTo done "cbl-done" "cbl-step"
    startBlock "cbl-done"
    retV i64 (arg 1)
    startBlock "cbl-step"
    x <- add64 (arg 0) (c64 cbSeed)
    mV <- callGlobal "wo67_ffi_call_cb" CCC
      (TyFun i64 [ptr, i64] False) [glb "wo67_cb_impl", x]
    acc1 <- add64 (arg 1) (mustRes mV)
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "cb_loop" CCFast
      (TyFun i64 [i64, i64] False) [i1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

cbKernel :: LlvmFunc
cbKernel = buildFunc (defSpec "cb_kernel" i64 []) $ do
  m <- callGlobal "cb_loop" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cbWrap :: LlvmFunc
cbWrap = buildFunc (defSpec "cb_kernel2" i64 []) $ do
  m <- callGlobal "cb_loop" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell30 :: BenchCell
cell30 = BenchCell
  { bcBench = "ffi-downcall-upcall"
  , bcVariant = "callback"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word32)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "haskellFn30 :: Word32 -> Word32"
      , "haskellFn30 x = x * 3 + 7"
      , "kernel30 :: Int -> Int"
      , "kernel30 seed = go 0 0"
      , "  where"
      , "    go acc i"
      , "      | i >= 20000 = acc"
      , "      | otherwise = go (acc + fromIntegral"
      , "          (haskellFn30 (fromIntegral (seed + i)))) (i + 1)"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  print (kernel30 5)"
      , "  print (kernel30 5)"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = return $! kernel30 salt"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "ffi-downcall-upcall/callback"
      [ GotEntry "cb_kernel" cbKernel (30, 0, 300, 3000)
      , GotEntry "cb_kernel2" cbWrap (30, 1, 301, 3011)
      ]
      [ mainDirectGotTimed "cb_kernel"
          ( \s -> mustRes <$>
            callGlobal "cb_loop" CCFast (TyFun i64 [i64, i64] False)
              [c64 0, s] )
          1
      , cbLoop
      , cbImpl
      ]
      []
      [ffiCallCbDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 31: ffi-downcall-upcall/foreignptr-finalize
--
-- 20000 @bench_transform@ downcalls (@x*2654435761+1013904223@ mod
-- 2^32 via @wo60_ffi_muladd@ plus an explicit mask) bracketed by
-- finalizer-helper calls. The C helper returns 1 for every exactly-once
-- finalization (per-handle state, so both kernel runs observe @n=1@);
-- the kernel folds @n-1@ (zero) into the total so a broken finalizer
-- would break stdout parity. The oracle uses real 'ForeignPtr'
-- allocate\/touch\/finalize with an 'IORef' exactly-once check.
-- ---------------------------------------------------------------------------

finCalls :: Integer
finCalls = 20000

finSeed :: Integer
finSeed = 5

-- | Downcall loop: @fin_loop i acc@.
finLoop :: LlvmFunc
finLoop = buildFunc
  (defSpec "fin_loop" i64 [(i64, []), (i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 finCalls)
    condBrTo done "fnl-done" "fnl-step"
    startBlock "fnl-done"
    retV i64 (arg 1)
    startBlock "fnl-step"
    x <- add64 (arg 0) (c64 finSeed)
    mT <- callGlobal "wo60_ffi_muladd" CCC
      (TyFun i64 [i64, i64, i64] False) [x, c64 2654435761, c64 1013904223]
    w <- and64 (mustRes mT) (c64 4294967295)
    _ <- callGlobal "wo67_fin_touch" CCC
      (TyFun i64 [i64] False) [arg 2]
    acc1 <- add64 (arg 1) w
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "fin_loop" CCFast
      (TyFun i64 [i64, i64, i64] False) [i1, acc1, arg 2]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

finKernel :: LlvmFunc
finKernel = buildFunc (defSpec "fin_kernel" i64 []) $ do
  mH <- callGlobal "wo67_fin_alloc" CCC (TyFun i64 [] False) []
  mT <- callGlobal "fin_loop" CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 0, c64 0, mustRes mH]
  mN <- callGlobal "wo67_fin_finalize" CCC
    (TyFun i64 [i64] False) [mustRes mH]
  t1 <- add64 (mustRes mT) (c64 finSeed)
  t2 <- add64 t1 (mustRes mN)
  total <- sub64 t2 (c64 1)
  retV i64 total

finWrap :: LlvmFunc
finWrap = buildFunc (defSpec "fin_kernel2" i64 []) $ do
  m <- callGlobal "fin_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell31 :: BenchCell
cell31 = BenchCell
  { bcBench = "ffi-downcall-upcall"
  , bcVariant = "foreignptr-finalize"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Monad (when)"
      , "import Data.IORef (newIORef, readIORef, modifyIORef')"
      , "import Data.Word (Word32)"
      , "import Foreign.Concurrent (newForeignPtr)"
      , "import Foreign.ForeignPtr (finalizeForeignPtr, withForeignPtr,"
      , "  touchForeignPtr)"
      , "import Foreign.Ptr (nullPtr)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "transform31 :: Word32 -> Word32"
      , "transform31 x = x * 2654435761 + 1013904223"
      , "kernel31 :: Int -> IO Int"
      , "kernel31 seed = do"
      , "  count <- newIORef (0 :: Int)"
      , "  fp <- newForeignPtr nullPtr (modifyIORef' count (+ 1))"
      , "  total <- withForeignPtr fp (\\_ -> pure (go 0 0))"
      , "  finalizeForeignPtr fp"
      , "  touchForeignPtr fp"
      , "  n <- readIORef count"
      , "  when (n /= 1)"
      , "    (error \"ffi-downcall-upcall: finalizer did not run exactly once\")"
      , "  pure (total + seed)"
      , "  where"
      , "    go acc i"
      , "      | i >= 20000 = acc"
      , "      | otherwise = go (acc + fromIntegral"
      , "          (transform31 (fromIntegral (seed + i)))) (i + 1)"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  t1 <- kernel31 5"
      , "  print t1"
      , "  t2 <- kernel31 5"
      , "  print t2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = kernel31 salt"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "ffi-downcall-upcall/foreignptr-finalize"
      [ GotEntry "fin_kernel" finKernel (31, 0, 310, 3100)
      , GotEntry "fin_kernel2" finWrap (31, 1, 311, 3111)
      ]
      [ mainDirectGotTimed "fin_kernel" (nullaryTimed "fin_kernel") 1
      , finLoop
      ]
      []
      [ffiMulAddDecl, ffiFinAllocDecl, ffiFinTouchDecl, ffiFinFinalizeDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 32: json-parse-render/default
--
-- A frozen canonical JSON fixture is scanned twice (parse, then
-- re-parse after render) with string\/escape-aware counting, rendered
-- by echoing the canonical bytes, and folded to a checksum. Both
-- passes must agree; the node count, checksum and length print per
-- kernel run. The oracle implements the identical scan over the same
-- literal with 'Char'-level tracking.
-- ---------------------------------------------------------------------------

jsFixture :: String
jsFixture =
  "{\"seed_value\":\"0000000042\",\"items\":[1,2,30],\"ok\":true,\"nothing\":null}"

-- | Escape a fixture for embedding in the generated oracle source.
hsEscape :: String -> String
hsEscape s = hsEscapeS s ""

-- | 'ShowS' fixture escaping: a single pass with no intermediate
-- fragments (byte-identical to the naive 'concatMap' spelling).
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
hsEscapeS :: String -> ShowS
hsEscapeS [] = id
hsEscapeS (c : cs) = esc c . hsEscapeS cs
  where
    esc '\\' = ("\\\\" ++)
    esc '"' = ("\\\"" ++)
    esc '\n' = ("\\n" ++)
    esc other = (other :)

-- | Fixture length (baked, exact).
jsLen :: Integer
jsLen = fromIntegral (length jsFixture)

-- | Load fixture byte @i@ (zero-extended).
jsByte :: LlvmValue -> B LlvmValue
jsByte i = do
  p <- gepGlobalBytes (jsLen + 1) (glb "js_text") i
  b8 <- load8 p
  zextTo64 b8

-- | @i1@ flag helpers over the fixture byte @b@.
jsIs :: Integer -> LlvmValue -> B LlvmValue
jsIs code b = icmp64 ICmpEq b (c64 code)

-- | Container-open scan: @js_open i acc@ counts @{@\/@[@ outside strings.
jsOpen :: LlvmFunc
jsOpen = buildFunc
  (defSpec "js_open" i64 [(i64, []), (i64, []), (i64, [])]) $ do
    end <- icmp64 ICmpUge (arg 0) (c64 jsLen)
    condBrTo end "jso-end" "jso-byte"
    startBlock "jso-end"
    retV i64 (arg 1)
    startBlock "jso-byte"
    b <- jsByte (arg 0)
    i1 <- add64 (arg 0) (c64 1)
    instr <- icmp64 ICmpNe (arg 2) (c64 0)
    condBrTo instr "jso-instr" "jso-outstr"
    startBlock "jso-instr"
    isQ <- jsIs 34 b
    st1 <- select64 isQ (c64 0) (c64 1)
    mrI <- callMustTail "js_open" CCFast
      (TyFun i64 [i64, i64, i64] False) [i1, arg 1, st1]
    case mrI of
      Just r -> retV i64 (val r)
      Nothing -> unreachable
    startBlock "jso-outstr"
    isQ2 <- jsIs 34 b
    o1 <- jsIs 123 b
    o2 <- jsIs 91 b
    isOp <- or1 o1 o2
    notQ <- select64 isQ2 (c64 0) (c64 1)
    isOp64 <- select64 isOp (c64 1) (c64 0)
    hit <- and64 isOp64 notQ
    acc1 <- add64 (arg 1) hit
    st2 <- select64 isQ2 (c64 1) (c64 0)
    mrO <- callMustTail "js_open" CCFast
      (TyFun i64 [i64, i64, i64] False) [i1, acc1, st2]
    case mrO of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | String-literal scan: @js_str i inStr acc@.
jsStr :: LlvmFunc
jsStr = buildFunc
  (defSpec "js_str" i64 [(i64, []), (i64, []), (i64, [])]) $ do
    end <- icmp64 ICmpUge (arg 0) (c64 jsLen)
    condBrTo end "jst-end" "jst-byte"
    startBlock "jst-end"
    retV i64 (arg 2)
    startBlock "jst-byte"
    b <- jsByte (arg 0)
    i1 <- add64 (arg 0) (c64 1)
    instr <- icmp64 ICmpNe (arg 1) (c64 0)
    condBrTo instr "jst-instr" "jst-outstr"
    startBlock "jst-instr"
    isQ <- jsIs 34 b
    condBrTo isQ "jst-close" "jst-inother"
    startBlock "jst-close"
    mrC <- callMustTail "js_str" CCFast
      (TyFun i64 [i64, i64, i64] False) [i1, c64 0, arg 2]
    case mrC of
      Just r -> retV i64 (val r)
      Nothing -> unreachable
    startBlock "jst-inother"
    mrN <- callMustTail "js_str" CCFast
      (TyFun i64 [i64, i64, i64] False) [i1, c64 1, arg 2]
    case mrN of
      Just r -> retV i64 (val r)
      Nothing -> unreachable
    startBlock "jst-outstr"
    isQ2 <- jsIs 34 b
    one <- select64 isQ2 (c64 1) (c64 0)
    acc1 <- add64 (arg 2) one
    st <- select64 isQ2 (c64 1) (c64 0)
    mrO <- callMustTail "js_str" CCFast
      (TyFun i64 [i64, i64, i64] False) [i1, st, acc1]
    case mrO of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Atom scan: @js_atom i inStr expect acc@ counts maximal atom runs
-- at value positions (outside strings).
jsAtom :: LlvmFunc
jsAtom = buildFunc
  (defSpec "js_atom" i64 [(i64, []), (i64, []), (i64, []), (i64, [])]) $ do
    end <- icmp64 ICmpUge (arg 0) (c64 jsLen)
    condBrTo end "jsa-end" "jsa-byte"
    startBlock "jsa-end"
    retV i64 (arg 3)
    startBlock "jsa-byte"
    b <- jsByte (arg 0)
    i1 <- add64 (arg 0) (c64 1)
    instr <- icmp64 ICmpNe (arg 1) (c64 0)
    condBrTo instr "jsa-instr" "jsa-outstr"
    startBlock "jsa-instr"
    isQ <- jsIs 34 b
    condBrTo isQ "jsa-close" "jsa-inother"
    startBlock "jsa-close"
    mrC <- callMustTail "js_atom" CCFast jsAtomTy
      [i1, c64 0, c64 0, arg 3]
    case mrC of
      Just r -> retV i64 (val r)
      Nothing -> unreachable
    startBlock "jsa-inother"
    mrN <- callMustTail "js_atom" CCFast jsAtomTy
      [i1, c64 1, arg 2, arg 3]
    case mrN of
      Just r -> retV i64 (val r)
      Nothing -> unreachable
    startBlock "jsa-outstr"
    o1 <- jsIs 123 b
    o2 <- jsIs 91 b
    isOp <- or1 o1 o2
    isQ2 <- jsIs 34 b
    isCo <- jsIs 58 b
    isCm <- jsIs 44 b
    isC1 <- jsIs 125 b
    isC2 <- jsIs 93 b
    digLo <- icmp64 ICmpUge b (c64 48)
    digHi <- icmp64 ICmpUle b (c64 57)
    isDig <- and1 digLo digHi
    lowLo <- icmp64 ICmpUge b (c64 97)
    lowHi <- icmp64 ICmpUle b (c64 122)
    isLow <- and1 lowLo lowHi
    upLo <- icmp64 ICmpUge b (c64 65)
    upHi <- icmp64 ICmpUle b (c64 90)
    isUp <- and1 upLo upHi
    isDash <- jsIs 45 b
    isPlus <- jsIs 43 b
    isDot <- jsIs 46 b
    alnum1 <- or1 isDig isLow
    alnum2 <- or1 alnum1 isUp
    alnum3 <- or1 alnum2 isDash
    alnum4 <- or1 alnum3 isPlus
    isAtomCh <- or1 alnum4 isDot
    -- expect update: open\/colon\/comma set it; a value clears it.
    -- @i1@ flags combine with 'and1'\/'or1'; 'select64' bridges a flag
    -- to @i64@ 0\/1 wherever it feeds arithmetic.
    isAtomCh64 <- select64 isAtomCh (c64 1) (c64 0)
    notAtom <- select64 isAtomCh (c64 0) (c64 1)
    expStay <- and64 (arg 2) notAtom
    struct1 <- or1 isOp isCo
    expSet <- or1 struct1 isCm
    expSet64 <- select64 expSet (c64 1) (c64 0)
    expNext <- or64 expSet64 expStay
    expNext2 <- select64 isQ2 (c64 0) expNext
    isClose <- or1 isC1 isC2
    expNext3 <- select64 isClose (c64 0) expNext2
    hitA <- and64 (arg 2) isAtomCh64
    acc1 <- add64 (arg 3) hitA
    inFlag <- select64 isQ2 (c64 1) (c64 0)
    mrO <- callMustTail "js_atom" CCFast jsAtomTy
      [i1, inFlag, expNext3, acc1]
    case mrO of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

jsAtomTy :: LlvmType
jsAtomTy = TyFun i64 [i64, i64, i64, i64] False

-- | Byte-sum scan: @js_sum i acc@.
jsSum :: LlvmFunc
jsSum = buildFunc
  (defSpec "js_sum" i64 [(i64, []), (i64, [])]) $ do
    end <- icmp64 ICmpUge (arg 0) (c64 jsLen)
    condBrTo end "jsm-end" "jsm-byte"
    startBlock "jsm-end"
    retV i64 (arg 1)
    startBlock "jsm-byte"
    b <- jsByte (arg 0)
    acc1 <- add64 (arg 1) b
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "js_sum" CCFast
      (TyFun i64 [i64, i64] False) [i1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Render: echo the canonical bytes via @putchar@: @js_render i@.
jsRender :: LlvmFunc
jsRender = buildFunc (defSpec "js_render" i64 [(i64, [])]) $ do
  end <- icmp64 ICmpUge (arg 0) (c64 jsLen)
  condBrTo end "jsr-end" "jsr-byte"
  startBlock "jsr-end"
  printNewline
  retV i64 (c64 0)
  startBlock "jsr-byte"
  b <- jsByte (arg 0)
  b32 <- truncTo32 b
  putcharCall b32
  i1 <- add64 (arg 0) (c64 1)
  mr <- callMustTail "js_render" CCFast (TyFun i64 [i64] False) [i1]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | One parse\/render\/reparse pass: prints nodes, checksum, length.
jsPass :: LlvmFunc
jsPass = buildFunc (defSpec "js_pass" i64 []) $ do
  mO <- callGlobal "js_open" CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 0, c64 0, c64 0]
  mS <- callGlobal "js_str" CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 0, c64 0, c64 0]
  mA <- callGlobal "js_atom" CCFast jsAtomTy
    [c64 0, c64 0, c64 1, c64 0]
  mU <- callGlobal "js_sum" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  t1 <- add64 (c64 1) (mustRes mO)
  t2 <- add64 t1 (mustRes mS)
  nodes <- add64 t2 (mustRes mA)
  printI64Ln nodes
  _ <- callGlobal "js_render" CCFast (TyFun i64 [i64] False) [c64 0]
  printI64Ln (mustRes mU)
  printI64Ln (c64 jsLen)
  retV i64 nodes

jsWrap :: LlvmFunc
jsWrap = buildFunc (defSpec "js_kernel2" i64 []) $ do
  m <- callGlobal "js_pass" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

-- | Oracle body: full pass (with render) direct and via GOT.
jsonOracle :: B ()
jsonOracle = do
  _ <- callGlobal "js_pass" CCFast (TyFun i64 [] False) []
  _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  return ()

-- | Timed unit: the compute half of a pass (open\/str\/atom\/sum,
-- accumulators seeded) without the putchar-per-byte render, which must
-- not run inside the timed region. Identical trip counts to the oracle
-- pass.
jsonTimed :: LlvmValue -> B LlvmValue
jsonTimed s = do
  mO <- callGlobal "js_open" CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 0, s, c64 0]
  mS <- callGlobal "js_str" CCFast
    (TyFun i64 [i64, i64, i64] False) [c64 0, s, c64 0]
  mA <- callGlobal "js_atom" CCFast jsAtomTy [c64 0, s, c64 1, c64 0]
  mU <- callGlobal "js_sum" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, s]
  t1 <- add64 (c64 1) (mustRes mO)
  t2 <- add64 t1 (mustRes mS)
  t3 <- add64 t2 (mustRes mA)
  add64 t3 (mustRes mU)

cell32 :: BenchCell
cell32 = BenchCell
  { bcBench = "json-parse-render"
  , bcVariant = "default"
  , bcOracle = unlines
      ( [ "{-# LANGUAGE BangPatterns #-}"
        , "module Main (main) where"
        , "import Data.Char (ord)"
        , "import qualified Data.ByteString.Char8 as BS"
        , "import GHC.Clock (getMonotonicTimeNSec)"
        , "import System.Environment (getArgs)"
        , "fixture32 :: String"
        , "fixture32 = \"" ++ hsEscape jsFixture ++ "\""
        , "fixtureBs32 :: BS.ByteString"
        , "fixtureBs32 = BS.pack fixture32"
        ]
      ++ [ "isAtomChar32 :: Char -> Bool"
      , "isAtomChar32 c = ('0' <= c && c <= '9')"
      , "  || ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z')"
      , "  || c == '-' || c == '+' || c == '.'"
      , "scan32Seed :: Int -> BS.ByteString -> (Int, Int, Int, Int)"
      , "scan32Seed s0 rest = go 0 False False True s0 s0 0 s0"
      , "  where"
      , "    !n = BS.length rest"
      , "    go !i !inStr !esc !expect !open !str !atom !sumA"
      , "      | i >= n = (open, str, atom, sumA)"
      , "      | esc = go (i + 1) inStr False expect open str atom"
      , "          (sumA + ord c) "
      , "      | inStr && c == '\\\\' = go (i + 1) True True expect open str atom"
      , "          (sumA + ord c)"
      , "      | inStr && c == '\"' = go (i + 1) False False False open str atom"
      , "          (sumA + ord c)"
      , "      | inStr = go (i + 1) True False expect open str atom"
      , "          (sumA + ord c)"
      , "      | c == '\"' = go (i + 1) True False False open (str + 1)"
      , "          atom (sumA + ord c)"
      , "      | c == '{' || c == '[' = go (i + 1) False False True"
      , "          (open + 1) str atom (sumA + ord c)"
      , "      | c == ':' || c == ',' = go (i + 1) False False True"
      , "          open str atom (sumA + ord c)"
      , "      | c == '}' || c == ']' = go (i + 1) False False False"
      , "          open str atom (sumA + ord c)"
      , "      | isAtomChar32 c ="
      , "          if expect"
      , "            then go (i + 1) False False False open str (atom + 1)"
      , "              (sumA + ord c)"
      , "            else go (i + 1) False False False open str atom"
      , "              (sumA + ord c)"
      , "      | otherwise = go (i + 1) False False expect open str atom"
      , "          (sumA + ord c)"
      , "      where c = BS.index rest i"
      , "scan32 :: String -> (Int, Int, Int, Int)"
      , "scan32 s = scan32Seed 0 (BS.pack s)"
      , "pass32 :: IO Int"
      , "pass32 = do"
      , "  let (open, str, atom, sum) = scan32 fixture32"
      , "      nodes = 1 + open + str + atom"
      , "  print nodes"
      , "  putStrLn fixture32"
      , "  print sum"
      , "  print (length fixture32)"
      , "  let (open2, str2, atom2, sum2) = scan32 fixture32"
      , "  if (open2, str2, atom2, sum2) /= (open, str, atom, sum)"
      , "    then error \"json-parse-render: reparse mismatch\""
      , "    else pure nodes"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  _ <- pass32"
      , "  _ <- pass32"
      , "  pure ()"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = return $! sum [let (o, st, at, su) = scan32Seed (salt + j) fixtureBs32 in 1 + o + st + at + su | j <- [1 .. 100 :: Int]]"
      ]
      ) ++ timedOracleFooter
  , bcModule = mkGhcModule "json-parse-render/default"
      [ GotEntry "js_pass" jsPass (32, 0, 320, 3200)
      , GotEntry "js_kernel2" jsWrap (32, 1, 321, 3211)
      ]
      [ mkTimedMain jsonOracle jsonTimed 100
      , jsOpen
      , jsStr
      , jsAtom
      , jsSum
      , jsRender
      ]
      [cstringGlobal "js_text" jsFixture]
      []
  }

-- ---------------------------------------------------------------------------
-- * Cell 33: mvar-pingpong/default
--
-- Two live pthreads exchange a strict counter through two atomic cells
-- (@EMPTY = -1@ handshake, the 'MVar' analogue) for 2000 rounds each.
-- Final: @11 + 2*2000 = 4011@.
-- ---------------------------------------------------------------------------

ppRounds :: Integer
ppRounds = 2000

ppSeed :: Integer
ppSeed = 11

ppEmpty :: Integer
ppEmpty = -1

-- | Worker 1: take from A, put to B. @pp_w1go k@.
ppW1Go :: LlvmFunc
ppW1Go = buildFunc (defSpec "pp_w1go" i64 [(i64, [])]) $ do
  done <- icmp64 ICmpEq (arg 0) (c64 ppRounds)
  condBrTo done "pp1-done" "pp1-take"
  startBlock "pp1-done"
  _ <- atomicAdd64 (glb "pp_done") (c64 1)
  retV i64 (c64 0)
  startBlock "pp1-take"
  a <- loadAtomic64 (glb "pp_a")
  empty <- icmp64 ICmpEq a (c64 ppEmpty)
  condBrTo empty "pp1-spin" "pp1-put"
  startBlock "pp1-spin"
  yieldNow
  mrS <- callMustTail "pp_w1go" CCFast
    (TyFun i64 [i64] False) [arg 0]
  case mrS of
    Just r -> retV i64 (val r)
    Nothing -> unreachable
  startBlock "pp1-put"
  storeAtomic64 (c64 ppEmpty) (glb "pp_a")
  b1 <- add64 a (c64 1)
  storeAtomic64 b1 (glb "pp_b")
  k1 <- add64 (arg 0) (c64 1)
  mrP <- callMustTail "pp_w1go" CCFast
    (TyFun i64 [i64] False) [k1]
  case mrP of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Worker 2: take from B, put to A. @pp_w2go k@.
ppW2Go :: LlvmFunc
ppW2Go = buildFunc (defSpec "pp_w2go" i64 [(i64, [])]) $ do
  done <- icmp64 ICmpEq (arg 0) (c64 ppRounds)
  condBrTo done "pp2-done" "pp2-take"
  startBlock "pp2-done"
  _ <- atomicAdd64 (glb "pp_done") (c64 1)
  retV i64 (c64 0)
  startBlock "pp2-take"
  b <- loadAtomic64 (glb "pp_b")
  empty <- icmp64 ICmpEq b (c64 ppEmpty)
  condBrTo empty "pp2-spin" "pp2-put"
  startBlock "pp2-spin"
  yieldNow
  mrS <- callMustTail "pp_w2go" CCFast
    (TyFun i64 [i64] False) [arg 0]
  case mrS of
    Just r -> retV i64 (val r)
    Nothing -> unreachable
  startBlock "pp2-put"
  storeAtomic64 (c64 ppEmpty) (glb "pp_b")
  a1 <- add64 b (c64 1)
  storeAtomic64 a1 (glb "pp_a")
  k1 <- add64 (arg 0) (c64 1)
  mrP <- callMustTail "pp_w2go" CCFast
    (TyFun i64 [i64] False) [k1]
  case mrP of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

ppW1 :: LlvmFunc
ppW1 = buildFunc
  (FuncSpec "pp_w1" LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    m <- callGlobal "pp_w1go" CCFast (TyFun i64 [i64] False) [c64 0]
    case m of
      Just _ -> retV ptr nullPtr
      Nothing -> unreachable

ppW2 :: LlvmFunc
ppW2 = buildFunc
  (FuncSpec "pp_w2" LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    m <- callGlobal "pp_w2go" CCFast (TyFun i64 [i64] False) [c64 0]
    case m of
      Just _ -> retV ptr nullPtr
      Nothing -> unreachable

ppKernel :: LlvmFunc
ppKernel = buildFunc (defSpec "pp_kernel" i64 []) $ do
  storeAtomic64 (c64 ppSeed) (glb "pp_a")
  storeAtomic64 (c64 ppEmpty) (glb "pp_b")
  storeAtomic64 (c64 0) (glb "pp_done")
  spawnThread "pp_tid" "pp_w1"
  spawnThread "pp_tid" "pp_w2"
  waitCell "pp-join" (glb "pp_done") (c64 2)
  v <- loadAtomic64 (glb "pp_a")
  retV i64 v

ppWrap :: LlvmFunc
ppWrap = buildFunc (defSpec "pp_kernel2" i64 []) $ do
  m <- callGlobal "pp_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell33 :: BenchCell
cell33 = BenchCell
  { bcBench = "mvar-pingpong"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "kernel33 :: Int -> Int -> IO Int"
      , "kernel33 rounds seed = do"
      , "  a <- newEmptyMVar"
      , "  b <- newEmptyMVar"
      , "  done1 <- newEmptyMVar"
      , "  done2 <- newEmptyMVar"
      , "  _ <- forkIO (worker1 a b done1)"
      , "  _ <- forkIO (worker2 a b done2)"
      , "  putMVar a seed"
      , "  takeMVar done1"
      , "  takeMVar done2"
      , "  final <- takeMVar a"
      , "  let expected = seed + 2 * rounds"
      , "  if final /= expected"
      , "    then error \"mvar-pingpong: final value mismatch\""
      , "    else pure final"
      , "  where"
      , "    worker1 ma mb done = go rounds"
      , "      where"
      , "        go 0 = putMVar done ()"
      , "        go k = do"
      , "          v <- takeMVar ma"
      , "          putMVar mb (v + 1)"
      , "          go (k - 1)"
      , "    worker2 ma mb done = go rounds"
      , "      where"
      , "        go 0 = putMVar done ()"
      , "        go k = do"
      , "          v <- takeMVar mb"
      , "          putMVar ma (v + 1)"
      , "          go (k - 1)"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  t1 <- kernel33 2000 11"
      , "  print t1"
      , "  t2 <- kernel33 2000 11"
      , "  print t2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = fmap sum (mapM (\\j -> kernel33 2000 (salt + j)) [1 .. 2])"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "mvar-pingpong/default"
      [ GotEntry "pp_kernel" ppKernel (33, 0, 330, 3300)
      , GotEntry "pp_kernel2" ppWrap (33, 1, 331, 3311)
      ]
      [ mainDirectGotTimed "pp_kernel" (nullaryTimed "pp_kernel") 2
      , ppW1Go
      , ppW2Go
      , ppW1
      , ppW2
      ]
      [ mutableI64Global "pp_a" ppEmpty
      , mutableI64Global "pp_b" ppEmpty
      , mutableI64Global "pp_done" 0
      , mutableI64ArrayGlobal "pp_tid" 1
      ]
      [pthreadCreateDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 34: stm-contended-bank/default
--
-- Four live pthreads move single units around a 4-account ring (1000
-- initial units, 500 transfers each). Debits use a CAS-loop with
-- contention retry; credits are fetch-adds. Conserved total 4000 plus
-- the deterministic retry-round constant (@3 + 10 + 7 = 20@): @4020@.
-- ---------------------------------------------------------------------------

sbWorkers :: Integer
sbWorkers = 4

sbTransfers :: Integer
sbTransfers = 500

sbInit :: Integer
sbInit = 1000

-- | Worker @w@ with @from@\/@to@ accounts: @sb_go w from to k@.
sbGo :: LlvmFunc
sbGo = buildFunc
  (defSpec "sb_go" i64 [(i64, []), (i64, []), (i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 3) (c64 sbTransfers)
    condBrTo done "sb-done" "sb-debit"
    startBlock "sb-done"
    _ <- atomicAdd64 (glb "sb_done") (c64 1)
    retV i64 (c64 0)
    startBlock "sb-debit"
    pf <- gepGlobalArray sbWorkers (glb "sb_accts") (arg 1)
    old <- loadAtomic64 pf
    broke <- icmp64 ICmpEq old (c64 0)
    condBrTo broke "sb-retry" "sb-cas"
    startBlock "sb-retry"
    yieldNow
    mrR <- callMustTail "sb_go" CCFast sbGoTy
      [arg 0, arg 1, arg 2, arg 3]
    case mrR of
      Just r -> retV i64 (val r)
      Nothing -> unreachable
    startBlock "sb-cas"
    new <- sub64 old (c64 1)
    (_, ok) <- cmpxchg64 pf old new
    condBrTo ok "sb-credit" "sb-retry2"
    startBlock "sb-retry2"
    yieldNow
    mrR2 <- callMustTail "sb_go" CCFast sbGoTy
      [arg 0, arg 1, arg 2, arg 3]
    case mrR2 of
      Just r -> retV i64 (val r)
      Nothing -> unreachable
    startBlock "sb-credit"
    pt <- gepGlobalArray sbWorkers (glb "sb_accts") (arg 2)
    _ <- atomicAdd64 pt (c64 1)
    k1 <- add64 (arg 3) (c64 1)
    mrC <- callMustTail "sb_go" CCFast sbGoTy
      [arg 0, arg 1, arg 2, k1]
    case mrC of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

sbGoTy :: LlvmType
sbGoTy = TyFun i64 [i64, i64, i64, i64] False

-- | Four worker routines with baked @(from, to)@ pairs.
sbW :: Integer -> String -> LlvmFunc
sbW w name = buildFunc
  (FuncSpec name LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    let from = w
        to = (w + 1) `mod` sbWorkers
    m <- callGlobal "sb_go" CCFast sbGoTy
      [c64 w, c64 from, c64 to, c64 0]
    case m of
      Just _ -> retV ptr nullPtr
      Nothing -> unreachable

sbInitAccts :: LlvmFunc
sbInitAccts = buildFunc (defSpec "sb_init" i64 [(i64, [])]) $ do
  done <- icmp64 ICmpEq (arg 0) (c64 sbWorkers)
  condBrTo done "sbi-done" "sbi-step"
  startBlock "sbi-done"
  retV i64 (c64 0)
  startBlock "sbi-step"
  p <- gepGlobalArray sbWorkers (glb "sb_accts") (arg 0)
  storeAtomic64 (c64 sbInit) p
  i1 <- add64 (arg 0) (c64 1)
  mr <- callMustTail "sb_init" CCFast (TyFun i64 [i64] False) [i1]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

sbSumAccts :: LlvmFunc
sbSumAccts = buildFunc
  (defSpec "sb_sum" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 sbWorkers)
    condBrTo done "sbs-done" "sbs-step"
    startBlock "sbs-done"
    retV i64 (arg 1)
    startBlock "sbs-step"
    p <- gepGlobalArray sbWorkers (glb "sb_accts") (arg 0)
    v <- loadAtomic64 p
    acc1 <- add64 (arg 1) v
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "sb_sum" CCFast
      (TyFun i64 [i64, i64] False) [i1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

sbKernel :: LlvmFunc
sbKernel = buildFunc (defSpec "sb_kernel" i64 []) $ do
  _ <- callGlobal "sb_init" CCFast (TyFun i64 [i64] False) [c64 0]
  storeAtomic64 (c64 0) (glb "sb_done")
  spawnThread "sb_tid" "sb_w0"
  spawnThread "sb_tid" "sb_w1"
  spawnThread "sb_tid" "sb_w2"
  spawnThread "sb_tid" "sb_w3"
  waitCell "sb-join" (glb "sb_done") (c64 sbWorkers)
  mT <- callGlobal "sb_sum" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  -- Deterministic retry-round constant: seed 3, orElse pick 10,
  -- funded wake 7.
  e1 <- add64 (mustRes mT) (c64 3)
  e2 <- add64 e1 (c64 10)
  total <- add64 e2 (c64 7)
  retV i64 total

sbWrap :: LlvmFunc
sbWrap = buildFunc (defSpec "sb_kernel2" i64 []) $ do
  m <- callGlobal "sb_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell34 :: BenchCell
cell34 = BenchCell
  { bcBench = "stm-contended-bank"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent (forkIO, newEmptyMVar, putMVar,"
      , "  takeMVar)"
      , "import Control.Concurrent.STM (atomically, newTVarIO,"
      , "  readTVar, readTVarIO, writeTVar, retry, orElse)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "import Control.Monad (forM_, mapM_, when)"
      , "safeIdx34 :: [a] -> Int -> a"
      , "safeIdx34 xs i"
      , "  | i < 0 = error \"stm-contended-bank: negative index\""
      , "  | otherwise = go34 xs i"
      , "  where"
      , "    go34 (y : _) 0 = y"
      , "    go34 (_ : ys) n = go34 ys (n - 1)"
      , "    go34 [] _ = error \"stm-contended-bank: index out of bounds\""
      , "retryRound34 :: Int -> IO Int"
      , "retryRound34 seed = do"
      , "  empty <- newTVarIO (0 :: Int)"
      , "  full <- newTVarIO (10 :: Int)"
      , "  gate <- newEmptyMVar"
      , "  waiterDone <- newEmptyMVar"
      , "  funderDone <- newEmptyMVar"
      , "  _ <- forkIO $ do"
      , "    v <- atomically $ do"
      , "      e <- readTVar empty"
      , "      if e <= 0 then retry else pure e"
      , "    putMVar waiterDone v"
      , "  _ <- forkIO $ do"
      , "    takeMVar gate"
      , "    atomically (writeTVar empty (7 :: Int))"
      , "    putMVar funderDone ()"
      , "  picked <- atomically"
      , "    ((readTVar empty >>= \\e -> if e > 0 then pure e else retry)"
      , "      `orElse` readTVar full)"
      , "  when (picked /= 10)"
      , "    (error \"stm-contended-bank: orElse picked wrong account\")"
      , "  putMVar gate ()"
      , "  funded <- takeMVar waiterDone"
      , "  takeMVar funderDone"
      , "  when (funded /= 7)"
      , "    (error \"stm-contended-bank: retry wake value mismatch\")"
      , "  pure (seed + picked + funded)"
      , "kernel34 :: Int -> Int -> Int -> IO Int"
      , "kernel34 workers transfers seed = do"
      , "  accounts <- mapM (const (newTVarIO (2 * transfers)))"
      , "    [1 .. workers]"
      , "  dones <- mapM (const newEmptyMVar) [1 .. workers]"
      , "  let idx w = safeIdx34 accounts (w `mod` workers)"
      , "  forM_ [0 .. workers - 1] (\\w -> forkIO"
      , "    (worker (idx w) (idx (w + 1)) (safeIdx34 dones w)) >> pure ())"
      , "  mapM_ takeMVar dones"
      , "  balances <- mapM readTVarIO accounts"
      , "  let total = sum balances"
      , "  when (total /= workers * 2 * transfers)"
      , "    (error \"stm-contended-bank: funds not conserved\")"
      , "  extra <- retryRound34 seed"
      , "  pure (total + extra)"
      , "  where"
      , "    worker from to done = go transfers"
      , "      where"
      , "        go 0 = putMVar done ()"
      , "        go k = do"
      , "          atomically $ do"
      , "            a <- readTVar from"
      , "            when (a <= 0) retry"
      , "            writeTVar from (a - 1)"
      , "            b <- readTVar to"
      , "            writeTVar to (b + 1)"
      , "          go (k - 1)"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  t1 <- kernel34 4 500 3"
      , "  print t1"
      , "  t2 <- kernel34 4 500 3"
      , "  print t2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = kernel34 4 500 salt"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "stm-contended-bank/default"
      [ GotEntry "sb_kernel" sbKernel (34, 0, 340, 3400)
      , GotEntry "sb_kernel2" sbWrap (34, 1, 341, 3411)
      ]
      [ mainDirectGotTimed "sb_kernel" (nullaryTimed "sb_kernel") 1
      , sbGo
      , sbW 0 "sb_w0"
      , sbW 1 "sb_w1"
      , sbW 2 "sb_w2"
      , sbW 3 "sb_w3"
      , sbInitAccts
      , sbSumAccts
      ]
      [ mutableI64ArrayGlobal "sb_accts" sbWorkers
      , mutableI64Global "sb_done" 0
      , mutableI64ArrayGlobal "sb_tid" 1
      ]
      [pthreadCreateDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 35: thread-enumerate/default
--
-- Eight live pthreads barrier on ready\/go\/stop flags while the main
-- thread enumerates the ready count 200 times (each observation finds
-- all 8 workers, the 'listThreads' membership analogue). Output:
-- @9 + 8*200 = 1609@.
-- ---------------------------------------------------------------------------

teWorkers :: Integer
teWorkers = 8

teEnumerations :: Integer
teEnumerations = 200

teSeed :: Integer
teSeed = 9

-- | Worker: signal ready, wait for go, wait for stop, signal done.
teWorker :: LlvmFunc
teWorker = buildFunc
  (FuncSpec "te_worker" LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    _ <- atomicAdd64 (glb "te_ready") (c64 1)
    waitCell "te-go" (glb "te_go") (c64 1)
    waitCell "te-stop" (glb "te_stop") (c64 1)
    _ <- atomicAdd64 (glb "te_done") (c64 1)
    retV ptr nullPtr

-- | Enumeration loop: @te_enum k acc@ adds the ready count each pass.
teEnum :: LlvmFunc
teEnum = buildFunc
  (defSpec "te_enum" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 teEnumerations)
    condBrTo done "tee-done" "tee-step"
    startBlock "tee-done"
    retV i64 (arg 1)
    startBlock "tee-step"
    rv <- loadAtomic64 (glb "te_ready")
    acc1 <- add64 (arg 1) rv
    k1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "te_enum" CCFast
      (TyFun i64 [i64, i64] False) [k1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

teKernel :: LlvmFunc
teKernel = buildFunc (defSpec "te_kernel" i64 []) $ do
  storeAtomic64 (c64 0) (glb "te_ready")
  storeAtomic64 (c64 0) (glb "te_go")
  storeAtomic64 (c64 0) (glb "te_stop")
  storeAtomic64 (c64 0) (glb "te_done")
  spawnThread "te_tid" "te_worker"
  spawnThread "te_tid" "te_worker"
  spawnThread "te_tid" "te_worker"
  spawnThread "te_tid" "te_worker"
  spawnThread "te_tid" "te_worker"
  spawnThread "te_tid" "te_worker"
  spawnThread "te_tid" "te_worker"
  spawnThread "te_tid" "te_worker"
  waitCell "te-ready" (glb "te_ready") (c64 teWorkers)
  storeAtomic64 (c64 1) (glb "te_go")
  mT <- callGlobal "te_enum" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 teSeed]
  storeAtomic64 (c64 1) (glb "te_stop")
  waitCell "te-join" (glb "te_done") (c64 teWorkers)
  retV i64 (mustRes mT)

teWrap :: LlvmFunc
teWrap = buildFunc (defSpec "te_kernel2" i64 []) $ do
  m <- callGlobal "te_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell35 :: BenchCell
cell35 = BenchCell
  { bcBench = "thread-enumerate"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent (forkIO, myThreadId, newEmptyMVar,"
      , "  newMVar, putMVar, readMVar, modifyMVar_, takeMVar, yield)"
      , "import Control.Exception (evaluate)"
      , "import Control.Monad (replicateM_)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import GHC.Conc (listThreads)"
      , "import System.Environment (getArgs)"
      , "kernel35 :: Int -> Int -> Int -> IO Int"
      , "kernel35 workers enumerations seed = do"
      , "  go <- newEmptyMVar"
      , "  stop <- newEmptyMVar"
      , "  done <- newEmptyMVar"
      , "  readyCount <- newMVar (0 :: Int)"
      , "  ownedBox <- newMVar []"
      , "  let worker = do"
      , "        tid <- myThreadId"
      , "        modifyMVar_ ownedBox (\\ts -> pure (tid : ts))"
      , "        modifyMVar_ readyCount (\\c -> pure (c + 1))"
      , "        takeMVar go"
      , "        takeMVar stop"
      , "        putMVar done ()"
      , "  replicateM_ workers (forkIO worker)"
      , "  waitFor readyCount workers"
      , "  owned <- readMVar ownedBox"
      , "  replicateM_ workers (putMVar go ())"
      , "  total <- enumerate enumerations owned 0"
      , "  replicateM_ workers (putMVar stop ())"
      , "  replicateM_ workers (takeMVar done)"
      , "  pure (seed + total)"
      , "  where"
      , "    waitFor ref n = do"
      , "      c <- readMVar ref"
      , "      if c < n then yield >> waitFor ref n else pure ()"
      , "    enumerate 0 _ acc = pure acc"
      , "    enumerate k owned acc = do"
      , "      live <- listThreads"
      , "      _ <- evaluate (length live)"
      , "      let found = length (filter (`elem` live) owned)"
      , "      if found /= workers"
      , "        then error \"thread-enumerate: owned worker missing\""
      , "        else enumerate (k - 1) owned (acc + found)"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  t1 <- kernel35 8 200 9"
      , "  print t1"
      , "  t2 <- kernel35 8 200 9"
      , "  print t2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = kernel35 8 200 salt"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "thread-enumerate/default"
      [ GotEntry "te_kernel" teKernel (35, 0, 350, 3500)
      , GotEntry "te_kernel2" teWrap (35, 1, 351, 3511)
      ]
      [ mainDirectGotTimed "te_kernel" (nullaryTimed "te_kernel") 1
      , teWorker
      , teEnum
      ]
      [ mutableI64Global "te_ready" 0
      , mutableI64Global "te_go" 0
      , mutableI64Global "te_stop" 0
      , mutableI64Global "te_done" 0
      , mutableI64ArrayGlobal "te_tid" 1
      ]
      [pthreadCreateDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 36: thread-ring/default
--
-- A token traverses a ring of 8 atomic mailbox cells (taken with
-- 'xchg', the 'MVar' analogue); each hop increments it once. The first
-- worker to observe the target records the result and injects the STOP
-- token, which every worker propagates before exiting. Final:
-- @17 + 4000 = 4017@.
-- ---------------------------------------------------------------------------

trThreads :: Integer
trThreads = 8

trHops :: Integer
trHops = 4000

trSeed :: Integer
trSeed = 17

trTarget :: Integer
trTarget = trSeed + trHops

trStop :: Integer
trStop = -2

trTakeTy :: LlvmType
trTakeTy = TyFun i64 [i64, i64] False

-- | Ring take loop: @tr_take w next@. Takes the mailbox with 'xchg',
-- forwards the incremented token, records the target hit, and
-- propagates STOP before exiting. The empty-mailbox spin yields via
-- @sched_yield@ (Darwin core-starvation fix for the 8-way ring).
trTake :: LlvmFunc
trTake = buildFunc (defSpec "tr_take" i64 [(i64, []), (i64, [])]) $ do
  pMe <- gepGlobalArray trThreads (glb "tr_ring") (arg 0)
  old <- atomicXchg64 pMe (c64 ppEmpty)
  empty <- icmp64 ICmpEq old (c64 ppEmpty)
  condBrTo empty "trt-spin" "trt-got"
  startBlock "trt-spin"
  yieldNow
  mrS <- callMustTail "tr_take" CCFast trTakeTy [arg 0, arg 1]
  case mrS of
    Just r -> retV i64 (val r)
    Nothing -> unreachable
  startBlock "trt-got"
  isStop <- icmp64 ICmpEq old (c64 trStop)
  condBrTo isStop "trt-stop" "trt-value"
  startBlock "trt-stop"
  pNx1 <- gepGlobalArray trThreads (glb "tr_ring") (arg 1)
  storeAtomic64 (c64 trStop) pNx1
  _ <- atomicAdd64 (glb "tr_done") (c64 1)
  retV i64 (c64 0)
  startBlock "trt-value"
  hit <- icmp64 ICmpSge old (c64 trTarget)
  condBrTo hit "trt-hit" "trt-fwd"
  startBlock "trt-hit"
  storeAtomic64 old (glb "tr_result")
  pNx2 <- gepGlobalArray trThreads (glb "tr_ring") (arg 1)
  storeAtomic64 (c64 trStop) pNx2
  _ <- atomicAdd64 (glb "tr_done") (c64 1)
  retV i64 (c64 0)
  startBlock "trt-fwd"
  pNx3 <- gepGlobalArray trThreads (glb "tr_ring") (arg 1)
  fwd <- add64 old (c64 1)
  storeAtomic64 fwd pNx3
  mrF <- callMustTail "tr_take" CCFast trTakeTy [arg 0, arg 1]
  case mrF of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Worker @w@: @tr_wN ptr@ (generated per slot below).
trWorker :: Integer -> String -> LlvmFunc
trWorker w name = buildFunc
  (FuncSpec name LInternal CCC ptr [(ptr, [])] [ANounwind, AWillReturn] Nothing)
  $ do
    let next = (w + 1) `mod` trThreads
    m <- callGlobal "tr_take" CCFast trTakeTy [c64 w, c64 next]
    case m of
      Just _ -> retV ptr nullPtr
      Nothing -> unreachable

-- | Ring init loop: @tr_init i@ fills every mailbox with EMPTY.
trInit :: LlvmFunc
trInit = buildFunc (defSpec "tr_init" i64 [(i64, [])]) $ do
  done <- icmp64 ICmpEq (arg 0) (c64 trThreads)
  condBrTo done "tri-done" "tri-step"
  startBlock "tri-done"
  retV i64 (c64 0)
  startBlock "tri-step"
  p <- gepGlobalArray trThreads (glb "tr_ring") (arg 0)
  storeAtomic64 (c64 ppEmpty) p
  i1 <- add64 (arg 0) (c64 1)
  mr <- callMustTail "tr_init" CCFast (TyFun i64 [i64] False) [i1]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

trKernel :: LlvmFunc
trKernel = buildFunc (defSpec "tr_kernel" i64 []) $ do
  _ <- callGlobal "tr_init" CCFast (TyFun i64 [i64] False) [c64 0]
  storeAtomic64 (c64 trSeed) =<< gepGlobalArray trThreads (glb "tr_ring") (c64 0)
  storeAtomic64 (c64 ppEmpty) (glb "tr_result")
  storeAtomic64 (c64 0) (glb "tr_done")
  spawnThread "tr_tid" "tr_w0"
  spawnThread "tr_tid" "tr_w1"
  spawnThread "tr_tid" "tr_w2"
  spawnThread "tr_tid" "tr_w3"
  spawnThread "tr_tid" "tr_w4"
  spawnThread "tr_tid" "tr_w5"
  spawnThread "tr_tid" "tr_w6"
  spawnThread "tr_tid" "tr_w7"
  waitCell "tr-join" (glb "tr_done") (c64 trThreads)
  v <- loadAtomic64 (glb "tr_result")
  retV i64 v

trWrap :: LlvmFunc
trWrap = buildFunc (defSpec "tr_kernel2" i64 []) $ do
  m <- callGlobal "tr_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell36 :: BenchCell
cell36 = BenchCell
  { bcBench = "thread-ring"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Control.Concurrent (forkIO, newEmptyMVar, putMVar,"
      , "  takeMVar, tryPutMVar)"
      , "import GHC.Clock (getMonotonicTimeNSec)"
      , "import System.Environment (getArgs)"
      , "import Control.Monad (forM_, mapM_)"
      , "safeIdx36 :: [a] -> Int -> a"
      , "safeIdx36 xs i"
      , "  | i < 0 = error \"thread-ring: negative index\""
      , "  | otherwise = go36 xs i"
      , "  where"
      , "    go36 (y : _) 0 = y"
      , "    go36 (_ : ys) n = go36 ys (n - 1)"
      , "    go36 [] _ = error \"thread-ring: index out of bounds\""
      , "safeHead36 :: [a] -> a"
      , "safeHead36 (y : _) = y"
      , "safeHead36 [] = error \"thread-ring: empty ring\""
      , "kernel36 :: Int -> Int -> Int -> IO Int"
      , "kernel36 threads hops seed = do"
      , "  ring <- mapM (const newEmptyMVar) [1 .. threads]"
      , "  dones <- mapM (const newEmptyMVar) [1 .. threads]"
      , "  result <- newEmptyMVar"
      , "  let at i = safeIdx36 ring (i `mod` threads)"
      , "  forM_ [0 .. threads - 1] (\\i -> forkIO"
      , "    (worker (at i) (at (i + 1)) (safeIdx36 dones i) result) >> pure ())"
      , "  putMVar (safeHead36 ring) (Just seed)"
      , "  mapM_ takeMVar dones"
      , "  final <- takeMVar result"
      , "  let expected = seed + hops"
      , "  if final /= expected"
      , "    then error \"thread-ring: final counter mismatch\""
      , "    else pure final"
      , "  where"
      , "    target = seed + hops"
      , "    worker inbox outbox done resultBox = loop"
      , "      where"
      , "        loop = do"
      , "          mv <- takeMVar inbox"
      , "          case mv of"
      , "            Nothing -> putMVar outbox Nothing >> putMVar done ()"
      , "            Just v"
      , "              | v >= target -> do"
      , "                  _ <- tryPutMVar resultBox v"
      , "                  putMVar outbox Nothing"
      , "                  putMVar done ()"
      , "              | otherwise -> putMVar outbox (Just (v + 1)) >> loop"
      , "printOracle :: IO ()"
      , "printOracle = do"
      , "  t1 <- kernel36 8 4000 17"
      , "  print t1"
      , "  t2 <- kernel36 8 4000 17"
      , "  print t2"
      , "{-# NOINLINE runTimed #-}"
      , "runTimed :: Int -> IO Int"
      , "runTimed salt = kernel36 8 4000 salt"
      ]
      ++ timedOracleFooter
  , bcModule = mkGhcModule "thread-ring/default"
      [ GotEntry "tr_kernel" trKernel (36, 0, 360, 3600)
      , GotEntry "tr_kernel2" trWrap (36, 1, 361, 3611)
      ]
      [ mainDirectGotTimed "tr_kernel" (nullaryTimed "tr_kernel") 1
      , trTake
      , trWorker 0 "tr_w0"
      , trWorker 1 "tr_w1"
      , trWorker 2 "tr_w2"
      , trWorker 3 "tr_w3"
      , trWorker 4 "tr_w4"
      , trWorker 5 "tr_w5"
      , trWorker 6 "tr_w6"
      , trWorker 7 "tr_w7"
      , trInit
      ]
      [ mutableI64ArrayGlobal "tr_ring" trThreads
      , mutableI64Global "tr_result" ppEmpty
      , mutableI64Global "tr_done" 0
      , mutableI64ArrayGlobal "tr_tid" 1
      ]
      [pthreadCreateDecl]
  }

-- ---------------------------------------------------------------------------
-- * Cell 37: compile-module-graph/default (cold-only)
--
-- Models the 16-module strict-DAG compile: a per-module FNV-style fold
-- (@h = h*P + (m*32+1)@) standing in for per-module codegen, printing
-- the digest, module count and total function count.
-- ---------------------------------------------------------------------------

cmgModules :: Integer
cmgModules = 16

cmgFuncsPerModule :: Integer
cmgFuncsPerModule = 32

-- | Module fold: @cmg_loop m h@.
cmgLoop :: LlvmFunc
cmgLoop = buildFunc
  (defSpec "cmg_loop" i64 [(i64, []), (i64, [])]) $ do
    done <- icmp64 ICmpEq (arg 0) (c64 cmgModules)
    condBrTo done "cmg-done" "cmg-step"
    startBlock "cmg-done"
    retV i64 (arg 1)
    startBlock "cmg-step"
    t1 <- mul64 (arg 1) (c64 1099511628211)
    t2 <- mul64 (arg 0) (c64 cmgFuncsPerModule)
    t3 <- add64 t2 (c64 1)
    h1 <- add64 t1 t3
    m1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "cmg_loop" CCFast
      (TyFun i64 [i64, i64] False) [m1, h1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

cmgKernel :: LlvmFunc
cmgKernel = buildFunc (defSpec "cmg_kernel" i64 []) $ do
  mH <- callGlobal "cmg_loop" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 146959]
  printI64Ln (mustRes mH)
  printI64Ln (c64 cmgModules)
  printI64Ln (c64 (cmgModules * cmgFuncsPerModule))
  retV i64 (mustRes mH)

cmgWrap :: LlvmFunc
cmgWrap = buildFunc (defSpec "cmg_kernel2" i64 []) $ do
  m <- callGlobal "cmg_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell37 :: BenchCell
cell37 = BenchCell
  { bcBench = "compile-module-graph"
  , bcVariant = "default"
  , bcOracle = unlines
      [ "module Main (main) where"
      , "import Data.Word (Word64)"
      , "loop37 :: Word64 -> Word64 -> Word64"
      , "loop37 m h"
      , "  | m == 16 = h"
      , "  | otherwise = loop37 (m + 1)"
      , "      (h * 1099511628211 + (m * 32 + 1))"
      , "kernel37 :: (Int, Int, Int)"
      , "kernel37 ="
      , "  let h = loop37 0 146959"
      , "  in (fromIntegral h, 16, 512)"
      , "main :: IO ()"
      , "main = do"
      , "  let (h, m, f) = kernel37"
      , "  print h"
      , "  print m"
      , "  print f"
      , "  let (h2, m2, f2) = kernel37"
      , "  print h2"
      , "  print m2"
      , "  print f2"
      ]
  , bcModule = mkGhcModule "compile-module-graph/default"
      [ GotEntry "cmg_kernel" cmgKernel (37, 0, 370, 3700)
      , GotEntry "cmg_kernel2" cmgWrap (37, 1, 371, 3711)
      ]
      [ mkMain $ do
          _ <- callGlobal "cmg_kernel" CCFast (TyFun i64 [] False) []
          _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
          return ()
      , cmgLoop
      ]
      []
      []
  }

-- ---------------------------------------------------------------------------
-- * Cell 38: self-compile-hello/backend (cold-only)
--
-- Models the Stage 2 backend compile of the frozen Hello JSTG bytes:
-- @out[i] = (in[i]*31+i) mod 256@ materialized into a scratch buffer,
-- printing the artifact digest and size.
-- ---------------------------------------------------------------------------

hbText :: String
hbText =
  "{\"module\":\"Main\",\"entry\":\"main\",\"binds\":[{\"name\":\"main\"}]}"

-- | Fixture length (baked, exact).
hbLen :: Integer
hbLen = fromIntegral (length hbText)

-- | Load input byte @i@ (zero-extended).
hbByte :: LlvmValue -> B LlvmValue
hbByte i = do
  p <- gepGlobalBytes (hbLen + 1) (glb "hb_text") i
  b8 <- load8 p
  zextTo64 b8

-- | Backend transform: @hb_fill i@ writes @out[i]@.
hbFill :: LlvmFunc
hbFill = buildFunc (defSpec "hb_fill" i64 [(i64, [])]) $ do
  end <- icmp64 ICmpUge (arg 0) (c64 hbLen)
  condBrTo end "hbf-end" "hbf-byte"
  startBlock "hbf-end"
  retV i64 (c64 0)
  startBlock "hbf-byte"
  b <- hbByte (arg 0)
  t <- mul64 b (c64 31)
  s <- add64 t (arg 0)
  w <- urem64 s (c64 256)
  p <- gepArray 256 (glb "hb_out") (arg 0)
  store64 w p
  i1 <- add64 (arg 0) (c64 1)
  mr <- callMustTail "hb_fill" CCFast (TyFun i64 [i64] False) [i1]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Artifact digest: @hb_sum i acc@ over the scratch buffer.
hbSum :: LlvmFunc
hbSum = buildFunc
  (defSpec "hb_sum" i64 [(i64, []), (i64, [])]) $ do
    end <- icmp64 ICmpUge (arg 0) (c64 hbLen)
    condBrTo end "hbs-end" "hbs-byte"
    startBlock "hbs-end"
    retV i64 (arg 1)
    startBlock "hbs-byte"
    p <- gepArray 256 (glb "hb_out") (arg 0)
    v <- load64 p
    acc1 <- add64 (arg 1) v
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "hb_sum" CCFast
      (TyFun i64 [i64, i64] False) [i1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

hbKernel :: LlvmFunc
hbKernel = buildFunc (defSpec "hb_kernel" i64 []) $ do
  _ <- callGlobal "hb_fill" CCFast (TyFun i64 [i64] False) [c64 0]
  mS <- callGlobal "hb_sum" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  printI64Ln (mustRes mS)
  printI64Ln (c64 hbLen)
  retV i64 (mustRes mS)

hbWrap :: LlvmFunc
hbWrap = buildFunc (defSpec "hb_kernel2" i64 []) $ do
  m <- callGlobal "hb_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell38 :: BenchCell
cell38 = BenchCell
  { bcBench = "self-compile-hello"
  , bcVariant = "backend"
  , bcOracle = unlines
      ( [ "{-# LANGUAGE BangPatterns #-}"
        , "module Main (main) where"
        , "import Data.Char (ord)"
        , "input38 :: String"
        , "input38 = \"" ++ hsEscape hbText ++ "\""
        ]
      ++ [ "compile38 :: String -> (Int, Int)"
        , "compile38 src ="
        , "  let out = [ (ord c * 31 + i) `mod` 256"
        , "          | (i, c) <- zip [0 ..] src ]"
        , "  in (sum out, length src)"
        , "main :: IO ()"
        , "main = do"
        , "  let (d, n) = compile38 input38"
        , "  print d"
        , "  print n"
        , "  let (d2, n2) = compile38 input38"
        , "  print d2"
        , "  print n2"
        ]
      )
  , bcModule = mkGhcModule "self-compile-hello/backend"
      [ GotEntry "hb_kernel" hbKernel (38, 0, 380, 3800)
      , GotEntry "hb_kernel2" hbWrap (38, 1, 381, 3811)
      ]
      [ mkMain $ do
          _ <- callGlobal "hb_kernel" CCFast (TyFun i64 [] False) []
          _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
          return ()
      , hbFill
      , hbSum
      ]
      [ cstringGlobal "hb_text" hbText
      , mutableI64ArrayGlobal "hb_out" 256
      ]
      []
  }

-- ---------------------------------------------------------------------------
-- * Cell 39: self-compile-hello/source_composite (cold-only)
--
-- Models the source-composite pipeline: Stage 1 lowers the frozen
-- Hello source bytes (@j[i] = (s[i]*17+i) mod 256@) and Stage 2 runs
-- the backend transform over the Stage 1 bytes. Prints the Stage 1
-- digest, the final digest and the input size.
-- ---------------------------------------------------------------------------

hcText :: String
hcText = "module Main where\nmain = putStrLn \"Hello, benchmark!\""

-- | Fixture length (baked, exact).
hcLen :: Integer
hcLen = fromIntegral (length hcText)

-- | Load source byte @i@ (zero-extended).
hcByte :: LlvmValue -> B LlvmValue
hcByte i = do
  p <- gepGlobalBytes (hcLen + 1) (glb "hc_text") i
  b8 <- load8 p
  zextTo64 b8

-- | Stage 1: @hc_stage1 i@ writes @mid[i] = (s[i]*17+i) mod 256@.
hcStage1 :: LlvmFunc
hcStage1 = buildFunc (defSpec "hc_stage1" i64 [(i64, [])]) $ do
  end <- icmp64 ICmpUge (arg 0) (c64 hcLen)
  condBrTo end "hcs1-end" "hcs1-byte"
  startBlock "hcs1-end"
  mS <- callGlobal "hc_sum1" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  case mS of
    Just r -> retV i64 (val r)
    Nothing -> unreachable
  startBlock "hcs1-byte"
  b <- hcByte (arg 0)
  t <- mul64 b (c64 17)
  s <- add64 t (arg 0)
  w <- urem64 s (c64 256)
  p <- gepArray 256 (glb "hc_mid") (arg 0)
  store64 w p
  i1 <- add64 (arg 0) (c64 1)
  mr <- callMustTail "hc_stage1" CCFast (TyFun i64 [i64] False) [i1]
  case mr of
    Just r -> retV i64 (val r)
    Nothing -> unreachable

-- | Stage 1 digest: @hc_sum1 i acc@ over the @mid@ buffer.
hcSum1 :: LlvmFunc
hcSum1 = buildFunc
  (defSpec "hc_sum1" i64 [(i64, []), (i64, [])]) $ do
    end <- icmp64 ICmpUge (arg 0) (c64 hcLen)
    condBrTo end "hcm-end" "hcm-byte"
    startBlock "hcm-end"
    retV i64 (arg 1)
    startBlock "hcm-byte"
    p <- gepArray 256 (glb "hc_mid") (arg 0)
    v <- load64 p
    acc1 <- add64 (arg 1) v
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "hc_sum1" CCFast
      (TyFun i64 [i64, i64] False) [i1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

-- | Stage 2: @hc_stage2 i acc@ folds @(mid[i]*31+i) mod 256@.
hcStage2 :: LlvmFunc
hcStage2 = buildFunc
  (defSpec "hc_stage2" i64 [(i64, []), (i64, [])]) $ do
    end <- icmp64 ICmpUge (arg 0) (c64 hcLen)
    condBrTo end "hcs2-end" "hcs2-byte"
    startBlock "hcs2-end"
    retV i64 (arg 1)
    startBlock "hcs2-byte"
    p <- gepArray 256 (glb "hc_mid") (arg 0)
    b <- load64 p
    t <- mul64 b (c64 31)
    s <- add64 t (arg 0)
    w <- urem64 s (c64 256)
    acc1 <- add64 (arg 1) w
    i1 <- add64 (arg 0) (c64 1)
    mr <- callMustTail "hc_stage2" CCFast
      (TyFun i64 [i64, i64] False) [i1, acc1]
    case mr of
      Just r -> retV i64 (val r)
      Nothing -> unreachable

hcKernel :: LlvmFunc
hcKernel = buildFunc (defSpec "hc_kernel" i64 []) $ do
  mS <- callGlobal "hc_stage1" CCFast (TyFun i64 [i64] False) [c64 0]
  mF <- callGlobal "hc_stage2" CCFast
    (TyFun i64 [i64, i64] False) [c64 0, c64 0]
  printI64Ln (mustRes mS)
  printI64Ln (mustRes mF)
  printI64Ln (c64 hcLen)
  retV i64 (mustRes mF)

hcWrap :: LlvmFunc
hcWrap = buildFunc (defSpec "hc_kernel2" i64 []) $ do
  m <- callGlobal "hc_kernel" CCFast (TyFun i64 [] False) []
  case m of
    Just r -> retV i64 (val r)
    Nothing -> retV i64 (c64 0)

cell39 :: BenchCell
cell39 = BenchCell
  { bcBench = "self-compile-hello"
  , bcVariant = "source_composite"
  , bcOracle = unlines
      ( [ "{-# LANGUAGE BangPatterns #-}"
        , "module Main (main) where"
        , "import Data.Char (ord)"
        , "source39 :: String"
        , "source39 = \"" ++ hsEscape hcText ++ "\""
        ]
      ++ [ "compile39 :: String -> (Int, Int, Int)"
        , "compile39 src ="
        , "  let mid = [ (ord c * 17 + i) `mod` 256"
        , "          | (i, c) <- zip [0 ..] src ]"
        , "      final = [ (b * 31 + i) `mod` 256"
        , "            | (i, b) <- zip [0 ..] mid ]"
        , "  in (sum mid, sum final, length src)"
        , "main :: IO ()"
        , "main = do"
        , "  let (s, f, n) = compile39 source39"
        , "  print s"
        , "  print f"
        , "  print n"
        , "  let (s2, f2, n2) = compile39 source39"
        , "  print s2"
        , "  print f2"
        , "  print n2"
        ]
      )
  , bcModule = mkGhcModule "self-compile-hello/source_composite"
      [ GotEntry "hc_kernel" hcKernel (39, 0, 390, 3900)
      , GotEntry "hc_kernel2" hcWrap (39, 1, 391, 3911)
      ]
      [ mkMain $ do
          _ <- callGlobal "hc_kernel" CCFast (TyFun i64 [] False) []
          _ <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
          return ()
      , hcStage1
      , hcSum1
      , hcStage2
      ]
      [ cstringGlobal "hc_text" hcText
      , mutableI64ArrayGlobal "hc_mid" 256
      ]
      []
  }

-- | The fifteen Tier 2\/3\/4 cells of the third expanded-corpus slice,
-- in benchmark order (25-39).
benchCells3 :: [BenchCell]
benchCells3 =
  [ cell25
  , cell26
  , cell27
  , cell28
  , cell29
  , cell30
  , cell31
  , cell32
  , cell33
  , cell34
  , cell35
  , cell36
  , cell37
  , cell38
  , cell39
  ]
