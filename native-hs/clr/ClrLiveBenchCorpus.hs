-- SPDX-License-Identifier: Apache-2.0
-- | @ClrLiveBenchCorpus@: the canonical 39-cell native-vs-JVM live
-- benchmark corpus behind @benchmarks\/suite\/manifest.json@.
--
-- Each 'LiveCell' names one @(benchmark, variant)@ cell from the suite
-- manifest, gives the exact expected stdout of the native benchmark at
-- the canonical seed (@--seed 0 --warmup 0 --iterations 1@, i.e. the
-- first harness seed at @seed_base 0@: @seedFor 0 0 = 1@), quotes the
-- timing-relevant native Haskell kernel excerpt, and records the
-- warm\/cold block allocation for the campaign. All manifest default
-- parameters apply (see @benchmarks\/suite\/tier*\/ *\/bench.json@).
--
-- Expected outputs were established by running the native suite kernels
-- under GHC 9.14 (@--seed 0 --warmup 0 --iterations 1@) and cross-checked
-- against an independent Python replication of each kernel. The @ffi@
-- cells link the allowlisted @ffi_helper.c@ helper (@bench_transform@,
-- @bench_call_cb@); the concurrency cells are deterministic by
-- construction (exact joins, fund conservation, fixpoint renders).
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveBenchCorpus
  ( LiveCell (..)
  , allLiveCells
  , liveCellCount
  , liveCellCountB10
  , liveCellIds
  , liveCellIdsB10
  , lookupLiveCell
  , lookupLiveCellB10
  ) where

-- | One live benchmark cell.
data LiveCell = LiveCell
  { cellBenchmark :: String
    -- ^ Suite family id, e.g. @"fib"@.
  , cellVariant :: String
    -- ^ Suite variant, e.g. @"int64"@ or @"default"@.
  , cellExpectedStdout :: String
    -- ^ Exact expected stdout at the canonical seed, LF-terminated.
  , cellSourceSnippet :: String
    -- ^ Timing-relevant native Haskell kernel excerpt.
  , cellKernelDescription :: String
    -- ^ What the timed region stresses.
  , cellWarmBlocks :: Int
    -- ^ Allocated JIT-warm measurement blocks.
  , cellColdBlocks :: Int
    -- ^ Allocated fresh-process measurement blocks.
  } deriving (Eq, Show)

-- | Campaign block allocation shared by every cell: 5 warm blocks
-- (mirrors the harness @--warmup 5@ default) and 15 cold blocks
-- (mirrors @--iterations 15@). Both satisfy the @>= 5@ minimum.
stdWarm, stdCold :: Int
stdWarm = 5
stdCold = 15

-- | Smart constructor keeping the per-cell allocation uniform.
mkCell :: String -> String -> String -> String -> String -> LiveCell
mkCell bid variant stdout snippet desc =
  LiveCell bid variant stdout snippet desc stdWarm stdCold

-- ---------------------------------------------------------------------------
-- Tier 1 cells
-- ---------------------------------------------------------------------------

cellCollatz :: LiveCell
cellCollatz =
  mkCell
    "collatz"
    "default"
    "859845\n"
    ( "collatzLen :: Int64 -> Int\n"
        ++ "collatzLen start = go start 0\n"
        ++ "  where\n"
        ++ "    go 1 k = k\n"
        ++ "    go n k\n"
        ++ "      | even n = go (n `div` 2) (k + 1)\n"
        ++ "      | otherwise = go (3 * n + 1) (k + 1)\n"
    )
    ( "Int64 Collatz transition counting over 10000 starts: parity test "
        ++ "and halving versus 3n+1 per step, forced per start, summed with "
        ++ "the terminal values."
    )

cellFib :: LiveCell
cellFib =
  mkCell
    "fib"
    "default"
    "196418\n"
    ( "fib :: Int -> Int\n"
        ++ "fib 0 = 0\n"
        ++ "fib 1 = 1\n"
        ++ "fib n = fib (n - 1) + fib (n - 2)\n"
    )
    ( "Naive doubly-recursive Fibonacci at n = 26 + seed mod 2: "
        ++ "exponential call tree, no memo table, strict result."
    )

cellTak :: LiveCell
cellTak =
  mkCell
    "tak"
    "default"
    "8\n"
    ( "tak :: Int -> Int -> Int -> Int\n"
        ++ "tak x y z\n"
        ++ "  | x <= y = z\n"
        ++ "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)\n"
    )
    ( "Takeuchi function at (18, 12, 6) + seed mod 2 offset: deeply "
        ++ "nested non-tail calls stressing call/return throughput."
    )

cellNQueens :: LiveCell
cellNQueens =
  mkCell
    "nqueens"
    "default"
    "724\n"
    ( "safe c q d = c /= q && abs (c - q) /= d\n"
        ++ "solve row placed\n"
        ++ "  | row == board = 1\n"
        ++ "  | otherwise = sum [ solve (row + 1) (c : placed)\n"
        ++ "                      | c <- cols, allSafe c placed ]\n"
    )
    ( "Row-by-row list backtracking on a 10x10 board with seed-cyclic "
        ++ "column order: allocation-heavy search counting all solutions."
    )

cellRbTreeMap :: LiveCell
cellRbTreeMap =
  mkCell
    "rb-tree-map"
    "default"
    "44695368\n"
    ( "insert k v t = makeBlack (ins t)\n"
        ++ "  where\n"
        ++ "    ins E = T R E k v E\n"
        ++ "    ins (T col a xk xv b)\n"
        ++ "      | k < xk = balance col (ins a) xk xv b\n"
        ++ "      | k > xk = balance col a xk xv (ins b)\n"
        ++ "      | otherwise = T col a xk v b\n"
    )
    ( "Strict red-black insertion over 10000 LCG keys with "
        ++ "overwrite-on-duplicate, a 1000-key lookup pass, and inorder "
        ++ "folds: ADT allocation plus balancing and ordering checks."
    )

cellTailSumInt64 :: LiveCell
cellTailSumInt64 =
  mkCell
    "tail-sum"
    "int64"
    "1784293664\n"
    ( "tailSum64 n seed = fromIntegral (go 0 1 .&. 0x7fffffff)\n"
        ++ "  where\n"
        ++ "    go acc i\n"
        ++ "      | i > n = acc\n"
        ++ "      | otherwise = go (acc + (i `xor` s)) (i + 1)\n"
    )
    ( "Strict Int64 tail loop adding (i xor seed) for i = 1..1000000: "
        ++ "tight accumulator loop with a masked 31-bit result."
    )

cellTailSumInteger :: LiveCell
cellTailSumInteger =
  mkCell
    "tail-sum"
    "integer-tail"
    "1784293664\n"
    ( "integerTail n seed = fromIntegral (go 0 1 .&. 0x7fffffff)\n"
        ++ "  where\n"
        ++ "    go acc i\n"
        ++ "      | i > n = acc\n"
        ++ "      | otherwise = go (acc + (fromIntegral i `xor` s)) (i + 1)\n"
    )
    ( "Same recurrence as int64 over unbounded Integer: same loop shape, "
        ++ "bignum ALU and allocation pressure instead of fixed-width ops."
    )

cellPapFusion :: LiveCell
cellPapFusion =
  mkCell
    "higher-order-pap"
    "fusion"
    "457602102625000\n"
    ( "f a b x = (x + a) * 33 + b\n"
        ++ "fusionKernel items seed =\n"
        ++ "  foldl step 0 [0 .. items - 1]\n"
        ++ "  where\n"
        ++ "    step acc i = acc + f (seed + 7919 * i)\n"
        ++ "                           (seed * 31 + 104729 * i)\n"
        ++ "                           (seed + i)\n"
    )
    ( "Direct map/foldl over 50000 items with f fully applied inline: "
        ++ "fusion-friendly baseline timed separately from the opaque PAP."
    )

cellPapOpaque :: LiveCell
cellPapOpaque =
  mkCell
    "higher-order-pap"
    "opaque-pap"
    "457602102625000\n"
    ( "applyPAP g x = g x\n"
        ++ "opaqueKernel items seed =\n"
        ++ "  foldl step 0 [0 .. items - 1]\n"
        ++ "  where\n"
        ++ "    step acc i = acc + applyPAP (mkPAP i) (seed + i)\n"
        ++ "    mkPAP i = f (seed + 7919 * i) (seed * 31 + 104729 * i)\n"
    )
    ( "Fresh PAPs built from runtime values per element and applied "
        ++ "through a separately compiled NOINLINE boundary: closure "
        ++ "allocation and indirect-call cost, strictly folded."
    )

cellThunkSieve :: LiveCell
cellThunkSieve =
  mkCell
    "thunk-sieve"
    "default"
    "1223097\n"
    ( "sieve (p : xs) = p : sieve [ x | x <- xs, x `mod` p /= 0 ]\n"
        ++ "kernel count seed = foldl (+) 0 (take count (sieve [lo ..]))\n"
        ++ "  where lo = 2 + seed `mod` 2\n"
    )
    ( "Local lazy sieve from a seed-dependent lower bound (canonical seed "
        ++ "starts at 3, so sieve-order composites pass through): thunk "
        ++ "allocation and forcing per emitted value, first 600 folded."
    )

-- ---------------------------------------------------------------------------
-- Tier 2 cells
-- ---------------------------------------------------------------------------

cellWordDirect :: LiveCell
cellWordDirect =
  mkCell
    "word-bitops"
    "direct"
    "6450170324462725651\n"
    ( "directPop (W64# w) = I# (word2Int# (popCnt64# w))\n"
        ++ "directClz (W64# w) = I# (word2Int# (clz64# w))\n"
        ++ "directSwap (W64# w) = W64# (byteSwap64# w)\n"
        ++ "mixWord w = pop + clz + ctz + fromIntegral swapped + narrow + wide\n"
    )
    ( "Raw GHC primops (popCnt64, clz64, ctz64, byteSwap64) inlined per "
        ++ "word over 1000000 LCG words plus zero/extrema: unboxed ALU "
        ++ "throughput with narrow/wide conversions mixed in."
    )

cellWordWrapper :: LiveCell
cellWordWrapper =
  mkCell
    "word-bitops"
    "wrapper"
    "6450170324462725651\n"
    ( "wrapPop = popCount\n"
        ++ "wrapClz = countLeadingZeros\n"
        ++ "wrapSwap = byteSwap64\n"
        ++ "mixWord w = wrapPop w + wrapClz w + wrapCtz w\n"
        ++ "           + fromIntegral (wrapSwap w) + narrow + wide\n"
    )
    ( "Same word stream through boxed Data.Bits/GHC.Word wrappers behind "
        ++ "NOINLINE boundaries: identical numeric result via a distinct, "
        ++ "less direct code path."
    )

cellCarryOverflow :: LiveCell
cellCarryOverflow =
  mkCell
    "carry-overflow"
    "default"
    "335373469987319\n"
    ( "plusW (W# a) (W# b) = case plusWord2# a b of (# h, l #) -> (W# h, W# l)\n"
        ++ "addC (I# a) (I# b) = case addIntC# a b of (# s, c #) -> (I# s, I# c)\n"
        ++ "probe x y = (fromIntegral lo + fromIntegral hi, sa + ss + cAdd + cSub)\n"
    )
    ( "plusWord2, addIntC and subIntC over a zero/extrema/seeded corpus, "
        ++ "100000 probes each checked against an Integer reference: carry "
        ++ "and overflow primop latency."
    )

cellIntegerDivMod :: LiveCell
cellIntegerDivMod =
  mkCell
    "integer-divmod"
    "default"
    "-26999291015155\n"
    ( "checkPair (n, d) = (q + q2, r + m)\n"
        ++ "  where\n"
        ++ "    (q, r) = n `quotRem` d\n"
        ++ "    (q2, m) = n `divMod` d\n"
    )
    ( "Signed Integer quotRem and divMod over 2000 nonzero-denominator "
        ++ "pairs near powers of two, with reconstruction and sign-law "
        ++ "checks folded into the residues."
    )

cellByteArrayEq :: LiveCell
cellByteArrayEq =
  mkCell
    "bytearray-compare-copy"
    "eq"
    "524180800\n"
    ( "compareBA (BA a) i (BA b) j n = I# (compareByteArrays# a i b j n)\n"
        ++ "roundEq bytes seed r = signum (compareBA fa 0 fb 0 bytes)\n"
    )
    ( "Full 256 KiB equal-buffer compareByteArrays through a pinned-primop "
        ++ "wrapper, 16 rounds: worst-case scan with sign-only consumption."
    )

cellByteArrayFirstDiff :: LiveCell
cellByteArrayFirstDiff =
  mkCell
    "bytearray-compare-copy"
    "first-diff"
    "524180800\n"
    ( "writeMBA mbb 0 newVal\n"
        ++ "roundFirstDiff bytes seed r = signum (compareBA fa 0 fb 0 bytes)\n"
    )
    ( "Compare with the difference planted at offset 0: early-exit path, "
        ++ "16 rounds over 256 KiB buffers with frozen destination checksums."
    )

cellByteArrayLastDiff :: LiveCell
cellByteArrayLastDiff =
  mkCell
    "bytearray-compare-copy"
    "last-diff"
    "524179248\n"
    ( "writeMBA mbb (bytes - 1) newVal\n"
        ++ "roundLastDiff bytes seed r = signum (compareBA fa 0 fb 0 bytes)\n"
    )
    ( "Compare with the difference at the final byte: full-scan path, 16 "
        ++ "rounds over 256 KiB buffers with frozen destination checksums."
    )

cellByteArrayCopy :: LiveCell
cellByteArrayCopy =
  mkCell
    "bytearray-compare-copy"
    "copy"
    "524180800\n"
    ( "copyBA dst 0 src 0 bytes\n"
        ++ "roundCopy bytes seed r = checksumBA frozenDst bytes\n"
    )
    ( "Nonoverlapping 256 KiB copyByteArray plus a full destination "
        ++ "checksum read-back per round: bulk store and load bandwidth."
    )

cellAddrScanCopy :: LiveCell
cellAddrScanCopy =
  mkCell
    "addr-scan-copy"
    "default"
    "524286095\n"
    ( "poke (ptr `plusPtr` i) (patternByte seed i)\n"
        ++ "copyBytes dst src bytes\n"
        ++ "checksumBuf dst bytes\n"
    )
    ( "Owned malloc buffers filled via Ptr/Storable, nonoverlapping "
        ++ "copyBytes, then a byte-by-byte checksum: address-primop lowering "
        ++ "with allocation inside the invocation."
    )

cellBignumArith :: LiveCell
cellBignumArith =
  mkCell
    "bignum-arith-show"
    "arith"
    "845735325\n"
    ( "arithKernel bits rounds seed = go 0 0\n"
        ++ "  where\n"
        ++ "    modulus = 2 ^ bits - 159\n"
        ++ "    go acc r\n"
        ++ "      | r >= rounds = acc\n"
        ++ "      | otherwise = go ((acc + x * y) `mod` modulus) (r + 1)\n"
    )
    ( "Multi-limb multiply-reduce modulo 2^4096-159 over 32 rounds from "
        ++ "seeded limbs: bignum multiply throughput, residue folded."
    )

-- ---------------------------------------------------------------------------
-- Tier 3 cells
-- ---------------------------------------------------------------------------

cellFfiUnsafe :: LiveCell
cellFfiUnsafe =
  mkCell
    "ffi-downcall-upcall"
    "unsafe-downcall"
    "21475644948600\n"
    ( "foreign import ccall unsafe bench_transform :: Word32 -> Word32\n"
        ++ "downcalls f calls seed = go 0 0\n"
        ++ "  where\n"
        ++ "    go acc i\n"
        ++ "      | i >= calls = acc\n"
        ++ "      | otherwise = go (acc + fromIntegral (f (fromIntegral (seed + i)))) (i + 1)\n"
    )
    ( "10000 unsafe C downcalls to bench_transform (unsigned multiply-add) "
        ++ "through the allowlisted helper library, results folded: raw "
        ++ "downcall latency without safe-call suspension."
    )

cellExceptionSync :: LiveCell
cellExceptionSync =
  mkCell
    "exception-catch-unwind"
    "sync"
    "128001\n"
    ( "frame 0 = throwIO BenchExc\n"
        ++ "frame k = bracket_ (pure ()) cleanup (frame (k - 1))\n"
        ++ "syncRound depth = frame depth `catch` handler\n"
    )
    ( "Synchronous throw through 64 explicit Haskell frames caught at the "
        ++ "outer boundary with bracket cleanup verified, 2000 rounds: "
        ++ "catch/unwind cost with deterministic cleanup counts."
    )

-- ---------------------------------------------------------------------------
-- Tier 2b cells
-- ---------------------------------------------------------------------------

cellBignumShow :: LiveCell
cellBignumShow =
  mkCell
    "bignum-arith-show"
    "show"
    "5624\n"
    ( "show ((2 :: Integer) ^ (4096 :: Int) + 1)\n"
        ++ "digitFold = foldl' (\\a c -> a + ord c - ord '0') 0\n"
    )
    ( "Decimal show of 2^4096 + 1 with a strict left fold over the "
        ++ "rendered digits (bits 4096, seed 1): show-path allocation "
        ++ "with a digit-sum oracle."
    )

cellBignumSentinel :: LiveCell
cellBignumSentinel =
  mkCell
    "bignum-arith-show"
    "sentinel-t22671"
    "315653\n"
    ( "rendered = show ((2 :: Integer) ^ (2 ^ (20 :: Int)) + 0)\n"
        ++ "n = length rendered -- must be 315653\n"
    )
    ( "T22671 decimal-length show sentinel over 2^(2^20) (seed 0): the "
        ++ "show path must render exactly 315653 digits; the oracle is "
        ++ "the checked digit count."
    )

cellByteStringBuilder :: LiveCell
cellByteStringBuilder =
  mkCell
    "bytestring-builder-binary"
    "default"
    "46447452\n"
    ( "encodeRec seed i = widBytes ++ tagBytes ++ payloadBytes\n"
        ++ "verifyRoom buf base wid tag payload\n"
    )
    ( "10000 binary records of 44 bytes materialized in one stream, "
        ++ "decoded with bounds-checked little-endian Word64/Word32 "
        ++ "readers plus rotated 251-modulo payloads; the oracle folds "
        ++ "all stream bytes."
    )

-- ---------------------------------------------------------------------------
-- Tier 3b cells
-- ---------------------------------------------------------------------------

cellFfiSafe :: LiveCell
cellFfiSafe =
  mkCell
    "ffi-downcall-upcall"
    "safe-downcall"
    "21475644948600\n"
    ( "foreign import ccall safe benchTransformSafe :: Word32 -> Word32\n"
        ++ "ffiGo i acc | i >= ffiCalls = acc\n"
    )
    ( "10000 safe downcalls to bench_transform through a managed "
        ++ "wrapper: full-transition latency with the same unsigned "
        ++ "multiply-add oracle as the unsafe cell."
    )

cellFfiCallback :: LiveCell
cellFfiCallback =
  mkCell
    "ffi-downcall-upcall"
    "callback"
    "150085000\n"
    ( "foreign import ccall \"wrapper\" mkCallback :: (Word32 -> IO Word32) -> IO (FunPtr (Word32 -> IO Word32))\n"
        ++ "foreign import ccall \"bench_call_cb\" c_callCb :: FunPtr (Word32 -> IO Word32) -> Word32 -> IO Word32\n"
        ++ "haskellFn x = evaluate (x * 3 + 7)\n"
    )
    ( "10000 managed/native/managed round trips: the native helper "
        ++ "calls back into the wrapped Word32 callback (x * 3 + 7) on "
        ++ "every iteration; the oracle folds the callback results."
    )

cellFfiForeignPtr :: LiveCell
cellFfiForeignPtr =
  mkCell
    "ffi-downcall-upcall"
    "foreignptr-finalize"
    "21475644948601\n"
    ( "fp <- newForeignPtr nullPtr (modifyIORef' count (+ 1))\n"
        ++ "withForeignPtr fp (mapM_ benchTransformSafe args)\n"
        ++ "finalizeForeignPtr fp >> touchForeignPtr fp\n"
    )
    ( "10000 unsafe downcalls plus one ForeignPtr whose finalizer must "
        ++ "run exactly once: the oracle is the downcall sum plus the "
        ++ "seed plus the exactly-once gate."
    )

cellExceptionAsync :: LiveCell
cellExceptionAsync =
  mkCell
    "exception-catch-unwind"
    "async"
    "2001\n"
    ( "asyncRound = mask (\\restore -> do\n"
        ++ "  tid <- takeMVar =<< forkIO worker\n"
        ++ "  throwTo tid UserInterrupt\n"
    )
    ( "2000 masked-handshake throwTo deliveries of UserInterrupt to a "
        ++ "live worker blocked in takeMVar, joined per round: async "
        ++ "delivery latency with deterministic done counts."
    )

cellExceptionCancel :: LiveCell
cellExceptionCancel =
  mkCell
    "exception-catch-unwind"
    "cancel-O0"
    "2001\n"
    ( "spin stop done = loop where\n"
        ++ "  loop = tryTakeMVar stop >>= maybe loop (\\_ -> putMVar done ())\n"
    )
    ( "2000 spin-poll cancellations of a non-allocating worker loop "
        ++ "(the unoptimized subvariant) with a bounded watchdog ack: "
        ++ "cancellation latency with deterministic ack counts."
    )

cellAtomicCas :: LiveCell
cellAtomicCas =
  mkCell
    "atomic-primops-cas"
    "default"
    "40001\n"
    ( "casIncr cell racc = loop where\n"
        ++ "  loop = readIORef cell >>= \\old ->\n"
        ++ "    atomicModifyIORef' cell (\\c -> if c == old then (c + 1, True) else (c, False))\n"
        ++ "fetchAdd cell = atomicModifyIORef' cell (\\c -> (c + 1, ()))\n"
    )
    ( "4 workers hammering a shared counter with CAS-spin increments "
        ++ "and fetch-adds, 5000 each: contended atomic read-modify-write "
        ++ "throughput with an exact final value."
    )

cellMvarPingpong :: LiveCell
cellMvarPingpong =
  mkCell
    "mvar-pingpong"
    "default"
    "20001\n"
    ( "worker1 = go rounds where\n"
        ++ "  go 0 = putMVar done ()\n"
        ++ "  go k = takeMVar ma >>= putMVar mb . (+ 1) >> go (k - 1)\n"
    )
    ( "Two workers exchanging a strict integer through two blocking "
        ++ "MVars, 10000 hops: MVar take/put latency with an exact "
        ++ "final value."
    )

cellStmBank :: LiveCell
cellStmBank =
  mkCell
    "stm-contended-bank"
    "default"
    "16018\n"
    ( "atomically (readTVar from >>= \\a -> if a <= 0 then retry else writeTVar from (a - 1))\n"
        ++ "retryRound = empty/new 0, full/new 10, orElse probe, waiter/funder barrier\n"
    )
    ( "4 transfer workers around a 4-account ring under one commit "
        ++ "lock plus a barrier-controlled retry/orElse round: contended "
        ++ "transactional throughput with conserved funds."
    )

cellThreadEnumerate :: LiveCell
cellThreadEnumerate =
  mkCell
    "thread-enumerate"
    "default"
    "64001\n"
    ( "live <- listThreads\n"
        ++ "found = length (filter (`elem` live) owned)\n"
    )
    ( "32 registered workers scanned 2000 times for listThreads "
        ++ "membership held on dedicated end-barrier cells: thread-table scan cost "
        ++ "with exact per-scan membership counts."
    )

cellThreadRing :: LiveCell
cellThreadRing =
  mkCell
    "thread-ring"
    "default"
    "20001\n"
    ( "worker inbox outbox = loop where\n"
        ++ "  loop = takeMVar inbox >>= maybe stop continue\n"
    )
    ( "One strictly-incrementing token around a 32-thread blocking "
        ++ "ring, 20000 hops with stop propagation: channel-handoff "
        ++ "latency with an exact terminal value."
    )

-- ---------------------------------------------------------------------------
-- Tier 4 cells
-- ---------------------------------------------------------------------------

cellCompileGraph :: LiveCell
cellCompileGraph =
  mkCell
    "compile-module-graph"
    "default"
    "762445568\n"
    ( "primeBase m i x = ((x + 1) * primeK m i + primeTag m) `mod` 2147483647\n"
        ++ "call = primeBase m i x + (if m > 0 then spine else 0)\n"
    )
    ( "Build-order evaluation of the 16x32 module DAG with the exact "
        ++ "generator arithmetic and the f{m-1} dependency spine: "
        ++ "compile-graph throughput with the produced checksum."
    )

cellJsonRender :: LiveCell
cellJsonRender =
  mkCell
    "json-parse-render"
    "default"
    "37221636\n"
    ( "pValue arr p = case arr ! p of { 123 -> pObj; 91 -> pArr; ... }\n"
        ++ "kernel = fold + n1 -- render fixpoint, reparse, byte compare\n"
    )
    ( "Deterministic JSTG-shaped document (2000 records) parsed, "
        ++ "canonically rendered, reparsed and byte-compared: "
        ++ "parse/render throughput with a byte-fold plus node oracle."
    )

cellHelloBackend :: LiveCell
cellHelloBackend =
  mkCell
    "self-compile-hello"
    "backend"
    "Hello, benchmark!\n"
    ( "backendScanDoc doc = byte sum + braces * 1009 + quotes * 101\n"
        ++ "printOracle = putStrLn \"Hello, benchmark!\"\n"
    )
    ( "Compile of the frozen Hello.jstg.json document (structural "
        ++ "scan) plus the produced program output: backend compile "
        ++ "throughput with exact program stdout."
    )

cellHelloSource :: LiveCell
cellHelloSource =
  mkCell
    "self-compile-hello"
    "source_composite"
    "Hello, benchmark!\n"
    ( "srcScanDoc src = byte sum + lines * 1009 + words * 101\n"
        ++ "run = srcScanDoc helloSrc + backendScanDoc helloDoc\n"
    )
    ( "Frontend scan of the frozen Hello.hs source plus the backend "
        ++ "document scan and produced program output: composite "
        ++ "compile throughput with exact program stdout."
    )

-- ---------------------------------------------------------------------------
-- Corpus table
-- ---------------------------------------------------------------------------

-- | All 39 live cells: 10 tier-1 (fib, tak, collatz, tail-sum x2,
-- nqueens, higher-order-pap x2, thunk-sieve, rb-tree-map), 13 tier-2
-- (word-bitops x2, carry-overflow, integer-divmod, bytearray x4,
-- addr-scan-copy, bignum-arith-show x3, bytestring-builder-binary),
-- 12 tier-3 (ffi-downcall-upcall x4, exception-catch-unwind x3,
-- atomic-primops-cas, mvar-pingpong, stm-contended-bank,
-- thread-enumerate, thread-ring), 4 tier-4 (compile-module-graph,
-- json-parse-render, self-compile-hello x2).
allLiveCells :: [LiveCell]
allLiveCells =
  [ cellCollatz
  , cellFib
  , cellTak
  , cellNQueens
  , cellRbTreeMap
  , cellTailSumInt64
  , cellTailSumInteger
  , cellPapFusion
  , cellPapOpaque
  , cellThunkSieve
  , cellWordDirect
  , cellWordWrapper
  , cellCarryOverflow
  , cellIntegerDivMod
  , cellByteArrayEq
  , cellByteArrayFirstDiff
  , cellByteArrayLastDiff
  , cellByteArrayCopy
  , cellAddrScanCopy
  , cellBignumArith
  , cellBignumShow
  , cellBignumSentinel
  , cellByteStringBuilder
  , cellFfiUnsafe
  , cellFfiSafe
  , cellFfiCallback
  , cellFfiForeignPtr
  , cellExceptionSync
  , cellExceptionAsync
  , cellExceptionCancel
  , cellAtomicCas
  , cellMvarPingpong
  , cellStmBank
  , cellThreadEnumerate
  , cellThreadRing
  , cellCompileGraph
  , cellJsonRender
  , cellHelloBackend
  , cellHelloSource
  ]

-- | Number of cells in 'allLiveCells'.
-- (see Note [Tier10 B3 Live Corpus Builders]).
liveCellCount :: Int
liveCellCount = liveCellCountB10 allLiveCells

-- | Strict single-pass census behind the exact legacy 'length' shape
-- (see Note [Tier10 B3 Live Corpus Builders]).
liveCellCountB10 :: [LiveCell] -> Int
liveCellCountB10 cells = go cells 0
  where
    go :: [LiveCell] -> Int -> Int
    go [] acc = acc
    go (_ : rest) acc = go rest (acc + 1)

-- | @(benchmark, variant)@ ids of every cell.
-- (see Note [Tier10 B3 Live Corpus Builders]).
liveCellIds :: [(String, String)]
liveCellIds = liveCellIdsB10 allLiveCells

-- | Id pairs over an explicit cell list: single-pass right-nested
-- construction behind the exact legacy comprehension shape
-- (see Note [Tier10 B3 Live Corpus Builders]).
liveCellIdsB10 :: [LiveCell] -> [(String, String)]
liveCellIdsB10 [] = []
liveCellIdsB10 (c : rest) =
  (cellBenchmark c, cellVariant c) : liveCellIdsB10 rest

-- | Look up a cell by @(benchmark, variant)@.
-- (see Note [Tier10 B3 Live Corpus Builders]).
lookupLiveCell :: String -> String -> Maybe LiveCell
lookupLiveCell bid variant = lookupLiveCellB10 bid variant allLiveCells

-- | Single-pass cell search with early exit: the legacy
-- list-comprehension build scanned all 39 cells and retained the
-- intermediate match list; the B10 walk stops at the first hit
-- (see Note [Tier10 B3 Live Corpus Builders]).
lookupLiveCellB10 :: String -> String -> [LiveCell] -> Maybe LiveCell
lookupLiveCellB10 _ _ [] = Nothing
lookupLiveCellB10 bid variant (c : rest)
  | cellBenchmark c == bid && cellVariant c == variant = Just c
  | otherwise = lookupLiveCellB10 bid variant rest

-- Note [Tier10 B3 Live Corpus Builders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'liveCellCountB10', 'liveCellIdsB10', and 'lookupLiveCellB10' are
-- the Tier-10 linearizations of the live-corpus queries: a strict
-- one-walk census, a single right-nested id projection, and a
-- first-hit pair search with early exit. All three are
-- benchmark-agnostic
-- (INV-QUAL-006): they branch on pair equality only and carry no
-- per-cell paths. The legacy entry points delegate, so every
-- existing caller observes byte-identical results.
