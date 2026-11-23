-- SPDX-License-Identifier: Apache-2.0
-- | Native-Haskell bench corpus for the WasmGC live-timing differential.
--
-- Each 'LiveBenchCell' pairs one canonical-suite benchmark variant with
-- the exact sibling WASI program name (provided by the concurrently
-- written @WasmGcLiveWasiEmitter@ sibling, referenced here by name
-- string only to avoid parallel-edit coupling) and with a complete
-- self-contained @module Main@ source text computing the same value the
-- WASI program prints on its first stdout line.
--
-- Sibling stdout protocol (for the integrator): line 1 holds the
-- space-separated signed-i64-decimal results; lines 2-6 hold the five
-- per-block times in nanoseconds.
module WasmGcLiveBenchCorpus
  ( LiveBenchCell (..)
  , liveBenchCells
  , cellId
  , cellNativeMain
  , mkTimedOracle
  ) where

-- | Build a self-contained 6-line-protocol timed oracle module source.
--
-- The generated @module Main@ runs @3@ untimed warmup iterations and @5@
-- timed in-process blocks, mirroring 'WasmGcLiveWasiEmitter.benchWarmup'
-- and 'WasmGcLiveWasiEmitter.benchBlocks'. The single-shot pure
-- expression must mention @salt@ (a runtime 'IORef' value, always @0@)
-- in its work input, and 'runOnce' is 'NOINLINE', so @ghc -O2@
-- full-laziness/CSE cannot hoist the pure computation out of the timed
-- blocks. Helpers must be functions (or scalar seeds) only: no constant
-- CAF thunks, which would memoize work across blocks. Line 1 is the
-- canonical result; lines 2-6 are the per-block 'getMonotonicTimeNSec'
-- deltas, parsed by 'WasmGcLiveRunner.parseLiveStdout'.
mkTimedOracle :: [String]
              -> String
              -> String
              -> String
              -> String
              -> String
mkTimedOracle extraImports helpers resTy expr printR5 = unlines $
  [ "module Main where"
  , ""
  , "import Control.Exception (evaluate)"
  , "import Data.IORef (newIORef, readIORef)"
  , "import Data.Int (Int64)"
  , "import Data.Word (Word64)"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  ] ++ extraImports ++
  [ ""
  ] ++ lines helpers ++
  [ ""
  , "{-# NOINLINE runOnce #-}"
  , "runOnce :: Int64 -> IO (" ++ resTy ++ ")"
  , "runOnce salt = evaluate (" ++ expr ++ ")"
  , ""
  , "timedBlock :: Int64 -> IO (" ++ resTy ++ ", Word64)"
  , "timedBlock salt = do"
  , "  t0 <- getMonotonicTimeNSec"
  , "  r <- runOnce salt"
  , "  t1 <- getMonotonicTimeNSec"
  , "  return (r, t1 - t0)"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  saltRef <- newIORef (0 :: Int64)"
  , "  salt <- readIORef saltRef"
  , "  _ <- runOnce salt"
  , "  _ <- runOnce salt"
  , "  _ <- runOnce salt"
  , "  (_, d1) <- timedBlock salt"
  , "  (_, d2) <- timedBlock salt"
  , "  (_, d3) <- timedBlock salt"
  , "  (_, d4) <- timedBlock salt"
  , "  (r5, d5) <- timedBlock salt"
  , "  " ++ printR5
  , "  print (d1 :: Word64)"
  , "  print (d2 :: Word64)"
  , "  print (d3 :: Word64)"
  , "  print (d4 :: Word64)"
  , "  print (d5 :: Word64)"
  ]

-- | One benchmark cell: canonical benchmark name, variant name, sibling
-- live program name, self-contained native Haskell source, timed block
-- count, documentary work units per timed block, and a one-line note.
data LiveBenchCell = LiveBenchCell
  { lbcBenchmark :: String
  , lbcVariant :: String
  , lbcLiveName :: String
  , lbcNativeHs :: String
  , lbcBlocks :: Int
  , lbcItersPerBlock :: Integer
  , lbcNotes :: String
  } deriving (Eq, Show)

-- | Cell identity: benchmark, colon, variant; matches 'lbcLiveName'.
cellId :: LiveBenchCell -> String
cellId c = lbcBenchmark c ++ ":" ++ lbcVariant c

-- | The self-contained native @module Main@ source text for a cell.
cellNativeMain :: LiveBenchCell -> String
cellNativeMain = lbcNativeHs

-- | Collatz step-sum over [1..10000]; steps(1) = 0.
srcCollatz :: String
srcCollatz = mkTimedOracle []
  (unlines
  [ "collatzSteps :: Int64 -> Int64"
  , "collatzSteps 1 = 0"
  , "collatzSteps n"
  , "  | even n    = 1 + collatzSteps (n `quot` 2)"
  , "  | otherwise = 1 + collatzSteps (3 * n + 1)"
  ])
  "Int64"
  "sum [collatzSteps n | n <- [1 + salt .. 10000 + salt]]"
  "print (r5 :: Int64)"

-- | Naive fib(26).
srcFib :: String
srcFib = mkTimedOracle []
  (unlines
  [ "fib :: Int64 -> Int64"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  ])
  "Int64"
  "fib (26 + salt)"
  "print (r5 :: Int64)"

-- | Classic tak(18, 12, 6).
srcTak :: String
srcTak = mkTimedOracle []
  (unlines
  [ "tak :: Int64 -> Int64 -> Int64 -> Int64"
  , "tak x y z"
  , "  | y >= x    = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  ])
  "Int64"
  "tak (18 + salt) (12 + salt) (6 + salt)"
  "print (r5 :: Int64)"

-- | Full N-queens solution count for N = 10 (expected 724).
srcNQueens :: String
srcNQueens = mkTimedOracle []
  (unlines
  [ "safe :: Int64 -> [Int64] -> Int64 -> Bool"
  , "safe _ [] _ = True"
  , "safe c (q : qs) d = c /= q && abs (c - q) /= d && safe c qs (d + 1)"
  , ""
  , "go :: Int64 -> [Int64] -> Int64 -> Int64"
  , "go n placed row"
  , "  | row == n  = 1"
  , "  | otherwise = sum [go n (c : placed) (row + 1) | c <- [0 .. n - 1], safe c placed 1]"
  , ""
  , "queens :: Int64 -> Int64"
  , "queens n = go n [] 0"
  ])
  "Int64"
  "queens (10 + salt)"
  "print (r5 :: Int64)"

-- | Okasaki red-black insert of [1..2000] ascending; prints sum and count.
srcRbTreeMap :: String
srcRbTreeMap = mkTimedOracle []
  (unlines
  [ "data Color = R | B deriving (Eq, Show)"
  , ""
  , "data Tree = E | T Color Tree Int64 Tree deriving (Eq, Show)"
  , ""
  , "balance :: Color -> Tree -> Int64 -> Tree -> Tree"
  , "balance B (T R (T R a x b) y c) z d = T R (T B a x b) y (T B c z d)"
  , "balance B (T R a x (T R b y c)) z d = T R (T B a x b) y (T B c z d)"
  , "balance B a x (T R (T R b y c) z d) = T R (T B a x b) y (T B c z d)"
  , "balance B a x (T R b y (T R c z d)) = T R (T B a x b) y (T B c z d)"
  , "balance col a x b = T col a x b"
  , ""
  , "insert :: Int64 -> Tree -> Tree"
  , "insert x t = makeBlack (ins t)"
  , "  where"
  , "    ins :: Tree -> Tree"
  , "    ins E = T R E x E"
  , "    ins (T col a y b)"
  , "      | x < y     = balance col (ins a) y b"
  , "      | x > y     = balance col a y (ins b)"
  , "      | otherwise = T col a y b"
  , "    makeBlack :: Tree -> Tree"
  , "    makeBlack E = E"
  , "    makeBlack (T _ a y b) = T B a y b"
  , ""
  , "sumTree :: Tree -> Int64"
  , "sumTree E = 0"
  , "sumTree (T _ a x b) = sumTree a + x + sumTree b"
  , ""
  , "countTree :: Tree -> Int64"
  , "countTree E = 0"
  , "countTree (T _ a _ b) = countTree a + 1 + countTree b"
  ])
  "(Int64, Int64)"
  "(let t = foldl (\\acc x -> insert x acc) E [1 + salt .. 2000 + salt] in let s = sumTree t in let c = countTree t in s `seq` c `seq` (s, c))"
  "putStrLn (show (fst r5) ++ \" \" ++ show (snd r5))"

-- | Strict tail-loop sum of [1..1000000] as Int64.
srcTailSumInt64 :: String
srcTailSumInt64 = mkTimedOracle []
  (unlines
  [ "loop :: Int64 -> Int64 -> Int64"
  , "loop i acc"
  , "  | i > 1000000 = acc"
  , "  | otherwise   = loop (i + 1) (acc + i)"
  ])
  "Int64"
  "loop (1 + salt) salt"
  "print (r5 :: Int64)"

-- | Countdown sum 1000000..1 as Int64.
srcTailSumCountdown :: String
srcTailSumCountdown = mkTimedOracle []
  (unlines
  [ "down :: Int64 -> Int64 -> Int64"
  , "down 0 acc = acc"
  , "down i acc = down (i - 1) (acc + i)"
  ])
  "Int64"
  "down (1000000 + salt) salt"
  "print (r5 :: Int64)"

-- | List-fusion sum of [x+1 | x <- [1..50000], even x].
srcFusion :: String
srcFusion = mkTimedOracle []
  ""
  "Int64"
  "sum [x + 1 | x <- [1 + salt .. 50000 + salt], even x]"
  "print (r5 :: Int64)"

-- | Same sum as fusion, but the (+1) step goes through a higher-order
-- apply function per element: a PAP stand-in.
srcOpaquePap :: String
srcOpaquePap = mkTimedOracle []
  (unlines
  [ "applyF :: (Int64 -> Int64) -> Int64 -> Int64"
  , "applyF f x = f x"
  ])
  "Int64"
  "sum [applyF (+ 1) x | x <- [1 + salt .. 50000 + salt], even x]"
  "print (r5 :: Int64)"

-- | Lazy sieve counting primes <= 20000 (expected 2262).
srcSieve :: String
srcSieve = mkTimedOracle []
  (unlines
  [ "sieve :: [Int64] -> [Int64]"
  , "sieve [] = []"
  , "sieve (p : xs) = p : sieve [x | x <- xs, x `rem` p /= 0]"
  , ""
  , "count :: [Int64] -> Int64"
  , "count [] = 0"
  , "count (_ : xs) = 1 + count xs"
  ])
  "Int64"
  "count (takeWhile (<= (20000 + salt)) (sieve [2 + salt ..]))"
  "print (r5 :: Int64)"

-- | Int64 xor/rotate loop, 1e6 iterations, direct expression per step.
srcWordDirect :: String
srcWordDirect = mkTimedOracle
  ["import Data.Bits (rotateL, xor)"]
  (unlines
  [ "x0 :: Int64"
  , "x0 = fromIntegral (0x123456789ABCDEF :: Word64)"
  , ""
  , "c :: Int64"
  , "c = fromIntegral (0x9E3779B97F4A7C15 :: Word64)"
  , ""
  , "go :: Int64 -> Int64 -> Int64"
  , "go 0 x = x"
  , "go n x = go (n - 1) (rotateL (x `xor` c) 13)"
  ])
  "Int64"
  "go (1000000 + salt) (x0 + salt)"
  "print (r5 :: Int64)"

-- | Same xor/rotate loop via a named helper call per iteration.
srcWordWrapper :: String
srcWordWrapper = mkTimedOracle
  ["import Data.Bits (rotateL, xor)"]
  (unlines
  [ "x0 :: Int64"
  , "x0 = fromIntegral (0x123456789ABCDEF :: Word64)"
  , ""
  , "c :: Int64"
  , "c = fromIntegral (0x9E3779B97F4A7C15 :: Word64)"
  , ""
  , "step :: Int64 -> Int64"
  , "step x = rotateL (x `xor` c) 13"
  , ""
  , "go :: Int64 -> Int64 -> Int64"
  , "go 0 x = x"
  , "go n x = go (n - 1) (step x)"
  ])
  "Int64"
  "go (1000000 + salt) (x0 + salt)"
  "print (r5 :: Int64)"

-- | Word64 add-with-carry chain, 1e6 iterations; prints s and c signed.
srcCarry :: String
srcCarry = mkTimedOracle
  ["import Data.Word (Word64)"]
  (unlines
  [ "big :: Word64"
  , "big = 0x9E3779B97F4A7C15"
  , ""
  , "go :: Int64 -> Word64 -> Word64 -> (Word64, Word64)"
  , "go 0 s c = (s, c)"
  , "go n s c ="
  , "  let t = s + big"
  , "      s' = t + c"
  , "      c' = if t < s || s' < t then 1 else 0"
  , "  in go (n - 1) s' c'"
  ])
  "(Int64, Int64)"
  "(case go (1000000 + salt) (fromIntegral salt) (fromIntegral salt) of (s, c) -> let si = fromIntegral s :: Int64 in let ci = fromIntegral c :: Int64 in si `seq` ci `seq` (si, ci))"
  "putStrLn (show (fst r5) ++ \" \" ++ show (snd r5))"

-- | quotRem fold over i in [0..199999] with hashed operands.
srcDivMod :: String
srcDivMod = mkTimedOracle
  ["import Data.Word (Word64)"]
  (unlines
  [ "aOf :: Int64 -> Int64"
  , "aOf i = fromIntegral ((fromIntegral i :: Word64) * 2654435761 `mod` 0x8000000000000000 :: Word64)"
  , ""
  , "bOf :: Int64 -> Int64"
  , "bOf i ="
  , "  let b = (i * 40503) `rem` 2000000 - 1000000"
  , "  in if b == 0 then 1 else b"
  , ""
  , "go :: Int64 -> Int64 -> Int64"
  , "go i acc"
  , "  | i > 199999  = acc"
  , "  | otherwise   ="
  , "      let a = aOf i"
  , "          b = bOf i"
  , "          (q, r) = a `quotRem` b"
  , "      in go (i + 1) (acc + q + r)"
  ])
  "Int64"
  "go salt salt"
  "print (r5 :: Int64)"

-- | Equal 4096-byte buffers compared; prints 1.
srcByteEq :: String
srcByteEq = mkTimedOracle
  ["import Data.Word (Word8)"]
  (unlines
  [ "bufS :: Int64 -> Int64 -> Word8"
  , "bufS s i = fromIntegral ((i * 37 + 11 + s) `mod` 256)"
  , ""
  , "xs :: Int64 -> [Word8]"
  , "xs s = [bufS s i | i <- [0 .. 4095]]"
  , ""
  , "ys :: Int64 -> [Word8]"
  , "ys s = [bufS s i | i <- [0 .. 4095]]"
  ])
  "Int64"
  "((if xs salt == ys salt then 1 else 0) :: Int64)"
  "print (r5 :: Int64)"

-- | Buffers differing at index 0; prints first differing index (0).
-- The scan walks all 4096 pairs (recording only the first diff), matching
-- the sibling kernel's non-breaking scan loop per timed block.
srcByteFirstDiff :: String
srcByteFirstDiff = mkTimedOracle
  ["import Data.Word (Word8)"]
  (unlines
  [ "bufS :: Int64 -> Int64 -> Word8"
  , "bufS s i = fromIntegral ((i * 37 + 11 + s) `mod` 256)"
  , ""
  , "xs :: Int64 -> [Word8]"
  , "xs s = [bufS s i | i <- [0 .. 4095]]"
  , ""
  , "ys :: Int64 -> [Word8]"
  , "ys s = [if i == 0 + s then bufS s i + 1 else bufS s i | i <- [0 .. 4095]]"
  , ""
  , "findDiffFull :: [Word8] -> [Word8] -> Int64 -> Int64 -> Int64"
  , "findDiffFull [] [] _ best = best"
  , "findDiffFull (a : as) (b : bs) i best"
  , "  | a /= b && best == -1 = findDiffFull as bs (i + 1) i"
  , "  | otherwise            = findDiffFull as bs (i + 1) best"
  , "findDiffFull _ _ _ best = best"
  ])
  "Int64"
  "findDiffFull (xs salt) (ys salt) 0 (-1)"
  "print (r5 :: Int64)"

-- | Buffers differing at index 4095; prints first differing index.
srcByteLastDiff :: String
srcByteLastDiff = mkTimedOracle
  ["import Data.Word (Word8)"]
  (unlines
  [ "bufS :: Int64 -> Int64 -> Word8"
  , "bufS s i = fromIntegral ((i * 37 + 11 + s) `mod` 256)"
  , ""
  , "xs :: Int64 -> [Word8]"
  , "xs s = [bufS s i | i <- [0 .. 4095]]"
  , ""
  , "ys :: Int64 -> [Word8]"
  , "ys s = [if i == 4095 + s then bufS s i + 1 else bufS s i | i <- [0 .. 4095]]"
  , ""
  , "findDiff :: [Word8] -> [Word8] -> Int64 -> Int64"
  , "findDiff [] [] _ = -1"
  , "findDiff (a : as) (b : bs) i"
  , "  | a /= b    = i"
  , "  | otherwise = findDiff as bs (i + 1)"
  , "findDiff _ _ _ = -1"
  ])
  "Int64"
  "findDiff (xs salt) (ys salt) 0"
  "print (r5 :: Int64)"

-- | Explicit-loop copy of the 4096-byte buffer; prints byte checksum.
srcByteCopy :: String
srcByteCopy = mkTimedOracle
  ["import Data.Word (Word8)"]
  (unlines
  [ "bufS :: Int64 -> Int64 -> Word8"
  , "bufS s i = fromIntegral ((i * 37 + 11 + s) `mod` 256)"
  , ""
  , "xs :: Int64 -> [Word8]"
  , "xs s = [bufS s i | i <- [0 .. 4095]]"
  , ""
  , "copy :: [Word8] -> [Word8]"
  , "copy [] = []"
  , "copy (a : as) = a : copy as"
  , ""
  , "checksum :: [Word8] -> Int64"
  , "checksum [] = 0"
  , "checksum (a : as) = fromIntegral a + checksum as"
  ])
  "Int64"
  "checksum (copy (xs salt))"
  "print (r5 :: Int64)"

-- | Count of value 42 plus copy checksum over the 4096-byte pattern.
srcAddrScan :: String
srcAddrScan = mkTimedOracle
  ["import Data.Word (Word8)"]
  (unlines
  [ "bufS :: Int64 -> Int64 -> Word8"
  , "bufS s i = fromIntegral ((i * 37 + 11 + s) `mod` 256)"
  , ""
  , "xs :: Int64 -> [Word8]"
  , "xs s = [bufS s i | i <- [0 .. 4095]]"
  , ""
  , "copy :: [Word8] -> [Word8]"
  , "copy [] = []"
  , "copy (a : as) = a : copy as"
  , ""
  , "scan :: [Word8] -> Int64 -> Int64 -> (Int64, Int64)"
  , "scan [] n s = (n, s)"
  , "scan (a : as) n s"
  , "  | a == 42   = scan as (n + 1) (s + fromIntegral a)"
  , "  | otherwise = scan as n (s + fromIntegral a)"
  ])
  "(Int64, Int64)"
  "(case scan (copy (xs salt)) 0 0 of (n, s) -> n `seq` s `seq` (n, s))"
  "putStrLn (show (fst r5) ++ \" \" ++ show (snd r5))"

-- | The full 19-cell corpus in canonical order; every cell uses 5 blocks.
liveBenchCells :: [LiveBenchCell]
liveBenchCells =
  [ LiveBenchCell "collatz" "default" "collatz:default" srcCollatz 5 10000
      "Collatz step-sum over [1..10000]; pairs with `collatz:default`."
  , LiveBenchCell "fib" "default" "fib:default" srcFib 5 1
      "Naive fib(26); pairs with `fib:default`."
  , LiveBenchCell "tak" "default" "tak:default" srcTak 5 1
      "Classic tak(18,12,6); pairs with `tak:default`."
  , LiveBenchCell "nqueens" "default" "nqueens:default" srcNQueens 5 1
      "Full N-queens count N=10 (=724); pairs with `nqueens:default`."
  , LiveBenchCell "rb-tree-map" "default" "rb-tree-map:default" srcRbTreeMap 5 2000
      "Okasaki RB insert of [1..2000] ascending, sum+count; pairs with `rb-tree-map:default`."
  , LiveBenchCell "tail-sum" "int64" "tail-sum:int64" srcTailSumInt64 5 1000000
      "Strict Int64 tail-loop sum [1..1000000]; pairs with `tail-sum:int64`."
  , LiveBenchCell "tail-sum" "integer-tail" "tail-sum:integer-tail" srcTailSumCountdown 5 1000000
      "Int64 countdown sum 1000000..1; pairs with `tail-sum:integer-tail`."
  , LiveBenchCell "higher-order-pap" "fusion" "higher-order-pap:fusion" srcFusion 5 50000
      "Fused sum [x+1 | x<-[1..50000], even x]; pairs with `higher-order-pap:fusion`."
  , LiveBenchCell "higher-order-pap" "opaque-pap" "higher-order-pap:opaque-pap" srcOpaquePap 5 50000
      "Same sum via per-element higher-order apply (PAP stand-in); pairs with `higher-order-pap:opaque-pap`."
  , LiveBenchCell "thunk-sieve" "default" "thunk-sieve:default" srcSieve 5 20000
      "Lazy sieve prime count <=20000 (=2262); pairs with `thunk-sieve:default`."
  , LiveBenchCell "word-bitops" "direct" "word-bitops:direct" srcWordDirect 5 1000000
      "Int64 xor/rotl-13 loop 1e6 iters, direct; pairs with `word-bitops:direct`."
  , LiveBenchCell "word-bitops" "wrapper" "word-bitops:wrapper" srcWordWrapper 5 1000000
      "Int64 xor/rotl-13 loop 1e6 iters via named helper; pairs with `word-bitops:wrapper`."
  , LiveBenchCell "carry-overflow" "default" "carry-overflow:default" srcCarry 5 1000000
      "Word64 adc chain 1e6 iters, signed s c output; pairs with `carry-overflow:default`."
  , LiveBenchCell "integer-divmod" "default" "integer-divmod:default" srcDivMod 5 200000
      "quotRem fold over [0..199999] with hashed operands; pairs with `integer-divmod:default`."
  , LiveBenchCell "bytearray-compare-copy" "eq" "bytearray-compare-copy:eq" srcByteEq 5 4096
      "Equal 4096B buffers compare, prints 1; pairs with `bytearray-compare-copy:eq`."
  , LiveBenchCell "bytearray-compare-copy" "first-diff" "bytearray-compare-copy:first-diff" srcByteFirstDiff 5 4096
      "4096B buffers differ at index 0, prints 0; pairs with `bytearray-compare-copy:first-diff`."
  , LiveBenchCell "bytearray-compare-copy" "last-diff" "bytearray-compare-copy:last-diff" srcByteLastDiff 5 4096
      "4096B buffers differ at index 4095, prints 4095; pairs with `bytearray-compare-copy:last-diff`."
  , LiveBenchCell "bytearray-compare-copy" "copy" "bytearray-compare-copy:copy" srcByteCopy 5 4096
      "Explicit-loop 4096B copy, prints checksum; pairs with `bytearray-compare-copy:copy`."
  , LiveBenchCell "addr-scan-copy" "default" "addr-scan-copy:default" srcAddrScan 5 4096
      "Count of 42 plus copy checksum over 4096B pattern; pairs with `addr-scan-copy:default`."
  ]
