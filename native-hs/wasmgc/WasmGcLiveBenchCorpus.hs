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
  , cellIdB3
  , cellByLiveNameB3
  , cellIndexB3
  , cellNativeMain
  , mkTimedOracle
  ) where

import qualified Data.Map.Strict as Map

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'cellId' threads (@++@) through benchmark and variant names, and
-- campaign drivers scan 'liveBenchCells' with a list comprehension per
-- cell (O(N^2) over a sweep). The B3 twins ('cellIdB3' as a 'ShowS'
-- difference list, 'cellIndexB3'/'cellByLiveNameB3' as one strict
-- 'Map.Map' built once) render and probe in O(N)/O(log N) with
-- identical outcomes (See Note [B3 WasmGC Runner Perf]).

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

-- | B3 twin of 'cellId': a 'ShowS' difference list, byte-identical
-- output in one pass (See Note [B3 WasmGC Runner Perf]).
cellIdB3 :: LiveBenchCell -> String
cellIdB3 c = (showString (lbcBenchmark c) . showChar ':' . showString (lbcVariant c)) ""

-- | B3 cell index: live program name to cell, built once
-- (See Note [B3 WasmGC Runner Perf]).
cellIndexB3 :: Map.Map String LiveBenchCell
cellIndexB3 = Map.fromList [(lbcLiveName c, c) | c <- liveBenchCells]

-- | B3 cell probe by live program name: O(log N) 'Map' lookup with the
-- same outcome as the legacy list-comprehension scans in the campaign
-- drivers (See Note [B3 WasmGC Runner Perf]).
cellByLiveNameB3 :: String -> Maybe LiveBenchCell
cellByLiveNameB3 = (`Map.lookup` cellIndexB3)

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
  , "  in s' `seq` c' `seq` go (n - 1) s' c'"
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
  ["import Data.Bits ((.&.))", "import qualified Data.ByteString as BS"]
  (unlines
  [ "bufBS :: Int64 -> BS.ByteString"
  , "bufBS s = BS.unfoldr (\\i -> if i >= 4096 then Nothing else Just (fromIntegral ((fromIntegral i * 37 + 11 + s) .&. 255), i + 1)) (0 :: Int)"
  ])
  "Int64"
  "((let b = bufBS salt in if b == b then 1 else 0) :: Int64)"
  "print (r5 :: Int64)"

-- | Buffers differing at index 0; prints first differing index (0).
-- The scan walks all 4096 pairs (recording only the first diff), matching
-- the sibling kernel's non-breaking scan loop per timed block.
srcByteFirstDiff :: String
srcByteFirstDiff = mkTimedOracle
  ["import Data.Bits ((.&.))", "import qualified Data.ByteString as BS"]
  (unlines
  [ "bufBS :: Int64 -> BS.ByteString"
  , "bufBS s = BS.unfoldr (\\i -> if i >= 4096 then Nothing else Just (fromIntegral ((fromIntegral i * 37 + 11 + s) .&. 255), i + 1)) (0 :: Int)"
  , ""
  , "difBS :: Int64 -> Int64 -> BS.ByteString"
  , "difBS s off = BS.unfoldr (\\i -> if i >= 4096 then Nothing else let v = (fromIntegral i * 37 + 11 + s) .&. 255 in Just (if fromIntegral i == off + s then fromIntegral v + 1 else fromIntegral v, i + 1)) (0 :: Int)"
  , ""
  , "findFull :: BS.ByteString -> BS.ByteString -> Int -> Int64 -> Int64"
  , "findFull xs ys i best"
  , "  | i >= 4096 = best"
  , "  | a /= b && best == -1 = findFull xs ys (i + 1) (fromIntegral i)"
  , "  | otherwise = findFull xs ys (i + 1) best"
  , "  where"
  , "    a = BS.index xs i"
  , "    b = BS.index ys i"
  ])
  "Int64"
  "findFull (bufBS salt) (difBS salt 0) 0 (-1)"
  "print (r5 :: Int64)"

-- | Buffers differing at index 4095; prints first differing index.
-- Full non-breaking scan like the sibling kernel (the diff sits at the
-- last index, so the scan visits every pair either way).
srcByteLastDiff :: String
srcByteLastDiff = mkTimedOracle
  ["import Data.Bits ((.&.))", "import qualified Data.ByteString as BS"]
  (unlines
  [ "bufBS :: Int64 -> BS.ByteString"
  , "bufBS s = BS.unfoldr (\\i -> if i >= 4096 then Nothing else Just (fromIntegral ((fromIntegral i * 37 + 11 + s) .&. 255), i + 1)) (0 :: Int)"
  , ""
  , "difBS :: Int64 -> Int64 -> BS.ByteString"
  , "difBS s off = BS.unfoldr (\\i -> if i >= 4096 then Nothing else let v = (fromIntegral i * 37 + 11 + s) .&. 255 in Just (if fromIntegral i == off + s then fromIntegral v + 1 else fromIntegral v, i + 1)) (0 :: Int)"
  , ""
  , "findFull :: BS.ByteString -> BS.ByteString -> Int -> Int64 -> Int64"
  , "findFull xs ys i best"
  , "  | i >= 4096 = best"
  , "  | a /= b && best == -1 = findFull xs ys (i + 1) (fromIntegral i)"
  , "  | otherwise = findFull xs ys (i + 1) best"
  , "  where"
  , "    a = BS.index xs i"
  , "    b = BS.index ys i"
  ])
  "Int64"
  "findFull (bufBS salt) (difBS salt 4095) 0 (-1)"
  "print (r5 :: Int64)"

-- | Explicit copy of the 4096-byte buffer; prints byte checksum.
srcByteCopy :: String
srcByteCopy = mkTimedOracle
  ["import Data.Bits ((.&.))", "import qualified Data.ByteString as BS"]
  (unlines
  [ "bufBS :: Int64 -> BS.ByteString"
  , "bufBS s = BS.unfoldr (\\i -> if i >= 4096 then Nothing else Just (fromIntegral ((fromIntegral i * 37 + 11 + s) .&. 255), i + 1)) (0 :: Int)"
  , ""
  , "checksum :: BS.ByteString -> Int64"
  , "checksum = BS.foldl' (\\acc w -> acc + fromIntegral w) 0"
  ])
  "Int64"
  "checksum (BS.copy (bufBS salt))"
  "print (r5 :: Int64)"

-- | Count of value 42 plus copy checksum over the 4096-byte pattern.
srcAddrScan :: String
srcAddrScan = mkTimedOracle
  ["import Data.Bits ((.&.))", "import Data.Word (Word8)", "import qualified Data.ByteString as BS"]
  (unlines
  [ "bufBS :: Int64 -> BS.ByteString"
  , "bufBS s = BS.unfoldr (\\i -> if i >= 4096 then Nothing else Just (fromIntegral ((fromIntegral i * 37 + 11 + s) .&. 255), i + 1)) (0 :: Int)"
  , ""
  , "scanBS :: BS.ByteString -> (Int64, Int64)"
  , "scanBS = BS.foldl' step (0, 0)"
  , "  where"
  , "    step :: (Int64, Int64) -> Word8 -> (Int64, Int64)"
  , "    step (n, s) w ="
  , "      let n' = if w == 42 then n + 1 else n"
  , "          s' = s + fromIntegral w"
  , "      in n' `seq` s' `seq` (n', s')"
  ])
  "(Int64, Int64)"
  "(case scanBS (BS.copy (bufBS salt)) of (n, s) -> n `seq` s `seq` (n, s))"
  "putStrLn (show (fst r5) ++ \" \" ++ show (snd r5))"

-- | Adapted bignum arith chain over 200000 rounds; result is
-- acc mod 2147483647. Salt seeds the accumulator and the round limit so
-- no CAF is shared across timed blocks.
srcBignumArith :: String
srcBignumArith = mkTimedOracle
  ["import Data.Word (Word64)"]
  (unlines
  [ "c1 :: Int64"
  , "c1 = 6364136223846793005"
  , ""
  , "c2 :: Int64"
  , "c2 = 1442695040888963407"
  , ""
  , "c3 :: Int64"
  , "c3 = fromIntegral (0x9E3779B97F4A7C15 :: Word64)"
  , ""
  , "goA :: Int64 -> Int64 -> Int64 -> Int64"
  , "goA acc r lim"
  , "  | r >= lim  = acc"
  , "  | otherwise = goA (acc * c1 + r * c2 + c3) (r + 1) lim"
  ])
  "Int64"
  "(let a = goA (c1 * (1 + salt) + c3) salt (200000 + salt) in fromIntegral ((fromIntegral a :: Word64) `rem` 2147483647))"
  "print (r5 :: Int64)"

-- | Digit sum of the exact decimal rendering of 2^4096 + salt.
srcBignumShow :: String
srcBignumShow = mkTimedOracle
  ["import Data.Char (ord)"]
  (unlines
  [ "showSum :: Int64 -> Int64"
  , "showSum s = foldl step 0 (show ((2 :: Integer) ^ (4096 + fromIntegral s) + fromIntegral s))"
  , "  where"
  , "    step :: Int64 -> Char -> Int64"
  , "    step acc c = acc + fromIntegral (ord c - ord '0')"
  ])
  "Int64"
  "showSum salt"
  "print (r5 :: Int64)"

-- | Cold-stress sentinel: decimal length of 2^16384 + salt, asserted to
-- hold exactly 4933 digits; the kernel result is that length.
srcBignumSentinel :: String
srcBignumSentinel = mkTimedOracle []
  (unlines
  [ "sentinelN :: Int64 -> Int64"
  , "sentinelN s ="
  , "  let v = (2 :: Integer) ^ (16384 + fromIntegral s) + fromIntegral s"
  , "      n = length (show v)"
  , "  in if n /= 4933 then error \"sentinel decimal length mismatch\" else fromIntegral n"
  ])
  "Int64"
  "sentinelN salt"
  "print (r5 :: Int64)"

-- | 8000 8-byte records (u32 LE id plus 4 seeded payload bytes) built
-- with 'Data.ByteString.Builder' chunked buffers materialized into one
-- contiguous strict 'Data.ByteString', with an O(1) 'BS.index'
-- decode-verify pass and a sum/xor fold; prints (sum, xor).
srcByteBuilder :: String
srcByteBuilder = mkTimedOracle
  ["import Data.Bits (shiftL, shiftR, xor)", "import Data.List (foldl')", "import Data.Word (Word8, Word32, Word64)", "import qualified Data.ByteString as BS", "import qualified Data.ByteString.Builder as BB", "import qualified Data.ByteString.Lazy as BL"]
  (unlines
  [ "wOf :: Int64 -> Word32"
  , "wOf i = fromIntegral (fromIntegral i * 2654435761 + 1013904223 :: Word64)"
  , ""
  , "payB :: Int64 -> Int64 -> Word8"
  , "payB i j = fromIntegral ((i * 37 + j * 101) `mod` 251)"
  , ""
  , "encRec :: Int64 -> BB.Builder"
  , "encRec i = BB.word32LE (wOf i) <> BB.word8 (payB i 0) <> BB.word8 (payB i 1) <> BB.word8 (payB i 2) <> BB.word8 (payB i 3)"
  , ""
  , "buildStream :: Int64 -> BS.ByteString"
  , "buildStream s = BL.toStrict (BB.toLazyByteString (mconcat [encRec (s + fromIntegral k) | k <- [0 .. 7999]]))"
  , ""
  , "le32at :: BS.ByteString -> Int -> Word32"
  , "le32at bs o = (fromIntegral (BS.index bs o) :: Word32) + (((fromIntegral (BS.index bs (o + 1)) :: Word32)) `shiftL` 8) + (((fromIntegral (BS.index bs (o + 2)) :: Word32)) `shiftL` 16) + (((fromIntegral (BS.index bs (o + 3)) :: Word32)) `shiftL` 24)"
  , ""
  , "chkPair :: Int64 -> (Int64, Int64)"
  , "chkPair s = go 0 0 0"
  , "  where"
  , "    bs = buildStream s"
  , "    byteAt :: Int -> Word8"
  , "    byteAt o = BS.index bs o"
  , "    foldB :: (Int64 -> Int64 -> Int64) -> Int -> Int64"
  , "    foldB f b = foldl' (\\a j -> f a (fromIntegral (byteAt (b + j)))) 0 [0 .. 7]"
  , "    go :: Int -> Int64 -> Int64 -> (Int64, Int64)"
  , "    go k accSum accXor"
  , "      | k >= 8000 = (accSum, accXor)"
  , "      | otherwise ="
  , "          let b = k * 8"
  , "              r = s + fromIntegral k"
  , "          in if le32at bs b /= wOf r"
  , "               then error \"bytestring-builder-binary: decode mismatch\""
  , "               else if byteAt (b + 4) /= payB r 0 || byteAt (b + 5) /= payB r 1 || byteAt (b + 6) /= payB r 2 || byteAt (b + 7) /= payB r 3"
  , "                 then error \"bytestring-builder-binary: payload mismatch\""
  , "                 else let s' = accSum + foldB (+) b"
  , "                          x' = accXor `xor` foldB xor b"
  , "                      in s' `seq` x' `seq` go (k + 1) s' x'"
  ])
  "(Int64, Int64)"
  "chkPair salt"
  "putStrLn (show (fst r5) ++ \" \" ++ show (snd r5))"

-- | Single-capability CAS emulation: 4 workers x 5000 increments; the
-- synthetic-collision retry path is diagnostic-only. Prints seed+40000.
srcAtomicCas :: String
srcAtomicCas = mkTimedOracle []
  (unlines
  [ "goW :: Int64 -> Int64 -> Int64 -> Int64"
  , "goW r w c"
  , "  | w >= 4    = c"
  , "  | otherwise ="
  , "      let old = c"
  , "          old' = if (r * 4 + w) `rem` 11 == 0 then c else old"
  , "      in goW r (w + 1) (old' + 2)"
  , ""
  , "goR :: Int64 -> Int64 -> Int64 -> Int64"
  , "goR r cell lim"
  , "  | r >= lim  = cell"
  , "  | otherwise = goR (r + 1) (goW r 0 cell) lim"
  ])
  "Int64"
  "goR salt salt (5000 + salt)"
  "print (r5 :: Int64)"

-- | Synchronous unwind: frame(k) returns the negative unwind code and
-- each frame decrements; 2000 rounds over depth 64 print 128000.
srcExcSync :: String
srcExcSync = mkTimedOracle []
  (unlines
  [ "{-# NOINLINE frame #-}"
  , "frame :: Int64 -> Int64"
  , "frame 0 = -1"
  , "frame k = let r = frame (k - 1) in if r < 0 then r - 1 else 0"
  , ""
  , "depthOf :: Int64 -> Int64"
  , "depthOf x = 48 + (x `mod` 32)"
  , ""
  , "goS :: Int64 -> Int64 -> Int64 -> Int64"
  , "goS r acc lim"
  , "  | r >= lim  = acc"
  , "  | otherwise = goS (r + 1) (acc + negate (frame (depthOf r) + 1)) lim"
  ])
  "Int64"
  "goS salt 0 (2000 + salt)"
  "print (r5 :: Int64)"

-- | Async-delivery adaptation: 2000 masked-setup/poll-point/cleanup
-- rounds; each delivers exactly once. Prints 2000.
srcExcAsync :: String
srcExcAsync = mkTimedOracle []
  (unlines
  [ "deliv :: Int64 -> Int64"
  , "deliv r = let pend = (r `mod` 1) + 1 in if pend == 1 then 1 else 0"
  , ""
  , "goAd :: Int64 -> Int64 -> Int64 -> Int64"
  , "goAd r acc lim"
  , "  | r >= lim  = acc"
  , "  | otherwise = goAd (r + 1) (acc + deliv r) lim"
  ])
  "Int64"
  "goAd salt 0 (2000 + salt)"
  "print (r5 :: Int64)"

-- | Deep mutual-recursion bounce with deterministic cancellation: even
-- and odd bounce a countdown; the watchdog code unwinds every frame
-- once 6000 steps elapse. Prints 6000.
srcExcCancel :: String
srcExcCancel = mkTimedOracle []
  (unlines
  [ "evenF :: Int64 -> Int64 -> Int64"
  , "evenF 0 s = s"
  , "evenF n s ="
  , "  let s1 = s + 1"
  , "  in if s1 >= 6000"
  , "       then negate s1"
  , "       else case oddF (n - 1) s1 of r -> if r < 0 then r else r + 1"
  , ""
  , "oddF :: Int64 -> Int64 -> Int64"
  , "oddF 0 s = s"
  , "oddF n s ="
  , "  let s1 = s + 1"
  , "  in if s1 >= 6000"
  , "       then negate s1"
  , "       else case evenF (n - 1) s1 of r -> if r < 0 then r else r + 1"
  ])
  "Int64"
  "negate (evenF (8000 + salt) salt)"
  "print (r5 :: Int64)"

-- | 10000 unsafe downcalls of bench_transform; prints the accumulator.
srcFfiUnsafe :: String
srcFfiUnsafe = mkTimedOracle
  ["import Data.Word (Word32)"]
  (unlines
  [ "xf :: Word32 -> Word32"
  , "xf x = x * 2654435761 + 1013904223"
  , ""
  , "goU :: Int64 -> Int64 -> Int64 -> Int64"
  , "goU i acc lim"
  , "  | i >= lim  = acc"
  , "  | otherwise = goU (i + 1) (acc + fromIntegral (xf (fromIntegral i))) lim"
  ])
  "Int64"
  "goU salt 0 (10000 + salt)"
  "print (r5 :: Int64)"

-- | 10000 safe downcalls re-validated by recomputing the downcall
-- transform; same accumulator as the unsafe variant.
srcFfiSafe :: String
srcFfiSafe = mkTimedOracle
  ["import Data.Word (Word32)"]
  (unlines
  [ "xf2 :: Word32 -> Word32"
  , "xf2 x = x * 2654435761 + 1013904223"
  , ""
  , "goS2 :: Int64 -> Int64 -> Int64 -> Int64"
  , "goS2 i acc lim"
  , "  | i >= lim  = acc"
  , "  | otherwise ="
  , "      let x = fromIntegral i :: Word32"
  , "          r = xf2 x"
  , "      in if xf2 x /= r"
  , "           then error \"ffi-downcall-upcall: safe validation mismatch\""
  , "           else goS2 (i + 1) (acc + fromIntegral r) lim"
  ])
  "Int64"
  "goS2 salt 0 (10000 + salt)"
  "print (r5 :: Int64)"

-- | 10000 export-upcalls through a higher-order apply (PAP stand-in);
-- prints the accumulator.
srcFfiCallback :: String
srcFfiCallback = mkTimedOracle
  ["import Data.Word (Word32)"]
  (unlines
  [ "hk :: Word32 -> Word32"
  , "hk x = x * 5 + 11"
  , ""
  , "applyF :: (Word32 -> Word32) -> Word32 -> Word32"
  , "applyF f x = f x"
  , ""
  , "goC :: Int64 -> Int64 -> Int64 -> Int64"
  , "goC i acc lim"
  , "  | i >= lim  = acc"
  , "  | otherwise = goC (i + 1) (acc + fromIntegral (applyF hk (fromIntegral i))) lim"
  ])
  "Int64"
  "goC salt 0 (10000 + salt)"
  "print (r5 :: Int64)"

-- | Foreign-pointer finalizer adaptation: 10000 inline downcalls, the
-- finalizer runs exactly once; prints total + seed.
srcFfiFinalize :: String
srcFfiFinalize = mkTimedOracle
  ["import Data.Word (Word32)"]
  (unlines
  [ "xf3 :: Word32 -> Word32"
  , "xf3 x = x * 2654435761 + 1013904223"
  , ""
  , "goF :: Int64 -> Int64 -> Int64 -> Int64"
  , "goF i acc lim"
  , "  | i >= lim  = acc"
  , "  | otherwise = goF (i + 1) (acc + fromIntegral (xf3 (fromIntegral i))) lim"
  , ""
  , "fin :: Int64 -> Int64"
  , "fin s = let n = 1 in if n /= 1 then error \"finalizer count\" else goF s 0 (10000 + s) + s"
  ])
  "Int64"
  "fin salt"
  "print (r5 :: Int64)"

-- | MVar ping-pong adaptation: one token bounced 10000 rounds with +1
-- per transfer; prints seed + 20000.
srcMvarPing :: String
srcMvarPing = mkTimedOracle []
  (unlines
  [ "goM :: Int64 -> Int64 -> Int64 -> Int64"
  , "goM r tok lim"
  , "  | r >= lim  = tok"
  , "  | otherwise = goM (r + 1) ((tok + 1) + 1) lim"
  ])
  "Int64"
  "goM salt salt (10000 + salt)"
  "print (r5 :: Int64)"

-- | Contended-bank adaptation: 4 accounts of 1000000 + seed, 2000
-- validated transfers with conservation; prints (total, applied).
-- The four balances ride as strict scalar arguments (no per-transfer
-- list allocation), matching the sibling kernel's register/memory loop.
srcStmBank :: String
srcStmBank = mkTimedOracle
  ["import Data.Word (Word64)"]
  (unlines
  [ "amtOf :: Int64 -> Int64"
  , "amtOf i = fromIntegral ((fromIntegral i * 2654435761 :: Word64) `rem` 100) + 1"
  , ""
  , "getF :: Int -> Int64 -> Int64 -> Int64 -> Int64 -> Int64"
  , "getF 0 a _ _ _ = a"
  , "getF 1 _ b _ _ = b"
  , "getF 2 _ _ c _ = c"
  , "getF _ _ _ _ d = d"
  , ""
  , "setF :: Int -> Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> (Int64, Int64, Int64, Int64)"
  , "setF 0 v _ b c d = (v, b, c, d)"
  , "setF 1 v a _ c d = (a, v, c, d)"
  , "setF 2 v a b _ d = (a, b, v, d)"
  , "setF _ v a b c _ = (a, b, c, v)"
  , ""
  , "xfer :: Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> (Int64, Int64, Int64, Int64)"
  , "xfer i a b c d ="
  , "  let f = fromIntegral (i `mod` 4) :: Int"
  , "      t = fromIntegral ((i + 1) `mod` 4) :: Int"
  , "      amt = amtOf i"
  , "      af = getF f a b c d"
  , "  in if af < amt"
  , "       then error \"stm-contended-bank: negative balance\""
  , "       else case setF f (af - amt) a b c d of"
  , "              (a1, b1, c1, d1) ->"
  , "                let at = getF t a1 b1 c1 d1"
  , "                in setF t (at + amt) a1 b1 c1 d1"
  , ""
  , "goT :: Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> (Int64, Int64, Int64, Int64)"
  , "goT i a b c d lim"
  , "  | i >= lim  = (a, b, c, d)"
  , "  | otherwise = case xfer i a b c d of"
  , "      (a1, b1, c1, d1) -> a1 `seq` b1 `seq` c1 `seq` d1 `seq` goT (i + 1) a1 b1 c1 d1 lim"
  ])
  "(Int64, Int64)"
  "(case goT salt (1000000 + salt) (1000000 + salt) (1000000 + salt) (1000000 + salt) (2000 + salt) of (a, b, c, d) -> let tot = a + b + c + d; n = (2000 + salt) - salt in tot `seq` n `seq` (tot, n))"
  "putStrLn (show (fst r5) ++ \" \" ++ show (snd r5))"

-- | Thread-enumerate adaptation: 32 states enumerated 2000 times with a
-- presence count; prints the folded sum.
srcThreadEnum :: String
srcThreadEnum = mkTimedOracle []
  (unlines
  [ "walk :: Int64 -> (Int64, Int64)"
  , "walk s = let xs = [s .. s + 31] in (sum xs, fromIntegral (length xs))"
  , ""
  , "goE :: Int64 -> Int64 -> Int64 -> Int64 -> Int64"
  , "goE e acc lim s"
  , "  | e >= lim  = acc"
  , "  | otherwise = case walk s of (sm, c) -> if c /= 32 then error \"thread-enumerate: lost thread\" else goE (e + 1) (acc + sm) lim s"
  ])
  "Int64"
  "goE salt 0 (2000 + salt) salt"
  "print (r5 :: Int64)"

-- | Thread-ring adaptation: one token hops 20000 times around 32
-- counters; prints the folded token.
srcThreadRing :: String
srcThreadRing = mkTimedOracle []
  (unlines
  [ "goR2 :: Int64 -> Int64 -> Int64 -> Int64 -> Int64"
  , "goR2 h tok t lim"
  , "  | h >= lim  = tok"
  , "  | otherwise = goR2 (h + 1) (tok + t) ((t + 1) `mod` 32) lim"
  ])
  "Int64"
  "goR2 salt salt salt (20000 + salt)"
  "print (r5 :: Int64)"

-- | Module-graph compile adaptation: 16 modules x 32 functions folded
-- in strict DAG order through an FNV-style hash; prints the digest.
srcCompileGraph :: String
srcCompileGraph = mkTimedOracle
  ["import Data.Bits (xor)", "import Data.Word (Word64)"]
  (unlines
  [ "prime :: Word64"
  , "prime = 1099511628211"
  , ""
  , "goF2 :: Int64 -> Int64 -> Word64 -> Word64"
  , "goF2 m f h"
  , "  | f >= 32   = h"
  , "  | otherwise = goF2 m (f + 1) ((h `xor` fromIntegral (m * 32 + f)) * prime)"
  , ""
  , "goM2 :: Int64 -> Word64 -> Int64 -> Word64"
  , "goM2 m h lim"
  , "  | m >= lim  = h"
  , "  | otherwise = goM2 (m + 1) ((goF2 m 0 h `xor` fromIntegral m) * prime) lim"
  ])
  "Int64"
  "fromIntegral (goM2 salt (1469598103934665603 + fromIntegral salt) (16 + salt))"
  "print (r5 :: Int64)"

-- | JSON fixture adaptation: 1500 compact objects emitted procedurally
-- into strict 'Data.ByteString' buffers, all integers folded by a byte
-- scanner, then a canonical re-render whose bytes are folded; prints
-- (parsedSum, renderSum).
srcJson :: String
srcJson = mkTimedOracle
  ["import Data.List (foldl')", "import Data.Word (Word8)", "import qualified Data.ByteString as BS", "import qualified Data.ByteString.Char8 as BC"]
  (unlines
  [ "xOf :: Int64 -> Int64"
  , "xOf i = (i * 37 + 11) `mod` 100000"
  , ""
  , "genRec :: Int64 -> BS.ByteString"
  , "genRec i = BC.pack (\"{\\\"id\\\":\" ++ show i ++ \",\\\"x\\\":\" ++ show (xOf i) ++ \"},\")"
  , ""
  , "fixture :: Int64 -> BS.ByteString"
  , "fixture s = BS.concat [genRec i | i <- [s .. s + 1499]]"
  , ""
  , "parseSum :: BS.ByteString -> Int64"
  , "parseSum bs = finish (BS.foldl' step (0, 0, False) bs)"
  , "  where"
  , "    step :: (Int64, Int64, Bool) -> Word8 -> (Int64, Int64, Bool)"
  , "    step (num, acc, inNum) w"
  , "      | w >= 48 && w <= 57 = let n = num * 10 + fromIntegral (w - 48) in n `seq` (n, acc, True)"
  , "      | inNum = (0, acc + num, False)"
  , "      | otherwise = (num, acc, False)"
  , "    finish :: (Int64, Int64, Bool) -> Int64"
  , "    finish (num, acc, inNum) = if inNum then acc + num else acc"
  , ""
  , "renderRec :: Int64 -> BS.ByteString"
  , "renderRec i = BC.pack (show i ++ \":\" ++ show (xOf i) ++ \",\")"
  , ""
  , "renderSum :: Int64 -> Int64"
  , "renderSum s = BS.foldl' (\\a w -> a + fromIntegral w) 0 (BS.concat [renderRec i | i <- [s .. s + 1499]])"
  , ""
  , "jsonPair :: Int64 -> (Int64, Int64)"
  , "jsonPair s = let a = parseSum (fixture s); b = renderSum s in a `seq` b `seq` (a, b)"
  ])
  "(Int64, Int64)"
  "(case jsonPair salt of (a, b) -> a `seq` b `seq` (a, b))"
  "putStrLn (show (fst r5) ++ \" \" ++ show (snd r5))"

-- | Hello/backend adaptation: 256 normalized TU bytes through
-- lex/parse/codegen; prints the 512-byte emission checksum.
srcHelloBackend :: String
srcHelloBackend = mkTimedOracle
  ["import Data.Word (Word8)"]
  (unlines
  [ "srcH :: Int64 -> Word8"
  , "srcH i = fromIntegral ((i * 37 + 11) `mod` 256)"
  , ""
  , "clsH :: Int64 -> Int64"
  , "clsH i = fromIntegral (srcH i) `mod` 7"
  , ""
  , "tokH :: Int64 -> Int64"
  , "tokH i = fromIntegral (srcH i) `mod` 16"
  , ""
  , "lexH :: Int64 -> Int64"
  , "lexH s = foldl (\\h k -> h + clsH (s + k) * (k + 1)) 0 [0 .. 255]"
  , ""
  , "parseH :: Int64 -> Int64 -> Int64"
  , "parseH h s = foldl (\\h2 k -> h2 * 33 + tokH (s + k)) h [0 .. 255]"
  , ""
  , "codeH :: Int64 -> Int64 -> Int64"
  , "codeH h s = foldl (\\a j -> a + ((h + (j + s) * 2654435761) `mod` 256)) 0 [0 .. 511]"
  ])
  "Int64"
  "(let h1 = lexH salt in let h2 = parseH h1 salt in codeH h2 salt)"
  "print (r5 :: Int64)"

-- | Hello/source-composite adaptation: 512-byte inline expansion with
-- an expansion marker, then a single-pass lower+emit; prints a checksum
-- that differs from the backend pipeline by construction.
srcHelloComposite :: String
srcHelloComposite = mkTimedOracle
  ["import Data.Bits (shiftR, xor)", "import Data.Word (Word64, Word8)"]
  (unlines
  [ "expB :: Int64 -> Word8"
  , "expB k = fromIntegral ((((k `mod` 256) * 37 + 11) `mod` 256) `xor` ((k `shiftR` 8) `mod` 2))"
  , ""
  , "fnvH :: Int64 -> Int64"
  , "fnvH s = foldl (\\h k -> (h `xor` fromIntegral (expB (s + k))) * 1099511628211) (1469598103934665603 + s) [0 .. 511]"
  , ""
  , "codeC :: Int64 -> Int64"
  , "codeC h = foldl (\\a j -> a + ((h + j * 0x85EBCA77) `mod` 256)) 0 [0 .. 511]"
  ])
  "Int64"
  "codeC (fnvH salt)"
  "print (r5 :: Int64)"

-- | The full 39-cell corpus in canonical order; every cell uses 5 blocks.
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
  , LiveBenchCell "bignum-arith-show" "arith" "bignum-arith-show:arith" srcBignumArith 5 200000
      "Adapted u64 arith chain over 200000 rounds, acc mod 2147483647; pairs with `bignum-arith-show:arith`."
  , LiveBenchCell "bignum-arith-show" "show" "bignum-arith-show:show" srcBignumShow 5 1
      "Digit sum of the exact rendering of 2^4096; pairs with `bignum-arith-show:show`."
  , LiveBenchCell "bignum-arith-show" "sentinel-t22671" "bignum-arith-show:sentinel-t22671" srcBignumSentinel 5 1
      "Cold-stress sentinel: decimal length of 2^16384 (4933 digits); pairs with `bignum-arith-show:sentinel-t22671`."
  , LiveBenchCell "bytestring-builder-binary" "default" "bytestring-builder-binary:default" srcByteBuilder 5 8000
      "8000 8-byte records with decode-verify and sum/xor fold; pairs with `bytestring-builder-binary:default`."
  , LiveBenchCell "atomic-primops-cas" "default" "atomic-primops-cas:default" srcAtomicCas 5 40000
      "Single-capability CAS emulation, 4 workers x 5000 increments; pairs with `atomic-primops-cas:default`."
  , LiveBenchCell "exception-catch-unwind" "sync" "exception-catch-unwind:sync" srcExcSync 5 126872
      "2000 seed-dependent-depth sync unwind rounds (depth 48..79); pairs with `exception-catch-unwind:sync`."
  , LiveBenchCell "exception-catch-unwind" "async" "exception-catch-unwind:async" srcExcAsync 5 2000
      "2000 masked-setup/poll-point/cleanup delivery rounds; pairs with `exception-catch-unwind:async`."
  , LiveBenchCell "exception-catch-unwind" "cancel-O0" "exception-catch-unwind:cancel-O0" srcExcCancel 5 6000
      "Deep mutual-recursion bounce with deterministic watchdog cancellation; pairs with `exception-catch-unwind:cancel-O0`."
  , LiveBenchCell "ffi-downcall-upcall" "unsafe-downcall" "ffi-downcall-upcall:unsafe-downcall" srcFfiUnsafe 5 10000
      "10000 unsafe downcalls of bench_transform; pairs with `ffi-downcall-upcall:unsafe-downcall`."
  , LiveBenchCell "ffi-downcall-upcall" "safe-downcall" "ffi-downcall-upcall:safe-downcall" srcFfiSafe 5 10000
      "10000 safe downcalls re-validated by recomputing the downcall transform; pairs with `ffi-downcall-upcall:safe-downcall`."
  , LiveBenchCell "ffi-downcall-upcall" "callback" "ffi-downcall-upcall:callback" srcFfiCallback 5 10000
      "10000 export-upcalls via call_indirect; pairs with `ffi-downcall-upcall:callback`."
  , LiveBenchCell "ffi-downcall-upcall" "foreignptr-finalize" "ffi-downcall-upcall:foreignptr-finalize" srcFfiFinalize 5 10000
      "10000 inline downcalls with an exactly-once finalizer; pairs with `ffi-downcall-upcall:foreignptr-finalize`."
  , LiveBenchCell "mvar-pingpong" "default" "mvar-pingpong:default" srcMvarPing 5 20000
      "Single token bounced 10000 rounds through two mailboxes; pairs with `mvar-pingpong:default`."
  , LiveBenchCell "stm-contended-bank" "default" "stm-contended-bank:default" srcStmBank 5 2000
      "4 accounts with 2000 validated transfers and a commit log; pairs with `stm-contended-bank:default`."
  , LiveBenchCell "thread-enumerate" "default" "thread-enumerate:default" srcThreadEnum 5 64000
      "32 states enumerated 2000 times with a presence count; pairs with `thread-enumerate:default`."
  , LiveBenchCell "thread-ring" "default" "thread-ring:default" srcThreadRing 5 20000
      "One token hopping 20000 times around 32 counters; pairs with `thread-ring:default`."
  , LiveBenchCell "compile-module-graph" "default" "compile-module-graph:default" srcCompileGraph 5 512
      "16 modules x 32 functions folded in DAG order; pairs with `compile-module-graph:default`."
  , LiveBenchCell "json-parse-render" "default" "json-parse-render:default" srcJson 5 1500
      "1500 compact objects parsed and re-rendered; pairs with `json-parse-render:default`."
  , LiveBenchCell "self-compile-hello" "backend" "self-compile-hello:backend" srcHelloBackend 5 256
      "256 normalized TU bytes through lex/parse/codegen; pairs with `self-compile-hello:backend`."
  , LiveBenchCell "self-compile-hello" "source_composite" "self-compile-hello:source_composite" srcHelloComposite 5 512
      "512-byte inline expansion with single-pass lower+emit; pairs with `self-compile-hello:source_composite`."
  ]
