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
  ) where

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
srcCollatz = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "collatzSteps :: Int64 -> Int64"
  , "collatzSteps 1 = 0"
  , "collatzSteps n"
  , "  | even n    = 1 + collatzSteps (n `quot` 2)"
  , "  | otherwise = 1 + collatzSteps (3 * n + 1)"
  , ""
  , "main :: IO ()"
  , "main = print (sum [collatzSteps n | n <- [1 .. 10000]] :: Int64)"
  ]

-- | Naive fib(26).
srcFib :: String
srcFib = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "fib :: Int64 -> Int64"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "main :: IO ()"
  , "main = print (fib 26 :: Int64)"
  ]

-- | Classic tak(18, 12, 6).
srcTak :: String
srcTak = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "tak :: Int64 -> Int64 -> Int64 -> Int64"
  , "tak x y z"
  , "  | y >= x    = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "main :: IO ()"
  , "main = print (tak 18 12 6 :: Int64)"
  ]

-- | Full N-queens solution count for N = 10 (expected 724).
srcNQueens :: String
srcNQueens = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "safe :: Int64 -> [Int64] -> Int64 -> Bool"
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
  , ""
  , "main :: IO ()"
  , "main = print (queens 10 :: Int64)"
  ]

-- | Okasaki red-black insert of [1..2000] ascending; prints sum and count.
srcRbTreeMap :: String
srcRbTreeMap = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "data Color = R | B deriving (Eq, Show)"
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
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  let t = foldl (\\acc x -> insert x acc) E [1 .. 2000]"
  , "  putStrLn (show (sumTree t) ++ \" \" ++ show (countTree t))"
  ]

-- | Strict tail-loop sum of [1..1000000] as Int64.
srcTailSumInt64 :: String
srcTailSumInt64 = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "loop :: Int64 -> Int64 -> Int64"
  , "loop i acc"
  , "  | i > 1000000 = acc"
  , "  | otherwise   = loop (i + 1) (acc + i)"
  , ""
  , "main :: IO ()"
  , "main = print (loop 1 0 :: Int64)"
  ]

-- | Countdown sum 1000000..1 as Int64.
srcTailSumCountdown :: String
srcTailSumCountdown = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "down :: Int64 -> Int64 -> Int64"
  , "down 0 acc = acc"
  , "down i acc = down (i - 1) (acc + i)"
  , ""
  , "main :: IO ()"
  , "main = print (down 1000000 0 :: Int64)"
  ]

-- | List-fusion sum of [x+1 | x <- [1..50000], even x].
srcFusion :: String
srcFusion = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "main :: IO ()"
  , "main = print (sum [x + 1 | x <- [1 .. 50000], even x] :: Int64)"
  ]

-- | Same sum as fusion, but the (+1) step goes through a higher-order
-- apply function per element: a PAP stand-in.
srcOpaquePap :: String
srcOpaquePap = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "applyF :: (Int64 -> Int64) -> Int64 -> Int64"
  , "applyF f x = f x"
  , ""
  , "-- PAP stand-in: (+1) is applied through a higher-order function,"
  , "-- forcing a per-element closure application like an opaque PAP."
  , "main :: IO ()"
  , "main = print (sum [applyF (+ 1) x | x <- [1 .. 50000], even x] :: Int64)"
  ]

-- | Lazy sieve counting primes <= 20000 (expected 2262).
srcSieve :: String
srcSieve = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , ""
  , "sieve :: [Int64] -> [Int64]"
  , "sieve [] = []"
  , "sieve (p : xs) = p : sieve [x | x <- xs, x `rem` p /= 0]"
  , ""
  , "count :: [Int64] -> Int64"
  , "count [] = 0"
  , "count (_ : xs) = 1 + count xs"
  , ""
  , "main :: IO ()"
  , "main = print (count (takeWhile (<= 20000) (sieve [2 ..])) :: Int64)"
  ]

-- | Int64 xor/rotate loop, 1e6 iterations, direct expression per step.
srcWordDirect :: String
srcWordDirect = unlines
  [ "module Main where"
  , ""
  , "import Data.Bits (rotateL, xor)"
  , "import Data.Int (Int64)"
  , "import Data.Word (Word64)"
  , ""
  , "x0 :: Int64"
  , "x0 = fromIntegral (0x123456789ABCDEF :: Word64)"
  , ""
  , "c :: Int64"
  , "c = fromIntegral (0x9E3779B97F4A7C15 :: Word64)"
  , ""
  , "go :: Int64 -> Int64 -> Int64"
  , "go 0 x = x"
  , "go n x = go (n - 1) (rotateL (x `xor` c) 13)"
  , ""
  , "main :: IO ()"
  , "main = print (go 1000000 x0 :: Int64)"
  ]

-- | Same xor/rotate loop via a named helper call per iteration.
srcWordWrapper :: String
srcWordWrapper = unlines
  [ "module Main where"
  , ""
  , "import Data.Bits (rotateL, xor)"
  , "import Data.Int (Int64)"
  , "import Data.Word (Word64)"
  , ""
  , "x0 :: Int64"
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
  , ""
  , "main :: IO ()"
  , "main = print (go 1000000 x0 :: Int64)"
  ]

-- | Word64 add-with-carry chain, 1e6 iterations; prints s and c signed.
srcCarry :: String
srcCarry = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , "import Data.Word (Word64)"
  , ""
  , "big :: Word64"
  , "big = 0x9E3779B97F4A7C15"
  , ""
  , "go :: Int64 -> Word64 -> Word64 -> (Word64, Word64)"
  , "go 0 s c = (s, c)"
  , "go n s c ="
  , "  let t = s + big"
  , "      s' = t + c"
  , "      c' = if t < s || s' < t then 1 else 0"
  , "  in go (n - 1) s' c'"
  , ""
  , "main :: IO ()"
  , "main ="
  , "  let (s, c) = go 1000000 0 0"
  , "  in putStrLn (show (fromIntegral s :: Int64) ++ \" \" ++ show (fromIntegral c :: Int64))"
  ]

-- | quotRem fold over i in [0..199999] with hashed operands.
srcDivMod :: String
srcDivMod = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , "import Data.Word (Word64)"
  , ""
  , "aOf :: Int64 -> Int64"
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
  , ""
  , "main :: IO ()"
  , "main = print (go 0 0 :: Int64)"
  ]

-- | Equal 4096-byte buffers compared; prints 1.
srcByteEq :: String
srcByteEq = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , "import Data.Word (Word8)"
  , ""
  , "buf :: Int64 -> Word8"
  , "buf i = fromIntegral ((i * 37 + 11) `mod` 256)"
  , ""
  , "xs :: [Word8]"
  , "xs = [buf i | i <- [0 .. 4095]]"
  , ""
  , "ys :: [Word8]"
  , "ys = [buf i | i <- [0 .. 4095]]"
  , ""
  , "main :: IO ()"
  , "main = print (if xs == ys then 1 else 0 :: Int64)"
  ]

-- | Buffers differing at index 0; prints first differing index (0).
srcByteFirstDiff :: String
srcByteFirstDiff = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , "import Data.Word (Word8)"
  , ""
  , "buf :: Int64 -> Word8"
  , "buf i = fromIntegral ((i * 37 + 11) `mod` 256)"
  , ""
  , "xs :: [Word8]"
  , "xs = [buf i | i <- [0 .. 4095]]"
  , ""
  , "ys :: [Word8]"
  , "ys = [if i == 0 then buf i + 1 else buf i | i <- [0 .. 4095]]"
  , ""
  , "findDiff :: [Word8] -> [Word8] -> Int64 -> Int64"
  , "findDiff [] [] _ = -1"
  , "findDiff (a : as) (b : bs) i"
  , "  | a /= b    = i"
  , "  | otherwise = findDiff as bs (i + 1)"
  , "findDiff _ _ _ = -1"
  , ""
  , "main :: IO ()"
  , "main = print (findDiff xs ys 0 :: Int64)"
  ]

-- | Buffers differing at index 4095; prints first differing index.
srcByteLastDiff :: String
srcByteLastDiff = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , "import Data.Word (Word8)"
  , ""
  , "buf :: Int64 -> Word8"
  , "buf i = fromIntegral ((i * 37 + 11) `mod` 256)"
  , ""
  , "xs :: [Word8]"
  , "xs = [buf i | i <- [0 .. 4095]]"
  , ""
  , "ys :: [Word8]"
  , "ys = [if i == 4095 then buf i + 1 else buf i | i <- [0 .. 4095]]"
  , ""
  , "findDiff :: [Word8] -> [Word8] -> Int64 -> Int64"
  , "findDiff [] [] _ = -1"
  , "findDiff (a : as) (b : bs) i"
  , "  | a /= b    = i"
  , "  | otherwise = findDiff as bs (i + 1)"
  , "findDiff _ _ _ = -1"
  , ""
  , "main :: IO ()"
  , "main = print (findDiff xs ys 0 :: Int64)"
  ]

-- | Explicit-loop copy of the 4096-byte buffer; prints byte checksum.
srcByteCopy :: String
srcByteCopy = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , "import Data.Word (Word8)"
  , ""
  , "buf :: Int64 -> Word8"
  , "buf i = fromIntegral ((i * 37 + 11) `mod` 256)"
  , ""
  , "xs :: [Word8]"
  , "xs = [buf i | i <- [0 .. 4095]]"
  , ""
  , "copy :: [Word8] -> [Word8]"
  , "copy [] = []"
  , "copy (a : as) = a : copy as"
  , ""
  , "checksum :: [Word8] -> Int64"
  , "checksum [] = 0"
  , "checksum (a : as) = fromIntegral a + checksum as"
  , ""
  , "main :: IO ()"
  , "main = print (checksum (copy xs) :: Int64)"
  ]

-- | Count of value 42 plus copy checksum over the 4096-byte pattern.
srcAddrScan :: String
srcAddrScan = unlines
  [ "module Main where"
  , ""
  , "import Data.Int (Int64)"
  , "import Data.Word (Word8)"
  , ""
  , "buf :: Int64 -> Word8"
  , "buf i = fromIntegral ((i * 37 + 11) `mod` 256)"
  , ""
  , "xs :: [Word8]"
  , "xs = [buf i | i <- [0 .. 4095]]"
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
  , ""
  , "main :: IO ()"
  , "main ="
  , "  let (n, s) = scan (copy xs) 0 0"
  , "  in putStrLn (show n ++ \" \" ++ show s)"
  ]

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
