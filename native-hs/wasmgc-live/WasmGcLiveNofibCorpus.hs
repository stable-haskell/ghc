-- SPDX-License-Identifier: Apache-2.0
-- | Synthetic live NoFib corpus for the WasmGC live-timing differential.
--
-- Each 'LiveNofibKernel' pairs one synthetic NoFib-style kernel with the
-- exact sibling WASI program name (provided by the concurrently written
-- WASI emitter sibling, referenced here by name string only to avoid
-- parallel-edit coupling) and with a complete self-contained
-- @module Main@ source text computing the same value the WASI program
-- prints on its first stdout line. All kernel sources use base only and
-- 'Data.Int' 'Int64' arithmetic with strict loops where it matters.
module WasmGcLiveNofibCorpus
  ( LiveNofibKernel (..)
  , liveNofibKernels
  , nofibKernelByName
  ) where

-- | One NoFib kernel: benchmark name, NoFib category, sibling live
-- program name, self-contained native Haskell source, and a one-line
-- note describing the algorithm and the live name it pairs with.
data LiveNofibKernel = LiveNofibKernel
  { lnkBenchmark :: String
  , lnkCategory :: String
  , lnkLiveName :: String
  , lnkNativeHs :: String
  , lnkNotes :: String
  } deriving (Eq, Show)

-- | The twelve synthetic NoFib kernels, in canonical order.
liveNofibKernels :: [LiveNofibKernel]
liveNofibKernels =
  [ LiveNofibKernel "tak" "spectral" "nofib:tak" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "tak :: Int64 -> Int64 -> Int64 -> Int64"
      , "tak x y z"
      , "  | x <= y    = z"
      , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
      , ""
      , "main :: IO ()"
      , "main = print (tak 24 16 8)"
      ])
      "Takeuchi tak 24 16 8 recursion; pairs with nofib:tak (line-1 stdout equality; value computed-live)."
  , LiveNofibKernel "fibheaps" "spectral" "nofib:fibheaps" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , "import Data.List (foldl')"
      , ""
      , "data Heap = Empty | Node Int64 [Heap]"
      , ""
      , "merge :: Heap -> Heap -> Heap"
      , "merge Empty h = h"
      , "merge h Empty = h"
      , "merge h1@(Node x hs1) h2@(Node y hs2)"
      , "  | x <= y    = Node x (h2 : hs1)"
      , "  | otherwise = Node y (h1 : hs2)"
      , ""
      , "mergePairs :: [Heap] -> Heap"
      , "mergePairs [] = Empty"
      , "mergePairs [h] = h"
      , "mergePairs (h1 : h2 : hs) = merge (merge h1 h2) (mergePairs hs)"
      , ""
      , "extractMin :: Heap -> Maybe (Int64, Heap)"
      , "extractMin Empty = Nothing"
      , "extractMin (Node x hs) = Just (x, mergePairs hs)"
      , ""
      , "drain :: Heap -> [Int64]"
      , "drain h = case extractMin h of"
      , "  Nothing -> []"
      , "  Just (x, h2) -> x : drain h2"
      , ""
      , "insert :: Int64 -> Heap -> Heap"
      , "insert x h = merge (Node x []) h"
      , ""
      , "main :: IO ()"
      , "main = print (sum (drain (foldl' (flip insert) Empty [2000, 1999 .. 1])))"
      ])
      "Hand-rolled pairing heap, 2000 inserts of [2000..1] then drain; prints checksum 2001000; pairs with nofib:fibheaps."
  , LiveNofibKernel "queens" "spectral" "nofib:queens" (unlines
      [ "module Main where"
      , ""
      , "count :: Int -> Int"
      , "count n = go 0 []"
      , "  where"
      , "    go :: Int -> [Int] -> Int"
      , "    go row placed"
      , "      | row == n  = 1"
      , "      | otherwise = sum [ go (row + 1) (c : placed) | c <- [0 .. n - 1], safe c placed 1 ]"
      , "    safe :: Int -> [Int] -> Int -> Bool"
      , "    safe _ [] _ = True"
      , "    safe c (q : qs) d = c /= q && abs (c - q) /= d && safe c qs (d + 1)"
      , ""
      , "main :: IO ()"
      , "main = print (count 11)"
      ])
      "Backtracking full-board queen count for N=11, prints 2680; pairs with nofib:queens."
  , LiveNofibKernel "primes" "spectral" "nofib:primes" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "primes :: [Int64]"
      , "primes = 2 : filter isPrime [3, 5 ..]"
      , ""
      , "isPrime :: Int64 -> Bool"
      , "isPrime n = check primes"
      , "  where"
      , "    check :: [Int64] -> Bool"
      , "    check [] = True"
      , "    check (p : ps)"
      , "      | p * p > n      = True"
      , "      | p >= n         = True"
      , "      | n `mod` p == 0 = False"
      , "      | otherwise      = check ps"
      , ""
      , "main :: IO ()"
      , "main = print (primes !! 2000)"
      ])
      "Trial-division prime stream, prints element (!!2000) 0-based (computed-live; one position past the famous 2000th prime 17389); pairs with nofib:primes."
  , LiveNofibKernel "wheel-sieve1" "spectral" "nofib:wheel-sieve1" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "sieve :: [Int64] -> [Int64]"
      , "sieve [] = []"
      , "sieve (p : xs) = p : sieve [ x | x <- xs, x `mod` p /= 0 ]"
      , ""
      , "main :: IO ()"
      , "main = print (length (takeWhile (<= 50000) (sieve [2 .. 50000])))"
      ])
      "Simple Eratosthenes list sieve counting primes <= 50000, prints 5133; pairs with nofib:wheel-sieve1."
  , LiveNofibKernel "bernoulli" "imaginary" "nofib:bernoulli" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "-- Binary gcd (Stein) with non-negative result."
      , "gcd64 :: Int64 -> Int64 -> Int64"
      , "gcd64 a b = go (abs64 a) (abs64 b)"
      , "  where"
      , "    abs64 :: Int64 -> Int64"
      , "    abs64 x"
      , "      | x < 0     = negate x"
      , "      | otherwise = x"
      , "    go :: Int64 -> Int64 -> Int64"
      , "    go 0 y = y"
      , "    go x 0 = x"
      , "    go x y"
      , "      | even x && even y = 2 * go (x `div` 2) (y `div` 2)"
      , "      | even x           = go (x `div` 2) y"
      , "      | even y           = go x (y `div` 2)"
      , "      | x >= y           = go ((x - y) `div` 2) y"
      , "      | otherwise        = go ((y - x) `div` 2) x"
      , ""
      , "-- Reduced rational as (numerator, positive denominator)."
      , "data Q = Q Int64 Int64"
      , ""
      , "mkQ :: Int64 -> Int64 -> Q"
      , "mkQ n d"
      , "  | d < 0     = norm (negate n) (negate d)"
      , "  | otherwise = norm n d"
      , "  where"
      , "    norm :: Int64 -> Int64 -> Q"
      , "    norm n2 d2 ="
      , "      let g = gcd64 n2 d2"
      , "      in Q (n2 `div` g) (d2 `div` g)"
      , ""
      , "addQ :: Q -> Q -> Q"
      , "addQ (Q a b) (Q c d) = mkQ (a * d + c * b) (b * d)"
      , ""
      , "mulQ :: Q -> Q -> Q"
      , "mulQ (Q a b) (Q c d) = mkQ (a * c) (b * d)"
      , ""
      , "negQ :: Q -> Q"
      , "negQ (Q a b) = Q (negate a) b"
      , ""
      , "-- Exact binomial coefficient via interleaved gcd reduction."
      , "choose :: Int64 -> Int64 -> Int64"
      , "choose n k"
      , "  | k < 0 || k > n = 0"
      , "  | k > n - k      = choose n (n - k)"
      , "  | otherwise      = go 1 1"
      , "  where"
      , "    go :: Int64 -> Int64 -> Int64"
      , "    go acc i"
      , "      | i > k     = acc"
      , "      | otherwise ="
      , "          let m = n - k + i"
      , "              g = gcd64 acc i"
      , "          in go ((acc `div` g) * (m `div` (i `div` g))) (i + 1)"
      , ""
      , "-- Bernoulli recurrence: B_m = -1/(m+1) * sum_{k<m} C(m+1,k) B_k."
      , "-- Shared table: each B_k is computed once, so bernoulli 30 runs"
      , "-- in milliseconds instead of retrying the exponential naive tree."
      , "bTable :: [Q]"
      , "bTable = map bUp [0 ..]"
      , "  where"
      , "    bUp :: Int64 -> Q"
      , "    bUp 0 = Q 1 1"
      , "    bUp m = negQ (mulQ (mkQ 1 (m + 1)) total)"
      , "      where"
      , "        total = foldr addQ (Q 0 1) terms"
      , "        terms = [ mulQ (mkQ (choose (m + 1) k) 1) (bTable !! fromIntegral k)"
      , "              | k <- [0 .. m - 1] ]"
      , ""
      , "bernoulli :: Int64 -> Q"
      , "bernoulli m = bTable !! fromIntegral m"
      , ""
      , "main :: IO ()"
      , "main = case bernoulli 30 of"
      , "  Q n d -> putStrLn (show n ++ \" \" ++ show d)"
      ])
      "Exact B30 by Bernoulli recurrence on reduced (Int64,Int64) rationals with binary gcd, prints 'num den' (computed-live; illustrative unreduced pair not asserted); pairs with nofib:bernoulli."
  , LiveNofibKernel "digits-of-e1" "imaginary" "nofib:digits-of-e1" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "fact :: Int64 -> Int64"
      , "fact 0 = 1"
      , "fact n = n * fact (n - 1)"
      , ""
      , "e12 :: Int64"
      , "e12 = sum [ 1000000000000 `div` fact k | k <- [0 .. 17] ]"
      , ""
      , "main :: IO ()"
      , "main = print e12"
      ])
      "Scaled reciprocal-factorial sum 10^12 div fact k for k=0..17 in Int64, prints e12 (computed-live); pairs with nofib:digits-of-e1."
  , LiveNofibKernel "integrate" "imaginary" "nofib:integrate" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , "import Data.List (foldl')"
      , ""
      , "sq :: Int64 -> Int64 -> Int64"
      , "sq acc k = acc + k * k"
      , ""
      , "main :: IO ()"
      , "main = print (foldl' sq 0 [1 .. 1000000])"
      ])
      "Strict sum of k^2 for k=1..1000000 in Int64, prints 333333833333500000; pairs with nofib:integrate."
  , LiveNofibKernel "rfib" "imaginary" "nofib:rfib" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "rfib :: Int64 -> Int64"
      , "rfib 0 = 0"
      , "rfib 1 = 1"
      , "rfib n = rfib (n - 1) + rfib (n - 2) + 1"
      , ""
      , "main :: IO ()"
      , "main = print (rfib 25)"
      ])
      "Naive rfib with rfib n = rfib (n-1) + rfib (n-2) + 1 at n=25, prints 196417; pairs with nofib:rfib."
  , LiveNofibKernel "exp3_8" "imaginary" "nofib:exp3_8" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , "import Data.List (foldl')"
      , ""
      , "main :: IO ()"
      , "main = print (foldl' (*) 1 (replicate 8000000 3 :: [Int64]))"
      ])
      "Strict product of 8,000,000 threes in wrapping Int64 (computed-live); pairs with nofib:exp3_8."
  , LiveNofibKernel "ackermann" "imaginary" "nofib:ackermann" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "ack :: Int64 -> Int64 -> Int64"
      , "ack 0 n = n + 1"
      , "ack m 0 = ack (m - 1) 1"
      , "ack m n = ack (m - 1) (ack m (n - 1))"
      , ""
      , "main :: IO ()"
      , "main = print (ack 3 6)"
      ])
      "Naive Ackermann at (3,6), prints 509; pairs with nofib:ackermann."
  , LiveNofibKernel "x2n1" "spectral" "nofib:x2n1" (unlines
      [ "module Main where"
      , ""
      , "import Data.Int (Int64)"
      , ""
      , "step :: Int64 -> Int64"
      , "step x = 2 * x + 1"
      , ""
      , "main :: IO ()"
      , "main = print (iterate step 1 !! 1000000)"
      ])
      "Million-step iterate (2*x+1) from 1 in wrapping Int64, prints -1; pairs with nofib:x2n1."
  ]

-- | Look up a kernel by benchmark name.
nofibKernelByName :: String -> Maybe LiveNofibKernel
nofibKernelByName name = go liveNofibKernels
  where
    go :: [LiveNofibKernel] -> Maybe LiveNofibKernel
    go [] = Nothing
    go (k : ks)
      | lnkBenchmark k == name = Just k
      | otherwise = go ks
