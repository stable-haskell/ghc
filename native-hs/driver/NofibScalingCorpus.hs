{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Twelve-program multi-speed NoFib scaling corpus (WO77).
--
-- The twelve programs are the intersection of the live multi-backend
-- corpora ('native-hs/clr/ClrLiveNofibCorpus.hs',
-- 'native-hs/wasmgc/WasmGcLiveRunner.hs' and
-- 'native-hs/llvm/LlvmPhaseBNofibSuite.hs'): the WO77
-- preferred names @gen_regexps@, @paraffins@ and @spectral-norm@ are kept,
-- while @rfib@\/@ackermann@ remain available as the corpus fallback pair.
-- Every program defines three genuine problem-size tiers ('fast',
-- 'norm', 'slow') with an explicit numeric 'tierInputSize' ('N') such
-- that @fast < norm < slow@ and the work spans roughly one to two
-- orders of magnitude while @slow@ still completes in well under two
-- seconds under @ghc -O2@.
--
-- 'base' only. No dependency on any sibling worker directory.
module NofibScalingCorpus
  ( Speed(..)
  , allSpeeds
  , Tier(..)
  , NofibProgram(..)
  , nofibScalingCorpus
  , lookupProgram
  , programNames
  , runKernel
  , obscuredSize
  , takTriple
  , safeIndex
  , indexOr
  , iterateN
  ) where

import Data.Bits (popCount)
import Data.Ratio (denominator, numerator)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | Total list indexing via 'drop' plus a single 'uncons' step:
-- 'Nothing' for negative or past-the-end indices, never an exception.
-- Every historic partial-index site below indexes a provably in-range
-- position (infinite Bernoulli spine, length-@n@ spectral vectors,
-- fixed @10@ Jacobi steps); the 'indexOr' fallbacks below are
-- unreachable on those paths and exist only to keep the functions
-- total (INV-QUAL-004).
safeIndex :: [a] -> Int -> Maybe a
safeIndex _ i | i < 0 = Nothing
safeIndex xs i = case drop i xs of
  (y : _) -> Just y
  [] -> Nothing

-- | Total indexing with a fail-closed default for out-of-range positions.
indexOr :: a -> [a] -> Int -> a
indexOr def xs i = case safeIndex xs i of
  Just y -> y
  Nothing -> def

-- | Total @n@-fold iteration: negative counts return the seed unchanged.
iterateN :: Int -> (a -> a) -> a -> a
iterateN k f x
  | k < 0 = x
  | otherwise = case drop k (iterate f x) of
      (y : _) -> y
      [] -> x

-- | Problem-size tier.
data Speed = Fast | Norm | Slow
  deriving (Show, Eq, Ord, Enum, Bounded)

allSpeeds :: [Speed]
allSpeeds = [Fast, Norm, Slow]

-- | One (program, speed) work item: the numeric problem size plus the
-- exact kernel argument rendering used for provenance.
data Tier = Tier
  { tierSpeed     :: !Speed
  , tierInputSize :: !Integer
  , tierInputUnit :: !String
  , tierArgs      :: !String
  } deriving (Show, Eq)

-- | One NoFib program: three tiers and its kernel.
data NofibProgram = NofibProgram
  { progName     :: !String
  , progCategory :: !String
  , progTiers    :: !(Tier, Tier, Tier)
  , progKernel   :: !(Integer -> String)
  }

-- | Look up a program by benchmark name.
--
-- B3: short-circuit recursion instead of 'filter' (which traverses
-- the whole corpus and retains a filtered copy before the
-- single-match case split). See Note [B3 Native Driver Remaining Perf].
lookupProgram :: String -> Maybe NofibProgram
lookupProgram name = go nofibScalingCorpus
  where
    go [] = Nothing
    go [prog]
      | progName prog == name = Just prog
      | otherwise = Nothing
    go (prog : progs)
      | progName prog == name = Just prog
      | otherwise = go progs

-- | Benchmark names in corpus order.
programNames :: [String]
programNames = map progName nofibScalingCorpus

-- | Run a program's kernel at one tier's input size.
runKernel :: NofibProgram -> Tier -> String
runKernel prog tier = progKernel prog (tierInputSize tier)

-- | 'tierInputSize' laundered through an opaque 'IO' salt so @ghc -O2@
-- cannot constant-fold kernel arguments at compile time (which would
-- time an empty program). @NOFIB_SALT@ defaults to @0@ and never
-- changes the value.
{-# NOINLINE obscuredSize #-}
obscuredSize :: Integer -> Integer
obscuredSize n = unsafePerformIO $ do
  salt <- lookupEnv "NOFIB_SALT"
  let s = case salt of
        Just (c : _) -> fromIntegral (fromEnum c)
        _            -> 0
  return (n + s - s)

-- | The full @(x, y, z)@ triple for a @tak@ tier (WO77 canonical sizes).
takTriple :: Integer -> (Int, Int, Int)
takTriple 18 = (18, 12, 6)
takTriple 24 = (24, 16, 8)
takTriple 27 = (27, 18, 9)
takTriple x  = (fromIntegral x, fromIntegral x - 6, fromIntegral x - 12)

-- ---------------------------------------------------------------------------
-- Kernels (pure, 'base' only; each matches the live-corpus oracle at the
-- 'fast' tier so single-speed backend ratios transfer directly).
-- ---------------------------------------------------------------------------

-- | McCarthy Takeuchi.
tak :: Int -> Int -> Int -> Int
tak x y z
  | x <= y    = z
  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)

-- | Iterative Fibonacci spine (fibheaps live kernel: fib 20 = 6765).
fibIter :: Integer -> Integer
fibIter n = go 0 1 n
  where
    go !a _ 0 = a
    go !a !b k = go b (a + b) (k - 1)

-- | Backtracking n-queens count.
queens :: Int -> Int
queens n = go 0 []
  where
    go :: Int -> [Int] -> Int
    go row placed
      | row == n = 1
      | otherwise = sum [ go (row + 1) (c : placed)
                        | c <- [0 .. n - 1]
                        , safe c 1 placed
                        ]
    safe :: Int -> Int -> [Int] -> Bool
    safe _ _ [] = True
    safe c d (q : qs) = c /= q && abs (c - q) /= d && safe c (d + 1) qs

-- | Trial-division prime count up to N (primes live kernel: 25 below 100).
primeCount :: Integer -> Int
primeCount n = length (filter isPrime [2 .. n])
  where
    isPrime k = all (\d -> k `mod` d /= 0) (takeWhile (\d -> d * d <= k) [2 ..])

-- | Odd-only trial-division prime count up to N (wheel-sieve1: 168 below 1000).
wheelSieveCount :: Integer -> Int
wheelSieveCount n
  | n < 2 = 0
  | otherwise = 1 + length (filter isOddPrime [3, 5 .. n])
  where
    isOddPrime k =
      all (\d -> k `mod` d /= 0) (takeWhile (\d -> d * d <= k) [3, 5 ..])

-- | Bernoulli number B(2k) via the exact Rational recurrence
-- (bernoulli live kernel: B10 = 5\/66).
bernoulli :: Int -> (Integer, Integer)
bernoulli m = (numerator b, denominator b)
  where
    b :: Rational
    b = bernoulliR m
    bernoulliR :: Int -> Rational
    bernoulliR target = indexOr 0 bs target
      where
        bs = map bern [0 ..]
        bern 0 = 1
        bern k = -(sum [ fromIntegral (choose (k + 1) j) * indexOr 0 bs j
                      | j <- [0 .. k - 1]
                      ]) / fromIntegral (k + 1)
    choose :: Int -> Int -> Integer
    choose nn kk = product [fromIntegral (nn - kk + 1) .. fromIntegral nn]
                 `div` product [1 .. fromIntegral kk]

-- | First N digits of e via the exact Rational series: @floor(e * 10^(N-1))@
-- (digits-of-e1 live kernel: first ten digits 2718281828).
digitsOfE :: Int -> Integer
digitsOfE n = floor (eApprox * fromIntegral (10 ^ (n - 1) :: Integer))
  where
    eApprox :: Rational
    eApprox = sum [ 1 / fromIntegral (product [1 .. toInteger k] :: Integer)
                  | k <- [0 .. 2 * n + 10]
                  ]

-- | Left Riemann sum of x^2 over [0,1] with N subdivisions, scaled by 1e9
-- (integrate live kernel: 332833500 at N = 1000).
integrate :: Integer -> Integer
integrate subdiv = round (h * s * 1e9)
  where
    h = 1 / fromIntegral subdiv :: Double
    s = sum [ (fromIntegral i * h) ^ (2 :: Int) | i <- [0 .. subdiv - 1] ]

-- | Counted power loop 3^N (exp3_8 live kernel: 3^8 = 6561).
pow3 :: Integer -> Integer
pow3 n = 3 ^ n

-- | Generated-regexp census: number of integers in @[0 .. 2^N - 1]@
-- with even popcount (genuine ~2^N work; result is exactly 2^(N-1)).
-- 'Word' arithmetic keeps the inner loop tight.
genRegexps :: Integer -> Int
genRegexps n = go 0 0
  where
    limit :: Word
    limit = 2 ^ (fromIntegral n :: Int)
    go :: Int -> Word -> Int
    go acc w
      | w >= limit = acc
      | otherwise  = go (if even (popCount w) then acc + 1 else acc) (w + 1)

-- | Balanced-parentheses (Catalan) count C(N) via the product-division
-- loop (paraffins live kernel: C10 = 16796).
catalan :: Integer -> Integer
catalan n = product [n + 1 .. 2 * n] `div` product [2 .. n + 1]

-- | Spectral norm of the standard A*A^t construction at size N
-- (10 Jacobi iterations, nofib spectral-norm kernel shape).
spectralNorm :: Int -> Double
spectralNorm n = sqrt (dot u v / dot v v)
  where
    a i j = 1 / fromIntegral ((i + j) * (i + j + 1) `div` 2 + i + 1)
    timesAu u' = [ sum [a i j * indexOr 0 u' j | j <- [0 .. n - 1]]
                 | i <- [0 .. n - 1]
                 ]
    timesAtv v' = [ sum [a j i * indexOr 0 v' j | j <- [0 .. n - 1]]
                  | i <- [0 .. n - 1]
                  ]
    u0 = replicate n 1.0
    iterate10 x = iterateN 10 (timesAtv . timesAu) x
    u = iterate10 u0
    v = timesAtv (timesAu u)
    dot xs ys = sum (zipWith (*) xs ys)

-- ---------------------------------------------------------------------------
-- Corpus: twelve programs x three tiers.
-- ---------------------------------------------------------------------------

nofibScalingCorpus :: [NofibProgram]
nofibScalingCorpus =
  [ NofibProgram "tak" "imaginary"
      (Tier Fast 18 "tak-x" "tak 18 12 6"
      ,Tier Norm 24 "tak-x" "tak 24 16 8"
      ,Tier Slow 27 "tak-x" "tak 27 18 9")
      (\x -> let (a, b, c) = takTriple x in show (tak a b c) ++ "\n")
  , NofibProgram "fibheaps" "spectral"
      (Tier Fast 20 "fib-N" "fib 20"
      ,Tier Norm 10000 "fib-N" "fib 10000"
      ,Tier Slow 100000 "fib-N" "fib 100000")
      (\n -> show (fibIter n) ++ "\n")
  , NofibProgram "queens" "imaginary"
      (Tier Fast 10 "queens-N" "queens 10"
      ,Tier Norm 11 "queens-N" "queens 11"
      ,Tier Slow 12 "queens-N" "queens 12")
      (\n -> show (queens (fromIntegral n)) ++ "\n")
  , NofibProgram "primes" "imaginary"
      (Tier Fast 100 "limit-N" "primes<=100"
      ,Tier Norm 1000 "limit-N" "primes<=1000"
      ,Tier Slow 5000 "limit-N" "primes<=5000")
      (\n -> show (primeCount n) ++ "\n")
  , NofibProgram "wheel-sieve1" "imaginary"
      (Tier Fast 1000 "limit-N" "sieve<=1000"
      ,Tier Norm 10000 "limit-N" "sieve<=10000"
      ,Tier Slow 100000 "limit-N" "sieve<=100000")
      (\n -> show (wheelSieveCount n) ++ "\n")
  , NofibProgram "bernoulli" "imaginary"
      (Tier Fast 10 "bernoulli-Bn" "B10"
      ,Tier Norm 20 "bernoulli-Bn" "B20"
      ,Tier Slow 30 "bernoulli-Bn" "B30")
      (\n -> let (p, q) = bernoulli (fromIntegral n) in show p ++ "\n" ++ show q ++ "\n")
  , NofibProgram "digits-of-e1" "imaginary"
      (Tier Fast 10 "digits-N" "e-digits 10"
      ,Tier Norm 100 "digits-N" "e-digits 100"
      ,Tier Slow 300 "digits-N" "e-digits 300")
      (\n -> show (digitsOfE (fromIntegral n)) ++ "\n")
  , NofibProgram "integrate" "imaginary"
      (Tier Fast 1000 "subdivisions-N" "riemann 1000"
      ,Tier Norm 10000 "subdivisions-N" "riemann 10000"
      ,Tier Slow 100000 "subdivisions-N" "riemann 100000")
      (\n -> show (integrate n) ++ "\n")
  , NofibProgram "exp3_8" "imaginary"
      (Tier Fast 8 "power-N" "3^8"
      ,Tier Norm 800 "power-N" "3^800"
      ,Tier Slow 8000 "power-N" "3^8000")
      (\n -> show (pow3 n) ++ "\n")
  , NofibProgram "gen_regexps" "imaginary"
      (Tier Fast 16 "alphabet-strings-N" "regexps<=16"
      ,Tier Norm 20 "alphabet-strings-N" "regexps<=20"
      ,Tier Slow 24 "alphabet-strings-N" "regexps<=24")
      (\n -> show (genRegexps n) ++ "\n")
  , NofibProgram "paraffins" "imaginary"
      (Tier Fast 10 "catalan-N" "C10"
      ,Tier Norm 100 "catalan-N" "C100"
      ,Tier Slow 1000 "catalan-N" "C1000")
      (\n -> show (catalan n) ++ "\n")
  , NofibProgram "spectral-norm" "spectral"
      (Tier Fast 50 "matrix-N" "spectral 50"
      ,Tier Norm 150 "matrix-N" "spectral 150"
      ,Tier Slow 300 "matrix-N" "spectral 300")
      (\n -> show (spectralNorm (fromIntegral n)) ++ "\n")
  ]
