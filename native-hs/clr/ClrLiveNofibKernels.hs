-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | @ClrLiveNofibKernels@: the 12 genuine live-CLR NoFib kernels.
--
-- Every program is a 'RealKernel': a complete CIL assembly (built by
-- 'mkTimedAssembly' over the kernel's own @Bench.Program@ type, which
-- supplies static @Run() -> int64@ and @PrintOracle() -> void@ methods)
-- plus a genuine Haskell oracle source (built by 'mkNativeSource' over
-- kernel code defining @run :: Int64@ and @printOracle :: IO ()@, with
-- all helpers in @where@ clauses so the interface surface is exactly
-- those two bindings).
--
-- The twelve programs, in 'ClrLiveNofibCorpus' campaign order, with the
-- exact expected oracle stdout:
--
-- * @tak 18 12 6 = 7@: triply-nested McCarthy Takeuchi recursion.
-- * @fibheaps (fib 20) = 6765@: iterative two-accumulator loop.
-- * @queens 10 = 724@: recursive backtracking over an @int[10]@ board.
-- * @primes (count <= 100) = 25@: trial division with a @sqrt@ bound.
-- * @wheel-sieve1 (count <= 1000) = 168@: odd-only trial division with
--   a square bound.
-- * @bernoulli B10 = 5\/66@: exact @int64@ @(num,den)@ pairs with a
--   @gcd@-normalised Rational recurrence; oracle prints @5@ then @66@.
-- * @digits-of-e1 floor(1e9 * sum 1\/k!) = 2718281828@: exact @u32@-limb
--   'BigNat' ('add', 'mul-small', schoolbook 'div') over @int[]@ limbs
--   with unsigned @CIL@ operators.
-- * @integrate (sum i*i) = 332833500@: @int64@ Riemann loop.
-- * @rfib 30 = 832040@: naive double recursion.
-- * @exp3_8 (3^8) = 6561@: counted power loop.
-- * @ackermann (ack 3 4) = 125@: deeply-nested recursion.
-- * @paraffins (Catalan C10) = 16796@: product\/division @int64@ loop.
--
-- CIL constraints honored throughout: only 'TInt32'\/'TInt64' scalars
-- with the unsigned operators ('IDivUn', 'IRemUn'-free division,
-- 'ICltUn', 'IConv' 'ConvU8'\/'ConvU4'), arrays via 'INewArr',
-- 'ILdElemA'-free indexed 'ILdElem'\/'IStElem' with 'ILdLen'-free
-- loop bounds, and no exception-handling instructions anywhere.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveNofibKernels
  ( nofibKernels
  , nofibKernelIndexB3
  , lookupNofibB3
  ) where

import CilAst
  ( CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CallSite (..)
  , ConvKind (..)
  , ElemKind (..)
  , Label (..)
  , sysMath
  , sysObject
  )
import ClrLiveKernelCommon
  ( RealKernel (..)
  , mkNativeSource
  , mkTimedAssembly
  , progRef
  , runSite
  , staticMethod
  , writeI64Site
  )
import qualified Data.Map.Strict as Map

-- | The @Bench.Program@ type: public sealed abstract over
-- 'sysObject', carrying @Run@, @PrintOracle@ and kernel helpers.
progDef :: [CilMethod] -> CilTypeDef
progDef = CilTypeDef "Bench" "Program" True True True sysObject []

-- | A static call site for a helper living on 'progRef'.
localSite :: String -> CilType -> [CilType] -> CallSite
localSite name ret params = CallSite progRef name False [] ret params

-- | Assemble one NoFib kernel: @rkVariant = "program"@,
-- @rkApp = "nofib-<bench>"@, no extra types.
mkKernel :: String -> CilTypeDef -> String -> String -> RealKernel
mkKernel bench prog code expected =
  let app = "nofib-" ++ bench
  in RealKernel bench "program" app prog [] (mkTimedAssembly app prog []) (mkNativeSource code) expected

-- ---------------------------------------------------------------------------
-- tak: McCarthy Takeuchi, tak 18 12 6 = 7
-- ---------------------------------------------------------------------------

-- | @Tak(x,y,z) -> int64@: triply-nested recursion.
takSite :: CallSite
takSite = localSite "Tak" TInt64 [TInt64, TInt64, TInt64]

takMethod :: CilMethod
takMethod = staticMethod "Tak" TInt64 [("x", TInt64), ("y", TInt64), ("z", TInt64)] []
  [ ILdArg 0, ILdArg 1, ICgt, IBrFalse (Label "tak-base")
  , ILdArg 0, ILdcI8 1, ISub, ILdArg 1, ILdArg 2, ICall takSite
  , ILdArg 1, ILdcI8 1, ISub, ILdArg 2, ILdArg 0, ICall takSite
  , ILdArg 2, ILdcI8 1, ISub, ILdArg 0, ILdArg 1, ICall takSite
  , ICall takSite
  , IRet
  , ILabel (Label "tak-base")
  , ILdArg 2, IRet
  ]

takRunMethod :: CilMethod
takRunMethod = staticMethod "Run" TInt64 [] []
  [ILdcI8 18, ILdcI8 12, ILdcI8 6, ICall takSite, IRet]

takPrintOracleMethod :: CilMethod
takPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

takCode :: String
takCode = unlines
  [ "run :: Int64"
  , "run = tak 18 12 6"
  , "  where"
  , "    tak :: Int64 -> Int64 -> Int64 -> Int64"
  , "    tak x y z"
  , "      | x <= y = z"
  , "      | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

takProgram :: CilTypeDef
takProgram = progDef [takRunMethod, takPrintOracleMethod, takMethod]

takKernel :: RealKernel
takKernel = mkKernel "tak" takProgram takCode "7\n"

-- ---------------------------------------------------------------------------
-- fibheaps: iterative fib 20 = 6765
-- ---------------------------------------------------------------------------

-- | @Run() -> int64@: @fib 20 0 1@ tail loop.
-- Locals: @k@ (0), @a@ (1), @b@ (2), @t@ (3), all int64.
fibRunMethod :: CilMethod
fibRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI8 20, IStLoc 0
  , ILdcI8 0, IStLoc 1
  , ILdcI8 1, IStLoc 2
  , ILabel (Label "fib-loop")
  , ILdLoc 0, ILdcI8 0, ICeq, IBrTrue (Label "fib-done")
  , ILdLoc 1, ILdLoc 2, IAdd, IStLoc 3
  , ILdLoc 2, IStLoc 1
  , ILdLoc 3, IStLoc 2
  , ILdLoc 0, ILdcI8 1, ISub, IStLoc 0
  , IBr (Label "fib-loop")
  , ILabel (Label "fib-done")
  , ILdLoc 1, IRet
  ]

fibPrintOracleMethod :: CilMethod
fibPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

fibCode :: String
fibCode = unlines
  [ "run :: Int64"
  , "run = fib 20 0 1"
  , "  where"
  , "    fib :: Int64 -> Int64 -> Int64 -> Int64"
  , "    fib 0 a _ = a"
  , "    fib k a b = fib (k - 1) b (a + b)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

fibProgram :: CilTypeDef
fibProgram = progDef [fibRunMethod, fibPrintOracleMethod]

fibKernel :: RealKernel
fibKernel = mkKernel "fibheaps" fibProgram fibCode "6765\n"

-- ---------------------------------------------------------------------------
-- queens: backtracking 10-queens = 724 over an int[10] board
-- ---------------------------------------------------------------------------

-- | @Safe(c,r,placed) -> int32@: 1 when column @c@ is unattacked in
-- rows @0 .. r-1@ of the explicit board.
safeSite :: CallSite
safeSite = localSite "Safe" TInt32 [TInt32, TInt32, TSzArray TInt32]

-- | @Solve(row,placed) -> int64@: recursive row-by-row counter.
solveSite :: CallSite
solveSite = localSite "Solve" TInt64 [TInt32, TSzArray TInt32]

-- | Locals: @i@ (0), @p@ (1), @q@ (2), all int32.
safeMethod :: CilMethod
safeMethod =
  staticMethod "Safe" TInt32 [("c", TInt32), ("r", TInt32), ("placed", TSzArray TInt32)]
  [ CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  ]
  [ ILdcI4 0, IStLoc 0
  , ILabel (Label "safe-loop")
  , ILdLoc 0, ILdArg 1, IClt, IBrFalse (Label "safe-ok")
  , ILdArg 2, ILdLoc 0, ILdElem ElemI4, IStLoc 1
  , ILdArg 0, ILdLoc 1, ICeq, IBrTrue (Label "safe-bad")
  , ILdArg 0, ILdLoc 1, ISub, IStLoc 2
  , ILdLoc 2, ILdcI4 0, IClt, IBrFalse (Label "safe-diag")
  , ILdLoc 2, INeg, IStLoc 2
  , ILabel (Label "safe-diag")
  , ILdLoc 2, ILdArg 1, ILdLoc 0, ISub, ICeq, IBrTrue (Label "safe-bad")
  , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
  , IBr (Label "safe-loop")
  , ILabel (Label "safe-ok")
  , ILdcI4 1, IRet
  , ILabel (Label "safe-bad")
  , ILdcI4 0, IRet
  ]

-- | Locals: @total@ (0, int64), @c@ (1, int32).
solveMethod :: CilMethod
solveMethod =
  staticMethod "Solve" TInt64 [("row", TInt32), ("placed", TSzArray TInt32)]
  [ CilLocal TInt64 False
  , CilLocal TInt32 False
  ]
  [ ILdArg 0, ILdcI4 10, ICeq, IBrFalse (Label "solve-go")
  , ILdcI8 1, IRet
  , ILabel (Label "solve-go")
  , ILdcI8 0, IStLoc 0
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "solve-loop")
  , ILdLoc 1, ILdcI4 10, IClt, IBrFalse (Label "solve-done")
  , ILdLoc 1, ILdArg 0, ILdArg 1, ICall safeSite, IBrFalse (Label "solve-next")
  , ILdArg 1, ILdArg 0, ILdLoc 1, IStElem ElemI4
  , ILdLoc 0, ILdArg 0, ILdcI4 1, IAdd, ILdArg 1, ICall solveSite, IAdd, IStLoc 0
  , ILabel (Label "solve-next")
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "solve-loop")
  , ILabel (Label "solve-done")
  , ILdLoc 0, IRet
  ]

queensRunMethod :: CilMethod
queensRunMethod = staticMethod "Run" TInt64 [] []
  [ILdcI4 0, ILdcI4 10, INewArr TInt32, ICall solveSite, IRet]

queensPrintOracleMethod :: CilMethod
queensPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

queensCode :: String
queensCode = unlines
  [ "run :: Int64"
  , "run = queens 10"
  , "  where"
  , "    queens :: Int -> Int64"
  , "    queens n = go 0 []"
  , "      where"
  , "        go :: Int -> [Int] -> Int64"
  , "        go r placed"
  , "          | r == n = 1"
  , "          | otherwise = sum [go (r + 1) (c : placed) | c <- [0 .. n - 1], safe c placed]"
  , "        safe :: Int -> [Int] -> Bool"
  , "        safe c placed = and [c /= p && abs (c - p) /= d | (d, p) <- zip [1 ..] placed]"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

queensProgram :: CilTypeDef
queensProgram = progDef [queensRunMethod, queensPrintOracleMethod, safeMethod, solveMethod]

queensKernel :: RealKernel
queensKernel = mkKernel "queens" queensProgram queensCode "724\n"

-- ---------------------------------------------------------------------------
-- primes: trial-division prime count up to 100 = 25
-- ---------------------------------------------------------------------------

-- | @IsPrime(n) -> int32@: trial division with a @sqrt@ upper bound.
primesIsPrimeSite :: CallSite
primesIsPrimeSite = localSite "IsPrime" TInt32 [TInt32]

-- | @System.Math.Sqrt(double) -> double@.
primesSqrtSite :: CallSite
primesSqrtSite = CallSite sysMath "Sqrt" False [] TFloat64 [TFloat64]

-- | Locals: @d@ (0), @lim@ (1), both int32.
primesIsPrimeMethod :: CilMethod
primesIsPrimeMethod = staticMethod "IsPrime" TInt32 [("n", TInt32)]
  [ CilLocal TInt32 False
  , CilLocal TInt32 False
  ]
  [ ILdArg 0, ILdcI4 2, IClt, IBrFalse (Label "prime-ge2")
  , ILdcI4 0, IRet
  , ILabel (Label "prime-ge2")
  , ILdArg 0, ILdcI4 2, ICeq, IBrFalse (Label "prime-n2")
  , ILdcI4 1, IRet
  , ILabel (Label "prime-n2")
  , ILdArg 0, ILdcI4 1, IAnd, ILdcI4 0, ICeq, IBrFalse (Label "prime-odd")
  , ILdcI4 0, IRet
  , ILabel (Label "prime-odd")
  , ILdArg 0, IConv ConvR8, ICall primesSqrtSite, IConv ConvI4, IStLoc 1
  , ILdcI4 3, IStLoc 0
  , ILabel (Label "prime-loop")
  , ILdLoc 0, ILdLoc 1, ICgt, IBrTrue (Label "prime-yes")
  , ILdArg 0, ILdLoc 0, IRem, ILdcI4 0, ICeq, IBrTrue (Label "prime-no")
  , ILdLoc 0, ILdcI4 2, IAdd, IStLoc 0
  , IBr (Label "prime-loop")
  , ILabel (Label "prime-yes")
  , ILdcI4 1, IRet
  , ILabel (Label "prime-no")
  , ILdcI4 0, IRet
  ]

-- | @Run() -> int64@: count @IsPrime i@ for @i = 2 .. 100@.
-- Locals: @i@ (0, int32), @count@ (1, int64).
primesRunMethod :: CilMethod
primesRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt32 False
  , CilLocal TInt64 False
  ]
  [ ILdcI4 2, IStLoc 0
  , ILdcI8 0, IStLoc 1
  , ILabel (Label "primes-loop")
  , ILdLoc 0, ILdcI4 100, ICgt, IBrTrue (Label "primes-done")
  , ILdLoc 0, ICall primesIsPrimeSite, IBrFalse (Label "primes-next")
  , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
  , ILabel (Label "primes-next")
  , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
  , IBr (Label "primes-loop")
  , ILabel (Label "primes-done")
  , ILdLoc 1, IRet
  ]

primesPrintOracleMethod :: CilMethod
primesPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

primesCode :: String
primesCode = unlines
  [ "run :: Int64"
  , "run = fromIntegral (length (filter isPrime [2 .. 100]))"
  , "  where"
  , "    isPrime :: Int -> Bool"
  , "    isPrime n"
  , "      | n < 2 = False"
  , "      | n == 2 = True"
  , "      | even n = False"
  , "      | otherwise = all (\\d -> n `rem` d /= 0) [3, 5 .. isqrt]"
  , "      where"
  , "        isqrt :: Int"
  , "        isqrt = floor (sqrt (fromIntegral n :: Double))"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

primesProgram :: CilTypeDef
primesProgram = progDef [primesRunMethod, primesPrintOracleMethod, primesIsPrimeMethod]

primesKernel :: RealKernel
primesKernel = mkKernel "primes" primesProgram primesCode "25\n"

-- ---------------------------------------------------------------------------
-- wheel-sieve1: odd-only trial-division prime count up to 1000 = 168
-- ---------------------------------------------------------------------------

-- | @IsOddPrime(n) -> int32@: @2@ is prime, evens are not, otherwise
-- trial division by odd @d@ while @d*d <= n@.
wheelIsPrimeSite :: CallSite
wheelIsPrimeSite = localSite "IsOddPrime" TInt32 [TInt32]

-- | Local: @d@ (0, int32).
wheelIsPrimeMethod :: CilMethod
wheelIsPrimeMethod = staticMethod "IsOddPrime" TInt32 [("n", TInt32)]
  [CilLocal TInt32 False]
  [ ILdArg 0, ILdcI4 2, ICeq, IBrFalse (Label "odd-c1")
  , ILdcI4 1, IRet
  , ILabel (Label "odd-c1")
  , ILdArg 0, ILdcI4 1, IAnd, ILdcI4 0, ICeq, IBrFalse (Label "odd-c2")
  , ILdcI4 0, IRet
  , ILabel (Label "odd-c2")
  , ILdcI4 3, IStLoc 0
  , ILabel (Label "odd-loop")
  , ILdLoc 0, ILdLoc 0, IMul, ILdArg 0, ICgt, IBrTrue (Label "odd-yes")
  , ILdArg 0, ILdLoc 0, IRem, ILdcI4 0, ICeq, IBrTrue (Label "odd-no")
  , ILdLoc 0, ILdcI4 2, IAdd, IStLoc 0
  , IBr (Label "odd-loop")
  , ILabel (Label "odd-yes")
  , ILdcI4 1, IRet
  , ILabel (Label "odd-no")
  , ILdcI4 0, IRet
  ]

-- | @Run() -> int64@: count @IsOddPrime i@ for @i = 2 .. 1000@.
-- Locals: @i@ (0, int32), @count@ (1, int64).
wheelRunMethod :: CilMethod
wheelRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt32 False
  , CilLocal TInt64 False
  ]
  [ ILdcI4 2, IStLoc 0
  , ILdcI8 0, IStLoc 1
  , ILabel (Label "wheel-loop")
  , ILdLoc 0, ILdcI4 1000, ICgt, IBrTrue (Label "wheel-done")
  , ILdLoc 0, ICall wheelIsPrimeSite, IBrFalse (Label "wheel-next")
  , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
  , ILabel (Label "wheel-next")
  , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
  , IBr (Label "wheel-loop")
  , ILabel (Label "wheel-done")
  , ILdLoc 1, IRet
  ]

wheelPrintOracleMethod :: CilMethod
wheelPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

wheelCode :: String
wheelCode = unlines
  [ "run :: Int64"
  , "run = fromIntegral (length (filter isPrime [2 .. 1000]))"
  , "  where"
  , "    isPrime :: Int -> Bool"
  , "    isPrime n"
  , "      | n == 2 = True"
  , "      | even n = False"
  , "      | otherwise = go 3"
  , "      where"
  , "        go :: Int -> Bool"
  , "        go d"
  , "          | d * d > n = True"
  , "          | n `rem` d == 0 = False"
  , "          | otherwise = go (d + 2)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

wheelProgram :: CilTypeDef
wheelProgram = progDef [wheelRunMethod, wheelPrintOracleMethod, wheelIsPrimeMethod]

wheelKernel :: RealKernel
wheelKernel = mkKernel "wheel-sieve1" wheelProgram wheelCode "168\n"

-- ---------------------------------------------------------------------------
-- bernoulli: tenth Bernoulli number B10 = 5/66 over exact int64 pairs
-- ---------------------------------------------------------------------------

-- | @Gcd(a,b) -> int64@: Euclid with absolute values.
gcdSite :: CallSite
gcdSite = localSite "Gcd" TInt64 [TInt64, TInt64]

-- | @Choose(n,k) -> int64@: @res *= (n-k+i); res \/= i@, exact at
-- every step.
chooseSite :: CallSite
chooseSite = localSite "Choose" TInt64 [TInt64, TInt64]

-- | @Bern(sel) -> int64@: the full @B0 .. B10@ table over exact
-- @(num,den)@ 'int64' pairs in two @int64[11]@ arrays, normalised by
-- 'Gcd' after every addition; returns the numerator (@sel == 0@) or
-- the denominator of @B10@.
bernSite :: CallSite
bernSite = localSite "Bern" TInt64 [TInt32]

-- | Locals: @aa@ (0), @bb@ (1), @t@ (2), all int64.
gcdMethod :: CilMethod
gcdMethod = staticMethod "Gcd" TInt64 [("a", TInt64), ("b", TInt64)]
  [ CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdArg 0, IStLoc 0
  , ILdLoc 0, ILdcI8 0, IClt, IBrFalse (Label "gcd-aok")
  , ILdLoc 0, INeg, IStLoc 0
  , ILabel (Label "gcd-aok")
  , ILdArg 1, IStLoc 1
  , ILdLoc 1, ILdcI8 0, IClt, IBrFalse (Label "gcd-bok")
  , ILdLoc 1, INeg, IStLoc 1
  , ILabel (Label "gcd-bok")
  , ILabel (Label "gcd-loop")
  , ILdLoc 1, ILdcI8 0, ICeq, IBrTrue (Label "gcd-done")
  , ILdLoc 0, ILdLoc 1, IRem, IStLoc 2
  , ILdLoc 1, IStLoc 0
  , ILdLoc 2, IStLoc 1
  , IBr (Label "gcd-loop")
  , ILabel (Label "gcd-done")
  , ILdLoc 0, IRet
  ]

-- | Locals: @res@ (0), @i@ (1), both int64.
chooseMethod :: CilMethod
chooseMethod = staticMethod "Choose" TInt64 [("n", TInt64), ("k", TInt64)]
  [ CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI8 1, IStLoc 0
  , ILdcI8 1, IStLoc 1
  , ILabel (Label "choose-loop")
  , ILdLoc 1, ILdArg 1, ICgt, IBrTrue (Label "choose-done")
  , ILdLoc 0, ILdArg 0, ILdArg 1, ISub, ILdLoc 1, IAdd, IMul
  , ILdLoc 1, IDiv, IStLoc 0
  , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
  , IBr (Label "choose-loop")
  , ILabel (Label "choose-done")
  , ILdLoc 0, IRet
  ]

-- | Locals: @numArr@ (0), @denArr@ (1) int64 arrays; @m@ (2), @k@ (3)
-- int32; @sNum@ (4), @sDen@ (5), @tNum@ (6), @tDen@ (7), @c@ (8),
-- @g@ (9), @n@ (10), @d@ (11) int64.
bernMethod :: CilMethod
bernMethod = staticMethod "Bern" TInt64 [("sel", TInt32)]
  [ CilLocal (TSzArray TInt64) False
  , CilLocal (TSzArray TInt64) False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI4 11, INewArr TInt64, IStLoc 0
  , ILdcI4 11, INewArr TInt64, IStLoc 1
  , ILdLoc 0, ILdcI4 0, ILdcI8 1, IStElem ElemI8
  , ILdLoc 1, ILdcI4 0, ILdcI8 1, IStElem ElemI8
  , ILdcI4 1, IStLoc 2
  , ILabel (Label "bern-mloop")
  , ILdLoc 2, ILdcI4 10, ICgt, IBrTrue (Label "bern-mdone")
  , ILdcI8 0, IStLoc 4
  , ILdcI8 1, IStLoc 5
  , ILdcI4 0, IStLoc 3
  , ILabel (Label "bern-kloop")
  , ILdLoc 3, ILdLoc 2, IClt, IBrFalse (Label "bern-kdone")
  , ILdLoc 2, IConv ConvI8, ILdcI8 1, IAdd, ILdLoc 3, IConv ConvI8
  , ICall chooseSite, IStLoc 8
  , ILdLoc 8, ILdLoc 0, ILdLoc 3, ILdElem ElemI8, IMul, IStLoc 6
  , ILdLoc 1, ILdLoc 3, ILdElem ElemI8, IStLoc 7
  , ILdLoc 4, ILdLoc 7, IMul, ILdLoc 6, ILdLoc 5, IMul, IAdd, IStLoc 4
  , ILdLoc 5, ILdLoc 7, IMul, IStLoc 5
  , ILdLoc 4, ILdLoc 5, ICall gcdSite, IStLoc 9
  , ILdLoc 4, ILdLoc 9, IDiv, IStLoc 4
  , ILdLoc 5, ILdLoc 9, IDiv, IStLoc 5
  , ILdLoc 5, ILdcI8 0, IClt, IBrFalse (Label "bern-spos")
  , ILdLoc 4, INeg, IStLoc 4
  , ILdLoc 5, INeg, IStLoc 5
  , ILabel (Label "bern-spos")
  , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
  , IBr (Label "bern-kloop")
  , ILabel (Label "bern-kdone")
  , ILdLoc 4, INeg, IStLoc 10
  , ILdLoc 5, ILdLoc 2, IConv ConvI8, ILdcI8 1, IAdd, IMul, IStLoc 11
  , ILdLoc 10, ILdLoc 11, ICall gcdSite, IStLoc 9
  , ILdLoc 10, ILdLoc 9, IDiv, IStLoc 10
  , ILdLoc 11, ILdLoc 9, IDiv, IStLoc 11
  , ILdLoc 11, ILdcI8 0, IClt, IBrFalse (Label "bern-bpos")
  , ILdLoc 10, INeg, IStLoc 10
  , ILdLoc 11, INeg, IStLoc 11
  , ILabel (Label "bern-bpos")
  , ILdLoc 0, ILdLoc 2, ILdLoc 10, IStElem ElemI8
  , ILdLoc 1, ILdLoc 2, ILdLoc 11, IStElem ElemI8
  , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
  , IBr (Label "bern-mloop")
  , ILabel (Label "bern-mdone")
  , ILdArg 0, ILdcI4 0, ICeq, IBrFalse (Label "bern-den")
  , ILdLoc 0, ILdcI4 10, ILdElem ElemI8, IRet
  , ILabel (Label "bern-den")
  , ILdLoc 1, ILdcI4 10, ILdElem ElemI8, IRet
  ]

bernRunMethod :: CilMethod
bernRunMethod = staticMethod "Run" TInt64 [] []
  [ILdcI4 0, ICall bernSite, IRet]

bernPrintOracleMethod :: CilMethod
bernPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ ILdcI4 0, ICall bernSite, ICall writeI64Site
  , ILdcI4 1, ICall bernSite, ICall writeI64Site
  , IRet
  ]

bernCode :: String
bernCode = unlines
  [ "run :: Int64"
  , "run = fst (bs !! 10)"
  , "  where"
  , "    bs :: [(Int64, Int64)]"
  , "    bs = [bern m | m <- [0 .. 10]]"
  , "    bern :: Int -> (Int64, Int64)"
  , "    bern 0 = (1, 1)"
  , "    bern m = norm (-sn) (sd * fromIntegral (m + 1))"
  , "      where"
  , "        (sn, sd) = foldl' add (0, 1) [term k | k <- [0 .. m - 1]]"
  , "        term :: Int -> (Int64, Int64)"
  , "        term k = norm (choose (m + 1) k * bn) bd"
  , "          where"
  , "            (bn, bd) = bs !! k"
  , "        add :: (Int64, Int64) -> (Int64, Int64) -> (Int64, Int64)"
  , "        add (a, b) (c, d) = norm (a * d + c * b) (b * d)"
  , "    choose :: Int -> Int -> Int64"
  , "    choose n k ="
  , "      product [fromIntegral (n - k + 1) .. fromIntegral n] `div` product [1 .. fromIntegral k]"
  , "    norm :: Int64 -> Int64 -> (Int64, Int64)"
  , "    norm n d ="
  , "      let g = gcd n d"
  , "          n' = n `div` g"
  , "          d' = d `div` g"
  , "      in if d' < 0 then (-n', -d') else (n', d')"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print num >> print den"
  , "  where"
  , "    (num, den) = bs !! 10"
  , "    bs :: [(Int64, Int64)]"
  , "    bs = [bern m | m <- [0 .. 10]]"
  , "    bern :: Int -> (Int64, Int64)"
  , "    bern 0 = (1, 1)"
  , "    bern m = norm (-sn) (sd * fromIntegral (m + 1))"
  , "      where"
  , "        (sn, sd) = foldl' add (0, 1) [term k | k <- [0 .. m - 1]]"
  , "        term :: Int -> (Int64, Int64)"
  , "        term k = norm (choose (m + 1) k * bn) bd"
  , "          where"
  , "            (bn, bd) = bs !! k"
  , "        add :: (Int64, Int64) -> (Int64, Int64) -> (Int64, Int64)"
  , "        add (a, b) (c, d) = norm (a * d + c * b) (b * d)"
  , "    choose :: Int -> Int -> Int64"
  , "    choose n k ="
  , "      product [fromIntegral (n - k + 1) .. fromIntegral n] `div` product [1 .. fromIntegral k]"
  , "    norm :: Int64 -> Int64 -> (Int64, Int64)"
  , "    norm n d ="
  , "      let g = gcd n d"
  , "          n' = n `div` g"
  , "          d' = d `div` g"
  , "      in if d' < 0 then (-n', -d') else (n', d')"
  ]

bernProgram :: CilTypeDef
bernProgram = progDef [bernRunMethod, bernPrintOracleMethod, gcdMethod, chooseMethod, bernMethod]

bernKernel :: RealKernel
bernKernel = mkKernel "bernoulli" bernProgram bernCode "5\n66\n"

-- ---------------------------------------------------------------------------
-- digits-of-e1: floor(1e9 * sum_{k=0}^{25} 1/k!) = 2718281828 over exact
-- u32-limb BigNat arrays (add, mul-small, schoolbook div)
-- ---------------------------------------------------------------------------

-- | @MulSmall(a,n,s) -> void@: @a[0..n-1] *= s@ with a @u64@
-- carry; the top carry is dropped (callers size @n = 8@ so the true
-- product always fits).
mulSmallSite :: CallSite
mulSmallSite = localSite "MulSmall" TVoid [TSzArray TInt32, TInt32, TInt32]

-- | @AddTo(d,s,n) -> void@: @d[0..n-1] += s[0..n-1]@ with a @u64@
-- carry; the top carry is dropped (same sizing argument).
addToSite :: CallSite
addToSite = localSite "AddTo" TVoid [TSzArray TInt32, TSzArray TInt32, TInt32]

-- | @TrimLen(a,mx) -> int32@: length of @a@ ignoring leading zero
-- limbs below @mx@.
trimLenSite :: CallSite
trimLenSite = localSite "TrimLen" TInt32 [TSzArray TInt32, TInt32]

-- | @DivSchool(q,u,m,v,n) -> void@: schoolbook long division of the
-- @m@-limb @u@ by the @n@-limb @v@ (@n >= 1@, @m >= n@), writing the
-- @m-n+1@-limb quotient into @q@. Trial quotients use @u64@
-- intermediates. The divisor must be normalised (@V[n-1] >= 2^31@,
-- via 'NormShift'\/'ShlLimbs'); an overestimated quotient then triggers
-- a bounded add-back correction loop (at most two passes for
-- normalised input, capped at eight).
divSchoolSite :: CallSite
divSchoolSite =
  localSite "DivSchool" TVoid [TSzArray TInt32, TSzArray TInt32, TInt32, TSzArray TInt32, TInt32]

-- | @NormShift(v,n) -> int32@: the left-shift count @s@ taking the top
-- divisor limb @V[n-1]@ to @>= 2^31@ (Knuth D1 normalisation).
normShiftSite :: CallSite
normShiftSite = localSite "NormShift" TInt32 [TSzArray TInt32, TInt32]

-- | @ShlLimbs(a,len,s) -> void@: shift @a[0..len-1]@ left by @s@ bits
-- (@s == 0@ is a no-op); the shifted-out top bits are dropped
-- (callers keep a spare limb).
shlLimbsSite :: CallSite
shlLimbsSite = localSite "ShlLimbs" TVoid [TSzArray TInt32, TInt32, TInt32]

-- | Locals: @i@ (0, int32), @carry@ (1, int64), @p@ (2, int64).
mulSmallMethod :: CilMethod
mulSmallMethod =
  staticMethod "MulSmall" TVoid [("a", TSzArray TInt32), ("n", TInt32), ("s", TInt32)]
  [ CilLocal TInt32 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI4 0, IStLoc 0
  , ILdcI8 0, IStLoc 1
  , ILabel (Label "mul-loop")
  , ILdLoc 0, ILdArg 1, IClt, IBrFalse (Label "mul-done")
  , ILdArg 0, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
  , ILdArg 2, IConv ConvU8, IMul, ILdLoc 1, IAdd, IStLoc 2
  , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
  , ILdLoc 2, ILdcI8 4294967296, IDivUn, IStLoc 1
  , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
  , IBr (Label "mul-loop")
  , ILabel (Label "mul-done")
  , IRet
  ]

-- | Locals: @i@ (0, int32), @carry@ (1, int64), @t@ (2, int64).
addToMethod :: CilMethod
addToMethod =
  staticMethod "AddTo" TVoid
    [("d", TSzArray TInt32), ("s", TSzArray TInt32), ("n", TInt32)]
  [ CilLocal TInt32 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI4 0, IStLoc 0
  , ILdcI8 0, IStLoc 1
  , ILabel (Label "add-loop")
  , ILdLoc 0, ILdArg 2, IClt, IBrFalse (Label "add-done")
  , ILdArg 0, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
  , ILdArg 1, ILdLoc 0, ILdElem ElemU4, IConv ConvU8
  , IAdd, ILdLoc 1, IAdd, IStLoc 2
  , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
  , ILdLoc 2, ILdcI8 4294967296, IDivUn, IStLoc 1
  , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
  , IBr (Label "add-loop")
  , ILabel (Label "add-done")
  , IRet
  ]

-- | Local: @len@ (0, int32).
trimLenMethod :: CilMethod
trimLenMethod =
  staticMethod "TrimLen" TInt32 [("a", TSzArray TInt32), ("mx", TInt32)]
  [CilLocal TInt32 False]
  [ ILdArg 1, IStLoc 0
  , ILabel (Label "trim-loop")
  , ILdLoc 0, ILdcI4 0, ICgt, IBrFalse (Label "trim-done")
  , ILdArg 0, ILdLoc 0, ILdcI4 1, ISub, ILdElem ElemI4
  , ILdcI4 0, ICeq, IBrFalse (Label "trim-done")
  , ILdLoc 0, ILdcI4 1, ISub, IStLoc 0
  , IBr (Label "trim-loop")
  , ILabel (Label "trim-done")
  , ILdLoc 0, IRet
  ]

-- | @NormShift(v,n) -> int32@: doubling loop on the top limb.
-- Locals: @s@ (0, int32), @t@ (1, int64).
normShiftMethod :: CilMethod
normShiftMethod =
  staticMethod "NormShift" TInt32 [("v", TSzArray TInt32), ("n", TInt32)]
  [ CilLocal TInt32 False
  , CilLocal TInt64 False
  ]
  [ ILdcI4 0, IStLoc 0
  , ILdArg 0, ILdArg 1, ILdcI4 1, ISub, ILdElem ElemU4, IConv ConvU8, IStLoc 1
  , ILabel (Label "nshift-loop")
  , ILdLoc 1, ILdcI8 2147483648, IClt, IBrFalse (Label "nshift-done")
  , ILdLoc 1, ILdLoc 1, IAdd, IStLoc 1
  , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
  , IBr (Label "nshift-loop")
  , ILabel (Label "nshift-done")
  , ILdLoc 0, IRet
  ]

-- | Locals: @i@ (0, int32), @carry@ (1, int64), @val@ (2, int64).
shlLimbsMethod :: CilMethod
shlLimbsMethod =
  staticMethod "ShlLimbs" TVoid [("a", TSzArray TInt32), ("len", TInt32), ("s", TInt32)]
  [ CilLocal TInt32 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdArg 2, ILdcI4 0, ICeq, IBrTrue (Label "shl-done")
  , ILdcI8 0, IStLoc 1
  , ILdcI4 0, IStLoc 0
  , ILabel (Label "shl-loop")
  , ILdLoc 0, ILdArg 1, IClt, IBrFalse (Label "shl-done")
  , ILdArg 0, ILdLoc 0, ILdElem ElemU4, IConv ConvU8, ILdArg 2, IShl
  , ILdLoc 1, IOr, IStLoc 2
  , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
  , ILdLoc 2, ILdcI4 32, IShrUn, IStLoc 1
  , ILdLoc 0, ILdcI4 1, IAdd, IStLoc 0
  , IBr (Label "shl-loop")
  , ILabel (Label "shl-done")
  , IRet
  ]

-- | Locals: @j@ (0, int32), @i@ (1, int32), @qhat@ (2, int64),
-- @num@ (3, int64), @p@ (4, int64), @carry@ (5, int64),
-- @borrow@ (6, int64), @sub@ (7, int64), @u@ (8, int64),
-- @carry2@ (9, int64), @iter@ (10, int32).
divSchoolMethod :: CilMethod
divSchoolMethod =
  staticMethod "DivSchool" TVoid
    [ ("q", TSzArray TInt32)
    , ("u", TSzArray TInt32)
    , ("m", TInt32)
    , ("v", TSzArray TInt32)
    , ("n", TInt32)
    ]
  [ CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt32 False
  ]
  [ ILdArg 2, ILdArg 4, ISub, IStLoc 0
  , ILabel (Label "div-j")
  , ILdLoc 0, ILdcI4 0, IClt, IBrTrue (Label "div-done")
  -- num = U[j+n]*B + U[j+n-1]
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdElem ElemU4, IConv ConvU8
  , ILdcI8 4294967296, IMul
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdcI4 1, ISub
  , ILdElem ElemU4, IConv ConvU8, IAdd, IStLoc 3
  -- qhat = num / V[n-1], capped at B-1
  , ILdLoc 3, ILdArg 3, ILdArg 4, ILdcI4 1, ISub
  , ILdElem ElemU4, IConv ConvU8, IDivUn, IStLoc 2
  , ILdLoc 2, ILdcI8 4294967296, ICltUn, IBrTrue (Label "div-nocap")
  , ILdcI8 4294967295, IStLoc 2
  , ILabel (Label "div-nocap")
  -- multiply-subtract U[j..j+n] -= qhat * V
  , ILdcI8 0, IStLoc 5
  , ILdcI8 0, IStLoc 6
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "div-mulloop")
  , ILdLoc 1, ILdArg 4, IClt, IBrFalse (Label "div-muldone")
  , ILdLoc 2, ILdArg 3, ILdLoc 1, ILdElem ElemU4, IConv ConvU8
  , IMul, ILdLoc 5, IAdd, IStLoc 4
  , ILdLoc 4, ILdcI8 4294967296, IDivUn, IStLoc 5
  , ILdLoc 4, IConv ConvU4, IConv ConvU8, ILdLoc 6, IAdd, IStLoc 7
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd, ILdElem ElemU4, IConv ConvU8, IStLoc 8
  , ILdLoc 8, ILdLoc 7, ICltUn, IConv ConvI8, IStLoc 6
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd
  , ILdLoc 8, ILdLoc 7, ISub, IConv ConvU4, IStElem ElemI4
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "div-mulloop")
  , ILabel (Label "div-muldone")
  -- top limb: U[j+n] -= carry + borrow
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdElem ElemU4, IConv ConvU8, IStLoc 8
  , ILdLoc 5, ILdLoc 6, IAdd, IStLoc 7
  , ILdLoc 8, ILdLoc 7, ICltUn, IConv ConvI8, IStLoc 6
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd
  , ILdLoc 8, ILdLoc 7, ISub, IConv ConvU4, IStElem ElemI4
  -- correct an overestimated quotient: while borrow holds, decrement
  -- qhat and add V back; fixed as soon as the top limb no longer
  -- underflows (bounded: at most two passes for normalised input).
  , ILdcI4 0, IStLoc 10
  , ILabel (Label "div-corr")
  , ILdLoc 6, ILdcI8 0, ICeq, IBrTrue (Label "div-noadd")
  , ILdLoc 10, ILdcI4 8, ICgt, IBrTrue (Label "div-noadd")
  , ILdLoc 10, ILdcI4 1, IAdd, IStLoc 10
  , ILdLoc 2, ILdcI8 1, ISub, IStLoc 2
  , ILdcI8 0, IStLoc 9
  , ILdcI4 0, IStLoc 1
  , ILabel (Label "div-addloop")
  , ILdLoc 1, ILdArg 4, IClt, IBrFalse (Label "div-adddone")
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd, ILdElem ElemU4, IConv ConvU8
  , ILdArg 3, ILdLoc 1, ILdElem ElemU4, IConv ConvU8
  , IAdd, ILdLoc 9, IAdd, IStLoc 4
  , ILdLoc 4, ILdcI8 4294967296, IDivUn, IStLoc 9
  , ILdArg 1, ILdLoc 0, ILdLoc 1, IAdd
  , ILdLoc 4, IConv ConvU4, IStElem ElemI4
  , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
  , IBr (Label "div-addloop")
  , ILabel (Label "div-adddone")
  -- t = U[j+n] + carry2; U[j+n] = low32 t; borrow = (t < B)
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd, ILdElem ElemU4, IConv ConvU8, IStLoc 8
  , ILdLoc 8, ILdLoc 9, IAdd, IStLoc 7
  , ILdArg 1, ILdLoc 0, ILdArg 4, IAdd
  , ILdLoc 7, IConv ConvU4, IStElem ElemI4
  , ILdLoc 7, ILdcI8 4294967296, ICltUn, IConv ConvI8, IStLoc 6
  , IBr (Label "div-corr")
  , ILabel (Label "div-noadd")
  -- Q[j] = low 32 bits of qhat; next j
  , ILdArg 0, ILdLoc 0, ILdLoc 2, IConv ConvU4, IStElem ElemI4
  , ILdLoc 0, ILdcI4 1, ISub, IStLoc 0
  , IBr (Label "div-j")
  , ILabel (Label "div-done")
  , IRet
  ]

-- | @Run() -> int64@: @S = sum_{k=0}^{25} 25!/k!@ via repeated
-- mul-small, @T = S * 10^9@, both normalised by the same shift, then
-- the schoolbook @T div 25!@ quotient limb 0.
-- Locals: @s@ (0), @t@ (1), @f@ (2), @q@ (3) int32 arrays;
-- @k@ (4), @r@ (5) int32; @m@ (6), @n@ (7), @ns@ (8) int32.
digitsRunMethod :: CilMethod
digitsRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal (TSzArray TInt32) False
  , CilLocal (TSzArray TInt32) False
  , CilLocal (TSzArray TInt32) False
  , CilLocal (TSzArray TInt32) False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  , CilLocal TInt32 False
  ]
  [ ILdcI4 8, INewArr TInt32, IStLoc 0
  , ILdcI4 8, INewArr TInt32, IStLoc 2
  , ILdcI4 8, INewArr TInt32, IStLoc 3
  , ILdLoc 2, ILdcI4 0, ILdcI4 1, IStElem ElemI4
  , ILdcI4 2, IStLoc 5
  , ILabel (Label "digits-floop")
  , ILdLoc 5, ILdcI4 25, ICgt, IBrTrue (Label "digits-fdone")
  , ILdLoc 2, ILdcI4 8, ILdLoc 5, ICall mulSmallSite
  , ILdLoc 5, ILdcI4 1, IAdd, IStLoc 5
  , IBr (Label "digits-floop")
  , ILabel (Label "digits-fdone")
  , ILdcI4 25, IStLoc 4
  , ILabel (Label "digits-kloop")
  , ILdLoc 4, ILdcI4 0, IClt, IBrTrue (Label "digits-kdone")
  , ILdcI4 8, INewArr TInt32, IStLoc 1
  , ILdLoc 1, ILdcI4 0, ILdcI4 1, IStElem ElemI4
  , ILdLoc 4, ILdcI4 1, IAdd, IStLoc 5
  , ILabel (Label "digits-mloop")
  , ILdLoc 5, ILdcI4 25, ICgt, IBrTrue (Label "digits-mdone")
  , ILdLoc 1, ILdcI4 8, ILdLoc 5, ICall mulSmallSite
  , ILdLoc 5, ILdcI4 1, IAdd, IStLoc 5
  , IBr (Label "digits-mloop")
  , ILabel (Label "digits-mdone")
  , ILdLoc 0, ILdLoc 1, ILdcI4 8, ICall addToSite
  , ILdLoc 4, ILdcI4 1, ISub, IStLoc 4
  , IBr (Label "digits-kloop")
  , ILabel (Label "digits-kdone")
  , ILdcI4 8, INewArr TInt32, IStLoc 1
  , ILdcI4 0, IStLoc 5
  , ILabel (Label "digits-cloop")
  , ILdLoc 5, ILdcI4 8, IClt, IBrFalse (Label "digits-cdone")
  , ILdLoc 1, ILdLoc 5, ILdLoc 0, ILdLoc 5, ILdElem ElemI4, IStElem ElemI4
  , ILdLoc 5, ILdcI4 1, IAdd, IStLoc 5
  , IBr (Label "digits-cloop")
  , ILabel (Label "digits-cdone")
  , ILdLoc 1, ILdcI4 8, ILdcI4 1000000000, ICall mulSmallSite
  , ILdLoc 1, ILdcI4 8, ICall trimLenSite, IStLoc 6
  , ILdLoc 2, ILdcI4 8, ICall trimLenSite, IStLoc 7
  , ILdLoc 2, ILdLoc 7, ICall normShiftSite, IStLoc 8
  , ILdLoc 2, ILdLoc 7, ILdLoc 8, ICall shlLimbsSite
  , ILdLoc 1, ILdLoc 6, ILdcI4 1, IAdd, ILdLoc 8, ICall shlLimbsSite
  , ILdLoc 3, ILdLoc 1, ILdLoc 6, ILdLoc 2, ILdLoc 7, ICall divSchoolSite
  , ILdLoc 3, ILdcI4 0, ILdElem ElemU4, IConv ConvU8, IRet
  ]

digitsPrintOracleMethod :: CilMethod
digitsPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

digitsCode :: String
digitsCode = unlines
  [ "run :: Int64"
  , "run = fromIntegral (q ! 0)"
  , "  where"
  , "    nl :: Int"
  , "    nl = 8"
  , "    base :: Word64"
  , "    base = 4294967296"
  , "    fromLimbs :: [Word32] -> Array Int Word32"
  , "    fromLimbs xs = listArray (0, nl - 1) (take nl (xs ++ repeat 0))"
  , "    mulSmall :: Array Int Word32 -> Word32 -> Array Int Word32"
  , "    mulSmall a s = listArray (0, nl - 1) (go 0 0)"
  , "      where"
  , "        go :: Int -> Word64 -> [Word32]"
  , "        go i c"
  , "          | i >= nl = []"
  , "          | otherwise ="
  , "              let p = fromIntegral (a ! i) * fromIntegral s + c"
  , "              in fromIntegral p : go (i + 1) (p `div` base)"
  , "    addArr :: Array Int Word32 -> Array Int Word32 -> Array Int Word32"
  , "    addArr a b = listArray (0, nl - 1) (go 0 0)"
  , "      where"
  , "        go :: Int -> Word64 -> [Word32]"
  , "        go i c"
  , "          | i >= nl = []"
  , "          | otherwise ="
  , "              let s = fromIntegral (a ! i) + fromIntegral (b ! i) + c"
  , "              in fromIntegral s : go (i + 1) (s `div` base)"
  , "    trimLen :: Array Int Word32 -> Int"
  , "    trimLen a = go nl"
  , "      where"
  , "        go :: Int -> Int"
  , "        go l"
  , "          | l <= 0 = 0"
  , "          | a ! (l - 1) /= 0 = l"
  , "          | otherwise = go (l - 1)"
  , "    normShift :: Array Int Word32 -> Int -> Int"
  , "    normShift v n = go 0 (fromIntegral (v ! (n - 1)))"
  , "      where"
  , "        go :: Int -> Word64 -> Int"
  , "        go s t"
  , "          | t >= 2147483648 = s"
  , "          | otherwise = go (s + 1) (t + t)"
  , "    shlLimbs :: Array Int Word32 -> Int -> Int -> Array Int Word32"
  , "    shlLimbs a len s"
  , "      | s == 0 = a"
  , "      | otherwise = a // zip [0 .. len - 1] (go 0 0)"
  , "      where"
  , "        go :: Int -> Word64 -> [Word32]"
  , "        go i c"
  , "          | i >= len = []"
  , "          | otherwise ="
  , "              let w = (fromIntegral (a ! i) `shiftL` s) .|. c"
  , "              in fromIntegral w : go (i + 1) (w `shiftR` 32)"
  , "    divSchool :: Array Int Word32 -> Int -> Array Int Word32 -> Int -> Array Int Word32"
  , "    divSchool u0 m v0 n = go (m - n) u0 (fromLimbs [])"
  , "      where"
  , "        go :: Int -> Array Int Word32 -> Array Int Word32 -> Array Int Word32"
  , "        go j u q"
  , "          | j < 0 = q"
  , "          | otherwise = go (j - 1) u2 (q // [(j, fromIntegral qh2)])"
  , "          where"
  , "            num :: Word64"
  , "            num = fromIntegral (u ! (j + n)) * base + fromIntegral (u ! (j + n - 1))"
  , "            vn1 :: Word64"
  , "            vn1 = fromIntegral (v0 ! (n - 1))"
  , "            qh0 :: Word64"
  , "            qh0 = num `div` vn1"
  , "            qh1 :: Word64"
  , "            qh1 = if qh0 >= base then base - 1 else qh0"
  , "            (u1, carry1, borr1) = mulSub u qh1 j 0 0 0"
  , "            topU :: Word64"
  , "            topU = fromIntegral (u1 ! (j + n))"
  , "            topSub :: Word64"
  , "            topSub = carry1 + borr1"
  , "            uT :: Array Int Word32"
  , "            uT = u1 // [(j + n, fromIntegral (topU - topSub))]"
  , "            (u2, qh2) = fix qh1 uT (if topU < topSub then 1 else 0) 0"
  , "            fix :: Word64 -> Array Int Word32 -> Word64 -> Int"
  , "               -> (Array Int Word32, Word64)"
  , "            fix qh u b it"
  , "              | b == 0 = (u, qh)"
  , "              | it >= 8 = (u, qh)"
  , "              | otherwise = fix (qh - 1) u' b' (it + 1)"
  , "              where"
  , "                (u', fx) = addBack1 u"
  , "                b' :: Word64"
  , "                b' = if fx then 0 else 1"
  , "            addBack1 :: Array Int Word32 -> (Array Int Word32, Bool)"
  , "            addBack1 u = (u' // [(j + n, fromIntegral t)], t >= base)"
  , "              where"
  , "                (u', c) = addLoop u 0 0"
  , "                topOld :: Word64"
  , "                topOld = fromIntegral (u' ! (j + n))"
  , "                t :: Word64"
  , "                t = topOld + c"
  , "            addLoop :: Array Int Word32 -> Int -> Word64 -> (Array Int Word32, Word64)"
  , "            addLoop u i carry"
  , "              | i >= n = (u, carry)"
  , "              | otherwise = addLoop (u // [(j + i, fromIntegral s)]) (i + 1) (s `div` base)"
  , "              where"
  , "                s :: Word64"
  , "                s = fromIntegral (u ! (j + i)) + fromIntegral (v0 ! i) + carry"
  , "        mulSub :: Array Int Word32 -> Word64 -> Int -> Int -> Word64 -> Word64"
  , "               -> (Array Int Word32, Word64, Word64)"
  , "        mulSub u qh j i carry borr"
  , "          | i >= n = (u, carry, borr)"
  , "          | otherwise = mulSub (u // [(j + i, fromIntegral (uj - sub))]) qh j (i + 1) carry' borr'"
  , "          where"
  , "            p :: Word64"
  , "            p = qh * fromIntegral (v0 ! i) + carry"
  , "            carry' :: Word64"
  , "            carry' = p `div` base"
  , "            sub :: Word64"
  , "            sub = (p `mod` base) + borr"
  , "            uj :: Word64"
  , "            uj = fromIntegral (u ! (j + i))"
  , "            borr' :: Word64"
  , "            borr' = if uj < sub then 1 else 0"
  , "    fact25 :: Array Int Word32"
  , "    fact25 = foldl' mulSmall (fromLimbs [1]) (map fromIntegral [2 .. 25])"
  , "    bigS :: Array Int Word32"
  , "    bigS = foldl' addArr (fromLimbs []) [term k | k <- [25, 24 .. 0]]"
  , "      where"
  , "        term :: Int -> Array Int Word32"
  , "        term k = foldl' mulSmall (fromLimbs [1]) (map fromIntegral [k + 1 .. 25])"
  , "    bigT :: Array Int Word32"
  , "    bigT = mulSmall bigS 1000000000"
  , "    scl :: Int"
  , "    scl = normShift fact25 (trimLen fact25)"
  , "    fact25s :: Array Int Word32"
  , "    fact25s = shlLimbs fact25 (trimLen fact25) scl"
  , "    bigTs :: Array Int Word32"
  , "    bigTs = shlLimbs bigT (trimLen bigT + 1) scl"
  , "    q :: Array Int Word32"
  , "    q = divSchool bigTs (trimLen bigT) fact25s (trimLen fact25)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

digitsProgram :: CilTypeDef
digitsProgram =
  progDef
    [ digitsRunMethod
    , digitsPrintOracleMethod
    , mulSmallMethod
    , addToMethod
    , trimLenMethod
    , normShiftMethod
    , shlLimbsMethod
    , divSchoolMethod
    ]

digitsKernel :: RealKernel
digitsKernel = mkKernel "digits-of-e1" digitsProgram digitsCode "2718281828\n"

-- ---------------------------------------------------------------------------
-- integrate: 1000-step left Riemann sum of x^2 = 332833500
-- ---------------------------------------------------------------------------

-- | @Run() -> int64@: @acc += i*i@ for @i = 0 .. 999@.
-- Locals: @acc@ (0), @i@ (1), both int64.
integrateRunMethod :: CilMethod
integrateRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI8 0, IStLoc 0
  , ILdcI8 0, IStLoc 1
  , ILabel (Label "int-loop")
  , ILdLoc 1, ILdcI8 1000, IClt, IBrFalse (Label "int-done")
  , ILdLoc 0, ILdLoc 1, ILdLoc 1, IMul, IAdd, IStLoc 0
  , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
  , IBr (Label "int-loop")
  , ILabel (Label "int-done")
  , ILdLoc 0, IRet
  ]

integratePrintOracleMethod :: CilMethod
integratePrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

integrateCode :: String
integrateCode = unlines
  [ "run :: Int64"
  , "run = total 0 0"
  , "  where"
  , "    total :: Int64 -> Int64 -> Int64"
  , "    total acc i"
  , "      | i >= 1000 = acc"
  , "      | otherwise = total (acc + i * i) (i + 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

integrateProgram :: CilTypeDef
integrateProgram = progDef [integrateRunMethod, integratePrintOracleMethod]

integrateKernel :: RealKernel
integrateKernel = mkKernel "integrate" integrateProgram integrateCode "332833500\n"

-- ---------------------------------------------------------------------------
-- rfib: naive double recursion, rfib 30 = 832040
-- ---------------------------------------------------------------------------

-- | @Rfib(n) -> int64@: naive tree recursion.
rfibSite :: CallSite
rfibSite = localSite "Rfib" TInt64 [TInt64]

rfibMethod :: CilMethod
rfibMethod = staticMethod "Rfib" TInt64 [("n", TInt64)] []
  [ ILdArg 0, ILdcI8 2, IClt, IBrFalse (Label "rfib-rec")
  , ILdArg 0, IRet
  , ILabel (Label "rfib-rec")
  , ILdArg 0, ILdcI8 1, ISub, ICall rfibSite
  , ILdArg 0, ILdcI8 2, ISub, ICall rfibSite
  , IAdd, IRet
  ]

rfibRunMethod :: CilMethod
rfibRunMethod = staticMethod "Run" TInt64 [] []
  [ILdcI8 30, ICall rfibSite, IRet]

rfibPrintOracleMethod :: CilMethod
rfibPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

rfibCode :: String
rfibCode = unlines
  [ "run :: Int64"
  , "run = rfib 30"
  , "  where"
  , "    rfib :: Int64 -> Int64"
  , "    rfib n"
  , "      | n < 2 = n"
  , "      | otherwise = rfib (n - 1) + rfib (n - 2)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

rfibProgram :: CilTypeDef
rfibProgram = progDef [rfibRunMethod, rfibPrintOracleMethod, rfibMethod]

rfibKernel :: RealKernel
rfibKernel = mkKernel "rfib" rfibProgram rfibCode "832040\n"

-- ---------------------------------------------------------------------------
-- exp3_8: counted power loop 3^8 = 6561
-- ---------------------------------------------------------------------------

-- | @Power(b,e) -> int64@: counted multiply loop.
powerSite :: CallSite
powerSite = localSite "Power" TInt64 [TInt64, TInt64]

-- | Locals: @res@ (0), @i@ (1), both int64.
powerMethod :: CilMethod
powerMethod = staticMethod "Power" TInt64 [("b", TInt64), ("e", TInt64)]
  [ CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI8 1, IStLoc 0
  , ILdcI8 0, IStLoc 1
  , ILabel (Label "pow-loop")
  , ILdLoc 1, ILdArg 1, IClt, IBrFalse (Label "pow-done")
  , ILdLoc 0, ILdArg 0, IMul, IStLoc 0
  , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
  , IBr (Label "pow-loop")
  , ILabel (Label "pow-done")
  , ILdLoc 0, IRet
  ]

expRunMethod :: CilMethod
expRunMethod = staticMethod "Run" TInt64 [] []
  [ILdcI8 3, ILdcI8 8, ICall powerSite, IRet]

expPrintOracleMethod :: CilMethod
expPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

expCode :: String
expCode = unlines
  [ "run :: Int64"
  , "run = power 3 8"
  , "  where"
  , "    power :: Int64 -> Int64 -> Int64"
  , "    power _ 0 = 1"
  , "    power b e = b * power b (e - 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

expProgram :: CilTypeDef
expProgram = progDef [expRunMethod, expPrintOracleMethod, powerMethod]

expKernel :: RealKernel
expKernel = mkKernel "exp3_8" expProgram expCode "6561\n"

-- ---------------------------------------------------------------------------
-- ackermann: Ackermann ack 3 4 = 125
-- ---------------------------------------------------------------------------

-- | @Ack(m,n) -> int64@: deeply-nested recursion over small integers.
ackSite :: CallSite
ackSite = localSite "Ack" TInt64 [TInt64, TInt64]

ackMethod :: CilMethod
ackMethod = staticMethod "Ack" TInt64 [("m", TInt64), ("n", TInt64)] []
  [ ILdArg 0, ILdcI8 0, ICeq, IBrFalse (Label "ack-mpos")
  , ILdArg 1, ILdcI8 1, IAdd, IRet
  , ILabel (Label "ack-mpos")
  , ILdArg 1, ILdcI8 0, ICeq, IBrFalse (Label "ack-both")
  , ILdArg 0, ILdcI8 1, ISub, ILdcI8 1, ICall ackSite, IRet
  , ILabel (Label "ack-both")
  , ILdArg 0, ILdcI8 1, ISub
  , ILdArg 0, ILdArg 1, ILdcI8 1, ISub, ICall ackSite
  , ICall ackSite, IRet
  ]

ackRunMethod :: CilMethod
ackRunMethod = staticMethod "Run" TInt64 [] []
  [ILdcI8 3, ILdcI8 4, ICall ackSite, IRet]

ackPrintOracleMethod :: CilMethod
ackPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

ackCode :: String
ackCode = unlines
  [ "run :: Int64"
  , "run = ack 3 4"
  , "  where"
  , "    ack :: Int64 -> Int64 -> Int64"
  , "    ack 0 n = n + 1"
  , "    ack m 0 = ack (m - 1) 1"
  , "    ack m n = ack (m - 1) (ack m (n - 1))"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

ackProgram :: CilTypeDef
ackProgram = progDef [ackRunMethod, ackPrintOracleMethod, ackMethod]

ackKernel :: RealKernel
ackKernel = mkKernel "ackermann" ackProgram ackCode "125\n"

-- ---------------------------------------------------------------------------
-- paraffins: balanced-parentheses count, Catalan C10 = 16796
-- ---------------------------------------------------------------------------

-- | @Run() -> int64@: @p = product [12..20]@ then @p `div` d@ for
-- @d = 1 .. 10@; every intermediate division is exact.
-- Locals: @p@ (0), @i@ (1), @d@ (2), all int64.
paraffinsRunMethod :: CilMethod
paraffinsRunMethod = staticMethod "Run" TInt64 []
  [ CilLocal TInt64 False
  , CilLocal TInt64 False
  , CilLocal TInt64 False
  ]
  [ ILdcI8 1, IStLoc 0
  , ILdcI8 12, IStLoc 1
  , ILabel (Label "par-mloop")
  , ILdLoc 1, ILdcI8 20, ICgt, IBrTrue (Label "par-mdone")
  , ILdLoc 0, ILdLoc 1, IMul, IStLoc 0
  , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
  , IBr (Label "par-mloop")
  , ILabel (Label "par-mdone")
  , ILdcI8 1, IStLoc 2
  , ILabel (Label "par-dloop")
  , ILdLoc 2, ILdcI8 10, ICgt, IBrTrue (Label "par-ddone")
  , ILdLoc 0, ILdLoc 2, IDiv, IStLoc 0
  , ILdLoc 2, ILdcI8 1, IAdd, IStLoc 2
  , IBr (Label "par-dloop")
  , ILabel (Label "par-ddone")
  , ILdLoc 0, IRet
  ]

paraffinsPrintOracleMethod :: CilMethod
paraffinsPrintOracleMethod = staticMethod "PrintOracle" TVoid [] []
  [ICall runSite, ICall writeI64Site, IRet]

paraffinsCode :: String
paraffinsCode = unlines
  [ "run :: Int64"
  , "run = catalan 10"
  , "  where"
  , "    catalan :: Int64 -> Int64"
  , "    catalan n = product [n + 2 .. 2 * n] `div` product [1 .. n]"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print run"
  ]

paraffinsProgram :: CilTypeDef
paraffinsProgram = progDef [paraffinsRunMethod, paraffinsPrintOracleMethod]

paraffinsKernel :: RealKernel
paraffinsKernel = mkKernel "paraffins" paraffinsProgram paraffinsCode "16796\n"

-- ---------------------------------------------------------------------------
-- Campaign list
-- ---------------------------------------------------------------------------

-- | The 12 live NoFib kernels in 'ClrLiveNofibCorpus' campaign order.
nofibKernels :: [RealKernel]
nofibKernels =
  [ takKernel
  , fibKernel
  , queensKernel
  , primesKernel
  , wheelKernel
  , bernKernel
  , digitsKernel
  , integrateKernel
  , rfibKernel
  , expKernel
  , ackKernel
  , paraffinsKernel
  ]

-- | Strict single-pass kernel index: one left-to-right 'foldl'' over
-- 'nofibKernels', so name resolution is @O(log N)@ per probe instead of
-- a repeated linear scan. Built once; the campaign-time hot path
-- looks up by exact benchmark name.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
nofibKernelIndexB3 :: Map.Map String RealKernel
nofibKernelIndexB3 = goInsert Map.empty nofibKernels
  where
    -- Total: explicit strict recursion over the kernel list
    -- (no bare 'foldl'').
    goInsert :: Map.Map String RealKernel -> [RealKernel] -> Map.Map String RealKernel
    goInsert m [] = m
    goInsert m (k : rest) =
      let m' = Map.insert (rkBenchmark k) k m in m' `seq` goInsert m' rest

-- | Single-probe kernel lookup through 'nofibKernelIndexB3'.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
lookupNofibB3 :: String -> Maybe RealKernel
lookupNofibB3 = flip Map.lookup nofibKernelIndexB3
