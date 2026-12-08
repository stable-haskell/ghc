-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | @ClrLiveKernelsTier1@: the 10 Tier-1 genuine live-CLR kernels.
--
-- Every cell is a 'RealKernel': a complete CIL assembly (built by
-- 'mkTimedAssembly' over the kernel's own @Bench.Program@ type, which
-- supplies static @Run() -> int64@ and @PrintOracle() -> void@) plus a
-- genuine Haskell oracle source (built by 'mkNativeSource' over
-- kernel-specific code defining @run :: Int64@ and
-- @printOracle :: IO ()@).
--
-- Canonical seed is 1 everywhere. Expected outputs are copied verbatim
-- from 'ClrLiveBenchCorpus'. All methods are static and non-virtual
-- (except the opaque-PAP closure's @Apply@, which is virtual by design);
-- recursion uses direct @ICall@ to the kernel's own methods.
module ClrLiveKernelsTier1
  ( tier1Kernels
  ) where

import CilAst
  ( CallSite (..)
  , CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , ConvKind (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , Label (..)
  , net10Ref
  , rtObject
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
import Data.Int (Int32)

-- | Narrow an 'Int' literal for 'ILdcI4' without numeric-defaulting noise.
i32 :: Int -> Int32
i32 = fromIntegral

-- | The @Bench.Program@ shell: public abstract sealed, @System.Object@
-- base, no fields.
progType :: [CilMethod] -> CilTypeDef
progType ms = CilTypeDef "Bench" "Program" True True True rtObject [] ms

-- | Shared oracle printer: @PrintOracle()@ calls @Run()@ and writes the
-- single @int64@ result line with @System.Console.WriteLine(int64)@.
printOracleMethod :: CilMethod
printOracleMethod =
  staticMethod "PrintOracle" TVoid [] []
    [ ICall runSite
    , ICall writeI64Site
    , IRet
    ]

-- | Local call site into the kernel's own @Bench.Program@ type.
localSite :: String -> CilType -> [CilType] -> CallSite
localSite m ret params = CallSite progRef m False [] ret params

-- | Assemble one kernel: program type (kernel methods plus the shared
-- oracle printer), timed assembly, native oracle source, corpus stdout.
mkKernel :: String -> String -> String -> String -> [CilMethod] -> [CilTypeDef] -> String -> RealKernel
mkKernel bench variant app stdout methods extras kernelCode =
  let prog = progType (snocB3 methods printOracleMethod)
      asm = mkTimedAssembly app prog extras
  in RealKernel bench variant app prog extras asm (mkNativeSource kernelCode) stdout

-- | Single-pass snoc: one traversal, no @(++)@ re-copy.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
snocB3 :: [a] -> a -> [a]
snocB3 xs y = foldr (:) [y] xs

-- | Single-pass splice of instruction chunks: the difference-list
-- composition is applied once, so every chunk is copied exactly once
-- instead of once per preceding @(++)@.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
appendB3 :: [[a]] -> [a]
appendB3 chunks = go id chunks
  where
    -- Total strict tail recursion: the same difference-list fold the
    -- former 'Data.List.foldl'' site performed, with identical heap
    -- on every input.
    go !d [] = d []
    go !d (xs : xss) = go (d . (xs ++)) xss

-- ---------------------------------------------------------------------------
-- collatz/default: Int64 transition counting over 10000 starts.
-- ---------------------------------------------------------------------------

collatzLenSite :: CallSite
collatzLenSite = localSite "CollatzLen" TInt32 [TInt64]

collatzLenMethod :: CilMethod
collatzLenMethod =
  staticMethod "CollatzLen" TInt32 [("n", TInt64)]
    [CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdArg 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "cl-loop")
    , ILdLoc 0, ILdcI8 1, ICeq, IBrTrue (Label "cl-done")
    , ILdLoc 0, ILdcI8 1, IAnd, ILdcI8 0, ICeq, IBrFalse (Label "cl-odd")
    , ILdLoc 0, ILdcI8 2, IDiv, IStLoc 0
    , IBr (Label "cl-next")
    , ILabel (Label "cl-odd")
    , ILdLoc 0, ILdcI8 3, IMul, ILdcI8 1, IAdd, IStLoc 0
    , ILabel (Label "cl-next")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "cl-loop")
    , ILabel (Label "cl-done")
    , ILdLoc 1, IRet
    ]

-- | @Run@: @start = 2 + i@ for @i = 0 .. 9999@ (seed 1, @starts = 10000@),
-- forced per-start lengths summed with the terminal values.
collatzRunMethod :: CilMethod
collatzRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt64 False, CilLocal TInt32 False]
    [ ILdcI8 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "cl-run-loop")
    , ILdLoc 1, ILdcI4 10000, IBge (Label "cl-run-done")
    , ILdLoc 0
    , ILdLoc 1, IConv ConvI8, ILdcI8 2, IAdd
    , ICall collatzLenSite
    , IConv ConvI8, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "cl-run-loop")
    , ILabel (Label "cl-run-done")
    , ILdLoc 0, ILdcI4 10000, IConv ConvI8, IAdd, IRet
    ]

collatzNative :: String
collatzNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 10000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernel 10000 1)"
  , ""
  , "collatzLen :: Int64 -> Int"
  , "collatzLen start = go start 0"
  , "  where"
  , "    go 1 k = k"
  , "    go n k"
  , "      | even n = go (n `div` 2) (k + 1)"
  , "      | otherwise = go (3 * n + 1) (k + 1)"
  , ""
  , "kernel :: Int -> Int -> Int"
  , "kernel starts seed = go 0 0"
  , "  where"
  , "    go acc i"
  , "      | i >= starts = acc + starts"
  , "      | otherwise ="
  , "          let start = 1 + fromIntegral ((seed + i) `mod` 1000000) :: Int64"
  , "           in go (acc + collatzLen start) (i + 1)"
  ]

collatzKernel :: RealKernel
collatzKernel =
  mkKernel "collatz" "default" "live-collatz-default" "859845\n"
    [collatzLenMethod, collatzRunMethod] [] collatzNative

-- ---------------------------------------------------------------------------
-- fib/default: naive doubly-recursive fib at n = 26 + seed mod 2 = 27.
-- ---------------------------------------------------------------------------

fibSite :: CallSite
fibSite = localSite "Fib" TInt32 [TInt32]

fibMethod :: CilMethod
fibMethod =
  staticMethod "Fib" TInt32 [("n", TInt32)] []
    [ ILdArg 0, ILdcI4 2, IBlt (Label "fib-base")
    , ILdArg 0, ILdcI4 1, ISub, ICall fibSite
    , ILdArg 0, ILdcI4 2, ISub, ICall fibSite
    , IAdd, IRet
    , ILabel (Label "fib-base")
    , ILdArg 0, IRet
    ]

fibRunMethod :: CilMethod
fibRunMethod =
  staticMethod "Run" TInt64 [] []
    [ILdcI4 27, ICall fibSite, IConv ConvI8, IRet]

fibNative :: String
fibNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (fib (26 + 1 `mod` 2))"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (fib (26 + 1 `mod` 2))"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  ]

fibKernel :: RealKernel
fibKernel =
  mkKernel "fib" "default" "live-fib-default" "196418\n"
    [fibMethod, fibRunMethod] [] fibNative

-- ---------------------------------------------------------------------------
-- tak/default: Takeuchi at (18, 12, 6) + seed mod 2 = (19, 13, 7).
-- ---------------------------------------------------------------------------

takSite :: CallSite
takSite = localSite "Tak" TInt32 [TInt32, TInt32, TInt32]

takMethod :: CilMethod
takMethod =
  staticMethod "Tak" TInt32 [("x", TInt32), ("y", TInt32), ("z", TInt32)]
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 0, ILdArg 1, IBle (Label "tak-retz")
    , ILdArg 0, ILdcI4 1, ISub, ILdArg 1, ILdArg 2, ICall takSite, IStLoc 0
    , ILdArg 1, ILdcI4 1, ISub, ILdArg 2, ILdArg 0, ICall takSite, IStLoc 1
    , ILdArg 2, ILdcI4 1, ISub, ILdArg 0, ILdArg 1, ICall takSite, IStLoc 2
    , ILdLoc 0, ILdLoc 1, ILdLoc 2, ICall takSite, IRet
    , ILabel (Label "tak-retz")
    , ILdArg 2, IRet
    ]

takRunMethod :: CilMethod
takRunMethod =
  staticMethod "Run" TInt64 [] []
    [ILdcI4 19, ILdcI4 13, ILdcI4 7, ICall takSite, IConv ConvI8, IRet]

takNative :: String
takNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernelTak 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernelTak 1)"
  , ""
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z"
  , "  | x <= y = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "kernelTak :: Int -> Int"
  , "kernelTak seed = tak (18 + off) (12 + off) (6 + off)"
  , "  where off = seed `mod` 2"
  ]

takKernel :: RealKernel
takKernel =
  mkKernel "tak" "default" "live-tak-default" "8\n"
    [takMethod, takRunMethod] [] takNative

-- ---------------------------------------------------------------------------
-- nqueens/default: row-by-row list backtracking on a 10x10 board with the
-- seed-cyclic column order at rot = 1, i.e. [1..9,0]; all solutions counted.
-- ---------------------------------------------------------------------------

safeSite :: CallSite
safeSite = localSite "Safe" TInt32 [TInt32, TSzArray TInt32, TInt32]

solveSite :: CallSite
solveSite = localSite "Solve" TInt32 [TInt32, TSzArray TInt32, TSzArray TInt32]

orderSite :: CallSite
orderSite = localSite "ColOrder" (TSzArray TInt32) []

-- | The cyclic column order @[1 .. 9] ++ [0]@, built in one pass
-- with no @(++)@: @go j@ emits @j@ then continues, parking @0@ at
-- the end. Value-identical to the legacy @([1 .. 9] ++ [0])@.
-- See Note [B3 Native Clr Rem Perf] in 'ClrNofibLiveExe'.
colOrderValsB3 :: [Int]
colOrderValsB3 = go 1
  where
    go :: Int -> [Int]
    go j
      | j >= 10 = [0]
      | otherwise = j : go (j + 1)

-- | @ColOrder()@: the cyclic order @[(1 + j) mod 10 | j <- 0 .. 9]@.
orderMethod :: CilMethod
orderMethod =
  staticMethod "ColOrder" (TSzArray TInt32) []
    [CilLocal (TSzArray TInt32) False]
    (appendB3
      [ [ILdcI4 10, INewArr TInt32, IStLoc 0]
      , concat
        [ [ILdLoc 0, ILdcI4 (i32 j), ILdcI4 (i32 v), IStElem ElemI4]
        | (j, v) <- zip [0 .. 9] colOrderValsB3
        ]
      , [ILdLoc 0, IRet]
      ]
    )

-- | @Safe(c, board, row)@: 1 iff @c@ differs from every earlier column and
-- diagonal.
safeMethod :: CilMethod
safeMethod =
  staticMethod "Safe" TInt32
    [("c", TInt32), ("board", TSzArray TInt32), ("row", TInt32)]
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 2, ILdcI4 1, ISub, IStLoc 0
    , ILdcI4 1, IStLoc 1
    , ILabel (Label "nq-safe-loop")
    , ILdLoc 0, ILdcI4 0, IBlt (Label "nq-safe-true")
    , ILdArg 1, ILdLoc 0, ILdElem ElemI4, IStLoc 2
    , ILdArg 0, ILdLoc 2, ICeq, IBrTrue (Label "nq-safe-false")
    , ILdArg 0, ILdLoc 2, ISub, IStLoc 3
    , ILdLoc 3, ILdLoc 1, ICeq, IBrTrue (Label "nq-safe-false")
    , ILdLoc 3, ILdLoc 1, INeg, ICeq, IBrTrue (Label "nq-safe-false")
    , ILdLoc 0, ILdcI4 1, ISub, IStLoc 0
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "nq-safe-loop")
    , ILabel (Label "nq-safe-true")
    , ILdcI4 1, IRet
    , ILabel (Label "nq-safe-false")
    , ILdcI4 0, IRet
    ]

-- | @Solve(row, board, order)@: recursive count; the placed column is
-- cleared back to -1 after the recursive call.
solveMethod :: CilMethod
solveMethod =
  staticMethod "Solve" TInt32
    [("row", TInt32), ("board", TSzArray TInt32), ("order", TSzArray TInt32)]
    [CilLocal TInt32 False, CilLocal TInt32 False, CilLocal TInt32 False]
    [ ILdArg 0, ILdcI4 10, ICeq, IBrTrue (Label "nq-solve-base")
    , ILdcI4 0, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "nq-solve-loop")
    , ILdLoc 1, ILdcI4 10, IBge (Label "nq-solve-done")
    , ILdArg 2, ILdLoc 1, ILdElem ElemI4, IStLoc 2
    , ILdLoc 2, ILdArg 1, ILdArg 0, ICall safeSite, IBrFalse (Label "nq-solve-next")
    , ILdArg 1, ILdArg 0, ILdLoc 2, IStElem ElemI4
    , ILdArg 0, ILdcI4 1, IAdd, ILdArg 1, ILdArg 2, ICall solveSite
    , ILdLoc 0, IAdd, IStLoc 0
    , ILdArg 1, ILdArg 0, ILdcI4 (-1), IStElem ElemI4
    , ILabel (Label "nq-solve-next")
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "nq-solve-loop")
    , ILabel (Label "nq-solve-done")
    , ILdLoc 0, IRet
    , ILabel (Label "nq-solve-base")
    , ILdcI4 1, IRet
    ]

nqueensRunMethod :: CilMethod
nqueensRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TInt32) False
    , CilLocal (TSzArray TInt32) False
    , CilLocal TInt32 False
    ]
    [ ILdcI4 10, INewArr TInt32, IStLoc 0
    , ILdcI4 0, IStLoc 2
    , ILabel (Label "nq-init-loop")
    , ILdLoc 2, ILdcI4 10, IBge (Label "nq-init-done")
    , ILdLoc 0, ILdLoc 2, ILdcI4 (-1), IStElem ElemI4
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "nq-init-loop")
    , ILabel (Label "nq-init-done")
    , ICall orderSite, IStLoc 1
    , ILdcI4 0, ILdLoc 0, ILdLoc 1, ICall solveSite, IConv ConvI8, IRet
    ]

nqueensNative :: String
nqueensNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (solve 10 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (solve 10 1)"
  , ""
  , "solve :: Int -> Int -> Int"
  , "solve board rot = go 0 []"
  , "  where"
  , "    cols = take board (drop (rot `mod` board) (cycle [0 .. board - 1]))"
  , "    go row placed"
  , "      | row == board = 1"
  , "      | otherwise ="
  , "          sum [ go (row + 1) (c : placed) | c <- cols, safe c placed 1 ]"
  , "    safe _ [] _ = True"
  , "    safe c (q : qs) d = c /= q && abs (c - q) /= d && safe c qs (d + 1)"
  ]

nqueensKernel :: RealKernel
nqueensKernel =
  mkKernel "nqueens" "default" "live-nqueens-default" "724\n"
    [orderMethod, safeMethod, solveMethod, nqueensRunMethod] [] nqueensNative

-- ---------------------------------------------------------------------------
-- tail-sum/int64 and tail-sum/integer-tail: strict 1M tail loop adding
-- @(i xor seed)@ with seed 1, masked to 31 bits.
--
-- The integer-tail CIL cell evaluates the same recurrence with genuine
-- @System.Numerics.BigInteger@ accumulation (@BigInteger.Add@ per step,
-- masked at the end, converted back to @int64@), distinguishing it from
-- the @int64@ cell, while the native oracle beside it uses the genuine
-- unbounded-@Integer@ recurrence from the suite source. Every
-- intermediate value and the masked result fit in 64 bits, so the numeric
-- result is identical across all three.
-- ---------------------------------------------------------------------------

-- | Shared @Run@ body for both tail-sum variants.
tailSumRunMethod :: CilMethod
tailSumRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt64 False, CilLocal TInt64 False]
    [ ILdcI8 0, IStLoc 0
    , ILdcI8 1, IStLoc 1
    , ILabel (Label "ts-loop")
    , ILdLoc 1, ILdcI8 1000000, ICgt, IBrTrue (Label "ts-done")
    , ILdLoc 0, ILdLoc 1, ILdcI8 1, IXor, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
    , IBr (Label "ts-loop")
    , ILabel (Label "ts-done")
    , ILdLoc 0, ILdcI8 2147483647, IAnd, IRet
    ]

tailSum64Native :: String
tailSum64Native = unlines
  [ "run :: Int64"
  , "run = fromIntegral (tailSum64 1000000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (tailSum64 1000000 1)"
  , ""
  , "tailSum64 :: Int -> Int -> Int"
  , "tailSum64 n seed = fromIntegral (go 0 1 .&. 0x7fffffff)"
  , "  where"
  , "    s = fromIntegral seed :: Int64"
  , "    nn = fromIntegral n :: Int64"
  , "    go acc i"
  , "      | i > nn = acc"
  , "      | otherwise = go (acc + (i `xor` s)) (i + 1)"
  ]

tailSum64Kernel :: RealKernel
tailSum64Kernel =
  mkKernel "tail-sum" "int64" "live-tail-sum-int64" "1784293664\n"
    [tailSumRunMethod] [] tailSum64Native

-- | @[System.Runtime.Numerics]System.Numerics.BigInteger@.
tailSumBiRef :: CilTypeRef
tailSumBiRef = net10Ref "System.Runtime.Numerics" "System.Numerics" "BigInteger"

-- | @BigInteger.get_Zero() -> BigInteger@.
tailSumBiZeroSite :: CallSite
tailSumBiZeroSite = CallSite tailSumBiRef "get_Zero" False [] (TValueType tailSumBiRef) []

-- | @BigInteger.op_Implicit(int64) -> BigInteger@.
tailSumBiFromI8Site :: CallSite
tailSumBiFromI8Site = CallSite tailSumBiRef "op_Implicit" False [] (TValueType tailSumBiRef) [TInt64]

-- | @BigInteger.Add(BigInteger, BigInteger) -> BigInteger@.
tailSumBiAddSite :: CallSite
tailSumBiAddSite =
  CallSite tailSumBiRef "Add" False [] (TValueType tailSumBiRef)
    [TValueType tailSumBiRef, TValueType tailSumBiRef]

-- | @BigInteger.op_BitwiseAnd(BigInteger, BigInteger) -> BigInteger@.
tailSumBiAndSite :: CallSite
tailSumBiAndSite =
  CallSite tailSumBiRef "op_BitwiseAnd" False [] (TValueType tailSumBiRef)
    [TValueType tailSumBiRef, TValueType tailSumBiRef]

-- | @BigInteger.op_Explicit(BigInteger) -> int64@.
tailSumBiToI8Site :: CallSite
tailSumBiToI8Site = CallSite tailSumBiRef "op_Explicit" False [] TInt64 [TValueType tailSumBiRef]

-- | @Run@ for the integer-tail variant: the same @(i xor seed)@
-- recurrence accumulated with genuine @BigInteger.Add@ (seed 1),
-- masked to 31 bits at the end via @op_BitwiseAnd@ and converted back
-- with @op_Explicit@. Locals: @acc@ (0, BigInteger), @i@ (1, int64).
tailSumBigIntRunMethod :: CilMethod
tailSumBigIntRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TValueType tailSumBiRef) False
    , CilLocal TInt64 False
    ]
    [ ICall tailSumBiZeroSite, IStLoc 0
    , ILdcI8 1, IStLoc 1
    , ILabel (Label "tsb-loop")
    , ILdLoc 1, ILdcI8 1000000, ICgt, IBrTrue (Label "tsb-done")
    , ILdLoc 0
    , ILdLoc 1, ILdcI8 1, IXor
    , ICall tailSumBiFromI8Site
    , ICall tailSumBiAddSite
    , IStLoc 0
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
    , IBr (Label "tsb-loop")
    , ILabel (Label "tsb-done")
    , ILdLoc 0
    , ILdcI8 2147483647, ICall tailSumBiFromI8Site
    , ICall tailSumBiAndSite
    , ICall tailSumBiToI8Site
    , IRet
    ]

tailSumIntegerNative :: String
tailSumIntegerNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (integerTail 1000000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (integerTail 1000000 1)"
  , ""
  , "integerTail :: Int -> Int -> Int"
  , "integerTail n seed = fromIntegral (go 0 1 .&. 0x7fffffff)"
  , "  where"
  , "    s = fromIntegral seed :: Integer"
  , "    go acc i"
  , "      | i > n = acc"
  , "      | otherwise = go (acc + (fromIntegral i `xor` s)) (i + 1)"
  ]

tailSumIntegerKernel :: RealKernel
tailSumIntegerKernel =
  mkKernel "tail-sum" "integer-tail" "live-tail-sum-integer-tail" "1784293664\n"
    [tailSumBigIntRunMethod] [] tailSumIntegerNative

-- ---------------------------------------------------------------------------
-- higher-order-pap/fusion: direct inline application of
-- @f a b x = (x + a) * 33 + b@ over 50000 items, strictly folded.
-- ---------------------------------------------------------------------------

-- | @Run@: @acc += (x + a) * 33 + b@ with @a = 1 + 7919 * i@,
-- @b = 31 + 104729 * i@, @x = 1 + i@ for @i = 0 .. 49999@.
fusionRunMethod :: CilMethod
fusionRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    , CilLocal TInt64 False
    ]
    [ ILdcI8 0, IStLoc 0
    , ILdcI8 0, IStLoc 1
    , ILabel (Label "pap-f-loop")
    , ILdLoc 1, ILdcI8 50000, IClt, IBrFalse (Label "pap-f-done")
    , ILdcI8 7919, ILdLoc 1, IMul, ILdcI8 1, IAdd, IStLoc 2
    , ILdcI8 104729, ILdLoc 1, IMul, ILdcI8 31, IAdd, IStLoc 3
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 4
    , ILdLoc 4, ILdLoc 2, IAdd, ILdcI8 33, IMul, ILdLoc 3, IAdd
    , ILdLoc 0, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
    , IBr (Label "pap-f-loop")
    , ILabel (Label "pap-f-done")
    , ILdLoc 0, IRet
    ]

fusionNative :: String
fusionNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (fusionKernel 50000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (fusionKernel 50000 1)"
  , ""
  , "f :: Int -> Int -> Int -> Int"
  , "f a b x = (x + a) * 33 + b"
  , ""
  , "fusionKernel :: Int -> Int -> Int"
  , "fusionKernel items seed = foldl' step 0 [0 .. items - 1]"
  , "  where"
  , "    step acc i = acc + f (seed + 7919 * i) (seed * 31 + 104729 * i) (seed + i)"
  ]

fusionKernel :: RealKernel
fusionKernel =
  mkKernel "higher-order-pap" "fusion" "live-higher-order-pap-fusion"
    "457602102625000\n"
    [fusionRunMethod] [] fusionNative

-- ---------------------------------------------------------------------------
-- higher-order-pap/opaque-pap: the same sum, but every element allocates a
-- fresh @Pap@ closure object applied through a virtual @Apply@ call.
-- ---------------------------------------------------------------------------

papRef :: CilTypeRef
papRef = CilTypeRef Nothing "Bench" "Pap"

papFldA :: FieldRefSite
papFldA = FieldRefSite papRef "a" TInt64

papFldB :: FieldRefSite
papFldB = FieldRefSite papRef "b" TInt64

papCtorSite :: CallSite
papCtorSite = CallSite papRef ".ctor" True [] TVoid [TInt64, TInt64]

papApplySite :: CallSite
papApplySite = CallSite papRef "Apply" True [] TInt64 [TInt64]

objCtorSite :: CallSite
objCtorSite = CallSite rtObject ".ctor" True [] TVoid []

-- | The closure class: two @int64@ fields and a virtual @Apply(x)@
-- computing @(x + a) * 33 + b@.
papType :: CilTypeDef
papType =
  CilTypeDef "Bench" "Pap" True False False rtObject
    [CilField "a" TInt64 False True False, CilField "b" TInt64 False True False]
    [ CilMethod ".ctor" TVoid [("a", TInt64), ("b", TInt64)]
        False True False True [] Nothing
        [ ILdArg 0, ICall objCtorSite
        , ILdArg 0, ILdArg 1, IStFld papFldA
        , ILdArg 0, ILdArg 2, IStFld papFldB
        , IRet
        ] Nothing False
    , CilMethod "Apply" TInt64 [("x", TInt64)]
        False True True True [] Nothing
        [ ILdArg 1, ILdArg 0, ILdFld papFldA, IAdd, ILdcI8 33, IMul
        , ILdArg 0, ILdFld papFldB, IAdd, IRet
        ] Nothing False
    ]

-- | @Run@: fresh @new Pap(a, b)@ per element, virtual @Apply(x)@ per call.
opaqueRunMethod :: CilMethod
opaqueRunMethod =
  staticMethod "Run" TInt64 []
    [CilLocal TInt64 False, CilLocal TInt64 False]
    [ ILdcI8 0, IStLoc 0
    , ILdcI8 0, IStLoc 1
    , ILabel (Label "pap-o-loop")
    , ILdLoc 1, ILdcI8 50000, IClt, IBrFalse (Label "pap-o-done")
    , ILdcI8 7919, ILdLoc 1, IMul, ILdcI8 1, IAdd
    , ILdcI8 104729, ILdLoc 1, IMul, ILdcI8 31, IAdd
    , INewObj papCtorSite
    , ILdLoc 1, ILdcI8 1, IAdd
    , ICallVirt papApplySite
    , ILdLoc 0, IAdd, IStLoc 0
    , ILdLoc 1, ILdcI8 1, IAdd, IStLoc 1
    , IBr (Label "pap-o-loop")
    , ILabel (Label "pap-o-done")
    , ILdLoc 0, IRet
    ]

opaqueNative :: String
opaqueNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (opaqueKernel 50000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (opaqueKernel 50000 1)"
  , ""
  , "f :: Int -> Int -> Int -> Int"
  , "f a b x = (x + a) * 33 + b"
  , ""
  , "applyPAP :: (Int -> Int) -> Int -> Int"
  , "applyPAP g x = g x"
  , ""
  , "opaqueKernel :: Int -> Int -> Int"
  , "opaqueKernel items seed = foldl' step 0 [0 .. items - 1]"
  , "  where"
  , "    step acc i = acc + applyPAP (mkPAP i) (seed + i)"
  , "    mkPAP i = f a b"
  , "      where"
  , "        a = seed + 7919 * i"
  , "        b = seed * 31 + 104729 * i"
  ]

opaqueKernel :: RealKernel
opaqueKernel =
  mkKernel "higher-order-pap" "opaque-pap" "live-higher-order-pap-opaque-pap"
    "457602102625000\n"
    [opaqueRunMethod] [papType] opaqueNative

-- ---------------------------------------------------------------------------
-- thunk-sieve/default: first 600 values of the local lazy sieve from
-- @lo = 3@, folded.
--
-- Honest note: the CIL cell uses a full-scan trial division over the
-- found-values buffer with no @p*p@ cutoff. That is exactly the lazy-sieve
-- semantics (a candidate survives iff no earlier emitted value divides it,
-- so sieve-order composites such as 4 and 8 pass through identically).
-- ---------------------------------------------------------------------------

-- | @Run@: buffer the first 600 emitted values from @3 ..@, summing them.
sieveRunMethod :: CilMethod
sieveRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal (TSzArray TInt32) False
    , CilLocal TInt32 False
    , CilLocal TInt32 False
    , CilLocal TInt64 False
    , CilLocal TInt32 False
    , CilLocal TInt32 False
    ]
    [ ILdcI4 600, INewArr TInt32, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILdcI4 3, IStLoc 2
    , ILdcI8 0, IStLoc 3
    , ILabel (Label "sv-outer")
    , ILdLoc 1, ILdcI4 600, IBge (Label "sv-done")
    , ILdcI4 0, IStLoc 4
    , ILabel (Label "sv-inner")
    , ILdLoc 4, ILdLoc 1, IBge (Label "sv-prime")
    , ILdLoc 0, ILdLoc 4, ILdElem ElemI4, IStLoc 5
    , ILdLoc 2, ILdLoc 5, IRem, ILdcI4 0, ICeq
    , IBrTrue (Label "sv-comp")
    , ILdLoc 4, ILdcI4 1, IAdd, IStLoc 4
    , IBr (Label "sv-inner")
    , ILabel (Label "sv-prime")
    , ILdLoc 0, ILdLoc 1, ILdLoc 2, IStElem ElemI4
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , ILdLoc 3, ILdLoc 2, IConv ConvI8, IAdd, IStLoc 3
    , ILabel (Label "sv-comp")
    , ILdLoc 2, ILdcI4 1, IAdd, IStLoc 2
    , IBr (Label "sv-outer")
    , ILabel (Label "sv-done")
    , ILdLoc 3, IRet
    ]

sieveNative :: String
sieveNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 600 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernel 600 1)"
  , ""
  , "kernel :: Int -> Int -> Int"
  , "kernel count seed = foldl' (+) 0 (take count (sieve [lo ..]))"
  , "  where"
  , "    lo = 2 + seed `mod` 2"
  , "    sieve (p : xs) = p : sieve [ x | x <- xs, x `mod` p /= 0 ]"
  , "    sieve [] = []"
  ]

sieveKernel :: RealKernel
sieveKernel =
  mkKernel "thunk-sieve" "default" "live-thunk-sieve-default" "1223097\n"
    [sieveRunMethod] [] sieveNative

-- ---------------------------------------------------------------------------
-- rb-tree-map/default: strict red-black insertion over 10000 LCG keys with
-- overwrite-on-duplicate, a 1000-key lookup pass, and value folds.
-- ---------------------------------------------------------------------------

nodeRef :: CilTypeRef
nodeRef = CilTypeRef Nothing "Bench" "RbNode"

nodeTy :: CilType
nodeTy = TClass nodeRef

nodeColorF :: FieldRefSite
nodeColorF = FieldRefSite nodeRef "color" TInt32

nodeLeftF :: FieldRefSite
nodeLeftF = FieldRefSite nodeRef "left" nodeTy

nodeKeyF :: FieldRefSite
nodeKeyF = FieldRefSite nodeRef "key" TInt32

nodeValF :: FieldRefSite
nodeValF = FieldRefSite nodeRef "val" TInt32

nodeRightF :: FieldRefSite
nodeRightF = FieldRefSite nodeRef "right" nodeTy

nodeCtorSite :: CallSite
nodeCtorSite =
  CallSite nodeRef ".ctor" True [] TVoid
    [TInt32, nodeTy, TInt32, TInt32, nodeTy]

isRedSite :: CallSite
isRedSite = localSite "IsRed" TInt32 [nodeTy]

balanceSite :: CallSite
balanceSite =
  localSite "Balance" nodeTy [TInt32, nodeTy, TInt32, TInt32, nodeTy]

insertSite :: CallSite
insertSite = localSite "Insert" nodeTy [TInt32, TInt32, nodeTy]

lookupSite :: CallSite
lookupSite = localSite "Lookup" TInt32 [TInt32, nodeTy]

foldSite :: CallSite
foldSite = localSite "FoldSum" TInt64 [nodeTy]

lcgSite :: CallSite
lcgSite = localSite "NextLCG" TInt32 [TInt32, TInt32]

-- | @RbNode@: @color@ (0 = red, 1 = black), @left@, @key@, @val@, @right@;
-- empty is the null reference.
nodeType :: CilTypeDef
nodeType =
  CilTypeDef "Bench" "RbNode" True True False rtObject
    [ CilField "color" TInt32 False True False
    , CilField "left" nodeTy False True False
    , CilField "key" TInt32 False True False
    , CilField "val" TInt32 False True False
    , CilField "right" nodeTy False True False
    ]
    [ CilMethod ".ctor" TVoid
        [ ("c", TInt32), ("l", nodeTy), ("k", TInt32)
        , ("v", TInt32), ("r", nodeTy)
        ]
        False True False True [] Nothing
        [ ILdArg 0, ICall objCtorSite
        , ILdArg 0, ILdArg 1, IStFld nodeColorF
        , ILdArg 0, ILdArg 2, IStFld nodeLeftF
        , ILdArg 0, ILdArg 3, IStFld nodeKeyF
        , ILdArg 0, ILdArg 4, IStFld nodeValF
        , ILdArg 0, ILdArg 5, IStFld nodeRightF
        , IRet
        ] Nothing False
    ]

-- | @IsRed(t)@: 1 iff @t@ is non-null with color 0.
isRedMethod :: CilMethod
isRedMethod =
  staticMethod "IsRed" TInt32 [("t", nodeTy)] []
    [ ILdArg 0, IBrFalse (Label "rb-null")
    , ILdArg 0, ILdFld nodeColorF, ILdcI4 0, ICeq, IRet
    , ILabel (Label "rb-null")
    , ILdcI4 0, IRet
    ]

-- | @Balance(col, l, k, v, r)@: the four Okasaki insertion cases; the
-- default rebuilds @T col l k v r@.
balanceMethod :: CilMethod
balanceMethod =
  staticMethod "Balance" nodeTy
    [ ("col", TInt32), ("l", nodeTy), ("k", TInt32)
    , ("v", TInt32), ("r", nodeTy)
    ]
    (replicate 6 (CilLocal nodeTy False))
    [ ILdArg 0, ILdcI4 1, ICeq, IBrFalse (Label "rb-bal-def")
    , ILdArg 1, ICall isRedSite, IBrTrue (Label "rb-bal-left")
    , ILdArg 4, ICall isRedSite, IBrTrue (Label "rb-bal-right")
    , IBr (Label "rb-bal-def")
    , ILabel (Label "rb-bal-left")
    , ILdArg 1, ILdFld nodeLeftF, IStLoc 0
    , ILdArg 1, ILdFld nodeRightF, IStLoc 1
    , ILdLoc 0, ICall isRedSite, IBrTrue (Label "rb-bal-case1")
    , ILdLoc 1, ICall isRedSite, IBrTrue (Label "rb-bal-case2")
    , IBr (Label "rb-bal-def")
    , ILabel (Label "rb-bal-right")
    , ILdArg 4, ILdFld nodeLeftF, IStLoc 2
    , ILdArg 4, ILdFld nodeRightF, IStLoc 3
    , ILdLoc 2, ICall isRedSite, IBrTrue (Label "rb-bal-case3")
    , ILdLoc 3, ICall isRedSite, IBrTrue (Label "rb-bal-case4")
    , IBr (Label "rb-bal-def")
    , ILabel (Label "rb-bal-case1")
    , ILdcI4 1
    , ILdLoc 0, ILdFld nodeLeftF
    , ILdLoc 0, ILdFld nodeKeyF
    , ILdLoc 0, ILdFld nodeValF
    , ILdLoc 0, ILdFld nodeRightF
    , INewObj nodeCtorSite, IStLoc 4
    , ILdcI4 1
    , ILdArg 1, ILdFld nodeRightF
    , ILdArg 2, ILdArg 3, ILdArg 4
    , INewObj nodeCtorSite, IStLoc 5
    , ILdcI4 0, ILdLoc 4
    , ILdArg 1, ILdFld nodeKeyF
    , ILdArg 1, ILdFld nodeValF
    , ILdLoc 5, INewObj nodeCtorSite, IRet
    , ILabel (Label "rb-bal-case2")
    , ILdcI4 1
    , ILdArg 1, ILdFld nodeLeftF
    , ILdArg 1, ILdFld nodeKeyF
    , ILdArg 1, ILdFld nodeValF
    , ILdLoc 1, ILdFld nodeLeftF
    , INewObj nodeCtorSite, IStLoc 4
    , ILdcI4 1
    , ILdLoc 1, ILdFld nodeRightF
    , ILdArg 2, ILdArg 3, ILdArg 4
    , INewObj nodeCtorSite, IStLoc 5
    , ILdcI4 0, ILdLoc 4
    , ILdLoc 1, ILdFld nodeKeyF
    , ILdLoc 1, ILdFld nodeValF
    , ILdLoc 5, INewObj nodeCtorSite, IRet
    , ILabel (Label "rb-bal-case3")
    , ILdcI4 1
    , ILdArg 1, ILdArg 2, ILdArg 3
    , ILdLoc 2, ILdFld nodeLeftF
    , INewObj nodeCtorSite, IStLoc 4
    , ILdcI4 1
    , ILdLoc 2, ILdFld nodeRightF
    , ILdArg 4, ILdFld nodeKeyF
    , ILdArg 4, ILdFld nodeValF
    , ILdArg 4, ILdFld nodeRightF
    , INewObj nodeCtorSite, IStLoc 5
    , ILdcI4 0, ILdLoc 4
    , ILdLoc 2, ILdFld nodeKeyF
    , ILdLoc 2, ILdFld nodeValF
    , ILdLoc 5, INewObj nodeCtorSite, IRet
    , ILabel (Label "rb-bal-case4")
    , ILdcI4 1
    , ILdArg 1, ILdArg 2, ILdArg 3
    , ILdArg 4, ILdFld nodeLeftF
    , INewObj nodeCtorSite, IStLoc 4
    , ILdcI4 1
    , ILdLoc 3, ILdFld nodeLeftF
    , ILdLoc 3, ILdFld nodeKeyF
    , ILdLoc 3, ILdFld nodeValF
    , ILdLoc 3, ILdFld nodeRightF
    , INewObj nodeCtorSite, IStLoc 5
    , ILdcI4 0, ILdLoc 4
    , ILdArg 4, ILdFld nodeKeyF
    , ILdArg 4, ILdFld nodeValF
    , ILdLoc 5, INewObj nodeCtorSite, IRet
    , ILabel (Label "rb-bal-def")
    , ILdArg 0, ILdArg 1, ILdArg 2, ILdArg 3, ILdArg 4
    , INewObj nodeCtorSite, IRet
    ]

-- | @Insert(k, v, t)@: strict insert with balancing and
-- overwrite-on-duplicate.
insertMethod :: CilMethod
insertMethod =
  staticMethod "Insert" nodeTy
    [("k", TInt32), ("v", TInt32), ("t", nodeTy)]
    [ CilLocal TInt32 False, CilLocal TInt32 False
    , CilLocal TInt32 False, CilLocal nodeTy False
    ]
    [ ILdArg 2, IBrFalse (Label "rb-ins-new")
    , ILdArg 2, ILdFld nodeColorF, IStLoc 0
    , ILdArg 2, ILdFld nodeKeyF, IStLoc 1
    , ILdArg 2, ILdFld nodeValF, IStLoc 2
    , ILdArg 0, ILdLoc 1, IClt, IBrFalse (Label "rb-ins-ge")
    , ILdArg 0, ILdArg 1, ILdArg 2, ILdFld nodeLeftF
    , ICall insertSite, IStLoc 3
    , ILdLoc 0, ILdLoc 3, ILdLoc 1, ILdLoc 2
    , ILdArg 2, ILdFld nodeRightF
    , ICall balanceSite, IRet
    , ILabel (Label "rb-ins-ge")
    , ILdLoc 1, ILdArg 0, IClt, IBrFalse (Label "rb-ins-eq")
    , ILdArg 0, ILdArg 1, ILdArg 2, ILdFld nodeRightF
    , ICall insertSite, IStLoc 3
    , ILdLoc 0, ILdArg 2, ILdFld nodeLeftF, ILdLoc 1, ILdLoc 2, ILdLoc 3
    , ICall balanceSite, IRet
    , ILabel (Label "rb-ins-eq")
    , ILdLoc 0, ILdArg 2, ILdFld nodeLeftF, ILdLoc 1, ILdArg 1
    , ILdArg 2, ILdFld nodeRightF
    , INewObj nodeCtorSite, IRet
    , ILabel (Label "rb-ins-new")
    , ILdcI4 0, ILdNull, ILdArg 0, ILdArg 1, ILdNull
    , INewObj nodeCtorSite, IRet
    ]

-- | @Lookup(k, t)@: -1 on empty (unreachable in the kernel: every looked-up
-- key was inserted), otherwise the stored value.
lookupMethod :: CilMethod
lookupMethod =
  staticMethod "Lookup" TInt32 [("k", TInt32), ("t", nodeTy)] []
    [ ILdArg 1, IBrFalse (Label "rb-lu-miss")
    , ILdArg 0, ILdArg 1, ILdFld nodeKeyF, IClt
    , IBrFalse (Label "rb-lu-ge")
    , ILdArg 0, ILdArg 1, ILdFld nodeLeftF, ICall lookupSite, IRet
    , ILabel (Label "rb-lu-ge")
    , ILdArg 1, ILdFld nodeKeyF, ILdArg 0, IClt
    , IBrFalse (Label "rb-lu-eq")
    , ILdArg 0, ILdArg 1, ILdFld nodeRightF, ICall lookupSite, IRet
    , ILabel (Label "rb-lu-eq")
    , ILdArg 1, ILdFld nodeValF, IRet
    , ILabel (Label "rb-lu-miss")
    , ILdcI4 (-1), IRet
    ]

-- | @FoldSum(t)@: inorder value sum as @int64@.
foldMethod :: CilMethod
foldMethod =
  staticMethod "FoldSum" TInt64 [("t", nodeTy)] []
    [ ILdArg 0, IBrFalse (Label "rb-fold-zero")
    , ILdArg 0, ILdFld nodeLeftF, ICall foldSite
    , ILdArg 0, ILdFld nodeValF, IConv ConvI8, IAdd
    , ILdArg 0, ILdFld nodeRightF, ICall foldSite, IAdd
    , IRet
    , ILabel (Label "rb-fold-zero")
    , ILdcI8 0, IRet
    ]

-- | @NextLCG(s, i) = (s * 1103515245 + 12345 + i * 1013904223) mod 2^31@.
lcgMethod :: CilMethod
lcgMethod =
  staticMethod "NextLCG" TInt32 [("s", TInt32), ("i", TInt32)] []
    [ ILdArg 0, IConv ConvI8, ILdcI8 1103515245, IMul
    , ILdcI8 12345, IAdd
    , ILdArg 1, IConv ConvI8, ILdcI8 1013904223, IMul, IAdd
    , ILdcI8 2147483647, IAnd, IConv ConvI4, IRet
    ]

-- | @Run@: build over @key = NextLCG(1, i) mod 20000@ with value @i@,
-- blackening the root per insertion; then the 1000-key lookup pass and the
-- value fold.
rbRunMethod :: CilMethod
rbRunMethod =
  staticMethod "Run" TInt64 []
    [ CilLocal nodeTy False
    , CilLocal TInt32 False
    , CilLocal TInt32 False
    , CilLocal TInt64 False
    , CilLocal TInt32 False
    ]
    [ ILdNull, IStLoc 0
    , ILdcI4 0, IStLoc 1
    , ILabel (Label "rb-build-loop")
    , ILdLoc 1, ILdcI4 10000, IBge (Label "rb-build-done")
    , ILdcI4 1, ILdLoc 1, ICall lcgSite, ILdcI4 20000, IRem, IStLoc 2
    , ILdLoc 2, ILdLoc 1, ILdLoc 0, ICall insertSite, IStLoc 0
    , ILdLoc 0, ILdcI4 1, IStFld nodeColorF
    , ILdLoc 1, ILdcI4 1, IAdd, IStLoc 1
    , IBr (Label "rb-build-loop")
    , ILabel (Label "rb-build-done")
    , ILdcI8 0, IStLoc 3
    , ILdcI4 0, IStLoc 4
    , ILabel (Label "rb-lookup-loop")
    , ILdLoc 4, ILdcI4 1000, IBge (Label "rb-lookup-done")
    , ILdcI4 1, ILdLoc 4, ICall lcgSite, ILdcI4 20000, IRem, IStLoc 2
    , ILdLoc 3, ILdLoc 2, ILdLoc 0, ICall lookupSite
    , IConv ConvI8, IAdd, IStLoc 3
    , ILdLoc 4, ILdcI4 1, IAdd, IStLoc 4
    , IBr (Label "rb-lookup-loop")
    , ILabel (Label "rb-lookup-done")
    , ILdLoc 0, ICall foldSite, ILdLoc 3, IAdd, IRet
    ]

rbNative :: String
rbNative = unlines
  [ "run :: Int64"
  , "run = fromIntegral (kernel 10000 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = print (kernel 10000 1)"
  , ""
  , "data Color = R | B deriving (Eq, Show)"
  , ""
  , "data Tree = E | T Color Tree Int Int Tree deriving (Show)"
  , ""
  , "balance :: Color -> Tree -> Int -> Int -> Tree -> Tree"
  , "balance B (T R (T R a xk xv b) yk yv c) zk zv d ="
  , "  T R (T B a xk xv b) yk yv (T B c zk zv d)"
  , "balance B (T R a xk xv (T R b yk yv c)) zk zv d ="
  , "  T R (T B a xk xv b) yk yv (T B c zk zv d)"
  , "balance B a xk xv (T R (T R b yk yv c) zk zv d) ="
  , "  T R (T B a xk xv b) yk yv (T B c zk zv d)"
  , "balance B a xk xv (T R b yk yv (T R c zk zv d)) ="
  , "  T R (T B a xk xv b) yk yv (T B c zk zv d)"
  , "balance col a xk xv b = T col a xk xv b"
  , ""
  , "insert :: Int -> Int -> Tree -> Tree"
  , "insert k v t = makeBlack (ins t)"
  , "  where"
  , "    ins E = T R E k v E"
  , "    ins (T col a xk xv b)"
  , "      | k < xk = balance col (ins a) xk xv b"
  , "      | k > xk = balance col a xk xv (ins b)"
  , "      | otherwise = T col a xk v b"
  , "    makeBlack (T _ a xk xv b) = T B a xk xv b"
  , "    makeBlack E = E"
  , ""
  , "lookupT :: Int -> Tree -> Maybe Int"
  , "lookupT _ E = Nothing"
  , "lookupT k (T _ a xk xv b)"
  , "  | k < xk = lookupT k a"
  , "  | k > xk = lookupT k b"
  , "  | otherwise = Just xv"
  , ""
  , "foldInorder :: (Int -> Int -> b -> b) -> b -> Tree -> b"
  , "foldInorder _ acc E = acc"
  , "foldInorder go acc (T _ a xk xv b) = foldInorder go (go xk xv (foldInorder go acc b)) a"
  , ""
  , "blackHeight :: Tree -> Int"
  , "blackHeight E = 0"
  , "blackHeight (T col a _ _ b)"
  , "  | col == R && (isRed a || isRed b) = -1"
  , "  | ha /= hb || ha < 0 = -1"
  , "  | otherwise = ha + (if col == B then 1 else 0)"
  , "  where"
  , "    ha = blackHeight a"
  , "    hb = blackHeight b"
  , "    isRed (T R _ _ _ _) = True"
  , "    isRed _ = False"
  , ""
  , "nextLCG :: Int -> Int -> Int"
  , "nextLCG s i ="
  , "  fromIntegral"
  , "    ((fromIntegral s * 1103515245 + 12345 + fromIntegral i * 1013904223)"
  , "      `mod` 2147483648 :: Integer)"
  , ""
  , "checkNoRedRed :: Tree -> Bool"
  , "checkNoRedRed E = True"
  , "checkNoRedRed (T col a _ _ b) ="
  , "  (col == B || not (isRedT a || isRedT b)) && checkNoRedRed a && checkNoRedRed b"
  , "  where"
  , "    isRedT (T R _ _ _ _) = True"
  , "    isRedT _ = False"
  , ""
  , "checkStrictlyOrdered :: [Int] -> Bool"
  , "checkStrictlyOrdered [] = True"
  , "checkStrictlyOrdered [_] = True"
  , "checkStrictlyOrdered (x : y : rest) = x < y && checkStrictlyOrdered (y : rest)"
  , ""
  , "kernel :: Int -> Int -> Int"
  , "kernel nkeys seed"
  , "  | blackHeight tree < 0 = error \"rb-tree-map: red/black invariant violation\""
  , "  | not (checkNoRedRed tree) = error \"rb-tree-map: red/red violation\""
  , "  | not (checkStrictlyOrdered inorderKeys) = error \"rb-tree-map: ordering violation\""
  , "  | otherwise = valuesSum + foldl' (+) 0 hits"
  , "  where"
  , "    keys_ = [nextLCG seed i `mod` (2 * nkeys) | i <- [0 .. nkeys - 1]]"
  , "    tree = foldl' (\\t (k, v) -> insert k v t) E (zip keys_ [0 ..])"
  , "    hits = [v | k <- take 1000 keys_, Just v <- [lookupT k tree]]"
  , "    inorderKeys = foldInorder (\\k _ acc -> k : acc) [] tree"
  , "    valuesSum = foldInorder (\\_ v acc -> v + acc) 0 tree"
  ]

rbKernel :: RealKernel
rbKernel =
  mkKernel "rb-tree-map" "default" "live-rb-tree-map-default" "44695368\n"
    [ isRedMethod, balanceMethod, insertMethod, lookupMethod
    , foldMethod, lcgMethod, rbRunMethod
    ] [nodeType] rbNative

-- ---------------------------------------------------------------------------
-- Corpus.
-- ---------------------------------------------------------------------------

-- | The 10 Tier-1 kernels: collatz, fib, tak, nqueens, tail-sum int64,
-- tail-sum integer-tail, higher-order-pap fusion, higher-order-pap
-- opaque-pap, thunk-sieve, rb-tree-map.
tier1Kernels :: [RealKernel]
tier1Kernels =
  [ collatzKernel
  , fibKernel
  , takKernel
  , nqueensKernel
  , tailSum64Kernel
  , tailSumIntegerKernel
  , fusionKernel
  , opaqueKernel
  , sieveKernel
  , rbKernel
  ]
