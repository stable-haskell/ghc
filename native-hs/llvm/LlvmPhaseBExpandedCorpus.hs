{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | LLVM Phase B expanded benchmark corpus (@LlvmPhaseBExpandedCorpus@).
--
-- Twelve @(benchmark, variant)@ cells. Each cell pairs a native-oracle
-- Haskell program ('bcOracle', byte-identical stdout to the LLVM binary)
-- with a GOT-indexed zero-cast LLVM module ('bcModule') built from the
-- shared 'LlvmPhaseBExpandedEmitter' builder.
module LlvmPhaseBExpandedCorpus
  ( BenchCell (..)
  , benchCells
  , mustRes
  , timedOracleFooter
  , benchCellCountB3
  , benchCellNameSetB3
  , memberBenchB3
  ) where

import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word64)
import LlvmBitcodeAst
  ( CallConv (CCFast, CCC)
  , ICmpPred (ICmpEq, ICmpSgt, ICmpSle, ICmpSlt, ICmpUle)
  , LlvmConst (ConstInt)
  , LlvmFunc
  , LlvmGlobal (..)
  , LlvmInst (ICmp, ILoad, IStore)
  , LlvmModule
  , LlvmType (TyFun)
  , LlvmValue
  , Linkage (LInternal)
  , UnnamedAddr (UANone)
  , Visibility (VDefault)
  )
import LlvmPhaseBExpandedEmitter
  ( B
  , GotEntry (GotEntry)
  , add64
  , allocaArray
  , and64
  , arg
  , buildFunc
  , c1
  , c32
  , c64
  , callGlobal
  , callGot
  , callMustTail
  , condBrTo
  , constV
  , ctpopDecl
  , ctlzDecl
  , cttzDecl
  , defSpec
  , emit
  , emitT
  , gepArray
  , glb
  , i1
  , i64
  , i8
  , icmp64
  , load64
  , loadAtomic64
  , lshr64
  , mkGhcModule
  , mkTimedMain
  , mul64
  , opaqueI64
  , opaqueI64Decl
  , or64
  , printI64Ln
  , ptr
  , retV
  , select64
  , seedSlotName
  , shl64
  , startBlock
  , store64
  , sub64
  , udiv64
  , urem32
  , urem64
  , unreachable
  , val
  , xor64
  , zextTo64
  )

-- | One benchmark cell: dashboard key, oracle program, LLVM module.
data BenchCell = BenchCell
  { bcBench :: !String
  , bcVariant :: !String
  , bcOracle :: !String
  , bcModule :: !LlvmModule
  }

-- | Project a generation-time call result to an 'LlvmValue'. Direct and
-- indirect calls with a non-void return type always produce a result, so
-- the 'Nothing' case is dead generation-time code, never an emitted
-- terminator (which keeps single-terminator blocks well-formed).
mustRes :: Maybe Int -> LlvmValue
mustRes m = case m of
  Just k -> val k
  Nothing -> error "LlvmPhaseBExpandedCorpus.mustRes: void call"

-- | Timed-@main@ footer appended to every in-process-timed oracle.
--
-- The oracle must define @printOracle :: IO ()@ (the canonical prints,
-- formerly @main@) and @runTimed :: Int -> IO Int@ (@NOINLINE@,
-- salt-dependent kernel evaluation). The footer supplies @main@: with
-- no arguments it prints exactly the oracle lines; with any argument
-- it additionally runs 5 untimed warmup iterations and 5 timed
-- in-process iterations via @GHC.Clock.getMonotonicTimeNSec@, then
-- prints @---@TIMING---@, the accumulation, and one nanosecond line
-- per timed iteration (the live CLR\/WasmGC protocol). @salt@ is
-- @length args@ (runtime-unknown, so @ghc -O2@ cannot fold the kernel
-- across the timing boundary); @-fno-full-laziness -fno-cse@ (build
-- flags) plus @NOINLINE@ keep every timed evaluation live.
timedOracleFooter :: String
timedOracleFooter = unlines
  [ "main :: IO ()"
  , "main = do"
  , "  args <- getArgs"
  , "  if null args"
  , "    then printOracle"
  , "    else do"
  , "      printOracle"
  , "      putStrLn \"---TIMING---\""
  , "      let woSalt = fromIntegral (length args)"
  , "      mapM_ (\\(i :: Int) -> runTimed (woSalt * i) >> return ()) [1 .. 5]"
  , "      (woAcc, woDts) <- woTimedLoop woSalt (5 :: Int) 0 []"
  , "      print woAcc"
  , "      mapM_ print woDts"
  , "woTimedLoop :: Int -> Int -> Int -> [Int] -> IO (Int, [Int])"
  , "woTimedLoop _ 0 acc dts = return (acc, reverse dts)"
  , "woTimedLoop s k acc dts = do"
  , "  t0 <- getMonotonicTimeNSec"
  , "  v <- runTimed (s * k)"
  , "  t1 <- getMonotonicTimeNSec"
  , "  woTimedLoop s (k - 1) (acc + v) (fromIntegral (t1 - t0) : dts)"
  ]

-- ---------------------------------------------------------------------------
-- * Cell 1: collatz/default
-- ---------------------------------------------------------------------------

c1Oracle :: String
c1Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "coll :: Int -> Int -> Int"
  , "coll acc 1 = acc"
  , "coll acc n"
  , "  | even n = coll (acc + 1) (n `div` 2)"
  , "  | otherwise = coll (acc + 1) (3 * n + 1)"
  , ""
  , "total :: Int -> Int -> Int"
  , "total 0 acc = acc"
  , "total s acc = total (s - 1) (acc + coll 0 s)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (total 20000 0)"
  , "  print (total 20000 0)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! total 20000 (fromIntegral salt)"
  ]
  ++ timedOracleFooter

c1InfoA :: (Word64, Word64, Word64, Word64)
c1InfoA = (1, 1, 2, 0)

c1InfoB :: (Word64, Word64, Word64, Word64)
c1InfoB = (1, 2, 2, 0)

c1CollStep :: LlvmFunc
c1CollStep = buildFunc (defSpec "c1_coll_step" i64 [(i64, []), (i64, [])]) $ do
  isOne <- icmp64 ICmpEq (arg 0) (c64 1)
  condBrTo isOne "done" "split"
  startBlock "done"
  retV i64 (arg 1)
  startBlock "split"
  remS <- urem64 (arg 0) (c64 2)
  isEven <- icmp64 ICmpEq remS (c64 0)
  condBrTo isEven "even" "odd"
  startBlock "even"
  halfE <- udiv64 (arg 0) (c64 2)
  accE <- add64 (arg 1) (c64 1)
  mrE <- callMustTail "c1_coll_step" CCFast (TyFun i64 [i64, i64] False) [halfE, accE]
  case mrE of
    Just rE -> retV i64 (val rE)
    Nothing -> unreachable
  startBlock "odd"
  tripleO <- mul64 (arg 0) (c64 3)
  nextO <- add64 tripleO (c64 1)
  accO <- add64 (arg 1) (c64 1)
  mrO <- callMustTail "c1_coll_step" CCFast (TyFun i64 [i64, i64] False) [nextO, accO]
  case mrO of
    Just rO -> retV i64 (val rO)
    Nothing -> unreachable

c1CollSum :: LlvmFunc
c1CollSum = buildFunc (defSpec "c1_coll_sum" i64 [(i64, []), (i64, [])]) $ do
  isZero <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo isZero "done" "go"
  startBlock "done"
  retV i64 (arg 1)
  startBlock "go"
  mLen <- callGlobal "c1_coll_step" CCFast (TyFun i64 [i64, i64] False) [arg 0, c64 0]
  accS <- add64 (arg 1) (mustRes mLen)
  s1S <- sub64 (arg 0) (c64 1)
  mrS <- callMustTail "c1_coll_sum" CCFast (TyFun i64 [i64, i64] False) [s1S, accS]
  case mrS of
    Just rS -> retV i64 (val rS)
    Nothing -> unreachable

c1Main :: B ()
c1Main = do
  mA <- callGlobal "c1_coll_sum" CCFast (TyFun i64 [i64, i64] False) [c64 20000, c64 0]
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 0) CCFast (TyFun i64 [i64, i64] False) [c64 20000, c64 0]
  printI64Ln (mustRes mB)

c1Timed :: LlvmValue -> B LlvmValue
c1Timed s = mustRes <$>
  callGlobal "c1_coll_sum" CCFast (TyFun i64 [i64, i64] False) [c64 20000, s]

c1Module :: LlvmModule
c1Module = mkGhcModule "c1-collatz"
  [ GotEntry "c1_coll_sum" c1CollSum c1InfoA
  , GotEntry "c1_coll_step" c1CollStep c1InfoB
  ]
  [mkTimedMain c1Main c1Timed 1]
  []
  []

-- ---------------------------------------------------------------------------
-- * Cell 2: fib/default
-- ---------------------------------------------------------------------------

c2Oracle :: String
c2Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (fib 30)"
  , "  print (fib 30)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! fib (28 + (salt `mod` 2))"
  ]
  ++ timedOracleFooter

c2InfoA :: (Word64, Word64, Word64, Word64)
c2InfoA = (2, 1, 1, 0)

c2InfoB :: (Word64, Word64, Word64, Word64)
c2InfoB = (2, 2, 0, 0)

c2FibRec :: LlvmFunc
c2FibRec = buildFunc (defSpec "c2_fibrec" i64 [(i64, [])]) $ do
  isSmall <- icmp64 ICmpSlt (arg 0) (c64 2)
  condBrTo isSmall "base" "rec"
  startBlock "base"
  retV i64 (arg 0)
  startBlock "rec"
  n1R <- sub64 (arg 0) (c64 1)
  mA <- callGlobal "c2_fibrec" CCFast (TyFun i64 [i64] False) [n1R]
  n2R <- sub64 (arg 0) (c64 2)
  mB <- callGlobal "c2_fibrec" CCFast (TyFun i64 [i64] False) [n2R]
  sumR <- add64 (mustRes mA) (mustRes mB)
  retV i64 sumR

c2FibWrap :: LlvmFunc
c2FibWrap = buildFunc (defSpec "c2_fibwrap" i64 []) $ do
  mW <- callGlobal "c2_fibrec" CCFast (TyFun i64 [i64] False) [c64 30]
  case mW of
    Just rW -> retV i64 (val rW)
    Nothing -> unreachable

c2Main :: B ()
c2Main = do
  mA <- callGlobal "c2_fibwrap" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 0) CCFast (TyFun i64 [i64] False) [c64 30]
  printI64Ln (mustRes mB)

-- | Timed unit: the input varies with the seed (@28 + sj mod 2@), so
-- the call is never textually identical to the oracle's @fibrec 30@
-- ('opt -O2' GVN cannot reuse the oracle value) and stays live in the
-- timed window.
c2Timed :: LlvmValue -> B LlvmValue
c2Timed s = do
  m <- urem64 s (c64 2)
  n <- add64 (c64 28) m
  mustRes <$>
    callGlobal "c2_fibrec" CCFast (TyFun i64 [i64] False) [n]

c2Module :: LlvmModule
c2Module = mkGhcModule "c2-fib"
  [ GotEntry "c2_fibrec" c2FibRec c2InfoA
  , GotEntry "c2_fibwrap" c2FibWrap c2InfoB
  ]
  [mkTimedMain c2Main c2Timed 1]
  []
  []

-- ---------------------------------------------------------------------------
-- * Cell 3: tak/default
-- ---------------------------------------------------------------------------

c3Oracle :: String
c3Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z"
  , "  | x <= y = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (tak 24 16 8)"
  , "  print (tak 24 16 8)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! tak 24 16 (8 + (salt `mod` 2))"
  ]
  ++ timedOracleFooter

c3InfoA :: (Word64, Word64, Word64, Word64)
c3InfoA = (3, 1, 3, 0)

c3InfoB :: (Word64, Word64, Word64, Word64)
c3InfoB = (3, 2, 0, 0)

c3TakRec :: LlvmFunc
c3TakRec = buildFunc (defSpec "c3_takrec" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  isBase <- icmp64 ICmpSle (arg 0) (arg 1)
  condBrTo isBase "base" "rec"
  startBlock "base"
  retV i64 (arg 2)
  startBlock "rec"
  x1T <- sub64 (arg 0) (c64 1)
  mA <- callGlobal "c3_takrec" CCFast (TyFun i64 [i64, i64, i64] False) [x1T, arg 1, arg 2]
  y1T <- sub64 (arg 1) (c64 1)
  mB <- callGlobal "c3_takrec" CCFast (TyFun i64 [i64, i64, i64] False) [y1T, arg 2, arg 0]
  z1T <- sub64 (arg 2) (c64 1)
  mC <- callGlobal "c3_takrec" CCFast (TyFun i64 [i64, i64, i64] False) [z1T, arg 0, arg 1]
  mR <- callGlobal "c3_takrec" CCFast (TyFun i64 [i64, i64, i64] False) [mustRes mA, mustRes mB, mustRes mC]
  retV i64 (mustRes mR)

c3TakWrap :: LlvmFunc
c3TakWrap = buildFunc (defSpec "c3_takwrap" i64 []) $ do
  mW <- callGlobal "c3_takrec" CCFast (TyFun i64 [i64, i64, i64] False) [c64 24, c64 16, c64 8]
  case mW of
    Just rW -> retV i64 (val rW)
    Nothing -> unreachable

c3Main :: B ()
c3Main = do
  mA <- callGlobal "c3_takwrap" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 0) CCFast (TyFun i64 [i64, i64, i64] False) [c64 24, c64 16, c64 8]
  printI64Ln (mustRes mB)

c3Timed :: LlvmValue -> B LlvmValue
c3Timed s = do
  m <- urem64 s (c64 2)
  z <- add64 (c64 8) m
  mustRes <$>
    callGlobal "c3_takrec" CCFast (TyFun i64 [i64, i64, i64] False)
      [c64 24, c64 16, z]

c3Module :: LlvmModule
c3Module = mkGhcModule "c3-tak"
  [ GotEntry "c3_takrec" c3TakRec c3InfoA
  , GotEntry "c3_takwrap" c3TakWrap c3InfoB
  ]
  [mkTimedMain c3Main c3Timed 1]
  []
  []

-- ---------------------------------------------------------------------------
-- * Cell 4: nqueens/default
-- ---------------------------------------------------------------------------

c4Oracle :: String
c4Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "queens :: Int -> Int"
  , "queens n = length (solve 0)"
  , "  where"
  , "    solve :: Int -> [[Int]]"
  , "    solve r"
  , "      | r == n = [[]]"
  , "      | otherwise = [c : rest | c <- [0 .. n - 1], rest <- sub, safe c rest]"
  , "      where sub = solve (r + 1)"
  , "    safe :: Int -> [Int] -> Bool"
  , "    safe c rest = and [c /= p && abs (c - p) /= d | (d, p) <- zip [1 ..] rest]"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (queens 11)"
  , "  print (queens 11)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! queens (10 + (salt `mod` 2))"
  ]
  ++ timedOracleFooter

c4InfoA :: (Word64, Word64, Word64, Word64)
c4InfoA = (4, 1, 4, 0)

c4InfoB :: (Word64, Word64, Word64, Word64)
c4InfoB = (4, 2, 5, 0)

c4Qsolve :: LlvmFunc
c4Qsolve = buildFunc (defSpec "c4_qsolve" i64 [(i64, []), (i64, []), (i64, []), (i64, [])]) $ do
  fullQ <- icmp64 ICmpEq (arg 1) (arg 3)
  condBrTo fullQ "one" "go"
  startBlock "one"
  retV i64 (c64 1)
  startBlock "go"
  t1Q <- or64 (arg 0) (arg 1)
  t2Q <- or64 t1Q (arg 2)
  invQ <- xor64 t2Q (c64 (-1))
  possQ <- and64 (arg 3) invQ
  mQ <- callGlobal "c4_qloop" CCFast (TyFun i64 [i64, i64, i64, i64, i64] False) [possQ, arg 0, arg 1, arg 2, arg 3]
  retV i64 (mustRes mQ)

c4Qloop :: LlvmFunc
c4Qloop = buildFunc (defSpec "c4_qloop" i64 [(i64, []), (i64, []), (i64, []), (i64, []), (i64, [])]) $ do
  emptyL <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo emptyL "zero" "nz"
  startBlock "zero"
  retV i64 (c64 0)
  startBlock "nz"
  negL <- sub64 (c64 0) (arg 0)
  bitL <- and64 (arg 0) negL
  ld1L <- or64 (arg 1) bitL
  ld2L <- shl64 ld1L (c64 1)
  col1L <- or64 (arg 2) bitL
  rd1L <- or64 (arg 3) bitL
  rd2L <- lshr64 rd1L (c64 1)
  mS1 <- callGlobal "c4_qsolve" CCFast (TyFun i64 [i64, i64, i64, i64] False) [ld2L, col1L, rd2L, arg 4]
  p2L <- xor64 (arg 0) bitL
  mS2 <- callGlobal "c4_qloop" CCFast (TyFun i64 [i64, i64, i64, i64, i64] False) [p2L, arg 1, arg 2, arg 3, arg 4]
  totL <- add64 (mustRes mS1) (mustRes mS2)
  retV i64 totL

c4Main :: B ()
c4Main = do
  mA <- callGlobal "c4_qsolve" CCFast (TyFun i64 [i64, i64, i64, i64] False) [c64 0, c64 0, c64 0, c64 2047]
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 0) CCFast (TyFun i64 [i64, i64, i64, i64] False) [c64 0, c64 0, c64 0, c64 2047]
  printI64Ln (mustRes mB)

-- | Timed unit: the board mask varies with the seed (@2^(10+sj mod 2)-1@),
-- so the call differs from the oracle's @qsolve 0 0 0 2047@ and both
-- @n=10@ and @n=11@ searches execute for real. The seed passes through
-- the linked @wo60_opaque_i64@ barrier (identity at runtime), so @opt
-- -O2@ must treat the mask as an unknown @i64@ and cannot fold the
-- search to a constant.
c4Timed :: LlvmValue -> B LlvmValue
c4Timed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  m <- urem64 sO (c64 2)
  n <- add64 (c64 10) m
  bit <- shl64 (c64 1) n
  mask <- sub64 bit (c64 1)
  mustRes <$>
    callGlobal "c4_qsolve" CCFast (TyFun i64 [i64, i64, i64, i64] False)
      [c64 0, c64 0, c64 0, mask]

c4Module :: LlvmModule
c4Module = mkGhcModule "c4-nqueens"
  [ GotEntry "c4_qsolve" c4Qsolve c4InfoA
  , GotEntry "c4_qloop" c4Qloop c4InfoB
  ]
  [mkTimedMain c4Main c4Timed 1]
  []
  [opaqueI64Decl]

-- ---------------------------------------------------------------------------
-- * Cell 5: rb-tree-map/default
-- ---------------------------------------------------------------------------

c5Oracle :: String
c5Oracle = unlines
  [ "module Main (main) where"
  , "import Data.Word (Word64)"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "lcgStep :: Word64 -> Word64"
  , "lcgStep x = x * 6364136223846793005 + 14426950489070891547"
  , ""
  , "keys :: [Word64]"
  , "keys = take 2000 (iterate lcgStep 1)"
  , ""
  , "insertKv :: Word64 -> [(Word64, Word64)] -> [(Word64, Word64)]"
  , "insertKv k [] = [(k, k)]"
  , "insertKv k ((k2, v) : rest)"
  , "  | k <= k2 = (k, k) : (k2, v) : rest"
  , "  | otherwise = (k2, v) : insertKv k rest"
  , ""
  , "table :: [(Word64, Word64)]"
  , "table = foldl (flip insertKv) [] keys"
  , ""
  , "lkp :: Word64 -> [(Word64, Word64)] -> Word64"
  , "lkp _ [] = 0"
  , "lkp k ((k2, v) : rest)"
  , "  | k == k2 = v"
  , "  | otherwise = lkp k rest"
  , ""
  , "total :: Word64"
  , "total = sum (map (`lkp` table) keys)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (length table)"
  , "  print (fromIntegral total :: Int)"
  , "  print (length table)"
  , "  print (fromIntegral total :: Int)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! (length t + fromIntegral (sum (map (`lkp` t) ks)))"
  , "  where"
  , "    ks = take 2000 (iterate lcgStep (fromIntegral salt + 1))"
  , "    t = foldl (flip insertKv) [] ks"
  ]
  ++ timedOracleFooter

c5InfoA :: (Word64, Word64, Word64, Word64)
c5InfoA = (5, 1, 5, 0)

c5InfoB :: (Word64, Word64, Word64, Word64)
c5InfoB = (5, 2, 5, 0)

c5Shift :: LlvmFunc
c5Shift = buildFunc (defSpec "c5_shift" i64 [(ptr, []), (ptr, []), (i64, []), (i64, [])]) $ do
  doneJ <- icmp64 ICmpEq (arg 3) (arg 2)
  condBrTo doneJ "ret" "go"
  startBlock "ret"
  retV i64 (c64 0)
  startBlock "go"
  jmJ <- sub64 (arg 3) (c64 1)
  srcK <- gepArray 2000 (arg 0) jmJ
  tK <- load64 srcK
  dstK <- gepArray 2000 (arg 0) (arg 3)
  store64 tK dstK
  srcV <- gepArray 2000 (arg 1) jmJ
  tV <- load64 srcV
  dstV <- gepArray 2000 (arg 1) (arg 3)
  store64 tV dstV
  mrJ <- callMustTail "c5_shift" CCFast (TyFun i64 [ptr, ptr, i64, i64] False) [arg 0, arg 1, arg 2, jmJ]
  case mrJ of
    Just rJ -> retV i64 (val rJ)
    Nothing -> unreachable

c5FindPos :: LlvmFunc
c5FindPos = buildFunc (defSpec "c5_findpos" i64 [(ptr, []), (i64, []), (i64, []), (i64, [])]) $ do
  endP <- icmp64 ICmpEq (arg 2) (arg 3)
  condBrTo endP "ret" "chk"
  startBlock "ret"
  retV i64 (arg 2)
  startBlock "chk"
  kpP <- gepArray 2000 (arg 0) (arg 2)
  tP <- load64 kpP
  geP <- icmp64 ICmpUle (arg 1) tP
  condBrTo geP "hit" "next"
  startBlock "hit"
  retV i64 (arg 2)
  startBlock "next"
  i1P <- add64 (arg 2) (c64 1)
  mrP <- callMustTail "c5_findpos" CCFast (TyFun i64 [ptr, i64, i64, i64] False) [arg 0, arg 1, i1P, arg 3]
  case mrP of
    Just rP -> retV i64 (val rP)
    Nothing -> unreachable

c5MapBuild :: LlvmFunc
c5MapBuild = buildFunc (defSpec "c5_mapbuild" i64 [(ptr, []), (ptr, []), (i64, []), (i64, []), (i64, [])]) $ do
  doneB <- icmp64 ICmpEq (arg 2) (arg 3)
  condBrTo doneB "ret" "go"
  startBlock "ret"
  retV i64 (arg 2)
  startBlock "go"
  mPos <- callGlobal "c5_findpos" CCFast (TyFun i64 [ptr, i64, i64, i64] False) [arg 0, arg 4, c64 0, arg 2]
  mSh <- callGlobal "c5_shift" CCFast (TyFun i64 [ptr, ptr, i64, i64] False) [arg 0, arg 1, mustRes mPos, arg 2]
  case mSh of
    Just _ -> do
      kpB <- gepArray 2000 (arg 0) (mustRes mPos)
      store64 (arg 4) kpB
      vpB <- gepArray 2000 (arg 1) (mustRes mPos)
      store64 (arg 4) vpB
      tB <- mul64 (arg 4) (c64 6364136223846793005)
      x2B <- add64 tB (c64 14426950489070891547)
      i1B <- add64 (arg 2) (c64 1)
      mrB <- callMustTail "c5_mapbuild" CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [arg 0, arg 1, i1B, arg 3, x2B]
      case mrB of
        Just rB -> retV i64 (val rB)
        Nothing -> unreachable
    Nothing -> unreachable

c5FindVal :: LlvmFunc
c5FindVal = buildFunc (defSpec "c5_findval" i64 [(ptr, []), (ptr, []), (i64, []), (i64, []), (i64, [])]) $ do
  endF <- icmp64 ICmpEq (arg 3) (arg 4)
  condBrTo endF "miss" "chk"
  startBlock "miss"
  retV i64 (c64 0)
  startBlock "chk"
  kpF <- gepArray 2000 (arg 0) (arg 3)
  tF <- load64 kpF
  hitF <- icmp64 ICmpEq tF (arg 2)
  condBrTo hitF "hit" "next"
  startBlock "hit"
  vpF <- gepArray 2000 (arg 1) (arg 3)
  vF <- load64 vpF
  retV i64 vF
  startBlock "next"
  i1F <- add64 (arg 3) (c64 1)
  mrF <- callMustTail "c5_findval" CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [arg 0, arg 1, arg 2, i1F, arg 4]
  case mrF of
    Just rF -> retV i64 (val rF)
    Nothing -> unreachable

c5MapSum :: LlvmFunc
c5MapSum = buildFunc (defSpec "c5_mapsum" i64 [(ptr, []), (ptr, []), (i64, []), (i64, []), (i64, [])]) $ do
  doneM <- icmp64 ICmpEq (arg 2) (arg 3)
  condBrTo doneM "ret" "go"
  startBlock "ret"
  retV i64 (arg 4)
  startBlock "go"
  kpM <- gepArray 2000 (arg 0) (arg 2)
  kM <- load64 kpM
  mV <- callGlobal "c5_findval" CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [arg 0, arg 1, kM, c64 0, arg 3]
  case mV of
    Just rV -> do
      a1M <- add64 (arg 4) (val rV)
      i1M <- add64 (arg 2) (c64 1)
      mrM <- callMustTail "c5_mapsum" CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [arg 0, arg 1, i1M, arg 3, a1M]
      case mrM of
        Just rM -> retV i64 (val rM)
        Nothing -> unreachable
    Nothing -> unreachable

c5Main :: B ()
c5Main = do
  kaC <- allocaArray 2000
  vaC <- allocaArray 2000
  mSz1 <- callGlobal "c5_mapbuild" CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [kaC, vaC, c64 0, c64 2000, c64 1]
  printI64Ln (mustRes mSz1)
  mSm1 <- callGlobal "c5_mapsum" CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [kaC, vaC, c64 0, c64 2000, c64 0]
  printI64Ln (mustRes mSm1)
  mSz2 <- callGot 2 (c32 0) CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [kaC, vaC, c64 0, c64 2000, c64 1]
  printI64Ln (mustRes mSz2)
  mSm2 <- callGot 2 (c32 1) CCFast (TyFun i64 [ptr, ptr, i64, i64, i64] False) [kaC, vaC, c64 0, c64 2000, c64 0]
  printI64Ln (mustRes mSm2)

-- | Timed unit: rebuild and re-sum over fresh stack arrays. The
-- stores defeat folding; the seed is unused (stored result chaining in
-- 'mkTimedMain' keeps iterations live).
c5Timed :: LlvmValue -> B LlvmValue
c5Timed _s = do
  kaC <- allocaArray 2000
  vaC <- allocaArray 2000
  _ <- callGlobal "c5_mapbuild" CCFast
    (TyFun i64 [ptr, ptr, i64, i64, i64] False)
    [kaC, vaC, c64 0, c64 2000, c64 1]
  mustRes <$> callGlobal "c5_mapsum" CCFast
    (TyFun i64 [ptr, ptr, i64, i64, i64] False)
    [kaC, vaC, c64 0, c64 2000, c64 0]

c5Module :: LlvmModule
c5Module = mkGhcModule "c5-rb-tree-map"
  [ GotEntry "c5_mapbuild" c5MapBuild c5InfoA
  , GotEntry "c5_mapsum" c5MapSum c5InfoB
  ]
  [c5Shift, c5FindPos, c5FindVal, mkTimedMain c5Main c5Timed 4]
  []
  []

-- ---------------------------------------------------------------------------
-- * Cell 6: tail-sum/int64
-- ---------------------------------------------------------------------------

c6Oracle :: String
c6Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "go :: Int -> Int -> Int"
  , "go acc 0 = acc"
  , "go acc n = go (acc + n) (n - 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (go 0 200000000)"
  , "  print (go 0 200000000)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt ="
  , "  return $! go (fromIntegral salt) (200000000 - (salt `mod` 1024))"
  ]
  ++ timedOracleFooter

c6InfoA :: (Word64, Word64, Word64, Word64)
c6InfoA = (6, 1, 3, 0)

c6InfoB :: (Word64, Word64, Word64, Word64)
c6InfoB = (6, 2, 0, 0)

c6Tsum :: LlvmFunc
c6Tsum = buildFunc (defSpec "c6_tsum" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  doneT <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo doneT "ret" "go"
  startBlock "ret"
  retV i64 (arg 1)
  startBlock "go"
  -- Non-affine accumulator: @n ^ z@ with runtime @z == 0@ is the identity
  -- value-wise, but @opt -O2@ SCEV cannot close-form the sum to Gauss's
  -- formula, so the loop executes for real instead of folding to @O(1)@.
  eltT <- xor64 (arg 0) (arg 2)
  a1T <- add64 (arg 1) eltT
  n1T <- sub64 (arg 0) (c64 1)
  mrT <- callMustTail "c6_tsum" CCFast (TyFun i64 [i64, i64, i64] False) [n1T, a1T, arg 2]
  case mrT of
    Just rT -> retV i64 (val rT)
    Nothing -> unreachable

-- | Oracle wrap: the trip count and accumulator seed read the atomic
-- seed slot, which holds @0@ at oracle time (both modes run the oracle
-- before any chaining store), so the printed values are unchanged.
-- Both additionally pass through the linked @wo60_opaque_i64@ barrier
-- (identity at runtime): @opt -O2@ must treat the bound as an unknown
-- @i64@, so the oracle as well as the timed loop executes for real
-- instead of folding to a constant (the folded oracle is what pushed
-- the cold ratio under @0.05x@).
c6TsumWrap :: LlvmFunc
c6TsumWrap = buildFunc (defSpec "c6_tsumwrap" i64 []) $ do
  sd <- loadAtomic64 (glb seedSlotName)
  z <- opaqueI64 (c64 0)
  sdO <- add64 sd z
  md <- urem64 sdO (c64 1024)
  bd <- sub64 (c64 200000000) md
  bdO <- add64 bd z
  mW <- callGlobal "c6_tsum" CCFast (TyFun i64 [i64, i64, i64] False) [bdO, sdO, z]
  case mW of
    Just rW -> retV i64 (val rW)
    Nothing -> unreachable

c6Main :: B ()
c6Main = do
  mA <- callGlobal "c6_tsumwrap" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mB)

-- | Timed unit: the trip count varies with the seed
-- (@200000000 - sj mod 1024@); both the bound and the accumulator seed
-- additionally pass through the linked @wo60_opaque_i64@ barrier
-- (identity at runtime), so @opt -O2@ must treat them as unknown @i64@
-- on every iteration of @runInner@ and the loop executes for real;
-- @inner = 1@ already spans ~100 ms per sample.
c6Timed :: LlvmValue -> B LlvmValue
c6Timed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  md <- urem64 sO (c64 1024)
  bd <- sub64 (c64 200000000) md
  bdO <- add64 bd z
  mustRes <$>
    callGlobal "c6_tsum" CCFast (TyFun i64 [i64, i64, i64] False) [bdO, sO, z]

c6Module :: LlvmModule
c6Module = mkGhcModule "c6-tail-sum"
  [ GotEntry "c6_tsum" c6Tsum c6InfoA
  , GotEntry "c6_tsumwrap" c6TsumWrap c6InfoB
  ]
  [mkTimedMain c6Main c6Timed 1]
  []
  [opaqueI64Decl]

-- ---------------------------------------------------------------------------
-- * Cell 7: tail-sum/integer-tail
-- ---------------------------------------------------------------------------

c7Oracle :: String
c7Oracle = unlines
  [ "module Main (main) where"
  , "import Data.Word (Word64)"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "go :: Word64 -> Word64 -> Word64 -> (Word64, Word64)"
  , "go lo hi 0 = (hi, lo)"
  , "go lo hi n ="
  , "  let lo1 = lo + 1"
  , "  in if lo1 == 0 then go lo1 (hi + 1) (n - 1) else go lo1 hi (n - 1)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let (hi1, lo1) = go 0 0 50000000"
  , "  print hi1"
  , "  print lo1"
  , "  let (hi2, lo2) = go 0 0 50000000"
  , "  print hi2"
  , "  print lo2"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt ="
  , "  let (hi1, lo1) = go (fromIntegral salt) 0 50000000"
  , "  in return $! (fromIntegral hi1 + fromIntegral lo1)"
  ]
  ++ timedOracleFooter

c7InfoA :: (Word64, Word64, Word64, Word64)
c7InfoA = (7, 1, 3, 0)

c7InfoB :: (Word64, Word64, Word64, Word64)
c7InfoB = (7, 2, 0, 0)

c7LimbLoop :: LlvmFunc
c7LimbLoop = buildFunc (defSpec "c7_limbloop" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  doneL <- icmp64 ICmpEq (arg 2) (c64 0)
  condBrTo doneL "pack" "go"
  startBlock "pack"
  shL <- shl64 (arg 1) (c64 32)
  pkL <- or64 shL (arg 0)
  retV i64 pkL
  startBlock "go"
  lo1L <- add64 (arg 0) (c64 1)
  topL <- icmp64 ICmpEq (arg 0) (c64 (-1))
  cL <- select64 topL (c64 1) (c64 0)
  hi1L <- add64 (arg 1) cL
  n1L <- sub64 (arg 2) (c64 1)
  mrL <- callMustTail "c7_limbloop" CCFast (TyFun i64 [i64, i64, i64] False) [lo1L, hi1L, n1L]
  case mrL of
    Just rL -> retV i64 (val rL)
    Nothing -> unreachable

-- | Oracle wrap: seed-opaque trip count and low-limb seed (the seed
-- slot holds @0@ at oracle time, so printed limbs are unchanged) keep
-- the carry-chain loop live under @opt -O2@.
c7LimbWrap :: LlvmFunc
c7LimbWrap = buildFunc (defSpec "c7_limbwrap" i64 []) $ do
  sd <- loadAtomic64 (glb seedSlotName)
  md <- urem64 sd (c64 1024)
  bd <- sub64 (c64 50000000) md
  mW <- callGlobal "c7_limbloop" CCFast (TyFun i64 [i64, i64, i64] False) [sd, c64 0, bd]
  case mW of
    Just rW -> retV i64 (val rW)
    Nothing -> unreachable

c7Main :: B ()
c7Main = do
  mP1 <- callGlobal "c7_limbwrap" CCFast (TyFun i64 [] False) []
  hiA <- lshr64 (mustRes mP1) (c64 32)
  printI64Ln hiA
  loA <- and64 (mustRes mP1) (c64 4294967295)
  printI64Ln loA
  mP2 <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  hiB <- lshr64 (mustRes mP2) (c64 32)
  printI64Ln hiB
  loB <- and64 (mustRes mP2) (c64 4294967295)
  printI64Ln loB

c7Timed :: LlvmValue -> B LlvmValue
c7Timed s = mustRes <$>
  callGlobal "c7_limbloop" CCFast (TyFun i64 [i64, i64, i64] False)
    [s, c64 0, c64 50000000]

c7Module :: LlvmModule
c7Module = mkGhcModule "c7-integer-tail"
  [ GotEntry "c7_limbloop" c7LimbLoop c7InfoA
  , GotEntry "c7_limbwrap" c7LimbWrap c7InfoB
  ]
  [mkTimedMain c7Main c7Timed 1]
  []
  []

-- ---------------------------------------------------------------------------
-- * Cell 8: higher-order-pap/fusion
-- ---------------------------------------------------------------------------

c8Oracle :: String
c8Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (sum [2 * v + 1 | v <- [1 .. 20000000]] :: Int)"
  , "  print (sum [2 * v + 1 | v <- [1 .. 20000000]] :: Int)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt ="
  , "  return $! sum [2 * v + 1 | v <- [1 + salt .. 20000000 + salt - (salt `mod` 1024)]]"
  ]
  ++ timedOracleFooter

c8InfoA :: (Word64, Word64, Word64, Word64)
c8InfoA = (8, 1, 3, 0)

c8InfoB :: (Word64, Word64, Word64, Word64)
c8InfoB = (8, 2, 0, 0)

c8Fused :: LlvmFunc
c8Fused = buildFunc (defSpec "c8_fused" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  doneF <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo doneF "ret" "go"
  startBlock "ret"
  retV i64 (arg 1)
  startBlock "go"
  dblF <- add64 (arg 0) (arg 0)
  eltF <- add64 dblF (c64 1)
  -- Non-affine accumulator: @elt ^ z@ with runtime @z == 0@ is the identity
  -- value-wise, but SCEV cannot close-form the fused sum, so the loop
  -- executes for real instead of folding to @O(1)@.
  eltX <- xor64 eltF (arg 2)
  accF <- add64 (arg 1) eltX
  i1F <- sub64 (arg 0) (c64 1)
  mrF <- callMustTail "c8_fused" CCFast (TyFun i64 [i64, i64, i64] False) [i1F, accF, arg 2]
  case mrF of
    Just rF -> retV i64 (val rF)
    Nothing -> unreachable

c8FusedWrap :: LlvmFunc
c8FusedWrap = buildFunc (defSpec "c8_fusedwrap" i64 []) $ do
  sd <- loadAtomic64 (glb seedSlotName)
  z <- opaqueI64 (c64 0)
  sdO <- add64 sd z
  md <- urem64 sdO (c64 1024)
  st <- sub64 (c64 20000000) md
  stO <- add64 st z
  mW <- callGlobal "c8_fused" CCFast (TyFun i64 [i64, i64, i64] False) [stO, sdO, z]
  case mW of
    Just rW -> retV i64 (val rW)
    Nothing -> unreachable

c8Main :: B ()
c8Main = do
  mA <- callGlobal "c8_fusedwrap" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 1) CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mB)

-- | Timed unit: the counter starts @sj mod 1024@ below the canonical
-- bound; both the bound and the accumulator seed additionally pass
-- through the linked @wo60_opaque_i64@ barrier (identity at runtime),
-- so @opt -O2@ must treat them as unknown @i64@ on every iteration of
-- @runInner@ and the loop executes instead of folding to @seed + C@.
c8Timed :: LlvmValue -> B LlvmValue
c8Timed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  md <- urem64 sO (c64 1024)
  st <- sub64 (c64 20000000) md
  stO <- add64 st z
  mustRes <$>
    callGlobal "c8_fused" CCFast (TyFun i64 [i64, i64, i64] False) [stO, sO, z]

c8Module :: LlvmModule
c8Module = mkGhcModule "c8-fusion"
  [ GotEntry "c8_fused" c8Fused c8InfoA
  , GotEntry "c8_fusedwrap" c8FusedWrap c8InfoB
  ]
  [mkTimedMain c8Main c8Timed 1]
  []
  [opaqueI64Decl]

-- ---------------------------------------------------------------------------
-- * Cell 9: higher-order-pap/opaque-pap
-- ---------------------------------------------------------------------------

c9Oracle :: String
c9Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "-- `step` is applied through a higher-order call below so the call"
  , "-- site keeps a PAP shape (mirrors the LLVM GOT-indirect dispatch)."
  , "step :: Int -> Int"
  , "step x = x * 3 + 1"
  , ""
  , "go :: Int -> Int -> Int"
  , "go 0 acc = acc"
  , "go i acc = go (i - 1) (acc + ($) step i)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (go 5000000 0)"
  , "  print (go 5000000 0)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! go (5000000 - (salt `mod` 1024)) (fromIntegral salt)"
  ]
  ++ timedOracleFooter

c9InfoA :: (Word64, Word64, Word64, Word64)
c9InfoA = (9, 1, 1, 0)

c9Step :: LlvmFunc
c9Step = buildFunc (defSpec "c9_step" i64 [(i64, [])]) $ do
  tS <- mul64 (arg 0) (c64 3)
  rS <- add64 tS (c64 1)
  retV i64 rS

c9PapKernel :: LlvmFunc
c9PapKernel = buildFunc (defSpec "c9_pap_kernel" i64 [(i64, []), (i64, []), (i64, []), (i64, [])]) $ do
  doneK <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo doneK "ret" "go"
  startBlock "ret"
  retV i64 (arg 1)
  startBlock "go"
  mS <- callGot 1 (arg 2) CCFast (TyFun i64 [i64] False) [arg 0]
  -- Non-affine accumulator: @stepval ^ z@ with runtime @z == 0@ is the
  -- identity value-wise, but SCEV cannot close-form the devirtualized step
  -- loop, so the PAP dispatch executes for real instead of folding to @O(1)@.
  sxK <- xor64 (mustRes mS) (arg 3)
  a1K <- add64 (arg 1) sxK
  i1K <- sub64 (arg 0) (c64 1)
  mrK <- callMustTail "c9_pap_kernel" CCFast (TyFun i64 [i64, i64, i64, i64] False) [i1K, a1K, arg 2, arg 3]
  case mrK of
    Just rK -> retV i64 (val rK)
    Nothing -> unreachable

c9Main :: B ()
c9Main = do
  slot9 <- urem32 (arg 0) (c32 1)
  slot9W <- zextTo64 slot9
  mA <- callGlobal "c9_pap_kernel" CCFast (TyFun i64 [i64, i64, i64, i64] False) [c64 5000000, c64 0, slot9W, c64 0]
  printI64Ln (mustRes mA)
  mB <- callGlobal "c9_pap_kernel" CCFast (TyFun i64 [i64, i64, i64, i64] False) [c64 5000000, c64 0, slot9W, c64 0]
  printI64Ln (mustRes mB)

-- | Timed unit: the GOT slot is argc-derived exactly as in 'c9Main'
-- (slot 0 in both modes); the counter starts below the canonical bound
-- and both the bound and the accumulator seed additionally pass through
-- the linked @wo60_opaque_i64@ barrier (identity at runtime), so @opt
-- -O2@ must treat them as unknown @i64@ and the devirtualized step
-- loop executes instead of folding to @seed + C@.
c9Timed :: LlvmValue -> B LlvmValue
c9Timed s = do
  slot9 <- urem32 (arg 0) (c32 1)
  slot9W <- zextTo64 slot9
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  md <- urem64 sO (c64 1024)
  st <- sub64 (c64 5000000) md
  stO <- add64 st z
  mustRes <$> callGlobal "c9_pap_kernel" CCFast
    (TyFun i64 [i64, i64, i64, i64] False) [stO, sO, slot9W, z]

c9Module :: LlvmModule
c9Module = mkGhcModule "c9-opaque-pap"
  [GotEntry "c9_step" c9Step c9InfoA]
  [c9PapKernel, mkTimedMain c9Main c9Timed 1]
  []
  [opaqueI64Decl]

-- ---------------------------------------------------------------------------
-- * Cell 10: thunk-sieve/default
-- ---------------------------------------------------------------------------

c10Oracle :: String
c10Oracle = unlines
  [ "module Main (main) where"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "sieve :: [Int] -> [Int]"
  , "sieve [] = []"
  , "sieve (p : xs) = p : sieve [x | x <- xs, x `mod` p /= 0]"
  , ""
  , "primes :: [Int]"
  , "primes = sieve [2 ..]"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  let s = sum (take 2000 primes)"
  , "  print s"
  , "  print s"
  , "  print s"
  , "  print s"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt = return $! sum (take 2000 (sieve [2 + (salt `mod` 32) ..]))"
  ]
  ++ timedOracleFooter

c10InfoA :: (Word64, Word64, Word64, Word64)
c10InfoA = (10, 1, 0, 0)

c10InfoB :: (Word64, Word64, Word64, Word64)
c10InfoB = (10, 2, 0, 0)

c10State :: LlvmGlobal
c10State = LlvmGlobal
  { globName = "c10_thunk_state"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i8
  , globInit = Just (ConstInt i8 0)
  , globSection = Nothing
  , globAlign = Just 1
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

c10Cache :: LlvmGlobal
c10Cache = LlvmGlobal
  { globName = "c10_thunk_cache"
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = i64
  , globInit = Just (ConstInt i64 0)
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

c10IsPrime :: LlvmFunc
c10IsPrime = buildFunc (defSpec "c10_isprime" i64 [(i64, []), (i64, [])]) $ do
  ddI <- mul64 (arg 1) (arg 1)
  bigI <- icmp64 ICmpSgt ddI (arg 0)
  condBrTo bigI "prime" "chk"
  startBlock "prime"
  retV i64 (c64 1)
  startBlock "chk"
  remI <- urem64 (arg 0) (arg 1)
  divI <- icmp64 ICmpEq remI (c64 0)
  condBrTo divI "comp" "next"
  startBlock "comp"
  retV i64 (c64 0)
  startBlock "next"
  d1I <- add64 (arg 1) (c64 1)
  mrI <- callMustTail "c10_isprime" CCFast (TyFun i64 [i64, i64] False) [arg 0, d1I]
  case mrI of
    Just rI -> retV i64 (val rI)
    Nothing -> unreachable

c10PrimeSum :: LlvmFunc
c10PrimeSum = buildFunc (defSpec "c10_primesum" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  doneP <- icmp64 ICmpEq (arg 0) (c64 0)
  condBrTo doneP "ret" "chk"
  startBlock "ret"
  retV i64 (arg 2)
  startBlock "chk"
  mP <- callGlobal "c10_isprime" CCFast (TyFun i64 [i64, i64] False) [arg 1, c64 2]
  case mP of
    Just rP -> do
      zP <- icmp64 ICmpEq (val rP) (c64 0)
      condBrTo zP "skip" "take"
      startBlock "skip"
      n1S <- add64 (arg 1) (c64 1)
      mrS <- callMustTail "c10_primesum" CCFast (TyFun i64 [i64, i64, i64] False) [arg 0, n1S, arg 2]
      case mrS of
        Just rS -> retV i64 (val rS)
        Nothing -> unreachable
      startBlock "take"
      c1T <- sub64 (arg 0) (c64 1)
      n1T <- add64 (arg 1) (c64 1)
      a1T <- add64 (arg 2) (arg 1)
      mrT <- callMustTail "c10_primesum" CCFast (TyFun i64 [i64, i64, i64] False) [c1T, n1T, a1T]
      case mrT of
        Just rT -> retV i64 (val rT)
        Nothing -> unreachable
    Nothing -> unreachable

c10SieveSum :: LlvmFunc
c10SieveSum = buildFunc (defSpec "c10_sievesum" i64 []) $ do
  mG <- callGlobal "c10_primesum" CCFast (TyFun i64 [i64, i64, i64] False) [c64 2000, c64 2, c64 0]
  case mG of
    Just rG -> retV i64 (val rG)
    Nothing -> unreachable

c10Force :: LlvmFunc
c10Force = buildFunc (defSpec "c10_force" i64 []) $ do
  stF <- emitT (ILoad i8 (glb "c10_thunk_state") (Just 1) False)
  zF <- emitT (ICmp ICmpEq i8 (val stF) (constV (ConstInt i8 0)))
  condBrTo (val zF) "miss" "hit"
  startBlock "miss"
  mC <- callGlobal "c10_sievesum" CCFast (TyFun i64 [] False) []
  case mC of
    Just rC -> do
      store64 (val rC) (glb "c10_thunk_cache")
      _ <- emit (IStore (constV (ConstInt i8 1)) (glb "c10_thunk_state") (Just 1) False)
      retV i64 (val rC)
    Nothing -> unreachable
  startBlock "hit"
  cF <- load64 (glb "c10_thunk_cache")
  retV i64 cF

c10Main :: B ()
c10Main = do
  mA <- callGlobal "c10_force" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGlobal "c10_force" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mB)
  mC <- callGot 2 (c32 0) CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mC)
  mD <- callGot 2 (c32 0) CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mD)

-- | Timed unit: bypass the one-shot thunk cache ('c10_force' would
-- hit after the oracle run) and time the genuine sieve sum directly;
-- the candidate start varies with the seed and additionally passes
-- through the linked @wo60_opaque_i64@ barrier (identity at runtime),
-- so no trial division takes a folded input and @opt -O2@ must execute
-- the same @N = 2000@ search on both sides for real.
c10Timed :: LlvmValue -> B LlvmValue
c10Timed s = do
  z <- opaqueI64 (c64 0)
  sO <- add64 s z
  md <- urem64 sO (c64 32)
  st <- add64 (c64 2) md
  stO <- add64 st z
  mustRes <$>
    callGlobal "c10_primesum" CCFast (TyFun i64 [i64, i64, i64] False)
      [c64 2000, stO, sO]

c10Module :: LlvmModule
c10Module = mkGhcModule "c10-thunk-sieve"
  [ GotEntry "c10_force" c10Force c10InfoA
  , GotEntry "c10_sievesum" c10SieveSum c10InfoB
  ]
  [c10IsPrime, c10PrimeSum, mkTimedMain c10Main c10Timed 1]
  [c10State, c10Cache]
  [opaqueI64Decl]

-- ---------------------------------------------------------------------------
-- * Cell 11: word-bitops/direct
-- ---------------------------------------------------------------------------

c11Oracle :: String
c11Oracle = unlines
  [ "module Main (main) where"
  , "import Data.Bits (countLeadingZeros, countTrailingZeros, popCount, shiftL, shiftR, xor)"
  , "import Data.Word (Word64)"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "mulC :: Word64"
  , "mulC = 2685821657736338717"
  , ""
  , "seedV :: Word64"
  , "seedV = 88172645463325252"
  , ""
  , "steps :: Word64 -> Word64 -> Word64 -> Word64"
  , "steps _ 0 acc = acc"
  , "steps x n acc ="
  , "  let pc = fromIntegral (popCount x) + fromIntegral (countLeadingZeros x) + fromIntegral (countTrailingZeros x)"
  , "      x1 = x `xor` (x `shiftR` 12)"
  , "      x2 = x1 `xor` (x1 `shiftL` 25)"
  , "      x3 = x2 `xor` (x2 `shiftR` 27)"
  , "      y = x3 * mulC"
  , "  in steps y (n - 1) (acc + pc)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (steps seedV 10000000 0)"
  , "  print (steps seedV 10000000 0)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt ="
  , "  return $! fromIntegral (steps seedV 10000000 (fromIntegral salt))"
  ]
  ++ timedOracleFooter

c11InfoA :: (Word64, Word64, Word64, Word64)
c11InfoA = (11, 1, 3, 0)

c11InfoB :: (Word64, Word64, Word64, Word64)
c11InfoB = (11, 2, 0, 0)

c11BitLoop :: LlvmFunc
c11BitLoop = buildFunc (defSpec "c11_bitloop" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  doneX <- icmp64 ICmpEq (arg 1) (c64 0)
  condBrTo doneX "ret" "go"
  startBlock "ret"
  retV i64 (arg 2)
  startBlock "go"
  mPop <- callGlobal "llvm.ctpop.i64" CCC (TyFun i64 [i64] False) [arg 0]
  mLz <- callGlobal "llvm.ctlz.i64" CCC (TyFun i64 [i64, i1] False) [arg 0, c1 False]
  mTz <- callGlobal "llvm.cttz.i64" CCC (TyFun i64 [i64, i1] False) [arg 0, c1 False]
  aX <- add64 (arg 2) (mustRes mPop)
  bX <- add64 aX (mustRes mLz)
  cX <- add64 bX (mustRes mTz)
  s1X <- lshr64 (arg 0) (c64 12)
  x1X <- xor64 (arg 0) s1X
  s2X <- shl64 x1X (c64 25)
  x2X <- xor64 x1X s2X
  s3X <- lshr64 x2X (c64 27)
  x3X <- xor64 x2X s3X
  yX <- mul64 x3X (c64 2685821657736338717)
  n1X <- sub64 (arg 1) (c64 1)
  mrX <- callMustTail "c11_bitloop" CCFast (TyFun i64 [i64, i64, i64] False) [yX, n1X, cX]
  case mrX of
    Just rX -> retV i64 (val rX)
    Nothing -> unreachable

c11BitWrap :: LlvmFunc
c11BitWrap = buildFunc (defSpec "c11_bitwrap" i64 []) $ do
  mW <- callGlobal "c11_bitloop" CCFast (TyFun i64 [i64, i64, i64] False) [c64 88172645463325252, c64 10000000, c64 0]
  case mW of
    Just rW -> retV i64 (val rW)
    Nothing -> unreachable

c11Main :: B ()
c11Main = do
  mA <- callGlobal "c11_bitwrap" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 0) CCFast (TyFun i64 [i64, i64, i64] False) [c64 88172645463325252, c64 10000000, c64 0]
  printI64Ln (mustRes mB)

c11Timed :: LlvmValue -> B LlvmValue
c11Timed s = mustRes <$>
  callGlobal "c11_bitloop" CCFast (TyFun i64 [i64, i64, i64] False)
    [c64 88172645463325252, c64 10000000, s]

c11Module :: LlvmModule
c11Module = mkGhcModule "c11-word-bitops"
  [ GotEntry "c11_bitloop" c11BitLoop c11InfoA
  , GotEntry "c11_bitwrap" c11BitWrap c11InfoB
  ]
  [mkTimedMain c11Main c11Timed 1]
  []
  [ctpopDecl, ctlzDecl, cttzDecl]

-- ---------------------------------------------------------------------------
-- * Cell 12: word-bitops/wrapper
-- ---------------------------------------------------------------------------

c12Oracle :: String
c12Oracle = unlines
  [ "module Main (main) where"
  , "import Data.Bits (countLeadingZeros, countTrailingZeros, popCount, shiftL, shiftR, xor)"
  , "import Data.Word (Word64)"
  , "import GHC.Clock (getMonotonicTimeNSec)"
  , "import System.Environment (getArgs)"
  , ""
  , "mulC :: Word64"
  , "mulC = 2685821657736338717"
  , ""
  , "seedV :: Word64"
  , "seedV = 88172645463325252"
  , ""
  , "bitCounts :: Word64 -> Word64"
  , "bitCounts x = fromIntegral (popCount x) + fromIntegral (countLeadingZeros x) + fromIntegral (countTrailingZeros x)"
  , ""
  , "steps :: Word64 -> Word64 -> Word64 -> Word64"
  , "steps _ 0 acc = acc"
  , "steps x n acc ="
  , "  let x1 = x `xor` (x `shiftR` 12)"
  , "      x2 = x1 `xor` (x1 `shiftL` 25)"
  , "      x3 = x2 `xor` (x2 `shiftR` 27)"
  , "      y = x3 * mulC"
  , "  in steps y (n - 1) (acc + bitCounts x)"
  , ""
  , "printOracle :: IO ()"
  , "printOracle = do"
  , "  print (steps seedV 10000000 0)"
  , "  print (steps seedV 10000000 0)"
  , "{-# NOINLINE runTimed #-}"
  , "runTimed :: Int -> IO Int"
  , "runTimed salt ="
  , "  return $! fromIntegral (steps seedV 10000000 (fromIntegral salt))"
  ]
  ++ timedOracleFooter

c12InfoA :: (Word64, Word64, Word64, Word64)
c12InfoA = (12, 1, 3, 0)

c12InfoB :: (Word64, Word64, Word64, Word64)
c12InfoB = (12, 2, 0, 0)

c12BitWrap :: LlvmFunc
c12BitWrap = buildFunc (defSpec "c12_bitwrap" i64 [(i64, [])]) $ do
  mP <- callGlobal "llvm.ctpop.i64" CCC (TyFun i64 [i64] False) [arg 0]
  mZ <- callGlobal "llvm.ctlz.i64" CCC (TyFun i64 [i64, i1] False) [arg 0, c1 False]
  mT <- callGlobal "llvm.cttz.i64" CCC (TyFun i64 [i64, i1] False) [arg 0, c1 False]
  sW <- add64 (mustRes mP) (mustRes mZ)
  rW <- add64 sW (mustRes mT)
  retV i64 rW

c12Loop :: LlvmFunc
c12Loop = buildFunc (defSpec "c12_loop" i64 [(i64, []), (i64, []), (i64, [])]) $ do
  doneY <- icmp64 ICmpEq (arg 1) (c64 0)
  condBrTo doneY "ret" "go"
  startBlock "ret"
  retV i64 (arg 2)
  startBlock "go"
  mWc <- callGlobal "c12_bitwrap" CCFast (TyFun i64 [i64] False) [arg 0]
  aY <- add64 (arg 2) (mustRes mWc)
  s1Y <- lshr64 (arg 0) (c64 12)
  x1Y <- xor64 (arg 0) s1Y
  s2Y <- shl64 x1Y (c64 25)
  x2Y <- xor64 x1Y s2Y
  s3Y <- lshr64 x2Y (c64 27)
  x3Y <- xor64 x2Y s3Y
  yY <- mul64 x3Y (c64 2685821657736338717)
  n1Y <- sub64 (arg 1) (c64 1)
  mrY <- callMustTail "c12_loop" CCFast (TyFun i64 [i64, i64, i64] False) [yY, n1Y, aY]
  case mrY of
    Just rY -> retV i64 (val rY)
    Nothing -> unreachable

c12LoopWrap :: LlvmFunc
c12LoopWrap = buildFunc (defSpec "c12_loopwrap" i64 []) $ do
  mW <- callGlobal "c12_loop" CCFast (TyFun i64 [i64, i64, i64] False) [c64 88172645463325252, c64 10000000, c64 0]
  case mW of
    Just rW -> retV i64 (val rW)
    Nothing -> unreachable

c12Main :: B ()
c12Main = do
  mA <- callGlobal "c12_loopwrap" CCFast (TyFun i64 [] False) []
  printI64Ln (mustRes mA)
  mB <- callGot 2 (c32 0) CCFast (TyFun i64 [i64, i64, i64] False) [c64 88172645463325252, c64 10000000, c64 0]
  printI64Ln (mustRes mB)

c12Timed :: LlvmValue -> B LlvmValue
c12Timed s = mustRes <$>
  callGlobal "c12_loop" CCFast (TyFun i64 [i64, i64, i64] False)
    [c64 88172645463325252, c64 10000000, s]

c12Module :: LlvmModule
c12Module = mkGhcModule "c12-word-bitops-wrap"
  [ GotEntry "c12_loop" c12Loop c12InfoA
  , GotEntry "c12_loopwrap" c12LoopWrap c12InfoB
  ]
  [c12BitWrap, mkTimedMain c12Main c12Timed 1]
  []
  [ctpopDecl, ctlzDecl, cttzDecl]

-- ---------------------------------------------------------------------------
-- * Corpus
-- ---------------------------------------------------------------------------

-- | Strict single-pass cell census over any corpus slice: one
-- traversal instead of repeated 'length' traversals by tooling.
-- Explicit recursion keeps the count total with no qualified-list
-- fold import (See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner').
benchCellCountB3 :: [BenchCell] -> Int
benchCellCountB3 = go 0
  where
    go :: Int -> [BenchCell] -> Int
    go !n [] = n
    go !n (_ : rest) = go (n + 1) rest

-- | Strict single-pass @(benchmark, variant)@ name set over any
-- corpus slice: O(log N) membership probes instead of repeated
-- list 'elem' scans. Shared by all three corpus slices.
-- Explicit recursion keeps the set-build total with no
-- qualified-list fold import
-- (See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner').
benchCellNameSetB3 :: [BenchCell] -> Set (String, String)
benchCellNameSetB3 = go Set.empty
  where
    go :: Set (String, String) -> [BenchCell] -> Set (String, String)
    go !s [] = s
    go !s (c : rest) = go (Set.insert (bcBench c, bcVariant c) s) rest

-- | O(log N) membership probe over a prebuilt 'benchCellNameSetB3'
-- set (the set is built once by the caller, never per probe).
-- See Note [B3 LLVM Corpus Perf] in 'LlvmPhaseBExpandedRunner'.
memberBenchB3 :: Set (String, String) -> String -> String -> Bool
memberBenchB3 names bench variant = Set.member (bench, variant) names

benchCells :: [BenchCell]
benchCells =
  [ BenchCell "collatz" "default" c1Oracle c1Module
  , BenchCell "fib" "default" c2Oracle c2Module
  , BenchCell "tak" "default" c3Oracle c3Module
  , BenchCell "nqueens" "default" c4Oracle c4Module
  , BenchCell "rb-tree-map" "default" c5Oracle c5Module
  , BenchCell "tail-sum" "int64" c6Oracle c6Module
  , BenchCell "tail-sum" "integer-tail" c7Oracle c7Module
  , BenchCell "higher-order-pap" "fusion" c8Oracle c8Module
  , BenchCell "higher-order-pap" "opaque-pap" c9Oracle c9Module
  , BenchCell "thunk-sieve" "default" c10Oracle c10Module
  , BenchCell "word-bitops" "direct" c11Oracle c11Module
  , BenchCell "word-bitops" "wrapper" c12Oracle c12Module
  ]
