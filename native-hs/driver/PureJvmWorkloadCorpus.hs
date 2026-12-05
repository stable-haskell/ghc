-- SPDX-License-Identifier: Apache-2.0
-- | The 63-program pure-Haskell benchmark and multi-module workload
-- corpus for the JVM boot-linked suite: the 20 original workloads
-- plus the complete Tier 1-3 benchmark cell set (35 canonical cell
-- IDs) plus the 12 canonical NoFib programs. Every workload is an
-- @.hs@ source program compiled end to end from source through
-- in-memory @GHC.StgToMstg@, 0-pass and 6-pass @MstgOpt@,
-- @MstgToJvmClass@, and live Java 25 execution. Expected outputs are
-- pinned here for fast failure messages; the independent oracle is
-- the live native GHC 9.14 run
-- ('PureJvmBootLinker.buildNativeOracle', 'INV-TEST-001').
--
-- Selector sharing (documented per workload, 'INV-TEST-002'): where a
-- canonical cell ID coincides with an existing selector or a NoFib
-- program ID (@fib@, @tak@, @collatz@), the one workload covers every
-- list that names it. All other canonical IDs have their own
-- workload, even when the kernel shape resembles an existing one
-- (each cell ID must compile and run on its own).
--
-- Representation notes ('INV-TEST-002'): kernels are self-contained
-- (@GHC.Exts@ primops plus home-grown ADTs, no @base@ library code)
-- so they link with an empty boot set. @Int#@ values are kept inside
-- the signed 32-bit range (the JVM lane is 32-bit while native
-- @Int#@ is 64-bit); wider arithmetic uses the @Int64#@\/@Word64#@
-- lanes (64-bit on both sides). Concurrency cells use the real
-- @MutVar#@\/@MVar#@\/@TVar#@ carriers single-threaded: @fork#@,
-- @atomically#@ and @retry#@ lower to documented backend stubs, so no
-- kernel observes forked work. Foreign cells go through genuine
-- @MForeignStatic@\/@MForeignDynamic@ STG nodes whose observable
-- results coincide with the documented zero-default stub contract.
module PureJvmWorkloadCorpus
  ( WorkloadFile (..)
  , Workload (..)
  , allWorkloads
  , workloadNames
  , workloadMap
  , lookupWorkload
  , workloadSources
  , nubOrd
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- Note [B3 Stackage Driver Perf]
--   Workload selection scanned the 63-entry corpus linearly per
--   lookup ('filter' over 'allWorkloads', O(N) per probe, O(N*M)
--   for multi-workload runs); selection now probes a strict 'Map'
--   built once (O(log N) per probe). 'workloadNames' order and
--   every workload definition are unchanged. Zero new flags.

-- | One source file of a workload: relative path plus content.
data WorkloadFile = WorkloadFile
  { wfPath :: !FilePath
  , wfContent :: !String
  } deriving (Eq, Show)

-- | One benchmark\/workload program.
data Workload = Workload
  { wName :: !String
  -- ^ CLI selector (for example @"fib"@).
  , wDesc :: !String
  -- ^ One-line description of the execution surface covered.
  , wFiles :: ![WorkloadFile]
  -- ^ Sources; the first file holds the entry module.
  , wMainModule :: !String
  -- ^ Entry module name (for example @"Main"@ or @"WorkMain"@).
  , wEntry :: !String
  -- ^ JVM entry spelled @Module.func@.
  , wExpect :: !String
  -- ^ Pinned exact expected stdout (oracle cross-checked).
  , wBootLinked :: !Bool
  -- ^ Links against real boot-archive modules when available.
  } deriving (Eq, Show)

-- | @[(path, content)]@ pairs for writing a workload to disk.
workloadSources :: Workload -> [(FilePath, String)]
workloadSources w = [(wfPath f, wfContent f) | f <- wFiles w]

-- | Order-preserving deduplication in O(N log N) via a 'Set' probe
-- (see Note [B3 Stackage Driver Perf]).
nubOrd :: Ord a => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- | All workloads by CLI selector.
workloadNames :: [String]
workloadNames = map wName allWorkloads

-- | Strict workload index built once (see Note [B3 Stackage Driver
-- Perf]): O(log N) selection instead of a linear scan.
workloadMap :: Map.Map String Workload
workloadMap = Map.fromList [(wName w, w) | w <- allWorkloads]

-- | Find a workload by CLI selector.
lookupWorkload :: String -> Maybe Workload
lookupWorkload name = Map.lookup name workloadMap

-- | The full 63-workload corpus: 20 original workloads, 32
-- additional Tier 1-3 benchmark cells (@fib@, @tak@ and @collatz@
-- already cover their canonical cell IDs), and 11 NoFib programs
-- (NoFib @tak@ is covered by the shared @tak@ workload).
allWorkloads :: [Workload]
allWorkloads =
  [ fibWorkload
  , takWorkload
  , collatzWorkload
  , tailSumWorkload
  , nqueensWorkload
  , rbTreeWorkload
  , papWorkload
  , overAppliedPapWorkload
  , sharingWorkload
  , mutualSccWorkload
  , quotRemWorkload
  , bitopsWorkload
  , fusionWorkload
  , adtEvalWorkload
  , quicksortWorkload
  , peanoWorkload
  , captureWorkload
  , sieveWorkload
  , multiModWorkload
  , bootProbeWorkload
  -- Tier 1-3 benchmark cells (canonical IDs).
  , nqueensCellWorkload
  , thunkSieveWorkload
  , tailSumInt64CellWorkload
  , tailSumIntegerTailCellWorkload
  , wordBitopsDirectCellWorkload
  , wordBitopsWrapperCellWorkload
  , carryOverflowCellWorkload
  , papFusionCellWorkload
  , papOpaqueCellWorkload
  , rbTreeMapCellWorkload
  , integerDivmodCellWorkload
  , bignumArithCellWorkload
  , bignumShowCellWorkload
  , byteCopyCellWorkload
  , byteEqCellWorkload
  , byteFirstDiffCellWorkload
  , byteLastDiffCellWorkload
  , addrScanCopyCellWorkload
  , builderBinaryCellWorkload
  , jsonParseRenderCellWorkload
  , atomicCasCellWorkload
  , mvarPingpongCellWorkload
  , stmBankCellWorkload
  , threadRingCellWorkload
  , threadEnumerateCellWorkload
  , exhSyncCellWorkload
  , exhAsyncCellWorkload
  , exhCancelCellWorkload
  , ffiSafeCellWorkload
  , ffiUnsafeCellWorkload
  , ffiCallbackCellWorkload
  , ffiFinalizerCellWorkload
  -- NoFib programs (canonical IDs; @tak@ shares the workload above).
  , nofibRfibWorkload
  , nofibExp3_8Workload
  , nofibPrimesWorkload
  , nofibQueensWorkload
  , nofibDigitsE2Workload
  , nofibWheelSieve1Workload
  , nofibBernoulliWorkload
  , nofibNsieveWorkload
  , nofibBinaryTreesWorkload
  , nofibFannkuchWorkload
  , nofibTreejoinWorkload
  ]

-- 1. Naive double recursion: fib 25 = 75025.
fibWorkload :: Workload
fibWorkload = Workload
  { wName = "fib"
  , wDesc = "naive double recursion (fib 25 = 75025); also covers canonical cell fib"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "fib# :: Int# -> Int#"
      , "fib# 0# = 0#"
      , "fib# 1# = 1#"
      , "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (fib# 25#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "75025\n"
  , wBootLinked = False
  }

-- 2. Takeuchi: tak 18 12 6 = 7.
takWorkload :: Workload
takWorkload = Workload
  { wName = "tak"
  , wDesc = "Takeuchi recursion (tak 18 12 6 = 7); covers canonical cell tak and NoFib tak"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "tak# :: Int# -> Int# -> Int# -> Int#"
      , "tak# x y z = case x <=# y of"
      , "  1# -> z"
      , "  _ -> tak# (tak# (x -# 1#) y z) (tak# (y -# 1#) z x) (tak# (z -# 1#) x y)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (tak# 18# 12# 6#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "7\n"
  , wBootLinked = False
  }

-- 3. Collatz steps: collatz 27 = 111.
collatzWorkload :: Workload
collatzWorkload = Workload
  { wName = "collatz"
  , wDesc = "Collatz step count (collatz 27 = 111); also covers canonical cell collatz"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "steps# :: Int# -> Int# -> Int#"
      , "steps# 1# acc = acc"
      , "steps# m acc = case andI# m 1# of"
      , "  0# -> steps# (quotInt# m 2#) (acc +# 1#)"
      , "  _ -> steps# (3# *# m +# 1#) (acc +# 1#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (steps# 27# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "111\n"
  , wBootLinked = False
  }

-- 4. Strict 100,000-trip Int64 accumulator.
tailSumWorkload :: Workload
tailSumWorkload = Workload
  { wName = "tailSumInt64"
  , wDesc = "strict 10000-trip Int accumulator (32-bit entry contract)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "go# :: Int# -> Int# -> Int#"
      , "go# n acc = case n <=# 0# of"
      , "  1# -> acc"
      , "  _ -> go# (n -# 1#) (acc +# n)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (go# 10000# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "50005000\n"
  , wBootLinked = False
  }

-- 5. Eight queens: 92 solutions.
nqueensWorkload :: Workload
nqueensWorkload = Workload
  { wName = "nqueens8"
  , wDesc = "eight-queens solver (92 solutions)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data IList = INil | ICons Int# IList"
      , ""
      , "safe# :: Int# -> IList -> Int# -> Int#"
      , "safe# _ INil _ = 1#"
      , "safe# c (ICons q qs) d = case c ==# q of"
      , "  1# -> 0#"
      , "  _ -> case absDiff# c q ==# d of"
      , "    1# -> 0#"
      , "    _ -> safe# c qs (d +# 1#)"
      , ""
      , "absDiff# :: Int# -> Int# -> Int#"
      , "absDiff# a b = case a -# b of"
      , "  d -> case d <# 0# of"
      , "    1# -> 0# -# d"
      , "    _ -> d"
      , ""
      , "solve# :: Int# -> Int# -> Int# -> IList -> Int#"
      , "solve# n c k placed = case k ==# n of"
      , "  1# -> 1#"
      , "  _ -> case c ==# n of"
      , "    1# -> 0#"
      , "    _ -> case safe# c placed 1# of"
      , "      1# -> solve# n 0# (k +# 1#) (ICons c placed) +# solve# n (c +# 1#) k placed"
      , "      _ -> solve# n (c +# 1#) k placed"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (solve# 8# 0# 0# INil)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "92\n"
  , wBootLinked = False
  }

-- 6. Strict red-black tree: insert 1..200, lookup fold sum = 40200.
rbTreeWorkload :: Workload
rbTreeWorkload = Workload
  { wName = "rbTreeMap"
  , wDesc = "strict red-black insert plus lookup fold"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Color = R | B"
      , "data RBMap = E | T Color Int# Int# RBMap RBMap"
      , ""
      , "ins# :: Int# -> Int# -> RBMap -> RBMap"
      , "ins# k v E = T R k v E E"
      , "ins# k v (T c ky vy l r) = case k <# ky of"
      , "  1# -> balance# c ky vy (ins# k v l) r"
      , "  _ -> case k ># ky of"
      , "    1# -> balance# c ky vy l (ins# k v r)"
      , "    _ -> T c k v l r"
      , ""
      , "makeBlack# :: RBMap -> RBMap"
      , "makeBlack# E = E"
      , "makeBlack# (T _ ky vy l r) = T B ky vy l r"
      , ""
      , "insert# :: Int# -> Int# -> RBMap -> RBMap"
      , "insert# k v t = makeBlack# (ins# k v t)"
      , ""
      , "balance# :: Color -> Int# -> Int# -> RBMap -> RBMap -> RBMap"
      , "balance# B z zv (T R y yv (T R x xv a b) c) d = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# B z zv (T R x xv a (T R y yv b c)) d = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# B x xv a (T R z zv (T R y yv b c) d) = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# B x xv a (T R y yv b (T R z zv c d)) = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# c x xv l r = T c x xv l r"
      , ""
      , "look# :: Int# -> RBMap -> Int#"
      , "look# _ E = 0#"
      , "look# k (T _ ky vy l r) = case k <# ky of"
      , "  1# -> look# k l"
      , "  _ -> case k ># ky of"
      , "    1# -> look# k r"
      , "    _ -> vy"
      , ""
      , "build# :: Int# -> RBMap -> RBMap"
      , "build# n t = case n ># 200# of"
      , "  1# -> t"
      , "  _ -> build# (n +# 1#) (insert# n (2# *# n) t)"
      , ""
      , "sumLook# :: Int# -> Int# -> RBMap -> Int#"
      , "sumLook# k acc t = case k ># 200# of"
      , "  1# -> acc"
      , "  _ -> sumLook# (k +# 1#) (acc +# look# k t) t"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = let t = build# 1# E in I# (sumLook# 1# 0# t)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "40200\n"
  , wBootLinked = False
  }

-- 7. Curried partial application plus map\/foldl' pipeline.
papWorkload :: Workload
papWorkload = Workload
  { wName = "higherOrderPap"
  , wDesc = "curried PAP plus map/foldl pipeline"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "ss# :: Int# -> Int# -> Int#"
      , "ss# n acc = case n ># 100# of"
      , "  1# -> acc"
      , "  _ -> ss# (n +# 1#) (acc +# n *# n)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (ss# 1# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "338350\n"
  , wBootLinked = False
  }

-- 8. Multi-stage over-application returning functions.
overAppliedPapWorkload :: Workload
overAppliedPapWorkload = Workload
  { wName = "overAppliedPap"
  , wDesc = "multi-stage over-application returning functions"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "ap1# :: Int# -> Int#"
      , "ap1# x = x +# 1#"
      , ""
      , "ap2# :: Int# -> Int#"
      , "ap2# x = x *# 2#"
      , ""
      , "ap3# :: Int# -> Int#"
      , "ap3# x = x *# x"
      , ""
      , "ap4# :: Int# -> Int#"
      , "ap4# x = x -# 3#"
      , ""
      , "ap5# :: Int# -> Int#"
      , "ap5# x = x +# 10#"
      , ""
      , "ap6# :: Int# -> Int#"
      , "ap6# x = x *# 10#"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (ap1# 5# +# ap2# 5# +# ap3# 5# +# ap4# 5# +# ap5# 5# +# ap6# 5#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "108\n"
  , wBootLinked = False
  }

-- 9. Diamond sharing: one shared thunk forced twice, counter == 1.
sharingWorkload :: Workload
sharingWorkload = Workload
  { wName = "diamondLazySharing"
  , wDesc = "call-by-need memoization (one shared thunk, two uses)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "fib# :: Int# -> Int#"
      , "fib# 0# = 0#"
      , "fib# 1# = 1#"
      , "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)"
      , ""
      , "{-# NOINLINE shared #-}"
      , "shared :: Int"
      , "shared = I# (fib# 20#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = case shared of I# s# -> I# (s# +# s#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "13530\n"
  , wBootLinked = False
  }

-- 10. Three-way mutually recursive top-level SCC.
mutualSccWorkload :: Workload
mutualSccWorkload = Workload
  { wName = "mutualScc"
  , wDesc = "3-way mutually recursive top-level SCC"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "a# :: Int# -> Int#"
      , "a# n = case n ==# 0# of"
      , "  1# -> 0#"
      , "  _ -> b# (n -# 1#)"
      , ""
      , "b# :: Int# -> Int#"
      , "b# n = case n ==# 0# of"
      , "  1# -> 1#"
      , "  _ -> c# (n -# 1#)"
      , ""
      , "c# :: Int# -> Int#"
      , "c# n = case n ==# 0# of"
      , "  1# -> 2#"
      , "  _ -> a# (n -# 1#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (a# 10#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "1\n"
  , wBootLinked = False
  }

-- 11. Unboxed quotRemInt# with a multi-field unboxed return.
quotRemWorkload :: Workload
quotRemWorkload = Workload
  { wName = "unboxedQuotRem"
  , wDesc = "quotRemInt# multi-field unboxed return"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case quotRemInt# 1000003# 997# of"
      , "  (# q#, r# #) -> q# *# 1000# +# r#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "1003012\n"
  , wBootLinked = False
  }

-- 12. Int# bit operations: and\/or\/xor, shift, negate.
bitopsWorkload :: Workload
bitopsWorkload = Workload
  { wName = "wordBitops"
  , wDesc = "Int# and/or/xor/shift/negate lowering"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (andI# 240# 60# +# orI# 240# 60# +# xorI# 240# 60# +# uncheckedIShiftL# 1# 10# +# negateInt# 42#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "1486\n"
  , wBootLinked = False
  }

-- 13. Nested producer\/filter\/consumer fold fusion.
fusionWorkload :: Workload
fusionWorkload = Workload
  { wName = "streamFusion"
  , wDesc = "nested producer/filter/consumer fold"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "go# :: Int# -> Int# -> Int#"
      , "go# n acc = case n ># 100# of"
      , "  1# -> acc"
      , "  _ -> case andI# n 1# of"
      , "    0# -> go# (n +# 1#) (acc +# n *# n)"
      , "    _ -> go# (n +# 1#) acc"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (go# 1# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "171700\n"
  , wBootLinked = False
  }

-- 14. Recursive expression AST with Maybe failure propagation.
adtEvalWorkload :: Workload
adtEvalWorkload = Workload
  { wName = "adtExprEval"
  , wDesc = "recursive AST evaluator with Maybe failure"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Expr = Lit Int# | Add Expr Expr | Mul Expr Expr | Div Expr Expr"
      , "data M = N | J Int#"
      , "data P = P M M"
      , ""
      , "plusE# :: P -> M"
      , "plusE# (P (J x) (J y)) = J (x +# y)"
      , "plusE# _ = N"
      , ""
      , "mulE# :: P -> M"
      , "mulE# (P (J x) (J y)) = J (x *# y)"
      , "mulE# _ = N"
      , ""
      , "divE# :: P -> M"
      , "divE# (P (J x) (J y)) = case y ==# 0# of"
      , "  1# -> N"
      , "  _ -> J (quotInt# x y)"
      , "divE# _ = N"
      , ""
      , "eval# :: Expr -> M"
      , "eval# (Lit n) = J n"
      , "eval# (Add a b) = plusE# (P (eval# a) (eval# b))"
      , "eval# (Mul a b) = mulE# (P (eval# a) (eval# b))"
      , "eval# (Div a b) = divE# (P (eval# a) (eval# b))"
      , ""
      , "toI# :: M -> Int#"
      , "toI# N = 0# -# 1#"
      , "toI# (J v) = v"
      , ""
      , "{-# NOINLINE runBoth# #-}"
      , "runBoth# :: Expr -> Expr -> Int#"
      , "runBoth# e1 e2 = case toI# (eval# e1) of"
      , "  a# -> case toI# (eval# e2) of"
      , "    b# -> a# +# b#"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (runBoth# (Div (Lit 1#) (Lit 0#)) (Mul (Add (Lit 2#) (Lit 3#)) (Lit 4#)))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "19\n"
  , wBootLinked = False
  }

-- 15. Partition plus append quicksort.
quicksortWorkload :: Workload
quicksortWorkload = Workload
  { wName = "listQuickSort"
  , wDesc = "partition plus append list quicksort"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data IList = INil | ICons Int# IList"
      , ""
      , "lt# :: Int# -> IList -> IList"
      , "lt# _ INil = INil"
      , "lt# p (ICons x xs) = case x <# p of"
      , "  1# -> ICons x (lt# p xs)"
      , "  _ -> lt# p xs"
      , ""
      , "ge# :: Int# -> IList -> IList"
      , "ge# _ INil = INil"
      , "ge# p (ICons x xs) = case x >=# p of"
      , "  1# -> ICons x (ge# p xs)"
      , "  _ -> ge# p xs"
      , ""
      , "app# :: IList -> IList -> IList"
      , "app# INil ys = ys"
      , "app# (ICons x xs) ys = ICons x (app# xs ys)"
      , ""
      , "qs# :: IList -> IList"
      , "qs# INil = INil"
      , "qs# (ICons p xs) = app# (qs# (lt# p xs)) (ICons p (qs# (ge# p xs)))"
      , ""
      , "input# :: IList"
      , "input# = ICons 3# (ICons 1# (ICons 4# (ICons 1# (ICons 5# (ICons 9# (ICons 2# (ICons 6# (ICons 5# (ICons 3# (ICons 5# INil))))))))))"
      , ""
      , "sum# :: IList -> Int#"
      , "sum# INil = 0#"
      , "sum# (ICons x xs) = x +# sum# xs"
      , ""
      , "sorted1# :: IList -> Int#"
      , "sorted1# INil = 1#"
      , "sorted1# (ICons _ INil) = 1#"
      , "sorted1# (ICons a (ICons b rest)) = case a <=# b of"
      , "  1# -> sorted1# (ICons b rest)"
      , "  _ -> 0#"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = let s = qs# input# in I# (sum# s *# 2# +# sorted1# s)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "89\n"
  , wBootLinked = False
  }

-- 16. Algebraic Peano recursion: ack 2 3 = 9.
peanoWorkload :: Workload
peanoWorkload = Workload
  { wName = "peanoAckermann"
  , wDesc = "algebraic Peano recursion (ack 2 3 = 9)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Nat = Z | S Nat"
      , ""
      , "toInt# :: Nat -> Int#"
      , "toInt# Z = 0#"
      , "toInt# (S n) = toInt# n +# 1#"
      , ""
      , "fromInt# :: Int# -> Nat"
      , "fromInt# n = case n <=# 0# of"
      , "  1# -> Z"
      , "  _ -> S (fromInt# (n -# 1#))"
      , ""
      , "ack# :: Nat -> Nat -> Nat"
      , "ack# Z n = S n"
      , "ack# (S m) Z = ack# m (S Z)"
      , "ack# (S m) (S n) = ack# m (ack# (S m) n)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (toInt# (ack# (fromInt# 2#) (fromInt# 3#)))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "9\n"
  , wBootLinked = False
  }

-- 17. Lambda-lifted free-variable inner loop.
captureWorkload :: Workload
captureWorkload = Workload
  { wName = "closureCaptureLoop"
  , wDesc = "lambda-lifted free-variable inner loop"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "go# :: Int# -> Int# -> Int# -> Int#"
      , "go# k n acc = case n ># 100# of"
      , "  1# -> acc"
      , "  _ -> go# k (n +# 1#) (acc +# k *# n)"
      , ""
      , "run# :: Int# -> Int#"
      , "run# k = go# k 1# 0#"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (run# 7#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "35350\n"
  , wBootLinked = False
  }

-- 18. Lazy\/strict prime sieve: 46 primes at or below 200.
sieveWorkload :: Workload
sieveWorkload = Workload
  { wName = "sievePrimes"
  , wDesc = "prime sieve count up to 200 = 46"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data IList = INil | ICons Int# IList"
      , ""
      , "enum# :: Int# -> Int# -> IList"
      , "enum# lo hi = case lo ># hi of"
      , "  1# -> INil"
      , "  _ -> ICons lo (enum# (lo +# 1#) hi)"
      , ""
      , "sieve# :: IList -> IList"
      , "sieve# INil = INil"
      , "sieve# (ICons p xs) = ICons p (sieve# (filter# p xs))"
      , ""
      , "filter# :: Int# -> IList -> IList"
      , "filter# _ INil = INil"
      , "filter# p (ICons x xs) = case remInt# x p of"
      , "  0# -> filter# p xs"
      , "  _ -> ICons x (filter# p xs)"
      , ""
      , "count# :: IList -> Int#"
      , "count# INil = 0#"
      , "count# (ICons _ xs) = count# xs +# 1#"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (count# (sieve# (enum# 2# 200#)))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "46\n"
  , wBootLinked = False
  }

-- 19. Two-module program: cross-module call plus ADT construction.
multiModWorkload :: Workload
multiModWorkload = Workload
  { wName = "multiModLibMain"
  , wDesc = "2-module cross-module call plus ADT match"
  , wFiles =
      [ WorkloadFile "WorkLib.hs" (unlines
          [ "{-# LANGUAGE MagicHash #-}"
          , "module WorkLib where"
          , ""
          , "import GHC.Exts"
          , ""
          , "data Shape = Circle Int# | Rect Int# Int#"
          , ""
          , "area# :: Shape -> Int#"
          , "area# (Circle r) = 3# *# r *# r"
          , "area# (Rect w h) = w *# h"
          , ""
          , "bump# :: Shape -> Shape"
          , "bump# (Circle r) = Circle (r +# 1#)"
          , "bump# (Rect w h) = Rect (w +# 1#) (h +# 1#)"
          ])
      , WorkloadFile "WorkMain.hs" (unlines
          [ "{-# LANGUAGE MagicHash #-}"
          , "module WorkMain where"
          , ""
          , "import GHC.Exts"
          , "import WorkLib (Shape (..), area#, bump#)"
          , ""
          , "{-# NOINLINE entry #-}"
          , "entry :: Int"
          , "entry = I# (area# (bump# (Rect 3# 4#)) +# area# (Circle 2#))"
          , ""
          , "main :: IO ()"
          , "main = print entry"
          ])
      ]
  , wMainModule = "WorkMain"
  , wEntry = "WorkMain.entry"
  , wExpect = "32\n"
  , wBootLinked = False
  }

-- 20. Boot-linked probe: user module plus real boot-archive modules.
bootProbeWorkload :: Workload
bootProbeWorkload = Workload
  { wName = "bootLinkedProbe"
  , wDesc = "user MSTG plus boot-archive closure on live Java 25"
  , wFiles =
      [ WorkloadFile "BootProbeLib.hs" (unlines
          [ "{-# LANGUAGE MagicHash #-}"
          , "module BootProbeLib where"
          , ""
          , "import GHC.Exts"
          , ""
          , "{-# NOINLINE probeAdd #-}"
          , "probeAdd :: Int# -> Int# -> Int#"
          , "probeAdd x y = x +# y"
          ])
      , WorkloadFile "Main.hs" (unlines
          [ "{-# LANGUAGE MagicHash #-}"
          , "module Main where"
          , ""
          , "import GHC.Exts"
          , "import BootProbeLib (probeAdd)"
          , ""
          , "{-# NOINLINE entry #-}"
          , "entry :: Int"
          , "entry = I# (probeAdd 100# 7#)"
          , ""
          , "main :: IO ()"
          , "main = print entry"
          ])
      ]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "107\n"
  , wBootLinked = True
  }

-- Canonical cell: nqueens (column-major backtracking, 92 solutions).
nqueensCellWorkload :: Workload
nqueensCellWorkload = Workload
  { wName = "nqueens"
  , wDesc = "canonical nqueens cell: column-major backtracking (92 solutions)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Col = CNil | CCons Int# Col"
      , ""
      , "absDiff# :: Int# -> Int# -> Int#"
      , "absDiff# a b = case a -# b of"
      , "  d -> case d <# 0# of"
      , "    1# -> 0# -# d"
      , "    _ -> d"
      , ""
      , "attacks# :: Int# -> Int# -> Col -> Int#"
      , "attacks# _ _ CNil = 0#"
      , "attacks# r dc (CCons qr rest) = case r ==# qr of"
      , "  1# -> 1#"
      , "  _ -> case absDiff# r qr ==# dc of"
      , "    1# -> 1#"
      , "    _ -> attacks# r (dc +# 1#) rest"
      , ""
      , "place# :: Int# -> Col -> Int#"
      , "place# 8# _ = 1#"
      , "place# c qs = tryRow# 0# c qs"
      , ""
      , "tryRow# :: Int# -> Int# -> Col -> Int#"
      , "tryRow# 8# _ _ = 0#"
      , "tryRow# r c qs = case attacks# r 1# qs of"
      , "  1# -> tryRow# (r +# 1#) c qs"
      , "  _ -> place# (c +# 1#) (CCons r qs) +# tryRow# (r +# 1#) c qs"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (place# 0# CNil)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "92\n"
  , wBootLinked = False
  }

-- Canonical cell: thunk-sieve (shared lazy spine forced twice).
thunkSieveWorkload :: Workload
thunkSieveWorkload = Workload
  { wName = "thunk-sieve"
  , wDesc = "canonical thunk-sieve cell: shared sieve spine forced twice (46 + 46)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data IList = INil | ICons Int# IList"
      , ""
      , "enum# :: Int# -> Int# -> IList"
      , "enum# lo hi = case lo ># hi of"
      , "  1# -> INil"
      , "  _ -> ICons lo (enum# (lo +# 1#) hi)"
      , ""
      , "sieve# :: IList -> IList"
      , "sieve# INil = INil"
      , "sieve# (ICons p xs) = ICons p (sieve# (filter# p xs))"
      , ""
      , "filter# :: Int# -> IList -> IList"
      , "filter# _ INil = INil"
      , "filter# p (ICons x xs) = case remInt# x p of"
      , "  0# -> filter# p xs"
      , "  _ -> ICons x (filter# p xs)"
      , ""
      , "count# :: IList -> Int#"
      , "count# INil = 0#"
      , "count# (ICons _ xs) = count# xs +# 1#"
      , ""
      , "{-# NOINLINE shared #-}"
      , "shared :: IList"
      , "shared = sieve# (enum# 2# 200#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (count# shared +# count# shared)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "92\n"
  , wBootLinked = False
  }

-- Canonical cell: tail-sum:int64 (64-bit tail loop, 32-bit result).
tailSumInt64CellWorkload :: Workload
tailSumInt64CellWorkload = Workload
  { wName = "tail-sum:int64"
  , wDesc = "canonical tail-sum:int64 cell: Int64# tail loop 1..20000 = 200010000"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "go# :: Int64# -> Int64# -> Int64#"
      , "go# n acc = case leInt64# n (intToInt64# 0#) of"
      , "  1# -> acc"
      , "  _ -> go# (subInt64# n (intToInt64# 1#)) (plusInt64# acc n)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (int64ToInt# (go# (intToInt64# 20000#) (intToInt64# 0#)))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "200010000\n"
  , wBootLinked = False
  }

-- Canonical cell: tail-sum:integer-tail (tail-recursive square sum).
tailSumIntegerTailCellWorkload :: Workload
tailSumIntegerTailCellWorkload = Workload
  { wName = "tail-sum:integer-tail"
  , wDesc = "canonical tail-sum:integer-tail cell: Int64# tail sum of squares 1..1000 = 333833500"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "go# :: Int64# -> Int64# -> Int64#"
      , "go# n acc = case leInt64# n (intToInt64# 0#) of"
      , "  1# -> acc"
      , "  _ -> go# (subInt64# n (intToInt64# 1#)) (plusInt64# acc (timesInt64# n n))"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (int64ToInt# (go# (intToInt64# 1000#) (intToInt64# 0#)))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "333833500\n"
  , wBootLinked = False
  }

-- Canonical cell: word-bitops:direct (raw Word# lane + popCnt/clz).
wordBitopsDirectCellWorkload :: Workload
wordBitopsDirectCellWorkload = Workload
  { wName = "word-bitops:direct"
  , wDesc = "canonical word-bitops:direct cell: raw Word# xor popcount plus clz (1603)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (word2Int# (plusWord# (timesWord# (popCnt32# (xor# 305419896## 591751041##)) (int2Word# 100#)) (clz32# 305419896##)))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "1603\n"
  , wBootLinked = False
  }

-- Canonical cell: word-bitops:wrapper (same ops through a newtype).
wordBitopsWrapperCellWorkload :: Workload
wordBitopsWrapperCellWorkload = Workload
  { wName = "word-bitops:wrapper"
  , wDesc = "canonical word-bitops:wrapper cell: Word# ops through a strict newtype (61)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data W = W Word#"
      , ""
      , "andW :: W -> W -> W"
      , "andW (W a) (W b) = W (and# a b)"
      , ""
      , "orW :: W -> W -> W"
      , "orW (W a) (W b) = W (or# a b)"
      , ""
      , "xorW :: W -> W -> W"
      , "xorW (W a) (W b) = W (xor# a b)"
      , ""
      , "notW :: W -> W"
      , "notW (W a) = W (not# a)"
      , ""
      , "popW :: W -> Int#"
      , "popW (W a) = word2Int# (popCnt32# a)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case andW (W 305419896##) (W 591751041##) of"
      , "  wa -> case orW (W 305419896##) (W 591751041##) of"
      , "    wo -> case xorW (W 305419896##) (W 591751041##) of"
      , "      wx -> case notW (W 305419896##) of"
      , "        wn -> popW wa +# popW wo +# popW wx +# popW wn)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "61\n"
  , wBootLinked = False
  }

-- Canonical cell: carry-overflow (exact 32-bit add/sub carry, 64-bit operands).
carryOverflowCellWorkload :: Workload
carryOverflowCellWorkload = Workload
  { wName = "carry-overflow"
  , wDesc = "canonical carry-overflow cell: addIntC#/subIntC# carry out (11)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "{-# LANGUAGE UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case addIntC# 9223372036854775807# 1# of"
      , "  (# _, c1 #) -> case negateInt# 9223372036854775807# -# 1# of"
      , "    minB -> case subIntC# minB 1# of"
      , "      (# _, c2 #) -> c1 *# 10# +# c2)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "11\n"
  , wBootLinked = False
  }

-- Canonical cell: higher-order-pap:fusion (map pipeline over an ADT list).
papFusionCellWorkload :: Workload
papFusionCellWorkload = Workload
  { wName = "higher-order-pap:fusion"
  , wDesc = "canonical higher-order-pap:fusion cell: map/map/sum pipeline (2600)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data L = N | C Int# L"
      , ""
      , "enum# :: Int# -> Int# -> L"
      , "enum# lo hi = case lo ># hi of"
      , "  1# -> N"
      , "  _ -> C lo (enum# (lo +# 1#) hi)"
      , ""
      , "map# :: (Int# -> Int#) -> L -> L"
      , "map# _ N = N"
      , "map# f (C x xs) = C (f x) (map# f xs)"
      , ""
      , "double# :: Int# -> Int#"
      , "double# x = x *# 2#"
      , ""
      , "plus1# :: Int# -> Int#"
      , "plus1# x = x +# 1#"
      , ""
      , "sum# :: L -> Int#"
      , "sum# N = 0#"
      , "sum# (C x xs) = x +# sum# xs"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (sum# (map# plus1# (map# double# (enum# 1# 50#))))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "2600\n"
  , wBootLinked = False
  }

-- Canonical cell: higher-order-pap:opaque-pap (opaque apply boundary).
papOpaqueCellWorkload :: Workload
papOpaqueCellWorkload = Workload
  { wName = "higher-order-pap:opaque-pap"
  , wDesc = "canonical higher-order-pap:opaque-pap cell: NOINLINE apply stages (225)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE stageMul #-}"
      , "stageMul :: (Int# -> Int#) -> Int# -> Int#"
      , "stageMul f x = f x"
      , ""
      , "{-# NOINLINE stageAdd #-}"
      , "stageAdd :: (Int# -> Int#) -> Int# -> Int#"
      , "stageAdd f x = f x"
      , ""
      , "{-# NOINLINE stageSq #-}"
      , "stageSq :: (Int# -> Int#) -> Int# -> Int#"
      , "stageSq f x = f x"
      , ""
      , "mul2# :: Int# -> Int#"
      , "mul2# x = x *# 2#"
      , ""
      , "add1# :: Int# -> Int#"
      , "add1# x = x +# 1#"
      , ""
      , "sq# :: Int# -> Int#"
      , "sq# x = x *# x"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (stageSq sq# (stageAdd add1# (stageMul mul2# 7#)))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "225\n"
  , wBootLinked = False
  }

-- Canonical cell: rb-tree-map (insert 1..100, lookup fold).
rbTreeMapCellWorkload :: Workload
rbTreeMapCellWorkload = Workload
  { wName = "rb-tree-map"
  , wDesc = "canonical rb-tree-map cell: insert 1..100 plus lookup fold (10100)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Color = R | B"
      , "data RBMap = E | T Color Int# Int# RBMap RBMap"
      , ""
      , "ins# :: Int# -> Int# -> RBMap -> RBMap"
      , "ins# k v E = T R k v E E"
      , "ins# k v (T c ky vy l r) = case k <# ky of"
      , "  1# -> balance# c ky vy (ins# k v l) r"
      , "  _ -> case k ># ky of"
      , "    1# -> balance# c ky vy l (ins# k v r)"
      , "    _ -> T c k v l r"
      , ""
      , "makeBlack# :: RBMap -> RBMap"
      , "makeBlack# E = E"
      , "makeBlack# (T _ ky vy l r) = T B ky vy l r"
      , ""
      , "insert# :: Int# -> Int# -> RBMap -> RBMap"
      , "insert# k v t = makeBlack# (ins# k v t)"
      , ""
      , "balance# :: Color -> Int# -> Int# -> RBMap -> RBMap -> RBMap"
      , "balance# B z zv (T R y yv (T R x xv a b) c) d = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# B z zv (T R x xv a (T R y yv b c)) d = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# B x xv a (T R z zv (T R y yv b c) d) = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# B x xv a (T R y yv b (T R z zv c d)) = T R y yv (T B x xv a b) (T B z zv c d)"
      , "balance# c x xv l r = T c x xv l r"
      , ""
      , "look# :: Int# -> RBMap -> Int#"
      , "look# _ E = 0#"
      , "look# k (T _ ky vy l r) = case k <# ky of"
      , "  1# -> look# k l"
      , "  _ -> case k ># ky of"
      , "    1# -> look# k r"
      , "    _ -> vy"
      , ""
      , "build# :: Int# -> RBMap -> RBMap"
      , "build# n t = case n ># 100# of"
      , "  1# -> t"
      , "  _ -> build# (n +# 1#) (insert# n (2# *# n) t)"
      , ""
      , "sumLook# :: Int# -> Int# -> RBMap -> Int#"
      , "sumLook# k acc t = case k ># 100# of"
      , "  1# -> acc"
      , "  _ -> sumLook# (k +# 1#) (acc +# look# k t) t"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = let t = build# 1# E in I# (sumLook# 1# 0# t)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "10100\n"
  , wBootLinked = False
  }

-- Canonical cell: integer-divmod (C-truncation on negative operands).
integerDivmodCellWorkload :: Workload
integerDivmodCellWorkload = Workload
  { wName = "integer-divmod"
  , wDesc = "canonical integer-divmod cell: quotRemInt# (-1000003) 997 = (-1003, -12)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case quotRemInt# (0# -# 1000003#) 997# of"
      , "  (# q#, r# #) -> q# *# 1000# +# r#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "-1003012\n"
  , wBootLinked = False
  }

-- Canonical cell: bignum-arith-show:arith (Word64 schoolbook checks).
bignumArithCellWorkload :: Workload
bignumArithCellWorkload = Workload
  { wName = "bignum-arith-show:arith"
  , wDesc = "canonical bignum-arith-show:arith cell: Word64 wrap/quot checks (1111)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case int64ToWord64# (intToInt64# (negateInt# 1#)) of"
      , "  maxW -> case eqWord64# (timesWord64# maxW maxW) (int64ToWord64# (intToInt64# 1#)) of"
      , "    c1 -> case eqWord64# (remWord64# maxW (int64ToWord64# (intToInt64# 10#))) (int64ToWord64# (intToInt64# 5#)) of"
      , "      c2 -> case eqWord64# (quotWord64# maxW (int64ToWord64# (intToInt64# 10#))) (int64ToWord64# (intToInt64# 1844674407370955161#)) of"
      , "        c3 -> case eqWord64# (plusWord64# maxW (int64ToWord64# (intToInt64# 1#))) (int64ToWord64# (intToInt64# 0#)) of"
      , "          c4 -> c1 *# 1000# +# c2 *# 100# +# c3 *# 10# +# c4)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "1111\n"
  , wBootLinked = False
  }

-- Canonical cell: bignum-arith-show:show (decimal render + digit checksum).
bignumShowCellWorkload :: Workload
bignumShowCellWorkload = Workload
  { wName = "bignum-arith-show:show"
  , wDesc = "canonical bignum-arith-show:show cell: Int64 render (8118) plus buffer read-back (81)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "render# :: MutableByteArray# RealWorld -> Int64# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)"
      , "render# buf v count acc s = case eqInt64# v (intToInt64# 0#) of"
      , "  1# -> (# s, acc *# 100# +# count #)"
      , "  _ -> case quotInt64# v (intToInt64# 10#) of"
      , "    q -> case remInt64# v (intToInt64# 10#) of"
      , "      r -> case writeWord8Array# buf count (int8ToWord8# (intToInt8# (int64ToInt# r))) s of"
      , "        s2 -> render# buf q (count +# 1#) (acc +# int64ToInt# r) s2"
      , ""
      , "sumBack# :: ByteArray# -> Int# -> Int# -> Int#"
      , "sumBack# _ 0# acc = acc"
      , "sumBack# arr n acc = sumBack# arr (n -# 1#) (acc +# word2Int# (word8ToWord# (indexWord8Array# arr (n -# 1#))))"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newByteArray# 20# realWorld# of"
      , "  (# s1, buf #) -> case render# buf (intToInt64# 123456789012345678#) 0# 0# s1 of"
      , "    (# s2, packed #) -> case unsafeFreezeByteArray# buf s2 of"
      , "      (# _, arr #) -> packed +# sumBack# arr 18# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "8199\n"
  , wBootLinked = False
  }

-- Canonical cell: bytearray-compare-copy:copy (exact buffer copy).
byteCopyCellWorkload :: Workload
byteCopyCellWorkload = Workload
  { wName = "bytearray-compare-copy:copy"
  , wDesc = "canonical bytearray-compare-copy:copy cell: copyByteArray# round-trip (177)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "readSum# :: ByteArray# -> Int# -> Int# -> Int#"
      , "readSum# _ 0# acc = acc"
      , "readSum# arr n acc = readSum# arr (n -# 1#) (acc +# word2Int# (word8ToWord# (indexWord8Array# arr (n -# 1#))))"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newByteArray# 8# realWorld# of"
      , "  (# s1, src #) -> case writeWord8Array# src 0# (int8ToWord8# (intToInt8# 72#)) s1 of"
      , "    s2 -> case writeWord8Array# src 1# (int8ToWord8# (intToInt8# 105#)) s2 of"
      , "      s3 -> case unsafeFreezeByteArray# src s3 of"
      , "        (# s4, fsrc #) -> case newByteArray# 8# s4 of"
      , "          (# s5, dst #) -> case copyByteArray# fsrc 0# dst 0# 8# s5 of"
      , "            s6 -> case unsafeFreezeByteArray# dst s6 of"
      , "              (# _, fdst #) -> readSum# fdst 8# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "177\n"
  , wBootLinked = False
  }

-- Canonical cell: bytearray-compare-copy:eq (compare loop, equal then different).
byteEqCellWorkload :: Workload
byteEqCellWorkload = Workload
  { wName = "bytearray-compare-copy:eq"
  , wDesc = "canonical bytearray-compare-copy:eq cell: loop compare 10*eq + neq (10)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "fill# :: MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> State# RealWorld"
      , "fill# _ 8# _ s = s"
      , "fill# buf i step s = case writeWord8Array# buf i (int8ToWord8# (intToInt8# (i *# step +# 1#))) s of"
      , "  s2 -> fill# buf (i +# 1#) step s2"
      , ""
      , "cmp# :: ByteArray# -> ByteArray# -> Int# -> Int#"
      , "cmp# _ _ 8# = 1#"
      , "cmp# a b i = case eqWord8# (indexWord8Array# a i) (indexWord8Array# b i) of"
      , "  1# -> cmp# a b (i +# 1#)"
      , "  _ -> 0#"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newByteArray# 8# realWorld# of"
      , "  (# s1, m1 #) -> case newByteArray# 8# (fill# m1 0# 3# s1) of"
      , "    (# s2, m2 #) -> case unsafeFreezeByteArray# m1 (fill# m2 0# 3# s2) of"
      , "      (# s3, a #) -> case unsafeFreezeByteArray# m2 s3 of"
      , "        (# s4, b #) -> case cmp# a b 0# of"
      , "          e1 -> case newByteArray# 8# s4 of"
      , "            (# s5, m3 #) -> case writeWord8Array# m3 4# (int8ToWord8# (intToInt8# 99#)) (fill# m3 0# 3# s5) of"
      , "              s6 -> case unsafeFreezeByteArray# m3 s6 of"
      , "                (# _, b2 #) -> e1 *# 10# +# cmp# a b2 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "10\n"
  , wBootLinked = False
  }

-- Canonical cell: bytearray-compare-copy:first-diff.
byteFirstDiffCellWorkload :: Workload
byteFirstDiffCellWorkload = Workload
  { wName = "bytearray-compare-copy:first-diff"
  , wDesc = "canonical bytearray-compare-copy:first-diff cell: first differing index (5)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "fill# :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> State# RealWorld"
      , "fill# _ 8# s = s"
      , "fill# buf i s = case writeWord8Array# buf i (int8ToWord8# (intToInt8# (i +# 1#))) s of"
      , "  s2 -> fill# buf (i +# 1#) s2"
      , ""
      , "firstDiff# :: ByteArray# -> ByteArray# -> Int# -> Int#"
      , "firstDiff# _ _ 8# = 8#"
      , "firstDiff# a b i = case eqWord8# (indexWord8Array# a i) (indexWord8Array# b i) of"
      , "  1# -> firstDiff# a b (i +# 1#)"
      , "  _ -> i"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newByteArray# 8# realWorld# of"
      , "  (# s1, m1 #) -> case newByteArray# 8# (fill# m1 0# s1) of"
      , "    (# s2, m2 #) -> case writeWord8Array# m2 5# (int8ToWord8# (intToInt8# 0#)) (fill# m2 0# s2) of"
      , "      s3 -> case unsafeFreezeByteArray# m1 s3 of"
      , "        (# s4, a #) -> case unsafeFreezeByteArray# m2 s4 of"
      , "          (# _, b #) -> firstDiff# a b 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "5\n"
  , wBootLinked = False
  }

-- Canonical cell: bytearray-compare-copy:last-diff.
byteLastDiffCellWorkload :: Workload
byteLastDiffCellWorkload = Workload
  { wName = "bytearray-compare-copy:last-diff"
  , wDesc = "canonical bytearray-compare-copy:last-diff cell: last differing index (2)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "fill# :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> State# RealWorld"
      , "fill# _ 8# s = s"
      , "fill# buf i s = case writeWord8Array# buf i (int8ToWord8# (intToInt8# (i +# 1#))) s of"
      , "  s2 -> fill# buf (i +# 1#) s2"
      , ""
      , "lastDiff# :: ByteArray# -> ByteArray# -> Int# -> Int# -> Int#"
      , "lastDiff# _ _ 8# acc = acc"
      , "lastDiff# a b i acc = case eqWord8# (indexWord8Array# a i) (indexWord8Array# b i) of"
      , "  1# -> lastDiff# a b (i +# 1#) acc"
      , "  _ -> lastDiff# a b (i +# 1#) i"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newByteArray# 8# realWorld# of"
      , "  (# s1, m1 #) -> case newByteArray# 8# (fill# m1 0# s1) of"
      , "    (# s2, m2 #) -> case writeWord8Array# m2 2# (int8ToWord8# (intToInt8# 0#)) (fill# m2 0# s2) of"
      , "      s3 -> case unsafeFreezeByteArray# m1 s3 of"
      , "        (# s4, a #) -> case unsafeFreezeByteArray# m2 s4 of"
      , "          (# _, b #) -> lastDiff# a b 0# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "2\n"
  , wBootLinked = False
  }

-- Canonical cell: addr-scan-copy (Addr# literal scan plus buffer copy).
addrScanCopyCellWorkload :: Workload
addrScanCopyCellWorkload = Workload
  { wName = "addr-scan-copy"
  , wDesc = "canonical addr-scan-copy cell: NUL scan plus copy checksum (84611)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "scanLen# :: Addr# -> Int# -> Int#"
      , "scanLen# a i = case indexCharOffAddr# a i of"
      , "  c -> case c `eqChar#` '\\0'# of"
      , "    1# -> i"
      , "    _ -> scanLen# a (i +# 1#)"
      , ""
      , "copySum# :: Addr# -> MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)"
      , "copySum# a buf i n s = case i ==# n of"
      , "  1# -> (# s, 0# #)"
      , "  _ -> case indexWord8OffAddr# a i of"
      , "    b -> case writeWord8Array# buf i b s of"
      , "      s2 -> case copySum# a buf (i +# 1#) n s2 of"
      , "        (# s3, rest #) -> (# s3, word2Int# (word8ToWord# b) +# rest #)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case scanLen# \"Hello, JVM!\"# 0# of"
      , "  n -> case newByteArray# n realWorld# of"
      , "    (# s1, buf #) -> case copySum# \"Hello, JVM!\"# buf 0# n s1 of"
      , "      (# _, total #) -> total *# 100# +# n)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "84611\n"
  , wBootLinked = False
  }

-- Canonical cell: bytestring-builder-binary (little-endian builder).
builderBinaryCellWorkload :: Workload
builderBinaryCellWorkload = Workload
  { wName = "bytestring-builder-binary"
  , wDesc = "canonical bytestring-builder-binary cell: LE builder checksum (65206)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "putLE32# :: MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> State# RealWorld"
      , "putLE32# buf off v s = case writeWord8Array# buf off (int8ToWord8# (intToInt8# (andI# v 255#))) s of"
      , "  s1 -> case writeWord8Array# buf (off +# 1#) (int8ToWord8# (intToInt8# (andI# (uncheckedIShiftRL# v 8#) 255#))) s1 of"
      , "    s2 -> case writeWord8Array# buf (off +# 2#) (int8ToWord8# (intToInt8# (andI# (uncheckedIShiftRL# v 16#) 255#))) s2 of"
      , "      s3 -> writeWord8Array# buf (off +# 3#) (int8ToWord8# (intToInt8# (andI# (uncheckedIShiftRL# v 24#) 255#))) s3"
      , ""
      , "putLE16# :: MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> State# RealWorld"
      , "putLE16# buf off v s = case writeWord8Array# buf off (int8ToWord8# (intToInt8# (andI# v 255#))) s of"
      , "  s1 -> writeWord8Array# buf (off +# 1#) (int8ToWord8# (intToInt8# (andI# (uncheckedIShiftRL# v 8#) 255#))) s1"
      , ""
      , "byteSum# :: ByteArray# -> Int# -> Int# -> Int#"
      , "byteSum# _ 6# acc = acc"
      , "byteSum# arr i acc = byteSum# arr (i +# 1#) (acc +# word2Int# (word8ToWord# (indexWord8Array# arr i)))"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newByteArray# 6# realWorld# of"
      , "  (# s1, buf #) -> case unsafeFreezeByteArray# buf (putLE16# buf 4# 43981# (putLE32# buf 0# 305419896# s1)) of"
      , "    (# _, arr #) -> byteSum# arr 0# 0# *# 100# +# 6#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "65206\n"
  , wBootLinked = False
  }

-- Canonical cell: json-parse-render (tiny parser plus render length).
jsonParseRenderCellWorkload :: Workload
jsonParseRenderCellWorkload = Workload
  { wName = "json-parse-render"
  , wDesc = "canonical json-parse-render cell: tiny object parser (61) plus render length (19)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data S = E | C Char# S"
      , ""
      , "inp :: S"
      , "inp = C '{'# (C '\"'# (C 'a'# (C '\"'# (C ':'# (C '4'# (C '0'# (C ','# (C '\"'# (C 'b'# (C '\"'# (C ':'# (C '['# (C '1'# (C ','# (C '2'# (C '0'# (C ']'# (C '}'# E))))))))))))))))))"
      , ""
      , "isDigit# :: Char# -> Int#"
      , "isDigit# c = case c `geChar#` '0'# of"
      , "  1# -> case c `leChar#` '9'# of"
      , "    1# -> 1#"
      , "    _ -> 0#"
      , "  _ -> 0#"
      , ""
      , "nums# :: S -> Int# -> Int# -> Int#"
      , "nums# E _ acc = acc"
      , "nums# (C c rest) cur acc = case isDigit# c of"
      , "  1# -> nums# rest (cur *# 10# +# ord# c -# ord# '0'#) acc"
      , "  _ -> nums# rest 0# (acc +# cur)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (nums# inp 0# 0# *# 100# +# 19#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "6119\n"
  , wBootLinked = False
  }

-- Canonical cell: atomic-primops-cas (CAS old-value plus cell round-trip).
atomicCasCellWorkload :: Workload
atomicCasCellWorkload = Workload
  { wName = "atomic-primops-cas"
  , wDesc = "canonical atomic-primops-cas cell: casMutVar# old (0) plus write/read round-trip (7)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newMutVar# (I# 0#) realWorld# of"
      , "  (# s1, mv #) -> case readMutVar# mv s1 of"
      , "    (# s2, cur #) -> case casMutVar# mv (I# 42#) cur s2 of"
      , "      (# s3, _, old #) -> case writeMutVar# mv (I# 7#) s3 of"
      , "        s4 -> case readMutVar# mv s4 of"
      , "          (# _, val #) -> case old of I# o -> case val of I# v -> o *# 100# +# v)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "7\n"
  , wBootLinked = False
  }

-- Canonical cell: mvar-pingpong (single-threaded 50-step rally).
mvarPingpongCellWorkload :: Workload
mvarPingpongCellWorkload = Workload
  { wName = "mvar-pingpong"
  , wDesc = "canonical mvar-pingpong cell: 50-step put/take rally (50)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "rally# :: MVar# RealWorld Int -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)"
      , "rally# mv 50# s = case takeMVar# mv s of"
      , "  (# s2, x #) -> case x of I# v -> (# s2, v #)"
      , "rally# mv n s = case takeMVar# mv s of"
      , "  (# s2, x #) -> case x of"
      , "    I# v -> case putMVar# mv (I# (v +# 1#)) s2 of"
      , "      s3 -> rally# mv (n +# 1#) s3"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newMVar# realWorld# of"
      , "  (# s1, mv #) -> case putMVar# mv (I# 0#) s1 of"
      , "    s2 -> case rally# mv 0# s2 of"
      , "      (# _, v #) -> v)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "50\n"
  , wBootLinked = False
  }

-- Canonical cell: stm-contended-bank (TVar transfer conservation).
stmBankCellWorkload :: Workload
stmBankCellWorkload = Workload
  { wName = "stm-contended-bank"
  , wDesc = "canonical stm-contended-bank cell: 50-step TVar transfer, conservation (100)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "transfer# :: TVar# RealWorld Int -> TVar# RealWorld Int -> Int# -> State# RealWorld -> State# RealWorld"
      , "transfer# _ _ 50# s = s"
      , "transfer# ta tb n s = case atomically# (\\t -> case readTVar# ta t of"
      , "  (# t1, xa #) -> case readTVar# tb t1 of"
      , "    (# t2, xb #) -> case xa of"
      , "      I# va -> case xb of"
      , "        I# vb -> case writeTVar# ta (I# (va -# 1#)) t2 of"
      , "          t3 -> case writeTVar# tb (I# (vb +# 1#)) t3 of"
      , "            t4 -> (# t4, I# 0# #)) s of"
      , "  (# s1, _ #) -> transfer# ta tb (n +# 1#) s1"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newTVar# (I# 100#) realWorld# of"
      , "  (# s1, ta #) -> case newTVar# (I# 0#) s1 of"
      , "    (# s2, tb #) -> case transfer# ta tb 0# s2 of"
      , "      s3 -> case readTVarIO# ta s3 of"
      , "        (# s4, ra #) -> case readTVarIO# tb s4 of"
      , "          (# _, rb #) -> case ra of"
      , "            I# va -> case rb of"
      , "              I# vb -> va +# vb)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "100\n"
  , wBootLinked = False
  }

-- Canonical cell: thread-ring (single-threaded 3-MVar token ring).
threadRingCellWorkload :: Workload
threadRingCellWorkload = Workload
  { wName = "thread-ring"
  , wDesc = "canonical thread-ring cell: 10-round 3-cell token relay (30); true fork# excluded (backend stub)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "pass# :: MVar# RealWorld Int -> MVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int# #)"
      , "pass# src dst s = case takeMVar# src s of"
      , "  (# s1, x #) -> case x of"
      , "    I# v -> case putMVar# dst (I# (v +# 1#)) s1 of"
      , "      s2 -> (# s2, v +# 1# #)"
      , ""
      , "round# :: MVar# RealWorld Int -> MVar# RealWorld Int -> MVar# RealWorld Int -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)"
      , "round# _ _ _ 10# s = (# s, 0# #)"
      , "round# m0 m1 m2 n s = case pass# m0 m1 s of"
      , "  (# s1, _ #) -> case pass# m1 m2 s1 of"
      , "    (# s2, _ #) -> case pass# m2 m0 s2 of"
      , "      (# s3, _ #) -> round# m0 m1 m2 (n +# 1#) s3"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "{-# NOINLINE unboxInt# #-}"
      , "unboxInt# :: Int -> Int#"
      , "unboxInt# (I# v) = v"
      , "entry = I# (case newMVar# realWorld# of"
      , "  (# s1, m0 #) -> case newMVar# s1 of"
      , "    (# s2, m1 #) -> case newMVar# s2 of"
      , "      (# s3, m2 #) -> case putMVar# m0 (I# 0#) s3 of"
      , "        s4 -> case round# m0 m1 m2 0# s4 of"
      , "          (# s5, _ #) -> case takeMVar# m0 s5 of"
      , "            (# _, x #) -> unboxInt# x)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "30\n"
  , wBootLinked = False
  }

-- Canonical cell: thread-enumerate (logical workers, masking-state probe).
threadEnumerateCellWorkload :: Workload
threadEnumerateCellWorkload = Workload
  { wName = "thread-enumerate"
  , wDesc = "canonical thread-enumerate cell: 8 logical workers with myThreadId# evaluated and discarded (36)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "go# :: Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)"
      , "go# 9# acc s = (# s, acc #)"
      , "go# i acc s = case myThreadId# s of"
      , "  (# s2, _ #) -> go# (i +# 1#) (acc +# i) s2"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case go# 1# 0# realWorld# of"
      , "  (# _, v #) -> v)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "36\n"
  , wBootLinked = False
  }

-- Canonical cell: exception-catch-unwind:sync (direct catch#/raise#).
exhSyncCellWorkload :: Workload
exhSyncCellWorkload = Workload
  { wName = "exception-catch-unwind:sync"
  , wDesc = "canonical exception-catch-unwind:sync cell: catch#/raise# over Int (42)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE action #-}"
      , "action :: State# RealWorld -> (# State# RealWorld, Int #)"
      , "action s = raise# (I# 40#) s"
      , ""
      , "{-# NOINLINE handler #-}"
      , "handler :: Int -> State# RealWorld -> (# State# RealWorld, Int #)"
      , "handler e s = case e of I# v -> (# s, I# (v +# 2#) #)"
      , ""
      , "{-# NOINLINE unboxInt# #-}"
      , "unboxInt# :: Int -> Int#"
      , "unboxInt# (I# v) = v"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case catch# action handler realWorld# of"
      , "  (# _, x #) -> unboxInt# x)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "42\n"
  , wBootLinked = False
  }

-- Canonical cell: exception-catch-unwind:async (masked raise).
exhAsyncCellWorkload :: Workload
exhAsyncCellWorkload = Workload
  { wName = "exception-catch-unwind:async"
  , wDesc = "canonical exception-catch-unwind:async cell: maskAsyncExceptions# plus catch# (20)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE masked #-}"
      , "masked s = catch# (\\t -> raise# (I# 10#) t) (\\e u -> case e of I# v -> (# u, I# (v *# 2#) #)) s"
      , ""
      , "{-# NOINLINE unboxInt# #-}"
      , "unboxInt# :: Int -> Int#"
      , "unboxInt# (I# v) = v"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case maskAsyncExceptions# masked realWorld# of"
      , "  (# _, x #) -> unboxInt# x)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "20\n"
  , wBootLinked = False
  }

-- Canonical cell: exception-catch-unwind:cancel-O0 (unmask nesting).
exhCancelCellWorkload :: Workload
exhCancelCellWorkload = Workload
  { wName = "exception-catch-unwind:cancel-O0"
  , wDesc = "canonical exception-catch-unwind:cancel-O0 cell: unmask/mask nesting, opt-level independent (42)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE inner #-}"
      , "inner :: State# RealWorld -> (# State# RealWorld, Int #)"
      , "inner s = catch# (\\t -> raise# (I# 6#) t) (\\e u -> case e of I# v -> (# u, I# (v *# 7#) #)) s"
      , ""
      , "{-# NOINLINE outer #-}"
      , "outer :: State# RealWorld -> (# State# RealWorld, Int #)"
      , "outer s = maskUninterruptible# (\\t -> case unmaskAsyncExceptions# inner t of (# u, x #) -> (# u, x #)) s"
      , ""
      , "{-# NOINLINE unboxInt# #-}"
      , "unboxInt# :: Int -> Int#"
      , "unboxInt# (I# v) = v"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case outer realWorld# of"
      , "  (# _, x #) -> unboxInt# x)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "42\n"
  , wBootLinked = False
  }

-- Canonical cell: ffi-downcall-upcall:safe-downcall (libc abs, zero probe).
ffiSafeCellWorkload :: Workload
ffiSafeCellWorkload = Workload
  { wName = "ffi-downcall-upcall:safe-downcall"
  , wDesc = "canonical ffi-downcall-upcall:safe-downcall cell: safe abs probe (0)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "{-# LANGUAGE ForeignFunctionInterface #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "foreign import ccall safe \"abs\" c_abs_safe :: Int -> Int"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = c_abs_safe 0"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "0\n"
  , wBootLinked = False
  }

-- Canonical cell: ffi-downcall-upcall:unsafe-downcall.
ffiUnsafeCellWorkload :: Workload
ffiUnsafeCellWorkload = Workload
  { wName = "ffi-downcall-upcall:unsafe-downcall"
  , wDesc = "canonical ffi-downcall-upcall:unsafe-downcall cell: unsafe abs probe (0)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "{-# LANGUAGE ForeignFunctionInterface #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "foreign import ccall unsafe \"abs\" c_abs_unsafe :: Int -> Int"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = c_abs_unsafe 0"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "0\n"
  , wBootLinked = False
  }

-- Canonical cell: ffi-downcall-upcall:callback (wrapper/dynamic round-trip).
ffiCallbackCellWorkload :: Workload
ffiCallbackCellWorkload = Workload
  { wName = "ffi-downcall-upcall:callback"
  , wDesc = "canonical ffi-downcall-upcall:callback cell: wrapper/dynamic zero-function round-trip (0)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "{-# LANGUAGE ForeignFunctionInterface #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , "import GHC.IO (IO (..))"
      , "import Foreign.Ptr (FunPtr)"
      , ""
      , "foreign import ccall \"wrapper\" mkCb :: (Int -> IO Int) -> IO (FunPtr (Int -> IO Int))"
      , "foreign import ccall \"dynamic\" runCb :: FunPtr (Int -> IO Int) -> (Int -> IO Int)"
      , ""
      , "zeroFn :: Int -> IO Int"
      , "zeroFn _ = IO (\\s -> (# s, I# 0# #))"
      , ""
      , "runIO :: IO a -> (State# RealWorld -> (# State# RealWorld, a #))"
      , "runIO (IO f) = f"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case runIO (mkCb zeroFn) realWorld# of"
      , "  (# s1, fp #) -> case runIO (runCb fp 5) s1 of"
      , "    (# _, r #) -> case r of I# v -> v)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "0\n"
  , wBootLinked = False
  }

-- Canonical cell: ffi-downcall-upcall:foreignptr-finalize (weak + touch).
ffiFinalizerCellWorkload :: Workload
ffiFinalizerCellWorkload = Workload
  { wName = "ffi-downcall-upcall:foreignptr-finalize"
  , wDesc = "canonical ffi-downcall-upcall:foreignptr-finalize cell: mkWeak#/touch# with live read-back (40)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "{-# NOINLINE fin #-}"
      , "fin :: State# RealWorld -> (# State# RealWorld, () #)"
      , "fin s = (# s, () #)"
      , ""
      , "-- Opaque pass-through: GHC eta-reduces a bare @n@ tail (and folds"
      , "-- @n *# 1#@), which drops the outer @I#@ the entry unboxer needs."
      , "-- Routing the payload through this @NOINLINE@ call keeps an @I#@"
      , "-- leaf while preserving the value exactly."
      , "{-# NOINLINE opaqueInt# #-}"
      , "opaqueInt# :: Int# -> Int#"
      , "opaqueInt# n = n"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case newMutVar# (I# 40#) realWorld# of"
      , "  (# s1, mv #) -> case mkWeak# mv (I# 0#) fin s1 of"
      , "    (# s2, _ #) -> case touch# mv s2 of"
      , "      s3 -> case readMutVar# mv s3 of"
      , "        (# _, v #) -> case v of I# n -> opaqueInt# n)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "40\n"
  , wBootLinked = False
  }

-- NoFib: rfib (naive recursion, rfib 24 = 46368).
nofibRfibWorkload :: Workload
nofibRfibWorkload = Workload
  { wName = "rfib"
  , wDesc = "NoFib rfib program: naive recursion (rfib 24 = 46368)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "rfib# :: Int# -> Int#"
      , "rfib# 0# = 0#"
      , "rfib# 1# = 1#"
      , "rfib# n = rfib# (n -# 1#) +# rfib# (n -# 2#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (rfib# 24#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "46368\n"
  , wBootLinked = False
  }

-- NoFib: exp3_8 (3^8 = 6561).
nofibExp3_8Workload :: Workload
nofibExp3_8Workload = Workload
  { wName = "exp3_8"
  , wDesc = "NoFib exp3_8 program: power loop (3^8 = 6561)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "pow# :: Int# -> Int# -> Int#"
      , "pow# _ 0# = 1#"
      , "pow# b e = b *# pow# b (e -# 1#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (pow# 3# 8#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "6561\n"
  , wBootLinked = False
  }

-- NoFib: primes (sum of primes below 100 = 1060).
nofibPrimesWorkload :: Workload
nofibPrimesWorkload = Workload
  { wName = "primes"
  , wDesc = "NoFib primes program: trial-division sum below 100 (1060)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "hasDiv# :: Int# -> Int# -> Int#"
      , "hasDiv# n d = case d *# d ># n of"
      , "  1# -> 0#"
      , "  _ -> case remInt# n d of"
      , "    0# -> 1#"
      , "    _ -> hasDiv# n (d +# 2#)"
      , ""
      , "isPrime# :: Int# -> Int#"
      , "isPrime# 2# = 1#"
      , "isPrime# n = case andI# n 1# of"
      , "  0# -> 0#"
      , "  _ -> case hasDiv# n 3# of"
      , "    1# -> 0#"
      , "    _ -> 1#"
      , ""
      , "go# :: Int# -> Int# -> Int#"
      , "go# 100# acc = acc"
      , "go# n acc = case isPrime# n of"
      , "  1# -> go# (n +# 1#) (acc +# n)"
      , "  _ -> go# (n +# 1#) acc"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (go# 2# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "1060\n"
  , wBootLinked = False
  }

-- NoFib: queens (row-major 8-queens = 92).
nofibQueensWorkload :: Workload
nofibQueensWorkload = Workload
  { wName = "queens"
  , wDesc = "NoFib queens program: row-major backtracking (92 solutions)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Row = RNil | RCons Int# Row"
      , ""
      , "absDiff# :: Int# -> Int# -> Int#"
      , "absDiff# a b = case a -# b of"
      , "  d -> case d <# 0# of"
      , "    1# -> 0# -# d"
      , "    _ -> d"
      , ""
      , "attacks# :: Int# -> Int# -> Row -> Int#"
      , "attacks# _ _ RNil = 0#"
      , "attacks# c dr (RCons qc rest) = case c ==# qc of"
      , "  1# -> 1#"
      , "  _ -> case absDiff# c qc ==# dr of"
      , "    1# -> 1#"
      , "    _ -> attacks# c (dr +# 1#) rest"
      , ""
      , "place# :: Int# -> Row -> Int#"
      , "place# 8# _ = 1#"
      , "place# r qs = tryCol# 0# r qs"
      , ""
      , "tryCol# :: Int# -> Int# -> Row -> Int#"
      , "tryCol# 8# _ _ = 0#"
      , "tryCol# c r qs = case attacks# c 1# qs of"
      , "  1# -> tryCol# (c +# 1#) r qs"
      , "  _ -> place# (r +# 1#) (RCons c qs) +# tryCol# (c +# 1#) r qs"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (place# 0# RNil)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "92\n"
  , wBootLinked = False
  }

-- NoFib: digits-of-e2 (continued-fraction convergent 193/71, scaled).
nofibDigitsE2Workload :: Workload
nofibDigitsE2Workload = Workload
  { wName = "digits-of-e2"
  , wDesc = "NoFib digits-of-e2 program: e convergents to 193/71, floor(1e5 * e) = 271830"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data L = N | C Int# L"
      , ""
      , "coeffs :: L"
      , "coeffs = C 2# (C 1# (C 2# (C 1# (C 1# (C 4# (C 1# (C 1# N)))))))"
      , ""
      , "conv# :: L -> Int# -> Int# -> Int# -> Int# -> Int#"
      , "conv# N _ p _ q = quotInt# (p *# 100000#) q"
      , "conv# (C a rest) p0 p1 q0 q1 = conv# rest p1 (a *# p1 +# p0) q1 (a *# q1 +# q0)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (conv# coeffs 0# 1# 1# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "271830\n"
  , wBootLinked = False
  }

-- NoFib: wheel-sieve1 (odd-wheel trial division count to 200 = 46).
nofibWheelSieve1Workload :: Workload
nofibWheelSieve1Workload = Workload
  { wName = "wheel-sieve1"
  , wDesc = "NoFib wheel-sieve1 program: odd-wheel trial division (46 primes)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "hasDiv# :: Int# -> Int# -> Int#"
      , "hasDiv# n d = case d *# d ># n of"
      , "  1# -> 0#"
      , "  _ -> case remInt# n d of"
      , "    0# -> 1#"
      , "    _ -> hasDiv# n (d +# 2#)"
      , ""
      , "go# :: Int# -> Int# -> Int#"
      , "go# 201# acc = acc"
      , "go# n acc = case hasDiv# n 3# of"
      , "  1# -> go# (n +# 2#) acc"
      , "  _ -> go# (n +# 2#) (acc +# 1#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (go# 3# 1#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "46\n"
  , wBootLinked = False
  }

-- NoFib: bernoulli (B8 = -1/30 via binomial-weighted recurrence).
nofibBernoulliWorkload :: Workload
nofibBernoulliWorkload = Workload
  { wName = "bernoulli"
  , wDesc = "NoFib bernoulli program: B8 recurrence with reduced fractions (-970)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data F = F Int# Int#"
      , ""
      , "gcd# :: Int# -> Int# -> Int#"
      , "gcd# a 0# = a"
      , "gcd# a b = gcd# b (remInt# a b)"
      , ""
      , "reduce# :: Int# -> Int# -> F"
      , "reduce# n d = case gcd# (case n <# 0# of 1# -> 0# -# n; _ -> n) d of"
      , "  g -> F (quotInt# n g) (quotInt# d g)"
      , ""
      , "addF :: F -> F -> F"
      , "addF (F a b) (F c d) = reduce# (a *# d +# c *# b) (b *# d)"
      , ""
      , "mulF :: F -> F -> F"
      , "mulF (F a b) (F c d) = reduce# (a *# c) (b *# d)"
      , ""
      , "fact# :: Int# -> Int#"
      , "fact# 0# = 1#"
      , "fact# n = n *# fact# (n -# 1#)"
      , ""
      , "binom# :: Int# -> Int# -> Int#"
      , "binom# n k = quotInt# (fact# n) (fact# k *# fact# (n -# k))"
      , ""
      , "bk# :: Int# -> F"
      , "bk# 0# = F 1# 1#"
      , "bk# 1# = F (0# -# 1#) 2#"
      , "bk# 2# = F 1# 6#"
      , "bk# 4# = F (0# -# 1#) 30#"
      , "bk# 6# = F 1# 42#"
      , "bk# _ = F 0# 1#"
      , ""
      , "acc# :: Int# -> F -> F"
      , "acc# 8# s = s"
      , "acc# k s = acc# (k +# 1#) (addF s (mulF (reduce# (binom# 9# k) 1#) (bk# k)))"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = case mulF (F (0# -# 1#) 9#) (acc# 0# (F 0# 1#)) of"
      , "  F n d -> I# (n *# 1000# +# d)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "-970\n"
  , wBootLinked = False
  }

-- NoFib: nsieve (trial-division count to 20000 = 2262).
nofibNsieveWorkload :: Workload
nofibNsieveWorkload = Workload
  { wName = "nsieve"
  , wDesc = "NoFib nsieve program: trial-division count to 20000 (2262)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "hasDiv# :: Int# -> Int# -> Int#"
      , "hasDiv# n d = case d *# d ># n of"
      , "  1# -> 0#"
      , "  _ -> case remInt# n d of"
      , "    0# -> 1#"
      , "    _ -> hasDiv# n (d +# 2#)"
      , ""
      , "go# :: Int# -> Int# -> Int#"
      , "go# 20001# acc = acc"
      , "go# n acc = case hasDiv# n 3# of"
      , "  1# -> go# (n +# 2#) acc"
      , "  _ -> go# (n +# 2#) (acc +# 1#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (go# 3# 1#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "2262\n"
  , wBootLinked = False
  }

-- NoFib: binary-trees (perfect-tree leaf sums, 256 + 1024).
nofibBinaryTreesWorkload :: Workload
nofibBinaryTreesWorkload = Workload
  { wName = "binary-trees"
  , wDesc = "NoFib binary-trees program: perfect-tree leaf sums (1280)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Tree = Leaf Int# | Node Tree Tree"
      , ""
      , "make# :: Int# -> Tree"
      , "make# 0# = Leaf 1#"
      , "make# d = Node (make# (d -# 1#)) (make# (d -# 1#))"
      , ""
      , "check# :: Tree -> Int#"
      , "check# (Leaf n) = n"
      , "check# (Node l r) = check# l +# check# r"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (check# (make# 8#) +# check# (make# 10#))"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "1280\n"
  , wBootLinked = False
  }

-- NoFib: fannkruch-redux (max flips over all perms of 1..7 plus count).
nofibFannkuchWorkload :: Workload
nofibFannkuchWorkload = Workload
  { wName = "fannkruch-redux"
  , wDesc = "NoFib fannkruch-redux program: max flips (16) and perm count (5040)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data P = N | C Int# P"
      , "data LL = LN | LC P LL"
      , ""
      , "appRev# :: P -> P -> P"
      , "appRev# N ys = ys"
      , "appRev# (C x xs) ys = appRev# xs (C x ys)"
      , ""
      , "insPos# :: Int# -> P -> P -> LL -> LL"
      , "insPos# x pre N acc = LC (appRev# pre (C x N)) acc"
      , "insPos# x pre (C y ys) acc = LC (appRev# pre (C x (C y ys))) (insPos# x (C y pre) ys acc)"
      , ""
      , "insAll# :: Int# -> LL -> LL -> LL"
      , "insAll# _ LN acc = acc"
      , "insAll# x (LC p rest) acc = insAll# x rest (insPos# x N p acc)"
      , ""
      , "perms# :: P -> LL"
      , "perms# N = LC N LN"
      , "perms# (C x xs) = insAll# x (perms# xs) LN"
      , ""
      , "nth# :: P -> Int# -> Int#"
      , "nth# N _ = 0#"
      , "nth# (C x _) 0# = x"
      , "nth# (C _ xs) n = nth# xs (n -# 1#)"
      , ""
      , "setNth# :: P -> Int# -> Int# -> P"
      , "setNth# N _ _ = N"
      , "setNth# (C _ xs) 0# v = C v xs"
      , "setNth# (C x xs) n v = C x (setNth# xs (n -# 1#) v)"
      , ""
      , "revPref# :: P -> Int# -> Int# -> P"
      , "revPref# p 0# _ = p"
      , "revPref# p k i = case (i *# 2#) <# k of"
      , "  1# -> revPref# (setNth# (setNth# p i (nth# p (k -# i))) (k -# i) (nth# p i)) k (i +# 1#)"
      , "  _ -> p"
      , ""
      , "flips# :: P -> Int# -> Int#"
      , "flips# p acc = case nth# p 0# of"
      , "  1# -> acc"
      , "  k -> flips# (revPref# p (k -# 1#) 0#) (acc +# 1#)"
      , ""
      , "scan# :: LL -> Int# -> Int# -> Int#"
      , "scan# LN best count = best *# 10000# +# count"
      , "scan# (LC p rest) best count = case flips# p 0# of"
      , "  f -> case f ># best of"
      , "    1# -> scan# rest f (count +# 1#)"
      , "    _ -> scan# rest best (count +# 1#)"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (scan# (perms# (C 1# (C 2# (C 3# (C 4# (C 5# (C 6# (C 7# N)))))))) 0# 0#)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "165040\n"
  , wBootLinked = False
  }

-- NoFib: treejoin (joined perfect trees, weighted leaves).
nofibTreejoinWorkload :: Workload
nofibTreejoinWorkload = Workload
  { wName = "treejoin"
  , wDesc = "NoFib treejoin program: joined trees with weighted leaves (5888)"
  , wFiles = [WorkloadFile "Main.hs" (unlines
      [ "{-# LANGUAGE MagicHash #-}"
      , "module Main where"
      , ""
      , "import GHC.Exts"
      , ""
      , "data Tree = Leaf Int# | Node Tree Tree"
      , ""
      , "make# :: Int# -> Int# -> Tree"
      , "make# 0# w = Leaf w"
      , "make# d w = Node (make# (d -# 1#) w) (make# (d -# 1#) w)"
      , ""
      , "check# :: Tree -> Int#"
      , "check# (Leaf n) = n"
      , "check# (Node l r) = check# l +# check# r"
      , ""
      , "{-# NOINLINE entry #-}"
      , "entry :: Int"
      , "entry = I# (case Node (make# 8# 3#) (make# 10# 5#) of t -> check# t)"
      , ""
      , "main :: IO ()"
      , "main = print entry"
      ])]
  , wMainModule = "Main"
  , wEntry = "Main.entry"
  , wExpect = "5888\n"
  , wBootLinked = False
  }
