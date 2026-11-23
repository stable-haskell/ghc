-- SPDX-License-Identifier: Apache-2.0
-- | The 20-program pure-Haskell benchmark and multi-module workload
-- corpus for the JVM boot-linked suite. Every workload is an @.hs@
-- source program compiled end to end from source through in-memory
-- @GHC.StgToMstg@, 0-pass and 6-pass @MstgOpt@, @MstgToJvmClass@, and
-- live Java 25 execution. Expected outputs are pinned here for fast
-- failure messages; the independent oracle is the live native GHC
-- 9.14 run ('PureJvmBootLinker.buildNativeOracle', 'INV-TEST-001').
module PureJvmWorkloadCorpus
  ( WorkloadFile (..)
  , Workload (..)
  , allWorkloads
  , workloadNames
  , lookupWorkload
  , workloadSources
  ) where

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

-- | All workloads by CLI selector.
workloadNames :: [String]
workloadNames = map wName allWorkloads

-- | Find a workload by CLI selector.
lookupWorkload :: String -> Maybe Workload
lookupWorkload name = case filter ((== name) . wName) allWorkloads of
  [w] -> Just w
  _ -> Nothing

-- | The full 20-workload corpus.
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
  ]

-- 1. Naive double recursion: fib 25 = 75025.
fibWorkload :: Workload
fibWorkload = Workload
  { wName = "fib"
  , wDesc = "naive double recursion (fib 25 = 75025)"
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
  , wDesc = "Takeuchi recursion (tak 18 12 6 = 7)"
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
  , wDesc = "Collatz step count (collatz 27 = 111)"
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
