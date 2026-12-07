-- SPDX-License-Identifier: Apache-2.0
-- | Fifteen canonical MSTG 3.0 kernels for the phase-2 differential
-- benchmark suite: twelve single-module kernels plus three
-- multi-module @Lib + App@ pairs ('multiModMath', 'multiModList',
-- 'wasiPrintSum').
--
-- Every kernel is a closed module family with per-kernel global
-- idents (unit @wo55@), lint-clean structure (declared constructors
-- and tycons, positive tags, single-binding nonrecursive lets,
-- in-scope variables, canonical decimal literals) and
-- evaluator-compatible semantics, so 'MstgEval' is an independent
-- value oracle for all fifteen.
module WasmGcBenchCorpus
  ( BenchKernel (..)
  , benchCorpus
  , kernelByName
  , kernelByNameB3
  , kernelIndexB3
  , kernelModules
  ) where

import qualified Data.Map.Strict as Map
import MstgAst

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'kernelByName' scans 'benchCorpus' with a list comprehension per
-- lookup (O(N) per probe, O(N^2) over a campaign sweep). The B3 twins
-- ('kernelIndexB3', 'kernelByNameB3') hold the same kernels in one
-- strict 'Map.Map' built once, so every probe costs O(log N) with
-- identical outcomes (See Note [B3 WasmGC Runner Perf]).

-- ---------------------------------------------------------------------------
-- Kernel descriptor
-- ---------------------------------------------------------------------------

-- | One benchmark kernel: its module family, entry closure, entry
-- arguments, expected results, WASI-bridge flag, optional peak-frame
-- bound (tail kernels require @peak <= bound@) and optional exact
-- thunk-force count.
data BenchKernel = BenchKernel
  { bkName :: String
  , bkModules :: [MstgModule]
  , bkEntry :: MstgIdent
  , bkArgs :: [Integer]
  , bkExpected :: [Integer]
  , bkWasi :: Bool
  , bkTailBound :: Maybe Int
  , bkForceCount :: Maybe Int
  } deriving (Eq, Show)

-- | All fifteen kernels in task order.
benchCorpus :: [BenchKernel]
benchCorpus =
  [ kernFib20
  , kernTak
  , kernCollatz27
  , kernTailSum
  , kernMutualEvenOdd
  , kernAdtTreeSum
  , kernListMapFold
  , kernHigherOrderPap
  , kernDiamondLazy
  , kernNqueens8
  , kernRbTreeInsert
  , kernUnboxedQuotRem
  , kernMultiModMath
  , kernMultiModList
  , kernWasiPrintSum
  ]

-- | Look up a kernel by name.
kernelByName :: String -> Maybe BenchKernel
kernelByName name = case [k | k <- benchCorpus, bkName k == name] of
  [k] -> Just k
  _ -> Nothing

-- | B3 kernel index: name to kernel, built once
-- (See Note [B3 WasmGC Runner Perf]).
kernelIndexB3 :: Map.Map String BenchKernel
kernelIndexB3 = Map.fromList [(bkName k, k) | k <- benchCorpus]

-- | B3 twin of 'kernelByName': O(log N) 'Map' probe with the identical
-- outcome (See Note [B3 WasmGC Runner Perf]).
kernelByNameB3 :: String -> Maybe BenchKernel
kernelByNameB3 = (`Map.lookup` kernelIndexB3)

-- | The module family of a kernel.
kernelModules :: BenchKernel -> [MstgModule]
kernelModules = bkModules

-- ---------------------------------------------------------------------------
-- Builders
-- ---------------------------------------------------------------------------

intR :: MstgRep
intR = MstgRep "int"

funR :: MstgRep
funR = MstgRep "fun"

refR :: String -> MstgRep
refR ty = MstgRep ("ref:" ++ ty)

gV :: String -> String -> MstgIdent
gV mod_ name = MstgIdent (Just "wo55") (Just mod_) "v" name Nothing Nothing

gC :: String -> String -> MstgIdent
gC mod_ name = MstgIdent (Just "wo55") (Just mod_) "c" name Nothing Nothing

gT :: String -> String -> MstgIdent
gT mod_ name = MstgIdent (Just "wo55") (Just mod_) "t" name Nothing Nothing

lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (localIdent name ord) [intR] Nothing

lF :: String -> Integer -> MstgBinder
lF name ord = MstgBinder (localIdent name ord) [funR] Nothing

lR :: String -> String -> Integer -> MstgBinder
lR ty name ord = MstgBinder (localIdent name ord) [refR ty] Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

var :: MstgIdent -> MstgArg
var = MVarArg

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

-- | Bind an intermediate unboxed-Int primop result so every 'iop'
-- argument stays atomic ('var' / 'num').
seqInt :: MstgBinder -> MstgExpr -> MstgExpr -> MstgExpr
seqInt binder opExpr body = mlet binder (thunkOf opExpr) body

-- | Wrap a computed reference for a single-lane tail 'MUnboxedReturn'
-- (the stock result inference only supports @i64@ and unboxed lanes
-- for cross-function reference results).
retBox :: String -> String -> MstgBinder -> MstgExpr -> MstgExpr
retBox mod_ con tmp rhs =
  mlet tmp (thunkOf rhs) (MUnboxedReturn (gC mod_ con) [var (binderIdent tmp)])

-- | Unwrap a single-lane 'MUnboxedReturn' call result with a
-- one-alternative 'MMultiAlt' case and continue with the payload.
useBox :: String -> String -> MstgBinder -> MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
useBox mod_ con uw scrut payload body =
  MCase scrut uw (MMultiAlt 1) [dataAlt mod_ con [payload] body]

gFn :: String -> String -> [MstgBinder] -> MstgExpr -> MstgBind
gFn mod_ name args body =
  MstgBind
    (MstgBinder (gV mod_ name) [intR] Nothing)
    (MClosure "updatable" "dont-care" [] args body Nothing Nothing)

mlet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
mlet binder rhs body = MLet False [MstgBind binder rhs] body

thunkOf :: MstgExpr -> MstgRhs
thunkOf = MThunk

caseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseInt scrut binder alts = MCase scrut binder (MPrimAlt intR) alts

caseAlg :: MstgIdent -> MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseAlg tycon scrut binder alts =
  MCase scrut (binder {binderReps = [refR (miName tycon)]}) (MAlgAlt tycon) alts

litAlt :: Integer -> MstgExpr -> MstgAlt
litAlt n body = MstgAlt (MLitAlt (NumberLit "int" (show n))) [] body

defAlt :: [MstgBinder] -> MstgExpr -> MstgAlt
defAlt binders body = MstgAlt MDefaultAlt binders body

dataAlt :: String -> String -> [MstgBinder] -> MstgExpr -> MstgAlt
dataAlt mod_ con binders body = MstgAlt (MDataAlt (gC mod_ con)) binders body

conDecl :: String -> String -> String -> Integer -> Integer -> [MstgRep] -> MstgDataCon
conDecl mod_ con ty tag arity reps = MstgDataCon (gC mod_ con) (gT mod_ ty) tag arity (FieldReps reps)

tyDecl :: String -> String -> [(String, Integer)] -> MstgTyCon
tyDecl mod_ ty cons = MstgTyCon (gT mod_ ty) [(gC mod_ con, tag) | (con, tag) <- cons]

mkModule :: String -> [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkModule mod_ cons tys items =
  MstgModule
    { mstgUnit = "wo55"
    , mstgName = mod_
    , mstgTarget = "wasmgc"
    , mstgJstgVersion = mstgVersion
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = cons
    , mstgTyCons = tys
    , mstgExternals = []
    , mstgItems = items
    }

fnItem :: MstgBind -> MstgItem
fnItem bind = MBindGroup False [bind]

recItem :: [MstgBind] -> MstgItem
recItem binds = MBindGroup True binds

single :: String -> [MstgModule] -> MstgIdent -> [Integer] -> [Integer] -> Bool -> Maybe Int -> Maybe Int -> BenchKernel
single name mods entry args expected wasi tailBound forces =
  BenchKernel name mods entry args expected wasi tailBound forces

-- ---------------------------------------------------------------------------
-- 1-5. Arithmetic and tail-call kernels
-- ---------------------------------------------------------------------------

-- | Fibonacci: fib(n) = n<2 ? n : fib(n-1)+fib(n-2); fib(20)=6765.
kernFib20 :: BenchKernel
kernFib20 = single "fib20" [modul] (gV modName "main") [20] [6765] False Nothing Nothing
  where
    modName = "Fib20"
    fib = gV modName "fib"
    body =
      caseInt (iop "<#" [var (localIdent "n" 1), num 2]) (lI "w" 2) [litAlt 1 (MVar (localIdent "n" 1)), defAlt [] lets]
      where
        lets =
          mlet (lI "t1" 5) (thunkOf (iop "-#" [var (localIdent "n" 1), num 1]))
            . mlet (lI "t2" 6) (thunkOf (iop "-#" [var (localIdent "n" 1), num 2]))
            . mlet (lI "a" 3) (thunkOf (MApp fib [var (localIdent "t1" 5)]))
            . mlet (lI "b" 4) (thunkOf (MApp fib [var (localIdent "t2" 6)]))
            $ iop "+#" [var (localIdent "a" 3), var (localIdent "b" 4)]
    fibBind = gFn modName "fib" [lI "n" 1] body
    mainBind = gFn modName "main" [lI "m" 7] (MApp fib [var (localIdent "m" 7)])
    modul = mkModule modName [] [] [fnItem fibBind, fnItem mainBind]

-- | Takeuchi: tak(18,12,6)=7.
kernTak :: BenchKernel
kernTak = single "tak" [modul] (gV modName "main") [18, 12, 6] [7] False Nothing Nothing
  where
    modName = "Tak"
    tak = gV modName "tak"
    args = [MstgBinder (localIdent "x" 1) [intR] Nothing, MstgBinder (localIdent "y" 2) [intR] Nothing, MstgBinder (localIdent "z" 3) [intR] Nothing]
    body =
      caseInt (iop "<=#" [var (localIdent "x" 1), var (localIdent "y" 2)]) (lI "w" 4) [litAlt 1 (MVar (localIdent "z" 3)), defAlt [] lets]
      where
        lets =
          mlet (lI "t1" 8) (thunkOf (iop "-#" [var (localIdent "x" 1), num 1]))
            . mlet (lI "t2" 9) (thunkOf (iop "-#" [var (localIdent "y" 2), num 1]))
            . mlet (lI "t3" 10) (thunkOf (iop "-#" [var (localIdent "z" 3), num 1]))
            . mlet (lI "a" 5) (thunkOf (MApp tak [var (localIdent "t1" 8), var (localIdent "y" 2), var (localIdent "z" 3)]))
            . mlet (lI "b" 6) (thunkOf (MApp tak [var (localIdent "t2" 9), var (localIdent "z" 3), var (localIdent "x" 1)]))
            . mlet (lI "c" 7) (thunkOf (MApp tak [var (localIdent "t3" 10), var (localIdent "x" 1), var (localIdent "y" 2)]))
            $ MApp tak [var (localIdent "a" 5), var (localIdent "b" 6), var (localIdent "c" 7)]
    takBind = gFn modName "tak" args body
    mainBind =
      gFn modName "main" [lI "a" 11, lI "b" 12, lI "c" 13] $
        MApp tak [var (localIdent "a" 11), var (localIdent "b" 12), var (localIdent "c" 13)]
    modul = mkModule modName [] [] [fnItem takBind, fnItem mainBind]

-- | Collatz steps: steps(27)=111.
kernCollatz27 :: BenchKernel
kernCollatz27 = single "collatz27" [modul] (gV modName "main") [27] [111] False Nothing Nothing
  where
    modName = "Collatz"
    isEven = gV modName "isEven"
    half = gV modName "half"
    steps = gV modName "steps"
    isEvenBind =
      gFn modName "isEven" [lI "n" 1] $
        caseInt (iop "==#" [var (localIdent "n" 1), num 0]) (lI "w" 2) $
          [ litAlt 1 (MLit (NumberLit "int" "1"))
          , defAlt [] $
              caseInt (iop "==#" [var (localIdent "n" 1), num 1]) (lI "w" 3) $
                [ litAlt 1 (MLit (NumberLit "int" "0"))
                , defAlt [] $
                    mlet (lI "t" 4) (thunkOf (iop "-#" [var (localIdent "n" 1), num 2])) $
                      MApp isEven [var (localIdent "t" 4)]
                ]
          ]
    halfBind =
      gFn modName "half" [lI "n" 5] $
        caseInt (iop "==#" [var (localIdent "n" 5), num 0]) (lI "w" 6) $
          [ litAlt 1 (MLit (NumberLit "int" "0"))
          , defAlt [] $
              caseInt (iop "==#" [var (localIdent "n" 5), num 1]) (lI "w" 7) $
                [ litAlt 1 (MLit (NumberLit "int" "0"))
                , defAlt [] $
                    mlet (lI "t" 8) (thunkOf (iop "-#" [var (localIdent "n" 5), num 2])) $
                      mlet (lI "h" 9) (thunkOf (MApp half [var (localIdent "t" 8)])) $
                        iop "+#" [num 1, var (localIdent "h" 9)]
                ]
          ]
    stepsBind =
      gFn modName "steps" [lI "n" 10] $
        caseInt (iop "==#" [var (localIdent "n" 10), num 1]) (lI "w" 11) $
          [ litAlt 1 (MLit (NumberLit "int" "0"))
          , defAlt [] $
              caseInt (MApp isEven [var (localIdent "n" 10)]) (lI "w" 12) $
                [ litAlt 1 $
                    mlet (lI "h" 13) (thunkOf (MApp half [var (localIdent "n" 10)])) $
                      mlet (lI "s" 14) (thunkOf (MApp steps [var (localIdent "h" 13)])) $
                        iop "+#" [num 1, var (localIdent "s" 14)]
                , defAlt [] $
                    mlet (lI "t" 15) (thunkOf (iop "*#" [num 3, var (localIdent "n" 10)])) $
                      mlet (lI "t2" 16) (thunkOf (iop "+#" [var (localIdent "t" 15), num 1])) $
                        mlet (lI "s" 17) (thunkOf (MApp steps [var (localIdent "t2" 16)])) $
                          iop "+#" [num 1, var (localIdent "s" 17)]
                ]
          ]
    mainBind = gFn modName "main" [lI "m" 18] (MApp steps [var (localIdent "m" 18)])
    modul = mkModule modName [] [] (map fnItem [isEvenBind, halfBind, stepsBind, mainBind])

-- | Tail-recursive sum: go(100000,0)=5000050000 via 'MPureRecCall',
-- proving O(1) host frames ('peakFrameDepth <= 2').
kernTailSum :: BenchKernel
kernTailSum = single "tailSum100000" [modul] (gV modName "main") [] [5000050000] False (Just 2) Nothing
  where
    modName = "Tailsum"
    go = gV modName "go"
    goBind =
      gFn modName "go" [lI "n" 1, lI "acc" 2] $
        caseInt (iop "==#" [var (localIdent "n" 1), num 0]) (lI "w" 3) $
          [ litAlt 1 (MVar (localIdent "acc" 2))
          , defAlt [] $
              mlet (lI "t1" 4) (thunkOf (iop "-#" [var (localIdent "n" 1), num 1])) $
                mlet (lI "t2" 5) (thunkOf (iop "+#" [var (localIdent "acc" 2), var (localIdent "n" 1)])) $
                  MPureRecCall go [var (localIdent "t1" 4), var (localIdent "t2" 5)] 16 [intR, intR]
          ]
    mainBind = gFn modName "main" [] (MApp go [num 100000, num 0])
    modul = mkModule modName [] [] [fnItem goBind, fnItem mainBind]

-- | Mutual tail recursion: even(100000)=1 via 'MPureRecCall',
-- proving O(1) host frames across non-self recursion.
kernMutualEvenOdd :: BenchKernel
kernMutualEvenOdd = single "mutualEvenOdd100000" [modul] (gV modName "main") [] [1] False (Just 2) Nothing
  where
    modName = "Mutual"
    evenM = gV modName "evenM"
    oddM = gV modName "oddM"
    evenBind =
      MstgBind
        (MstgBinder evenM [intR] Nothing)
        ( MClosure
            "updatable"
            "dont-care"
            []
            [lI "n" 1]
            ( caseInt (iop "==#" [var (localIdent "n" 1), num 0]) (lI "w" 2) $
                [ litAlt 1 (MLit (NumberLit "int" "1"))
                , defAlt [] $
                    mlet (lI "t" 3) (thunkOf (iop "-#" [var (localIdent "n" 1), num 1])) $
                      MPureRecCall oddM [var (localIdent "t" 3)] 16 [intR]
                ]
            )
            Nothing
            Nothing
        )
    oddBind =
      MstgBind
        (MstgBinder oddM [intR] Nothing)
        ( MClosure
            "updatable"
            "dont-care"
            []
            [lI "n" 4]
            ( caseInt (iop "==#" [var (localIdent "n" 4), num 0]) (lI "w" 5) $
                [ litAlt 1 (MLit (NumberLit "int" "0"))
                , defAlt [] $
                    mlet (lI "t" 6) (thunkOf (iop "-#" [var (localIdent "n" 4), num 1])) $
                      MPureRecCall evenM [var (localIdent "t" 6)] 16 [intR]
                ]
            )
            Nothing
            Nothing
        )
    mainBind = gFn modName "main" [] (MApp evenM [num 100000])
    modul = mkModule modName [] [] [recItem [evenBind, oddBind], fnItem mainBind]

-- ---------------------------------------------------------------------------
-- 6-9. Algebraic data, higher-order and sharing kernels
-- ---------------------------------------------------------------------------

-- | Complete binary tree of depth 10 with unit leaves: 1024 leaves.
-- 'gen' returns its tree through a single-lane tail 'MUnboxedReturn'
-- (the stock result inference only supports @i64@ and unboxed lanes
-- for cross-function results); callers unwrap the @Box@ lane with a
-- one-alternative 'MMultiAlt' case, which the evaluator, linker and
-- simulator all agree on.
kernAdtTreeSum :: BenchKernel
kernAdtTreeSum = single "adtTreeSum" [modul] (gV modName "main") [] [1024] False Nothing Nothing
  where
    modName = "AdtTree"
    treeTy = gT modName "TreeTy"
    gen = gV modName "gen"
    tsum = gV modName "tsum"
    box = gC modName "Box"
    cons =
      [ conDecl modName "Leaf" "TreeTy" 1 1 [intR]
      , conDecl modName "Node" "TreeTy" 2 2 [refR "TreeTy", refR "TreeTy"]
      , conDecl modName "Box" "TreeTy" 3 1 [refR "TreeTy"]
      ]
    tys = [tyDecl modName "TreeTy" [("Leaf", 1), ("Node", 2), ("Box", 3)]]
    genBind =
      gFn modName "gen" [lI "d" 1, lI "leafL" 20, lI "leafR" 21] $
        caseInt (iop "==#" [var (localIdent "d" 1), num 0]) (lI "w" 2) $
          [ litAlt 1 $
              mlet (lR "TreeTy" "lf" 30) (thunkOf (MCon (gC modName "Leaf") [var (localIdent "leafL" 20)])) $
                MUnboxedReturn box [var (localIdent "lf" 30)]
          , defAlt [] $
              mlet (lI "t" 3) (thunkOf (iop "-#" [var (localIdent "d" 1), num 1])) $
                MCase (MApp gen [var (localIdent "t" 3), var (localIdent "leafL" 20), var (localIdent "leafR" 21)]) (lI "uw" 31) (MMultiAlt 1) $
                  [ dataAlt modName "Box" [lR "TreeTy" "a" 4] $
                      MCase (MApp gen [var (localIdent "t" 3), var (localIdent "leafR" 21), var (localIdent "leafL" 20)]) (lI "uw" 32) (MMultiAlt 1) $
                        [ dataAlt modName "Box" [lR "TreeTy" "b" 5] $
                            mlet (lR "TreeTy" "n" 33) (thunkOf (MCon (gC modName "Node") [var (localIdent "a" 4), var (localIdent "b" 5)])) $
                              MUnboxedReturn box [var (localIdent "n" 33)]
                        ]
                  ]
          ]
    tsumBind =
      gFn modName "tsum" [lR "TreeTy" "t" 6] $
        caseAlg treeTy (MVar (localIdent "t" 6)) (lI "w" 7) $
          [ dataAlt modName "Leaf" [lI "x" 8] (MVar (localIdent "x" 8))
          , dataAlt modName "Node" [lR "TreeTy" "l" 9, lR "TreeTy" "r" 10] $
              mlet (lI "sl" 11) (thunkOf (MApp tsum [var (localIdent "l" 9)])) $
                mlet (lI "sr" 12) (thunkOf (MApp tsum [var (localIdent "r" 10)])) $
                  iop "+#" [var (localIdent "sl" 11), var (localIdent "sr" 12)]
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    mainBind =
      gFn modName "main" [] $
        MCase (MApp gen [num 10, num 1, num 1]) (lI "uw" 34) (MMultiAlt 1) $
          [ dataAlt modName "Box" [lR "TreeTy" "t" 13] $
              MApp tsum [var (localIdent "t" 13)]
          ]
    modul = mkModule modName cons tys (map fnItem [genBind, tsumBind, mainBind])

-- | Map (+1) then fold over [1..100]: 5050 + 100 = 5150. 'range'
-- and 'mapInc' return their lists through a single-lane tail
-- 'MUnboxedReturn' (see 'kernAdtTreeSum'); callers unwrap the @Box@
-- lane with a one-alternative 'MMultiAlt' case.
kernListMapFold :: BenchKernel
kernListMapFold = single "listMapFold" [modul] (gV modName "main") [] [5150] False Nothing Nothing
  where
    modName = "ListFold"
    listTy = gT modName "ListTy"
    range = gV modName "range"
    mapInc = gV modName "mapInc"
    sumList = gV modName "sumList"
    box = gC modName "Box"
    cons =
      [ conDecl modName "Nil" "ListTy" 1 0 []
      , conDecl modName "Cons" "ListTy" 2 2 [intR, refR "ListTy"]
      , conDecl modName "Box" "ListTy" 3 1 [refR "ListTy"]
      ]
    tys = [tyDecl modName "ListTy" [("Nil", 1), ("Cons", 2), ("Box", 3)]]
    rangeBind =
      gFn modName "range" [lI "lo" 1, lI "hi" 2] $
        caseInt (iop ">#" [var (localIdent "lo" 1), var (localIdent "hi" 2)]) (lI "w" 3) $
          [ litAlt 1 $
              mlet (lR "ListTy" "nil" 30) (MConRhs "current" (gC modName "Nil") [] Nothing) $
                MUnboxedReturn box [var (localIdent "nil" 30)]
          , defAlt [] $
              mlet (lI "t" 4) (thunkOf (iop "+#" [var (localIdent "lo" 1), num 1])) $
                MCase (MApp range [var (localIdent "t" 4), var (localIdent "hi" 2)]) (lI "uw" 31) (MMultiAlt 1) $
                  [ dataAlt modName "Box" [lR "ListTy" "rest" 5] $
                      mlet (lR "ListTy" "c" 32) (thunkOf (MCon (gC modName "Cons") [var (localIdent "lo" 1), var (localIdent "rest" 5)])) $
                        MUnboxedReturn box [var (localIdent "c" 32)]
                  ]
          ]
    mapIncBind =
      gFn modName "mapInc" [lR "ListTy" "xs" 6] $
        caseAlg listTy (MVar (localIdent "xs" 6)) (lI "w" 7) $
          [ dataAlt modName "Nil" [] $
              mlet (lR "ListTy" "nil" 33) (MConRhs "current" (gC modName "Nil") [] Nothing) $
                MUnboxedReturn box [var (localIdent "nil" 33)]
          , dataAlt modName "Cons" [lI "x" 8, lR "ListTy" "rest" 9] $
              mlet (lI "h" 10) (thunkOf (iop "+#" [var (localIdent "x" 8), num 1])) $
                MCase (MApp mapInc [var (localIdent "rest" 9)]) (lI "uw" 34) (MMultiAlt 1) $
                  [ dataAlt modName "Box" [lR "ListTy" "t" 11] $
                      mlet (lR "ListTy" "c" 35) (thunkOf (MCon (gC modName "Cons") [var (localIdent "h" 10), var (localIdent "t" 11)])) $
                        MUnboxedReturn box [var (localIdent "c" 35)]
                  ]
          , defAlt [] $
              mlet (lR "ListTy" "nil" 36) (MConRhs "current" (gC modName "Nil") [] Nothing) $
                MUnboxedReturn box [var (localIdent "nil" 36)]
          ]
    sumBind =
      gFn modName "sumList" [lR "ListTy" "xs" 12] $
        caseAlg listTy (MVar (localIdent "xs" 12)) (lI "w" 13) $
          [ dataAlt modName "Nil" [] (MLit (NumberLit "int" "0"))
          , dataAlt modName "Cons" [lI "x" 14, lR "ListTy" "rest" 15] $
              mlet (lI "t" 16) (thunkOf (MApp sumList [var (localIdent "rest" 15)])) $
                iop "+#" [var (localIdent "x" 14), var (localIdent "t" 16)]
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    mainBind =
      gFn modName "main" [] $
        MCase (MApp range [num 1, num 100]) (lI "uw" 37) (MMultiAlt 1) $
          [ dataAlt modName "Box" [lR "ListTy" "r" 17] $
              MCase (MApp mapInc [var (localIdent "r" 17)]) (lI "uw" 38) (MMultiAlt 1) $
                [ dataAlt modName "Box" [lR "ListTy" "m" 18] $
                    MApp sumList [var (localIdent "m" 18)]
                ]
          ]
    modul = mkModule modName cons tys (map fnItem [rangeBind, mapIncBind, sumBind, mainBind])

-- | Partial application: applyTwice inc 41 = 43, with a lifted local
-- closure flowing into a higher-order parameter.
kernHigherOrderPap :: BenchKernel
kernHigherOrderPap = single "higherOrderPap" [modul] (gV modName "main") [] [43] False Nothing Nothing
  where
    modName = "Pap"
    applyTwice = gV modName "applyTwice"
    applyBind =
      MstgBind
        (MstgBinder applyTwice [intR] Nothing)
        (MClosure "updatable" "dont-care" [] [lF "f" 1, lI "x" 2] body Nothing Nothing)
      where
        body =
          mlet (lI "y" 3) (thunkOf (MApp (localIdent "f" 1) [var (localIdent "x" 2)])) $
            MApp (localIdent "f" 1) [var (localIdent "y" 3)]
    mainBind =
      gFn modName "main" [] $
        mlet
          (MstgBinder (localIdent "inc" 4) [funR] Nothing)
          (MClosure "updatable" "dont-care" [] [lI "a" 5] (iop "+#" [var (localIdent "a" 5), num 1]) Nothing Nothing)
          (MApp applyTwice [var (localIdent "inc" 4), num 41])
    modul = mkModule modName [] [] [fnItem applyBind, fnItem mainBind]

-- | Shared-thunk diamond: (6*7) computed once, 42+42=84, forces==1.
kernDiamondLazy :: BenchKernel
kernDiamondLazy = single "diamondLazySharing" [modul] (gV modName "main") [] [84] False Nothing (Just 1)
  where
    modName = "Diamond"
    mainBind =
      gFn modName "main" [] $
        mlet (lI "x" 1) (thunkOf (iop "*#" [num 6, num 7])) $
          iop "+#" [var (localIdent "x" 1), var (localIdent "x" 1)]
    modul = mkModule modName [] [] [fnItem mainBind]

-- ---------------------------------------------------------------------------
-- 10-12. Search, balanced trees and unboxed returns
-- ---------------------------------------------------------------------------

-- | Eight queens: 92 solutions. Board is a List of column numbers,
-- most-recent row first; diagonal conflicts use only '+#' and '==#'.
kernNqueens8 :: BenchKernel
kernNqueens8 = single "nqueens8" [modul] (gV modName "main") [] [92] False Nothing Nothing
  where
    modName = "Queens"
    listTy = gT modName "ListTy"
    safe = gV modName "safe"
    place = gV modName "place"
    tryCol = gV modName "tryCol"
    cons =
      [ conDecl modName "Nil" "ListTy" 1 0 []
      , conDecl modName "Cons" "ListTy" 2 2 [intR, refR "ListTy"]
      ]
    tys = [tyDecl modName "ListTy" [("Nil", 1), ("Cons", 2)]]
    safeBind =
      gFn modName "safe" [lI "col" 1, lI "d" 2, lR "ListTy" "board" 3] $
        caseAlg listTy (MVar (localIdent "board" 3)) (lI "w" 4) $
          [ dataAlt modName "Nil" [] (MLit (NumberLit "int" "1"))
          , dataAlt modName "Cons" [lI "q" 5, lR "ListTy" "qs" 6] $
              caseInt (iop "==#" [var (localIdent "q" 5), var (localIdent "col" 1)]) (lI "w" 7) $
                [ litAlt 1 (MLit (NumberLit "int" "0"))
                , defAlt [] $
                    mlet (lI "s1" 8) (thunkOf (iop "+#" [var (localIdent "q" 5), var (localIdent "d" 2)])) $
                      caseInt (iop "==#" [var (localIdent "s1" 8), var (localIdent "col" 1)]) (lI "w" 9) $
                        [ litAlt 1 (MLit (NumberLit "int" "0"))
                        , defAlt [] $
                            mlet (lI "s2" 10) (thunkOf (iop "+#" [var (localIdent "col" 1), var (localIdent "d" 2)])) $
                              caseInt (iop "==#" [var (localIdent "s2" 10), var (localIdent "q" 5)]) (lI "w" 11) $
                                [ litAlt 1 (MLit (NumberLit "int" "0"))
                                , defAlt [] $
                                    mlet (lI "d2" 12) (thunkOf (iop "+#" [var (localIdent "d" 2), num 1])) $
                                      MApp safe [var (localIdent "col" 1), var (localIdent "d2" 12), var (localIdent "qs" 6)]
                                ]
                        ]
                ]
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    placeBind =
      gFn modName "place" [lI "row" 13, lR "ListTy" "board" 14] $
        caseInt (iop "==#" [var (localIdent "row" 13), num 8]) (lI "w" 15) $
          [ litAlt 1 (MLit (NumberLit "int" "1"))
          , defAlt [] $
              MApp tryCol [var (localIdent "row" 13), num 0, var (localIdent "board" 14)]
          ]
    tryColBind =
      gFn modName "tryCol" [lI "row" 16, lI "col" 17, lR "ListTy" "board" 18] $
        caseInt (iop "==#" [var (localIdent "col" 17), num 8]) (lI "w" 19) $
          [ litAlt 1 (MLit (NumberLit "int" "0"))
          , defAlt [] $
              mlet (lI "ok" 20) (thunkOf (MApp safe [var (localIdent "col" 17), num 1, var (localIdent "board" 18)])) $
                mlet (lI "r2" 21) (thunkOf (iop "+#" [var (localIdent "row" 16), num 1])) $
                  mlet (lI "c2" 22) (thunkOf (iop "+#" [var (localIdent "col" 17), num 1])) $
                    mlet (lR "ListTy" "head" 23) (thunkOf (MCon (gC modName "Cons") [var (localIdent "col" 17), var (localIdent "board" 18)])) $
                      caseInt (MVar (localIdent "ok" 20)) (lI "w" 24) $
                        [ litAlt 1 $
                            mlet (lI "a" 25) (thunkOf (MApp place [var (localIdent "r2" 21), var (localIdent "head" 23)])) $
                              mlet (lI "b" 26) (thunkOf (MApp tryCol [var (localIdent "row" 16), var (localIdent "c2" 22), var (localIdent "board" 18)])) $
                                iop "+#" [var (localIdent "a" 25), var (localIdent "b" 26)]
                        , defAlt [] $
                            mlet (lI "b" 27) (thunkOf (MApp tryCol [var (localIdent "row" 16), var (localIdent "c2" 22), var (localIdent "board" 18)])) $
                              MVar (localIdent "b" 27)
                        ]
          ]
    mainBind =
      gFn modName "main" [] $
        mlet (lR "ListTy" "nil" 28) (MConRhs "current" (gC modName "Nil") [] Nothing) $
          MApp place [num 0, var (localIdent "nil" 28)]
    modul =
      mkModule
        modName
        cons
        tys
        [fnItem safeBind, recItem [placeBind, tryColBind], fnItem mainBind]

-- | Red-black insertion over 1..15 with Okasaki balancing (colors as
-- integers: 0 = red, 1 = black). Returns
-- sum + 1000 * size + 1000000 * blackHeight = 15120 + 1000000 * bh.
kernRbTreeInsert :: BenchKernel
kernRbTreeInsert = single "rbTreeInsert" [modul] (gV modName "main") [] [15120 + 1000000 * 4] False Nothing Nothing
  where
    modName = "RbTree"
    rbTy = gT modName "RbTy"
    balance = gV modName "balance"
    ins = gV modName "ins"
    makeBlack = gV modName "makeBlack"
    insertAll = gV modName "insertAll"
    treeSum = gV modName "treeSum"
    treeSize = gV modName "treeSize"
    blackHeight = gV modName "blackHeight"
    cons =
      [ conDecl modName "E" "RbTy" 1 0 []
      , conDecl modName "T" "RbTy" 2 4 [intR, refR "RbTy", intR, refR "RbTy"]
      , conDecl modName "Box" "RbTy" 3 1 [refR "RbTy"]
      ]
    tys = [tyDecl modName "RbTy" [("E", 1), ("T", 2), ("Box", 3)]]
    mkT :: MstgArg -> MstgArg -> MstgArg -> MstgArg -> MstgExpr
    mkT c l x r = MCon (gC modName "T") [c, l, x, r]
    tBinders o1 o2 o3 o4 =
      [lI "c" o1, lR "RbTy" "a" o2, lI "x" o3, lR "RbTy" "b" o4]
    -- Okasaki balance over (col, left, val, right): only a red
    -- parent with a red-red grandchild rotates; every formula below
    -- matches balance Black (T Red ...) patterns exactly. The result
    -- leaves through a single-lane tail 'MUnboxedReturn' (see
    -- 'kernAdtTreeSum').
    --
    -- The right-side (@checkRAt@) and left-right (@checkLRAt@) decision
    -- subtrees are shared across several alternative positions.
    -- 'MstgLint' requires every local binder within one module to
    -- carry a distinct (name, ordinal) with one representation, so
    -- each shared subtree is a Haskell function over an ordinal base:
    -- every binder it introduces is base-relative, while parameters
    -- and enclosing pattern variables keep their literal ordinals.
    -- Use sites pick disjoint bases that also avoid every other
    -- function in this module (e.g. base 100 reaches @(\"w\", 106)).
    balanceBind =
      gFn modName "balance" [lI "c" 1, lR "RbTy" "l" 2, lI "y" 3, lR "RbTy" "r" 4] $
        caseInt (iop "==#" [var (localIdent "c" 1), num 1]) (lI "w" 5) $
          [ litAlt 1 $ caseAlg rbTy (MVar (localIdent "l" 2)) (lI "w" 6) [eAlt, tLeftAlt, defFinal 60]
          , defAlt [] (retFinal 59)
          ]
      where
        finalNode = mkT (var (localIdent "c" 1)) (var (localIdent "l" 2)) (var (localIdent "y" 3)) (var (localIdent "r" 4))
        retFinal n_ = retBox modName "Box" (lR "RbTy" "t" n_) finalNode
        defFinal n_ = defAlt [] (retFinal n_)
        eAlt = dataAlt modName "E" [] (checkRAt 100)
        tLeftAlt = dataAlt modName "T" (tBinders 7 8 9 10) $
          caseInt (iop "==#" [var (localIdent "c" 7), num 0]) (lI "w" 11) $
            [ litAlt 1 $ caseAlg rbTy (MVar (localIdent "a" 8)) (lI "w" 12) [tLLAlt, eLRAlt, defLR]
            , defAlt [] (checkRAt 200)
            ]
        tLLAlt = dataAlt modName "T" (tBinders 13 14 15 16) $
          caseInt (iop "==#" [var (localIdent "c" 13), num 0]) (lI "w" 17) $
            [ litAlt 1 rotLL
            , defAlt [] (checkLRAt 2000 300 400 500)
            ]
        eLRAlt = dataAlt modName "E" [] (checkLRAt 2100 600 700 800)
        defLR = defAlt [] (checkLRAt 2200 900 1000 1100)
        -- Left-right: l = T_R a x (T_R b y c). The nested right-side
        -- bases come from the caller so every instance stays disjoint.
        checkLRAt b n1 n2 n3 =
          caseAlg rbTy (MVar (localIdent "b" 10)) (lI "w" b) [tLRAlt, eRAlt2, defR2]
          where
            tLRAlt = dataAlt modName "T" (tBinders (b + 1) (b + 2) (b + 3) (b + 4)) $
              caseInt (iop "==#" [var (localIdent "c" (b + 1)), num 0]) (lI "w" (b + 5)) $
                [ litAlt 1 rotLR
                , defAlt [] (checkRAt n1)
                ]
            -- balance Black (T Red a x (T Red b y c)) z d.
            rotLR =
              mlet (lR "RbTy" "t1" (b + 6)) (thunkOf (mkT (num 1) (var (localIdent "a" 8)) (var (localIdent "x" 9)) (var (localIdent "a" (b + 2))))) $
                mlet (lR "RbTy" "t2" (b + 7)) (thunkOf (mkT (num 1) (var (localIdent "b" (b + 4))) (var (localIdent "y" 3)) (var (localIdent "r" 4)))) $
                  retBox modName "Box" (lR "RbTy" "t" (b + 8)) (mkT (num 0) (var (localIdent "t1" (b + 6))) (var (localIdent "x" (b + 3))) (var (localIdent "t2" (b + 7))))
            eRAlt2 = dataAlt modName "E" [] (checkRAt n2)
            defR2 = defAlt [] (checkRAt n3)
        -- balance Black (T Red (T Red a x b) y c) z d.
        rotLL =
          mlet (lR "RbTy" "t1" 18) (thunkOf (mkT (num 1) (var (localIdent "a" 14)) (var (localIdent "x" 15)) (var (localIdent "b" 16)))) $
            mlet (lR "RbTy" "t2" 19) (thunkOf (mkT (num 1) (var (localIdent "b" 10)) (var (localIdent "y" 3)) (var (localIdent "r" 4)))) $
              retBox modName "Box" (lR "RbTy" "t" 29) (mkT (num 0) (var (localIdent "t1" 18)) (var (localIdent "x" 9)) (var (localIdent "t2" 19)))
        -- Right side: r must be a red T.
        checkRAt b =
          caseAlg rbTy (MVar (localIdent "r" 4)) (lI "w" b) [eRAlt, tRightAlt, defFinal (b + 24)]
          where
            eRAlt = dataAlt modName "E" [] (retFinal (b + 22))
            tRightAlt = dataAlt modName "T" (tBinders (b + 1) (b + 2) (b + 3) (b + 4)) $
              caseInt (iop "==#" [var (localIdent "c" (b + 1)), num 0]) (lI "w" (b + 5)) $
                [ litAlt 1 $ caseAlg rbTy (MVar (localIdent "a" (b + 2))) (lI "w" (b + 6)) [tRLAlt, eRRAlt, defRR]
                , defAlt [] (retFinal (b + 23))
                ]
            tRLAlt = dataAlt modName "T" (tBinders (b + 7) (b + 8) (b + 9) (b + 10)) $
              caseInt (iop "==#" [var (localIdent "c" (b + 7)), num 0]) (lI "w" (b + 11)) $
                [ litAlt 1 rotRL
                , defAlt [] (checkRRAt (b + 30))
                ]
            eRRAlt = dataAlt modName "E" [] (checkRRAt (b + 50))
            defRR = defAlt [] (checkRRAt (b + 70))
            -- Right-right: r = T_R b y (T_R c z d).
            checkRRAt r = caseAlg rbTy (MVar (localIdent "b" (b + 4))) (lI "w" r) [tRRAlt r, eFinAlt r, defFinal (r + 11)]
            tRRAlt r = dataAlt modName "T" (tBinders (r + 1) (r + 2) (r + 3) (r + 4)) $
              caseInt (iop "==#" [var (localIdent "c" (r + 1)), num 0]) (lI "w" (r + 5)) $
                [ litAlt 1 (rotRR r)
                , defAlt [] (retFinal (r + 9))
                ]
            eFinAlt r = dataAlt modName "E" [] (retFinal (r + 10))
            -- balance Black a x (T Red (T Red b y c) z d).
            rotRL =
              mlet (lR "RbTy" "t1" (b + 12)) (thunkOf (mkT (num 1) (var (localIdent "l" 2)) (var (localIdent "y" 3)) (var (localIdent "a" (b + 8))))) $
                mlet (lR "RbTy" "t2" (b + 13)) (thunkOf (mkT (num 1) (var (localIdent "b" (b + 10))) (var (localIdent "x" (b + 3))) (var (localIdent "b" (b + 4))))) $
                  retBox modName "Box" (lR "RbTy" "t" (b + 27)) (mkT (num 0) (var (localIdent "t1" (b + 12))) (var (localIdent "x" (b + 9))) (var (localIdent "t2" (b + 13))))
            -- balance Black a x (T Red b y (T Red c z d)).
            rotRR r =
              mlet (lR "RbTy" "t1" (r + 6)) (thunkOf (mkT (num 1) (var (localIdent "l" 2)) (var (localIdent "y" 3)) (var (localIdent "a" (b + 2))))) $
                mlet (lR "RbTy" "t2" (r + 7)) (thunkOf (mkT (num 1) (var (localIdent "a" (r + 2))) (var (localIdent "x" (r + 3))) (var (localIdent "b" (r + 4))))) $
                  retBox modName "Box" (lR "RbTy" "t" (r + 8)) (mkT (num 0) (var (localIdent "t1" (r + 6))) (var (localIdent "x" (b + 3))) (var (localIdent "t2" (r + 7))))
    insBind =
      gFn modName "ins" [lI "x" 60, lR "RbTy" "t" 61] $
        caseAlg rbTy (MVar (localIdent "t" 61)) (lI "w" 62) $
          [ dataAlt modName "E" [] $
              mlet (lR "RbTy" "e1" 120) (MConRhs "current" (gC modName "E") [] Nothing) $
                mlet (lR "RbTy" "e2" 121) (MConRhs "current" (gC modName "E") [] Nothing) $
                  retBox modName "Box" (lR "RbTy" "n" 122) (mkT (num 0) (var (localIdent "e1" 120)) (var (localIdent "x" 60)) (var (localIdent "e2" 121)))
          , dataAlt modName "T" (tBinders 63 64 65 66) $
              caseInt (iop "<#" [var (localIdent "x" 60), var (localIdent "x" 65)]) (lI "w" 67) $
                [ litAlt 1 $
                    useBox modName "Box" (lI "uw" 123) (MApp ins [var (localIdent "x" 60), var (localIdent "a" 64)]) (lR "RbTy" "a" 68) $
                      useBox modName "Box" (lI "uw" 124) (MApp balance [var (localIdent "c" 63), var (localIdent "a" 68), var (localIdent "x" 65), var (localIdent "b" 66)]) (lR "RbTy" "r" 125) $
                        MUnboxedReturn (gC modName "Box") [var (localIdent "r" 125)]
                , defAlt [] $
                    caseInt (iop "==#" [var (localIdent "x" 60), var (localIdent "x" 65)]) (lI "w" 69) $
                      [ litAlt 1 (MUnboxedReturn (gC modName "Box") [var (localIdent "t" 61)])
                      , defAlt [] $
                          useBox modName "Box" (lI "uw" 126) (MApp ins [var (localIdent "x" 60), var (localIdent "b" 66)]) (lR "RbTy" "b" 70) $
                            useBox modName "Box" (lI "uw" 127) (MApp balance [var (localIdent "c" 63), var (localIdent "a" 64), var (localIdent "x" 65), var (localIdent "b" 70)]) (lR "RbTy" "r" 128) $
                              MUnboxedReturn (gC modName "Box") [var (localIdent "r" 128)]
                      ]
                ]
          , defAlt [] (MUnboxedReturn (gC modName "Box") [var (localIdent "t" 61)])
          ]
    makeBlackBind =
      gFn modName "makeBlack" [lR "RbTy" "t" 71] $
        caseAlg rbTy (MVar (localIdent "t" 71)) (lI "w" 72) $
          [ dataAlt modName "E" [] $
              mlet (lR "RbTy" "e" 129) (MConRhs "current" (gC modName "E") [] Nothing) $
                MUnboxedReturn (gC modName "Box") [var (localIdent "e" 129)]
          , dataAlt modName "T" (tBinders 73 74 75 76) $
              retBox modName "Box" (lR "RbTy" "n" 130) (mkT (num 1) (var (localIdent "a" 74)) (var (localIdent "x" 75)) (var (localIdent "b" 76)))
          , defAlt [] $
              mlet (lR "RbTy" "e" 131) (MConRhs "current" (gC modName "E") [] Nothing) $
                MUnboxedReturn (gC modName "Box") [var (localIdent "e" 131)]
          ]
    finishRb = gV modName "finishRb"
    insertAllBind =
      gFn modName "insertAll" [lR "RbTy" "t" 77, lI "lo" 78, lI "hi" 79] $
        caseInt (iop ">#" [var (localIdent "lo" 78), var (localIdent "hi" 79)]) (lI "w" 80) $
          [ litAlt 1 (MApp finishRb [var (localIdent "t" 77)])
          , defAlt [] $
              useBox modName "Box" (lI "uw" 83) (MApp ins [var (localIdent "lo" 78), var (localIdent "t" 77)]) (lR "RbTy" "t2" 81) $
                useBox modName "Box" (lI "uw" 84) (MApp makeBlack [var (localIdent "t2" 81)]) (lR "RbTy" "t3" 85) $
                  mlet (lI "lo2" 82) (thunkOf (iop "+#" [var (localIdent "lo" 78), num 1])) $
                    MApp insertAll [var (localIdent "t3" 85), var (localIdent "lo2" 82), var (localIdent "hi" 79)]
          ]
    treeSumBind =
      gFn modName "treeSum" [lR "RbTy" "t" 83] $
        caseAlg rbTy (MVar (localIdent "t" 83)) (lI "w" 84) $
          [ dataAlt modName "E" [] (MLit (NumberLit "int" "0"))
          , dataAlt modName "T" (tBinders 85 86 87 88) $
              mlet (lI "sl" 89) (thunkOf (MApp treeSum [var (localIdent "a" 86)])) $
                mlet (lI "sr" 90) (thunkOf (MApp treeSum [var (localIdent "b" 88)])) $
                  seqInt (lI "ss" 122) (iop "+#" [var (localIdent "sl" 89), var (localIdent "sr" 90)]) $
                    iop "+#" [var (localIdent "x" 87), var (localIdent "ss" 122)]
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    treeSizeBind =
      gFn modName "treeSize" [lR "RbTy" "t" 91] $
        caseAlg rbTy (MVar (localIdent "t" 91)) (lI "w" 92) $
          [ dataAlt modName "E" [] (MLit (NumberLit "int" "0"))
          , dataAlt modName "T" (tBinders 93 94 95 96) $
              mlet (lI "sl" 97) (thunkOf (MApp treeSize [var (localIdent "a" 94)])) $
                mlet (lI "sr" 98) (thunkOf (MApp treeSize [var (localIdent "b" 96)])) $
                  seqInt (lI "ss" 123) (iop "+#" [var (localIdent "sl" 97), var (localIdent "sr" 98)]) $
                    iop "+#" [num 1, var (localIdent "ss" 123)]
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    -- NOTE: the colour-scrutinee binder below must not reuse any
    -- (name, ordinal) already taken elsewhere in this module:
    -- 'MstgLint' keys representation consistency on the bare local
    -- identity module-wide, so @(\"w\", 106)@ drifted against the
    -- @ref:RbTy@ case binder the @balance@ decision subtrees derive
    -- from base 100. Ordinals at 5000+ are free of every 'balance'
    -- base (100-2280) and every other kernel ordinal (<= 131).
    blackHeightBind =
      gFn modName "blackHeight" [lR "RbTy" "t" 99] $
        caseAlg rbTy (MVar (localIdent "t" 99)) (lI "w" 100) $
          [ dataAlt modName "E" [] (MLit (NumberLit "int" "0"))
          , dataAlt modName "T" (tBinders 101 102 103 104) $
              mlet (lI "h" 105) (thunkOf (MApp blackHeight [var (localIdent "a" 102)])) $
                caseInt (iop "==#" [var (localIdent "c" 101), num 1]) (lI "w" 5006) $
                  [ litAlt 1 (iop "+#" [num 1, var (localIdent "h" 105)])
                  , defAlt [] (MVar (localIdent "h" 105))
                  ]
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    finishRbBind =
      gFn modName "finishRb" [lR "RbTy" "t" 108] $
        useBox modName "Box" (lI "uw" 117) (MApp makeBlack [var (localIdent "t" 108)]) (lR "RbTy" "b" 109) $
          mlet (lI "s" 110) (thunkOf (MApp treeSum [var (localIdent "b" 109)])) $
            mlet (lI "n" 111) (thunkOf (MApp treeSize [var (localIdent "b" 109)])) $
              mlet (lI "h" 112) (thunkOf (MApp blackHeight [var (localIdent "b" 109)])) $
                seqInt (lI "t1" 113) (iop "*#" [num 1000, var (localIdent "n" 111)]) $
                  seqInt (lI "t2" 114) (iop "*#" [num 1000000, var (localIdent "h" 112)]) $
                    seqInt (lI "t3" 115) (iop "+#" [var (localIdent "t1" 113), var (localIdent "t2" 114)]) $
                      iop "+#" [var (localIdent "s" 110), var (localIdent "t3" 115)]
    mainBind =
      gFn modName "main" [] $
        mlet (lR "RbTy" "e" 107) (MConRhs "current" (gC modName "E") [] Nothing) $
          MApp insertAll [var (localIdent "e" 107), num 1, num 15]
    modul =
      mkModule
        modName
        cons
        tys
        [ fnItem balanceBind
        , fnItem insBind
        , fnItem makeBlackBind
        , fnItem treeSumBind
        , fnItem treeSizeBind
        , fnItem blackHeightBind
        , fnItem finishRbBind
        , fnItem insertAllBind
        , fnItem mainBind
        ]

-- | Unboxed pair: quo(100,7)=14, rem=2; 14*2 + 2*7 = 42 via MMultiAlt
-- with a data alternative (one binder per lane, which both the
-- WasmGC backend and the evaluator accept; a multi-binder default
-- alternative is refused by the evaluator).
kernUnboxedQuotRem :: BenchKernel
kernUnboxedQuotRem = single "unboxedQuotRem" [modul] (gV modName "main") [] [42] False Nothing Nothing
  where
    modName = "QuotRem"
    quo = gV modName "quo"
    remFn = gV modName "rem"
    quotRemFn = gV modName "quotRemFn"
    pair = gC modName "Pair"
    cons = [conDecl modName "Pair" "PairTy" 1 2 [intR, intR]]
    tys = [tyDecl modName "PairTy" [("Pair", 1)]]
    quoBind =
      gFn modName "quo" [lI "n" 1, lI "d" 2] $
        caseInt (iop "<#" [var (localIdent "n" 1), var (localIdent "d" 2)]) (lI "w" 3) $
          [ litAlt 1 (MLit (NumberLit "int" "0"))
          , defAlt [] $
              mlet (lI "t" 4) (thunkOf (iop "-#" [var (localIdent "n" 1), var (localIdent "d" 2)])) $
                mlet (lI "q0" 14) (thunkOf (MApp quo [var (localIdent "t" 4), var (localIdent "d" 2)])) $
                  iop "+#" [num 1, var (localIdent "q0" 14)]
          ]
    remBind =
      gFn modName "rem" [lI "n" 5, lI "d" 6] $
        caseInt (iop "<#" [var (localIdent "n" 5), var (localIdent "d" 6)]) (lI "w" 7) $
          [ litAlt 1 (MVar (localIdent "n" 5))
          , defAlt [] $
              mlet (lI "t" 8) (thunkOf (iop "-#" [var (localIdent "n" 5), var (localIdent "d" 6)])) $
                MApp remFn [var (localIdent "t" 8), var (localIdent "d" 6)]
          ]
    quotRemBind =
      gFn modName "quotRemFn" [lI "a" 15, lI "b" 16] $
        mlet (lI "q" 9) (thunkOf (MApp quo [var (localIdent "a" 15), var (localIdent "b" 16)])) $
          mlet (lI "r" 10) (thunkOf (MApp remFn [var (localIdent "a" 15), var (localIdent "b" 16)])) $
            MUnboxedReturn pair [var (localIdent "q" 9), var (localIdent "r" 10)]
    mainBind =
      gFn modName "main" [] $
        MCase
          (MApp quotRemFn [num 100, num 7])
          (lI "b" 11)
          (MMultiAlt 2)
          [ dataAlt modName "Pair" [lI "q1" 12, lI "r1" 13]
              ( mlet (lI "p1" 17) (thunkOf (iop "*#" [var (localIdent "q1" 12), num 2])) $
                  mlet (lI "p2" 18) (thunkOf (iop "*#" [var (localIdent "r1" 13), num 7])) $
                    iop "+#" [var (localIdent "p1" 17), var (localIdent "p2" 18)]
              )
          ]
    modul = mkModule modName cons tys (map fnItem [quoBind, remBind, quotRemBind, mainBind])

-- ---------------------------------------------------------------------------
-- 13-15. Multi-module @Lib + App@ pairs
-- ---------------------------------------------------------------------------

-- | Cross-module arithmetic: App.main = Lib.add (Lib.square 6)
-- (Lib.constFold) = 36 + 42 = 78. 'constFold' cases on a known
-- constructor, which the 6-pass pipeline folds (strictly smaller
-- code, fewer allocations). 'unusedHelper' is dead and must be
-- stripped by the linker.
kernMultiModMath :: BenchKernel
kernMultiModMath =
  BenchKernel "multiModMath" [libMod, appMod] (gV "MathApp" "main") [] [78] False Nothing Nothing
  where
    lib = "MathLib"
    pairTy = gT lib "PairTy"
    libCons = [conDecl lib "Pair" "PairTy" 1 2 [intR, intR]]
    libTys = [tyDecl lib "PairTy" [("Pair", 1)]]
    addBind = gFn lib "add" [lI "x" 1, lI "y" 2] (iop "+#" [var (localIdent "x" 1), var (localIdent "y" 2)])
    squareBind =
      gFn lib "square" [lI "x" 3] $
        iop "*#" [var (localIdent "x" 3), var (localIdent "x" 3)]
    constFoldBind =
      MstgBind
        (MstgBinder (gV lib "constFold") [intR] Nothing)
        (MClosure "updatable" "dont-care" [] [] body Nothing Nothing)
      where
        body =
          caseAlg pairTy (MCon (gC lib "Pair") [num 20, num 22]) (lI "w" 4) $
            [ dataAlt lib "Pair" [lI "a" 5, lI "b" 6] (iop "+#" [var (localIdent "a" 5), var (localIdent "b" 6)])
            , defAlt [] (MLit (NumberLit "int" "0"))
            ]
    unusedBind =
      gFn lib "unusedHelper" [lI "x" 7] $
        seqInt (lI "sq" 8) (iop "*#" [var (localIdent "x" 7), var (localIdent "x" 7)]) $
          iop "+#" [var (localIdent "sq" 8), num 1]
    libMod = mkModule lib libCons libTys (map fnItem [addBind, squareBind, constFoldBind, unusedBind])
    appMod =
      mkModule "MathApp" [] [] $
        [ fnItem $
            gFn "MathApp" "main" [] $
              mlet (lI "s" 1) (thunkOf (MApp (gV lib "square") [num 6])) $
                mlet (lI "c" 2) (thunkOf (MApp (gV lib "constFold") [])) $
                  MApp (gV lib "add") [var (localIdent "s" 1), var (localIdent "c" 2)]
        ]

-- | Cross-module list pipeline: App.main = Lib.sumList (Lib.range
-- 1 100) = 5050, with the List closures flowing across the module
-- boundary. 'unusedHelper' is dead and must be stripped. 'range'
-- returns its list through a single-lane tail 'MUnboxedReturn' (see
-- 'kernAdtTreeSum'); the App unwraps the @Box@ lane with a
-- one-alternative 'MMultiAlt' case. Both modules spell the payload
-- rep identically (@ref:ListTy@), so the merged family normalises to
-- the single qualified @ListLib.ListTy@ in @teConFields@.
kernMultiModList :: BenchKernel
kernMultiModList =
  BenchKernel "multiModList" [libMod, appMod] (gV "ListApp" "main") [] [5050] False Nothing Nothing
  where
    lib = "ListLib"
    listTy = gT lib "ListTy"
    box = gC lib "Box"
    libCons =
      [ conDecl lib "Nil" "ListTy" 1 0 []
      , conDecl lib "Cons" "ListTy" 2 2 [intR, refR "ListTy"]
      , conDecl lib "Box" "ListTy" 3 1 [refR "ListTy"]
      ]
    libTys = [tyDecl lib "ListTy" [("Nil", 1), ("Cons", 2), ("Box", 3)]]
    rangeBind =
      gFn lib "range" [lI "lo" 1, lI "hi" 2] $
        caseInt (iop ">#" [var (localIdent "lo" 1), var (localIdent "hi" 2)]) (lI "w" 3) $
          [ litAlt 1 $
              mlet (lR "ListTy" "nil" 30) (MConRhs "current" (gC lib "Nil") [] Nothing) $
                MUnboxedReturn box [var (localIdent "nil" 30)]
          , defAlt [] $
              mlet (lI "t" 4) (thunkOf (iop "+#" [var (localIdent "lo" 1), num 1])) $
                MCase (MApp (gV lib "range") [var (localIdent "t" 4), var (localIdent "hi" 2)]) (lI "uw" 31) (MMultiAlt 1) $
                  [ dataAlt lib "Box" [lR "ListTy" "rest" 5] $
                      mlet (lR "ListTy" "c" 32) (thunkOf (MCon (gC lib "Cons") [var (localIdent "lo" 1), var (localIdent "rest" 5)])) $
                        MUnboxedReturn box [var (localIdent "c" 32)]
                  ]
          ]
    sumBind =
      gFn lib "sumList" [lR "ListTy" "xs" 6] $
        caseAlg listTy (MVar (localIdent "xs" 6)) (lI "w" 7) $
          [ dataAlt lib "Nil" [] (MLit (NumberLit "int" "0"))
          , dataAlt lib "Cons" [lI "x" 8, lR "ListTy" "rest" 9] $
              mlet (lI "t" 10) (thunkOf (MApp (gV lib "sumList") [var (localIdent "rest" 9)])) $
                iop "+#" [var (localIdent "x" 8), var (localIdent "t" 10)]
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    unusedBind =
      gFn lib "unusedHelper" [lI "x" 11] $
        iop "*#" [var (localIdent "x" 11), num 2]
    libMod = mkModule lib libCons libTys (map fnItem [rangeBind, sumBind, unusedBind])
    appMod =
      mkModule "ListApp" [] [] $
        [ fnItem $
            gFn "ListApp" "main" [] $
              MCase (MApp (gV lib "range") [num 1, num 100]) (lI "uw" 33) (MMultiAlt 1) $
                [ dataAlt lib "Box" [lR "ListTy" "r" 1] $
                    MApp (gV lib "sumList") [var (localIdent "r" 1)]
                ]
        ]

-- | WASI stdout bridge: App.main = Lib.sumTo 100 = 5050 with the
-- 1-page linear memory plus @fd_write@ import; the simulator renders
-- @\"5050\\n\"@ host-side.
kernWasiPrintSum :: BenchKernel
kernWasiPrintSum =
  BenchKernel "wasiPrintSum" [libMod, appMod] (gV "PrintApp" "main") [] [5050] True Nothing Nothing
  where
    lib = "SumLib"
    goBind =
      gFn lib "go" [lI "n" 1, lI "acc" 2] $
        caseInt (iop "==#" [var (localIdent "n" 1), num 0]) (lI "w" 3) $
          [ litAlt 1 (MVar (localIdent "acc" 2))
          , defAlt [] $
              mlet (lI "t1" 4) (thunkOf (iop "-#" [var (localIdent "n" 1), num 1])) $
                mlet (lI "t2" 5) (thunkOf (iop "+#" [var (localIdent "acc" 2), var (localIdent "n" 1)])) $
                  MPureRecCall (gV lib "go") [var (localIdent "t1" 4), var (localIdent "t2" 5)] 16 [intR, intR]
          ]
    sumToBind = gFn lib "sumTo" [lI "n" 6] (MApp (gV lib "go") [var (localIdent "n" 6), num 0])
    libMod = mkModule lib [] [] (map fnItem [goBind, sumToBind])
    appMod =
      mkModule "PrintApp" [] [] $
        [fnItem $ gFn "PrintApp" "main" [] (MApp (gV lib "sumTo") [num 100])]
