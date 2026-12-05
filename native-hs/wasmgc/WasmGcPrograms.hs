-- SPDX-License-Identifier: Apache-2.0
-- | Twelve canonical MSTG 3.0 programs exercising the WasmGC writer's
-- supported subset. Every program is a closed 'MstgModule' with
-- per-program global idents (unit @wo38@), lint-clean structure
-- (declared constructors and tycons, positive tags, single-binding
-- nonrecursive lets, in-scope variables, canonical decimal literals),
-- and evaluator-agreeing values where the stock evaluator can execute
-- them. @wpOverlapping@ marks programs whose correct value depends on
-- overlapping (re)computation: exponential subcalls for @fib20@ and
-- shared-thunk memoization for @diamondLazy@.
--
-- Evaluator deviations (reported, by design): @listMapFold@ passes
-- global closures as arguments, which 'MstgEval' refuses
-- (@evalGlobalArg@ only admits local closures), while the WasmGC
-- backend passes them by @ref.func@; @byteArraySieve@ and @mutVarAccum@
-- use the @wasmByteArray*#@\/@mutVar*#@ intrinsics, which the evaluator
-- refuses as unknown primops and which are parity-exempt by design.
module WasmGcPrograms (WasmProgram (..), canonicalPrograms, programByNameB3, programIndexB3) where

import qualified Data.Map.Strict as Map
import MstgAst

-- Note [B3 WasmGC Runner Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Drivers scan 'canonicalPrograms' linearly per name probe (O(N^2)
-- over a sweep). The B3 twins ('programIndexB3', 'programByNameB3')
-- hold the same programs in one strict 'Map.Map' built once, so every
-- probe costs O(log N) with identical outcomes
-- (See Note [B3 WasmGC Runner Perf]).

-- | A canonical test program: its module, entry closure, entry
-- arguments, expected results, and overlap flag.
data WasmProgram = WasmProgram
  { wpName :: String
  , wpModule :: MstgModule
  , wpEntry :: MstgIdent
  , wpArgs :: [Integer]
  , wpExpected :: [Integer]
  , wpOverlapping :: Bool
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ builders

intR :: MstgRep
intR = MstgRep "int"

funR :: MstgRep
funR = MstgRep "fun"

refR :: String -> MstgRep
refR ty = MstgRep ("ref:" ++ ty)

byteArrR :: MstgRep
byteArrR = MstgRep "ref:ByteArr"

mutVarR :: MstgRep
mutVarR = MstgRep "ref:MutVar"

-- | Global value ident in this program's namespace.
gV :: String -> String -> MstgIdent
gV mod_ name = MstgIdent (Just "wo38") (Just mod_) "v" name Nothing Nothing

-- | Global constructor ident in this program's namespace.
gC :: String -> String -> MstgIdent
gC mod_ name = MstgIdent (Just "wo38") (Just mod_) "c" name Nothing Nothing

-- | Global tycon ident in this program's namespace.
gT :: String -> String -> MstgIdent
gT mod_ name = MstgIdent (Just "wo38") (Just mod_) "t" name Nothing Nothing

-- | Local int binder.
lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (localIdent name ord) [intR] Nothing

-- | Local reference binder to the named tycon.
lR :: String -> String -> Integer -> MstgBinder
lR ty name ord = MstgBinder (localIdent name ord) [refR ty] Nothing

-- | Local higher-order binder.
lF :: String -> Integer -> MstgBinder
lF name ord = MstgBinder (localIdent name ord) [funR] Nothing

-- | Local bytearray binder.
lB :: String -> Integer -> MstgBinder
lB name ord = MstgBinder (localIdent name ord) [byteArrR] Nothing

-- | Local mutable-variable binder.
lM :: String -> Integer -> MstgBinder
lM name ord = MstgBinder (localIdent name ord) [mutVarR] Nothing

-- | Canonical decimal int literal argument.
num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

-- | Variable argument.
var :: MstgIdent -> MstgArg
var = MVarArg

-- | Integer primop expression.
iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

-- | Intrinsic primop expression with explicit result reps.
xop :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
xop op args reps = MOp (MPrimOp op) args reps Nothing

-- | Top-level function binding.
gFn :: String -> String -> [MstgBinder] -> MstgExpr -> MstgBind
gFn mod_ name args body =
  MstgBind
    (MstgBinder (gV mod_ name) [intR] Nothing)
    (MClosure "updatable" "dont-care" [] args body Nothing Nothing)

-- | Single nonrecursive let.
mlet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
mlet binder rhs body = MLet False [MstgBind binder rhs] body

-- | Thunk right-hand side.
thunkOf :: MstgExpr -> MstgRhs
thunkOf = MThunk

-- | Constructor allocation right-hand side.
conOf :: String -> String -> [MstgArg] -> MstgRhs
conOf mod_ con args = MConRhs "current" (gC mod_ con) args Nothing

-- | Integer case.
caseInt :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
caseInt scrut binder alts = MCase scrut binder (MPrimAlt intR) alts

-- | Integer literal alternative.
litAlt :: Integer -> MstgExpr -> MstgAlt
litAlt n body = MstgAlt (MLitAlt (NumberLit "int" (show n))) [] body

-- | Default alternative.
defAlt :: [MstgBinder] -> MstgExpr -> MstgAlt
defAlt binders body = MstgAlt MDefaultAlt binders body

-- | Data alternative.
dataAlt :: String -> String -> [MstgBinder] -> MstgExpr -> MstgAlt
dataAlt mod_ con binders body = MstgAlt (MDataAlt (gC mod_ con)) binders body

-- | Constructor declaration.
conDecl :: String -> String -> String -> Integer -> Integer -> [MstgRep] -> MstgDataCon
conDecl mod_ con ty tag arity reps = MstgDataCon (gC mod_ con) (gT mod_ ty) tag arity (FieldReps reps)

-- | Tycon declaration.
tyDecl :: String -> String -> [(String, Integer)] -> MstgTyCon
tyDecl mod_ ty cons = MstgTyCon (gT mod_ ty) [(gC mod_ con, tag) | (con, tag) <- cons]

-- | Closed module with the wasmgc target.
mkModule :: String -> [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkModule mod_ cons tys items =
  MstgModule
    { mstgUnit = "wo38"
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

-- | Single-binding top-level item.
fnItem :: MstgBind -> MstgItem
fnItem bind = MBindGroup False [bind]

-- ------------------------------------------------------------ programs

-- | B3 program index: program name to program, built once
-- (See Note [B3 WasmGC Runner Perf]).
programIndexB3 :: Map.Map String WasmProgram
programIndexB3 = Map.fromList [(wpName p, p) | p <- canonicalPrograms]

-- | B3 program probe by name: O(log N) 'Map' lookup with the same
-- outcome as a linear scan of 'canonicalPrograms'
-- (See Note [B3 WasmGC Runner Perf]).
programByNameB3 :: String -> Maybe WasmProgram
programByNameB3 = (`Map.lookup` programIndexB3)

-- | All fourteen canonical programs, in task order.
canonicalPrograms :: [WasmProgram]
canonicalPrograms =
  [ progFib20
  , progTak
  , progCollatz27
  , progTailsum
  , progMutualEvenOdd
  , progAdtTreeSum
  , progListMapFold
  , progNqueens8
  , progDiamondLazy
  , progUnboxedQuotRem
  , progByteArraySieve
  , progMutVarAccum
  , progByteArrayCopyReal
  , progByteArrayCompareReal
  ]

-- 1. Fibonacci: fib(n) = n<2 ? n : fib(n-1)+fib(n-2); fib(20)=6765.
progFib20 :: WasmProgram
progFib20 = WasmProgram "fib20" modul (gV modName "main") [20] [6765] True
  where
    modName = "Fib20"
    fib = gV modName "fib"
    n1 = localIdent "n" 1
    argN = MstgBinder n1 [intR] Nothing
    body =
      caseInt (iop "<#" [var n1, num 2]) (lI "w" 2) [litAlt 1 (MVar n1), defAlt [] lets]
      where
        lets =
          mlet (lI "t1" 5) (thunkOf (iop "-#" [var n1, num 1]))
            . mlet (lI "t2" 6) (thunkOf (iop "-#" [var n1, num 2]))
            . mlet (lI "a" 3) (thunkOf (MApp fib [var (localIdent "t1" 5)]))
            . mlet (lI "b" 4) (thunkOf (MApp fib [var (localIdent "t2" 6)]))
            $ iop "+#" [var (localIdent "a" 3), var (localIdent "b" 4)]
    fibBind = gFn modName "fib" [argN] body
    mainBind = gFn modName "main" [lI "m" 7] (MApp fib [var (localIdent "m" 7)])
    modul = mkModule modName [] [] [fnItem fibBind, fnItem mainBind]

-- 2. Takeuchi: tak(18,12,6)=7.
progTak :: WasmProgram
progTak = WasmProgram "tak" modul (gV modName "main") [18, 12, 6] [7] False
  where
    modName = "Tak"
    tak = gV modName "tak"
    x1 = localIdent "x" 1
    y2 = localIdent "y" 2
    z3 = localIdent "z" 3
    args = [MstgBinder x1 [intR] Nothing, MstgBinder y2 [intR] Nothing, MstgBinder z3 [intR] Nothing]
    body =
      caseInt (iop "<=#" [var x1, var y2]) (lI "w" 4) [litAlt 1 (MVar z3), defAlt [] lets]
      where
        tx = localIdent "t1" 8
        ty = localIdent "t2" 9
        tz = localIdent "t3" 10
        a = localIdent "a" 5
        b = localIdent "b" 6
        c = localIdent "c" 7
        lets =
          mlet (lI "t1" 8) (thunkOf (iop "-#" [var x1, num 1]))
            . mlet (lI "t2" 9) (thunkOf (iop "-#" [var y2, num 1]))
            . mlet (lI "t3" 10) (thunkOf (iop "-#" [var z3, num 1]))
            . mlet (lI "a" 5) (thunkOf (MApp tak [var tx, var y2, var z3]))
            . mlet (lI "b" 6) (thunkOf (MApp tak [var ty, var z3, var x1]))
            . mlet (lI "c" 7) (thunkOf (MApp tak [var tz, var x1, var y2]))
            $ MApp tak [var a, var b, var c]
    takBind = gFn modName "tak" args body
    mainBind =
      gFn modName "main" [lI "a" 11, lI "b" 12, lI "c" 13] $
        MApp tak [var (localIdent "a" 11), var (localIdent "b" 12), var (localIdent "c" 13)]
    modul = mkModule modName [] [] [fnItem takBind, fnItem mainBind]

-- 3. Collatz: steps(27)=111 with subtraction helpers.
progCollatz27 :: WasmProgram
progCollatz27 = WasmProgram "collatz27" modul (gV modName "main") [27] [111] False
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

-- 4. Tail-recursive sum: go(100000,0)=5000050000 via MPureRecCall.
progTailsum :: WasmProgram
progTailsum = WasmProgram "tailsum100000" modul (gV modName "main") [100000, 0] [5000050000] False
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
                  MPureRecCall go [var (localIdent "t1" 4), var (localIdent "t2" 5)] 16 [intR]
          ]
    mainBind =
      gFn modName "main" [lI "m" 6, lI "a" 7] $
        MApp go [var (localIdent "m" 6), var (localIdent "a" 7)]
    modul = mkModule modName [] [] [fnItem goBind, fnItem mainBind]

-- 5. Mutual tail recursion: evenM(50000)=1 via MPureRecCall.
progMutualEvenOdd :: WasmProgram
progMutualEvenOdd = WasmProgram "mutualEvenOdd" modul (gV modName "main") [50000] [1] False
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
    mainBind = gFn modName "main" [lI "m" 7] (MApp evenM [var (localIdent "m" 7)])
    modul = mkModule modName [] [] [MBindGroup True [evenBind, oddBind], fnItem mainBind]

-- 6. ADT tree sum: Node(Node(Leaf 10) 20 (Leaf 30)) 8 (Leaf 60)=128.
progAdtTreeSum :: WasmProgram
progAdtTreeSum = WasmProgram "adtTreeSum" modul (gV modName "main") [] [128] False
  where
    modName = "TreeSum"
    treeSum = gV modName "treeSum"
    cons =
      [ conDecl modName "Leaf" "Tree" 1 1 [intR]
      , conDecl modName "Node" "Tree" 2 3 [refR "Tree", intR, refR "Tree"]
      ]
    tys = [tyDecl modName "Tree" [("Leaf", 1), ("Node", 2)]]
    treeBind =
      gFn modName "treeSum" [lR "Tree" "t" 1] $
        MCase (MVar (localIdent "t" 1)) (lR "Tree" "b" 2) (MAlgAlt (gT modName "Tree")) $
          [ dataAlt modName "Node" [lR "Tree" "l" 3, lI "v" 4, lR "Tree" "r" 5] $
              mlet (lI "a" 6) (thunkOf (MApp treeSum [var (localIdent "l" 3)])) $
                mlet (lI "b" 7) (thunkOf (MApp treeSum [var (localIdent "r" 5)])) $
                  mlet (lI "s" 8) (thunkOf (iop "+#" [var (localIdent "a" 6), var (localIdent "v" 4)])) $
                    iop "+#" [var (localIdent "s" 8), var (localIdent "b" 7)]
          , dataAlt modName "Leaf" [lI "v" 9] (MVar (localIdent "v" 9))
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    mainBind =
      gFn modName "main" [] $
        mlet (lR "Tree" "t1" 10) (conOf modName "Leaf" [num 10]) $
          mlet (lR "Tree" "t2" 11) (conOf modName "Leaf" [num 30]) $
            mlet (lR "Tree" "t3" 12) (conOf modName "Node" [var (localIdent "t1" 10), num 20, var (localIdent "t2" 11)]) $
              mlet (lR "Tree" "t4" 13) (conOf modName "Leaf" [num 60]) $
                mlet (lR "Tree" "t5" 14) (conOf modName "Node" [var (localIdent "t3" 12), num 8, var (localIdent "t4" 13)]) $
                  MApp treeSum [var (localIdent "t5" 14)]
    modul = mkModule modName cons tys [fnItem treeBind, fnItem mainBind]

-- 7. Open-recursion fold over a list: 85. The step function and the
-- loop are passed by @ref.func@ through lifted closed wrappers (the
-- stock evaluator admits local closures as arguments).
progListMapFold :: WasmProgram
progListMapFold = WasmProgram "listMapFold" modul (gV modName "main") [] [85] False
  where
    modName = "ListFold"
    ofold = gV modName "ofold"
    addAcc = gV modName "addAcc"
    cons =
      [ conDecl modName "Nil" "List" 1 0 []
      , conDecl modName "Cons" "List" 2 2 [intR, refR "List"]
      ]
    tys = [tyDecl modName "List" [("Nil", 1), ("Cons", 2)]]
    addAccBind =
      gFn modName "addAcc" [lI "z" 1, lI "y" 2] $
        mlet (lI "t4" 3) (thunkOf (iop "*#" [num 5, var (localIdent "y" 2)])) $
          mlet (lI "t" 4) (thunkOf (iop "+#" [var (localIdent "t4" 3), num 2])) $
            iop "+#" [var (localIdent "z" 1), var (localIdent "t" 4)]
    ofoldBind =
      gFn modName "ofold" [lF "self" 5, lF "f" 6, lI "z" 7, lR "List" "xs" 8] $
        MCase (MVar (localIdent "xs" 8)) (lR "List" "b" 9) (MAlgAlt (gT modName "List")) $
          [ dataAlt modName "Cons" [lI "y" 10, lR "List" "ys" 11] $
              mlet (lI "z1" 12) (thunkOf (MApp (localIdent "f" 6) [var (localIdent "z" 7), var (localIdent "y" 10)])) $
                MApp (localIdent "self" 5) [var (localIdent "self" 5), var (localIdent "f" 6), var (localIdent "z1" 12), var (localIdent "ys" 11)]
          , dataAlt modName "Nil" [] (MVar (localIdent "z" 7))
          , defAlt [] (MVar (localIdent "z" 7))
          ]
    selfWrap =
      MClosure
        "updatable"
        "dont-care"
        []
        [lF "s" 13, lF "f" 14, lI "z" 15, lR "List" "xs" 16]
        (MApp ofold [var (localIdent "s" 13), var (localIdent "f" 14), var (localIdent "z" 15), var (localIdent "xs" 16)])
        Nothing
        Nothing
    funWrap =
      MClosure
        "updatable"
        "dont-care"
        []
        [lI "a" 18, lI "b" 19]
        (MApp addAcc [var (localIdent "a" 18), var (localIdent "b" 19)])
        Nothing
        Nothing
    mainBind =
      gFn modName "main" [] $
        mlet (lR "List" "n0" 21) (conOf modName "Nil" []) $
          mlet (lR "List" "c5" 22) (conOf modName "Cons" [num 5, var (localIdent "n0" 21)]) $
            mlet (lR "List" "c4" 23) (conOf modName "Cons" [num 4, var (localIdent "c5" 22)]) $
              mlet (lR "List" "c3" 24) (conOf modName "Cons" [num 3, var (localIdent "c4" 23)]) $
                mlet (lR "List" "c2" 25) (conOf modName "Cons" [num 2, var (localIdent "c3" 24)]) $
                  mlet (lR "List" "c1" 26) (conOf modName "Cons" [num 1, var (localIdent "c2" 25)]) $
                    mlet (lF "sW" 17) selfWrap $
                      mlet (lF "fW" 20) funWrap $
                        MApp ofold [var (localIdent "sW" 17), var (localIdent "fW" 20), num 0, var (localIdent "c1" 26)]
    modul = mkModule modName cons tys (map fnItem [addAccBind, ofoldBind, mainBind])

-- 8. Eight queens: 92 solutions with a list board and
-- subtraction-based diagonal tests.
progNqueens8 :: WasmProgram
progNqueens8 = WasmProgram "nqueens8" modul (gV modName "main") [] [92] False
  where
    modName = "Queens"
    absDiff = gV modName "absDiff"
    safe = gV modName "safe"
    place = gV modName "place"
    tryCols = gV modName "tryCols"
    cons =
      [ conDecl modName "Nil" "List" 1 0 []
      , conDecl modName "Cons" "List" 2 2 [intR, refR "List"]
      ]
    tys = [tyDecl modName "List" [("Nil", 1), ("Cons", 2)]]
    absDiffBind =
      gFn modName "absDiff" [lI "a" 1, lI "b" 2] $
        caseInt (iop "<#" [var (localIdent "a" 1), var (localIdent "b" 2)]) (lI "w" 3) $
          [ litAlt 1 (iop "-#" [var (localIdent "b" 2), var (localIdent "a" 1)])
          , defAlt [] (iop "-#" [var (localIdent "a" 1), var (localIdent "b" 2)])
          ]
    safeBind =
      gFn modName "safe" [lI "col" 4, lR "List" "board" 5, lI "d" 6] $
        MCase (MVar (localIdent "board" 5)) (lR "List" "b" 7) (MAlgAlt (gT modName "List")) $
          [ dataAlt modName "Nil" [] (MLit (NumberLit "int" "1"))
          , dataAlt modName "Cons" [lI "c" 8, lR "List" "cs" 9] $
              caseInt (iop "==#" [var (localIdent "col" 4), var (localIdent "c" 8)]) (lI "w" 10) $
                [ litAlt 1 (MLit (NumberLit "int" "0"))
                , defAlt [] $
                    mlet (lI "ad" 11) (thunkOf (MApp absDiff [var (localIdent "col" 4), var (localIdent "c" 8)])) $
                      caseInt (iop "==#" [var (localIdent "ad" 11), var (localIdent "d" 6)]) (lI "w" 12) $
                        [ litAlt 1 (MLit (NumberLit "int" "0"))
                        , defAlt [] $
                            mlet (lI "d1" 13) (thunkOf (iop "+#" [var (localIdent "d" 6), num 1])) $
                              MApp safe [var (localIdent "col" 4), var (localIdent "cs" 9), var (localIdent "d1" 13)]
                        ]
                ]
          , defAlt [] (MLit (NumberLit "int" "1"))
          ]
    placeBind =
      gFn modName "place" [lI "row" 14, lR "List" "board" 15] $
        caseInt (iop "==#" [var (localIdent "row" 14), num 8]) (lI "w" 16) $
          [ litAlt 1 (MLit (NumberLit "int" "1"))
          , defAlt [] $ MApp tryCols [var (localIdent "row" 14), var (localIdent "board" 15), num 0]
          ]
    tryColsBind =
      gFn modName "tryCols" [lI "row" 17, lR "List" "board" 18, lI "c" 19] $
        caseInt (iop "==#" [var (localIdent "c" 19), num 8]) (lI "w" 20) $
          [ litAlt 1 (MLit (NumberLit "int" "0"))
          , defAlt [] $
              mlet (lI "s" 21) (thunkOf (MApp safe [var (localIdent "c" 19), var (localIdent "board" 18), num 1])) $
                caseInt (MVar (localIdent "s" 21)) (lI "w" 22) $
                  [ litAlt 1 $
                      mlet (lR "List" "nb" 23) (conOf modName "Cons" [var (localIdent "c" 19), var (localIdent "board" 18)]) $
                        mlet (lI "r1" 24) (thunkOf (iop "+#" [var (localIdent "row" 17), num 1])) $
                          mlet (lI "p" 25) (thunkOf (MApp place [var (localIdent "r1" 24), var (localIdent "nb" 23)])) $
                            mlet (lI "c1" 26) (thunkOf (iop "+#" [var (localIdent "c" 19), num 1])) $
                              mlet (lI "q" 27) (thunkOf (MApp tryCols [var (localIdent "row" 17), var (localIdent "board" 18), var (localIdent "c1" 26)])) $
                                iop "+#" [var (localIdent "p" 25), var (localIdent "q" 27)]
                  , defAlt [] $
                      mlet (lI "c1" 28) (thunkOf (iop "+#" [var (localIdent "c" 19), num 1])) $
                        mlet (lI "q" 29) (thunkOf (MApp tryCols [var (localIdent "row" 17), var (localIdent "board" 18), var (localIdent "c1" 28)])) $
                          MVar (localIdent "q" 29)
                  ]
          ]
    mainBind =
      gFn modName "main" [] $
        mlet (lR "List" "n0" 30) (conOf modName "Nil" []) $
          MApp place [num 0, var (localIdent "n0" 30)]
    modul = mkModule modName cons tys (map fnItem [absDiffBind, safeBind, placeBind, tryColsBind, mainBind])

-- 9. Shared thunk: x=20+9 used twice gives 841 with memoization.
progDiamondLazy :: WasmProgram
progDiamondLazy = WasmProgram "diamondLazy" modul (gV modName "main") [] [841] True
  where
    modName = "Diamond"
    mainBind =
      gFn modName "main" [] $
        mlet (lI "x" 1) (thunkOf (iop "+#" [num 20, num 9])) $
          iop "*#" [var (localIdent "x" 1), var (localIdent "x" 1)]
    modul = mkModule modName [] [] [fnItem mainBind]

-- 10. Unboxed pair: quo(100,7)=14, rem=2; 14*2 + 2*7 = 42 through MMultiAlt.
progUnboxedQuotRem :: WasmProgram
progUnboxedQuotRem = WasmProgram "unboxedQuotRem" modul (gV modName "main") [] [42] False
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
          [ dataAlt
              modName
              "Pair"
              [lI "q1" 12, lI "r1" 13]
              ( mlet (lI "p1" 17) (thunkOf (iop "*#" [var (localIdent "q1" 12), num 2])) $
                  mlet (lI "p2" 18) (thunkOf (iop "*#" [var (localIdent "r1" 13), num 7])) $
                    iop "+#" [var (localIdent "p1" 17), var (localIdent "p2" 18)]
              )
          ]
    modul = mkModule modName cons tys (map fnItem [quoBind, remBind, quotRemBind, mainBind])

-- 11. Sieve of Eratosthenes below 1000: 168 primes. Uses the
-- bytearray intrinsics, so the stock evaluator refuses it
-- (parity-exempt by design).
progByteArraySieve :: WasmProgram
progByteArraySieve = WasmProgram "byteArraySieve" modul (gV modName "main") [] [168] False
  where
    modName = "Sieve"
    mark = gV modName "mark"
    sweep = gV modName "sweep"
    count = gV modName "count"
    markBind =
      gFn modName "mark" [lB "arr" 1, lI "n" 2, lI "m" 3] $
        caseInt (iop "<#" [num 999, var (localIdent "m" 3)]) (lI "w" 4) $
          [ litAlt 1 (MLit (NumberLit "int" "0"))
          , defAlt [] $
              caseInt
                (xop "wasmByteArraySet#" [var (localIdent "arr" 1), var (localIdent "m" 3), num 1] [intR])
                (lI "w0" 5)
                [ defAlt [] $
                    mlet (lI "s" 6) (thunkOf (iop "+#" [var (localIdent "m" 3), var (localIdent "n" 2)])) $
                      MApp mark [var (localIdent "arr" 1), var (localIdent "n" 2), var (localIdent "s" 6)]
                ]
          ]
    sweepBind =
      gFn modName "sweep" [lB "arr" 7, lI "i" 8] $
        caseInt (iop "==#" [var (localIdent "i" 8), num 1000]) (lI "w" 9) $
          [ litAlt 1 (MApp count [var (localIdent "arr" 7), num 0, num 0])
          , defAlt [] $
              MCase
                (xop "wasmByteArrayGet#" [var (localIdent "arr" 7), var (localIdent "i" 8)] [intR])
                (lI "w" 10)
                (MPrimAlt intR)
                [ litAlt 1 $
                    mlet (lI "i1" 11) (thunkOf (iop "+#" [var (localIdent "i" 8), num 1])) $
                      MApp sweep [var (localIdent "arr" 7), var (localIdent "i1" 11)]
                , defAlt [] $
                    mlet (lI "s" 12) (thunkOf (iop "+#" [var (localIdent "i" 8), var (localIdent "i" 8)])) $
                      caseInt
                        (MApp mark [var (localIdent "arr" 7), var (localIdent "i" 8), var (localIdent "s" 12)])
                        (lI "m0" 13)
                        [ defAlt [] $
                            mlet (lI "i1" 14) (thunkOf (iop "+#" [var (localIdent "i" 8), num 1])) $
                              MApp sweep [var (localIdent "arr" 7), var (localIdent "i1" 14)]
                        ]
                ]
          ]
    countBind =
      gFn modName "count" [lB "arr" 15, lI "i" 16, lI "acc" 17] $
        caseInt (iop "==#" [var (localIdent "i" 16), num 1000]) (lI "w" 18) $
          [ litAlt 1 (MVar (localIdent "acc" 17))
          , defAlt [] $
              MCase
                (xop "wasmByteArrayGet#" [var (localIdent "arr" 15), var (localIdent "i" 16)] [intR])
                (lI "w" 19)
                (MPrimAlt intR)
                [ litAlt 1 $
                    mlet (lI "i1" 20) (thunkOf (iop "+#" [var (localIdent "i" 16), num 1])) $
                      MApp count [var (localIdent "arr" 15), var (localIdent "i1" 20), var (localIdent "acc" 17)]
                , defAlt [] $
                    mlet (lI "i2" 21) (thunkOf (iop "+#" [var (localIdent "i" 16), num 1])) $
                      mlet (lI "a1" 22) (thunkOf (iop "+#" [var (localIdent "acc" 17), num 1])) $
                        MApp count [var (localIdent "arr" 15), var (localIdent "i2" 21), var (localIdent "a1" 22)]
                ]
          ]
    mainBind =
      gFn modName "main" [] $
        mlet (lB "arr" 23) (thunkOf (xop "wasmByteArrayNew#" [num 1000] [byteArrR])) $
          caseInt
            (xop "wasmByteArraySet#" [var (localIdent "arr" 23), num 0, num 1] [intR])
            (lI "w0" 24)
            [ defAlt [] $
                caseInt
                  (xop "wasmByteArraySet#" [var (localIdent "arr" 23), num 1, num 1] [intR])
                  (lI "w1" 25)
                  [defAlt [] (MApp sweep [var (localIdent "arr" 23), num 2])]
            ]
    modul = mkModule modName [] [] (map fnItem [markBind, sweepBind, countBind, mainBind])

-- 12. Mutable accumulation: sum 1..10 = 55 through a mutvar.
-- Uses the mutvar intrinsics, so the stock evaluator refuses it
-- (parity-exempt by design).
progMutVarAccum :: WasmProgram
progMutVarAccum = WasmProgram "mutVarAccum" modul (gV modName "main") [] [55] False
  where
    modName = "MutVar"
    go = gV modName "go"
    goBind =
      gFn modName "go" [lM "r" 1, lI "i" 2] $
        caseInt (iop "==#" [var (localIdent "i" 2), num 11]) (lI "w" 3) $
          [ litAlt 1 (xop "mutVarRead#" [var (localIdent "r" 1)] [intR])
          , defAlt [] $
              mlet (lI "t" 4) (thunkOf (xop "mutVarRead#" [var (localIdent "r" 1)] [intR])) $
                mlet (lI "s" 5) (thunkOf (iop "+#" [var (localIdent "t" 4), var (localIdent "i" 2)])) $
                  caseInt
                    (xop "mutVarWrite#" [var (localIdent "r" 1), var (localIdent "s" 5)] [intR])
                    (lI "w" 6)
                    [ defAlt [] $
                        mlet (lI "i1" 7) (thunkOf (iop "+#" [var (localIdent "i" 2), num 1])) $
                          MApp go [var (localIdent "r" 1), var (localIdent "i1" 7)]
                    ]
          ]
    mainBind =
      gFn modName "main" [] $
        mlet (lM "r" 8) (thunkOf (xop "mutVarNew#" [num 0] [mutVarR])) $
          MApp go [var (localIdent "r" 8), num 1]
    modul = mkModule modName [] [] [fnItem goBind, fnItem mainBind]

-- 13. Byte copy through the real GHC 9.14 spellings: @10@, @20@, @30@,
-- @200@ land in the frozen destination and sum to @260@. Uses the
-- state-erased real names (See Note [Heap byte arrays in WasmGC] in
-- 'MstgToWasmGc'), so the stock evaluator refuses it (parity-exempt by
-- design, like @byteArraySieve@).
progByteArrayCopyReal :: WasmProgram
progByteArrayCopyReal = WasmProgram "byteArrayCopyReal" modul (gV modName "main") [] [260] False
  where
    modName = "ByteCopy"
    s = localIdent "s" 1
    d = localIdent "d" 6
    f = localIdent "f" 8
    mainBind =
      gFn modName "main" [] $
        mlet (lB "s" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
          caseInt (xop "writeWord8Array#" [var s, num 0, num 10] [intR]) (lI "w0" 2) $
            [ defAlt [] $
                caseInt (xop "writeWord8Array#" [var s, num 1, num 20] [intR]) (lI "w1" 3) $
                  [ defAlt [] $
                      caseInt (xop "writeWord8Array#" [var s, num 2, num 30] [intR]) (lI "w2" 4) $
                        [ defAlt [] $
                            caseInt (xop "writeWord8Array#" [var s, num 3, num 200] [intR]) (lI "w3" 5) $
                              [ defAlt [] $
                                  mlet (lB "d" 6) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
                                    caseInt (xop "copyByteArray#" [var s, num 0, var d, num 0, num 4] [intR]) (lI "c" 7) $
                                      [ defAlt [] $
                                          mlet (lB "f" 8) (thunkOf (xop "unsafeFreezeByteArray#" [var d] [byteArrR])) $
                                            mlet (lI "r0" 9) (thunkOf (xop "indexWord8Array#" [var f, num 0] [intR])) $
                                              mlet (lI "r1" 10) (thunkOf (xop "indexWord8Array#" [var f, num 1] [intR])) $
                                                mlet (lI "r2" 11) (thunkOf (xop "indexWord8Array#" [var f, num 2] [intR])) $
                                                  mlet (lI "r3" 12) (thunkOf (xop "indexWord8Array#" [var f, num 3] [intR])) $
                                                    mlet (lI "t0" 13) (thunkOf (iop "+#" [var (localIdent "w0" 2), var (localIdent "w1" 3)])) $
                                                      mlet (lI "t1" 14) (thunkOf (iop "+#" [var (localIdent "t0" 13), var (localIdent "w2" 4)])) $
                                                        mlet (lI "t2" 15) (thunkOf (iop "+#" [var (localIdent "t1" 14), var (localIdent "w3" 5)])) $
                                                          mlet (lI "t3" 16) (thunkOf (iop "+#" [var (localIdent "t2" 15), var (localIdent "c" 7)])) $
                                                            mlet (lI "t4" 17) (thunkOf (iop "+#" [var (localIdent "t3" 16), var (localIdent "r0" 9)])) $
                                                              mlet (lI "t5" 18) (thunkOf (iop "+#" [var (localIdent "t4" 17), var (localIdent "r1" 10)])) $
                                                                mlet (lI "t6" 19) (thunkOf (iop "+#" [var (localIdent "t5" 18), var (localIdent "r2" 11)])) $
                                                                  iop "+#" [var (localIdent "t6" 19), var (localIdent "r3" 12)]
                                      ]
                              ]
                        ]
                  ]
            ]
    modul = mkModule modName [] [] [fnItem mainBind]

-- 14. Byte compare through the real GHC 9.14 spellings (@65,66,67@ vs
-- @65,66,68@): the 2-byte equal prefix reads @0@, the 3-byte spans
-- read @-1@ and @+1@, and the empty span reads @0@. The weighted
-- checksum @e0 + 7*e1 + 13*e2 + 101*e3 + 1111 = 1117@ pins every row
-- (a stuck-at-zero compare reads @1111@).
progByteArrayCompareReal :: WasmProgram
progByteArrayCompareReal = WasmProgram "byteArrayCompareReal" modul (gV modName "main") [] [1117] False
  where
    modName = "ByteCompare"
    a = localIdent "a" 1
    b = localIdent "b" 5
    mainBind =
      gFn modName "main" [] $
        mlet (lB "a" 1) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
          caseInt (xop "writeWord8Array#" [var a, num 0, num 65] [intR]) (lI "w0" 2) $
            [ defAlt [] $
                caseInt (xop "writeWord8Array#" [var a, num 1, num 66] [intR]) (lI "w1" 3) $
                  [ defAlt [] $
                      caseInt (xop "writeWord8Array#" [var a, num 2, num 67] [intR]) (lI "w2" 4) $
                        [ defAlt [] $
                            mlet (lB "b" 5) (thunkOf (xop "newByteArray#" [num 8] [byteArrR])) $
                              caseInt (xop "writeWord8Array#" [var b, num 0, num 65] [intR]) (lI "v0" 6) $
                                [ defAlt [] $
                                    caseInt (xop "writeWord8Array#" [var b, num 1, num 66] [intR]) (lI "v1" 7) $
                                      [ defAlt [] $
                                          caseInt (xop "writeWord8Array#" [var b, num 2, num 68] [intR]) (lI "v2" 8) $
                                            [ defAlt [] $
                                                mlet (lI "e0" 9) (thunkOf (xop "compareByteArrays#" [var a, num 0, var b, num 0, num 2] [intR])) $
                                                  mlet (lI "e1" 10) (thunkOf (xop "compareByteArrays#" [var a, num 0, var b, num 0, num 3] [intR])) $
                                                    mlet (lI "e2" 11) (thunkOf (xop "compareByteArrays#" [var b, num 0, var a, num 0, num 3] [intR])) $
                                                      mlet (lI "e3" 12) (thunkOf (xop "compareByteArrays#" [var a, num 0, var a, num 0, num 0] [intR])) $
                                                        mlet (lI "m1" 13) (thunkOf (iop "*#" [num 7, var (localIdent "e1" 10)])) $
                                                          mlet (lI "m2" 14) (thunkOf (iop "*#" [num 13, var (localIdent "e2" 11)])) $
                                                            mlet (lI "m3" 15) (thunkOf (iop "*#" [num 101, var (localIdent "e3" 12)])) $
                                                              mlet (lI "s1" 16) (thunkOf (iop "+#" [var (localIdent "e0" 9), var (localIdent "m1" 13)])) $
                                                                mlet (lI "s2" 17) (thunkOf (iop "+#" [var (localIdent "s1" 16), var (localIdent "m2" 14)])) $
                                                                  mlet (lI "s3" 18) (thunkOf (iop "+#" [var (localIdent "s2" 17), var (localIdent "m3" 15)])) $
                                                                    iop "+#" [var (localIdent "s3" 18), num 1111]
                                            ]
                                      ]
                                ]
                        ]
                  ]
            ]
    modul = mkModule modName [] [] [fnItem mainBind]
