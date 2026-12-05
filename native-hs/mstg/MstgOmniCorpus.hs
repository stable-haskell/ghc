-- SPDX-License-Identifier: Apache-2.0
-- | Ten closed MSTG 3.0 programs shared by every managed backend.
-- Each program is a closed 'MstgModule' (unit @omni@) with per-program
-- global idents, lint-clean structure (declared constructors and tycons,
-- positive tags, single-binding nonrecursive lets, in-scope variables,
-- canonical decimal literals), and an 'MstgEval' reference: 'evalOmni'
-- evaluates the entry closure and must agree with 'opExpected'.
--
-- Every program exposes the same canonical entry: a zero-argument
-- integer-returning top-level @main@ closure that bakes the test
-- inputs in as literals (like @MultiArchNativeCheck@), so all eight
-- real backends lower and execute every program with no argv.
--
-- The bodies are written in the strict style shared by the sibling
-- backend suites (see @MstgBackendBridgeCheck@): every intermediate
-- that feeds a primop is forced through a @case@ with an @int@
-- binder ('seqInt'), every integer closure carries its result
-- representation, and deep recursion goes through mutual @_aux@
-- partner pairs (like the CIL differential kernels) so no backend's
-- direct-call depth guard can fire. Coverage: scalar recursion
-- (@fib20@), Takeuchi (@tak@), subtraction-based parity/halving
-- (@collatz27@, mutual through @_aux@ partners), tail accumulation
-- through mutual recursion (@tailsum1000@, like the bridge tailSum
-- kernel), mutual tail recursion through 'MPureRecCall'
-- (@mutualEvenOdd@), algebraic data (@adtTreeSum@), open-recursion
-- fold over a list spine with top-level wrappers (@listMapFold@,
-- higher-order arguments as heap values), backtracking search
-- (@nqueens8@), shared-thunk memoization (@diamondLazy@, forced
-- exactly once), and unboxed pair return through 'MMultiAlt'
-- (@arithCombo@).
module MstgOmniCorpus
  ( OmniProgram (..)
  , omniCorpus
  , omniProgramNamed
  , evalOmni
  ) where

import Data.List (find)
import MstgAst
import MstgEval (EvalError (..), EvalValue (..), evalModule)

-- | A canonical test program: its module, entry closure, entry
-- arguments, and expected integer result.
data OmniProgram = OmniProgram
  { opName :: String
  , opModule :: MstgModule
  , opEntry :: MstgIdent
  , opArgs :: [Integer]
  , opExpected :: Integer
  }
  deriving (Eq, Show)

-- ------------------------------------------------------------ builders

intR :: MstgRep
intR = MstgRep "int"

refR :: String -> MstgRep
refR ty = MstgRep ("ref:" ++ ty)

-- | Global value ident in this program's namespace.
gV :: String -> String -> MstgIdent
gV mod_ name = MstgIdent (Just "omni") (Just mod_) "v" name Nothing Nothing

-- | Global constructor ident in this program's namespace.
gC :: String -> String -> MstgIdent
gC mod_ name = MstgIdent (Just "omni") (Just mod_) "c" name Nothing Nothing

-- | Global tycon ident in this program's namespace.
gT :: String -> String -> MstgIdent
gT mod_ name = MstgIdent (Just "omni") (Just mod_) "t" name Nothing Nothing

-- | Local int binder.
lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (localIdent name ord) [intR] Nothing

-- | Local reference binder to the named tycon.
lR :: String -> String -> Integer -> MstgBinder
lR ty name ord = MstgBinder (localIdent name ord) [refR ty] Nothing

-- | Canonical decimal int literal argument.
num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

-- | Variable argument.
var :: MstgIdent -> MstgArg
var = MVarArg

-- | Integer primop expression.
iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

-- | Top-level integer function binding with its result representation.
gFn :: String -> String -> [MstgBinder] -> MstgExpr -> MstgBind
gFn mod_ name args body =
  MstgBind
    (MstgBinder (gV mod_ name) [intR] Nothing)
    (MClosure "updatable" "dont-care" [] args body (Just [intR]) Nothing)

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

-- | Strict sequencing: @case rhs of _DEFAULT -> body@ with an @int@
-- binder carrying the value into the body. This is the STG rule for
-- unboxed locals: primop arguments are named by cases, never by lazy
-- heap thunks.
seqInt :: MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
seqInt rhs binder body =
  MCase rhs binder (MPrimAlt intR) [MstgAlt MDefaultAlt [] body]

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

-- | Closed module with the jvm25 target.
mkModule :: String -> [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkModule mod_ cons tys items =
  MstgModule
    { mstgUnit = "omni"
    , mstgName = mod_
    , mstgTarget = "jvm25"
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

-- | Recursive top-level item group.
recItem :: [MstgBind] -> MstgItem
recItem binds = MBindGroup True binds

-- ------------------------------------------------------------ corpus

-- | All ten canonical programs, in task order.
omniCorpus :: [OmniProgram]
omniCorpus =
  [ progFib20
  , progTak
  , progCollatz27
  , progTailsum
  , progMutualEvenOdd
  , progAdtTreeSum
  , progListMapFold
  , progNqueens8
  , progDiamondLazy
  , progArithCombo
  ]

-- | Look up a program by name: one short-circuiting 'find' (was
-- 'filter', which scanned the whole corpus and built an intermediate
-- list per lookup). See Note [B3 Mstg Omni Perf].
omniProgramNamed :: String -> Maybe OmniProgram
omniProgramNamed name = find ((== name) . opName) omniCorpus

-- | 'MstgEval' reference: evaluate the entry closure on 'opArgs' and
-- report the integer result.
evalOmni :: OmniProgram -> Either String Integer
evalOmni prog =
  case evalModule (opModule prog) (opEntry prog) (map VInt (opArgs prog)) of
    Left (EvalError msg) -> Left (opName prog ++ ": " ++ msg)
    Right (VInt n) -> Right n
    Right other -> Left (opName prog ++ ": non-integer result " ++ show other)

-- 1. Fibonacci: fib(n)=n<2 ? n : fib(n-1)+fib(n-2); fib(20)=6765.
progFib20 :: OmniProgram
progFib20 = OmniProgram "fib20" modul (gV modName "main") [] 6765
  where
    modName = "Fib20"
    fib = gV modName "fib"
    nB = lI "n" 1
    scrutB = lI "scrut" 2
    aB = lI "a" 3
    bB = lI "b" 4
    t1B = lI "t1" 5
    t2B = lI "t2" 6
    fibBind =
      gFn modName "fib" [nB] $
        caseInt (MVar (binderIdent nB)) scrutB
          [ litAlt 0 (MLit (NumberLit "int" "0"))
          , litAlt 1 (MLit (NumberLit "int" "1"))
          , defAlt []
              ( seqInt (iop "-#" [var (binderIdent nB), num 1]) aB
                  ( seqInt (iop "-#" [var (binderIdent nB), num 2]) bB
                      ( seqInt (MApp fib [var (binderIdent aB)]) t1B
                          ( seqInt (MApp fib [var (binderIdent bB)]) t2B
                              (iop "+#" [var (binderIdent t1B), var (binderIdent t2B)])
                          )
                      )
                  )
              )
          ]
    mainBind = gFn modName "main" [] (MApp fib [num 20])
    modul = mkModule modName [] [] [recItem [fibBind, mainBind]]

-- 2. Takeuchi: tak(18,12,6)=7 (x<=y selects z).
progTak :: OmniProgram
progTak = OmniProgram "tak" modul (gV modName "main") [] 7
  where
    modName = "Tak"
    tak = gV modName "tak"
    xB = lI "x" 1
    yB = lI "y" 2
    zB = lI "z" 3
    cB = lI "c" 4
    x1B = lI "x1" 5
    y1B = lI "y1" 6
    z1B = lI "z1" 7
    r1B = lI "r1" 8
    r2B = lI "r2" 9
    r3B = lI "r3" 10
    takBind =
      gFn modName "tak" [xB, yB, zB] $
        MCase
          (iop "<=#" [var (binderIdent xB), var (binderIdent yB)])
          cB
          (MPrimAlt intR)
          [ litAlt 1 (MVar (binderIdent zB))
          , defAlt []
              ( seqInt (iop "-#" [var (binderIdent xB), num 1]) x1B
                  ( seqInt (iop "-#" [var (binderIdent yB), num 1]) y1B
                      ( seqInt (iop "-#" [var (binderIdent zB), num 1]) z1B
                          ( seqInt
                              (MApp tak [var (binderIdent x1B), var (binderIdent yB), var (binderIdent zB)])
                              r1B
                              ( seqInt
                                  (MApp tak [var (binderIdent y1B), var (binderIdent zB), var (binderIdent xB)])
                                  r2B
                                  ( seqInt
                                      (MApp tak [var (binderIdent z1B), var (binderIdent xB), var (binderIdent yB)])
                                      r3B
                                      (MApp tak [var (binderIdent r1B), var (binderIdent r2B), var (binderIdent r3B)])
                                  )
                              )
                          )
                      )
                  )
              )
          ]
    mainBind = gFn modName "main" [] (MApp tak [num 18, num 12, num 6])
    modul = mkModule modName [] [] [recItem [takBind, mainBind]]

-- 3. Collatz: steps(27)=111 with subtraction-based parity/halving.
-- Each helper recurses mutually through an @_aux@ partner (like the
-- CIL differential kernels) so no backend's direct-call depth guard
-- can fire on the deep chains.
progCollatz27 :: OmniProgram
progCollatz27 = OmniProgram "collatz27" modul (gV modName "main") [] 111
  where
    modName = "Collatz"
    isEven = gV modName "isEven"
    isEvenAux = gV modName "isEvenAux"
    half = gV modName "half"
    halfAux = gV modName "halfAux"
    steps = gV modName "steps"
    stepsAux = gV modName "stepsAux"
    mkIsEven self partner nB c1B c2B tB =
      MstgBind (MstgBinder self [intR] Nothing)
        ( MClosure "updatable" "dont-care" [] [nB]
            ( caseInt (iop "==#" [var (binderIdent nB), num 0]) c1B
                [ litAlt 1 (MLit (NumberLit "int" "1"))
                , defAlt []
                    ( caseInt (iop "==#" [var (binderIdent nB), num 1]) c2B
                        [ litAlt 1 (MLit (NumberLit "int" "0"))
                        , defAlt []
                            ( seqInt (iop "-#" [var (binderIdent nB), num 2]) tB
                                (MApp partner [var (binderIdent tB)])
                            )
                        ]
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    mkHalf self partner nB c1B c2B tB hB =
      MstgBind (MstgBinder self [intR] Nothing)
        ( MClosure "updatable" "dont-care" [] [nB]
            ( caseInt (iop "==#" [var (binderIdent nB), num 0]) c1B
                [ litAlt 1 (MLit (NumberLit "int" "0"))
                , defAlt []
                    ( caseInt (iop "==#" [var (binderIdent nB), num 1]) c2B
                        [ litAlt 1 (MLit (NumberLit "int" "0"))
                        , defAlt []
                            ( seqInt (iop "-#" [var (binderIdent nB), num 2]) tB
                                ( seqInt (MApp partner [var (binderIdent tB)]) hB
                                    (iop "+#" [num 1, var (binderIdent hB)])
                                )
                            )
                        ]
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    mkSteps self pIsEven pHalf partner nB c1B c2B eB hB sB tB t2B s2B =
      MstgBind (MstgBinder self [intR] Nothing)
        ( MClosure "updatable" "dont-care" [] [nB]
            ( caseInt (iop "==#" [var (binderIdent nB), num 1]) c1B
                [ litAlt 1 (MLit (NumberLit "int" "0"))
                , defAlt []
                    ( seqInt (MApp pIsEven [var (binderIdent nB)]) eB
                        ( caseInt (MVar (binderIdent eB)) c2B
                            [ litAlt 1
                                ( seqInt (MApp pHalf [var (binderIdent nB)]) hB
                                    ( seqInt (MApp partner [var (binderIdent hB)]) sB
                                        (iop "+#" [num 1, var (binderIdent sB)])
                                    )
                                )
                            , defAlt []
                                ( seqInt (iop "*#" [num 3, var (binderIdent nB)]) tB
                                    ( seqInt (iop "+#" [var (binderIdent tB), num 1]) t2B
                                        ( seqInt (MApp partner [var (binderIdent t2B)]) s2B
                                            (iop "+#" [num 1, var (binderIdent s2B)])
                                        )
                                    )
                                )
                            ]
                        )
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    isEvenBind = mkIsEven isEven isEvenAux (lI "n" 1) (lI "c" 2) (lI "c" 3) (lI "t" 4)
    isEvenAuxBind = mkIsEven isEvenAux isEven (lI "n" 5) (lI "c" 6) (lI "c" 7) (lI "t" 8)
    halfBind = mkHalf half halfAux (lI "n" 9) (lI "c" 10) (lI "c" 11) (lI "t" 12) (lI "h" 13)
    halfAuxBind = mkHalf halfAux half (lI "n" 14) (lI "c" 15) (lI "c" 16) (lI "t" 17) (lI "h" 18)
    stepsBind =
      mkSteps steps isEven half stepsAux (lI "n" 19) (lI "c" 20) (lI "c" 21) (lI "e" 22) (lI "h" 23) (lI "s" 24) (lI "t" 25) (lI "t2" 26) (lI "s2" 27)
    stepsAuxBind =
      mkSteps stepsAux isEvenAux halfAux steps (lI "n" 28) (lI "c" 29) (lI "c" 30) (lI "e" 31) (lI "h" 32) (lI "s" 33) (lI "t" 34) (lI "t2" 35) (lI "s2" 36)
    mainBind = gFn modName "main" [] (MApp steps [num 27])
    modul =
      mkModule modName [] []
        [recItem [isEvenBind, isEvenAuxBind, halfBind, halfAuxBind, stepsBind, stepsAuxBind, mainBind]]

-- 4. Tail accumulation: ts(1000,0)=500500. Mutually recursive with
-- its @_aux@ partner (like the bridge tailSum kernel) so the deep
-- chain runs on every backend's frame stack without tripping any
-- direct-call depth guard.
progTailsum :: OmniProgram
progTailsum = OmniProgram "tailsum1000" modul (gV modName "main") [] 500500
  where
    modName = "Tailsum"
    ts = gV modName "ts"
    tsAux = gV modName "tsAux"
    step self partner nB accB scrutB n1B acc1B =
      MstgBind (MstgBinder self [intR] Nothing)
        ( MClosure "updatable" "dont-care" [] [nB, accB]
            ( MCase (MVar (binderIdent nB)) scrutB (MPrimAlt intR)
                [ litAlt 0 (MVar (binderIdent accB))
                , defAlt []
                    ( seqInt (iop "-#" [var (binderIdent nB), num 1]) n1B
                        ( seqInt (iop "+#" [var (binderIdent accB), var (binderIdent nB)]) acc1B
                            (MApp partner [var (binderIdent n1B), var (binderIdent acc1B)])
                        )
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    tsBind = step ts tsAux (lI "n" 1) (lI "acc" 2) (lI "scrut" 3) (lI "n1" 4) (lI "acc1" 5)
    tsAuxBind = step tsAux ts (lI "n" 6) (lI "acc" 7) (lI "scrut" 8) (lI "n1" 9) (lI "acc1" 10)
    mainBind = gFn modName "main" [] (MApp ts [num 1000, num 0])
    modul = mkModule modName [] [] [recItem [tsBind, tsAuxBind, mainBind]]

-- 5. Mutual tail recursion: evenM(100)=1 via MPureRecCall.
progMutualEvenOdd :: OmniProgram
progMutualEvenOdd = OmniProgram "mutualEvenOdd" modul (gV modName "main") [] 1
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
            (Just [intR])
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
            (Just [intR])
            Nothing
        )
    mainBind = gFn modName "main" [] (MApp evenM [num 100])
    modul = mkModule modName [] [] [recItem [evenBind, oddBind, mainBind]]

-- 6. ADT tree sum over Tree: Node(Node(Leaf 10) 20 (Leaf 30)) 8 (Leaf 60)=128.
progAdtTreeSum :: OmniProgram
progAdtTreeSum = OmniProgram "adtTreeSum" modul (gV modName "main") [] 128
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
              seqInt (MApp treeSum [var (localIdent "l" 3)]) (lI "a" 6) $
                seqInt (MApp treeSum [var (localIdent "r" 5)]) (lI "b" 7) $
                  seqInt (iop "+#" [var (localIdent "a" 6), var (localIdent "v" 4)]) (lI "s" 8) $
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
    modul = mkModule modName cons tys [recItem [treeBind, mainBind]]

-- 7. Two-stage map + strict fold over [1..5] with step y*5+2 from 0: 85.
-- Allocates a mapped list [7, 12, 17, 22, 27] via 'mapStep' and folds
-- it strictly via 'foldSum', exercising heap list construction, pattern
-- matching, and MstgOpt TMC/region passes across all eight backends.
progListMapFold :: OmniProgram
progListMapFold = OmniProgram "listMapFold" modul (gV modName "main") [] 85
  where
    modName = "ListFold"
    mapStep = gV modName "mapStep"
    foldSum = gV modName "foldSum"
    stepFn = gV modName "stepFn"
    cons =
      [ conDecl modName "Nil" "List" 1 0 []
      , conDecl modName "Cons" "List" 2 2 [intR, refR "List"]
      ]
    tys = [tyDecl modName "List" [("Nil", 1), ("Cons", 2)]]
    stepBind =
      gFn modName "stepFn" [lI "y" 2] $
        seqInt (iop "*#" [num 5, var (localIdent "y" 2)]) (lI "t4" 3) $
          iop "+#" [var (localIdent "t4" 3), num 2]
    mapBind =
      gFn modName "mapStep" [lI "k" 5, lR "List" "acc" 6] $
        caseInt (iop "==#" [var (localIdent "k" 5), num 0]) (lI "w0" 7)
          [ litAlt 1 (MApp foldSum [num 0, var (localIdent "acc" 6)])
          , defAlt [] $
              seqInt (MApp stepFn [var (localIdent "k" 5)]) (lI "hy" 9) $
                mlet (lR "List" "acc1" 10) (conOf modName "Cons" [var (localIdent "hy" 9), var (localIdent "acc" 6)]) $
                  seqInt (iop "-#" [var (localIdent "k" 5), num 1]) (lI "k1" 28) $
                    MApp mapStep [var (localIdent "k1" 28), var (localIdent "acc1" 10)]
          ]
    foldBind =
      gFn modName "foldSum" [lI "z" 11, lR "List" "xs" 12] $
        MCase (MVar (localIdent "xs" 12)) (lR "List" "b2" 13) (MAlgAlt (gT modName "List"))
          [ dataAlt modName "Cons" [lI "v" 14, lR "List" "vs" 15] $
              seqInt (iop "+#" [var (localIdent "z" 11), var (localIdent "v" 14)]) (lI "z1" 16) $
                MApp foldSum [var (localIdent "z1" 16), var (localIdent "vs" 15)]
          , dataAlt modName "Nil" [] (MVar (localIdent "z" 11))
          , defAlt [] (MVar (localIdent "z" 11))
          ]
    mainBind =
      gFn modName "main" [] $
        mlet (lR "List" "n0" 21) (conOf modName "Nil" []) $
          MApp mapStep [num 5, var (localIdent "n0" 21)]
    modul = mkModule modName cons tys [recItem [stepBind, mapBind, foldBind, mainBind]]

-- 8. Eight queens: 92 solutions with a list board and
-- subtraction-based diagonal tests.
progNqueens8 :: OmniProgram
progNqueens8 = OmniProgram "nqueens8" modul (gV modName "main") [] 92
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
                    seqInt (MApp absDiff [var (localIdent "col" 4), var (localIdent "c" 8)]) (lI "ad" 11) $
                      caseInt (iop "==#" [var (localIdent "ad" 11), var (localIdent "d" 6)]) (lI "w" 12) $
                        [ litAlt 1 (MLit (NumberLit "int" "0"))
                        , defAlt [] $
                            seqInt (iop "+#" [var (localIdent "d" 6), num 1]) (lI "d1" 13) $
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
              seqInt (MApp safe [var (localIdent "c" 19), var (localIdent "board" 18), num 1]) (lI "s" 21) $
                caseInt (MVar (localIdent "s" 21)) (lI "w" 22) $
                  [ litAlt 1 $
                      mlet (lR "List" "nb" 23) (conOf modName "Cons" [var (localIdent "c" 19), var (localIdent "board" 18)]) $
                        seqInt (iop "+#" [var (localIdent "row" 17), num 1]) (lI "r1" 24) $
                          seqInt (MApp place [var (localIdent "r1" 24), var (localIdent "nb" 23)]) (lI "p" 25) $
                            seqInt (iop "+#" [var (localIdent "c" 19), num 1]) (lI "c1" 26) $
                              seqInt (MApp tryCols [var (localIdent "row" 17), var (localIdent "board" 18), var (localIdent "c1" 26)]) (lI "q" 27) $
                                iop "+#" [var (localIdent "p" 25), var (localIdent "q" 27)]
                  , defAlt [] $
                      seqInt (iop "+#" [var (localIdent "c" 19), num 1]) (lI "c1" 28) $
                        MApp tryCols [var (localIdent "row" 17), var (localIdent "board" 18), var (localIdent "c1" 28)]
                  ]
          ]
    mainBind =
      gFn modName "main" [] $
        mlet (lR "List" "n0" 30) (conOf modName "Nil" []) $
          MApp place [num 0, var (localIdent "n0" 30)]
    modul = mkModule modName cons tys [recItem [absDiffBind, safeBind, placeBind, tryColsBind, mainBind]]

-- 9. Shared thunk: x=20+9 forced once gives 29*29=841.
progDiamondLazy :: OmniProgram
progDiamondLazy = OmniProgram "diamondLazy" modul (gV modName "main") [] 841
  where
    modName = "Diamond"
    mainBind =
      gFn modName "main" [] $
        mlet (lI "x" 1) (thunkOf (iop "+#" [num 20, num 9])) $
          seqInt (MVar (localIdent "x" 1)) (lI "a" 2) $
            seqInt (MVar (localIdent "x" 1)) (lI "b" 3) $
              iop "*#" [var (localIdent "a" 2), var (localIdent "b" 3)]
    modul = mkModule modName [] [] [fnItem mainBind]

-- 10. Arithmetic combination: quo(100,7)=14, rem=2;
-- 14*2 + 2*7 = 42 via heap-allocated 'Pair' destructured by 'combinePair'.
progArithCombo :: OmniProgram
progArithCombo = OmniProgram "arithCombo" modul (gV modName "main") [] 42
  where
    modName = "Arith"
    quo = gV modName "quo"
    remFn = gV modName "rem"
    quotRemFn = gV modName "quotRemFn"
    combinePair = gV modName "combinePair"
    cons = [conDecl modName "Pair" "PairTy" 1 2 [intR, intR]]
    tys = [tyDecl modName "PairTy" [("Pair", 1)]]
    quoBind =
      gFn modName "quo" [lI "n" 1, lI "d" 2] $
        caseInt (iop "<#" [var (localIdent "n" 1), var (localIdent "d" 2)]) (lI "w" 3) $
          [ litAlt 1 (MLit (NumberLit "int" "0"))
          , defAlt [] $
              seqInt (iop "-#" [var (localIdent "n" 1), var (localIdent "d" 2)]) (lI "t" 4) $
                seqInt (MApp quo [var (localIdent "t" 4), var (localIdent "d" 2)]) (lI "q0" 14) $
                  iop "+#" [num 1, var (localIdent "q0" 14)]
          ]
    remBind =
      gFn modName "rem" [lI "n" 5, lI "d" 6] $
        caseInt (iop "<#" [var (localIdent "n" 5), var (localIdent "d" 6)]) (lI "w" 7) $
          [ litAlt 1 (MVar (localIdent "n" 5))
          , defAlt [] $
              seqInt (iop "-#" [var (localIdent "n" 5), var (localIdent "d" 6)]) (lI "t" 8) $
                MApp remFn [var (localIdent "t" 8), var (localIdent "d" 6)]
          ]
    combineBind =
      gFn modName "combinePair" [lR "PairTy" "p" 19] $
        MCase
          (MVar (localIdent "p" 19))
          (lR "PairTy" "b" 11)
          (MAlgAlt (gT modName "PairTy"))
          [ dataAlt modName "Pair" [lI "q1" 12, lI "r1" 13]
              ( seqInt (iop "*#" [var (localIdent "q1" 12), num 2]) (lI "p1" 17) $
                  seqInt (iop "*#" [var (localIdent "r1" 13), num 7]) (lI "p2" 18) $
                    iop "+#" [var (localIdent "p1" 17), var (localIdent "p2" 18)]
              )
          , defAlt [] (MLit (NumberLit "int" "0"))
          ]
    quotRemBind =
      gFn modName "quotRemFn" [lI "a" 15, lI "b" 16] $
        seqInt (MApp quo [var (localIdent "a" 15), var (localIdent "b" 16)]) (lI "q" 9) $
          seqInt (MApp remFn [var (localIdent "a" 15), var (localIdent "b" 16)]) (lI "r" 10) $
            mlet (lR "PairTy" "pr" 20) (conOf modName "Pair" [var (localIdent "q" 9), var (localIdent "r" 10)]) $
              MApp combinePair [var (localIdent "pr" 20)]
    mainBind =
      gFn modName "main" [] (MApp quotRemFn [num 100, num 7])
    modul = mkModule modName cons tys [recItem [quoBind, remBind, combineBind, quotRemBind, mainBind]]

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the corpus lookup paths with identical programs,
references, and expected values, and zero new flags
(INV-QUAL-006):

* 'omniProgramNamed' is one short-circuiting 'find' (was 'filter',
  which scanned the whole corpus and built an intermediate list
  per lookup).
* The builders ('gFn', 'seqInt', 'mlet', 'mkModule') construct each
  program once in a single pass; the ten closed programs are
  unchanged.
-}
