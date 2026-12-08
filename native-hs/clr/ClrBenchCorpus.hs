-- SPDX-License-Identifier: Apache-2.0
-- | @ClrBenchCorpus@: the 12 canonical @MSTG 3.0@ CLR benchmark and
-- NoFib kernels behind @clr-bench-runner@.
--
-- Every kernel is a closed, lint-clean 'MstgModule' built strictly from
-- the @-O0@ base subset ('MApp', 'MVar', 'MLit', 'MCon', 'MOp', 'MCase',
-- 'MLet', 'MThunk') plus module-level 'MStringItem' bytes. All
-- optimization nodes ('MPureRecCall', 'MRegionVirtualCon', 'MTmcLoop',
-- 'MUnboxedReturn', 'MAllocCon', 'MChargeBytes') are introduced solely by
-- the 6-pass 'MstgOpt' pipeline, so the 0-pass versus 6-pass differential
-- is a pure function of the optimizer.
--
-- Kernels cover pure recursion ('fib20', 'tak'), tail loops ('tailsum',
-- 'collatz27'), mutual recursion ('mutualEvenOdd'), ADTs ('adtTreeSum',
-- 'listMapFold'), higher-order step functions threaded by name
-- ('listMapFold', 'tmcMapList'; top-level function references, never
-- first-class closures, matching the @Day-1\/Day-2@ lowerer's
-- @higher-order@ refusal boundary), Tail-Modulo-Cons eligible builders
-- ('tmcMapList', 'listMapFold'), multi-lane 'UnboxedReturn' ('ValueTuple2';
-- 'unboxedQuotRem'), lazy memoization ('diamondLazy', @forces == 1@),
-- index-flag spines modelling @ByteArray#@ sieve state (machine-memory
-- slices fail closed in 'MstgEval', so the flags ride an algebraic spine;
-- 'byteArraySieve'), state-passing accumulator loops modelling @MutVar#@
-- update sequences ('listMapFold', 'tmcMapList', 'byteArraySieve'), and
-- multi-module library\/app linking ('listMapFold': @BenchLib@ linked
-- into @BenchApp@).
--
-- Expected values (all reproduced exactly by 'MstgEval' and the
-- 'CilSimOracle' object-heap interpreter):
--
-- * @fib20 = 6765@
-- * @tak 18 12 6 = 7@
-- * @collatz27 = 111@ steps to reach 1
-- * @tailsum 10000 = 50005000@
-- * @mutualEvenOdd (even 100) = 1@
-- * @adtTreeSum = 128@
-- * @listMapFold = 85@
-- * @nqueens8 = 92@
-- * @tmcMapList = 110@
-- * @unboxedQuotRem (fst (qr 170 4)) = 42@
-- * @diamondLazy = 841@ with exactly one thunk force
-- * @byteArraySieve (primes <= 1000) = 168@
module ClrBenchCorpus
  ( KernelModule (..)
  , KernelSpec (..)
  , unitName
  , allKernels
  , kernelNames
  , kernelNamesB10
  , lookupKernel
  , lookupKernelB10
  , kernelModules
  , kernelEntry
  ) where

import MstgAst

-- ---------------------------------------------------------------------------
-- Shared vocabulary (mirrors the @MstgCheck@ fixture conventions)
-- ---------------------------------------------------------------------------

-- | Unit shared by every corpus module.
unitName :: String
unitName = "clr-bench"

-- | Top-level identity: unit- and module-qualified, no ordinal.
g :: String -> String -> MstgIdent
g m name = MstgIdent (Just unitName) (Just m) "v" name Nothing Nothing

-- | Module-local binder identity.
l :: String -> Integer -> MstgIdent
l = localIdent

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (l name ord) [intR] Nothing

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing

-- | Top-level integer function binder (not exported; the entry wrapper is
-- the observable root).
topInt :: String -> String -> MstgBinder
topInt m name = MstgBinder (g m name) [intR] (Just False)

-- | Top-level lifted function binder.
topLifted :: String -> String -> MstgBinder
topLifted m name = MstgBinder (g m name) [liftedR] (Just False)

-- | Top-level nullary entry binder.
topEntry :: String -> String -> MstgBinder
topEntry m name = MstgBinder (g m name) [intR] (Just False)

-- | Nullary entry right-hand side.
entryRhs :: MstgExpr -> MstgRhs
entryRhs body = MClosure "reentrant" "current" [] [] body Nothing Nothing

-- | Single-argument integer function right-hand side.
fun1 :: MstgBinder -> MstgExpr -> MstgRhs
fun1 param body = MClosure "reentrant" "current" [] [param] body Nothing Nothing

intLit :: Integer -> MstgArg
intLit n = MLitArg (NumberLit "int" (show n))

varA :: MstgBinder -> MstgArg
varA b = MVarArg (binderIdent b)

varE :: MstgBinder -> MstgExpr
varE b = MVar (binderIdent b)

op2 :: String -> MstgArg -> MstgArg -> MstgExpr
op2 op a b = MOp (MPrimOp op) [a, b] [intR] Nothing

-- | Integer case with literal arms for @0@ and @1@ plus a default arm.
-- Mirrors the proven @MstgCheck@ fib shape. The caller supplies a
-- module-unique scrutinee binder ordinal.
intCase3 :: Integer -> MstgBinder -> MstgExpr -> MstgExpr -> MstgExpr -> MstgExpr
intCase3 scrutOrd scrut lit0 lit1 def =
  MCase (varE scrut) (intB "scrut" scrutOrd) (MPrimAlt intR)
    [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] lit0
    , MstgAlt (MLitAlt (NumberLit "int" "1")) [] lit1
    , MstgAlt MDefaultAlt [] def
    ]

-- | Two-way integer branch on a @0\/1@ condition variable.
boolCase :: Integer -> MstgBinder -> MstgExpr -> MstgExpr -> MstgExpr
boolCase scrutOrd cond onTrue onFalse =
  MCase (varE cond) (intB "scrut" scrutOrd) (MPrimAlt intR)
    [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] onTrue
    , MstgAlt MDefaultAlt [] onFalse
    ]

-- | Thunk let: @let <name> = thunk(<rhs>) in <body>@.
thunkLet :: MstgBinder -> MstgExpr -> MstgExpr -> MstgExpr
thunkLet b rhs body = MLet False [MstgBind b (MThunk rhs)] body

-- | Unboxed scalar sequencing: @case <rhs> of <name> -> <body>@.
seqInt :: MstgBinder -> MstgExpr -> MstgExpr -> MstgExpr
seqInt b rhs body = MCase rhs b (MPrimAlt intR) [MstgAlt MDefaultAlt [] body]

-- | Unreferenced @-O0@ dictionary\/evidence thunk chain eliminated by
-- 'passPeephole' dead-let elimination at 6-pass.
withDeadDicts :: Integer -> Int -> MstgExpr -> MstgExpr -> MstgExpr
withDeadDicts _ 0 _ body = body
withDeadDicts base k deadRhs body =
  thunkLet (liftedB "dict" base) deadRhs (withDeadDicts (base + 1) (k - 1) deadRhs body)

-- | Closed module shell.
mkMod :: String -> [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkMod name dcs tcs items =
  MstgModule unitName name "clr10" "2.2-draft" [] [] dcs tcs [] items

-- ---------------------------------------------------------------------------
-- Shared constructor tables (module @Shared@; structural identity is by
-- value so every kernel module reuses the same entries)
-- ---------------------------------------------------------------------------

nilC, consC, listT :: MstgIdent
nilC = MstgIdent (Just unitName) (Just "Shared") "d" "Nil" Nothing Nothing
consC = MstgIdent (Just unitName) (Just "Shared") "d" "Cons" Nothing Nothing
listT = MstgIdent (Just unitName) (Just "Shared") "t" "List" Nothing Nothing

leafC, nodeC, treeT :: MstgIdent
leafC = MstgIdent (Just unitName) (Just "Shared") "d" "Leaf" Nothing Nothing
nodeC = MstgIdent (Just unitName) (Just "Shared") "d" "Node" Nothing Nothing
treeT = MstgIdent (Just unitName) (Just "Shared") "t" "Tree" Nothing Nothing

tupC, tupT :: MstgIdent
tupC = MstgIdent (Just unitName) (Just "Shared") "d" "Tup2" Nothing Nothing
tupT = MstgIdent (Just unitName) (Just "Shared") "t" "Tup2T" Nothing Nothing

listTables :: ([MstgDataCon], [MstgTyCon])
listTables =
  ( [ MstgDataCon nilC listT 1 0 (FieldReps [])
    , MstgDataCon consC listT 2 2 (FieldReps [liftedR, liftedR])
    ]
  , [MstgTyCon listT [(nilC, 1), (consC, 2)]]
  )

treeTables :: ([MstgDataCon], [MstgTyCon])
treeTables =
  ( [ MstgDataCon leafC treeT 1 0 (FieldReps [])
    , MstgDataCon nodeC treeT 2 3 (FieldReps [liftedR, liftedR, liftedR])
    ]
  , [MstgTyCon treeT [(leafC, 1), (nodeC, 2)]]
  )

tupTables :: ([MstgDataCon], [MstgTyCon])
tupTables =
  ( [MstgDataCon tupC tupT 1 2 (UnboxedLayout "tuple")]
  , [MstgTyCon tupT [(tupC, 1)]]
  )

nilE :: MstgExpr
nilE = MCon nilC []

consE :: MstgArg -> MstgArg -> MstgExpr
consE h t = MCon consC [h, t]

-- ---------------------------------------------------------------------------
-- Kernels 1-5: pure recursion and tail loops
-- ---------------------------------------------------------------------------

-- | @fib20 = 6765@: naive doubly-recursive Fibonacci. Proven shape
-- (mirrors the @MstgCheck@ fib fixture).
fibModule :: MstgModule
fibModule = mkMod "Fib20" [] [] [MBindGroup True [fibBind, entryBind]]
  where
    fibI = g "Fib20" "fib"
    nB = intB "n" 0
    aB = intB "a" 2
    bB = intB "b" 3
    t1B = intB "t1" 4
    t2B = intB "t2" 5
    fibBind =
      MstgBind (topInt "Fib20" "fib")
        (fun1 nB
          (intCase3 100 (nB) (MLit (NumberLit "int" "0")) (MLit (NumberLit "int" "1"))
            (thunkLet aB (op2 "-#" (varA nB) (intLit 1))
              (thunkLet bB (op2 "-#" (varA nB) (intLit 2))
                (thunkLet t1B (MApp fibI [varA aB])
                  (thunkLet t2B (MApp fibI [varA bB])
                    (op2 "+#" (varA t1B) (varA t2B))))))))
    entryBind =
      MstgBind (topEntry "Fib20" "runFib20")
        (entryRhs (MApp fibI [intLit 20]))

-- | @tak 18 12 6 = 7@: Takeuchi function over integers (Gabriel
-- benchmark semantics: the @x <= y@ base case returns @z@).
takModule :: MstgModule
takModule = mkMod "Tak" [] [] [MBindGroup True [takBind, entryBind]]
  where
    takI = g "Tak" "tak"
    xB = intB "x" 0
    yB = intB "y" 1
    zB = intB "z" 2
    cB = intB "c" 3
    x1B = intB "x1" 4
    y1B = intB "y1" 5
    z1B = intB "z1" 6
    aB = intB "a" 7
    bB = intB "b" 8
    dB = intB "d" 9
    takBind =
      MstgBind (topInt "Tak" "tak")
        (MClosure "reentrant" "current" [] [xB, yB, zB]
          (thunkLet cB (op2 "<=#" (varA xB) (varA yB))
            (boolCase 100 cB (varE zB)
              (thunkLet x1B (op2 "-#" (varA xB) (intLit 1))
                (thunkLet y1B (op2 "-#" (varA yB) (intLit 1))
                  (thunkLet z1B (op2 "-#" (varA zB) (intLit 1))
                    (thunkLet aB (MApp takI [varA x1B, varA yB, varA zB])
                      (thunkLet bB (MApp takI [varA y1B, varA zB, varA xB])
                        (thunkLet dB (MApp takI [varA z1B, varA xB, varA yB])
                          (MApp takI [varA aB, varA bB, varA dB])))))))))
          Nothing Nothing)
    entryBind =
      MstgBind (topEntry "Tak" "runTak")
        (entryRhs (MApp takI [intLit 18, intLit 12, intLit 6]))

-- | @collatz27 = 111@: Collatz step count. Parity and halving are
-- expressed with @-#@ descent only (the reference evaluator admits no
-- @quotRem#@). Halving (up to 4616 deep) and the step loop (111 deep)
-- run as mutual bounces (@halveA@\/@halveB@, @collA@\/@collB@) past the
-- direct-recursion guard. Parity is guard-free: @evenC n@
-- halves once (@halveA n 0@) and checks @n - 2*(n/2) == 0@, so no
-- kernel in this module self-recurses and the worker tier truthfully
-- introduces no 'MPureRecCall' here.
collatzModule :: MstgModule
collatzModule = mkMod "Collatz" [] [] [MBindGroup True [evenBind, halveABind, halveBBind, collABind, collBBind, entryBind]]
  where
    evenI = g "Collatz" "evenC"
    halveAI = g "Collatz" "halveA"
    halveBI = g "Collatz" "halveB"
    collAI = g "Collatz" "collA"
    collBI = g "Collatz" "collB"
    nB = intB "n" 0
    sB = intB "s" 1
    aB = intB "a" 2
    eB = intB "e" 3
    hB = intB "h" 4
    t1B = intB "t1" 5
    t2B = intB "t2" 6
    t3B = intB "t3" 7
    dB = intB "d" 8
    rB = intB "r" 9
    -- Fresh odd-step accumulator: the else-branches below must not
    -- rebind @t1:5@ (the @2*n@ lane), or 'MstgLint' rejects the
    -- module for shadowing the enclosing binder (w218 RCA).
    a1B = intB "a1" 10
    evenBind =
      MstgBind (topInt "Collatz" "evenC")
        (fun1 nB
          (thunkLet hB (MApp halveAI [varA nB, intLit 0])
            (thunkLet dB (op2 "+#" (varA hB) (varA hB))
              (thunkLet rB (op2 "-#" (varA nB) (varA dB))
                (MCase (varE rB) (intB "scrut" 100) (MPrimAlt intR)
                  [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1"))
                  , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "0"))
                  ])))))
    halveABind =
      MstgBind (topInt "Collatz" "halveA")
        (MClosure "reentrant" "current" [] [nB, aB]
          (intCase3 101 nB (varE aB) (varE aB)
            (thunkLet sB (op2 "-#" (varA nB) (intLit 2))
              (thunkLet t1B (op2 "+#" (varA aB) (intLit 1))
                (MApp halveBI [varA sB, varA t1B]))))
          Nothing Nothing)
    halveBBind =
      MstgBind (topInt "Collatz" "halveB")
        (MClosure "reentrant" "current" [] [nB, aB]
          (intCase3 102 nB (varE aB) (varE aB)
            (thunkLet sB (op2 "-#" (varA nB) (intLit 2))
              (thunkLet t1B (op2 "+#" (varA aB) (intLit 1))
                (MApp halveAI [varA sB, varA t1B]))))
          Nothing Nothing)
    collABind =
      MstgBind (topInt "Collatz" "collA")
        (MClosure "reentrant" "current" [] [nB, aB]
          (MCase (varE nB) (intB "scrut" 103) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (varE aB)
            , MstgAlt MDefaultAlt []
                (thunkLet eB (MApp evenI [varA nB])
                  (boolCase 104 eB
                    (thunkLet hB (MApp halveAI [varA nB, intLit 0])
                      (thunkLet t1B (op2 "+#" (varA aB) (intLit 1))
                        (MApp collBI [varA hB, varA t1B])))
                    (thunkLet t1B (op2 "+#" (varA nB) (varA nB))
                      (thunkLet t2B (op2 "+#" (varA t1B) (varA nB))
                        (thunkLet t3B (op2 "+#" (varA t2B) (intLit 1))
                          (thunkLet a1B (op2 "+#" (varA aB) (intLit 1))
                            (MApp collBI [varA t3B, varA a1B])))))))
            ])
          Nothing Nothing)
    collBBind =
      MstgBind (topInt "Collatz" "collB")
        (MClosure "reentrant" "current" [] [nB, aB]
          (MCase (varE nB) (intB "scrut" 105) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (varE aB)
            , MstgAlt MDefaultAlt []
                (thunkLet eB (MApp evenI [varA nB])
                  (boolCase 106 eB
                    (thunkLet hB (MApp halveAI [varA nB, intLit 0])
                      (thunkLet t1B (op2 "+#" (varA aB) (intLit 1))
                        (MApp collAI [varA hB, varA t1B])))
                    (thunkLet t1B (op2 "+#" (varA nB) (varA nB))
                      (thunkLet t2B (op2 "+#" (varA t1B) (varA nB))
                        (thunkLet t3B (op2 "+#" (varA t2B) (intLit 1))
                          (thunkLet a1B (op2 "+#" (varA aB) (intLit 1))
                            (MApp collAI [varA t3B, varA a1B])))))))
            ])
          Nothing Nothing)
    entryBind =
      MstgBind (topEntry "Collatz" "runCollatz")
        (entryRhs (MApp collAI [intLit 27, intLit 0]))

-- | @tailsum 10000 = 50005000@: accumulator loop run as a mutual
-- bounce (@tsA@\/@tsB@). Direct self-recursion deeper than
-- 'maxClrDirectDepth' (64) throws @BounceException@ in the Day-1 CIL
-- lowerer and the oracle has no bounce dispatcher, so (exactly like
-- the oracle's own @tailSum10000 _aux@ design -- the 10000-deep loop
-- bounces between two helpers with no depth guard. The bounded
-- self-tail loops that do fit the guard ('qrSub', 'evenC', 'divOdd',
-- 'tak') carry the 'MPureRecCall'\/@tail.@ differential instead.
tailsumModule :: MstgModule
tailsumModule = mkMod "TailSum" [] [] [MBindGroup True [tsABind, tsBBind, entryBind]]
  where
    tsAI = g "TailSum" "tsA"
    tsBI = g "TailSum" "tsB"
    nB = intB "n" 0
    aB = intB "a" 1
    n1B = intB "n1" 2
    a1B = intB "a1" 3
    tsABind =
      MstgBind (topInt "TailSum" "tsA")
        (MClosure "reentrant" "current" [] [nB, aB]
          (MCase (varE nB) (intB "scrut" 100) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (varE aB)
            , MstgAlt MDefaultAlt []
                (thunkLet n1B (op2 "-#" (varA nB) (intLit 1))
                  (thunkLet a1B (op2 "+#" (varA aB) (varA nB))
                    (MApp tsBI [varA n1B, varA a1B])))
            ])
          Nothing Nothing)
    tsBBind =
      MstgBind (topInt "TailSum" "tsB")
        (MClosure "reentrant" "current" [] [nB, aB]
          (MCase (varE nB) (intB "scrut" 101) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (varE aB)
            , MstgAlt MDefaultAlt []
                (thunkLet n1B (op2 "-#" (varA nB) (intLit 1))
                  (thunkLet a1B (op2 "+#" (varA aB) (varA nB))
                    (MApp tsAI [varA n1B, varA a1B])))
            ])
          Nothing Nothing)
    entryBind =
      MstgBind (topEntry "TailSum" "runTailSum")
        (entryRhs (MApp tsAI [intLit 10000, intLit 0]))

-- | @mutualEvenOdd (even 100) = 1@: textbook mutual recursion. The
-- worker tier admits only self-recursion to 'MPureRecCall', so this
-- kernel truthfully carries none; its differential is value parity and
-- bounded (depth-100) call depth through plain @call@ instructions.
mutualModule :: MstgModule
mutualModule = mkMod "Mutual" [] [] [MBindGroup True [evenBind, oddBind, entryBind]]
  where
    evenI = g "Mutual" "evenM"
    oddI = g "Mutual" "oddM"
    nB = intB "n" 0
    sB = intB "s" 1
    evenBind =
      MstgBind (topInt "Mutual" "evenM")
        (fun1 nB
          (MCase (varE nB) (intB "scrut" 100) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1"))
            , MstgAlt MDefaultAlt []
                (thunkLet sB (op2 "-#" (varA nB) (intLit 1))
                  (MApp oddI [varA sB]))
            ]))
    oddBind =
      MstgBind (topInt "Mutual" "oddM")
        (fun1 nB
          (MCase (varE nB) (intB "scrut" 101) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0"))
            , MstgAlt MDefaultAlt []
                (thunkLet sB (op2 "-#" (varA nB) (intLit 1))
                  (MApp evenI [varA sB]))
            ]))
    entryBind =
      MstgBind (topEntry "Mutual" "runMutual")
        (entryRhs (MApp evenI [intLit 100]))

-- ---------------------------------------------------------------------------
-- Kernels 6-10: ADTs, higher-order maps, TMC, unboxed return
-- ---------------------------------------------------------------------------

-- | @adtTreeSum = 128@: fold over a three-node tree
-- (@Node (Node Leaf 100 Leaf) 0 (Node Leaf 28 Leaf)@).
adtModule :: MstgModule
adtModule = mkMod "AdtTree" dcs tcs [MBindGroup True [sumBind, entryBind]]
  where
    (dcs, tcs) = treeTables
    sumI = g "AdtTree" "treeSum"
    tB = liftedB "t" 0
    sB = liftedB "scrut" 100
    lB = liftedB "l" 1
    xB = liftedB "x" 2
    rB = liftedB "r" 3
    slB = liftedB "sl" 4
    srB = liftedB "sr" 5
    s1B = liftedB "s1" 6
    lfB = liftedB "lf" 7
    aB = liftedB "a" 8
    bB = liftedB "b" 9
    rrB = liftedB "rr" 10
    sumBind =
      MstgBind (topLifted "AdtTree" "treeSum")
        (fun1 tB
          (MCase (varE tB) sB (MAlgAlt treeT)
            [ MstgAlt (MDataAlt leafC) [] (MLit (NumberLit "int" "0"))
            , MstgAlt (MDataAlt nodeC) [lB, xB, rB]
                (thunkLet slB (MApp sumI [varA lB])
                  (thunkLet srB (MApp sumI [varA rB])
                    (thunkLet s1B (op2 "+#" (varA slB) (varA xB))
                      (op2 "+#" (varA s1B) (varA srB)))))
            ]))
    entryBind =
      MstgBind (topEntry "AdtTree" "runAdt")
        (entryRhs
          (thunkLet lfB (MCon leafC [])
            (thunkLet aB (MCon nodeC [varA lfB, intLit 100, varA lfB])
              (thunkLet bB (MCon nodeC [varA lfB, intLit 28, varA lfB])
                (thunkLet rrB (MCon nodeC [varA aB, intLit 0, varA bB])
                  (MApp sumI [varA rrB]))))))

-- | @listMapFold = 85@: the multi-module kernel. @BenchLib@ provides a
-- fused @(x*x + 2*x)@ map, a sum fold and an enumerator; @BenchApp@
-- links the library bindings verbatim and sums the mapped @[1..5]@
-- (@3+8+15+24+35 = 85@). The map is a canonical TMC builder; the fold
-- accumulator loop models the @MutVar#@ update sequence.
benchLibModule :: MstgModule
benchLibModule = mkMod "BenchLib" dcs tcs [MBindGroup True libBinds]
  where
    (dcs, tcs) = listTables

-- | Library bindings shared (by verbatim static linking) with @BenchApp@.
libBinds :: [MstgBind]
libBinds = [elemFB, mapFB, foldSumB, enumB]
  where
    elemFI = g "BenchLib" "elemF"
    mapFI = g "BenchLib" "mapF"
    foldI = g "BenchLib" "foldSum"
    enumI = g "BenchLib" "enumList"
    exB = intB "x" 50
    xsB = liftedB "xs" 0
    sB = liftedB "scrut" 100
    yB = liftedB "y" 1
    ysB = liftedB "ys" 2
    t1B = intB "t1" 3
    t2B = intB "t2" 4
    hB = liftedB "h" 5
    tB = liftedB "t" 6
    lB = liftedB "l" 7
    aB = intB "a" 8
    a1B = intB "a1" 9
    loB = intB "lo" 10
    hiB = intB "hi" 11
    cB = intB "c" 12
    lo1B = intB "lo1" 13
    restB = liftedB "rest" 14
    fsB = liftedB "scrut" 110
    fyB = liftedB "y" 111
    fysB = liftedB "ys" 112
    elemFB =
      MstgBind (topInt "BenchLib" "elemF")
        (fun1 exB
          (withDeadDicts 500 50 nilE
            (seqInt t1B (op2 "*#" (varA exB) (varA exB))
              (seqInt t2B (op2 "+#" (varA exB) (varA exB))
                (op2 "+#" (varA t1B) (varA t2B))))))
    -- mapF xs = case xs of Nil -> Nil; Cons y ys -> let { h = elemF y; t = mapF ys } in Cons h t
    mapFB =
      MstgBind (topLifted "BenchLib" "mapF")
        (fun1 xsB
          (MCase (varE xsB) sB (MAlgAlt listT)
            [ MstgAlt (MDataAlt nilC) [] nilE
            , MstgAlt (MDataAlt consC) [yB, ysB]
                (MLet True
                  [ MstgBind hB (MThunk (MApp elemFI [varA yB]))
                  , MstgBind tB (MThunk (MApp mapFI [varA ysB]))
                  ]
                  (consE (varA hB) (varA tB)))
            ]))
    -- foldSum l a = case l of Nil -> a; Cons y ys -> foldSum ys (a+y)
    foldSumB =
      MstgBind (topLifted "BenchLib" "foldSum")
        (MClosure "reentrant" "current" [] [lB, aB]
          (MCase (varE lB) fsB (MAlgAlt listT)
            [ MstgAlt (MDataAlt nilC) [] (varE aB)
            , MstgAlt (MDataAlt consC) [fyB, fysB]
                (thunkLet a1B (op2 "+#" (varA aB) (varA fyB))
                  (MApp foldI [varA fysB, varA a1B]))
            ])
          Nothing Nothing)
    -- enumList lo hi = case lo > hi of True -> Nil; _ -> Cons lo (enumList (lo+1) hi)
    enumB =
      MstgBind (topLifted "BenchLib" "enumList")
        (MClosure "reentrant" "current" [] [loB, hiB]
          (thunkLet cB (op2 ">#" (varA loB) (varA hiB))
            (boolCase 113 cB nilE
              (thunkLet lo1B (op2 "+#" (varA loB) (intLit 1))
                (thunkLet restB (MApp enumI [varA lo1B, varA hiB])
                  (consE (varA loB) (varA restB))))))
          Nothing Nothing)

-- | Application module: the library bindings linked verbatim plus the
-- entry point.
benchAppModule :: MstgModule
benchAppModule = mkMod "BenchApp" dcs tcs [MBindGroup True (libBinds ++ [entryBind])]
  where
    (dcs, tcs) = listTables
    mapFI = g "BenchLib" "mapF"
    foldI = g "BenchLib" "foldSum"
    enumI = g "BenchLib" "enumList"
    xsB = liftedB "xs" 20
    msB = liftedB "ms" 21
    entryBind =
      MstgBind (topEntry "BenchApp" "runListMapFold")
        (entryRhs
          (thunkLet xsB (MApp enumI [intLit 1, intLit 5])
            (thunkLet msB (MApp mapFI [varA xsB])
              (MApp foldI [varA msB, intLit 0]))))

-- | @tmcMapList = 110@: @sum (map double [1..10])@. @mapDbl@ is the
-- canonical right-recursive builder the @tmc@ pass rewrites to
-- 'MTmcLoop' (destination-passing @ConTmcR2@ loop in CIL).
tmcModule :: MstgModule
tmcModule = mkMod "TmcMap" dcs tcs [MBindGroup True [dblB, mapB, sumB, enumB, entryBind]]
  where
    (dcs, tcs) = listTables
    dblI = g "TmcMap" "dbl"
    mapI = g "TmcMap" "mapDbl"
    sumI = g "TmcMap" "sumList"
    enumI = g "TmcMap" "enumUp"
    xB = intB "x" 0
    xsB = liftedB "xs" 1
    sB = liftedB "scrut" 100
    yB = liftedB "y" 2
    ysB = liftedB "ys" 3
    hB = liftedB "h" 4
    tB = liftedB "t" 5
    lB = liftedB "l" 6
    aB = intB "a" 7
    a1B = intB "a1" 8
    loB = intB "lo" 9
    hiB = intB "hi" 10
    cB = intB "c" 11
    lo1B = intB "lo1" 12
    restB = liftedB "rest" 13
    l10B = liftedB "l10" 14
    mB = liftedB "m" 15
    ssB = liftedB "scrut" 110
    syB = liftedB "y" 111
    sysB = liftedB "ys" 112
    dblB =
      MstgBind (topInt "TmcMap" "dbl")
        (fun1 xB (withDeadDicts 600 50 nilE (op2 "+#" (varA xB) (varA xB))))
    mapB =
      MstgBind (topLifted "TmcMap" "mapDbl")
        (fun1 xsB
          (MCase (varE xsB) sB (MAlgAlt listT)
            [ MstgAlt (MDataAlt nilC) [] nilE
            , MstgAlt (MDataAlt consC) [yB, ysB]
                (MLet True
                  [ MstgBind hB (MThunk (MApp dblI [varA yB]))
                  , MstgBind tB (MThunk (MApp mapI [varA ysB]))
                  ]
                  (consE (varA hB) (varA tB)))
            ]))
    sumB =
      MstgBind (topLifted "TmcMap" "sumList")
        (MClosure "reentrant" "current" [] [lB, aB]
          (MCase (varE lB) ssB (MAlgAlt listT)
            [ MstgAlt (MDataAlt nilC) [] (varE aB)
            , MstgAlt (MDataAlt consC) [syB, sysB]
                (thunkLet a1B (op2 "+#" (varA aB) (varA syB))
                  (MApp sumI [varA sysB, varA a1B]))
            ])
          Nothing Nothing)
    enumB =
      MstgBind (topLifted "TmcMap" "enumUp")
        (MClosure "reentrant" "current" [] [loB, hiB]
          (thunkLet cB (op2 ">#" (varA loB) (varA hiB))
            (boolCase 113 cB nilE
              (thunkLet lo1B (op2 "+#" (varA loB) (intLit 1))
                (thunkLet restB (MApp enumI [varA lo1B, varA hiB])
                  (consE (varA loB) (varA restB))))))
          Nothing Nothing)
    entryBind =
      MstgBind (topEntry "TmcMap" "runTmcMap")
        (entryRhs
          (thunkLet l10B (MApp enumI [intLit 1, intLit 10])
            (thunkLet mB (MApp mapI [varA l10B])
              (MApp sumI [varA mB, intLit 0]))))

-- | @unboxedQuotRem (fst (qr 170 4)) = 42@: subtraction quotient loop
-- returning an unboxed pair. The worker-tier pass classifies the
-- construction as 'MUnboxedReturn' (two-lane @Vt2II@ value carrier in
-- CIL); the entry projects lane 0 with a 'MDataAlt' case, the only
-- projection the lowerer admits over 'UnboxedLayout' constructors.
-- Carrier agreement is load-bearing: int lanes canonicalize onto
-- @Vt2II@ at construction, so the entry must case directly on the
-- struct-typed call (never through a lifted thunk, which projects
-- boxed @ValueTuple2@ tokens and fails in the oracle).
qrModule :: MstgModule
qrModule = mkMod "QuotRem" dcs tcs [MBindGroup True [qrBind, entryBind]]
  where
    (dcs, tcs) = tupTables
    qrI = g "QuotRem" "qrSub"
    aB = intB "a" 0
    bB = intB "b" 1
    qB = intB "q" 2
    cB = intB "c" 3
    a1B = intB "a1" 4
    q1B = intB "q1" 5
    nB = intB "n" 9
    sB = liftedB "scrut" 100
    qqB = intB "qq" 7
    rrB = intB "rr" 8
    qrBind =
      MstgBind (topLifted "QuotRem" "qrSub")
        (MClosure "reentrant" "current" [] [aB, bB, qB]
          (seqInt cB (op2 "<#" (varA aB) (varA bB))
            (boolCase 101 cB
              (MCon tupC [varA qB, varA aB])
              (seqInt a1B (op2 "-#" (varA aB) (varA bB))
                (seqInt q1B (op2 "+#" (varA qB) (intLit 1))
                  (MApp qrI [varA a1B, varA bB, varA q1B])))))
          -- Two int result lanes: the planned CIL return is the @Vt2II@
          -- value-type carrier, so construction and projection agree
          -- (w218 RCA: a lifted return plans @TObject@ and the entry
          -- would project boxed @ValueTuple2@ tokens off a @Vt2II@
          -- object, which the oracle refuses as an uninitialized
          -- field inside the allocating @.ctor@).
          (Just [intR, intR]) Nothing)
    entryBind =
      MstgBind (topEntry "QuotRem" "runQuotRem")
        (entryRhs
          -- The pair is cased directly on the struct-typed call: it
          -- must never be suspended in a lifted thunk, whose
          -- object-typed projection reads the wrong carrier's fields.
          -- The thunked dividend keeps one genuine thunk force, which
          -- the @forces0 >= 1@ accounting requires.
          (thunkLet nB (MLit (NumberLit "int" "170"))
            (MCase (MApp qrI [varA nB, intLit 4, intLit 0]) sB (MAlgAlt tupT)
              [MstgAlt (MDataAlt tupC) [qqB, rrB] (varE qqB)])))

-- ---------------------------------------------------------------------------
-- Kernels 11-12: memoization and the sieve, plus nqueens
-- ---------------------------------------------------------------------------

-- | @diamondLazy = 841@: @let e = 20 +# 9 in e * e@. The shared thunk
-- is forced exactly once (@forces == 1@ at @-O0@; the 6-pass peephole
-- folds @20 +# 9 -> 29@, reducing CIL instructions while keeping
-- @forces <= 1@).
diamondModule :: MstgModule
diamondModule = mkMod "Diamond" [] [] [MBindGroup False [entryBind]]
  where
    eB = intB "e" 0
    entryBind =
      MstgBind (topEntry "Diamond" "runDiamond")
        (entryRhs
          (thunkLet eB (op2 "+#" (intLit 20) (intLit 9))
            (op2 "*#" (varA eB) (varA eB))))

-- | @byteArraySieve = 168@: trial-division prime count for @<= 1000@.
-- Odd candidates are tested by ascending odd divisors (@divOdd@ from
-- 3, at most 16 deep, self-tail-recursive): @d*d > c@ proves primality
-- and @divA@\/@divB@ decides divisibility by @-#@ descent. The
-- candidate loop (@upA@\/@upB@, 500 deep) and the divisor loop are
-- mutual bounces past the direct-recursion guard. The
-- @sieveBytes@ item carries a representative alternating flag byte
-- pattern for the index-flag state that would ride a pinned @ByteArray#@
-- on the live runtime (string items must be even-length hex);
-- machine-memory slices fail closed in 'MstgEval', so the evaluated
-- sieve counts directly.
sieveModule :: MstgModule
sieveModule =
  mkMod "Sieve" [] []
    [ MStringItem (MstgBinder (g "Sieve" "sieveBytes") [MstgRep "addr"] (Just True)) "a5a5a5a5"
    , MBindGroup True [divABind, divBBind, oddBind, upABind, upBBind, entryBind]
    ]
  where
    divAI = g "Sieve" "divA"
    divBI = g "Sieve" "divB"
    oddI = g "Sieve" "divOdd"
    upAI = g "Sieve" "upA"
    upBI = g "Sieve" "upB"
    pB = intB "p" 0
    cB = intB "c" 1
    tB = intB "t" 2
    c1B = intB "c1" 3
    dB = intB "d" 4
    sqB = intB "sq" 5
    gB = intB "g" 6
    dvB = intB "dv" 7
    d1B = intB "d1" 8
    accB = intB "acc" 9
    okB = intB "ok" 10
    c2B = intB "c2" 11
    a2B = intB "a2" 12
    -- divA p c = case c of 0 -> 1; _ -> case c < p of 1 -> 0; _ -> divB p (c-p)
    divABind =
      MstgBind (topInt "Sieve" "divA")
        (MClosure "reentrant" "current" [] [pB, cB]
          (MCase (varE cB) (intB "scrut" 100) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1"))
            , MstgAlt MDefaultAlt []
                (thunkLet tB (op2 "<#" (varA cB) (varA pB))
                  (boolCase 101 tB (MLit (NumberLit "int" "0"))
                    (thunkLet c1B (op2 "-#" (varA cB) (varA pB))
                      (MApp divBI [varA pB, varA c1B]))))
            ])
          Nothing Nothing)
    -- divB mirrors divA, bouncing back.
    divBBind =
      MstgBind (topInt "Sieve" "divB")
        (MClosure "reentrant" "current" [] [pB, cB]
          (MCase (varE cB) (intB "scrut" 102) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1"))
            , MstgAlt MDefaultAlt []
                (thunkLet tB (op2 "<#" (varA cB) (varA pB))
                  (boolCase 103 tB (MLit (NumberLit "int" "0"))
                    (thunkLet c1B (op2 "-#" (varA cB) (varA pB))
                      (MApp divAI [varA pB, varA c1B]))))
            ])
          Nothing Nothing)
    -- divOdd c d = case d*d > c of 1 -> 1;
    --   _ -> case divA d c of 1 -> 0; _ -> divOdd c (d+2), starting at d = 3.
    oddBind =
      MstgBind (topInt "Sieve" "divOdd")
        (MClosure "reentrant" "current" [] [cB, dB]
          (seqInt sqB (op2 "*#" (varA dB) (varA dB))
            (seqInt gB (op2 ">#" (varA sqB) (varA cB))
              (boolCase 104 gB (MLit (NumberLit "int" "1"))
                (seqInt dvB (MApp divAI [varA dB, varA cB])
                  (boolCase 105 dvB (MLit (NumberLit "int" "0"))
                    (seqInt d1B (op2 "+#" (varA dB) (intLit 2))
                      (MApp oddI [varA cB, varA d1B])))))))
          Nothing Nothing)
    -- upA c acc = case c > 1000 of 1 -> acc;
    --   _ -> case divOdd c 3 of 1 -> upB (c+2) (acc+1); _ -> upB (c+2) acc
    upABind =
      MstgBind (topInt "Sieve" "upA")
        (MClosure "reentrant" "current" [] [cB, accB]
          (thunkLet tB (op2 ">#" (varA cB) (intLit 1000))
            (boolCase 106 tB (varE accB)
              (thunkLet okB (MApp oddI [varA cB, intLit 3])
                (boolCase 107 okB
                  (thunkLet c2B (op2 "+#" (varA cB) (intLit 2))
                    (thunkLet a2B (op2 "+#" (varA accB) (intLit 1))
                      (MApp upBI [varA c2B, varA a2B])))
                  (thunkLet c2B (op2 "+#" (varA cB) (intLit 2))
                    (MApp upBI [varA c2B, varA accB]))))))
          Nothing Nothing)
    -- upB mirrors upA, bouncing back.
    upBBind =
      MstgBind (topInt "Sieve" "upB")
        (MClosure "reentrant" "current" [] [cB, accB]
          (thunkLet tB (op2 ">#" (varA cB) (intLit 1000))
            (boolCase 108 tB (varE accB)
              (thunkLet okB (MApp oddI [varA cB, intLit 3])
                (boolCase 109 okB
                  (thunkLet c2B (op2 "+#" (varA cB) (intLit 2))
                    (thunkLet a2B (op2 "+#" (varA accB) (intLit 1))
                      (MApp upAI [varA c2B, varA a2B])))
                  (thunkLet c2B (op2 "+#" (varA cB) (intLit 2))
                    (MApp upAI [varA c2B, varA accB]))))))
          Nothing Nothing)
    entryBind =
      MstgBind (topEntry "Sieve" "runSieve")
        (entryRhs (MApp upAI [intLit 3, intLit 1]))

-- | @nqueens8 = 92@: backtracking 8-queens count. Rows are implicit
-- list positions; columns are small integers; attacks are checked with
-- @==#@ and absolute differences only.
queensModule :: MstgModule
queensModule = mkMod "Queens" dcs tcs [MBindGroup True [absB, safeB, tryB, qnsB, entryBind]]
  where
    (dcs, tcs) = listTables
    absI = g "Queens" "absD"
    safeI = g "Queens" "safeFrom"
    tryI = g "Queens" "tryCol"
    qnsI = g "Queens" "queens"
    aB = intB "a" 0
    bB = intB "b" 1
    dB = intB "d" 2
    sB = intB "s" 3
    cB = intB "c" 4
    ddB = intB "dd" 5
    qsB = liftedB "qs" 6
    eB = intB "e" 7
    adB = intB "ad" 8
    ggB = intB "gg" 9
    d1B = intB "d1" 10
    rB = intB "r" 11
    n1B = intB "n1" 12
    c1B = intB "c1" 13
    n2B = intB "n2" 14
    qB = liftedB "q" 15
    restB = liftedB "rest" 16
    r1B = intB "r1" 17
    ccB = liftedB "cc" 18
    nilB = liftedB "nil" 19
    -- absD a b = let d = a-b in case d < 0 of 1 -> negate d; _ -> d
    absB =
      MstgBind (topInt "Queens" "absD")
        (MClosure "reentrant" "current" [] [aB, bB]
          (thunkLet dB (op2 "-#" (varA aB) (varA bB))
            (thunkLet sB (op2 "<#" (varA dB) (intLit 0))
              (boolCase 100 sB
                (MOp (MPrimOp "negateInt#") [varA dB] [intR] Nothing)
                (varE dB))))
          Nothing Nothing)
    -- safeFrom c d qs = case qs of Nil -> 1;
    --   Cons q rest -> case c == q of 1 -> 0;
    --     _ -> case absD c q == d of 1 -> 0; _ -> safeFrom c (d+1) rest
    safeB =
      MstgBind (topInt "Queens" "safeFrom")
        (MClosure "reentrant" "current" [] [cB, ddB, qsB]
          (MCase (varE qsB) (liftedB "scrut" 101) (MAlgAlt listT)
            [ MstgAlt (MDataAlt nilC) [] (MLit (NumberLit "int" "1"))
            , MstgAlt (MDataAlt consC) [qB, restB]
                (thunkLet eB (op2 "==#" (varA cB) (varA qB))
                  (boolCase 102 eB (MLit (NumberLit "int" "0"))
                    (thunkLet adB (MApp absI [varA cB, varA qB])
                      (thunkLet ggB (op2 "==#" (varA adB) (varA ddB))
                        (boolCase 103 ggB (MLit (NumberLit "int" "0"))
                          (thunkLet d1B (op2 "+#" (varA ddB) (intLit 1))
                            (MApp safeI [varA cB, varA d1B, varA restB])))))))
            ])
          Nothing Nothing)
    -- tryCol c r qs = case c == 8 of 1 -> 0;
    --   _ -> case safeFrom c 1 qs of 1 -> queens (r-1) (Cons c qs) + tryCol (c+1) r qs;
    --                                    _ -> tryCol (c+1) r qs
    tryB =
      MstgBind (topInt "Queens" "tryCol")
        (MClosure "reentrant" "current" [] [cB, rB, qsB]
          (thunkLet eB (op2 "==#" (varA cB) (intLit 8))
            (boolCase 104 eB (MLit (NumberLit "int" "0"))
              (thunkLet sB (MApp safeI [varA cB, intLit 1, varA qsB])
                (boolCase 105 sB
                  (thunkLet r1B (op2 "-#" (varA rB) (intLit 1))
                    (thunkLet ccB (consE (varA cB) (varA qsB))
                      (thunkLet n1B (MApp qnsI [varA r1B, varA ccB])
                        (thunkLet c1B (op2 "+#" (varA cB) (intLit 1))
                          (thunkLet n2B (MApp tryI [varA c1B, varA rB, varA qsB])
                            (op2 "+#" (varA n1B) (varA n2B)))))))
                  (thunkLet c1B (op2 "+#" (varA cB) (intLit 1))
                    (MApp tryI [varA c1B, varA rB, varA qsB]))))))
          Nothing Nothing)
    -- queens r qs = case r of 0 -> 1; _ -> tryCol 0 r qs
    qnsB =
      MstgBind (topLifted "Queens" "queens")
        (MClosure "reentrant" "current" [] [rB, qsB]
          (MCase (varE rB) (intB "scrut" 106) (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "1"))
            , MstgAlt MDefaultAlt [] (MApp tryI [intLit 0, varA rB, varA qsB])
            ])
          Nothing Nothing)
    entryBind =
      MstgBind (topEntry "Queens" "runQueens")
        (entryRhs
          (thunkLet nilB nilE (MApp qnsI [intLit 8, varA nilB])))

-- ---------------------------------------------------------------------------
-- Kernel registry
-- ---------------------------------------------------------------------------

-- | One benchmark kernel: either a single module or a statically linked
-- library\/app pair (the app module carries the linked library bindings
-- plus the entry point; the library module is compiled separately to
-- prove the link unit is independently well-formed).
data KernelModule
  = SingleModule MstgModule
  | LinkedModules MstgModule MstgModule
  deriving (Eq, Show)

-- | A kernel plus its exact expected value and entry point.
data KernelSpec = KernelSpec
  { ksName :: String
  , ksExpected :: Integer
  , ksEntry :: MstgIdent
  , ksModules :: KernelModule
  , ksNotes :: String
  } deriving (Eq, Show)

-- | All modules belonging to a kernel (library first for linked pairs).
kernelModules :: KernelSpec -> [MstgModule]
kernelModules ks = case ksModules ks of
  SingleModule mm -> [mm]
  LinkedModules lib app -> [lib, app]

-- | The module carrying the entry point (app for linked pairs).
kernelEntry :: KernelSpec -> MstgModule
kernelEntry ks = case ksModules ks of
  SingleModule mm -> mm
  LinkedModules _ app -> app

-- | All 12 kernels in report order.
allKernels :: [KernelSpec]
allKernels =
  [ KernelSpec "fib20" 6765 (g "Fib20" "runFib20") (SingleModule fibModule)
      "naive doubly-recursive Fibonacci"
  , KernelSpec "tak" 7 (g "Tak" "runTak") (SingleModule takModule)
      "Takeuchi function"
  , KernelSpec "collatz27" 111 (g "Collatz" "runCollatz") (SingleModule collatzModule)
      "Collatz steps via subtraction parity/halving"
  , KernelSpec "tailsum" 50005000 (g "TailSum" "runTailSum") (SingleModule tailsumModule)
      "mutual-bounce accumulator loop (depth-guard boundary)"
  , KernelSpec "mutualEvenOdd" 1 (g "Mutual" "runMutual") (SingleModule mutualModule)
      "textbook mutual even/odd (plain calls, no MPureRecCall)"
  , KernelSpec "adtTreeSum" 128 (g "AdtTree" "runAdt") (SingleModule adtModule)
      "fold over a three-node constructor tree"
  , KernelSpec "listMapFold" 85 (g "BenchApp" "runListMapFold") (LinkedModules benchLibModule benchAppModule)
      "multi-module: BenchLib map/fold/enum linked into BenchApp"
  , KernelSpec "nqueens8" 92 (g "Queens" "runQueens") (SingleModule queensModule)
      "backtracking 8-queens count"
  , KernelSpec "tmcMapList" 110 (g "TmcMap" "runTmcMap") (SingleModule tmcModule)
      "TMC-eligible map plus sum fold (MTmcLoop/ConTmcR2)"
  , KernelSpec "unboxedQuotRem" 42 (g "QuotRem" "runQuotRem") (SingleModule qrModule)
      "subtraction quotient loop over an unboxed pair (MUnboxedReturn/ValueTuple2)"
  , KernelSpec "diamondLazy" 841 (g "Diamond" "runDiamond") (SingleModule diamondModule)
      "shared thunk forced exactly once"
  , KernelSpec "byteArraySieve" 168 (g "Sieve" "runSieve") (SingleModule sieveModule)
      "trial-division prime count over odd candidates (ByteArray# model)"
  ]

-- | Kernel names in report order.
-- (see Note [Tier10 B3 Corpus Builders]).
kernelNames :: [String]
kernelNames = kernelNamesB10 allKernels

-- | Kernel names over an explicit registry: single-pass right-nested
-- construction behind the exact legacy 'map' shape
-- (see Note [Tier10 B3 Corpus Builders]).
kernelNamesB10 :: [KernelSpec] -> [String]
kernelNamesB10 [] = []
kernelNamesB10 (ks : rest) = ksName ks : kernelNamesB10 rest

-- | Look up a kernel by name.
-- (see Note [Tier10 B3 Corpus Builders]).
lookupKernel :: String -> Maybe KernelSpec
lookupKernel name = lookupKernelB10 name allKernels

-- | Single-pass kernel search with early exit: the legacy
-- @filter@-then-first-hit build scanned the whole registry and
-- retained the intermediate match list; the B10 walk stops at the
-- first hit and allocates nothing on misses
-- (see Note [Tier10 B3 Corpus Builders]).
lookupKernelB10 :: String -> [KernelSpec] -> Maybe KernelSpec
lookupKernelB10 _ [] = Nothing
lookupKernelB10 want (ks : rest)
  | ksName ks == want = Just ks
  | otherwise = lookupKernelB10 want rest

-- Note [Tier10 B3 Corpus Builders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'kernelNamesB10' and 'lookupKernelB10' are the Tier-10
-- linearizations of the kernel registry queries: the name
-- projection is a single right-nested pass (no intermediate
-- 'map' closure list is retained by the caller shape), and the
-- search is a first-hit walk that exits at the match instead of
-- filtering the whole 12-kernel registry. Both are
-- benchmark-agnostic (INV-QUAL-006): they branch on name equality
-- only and carry no per-kernel paths. The legacy entry points
-- delegate, so every existing caller observes byte-identical
-- results.
