-- SPDX-License-Identifier: Apache-2.0
-- | @MstgCheck@: comprehensive verification suite for MSTG 3.0 Phase 0.
--
-- * Round-trip identity (@thaw . freeze == id@, binary and text) on a
--   synthetic module exercising every AST constructor and across real
--   @.jstg.json@ boot-archive modules.
-- * 'MstgLint' positives (all lifted boot modules) and negatives
--   (escaping slices, suspension crossing, arity\/rep mismatch, unbound
--   variables, excessive recursion depth, negative charges, hole escape).
-- * Pass-by-pass and full-pipeline semantic equivalence via 'MstgEval'.
-- * @0@\/single\/full\/repeated pipeline lint checks and idempotence.
-- * End-to-end @mstg-opt@ CLI pipe filter test.
module Main where

import qualified Data.ByteString as BS
import Control.Exception (evaluate)
import Data.List (intercalate, isInfixOf, isSuffixOf, sort)
import Jstg.Ast hiding (DoubleBits, FieldReps, FloatBits, ForeignDynamic, ForeignStatic, UnboxedLayout, binderExported, binderIdent, binderReps)
import Jstg.Json (JVal (..), parseJson)
import MstgAst
import MstgBridge
import MstgCodec
import MstgEval
import MstgLint
import MstgOpt
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (BufferMode (..), hClose, hPutStrLn, hSetBinaryMode, hSetBuffering, stderr, stdout)
import System.Process (StdStream (..), createProcess, proc, std_err, std_in, std_out, waitForProcess)
import Text.Read (readMaybe)

-- Harness.

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

expectRight :: String -> Either String a -> IO (Maybe a)
expectRight name result = case result of
  Right x -> return (Just x)
  Left err -> do
    putStrLn ("FAIL " ++ name ++ ": " ++ err)
    return Nothing

-- Fixture vocabulary.

g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "Check") "v" name Nothing Nothing

l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (l name ord) [intR] Nothing

nilC, consC, pairC, tupC, listT, pairT, tupT :: MstgIdent
nilC = MstgIdent (Just "test") (Just "Check") "d" "Nil" Nothing Nothing
consC = MstgIdent (Just "test") (Just "Check") "d" "Cons" Nothing Nothing
pairC = MstgIdent (Just "test") (Just "Check") "d" "Pair" Nothing Nothing
tupC = MstgIdent (Just "test") (Just "Check") "d" "Tup2" Nothing Nothing
listT = MstgIdent (Just "test") (Just "Check") "t" "List" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "Check") "t" "PairT" Nothing Nothing
tupT = MstgIdent (Just "test") (Just "Check") "t" "Tup2T" Nothing Nothing

fixtureTables :: ([MstgDataCon], [MstgTyCon])
fixtureTables =
  ( [ MstgDataCon nilC listT 1 0 (FieldReps [])
    , MstgDataCon consC listT 2 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon tupC tupT 1 2 (UnboxedLayout "tuple")
    ]
  , [ MstgTyCon listT [(nilC, 1), (consC, 2)]
    , MstgTyCon pairT [(pairC, 1)]
    , MstgTyCon tupT [(tupC, 1)]
    ]
  )

fixtureModule :: String -> [MstgItem] -> MstgModule
fixtureModule name items =
  MstgModule "test" name "jvm25" "2.2-draft" [] [] datacons tycons [] items
  where
    (datacons, tycons) = fixtureTables

closure0 :: MstgIdent -> MstgExpr -> MstgBind
closure0 ident body =
  MstgBind (MstgBinder ident [liftedR] (Just False)) (MClosure "reentrant" "current" [] [] body Nothing Nothing)

fun1 :: MstgIdent -> MstgBinder -> MstgExpr -> MstgBind
fun1 ident param body =
  MstgBind (MstgBinder ident [liftedR] (Just False)) (MClosure "reentrant" "current" [] [param] body Nothing Nothing)

intFun1 :: MstgIdent -> MstgBinder -> MstgExpr -> MstgBind
intFun1 ident param body =
  MstgBind (MstgBinder ident [intR] (Just False)) (MClosure "reentrant" "current" [] [param] body Nothing Nothing)

-- fib: fib n = case n of 0 -> 0; _ -> fib (n-1) + fib (n-2).

fibIdent :: MstgIdent
fibIdent = g "fib"

fibModule :: MstgModule
fibModule = fixtureModule "Fib" [MBindGroup False [fun]]
  where
    nB = intB "n" 0
    scrutB = intB "scrut" 1
    aB = intB "a" 2
    bB = intB "b" 3
    t1B = intB "t1" 4
    t2B = intB "t2" 5
    fun =
      MstgBind
        (MstgBinder fibIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [nB]
            ( MCase (MVar (binderIdent nB)) scrutB (MPrimAlt intR)
                [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0"))
                , MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "1"))
                , MstgAlt MDefaultAlt []
                    ( MLet False [MstgBind aB (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), MLitArg (NumberLit "int" "1")] [intR] Nothing))]
                        ( MLet False [MstgBind bB (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), MLitArg (NumberLit "int" "2")] [intR] Nothing))]
                            ( MLet False [MstgBind t1B (MThunk (MApp fibIdent [MVarArg (binderIdent aB)]))]
                                ( MLet False [MstgBind t2B (MThunk (MApp fibIdent [MVarArg (binderIdent bB)]))]
                                    (MOp (MPrimOp "+#") [MVarArg (binderIdent t1B), MVarArg (binderIdent t2B)] [intR] Nothing)
                                )
                            )
                        )
                    )
                ]
            )
            Nothing
            Nothing
        )

-- mapInc: mapInc xs = case xs of [] -> []; (y:ys) -> let e = y+1; t = mapInc ys in Cons e t.

mapIncIdent :: MstgIdent
mapIncIdent = g "mapInc"

mapIncModule :: MstgModule
mapIncModule = fixtureModule "MapInc" [MBindGroup False [fun]]
  where
    xsB = liftedB "xs" 0
    scrutB = liftedB "scrut" 1
    -- Boxed list cells: the field reps are lifted (real code unboxes after
    -- the case, exactly as the reference backend does).
    yB = liftedB "y" 2
    ysB = liftedB "ys" 3
    eB = intB "e" 4
    tB = liftedB "t" 5
    fun =
      MstgBind
        (MstgBinder mapIncIdent [liftedR] (Just False))
        ( MClosure "reentrant" "current" [] [xsB]
            ( MCase (MVar (binderIdent xsB)) scrutB (MAlgAlt listT)
                [ MstgAlt (MDataAlt nilC) [] (MCon nilC [])
                , MstgAlt (MDataAlt consC) [yB, ysB]
                    ( MLet False [MstgBind eB (MThunk (MOp (MPrimOp "+#") [MVarArg (binderIdent yB), MLitArg (NumberLit "int" "1")] [intR] Nothing))]
                        ( MLet False [MstgBind tB (MThunk (MApp mapIncIdent [MVarArg (binderIdent ysB)]))]
                            (MCon consC [MVarArg (binderIdent eB), MVarArg (binderIdent tB)])
                        )
                    )
                ]
            )
            Nothing
            Nothing
        )

testList :: [Integer] -> EvalValue
testList = foldr (\x rest -> VCon consC [VInt x, rest]) (VCon nilC [])

-- virtualPairSum: pair = (3,4); sumPair = case pair of Pair a b -> a + b.

pairThunkIdent, sumPairIdent :: MstgIdent
pairThunkIdent = g "pairThunk"
sumPairIdent = g "sumPair"

virtualPairModule :: MstgModule
virtualPairModule =
  fixtureModule
    "VirtualPair"
    [MBindGroup True [pairBind, sumBind]]
  where
    pairBind =
      MstgBind
        (MstgBinder pairThunkIdent [liftedR] (Just False))
        (MThunk (MCon pairC [MLitArg (NumberLit "int" "3"), MLitArg (NumberLit "int" "4")]))
    -- Boxed pair cells: field binders carry the table's lifted reps.
    aB = liftedB "a" 0
    bB = liftedB "b" 1
    scrutB = liftedB "scrut" 2
    sumBind =
      MstgBind
        (MstgBinder sumPairIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] []
            ( MCase (MVar pairThunkIdent) scrutB (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [aB, bB] (MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing)]
            )
            Nothing
            Nothing
        )

-- knownCaseFold: eval1 = case (3,4) of Pair a b -> a + b.

knownCaseModule :: MstgModule
knownCaseModule = fixtureModule "KnownCase" [MBindGroup False [bind]]
  where
    aB = liftedB "a" 0
    bB = liftedB "b" 1
    scrutB = liftedB "scrut" 2
    bind = closure0 (g "eval1") (MCase scrut scrutB (MAlgAlt pairT) [alt])
      where
        scrut = MCon pairC [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")]
        alt = MstgAlt (MDataAlt pairC) [aB, bB] (MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing)

-- diamondSharing: d = let x = 10 * 20 in x + x (evaluates x exactly once).

diamondModule :: MstgModule
diamondModule = fixtureModule "Diamond" [MBindGroup False [bind]]
  where
    xB = intB "x" 0
    bind =
      closure0 (g "d")
        ( MLet False [MstgBind xB (MThunk (MOp (MPrimOp "*#") [MLitArg (NumberLit "int" "10"), MLitArg (NumberLit "int" "20")] [intR] Nothing))]
            (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MVarArg (binderIdent xB)] [intR] Nothing)
        )

-- caseArmSharing (w280-s6c): let x = 10 * 20 in case x of 200 -> x + x; _ -> x + x.
-- The expensive thunk is both scrutinee and used twice in the taken arm;
-- duplicating it across arms or uses would raise the force count above 1.

caseArmModule :: MstgModule
caseArmModule = fixtureModule "CaseArmShare" [MBindGroup False [bind]]
  where
    xB = intB "x" 0
    scrutB = intB "scrut" 1
    thunkE = MOp (MPrimOp "*#") [MLitArg (NumberLit "int" "10"), MLitArg (NumberLit "int" "20")] [intR] Nothing
    sumE = MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MVarArg (binderIdent xB)] [intR] Nothing
    bind =
      closure0 (g "caseShare")
        ( MLet False [MstgBind xB (MThunk thunkE)]
            ( MCase (MVar (binderIdent xB)) scrutB (MPrimAlt intR)
                [ MstgAlt (MLitAlt (NumberLit "int" "200")) [] sumE
                , MstgAlt MDefaultAlt [] sumE
                ]
            )
        )

-- cafCaseSharing: shared = 6 * 7 (global CAF); entry scrutinizes it and
-- uses it twice in the taken arm. Global thunks must stay memoized (1 force).

cafCaseModule :: MstgModule
cafCaseModule = fixtureModule "CafCaseShare" [MBindGroup True [sharedBind, entryBind]]
  where
    scrutB = intB "scrut" 1
    sharedBind =
      MstgBind
        (MstgBinder (g "shared") [intR] (Just False))
        (MThunk (MOp (MPrimOp "*#") [MLitArg (NumberLit "int" "6"), MLitArg (NumberLit "int" "7")] [intR] Nothing))
    sumE = MOp (MPrimOp "+#") [MVarArg (g "shared"), MVarArg (g "shared")] [intR] Nothing
    entryBind =
      closure0 (g "cafShare")
        ( MCase (MVar (g "shared")) scrutB (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "42")) [] sumE
            , MstgAlt MDefaultAlt [] sumE
            ]
        )

-- blackholeLoop (w280-s6c negative): loop_x = let rec x = x + 1 in x.
-- Forcing x blackholes itself; every tier must fail closed identically.
-- (Recursive let: lint scopes the binder over its own thunk.)

blackholeModule :: MstgModule
blackholeModule = fixtureModule "Blackhole" [MBindGroup False [bind]]
  where
    xB = intB "x" 0
    bind =
      closure0 (g "loopX")
        ( MLet True [MstgBind xB (MThunk (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MLitArg (NumberLit "int" "1")] [intR] Nothing))]
            (MVar (binderIdent xB))
        )

-- dupDiamondModule (verifier negative): two independent copies of the
-- diamond thunk compute twice (2 forces), so 'sharingParity' must refuse.

dupDiamondModule :: MstgModule
dupDiamondModule = fixtureModule "DupDiamond" [MBindGroup False [bind]]
  where
    xB = intB "x" 0
    yB = intB "y" 1
    prodE = MOp (MPrimOp "*#") [MLitArg (NumberLit "int" "10"), MLitArg (NumberLit "int" "20")] [intR] Nothing
    bind =
      closure0 (g "d")
        ( MLet False [MstgBind xB (MThunk prodE)]
            ( MLet False [MstgBind yB (MThunk prodE)]
                (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MVarArg (binderIdent yB)] [intR] Nothing)
            )
        )

-- keepBinder: the outer case scrutinizes a known constructor while its case
-- binder stays live in the chosen branch (scrutinized again by the inner
-- case). Peephole must rebind the scrutinee value, not drop the binder.

keepBinderIdent :: MstgIdent
keepBinderIdent = g "keepBinder"

keepBinderModule :: MstgModule
keepBinderModule = fixtureModule "KeepBinder" [MBindGroup False [bind]]
  where
    sB = liftedB "s" 0
    aB = liftedB "a" 2
    bB = liftedB "b" 3
    innerB = liftedB "inner" 4
    xB = liftedB "x" 5
    yB = liftedB "y" 6
    bind = closure0 keepBinderIdent outer
    outer = MCase scrut sB (MAlgAlt pairT) [alt]
    scrut = MCon pairC [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")]
    alt = MstgAlt (MDataAlt pairC) [aB, bB] (MCase (MVar (binderIdent sB)) innerB (MAlgAlt pairT) [innerAlt])
    innerAlt =
      MstgAlt (MDataAlt pairC) [xB, yB]
        (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MVarArg (binderIdent yB)] [intR] Nothing)

-- wideUnboxed: a 9-field unboxed tuple exceeds the 8-lane target budget,
-- so worker-tier must keep the base MCon instead of promoting to
-- MUnboxedReturn (which lint rejects over budget).

wideConIdent, wideTIdent :: MstgIdent
wideConIdent = MstgIdent (Just "test") (Just "Check") "d" "Wide9" Nothing Nothing
wideTIdent = MstgIdent (Just "test") (Just "Check") "t" "WideT" Nothing Nothing

wideUnboxedModule :: MstgModule
wideUnboxedModule =
  MstgModule "test" "WideUnboxed" "jvm25" "2.2-draft" [] [] [wideCon] [wideT] [] [MBindGroup False [bind]]
  where
    wideCon = MstgDataCon wideConIdent wideTIdent 1 9 (UnboxedLayout "tuple")
    wideT = MstgTyCon wideTIdent [(wideConIdent, 1)]
    bind = closure0 (g "wide") (MCon wideConIdent (map (MLitArg . NumberLit "int" . show) ([1 .. 9] :: [Integer])))

-- selectorProj: proj = case pairThunk of Pair a b -> b.

selectorModule :: MstgModule
selectorModule = fixtureModule "Selector" [MBindGroup True [pairBind, projBind]]
  where
    pairBind =
      MstgBind
        (MstgBinder pairThunkIdent [liftedR] (Just False))
        (MThunk (MCon pairC [MLitArg (NumberLit "int" "3"), MLitArg (NumberLit "int" "4")]))
    aB = liftedB "a" 0
    bB = liftedB "b" 1
    scrutB = liftedB "scrut" 2
    projBind =
      MstgBind
        (MstgBinder (g "proj") [liftedR] (Just False))
        ( MThunk
            ( MCase (MVar pairThunkIdent) scrutB (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [aB, bB] (MVar (binderIdent bB))]
            )
        )

-- chargeCoalesce: c = (1,2) with one 3-word constructor cell.

chargeModule :: MstgModule
chargeModule = fixtureModule "Charge" [MBindGroup False [bind]]
  where
    bind =
      closure0 (g "c") (MCon pairC [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")])

-- G1. lambdaLift: llApply k n = let go x = x + k in go n (one captured
-- local generalized into an explicit parameter at every call site).

llApplyIdent :: MstgIdent
llApplyIdent = g "llApply"

llModule :: MstgModule
llModule = fixtureModule "LambdaLift" [MBindGroup False [fun]]
  where
    kB = intB "k" 0
    nB = intB "n" 1
    goB = intB "go" 2
    xB = intB "x" 3
    goRhs =
      MClosure "reentrant" "current" [binderIdent kB] [xB]
        (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MVarArg (binderIdent kB)] [intR] Nothing)
        Nothing
        Nothing
    fun =
      MstgBind
        (MstgBinder llApplyIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [kB, nB]
            (MLet False [MstgBind goB goRhs] (MApp (binderIdent goB) [MVarArg (binderIdent nB)]))
            Nothing
            Nothing
        )

-- G2. lambdaLift negative: dead local closure with no call sites stays
-- put (fail closed, single pass leaves the module identical).

llUnsatIdent :: MstgIdent
llUnsatIdent = g "llUnsat"

llUnsatModule :: MstgModule
llUnsatModule = fixtureModule "LambdaLiftUnsat" [MBindGroup False [fun]]
  where
    nB = intB "n" 0
    kB = intB "k" 1
    xB = intB "x" 2
    fun =
      MstgBind
        (MstgBinder llUnsatIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [nB]
            (MLet False [MstgBind kB (MClosure "reentrant" "current" [] [xB] (MLit (NumberLit "int" "7")) Nothing Nothing)] (MVar (binderIdent nB)))
            Nothing
            Nothing
        )

-- G3. contify: tail-recursive local loop plus a mutually-recursive
-- local even/odd pair, all in tail positions.

contLoopIdent :: MstgIdent
contLoopIdent = g "contLoop"

contModule :: MstgModule
contModule = fixtureModule "Contify" [MBindGroup False [fun]]
  where
    nB = intB "n" 0
    accB = intB "acc" 1
    goB = intB "go" 2
    iB = intB "i" 3
    aB = intB "a" 4
    dB = intB "d" 5
    sB = intB "s" 6
    scrutB = intB "scrut" 7
    goRhs =
      MClosure "reentrant" "current" [] [iB, aB]
        ( MCase (MVar (binderIdent iB)) scrutB (MPrimAlt intR)
            [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MVar (binderIdent aB))
            , MstgAlt MDefaultAlt []
                ( MLet False [MstgBind dB (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent iB), MLitArg (NumberLit "int" "1")] [intR] Nothing))]
                    ( MLet False [MstgBind sB (MThunk (MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MLitArg (NumberLit "int" "1")] [intR] Nothing))]
                        (MApp (binderIdent goB) [MVarArg (binderIdent dB), MVarArg (binderIdent sB)])
                    )
                )
            ]
        )
        Nothing
        Nothing
    fun =
      MstgBind
        (MstgBinder contLoopIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [nB, accB]
            (MLet True [MstgBind goB goRhs] (MApp (binderIdent goB) [MVarArg (binderIdent nB), MVarArg (binderIdent accB)]))
            Nothing
            Nothing
        )

evodIdent :: MstgIdent
evodIdent = g "evod"

evodModule :: MstgModule
evodModule = fixtureModule "ContifyMutual" [MBindGroup False [fun]]
  where
    nB = intB "n" 0
    eB = intB "ev" 1
    oB = intB "od" 2
    mB = intB "m" 3
    dB = intB "d" 4
    scrutB = intB "scrut" 5
    mkBody other zeroV =
      MCase (MVar (binderIdent mB)) scrutB (MPrimAlt intR)
        [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" zeroV))
        , MstgAlt MDefaultAlt []
            ( MLet False [MstgBind dB (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent mB), MLitArg (NumberLit "int" "1")] [intR] Nothing))]
                (MApp other [MVarArg (binderIdent dB)])
            )
        ]
    eRhs = MClosure "reentrant" "current" [] [mB] (mkBody (binderIdent oB) "1") Nothing Nothing
    oRhs = MClosure "reentrant" "current" [] [mB] (mkBody (binderIdent eB) "0") Nothing Nothing
    fun =
      MstgBind
        (MstgBinder evodIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [nB]
            (MLet True [MstgBind eB eRhs, MstgBind oB oRhs] (MApp (binderIdent eB) [MVarArg (binderIdent nB)]))
            Nothing
            Nothing
        )

-- G4. contify negative: a saturated call in scrutinee (non-tail)
-- position is not a join point and stays a heap-allocated let.

contNonTailIdent :: MstgIdent
contNonTailIdent = g "contNonTail"

contNonTailModule :: MstgModule
contNonTailModule = fixtureModule "ContifyNonTail" [MBindGroup False [fun]]
  where
    fB = intB "f" 0
    xB = intB "x" 1
    scrutB = intB "scrut" 2
    fRhs =
      MClosure "reentrant" "current" [] [xB]
        (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MLitArg (NumberLit "int" "1")] [intR] Nothing)
        Nothing
        Nothing
    fun =
      closure0 contNonTailIdent
        ( MLet False [MstgBind fB fRhs]
            ( MCase (MApp (binderIdent fB) [MLitArg (NumberLit "int" "3")]) scrutB (MPrimAlt intR)
                [ MstgAlt (MLitAlt (NumberLit "int" "4")) [] (MLit (NumberLit "int" "10"))
                , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "20"))
                ]
            )
        )

-- G5. strict-fusion R1: finite constructor producer consumed once by a
-- strict case scrutinee inlines at the use site.

fusedIdent :: MstgIdent
fusedIdent = g "fused"

fusR1Module :: MstgModule
fusR1Module = fixtureModule "FusionProd" [MBindGroup False [bind]]
  where
    pB = liftedB "p" 0
    aB = liftedB "a" 1
    bB = liftedB "b" 2
    scrutB = liftedB "scrut" 3
    bind =
      closure0 fusedIdent
        ( MLet False [MstgBind pB (MThunk (MCon pairC [MLitArg (NumberLit "int" "3"), MLitArg (NumberLit "int" "4")]))]
            ( MCase (MVar (binderIdent pB)) scrutB (MAlgAlt pairT)
                [MstgAlt (MDataAlt pairC) [aB, bB] (MOp (MPrimOp "+#") [MVarArg (binderIdent aB), MVarArg (binderIdent bB)] [intR] Nothing)]
            )
        )

-- G6. strict-fusion R2: a single-use finite seed sunk into the unique
-- consuming case branch.

sunkIdent :: MstgIdent
sunkIdent = g "sunk"

fusR2Module :: MstgModule
fusR2Module = fixtureModule "FusionSink" [MBindGroup False [fun]]
  where
    cB = liftedB "c" 0
    sB = intB "s" 1
    scrutB = liftedB "scrut" 2
    yB = liftedB "y" 3
    ysB = liftedB "ys" 4
    fun =
      MstgBind
        (MstgBinder sunkIdent [liftedR] (Just False))
        ( MClosure "reentrant" "current" [] [cB]
            ( MLet False [MstgBind sB (MThunk (MLit (NumberLit "int" "0")))]
                ( MCase (MVar (binderIdent cB)) scrutB (MAlgAlt listT)
                    [ MstgAlt (MDataAlt nilC) [] (MVar (binderIdent sB))
                    , MstgAlt (MDataAlt consC) [yB, ysB] (MVar (binderIdent yB))
                    ]
                )
            )
            Nothing
            Nothing
        )

-- G8. general-worker-tier: a total scalar worker plus a total
-- mutually-recursive scalar pair, all calls saturated.

add1Ident, workerMainIdent :: MstgIdent
add1Ident = g "add1"
workerMainIdent = g "workerMain"

workerModule :: MstgModule
workerModule = fixtureModule "WorkerTier" [MBindGroup False [addBind], MBindGroup False [mainBind]]
  where
    xB = intB "x" 0
    addBind = intFun1 add1Ident xB (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MLitArg (NumberLit "int" "1")] [intR] Nothing)
    mainBind = closure0 workerMainIdent (MApp add1Ident [MLitArg (NumberLit "int" "41")])

evTIdent, odTIdent, workerMutMainIdent :: MstgIdent
evTIdent = g "evT"
odTIdent = g "odT"
workerMutMainIdent = g "workerMutMain"

workerMutModule :: MstgModule
workerMutModule = fixtureModule "WorkerTierMutual" [MBindGroup True [evBind, odBind, mainBind]]
  where
    nB = intB "n" 0
    dB = intB "d" 1
    scrutB = intB "scrut" 2
    mkBody other zeroV =
      MCase (MVar (binderIdent nB)) scrutB (MPrimAlt intR)
        [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" zeroV))
        , MstgAlt MDefaultAlt []
            ( MLet False [MstgBind dB (MThunk (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), MLitArg (NumberLit "int" "1")] [intR] Nothing))]
                (MApp other [MVarArg (binderIdent dB)])
            )
        ]
    evBind = intFun1 evTIdent nB (mkBody odTIdent "1")
    odBind = intFun1 odTIdent nB (mkBody evTIdent "0")
    mainBind = closure0 workerMutMainIdent (MApp evTIdent [MLitArg (NumberLit "int" "10")])

-- G9. general-worker-tier negatives: a foreign-calling worker (not
-- total) and a bare non-call reference (not saturated) stay 'MApp'.

fgnWIdent, fgnMainIdent :: MstgIdent
fgnWIdent = g "fgnW"
fgnMainIdent = g "fgnMain"

workerForeignModule :: MstgModule
workerForeignModule = fixtureModule "WorkerTierForeign" [MBindGroup False [fgnBind], MBindGroup False [mainBind]]
  where
    xB = liftedB "x" 0
    fgnBind =
      MstgBind
        (MstgBinder fgnWIdent [liftedR] (Just False))
        ( MClosure "reentrant" "current" [] [xB]
            (MOp (MForeignStatic "ccall" "safe" "lbl" True) [MVarArg (binderIdent xB)] [liftedR] Nothing)
            Nothing
            Nothing
        )
    mainBind = closure0 fgnMainIdent (MApp fgnWIdent [MLitArg (NumberLit "int" "41")])

unsatMainIdent :: MstgIdent
unsatMainIdent = g "unsatMain"

workerUnsatModule :: MstgModule
workerUnsatModule = fixtureModule "WorkerTierUnsat" [MBindGroup False [addBind], MBindGroup False [mainBind]]
  where
    xB = intB "x" 0
    addBind = intFun1 add1Ident xB (MOp (MPrimOp "+#") [MVarArg (binderIdent xB), MLitArg (NumberLit "int" "1")] [intR] Nothing)
    mainBind = closure0 unsatMainIdent (MVar add1Ident)

-- allNodesModule: exercises every AST constructor (codecs + lint + lowering).

allNodesModule :: MstgModule
allNodesModule =
  MstgModule
    { mstgUnit = "test"
    , mstgName = "AllNodes"
    , mstgTarget = "jvm25"
    , mstgJstgVersion = "2.2-draft"
    , mstgHeader =
        [ ("format", JStr "jstg")
        , ("version", JStr "2.2-draft")
        , ("opt", JStr "-O0")
        , ("misc", JArr [JNull, JBool True, JBool False, JNum "42", JStr "s"])
        , ("nested", JObj [("a", JArr [JObj []]), ("b", JNull)])
        ]
    , mstgAdvisory = [("tag_sig", "tag"), ("cpr", "cpr"), ("one_shot", "no-such-binder"), ("strictness", "strict")]
    , mstgDataCons = datacons
    , mstgTyCons = tycons
    , mstgExternals =
        [ MstgExternal (g "extFun") 2 "function" "other" (Just [liftedR, liftedR]) Nothing
        , MstgExternal (g "extDead") 0 "thunk" "con-worker" Nothing (Just True)
        ]
    , mstgItems =
        [ MBindGroup
            True
            [ MstgBind
                (MstgBinder (g "allExprs") [liftedR] (Just True))
                ( MClosure "reentrant" "current" [g "gf"]
                    [liftedB "p" 0]
                    ( MLet True [MstgBind (liftedB "w" 1) (MThunk (MLit (NumberLit "int" "7")))]
                        (MTick "source" (MChargeBytes 0 (MVar (l "w" 1))))
                    )
                    (Just [liftedR])
                    Nothing
                )
            , MstgBind
                (MstgBinder (g "managed") [liftedR] (Just False))
                ( MClosure "jumped-to" "caf" [] []
                    ( MSpeculativeEval 8
                        (MDirectCall (g "someFun") [MLitArg (NumberLit "int64" "9")] [intR])
                        (MPureRecCall (g "someRec") [] 64 [intR])
                    )
                    Nothing
                    (Just True)
                )
            , MstgBind
                (MstgBinder (g "heap") [liftedR] Nothing)
                ( MConRhs "singleton" pairC [MLitArg (CharLit "65"), MLitArg NullAddrLit] (Just ["source"])
                )
            , MstgBind
                (MstgBinder (g "single") [liftedR] Nothing)
                (MSingleEntry (MOp (MPrimOp "+#") [MLitArg (FloatBits "3f800000"), MLitArg (DoubleBits "3ff0000000000000")] [intR] Nothing))
            , MstgBind
                (MstgBinder (g "sel") [liftedR] Nothing)
                (MSelector 1 pairC (MVarArg (g "heap")))
            , MstgBind
                (MstgBinder (g "thunk") [liftedR] Nothing)
                (MThunk (MLit (StringLit "00ff")))
            ]
        , MBindGroup
            True
            [ MstgBind
                (MstgBinder (g "slices") [liftedR] Nothing)
                ( MClosure "updatable" "dont-care" [] []
                    ( MCase (MOp (MPrimOp "tagToEnum#") [MLitArg (NumberLit "int" "1")] [intR] (Just listT))
                        (liftedB "c" 10)
                        (MPrimAlt intR)
                        [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MUnboxedReturn tupC [MLitArg (LabelLit "f" "function")])
                        , MstgAlt MDefaultAlt [] (MAllocCon PublishConRef pairC [MLitArg (RubbishLit [liftedR]), MLitArg NullAddrLit])
                        ]
                    )
                    Nothing
                    Nothing
                )
            , MstgBind
                (MstgBinder (g "virt") [liftedR] Nothing)
                (MThunk (MRegionVirtualCon pairC [MLitArg (NumberLit "int" "1"), MLitArg (NumberLit "int" "2")]))
            , MstgBind
                (MstgBinder (g "tmc") [liftedR] Nothing)
                ( MThunk
                    ( MTmcLoop (liftedB "hole" 11) (MVarArg (g "heap")) (MCon nilC []) consC (g "elemFn") (g "tailFn")
                    )
                )
            , MstgBind
                (MstgBinder (g "counts") [liftedR] Nothing)
                ( MThunk
                    ( MSimdCountedLoop 8 (intB "i" 12) (MLitArg (NumberLit "int" "4"))
                        (MManagedSlice (MVarArg (g "heap")) (MLitArg (NumberLit "int64" "0")) (MLitArg (NumberLit "int64" "8")))
                    )
                )
            , MstgBind
                (MstgBinder (g "weak") [liftedR] Nothing)
                (MThunk (MMakeHaskellWeak (MVarArg (g "heap")) (MLitArg NullAddrLit) (Just (MVarArg (g "single")))))
            , MstgBind
                (MstgBinder (g "weak2") [liftedR] Nothing)
                (MThunk (MMakeHaskellWeak (MVarArg (g "heap")) (MLitArg NullAddrLit) Nothing))
            , MstgBind
                (MstgBinder (g "foreign") [liftedR] Nothing)
                ( MThunk
                    ( MOp (MForeignStatic "ccall" "safe" "lbl" True) [MLitArg (NumberLit "int" "0")] [liftedR] Nothing
                    )
                )
            , MstgBind
                (MstgBinder (g "foreignDyn") [liftedR] Nothing)
                (MThunk (MOp (MForeignDynamic "ccall" "unsafe") [] [liftedR] Nothing))
            , MstgBind
                (MstgBinder (g "primcall") [liftedR] Nothing)
                (MThunk (MOp (MPrimCall "lbl" "unit") [] [liftedR] Nothing))
            , MstgBind
                (MstgBinder (g "lne") [liftedR] Nothing)
                ( MThunk
                    ( MLetNoEscape False [MstgBind (liftedB "z" 13) (MThunk (MLit (NumberLit "int" "0")))]
                        (MAllocSelector 0 pairC (MVarArg (l "z" 13)))
                    )
                )
            , MstgBind
                (MstgBinder (g "multi") [liftedR] Nothing)
                (MThunk (MCase (MLit (NumberLit "int" "5")) (liftedB "m" 14) (MMultiAlt 1) [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "5"))]))
            , MstgBind
                (MstgBinder (g "poly") [liftedR] Nothing)
                (MThunk (MCase (MLit (NumberLit "int" "5")) (liftedB "q" 15) MPolyAlt [MstgAlt MDefaultAlt [] (MLit (CharLit "66"))]))
            ]
        , MStringItem (MstgBinder (g "str") [MstgRep "addr"] (Just True)) "deadbeef"
        ]
    }
  where
    (datacons, tycons) = fixtureTables

-- Negative lint fixtures: each must produce at least one matching error.

negSliceEscape :: MstgModule
negSliceEscape = fixtureModule "NegSliceEscape" [MBindGroup False [bind]]
  where
    sB = liftedB "s" 0
    fB = liftedB "f" 1
    xB = liftedB "x" 2
    bind =
      closure0 (g "main") (MLet False [MstgBind sB (MThunk sliceExpr)] (MLet False [fBind] (MVar (binderIdent fB))))
    sliceExpr = MManagedSlice (MLitArg (NumberLit "int64" "0")) (MLitArg (NumberLit "int64" "0")) (MLitArg (NumberLit "int64" "8"))
    fBind =
      MstgBind fB (MClosure "reentrant" "current" [binderIdent sB] [xB] (MVar (binderIdent xB)) Nothing Nothing)

negSliceCall :: MstgModule
negSliceCall = fixtureModule "NegSliceCall" [MBindGroup False [bind]]
  where
    sB = liftedB "s" 0
    bind =
      closure0 (g "main")
        (MLet False [MstgBind sB (MThunk sliceExpr)] (MApp (g "someFun") [MVarArg (binderIdent sB)]))
    sliceExpr = MManagedSlice (MLitArg (NumberLit "int64" "0")) (MLitArg (NumberLit "int64" "0")) (MLitArg (NumberLit "int64" "8"))

negArity :: MstgModule
negArity = fixtureModule "NegArity" [MBindGroup False [bind]]
  where
    bind = closure0 (g "main") (MCon consC [MLitArg (NumberLit "int" "1")])

negUnbound :: MstgModule
negUnbound = fixtureModule "NegUnbound" [MBindGroup False [bind]]
  where
    bind = closure0 (g "main") (MVar (l "ghost" 99))

negDepth :: MstgModule
negDepth = fixtureModule "NegDepth" [MBindGroup False [bind]]
  where
    bind = closure0 (g "main") (MPureRecCall (g "main") [] 66 [intR])

negCharge :: MstgModule
negCharge = fixtureModule "NegCharge" [MBindGroup False [bind]]
  where
    bind = closure0 (g "main") (MChargeBytes (-3) (MLit (NumberLit "int" "0")))

negHole :: MstgModule
negHole = fixtureModule "NegHole" [MBindGroup False [bind]]
  where
    holeB = liftedB "hole" 0
    xB = liftedB "x" 1
    -- The hole is fresh in scope but leaks into the nil branch: the loop
    -- would read its own destination cell as its result.
    bind = fun1 (g "main") xB (MTmcLoop holeB (MVarArg (binderIdent xB)) (MVar (binderIdent holeB)) consC (g "e") (g "t"))

-- Real boot-archive modules.

defaultBootDirs :: [FilePath]
defaultBootDirs =
  [ ".build/boot-archive/docs"
  , "/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/docs"
  , "/private/tmp/jvm-ghc-bench/.build/boot-archive/docs"
  ]

listBootModules :: Maybe FilePath -> IO (Either String [FilePath])
listBootModules override = do
  dirs <- case override of
    Just dir -> return [dir]
    Nothing -> return defaultBootDirs
  found <- findDir dirs
  case found of
    Nothing -> return (Left ("no boot-archive docs dir among: " ++ intercalate "," dirs))
    Just dir -> do
      entries <- listDirectory dir
      return (Right [dir ++ "/" ++ entry | entry <- sort entries, ".jstg.json" `isSuffixOf` entry])
  where
    findDir [] = return Nothing
    findDir (dir : rest) = do
      ok <- doesDirectoryExist dir
      if ok then return (Just dir) else findDir rest

loadJstgModules :: [FilePath] -> IO [(FilePath, Either String AstDoc)]
loadJstgModules paths = mapM load paths
  where
    load path = do
      bytes <- BS.readFile path
      case utf8ToString bytes >>= parseJson of
        Left err -> return (path, Left ("json: " ++ err))
        Right val -> return (path, readAstDoc val)

-- Equivalence driver.

evalEntry :: MstgModule -> MstgIdent -> [EvalValue] -> Either String (EvalValue, Int)
evalEntry mm entry args = case evalModuleCount mm entry args of
  Left (EvalError msg) -> Left msg
  Right ok -> Right ok

checkEquiv :: String -> MstgModule -> MstgIdent -> [EvalValue] -> [MstgToDo] -> Check
checkEquiv name raw entry args passes = do
  rawVal <- expectRight (name ++ " raw eval") (evalEntry raw entry args)
  case rawVal of
    Nothing -> return False
    Just (want, _) -> do
      let env = defaultOptEnv (targetProfileFor (mstgTarget raw))
          variants =
            ("0 passes", []) : [(passName p, [p]) | p <- passes] ++ [("full", passes)]
      results <- mapM (runVariant env want) variants
      okIdem <- checkModIdem env
      return (and results && okIdem)
  where
    runVariant env want (label, selected) = do
      case runMstgPipeline env selected raw of
        Left errs -> do
          putStrLn ("FAIL " ++ name ++ " [" ++ label ++ "] lint: " ++ show (take 1 errs))
          return False
        Right optimized -> case evalEntry optimized entry args of
          Left err -> do
            putStrLn ("FAIL " ++ name ++ " [" ++ label ++ "] eval: " ++ err)
            return False
          Right (got, _) -> runCheck (name ++ " [" ++ label ++ "]") (got == want)
    checkModIdem env = case (runMstgPipeline env passes raw, runMstgPipeline env (passes ++ passes) raw) of
      (Right once, Right twice) -> runCheck (name ++ " [idempotent]") (once == twice)
      (Left errs, _) -> do
        putStrLn ("FAIL " ++ name ++ " [full] lint: " ++ show (take 1 errs))
        return False
      (_, Left errs) -> do
        putStrLn ("FAIL " ++ name ++ " [full-x2] lint: " ++ show (take 1 errs))
        return False

-- CLI pipe test through real conversions: in-process codec legs plus, when
-- @--mstg-opt@ names the built filter binary, a genuine
-- @jstg -> bmstg -> mstg -> opt -> bmstg -> jstg@ subprocess chain over a
-- real boot-archive module.

pipeChainTest :: Maybe FilePath -> [FilePath] -> MstgModule -> Check
pipeChainTest mstgOptBin bootPaths mm = do
  ok1 <- runCheck "pipe bmstg round-trip" (thawBinary (freezeBinary mm) == Right mm)
  ok2 <- runCheck "pipe mstg round-trip" (thawText (freezeText mm) == Right mm)
  ok3 <- case toJstgDoc mm of
    Left err -> hPutStrLn stderr err >> runCheck "pipe toJstgDoc" False
    Right _ -> runCheck "pipe toJstgDoc" True
  ok4 <- case (mstgOptBin, bootPaths) of
    (Just bin, first : _) -> runBinaryChain bin first
    _ -> runCheck "pipe binary chain (skipped, no --mstg-opt)" True
  return (ok1 && ok2 && ok3 && ok4)

runBinaryChain :: FilePath -> FilePath -> Check
runBinaryChain bin first = do
  input <- BS.readFile first
  -- Identity leg: zero passes must lift and lower back to the same doc.
  sameOut <- runOpt bin ["--in-format=jstg", "--out-format=jstg", "--passes="] input
  okSame <- case sameOut of
    Nothing -> return False
    Just jstg -> case utf8ToString jstg >>= parseJson >>= readAstDoc of
      Left err -> hPutStrLn stderr err >> runCheck "pipe identity leg parses" False
      Right doc -> do
        original <- loadJstgDoc first
        runCheck "pipe identity leg identical" (original == Just doc)
  -- Optimization chain: jstg -> bmstg -> mstg -> opt -> bmstg -> jstg.
  -- The optimized lowering is valid JSTG (parses, lifts, lints clean).
  stepOut <- runOpt bin ["--in-format=jstg", "--out-format=bmstg", "--passes="] input
  okChain <- case stepOut of
    Nothing -> return False
    Just bmstg -> do
      textOut <- runOpt bin ["--in-format=bmstg", "--out-format=mstg", "--passes="] bmstg
      case textOut of
        Nothing -> return False
        Just mstg -> do
          optOut <- runOpt bin ["--in-format=mstg", "--out-format=bmstg", "--passes=all", "--dmstg-lint"] mstg
          case optOut of
            Nothing -> return False
            Just bmstg2 -> do
              backOut <- runOpt bin ["--in-format=bmstg", "--out-format=jstg", "--passes="] bmstg2
              case backOut of
                Nothing -> return False
                Just jstg -> case utf8ToString jstg >>= parseJson >>= readAstDoc of
                  Left err -> hPutStrLn stderr err >> runCheck "pipe opt chain parses" False
                  Right doc -> case fromJstgDoc jvm25Profile doc of
                    Left err -> hPutStrLn stderr err >> runCheck "pipe opt chain lifts" False
                    Right lowered -> runCheck "pipe opt chain lints clean" (lintModule lowered == Right ())
  return (okSame && okChain)

loadJstgDoc :: FilePath -> IO (Maybe AstDoc)
loadJstgDoc path = do
  bytes <- BS.readFile path
  case utf8ToString bytes >>= parseJson >>= readAstDoc of
    Left err -> hPutStrLn stderr err >> return Nothing
    Right doc -> return (Just doc)

runOpt :: FilePath -> [String] -> BS.ByteString -> IO (Maybe BS.ByteString)
runOpt bin flags input = do
  (Just hin, Just hout, _, handle) <-
    createProcess (proc bin flags) {std_in = CreatePipe, std_out = CreatePipe, std_err = Inherit}
  hSetBinaryMode hin True
  hSetBinaryMode hout True
  BS.hPut hin input
  hClose hin
  output <- BS.hGetContents hout
  -- Force the lazy bytes before waiting: otherwise the child can block
  -- on a full pipe while the parent blocks on the child.
  _ <- evaluate (BS.length output)
  hClose hout
  code <- waitForProcess handle
  case code of
    ExitSuccess -> return (Just output)
    _ -> hPutStrLn stderr ("mstg-opt exited: " ++ show code) >> return Nothing

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let bootOverride = flagValue "--boot" args
      mstgOptBin = flagValue "--mstg-opt" args
  limit <- parseLimit (flagValue "--limit" args)
  putStrLn "== MSTG 3.0 Phase 0 checks =="
  -- A. Synthetic codec round-trips.
  okA1 <- runCheck "codec synthetic binary identity" (thawBinary (freezeBinary allNodesModule) == Right allNodesModule)
  okA2 <- runCheck "codec synthetic text identity" (thawText (freezeText allNodesModule) == Right allNodesModule)
  okA3 <- runCheck "codec synthetic binary determinism" (freezeBinary allNodesModule == freezeBinary allNodesModule)
  okA4 <- runCheck "codec synthetic text determinism" (freezeText allNodesModule == freezeText allNodesModule)
  okA5 <- runCheck "lint synthetic all-nodes clean" (lintModule allNodesModule == Right ())
  okA6 <- case toJstgDoc allNodesModule of
    Left err -> runCheck ("lower synthetic all-nodes (" ++ err ++ ")") False
    Right _ -> runCheck "lower synthetic all-nodes" True
  -- B. Real boot-archive modules.
  bootPaths <- listBootModules bootOverride
  let bootList = either (const []) id bootPaths
  okB <- case bootPaths of
    Left err -> runCheck ("boot modules listed (" ++ err ++ ")") False
    Right paths -> do
      let selected = take limit paths
      putStrLn ("boot modules selected: " ++ show (length selected) ++ " of " ++ show (length paths))
      okCount <- runCheck "boot module count >= 25" (length selected >= 25)
      loaded <- loadJstgModules selected
      let parsed = [(path, doc) | (path, Right doc) <- loaded]
          rejected = [(path, err) | (path, Left err) <- loaded]
      mapM_ (\(path, err) -> hPutStrLn stderr ("  skip (pinned JSTG reader bound): " ++ path ++ ": " ++ take 80 err)) rejected
      okParse <- runCheck ("boot modules parse (" ++ show (length parsed) ++ "/" ++ show (length selected) ++ ", need >= 25)") (length parsed >= 25)
      lifted <- mapM (liftModule jvm25Profile) parsed
      let good = [doc | (_, Just doc) <- lifted]
          aligned = [(path, doc, mm) | ((path, doc), (_, Just mm)) <- zip parsed lifted]
      okLift <- runCheck "boot modules lift" (length good == length parsed)
      okRound <- checkRealRoundTrips good
      okLint <- checkRealLint good
      okBridge <- checkBridgeIdentity aligned
      okLower <- checkRealLower good
      okOpt <- checkRealOpt good
      okBootMeta <- checkBootMetamorphic good
      return (okCount && okParse && okLift && okRound && okLint && okBridge && okLower && okOpt && okBootMeta)
  -- C. Negative lint tests.
  okC1 <- runCheck "lint rejects slice capture" (hasMessage "captured in heap closure" (lintErrors negSliceEscape))
  okC2 <- runCheck "lint rejects slice across call" (hasMessage "suspending/allocating" (lintErrors negSliceCall))
  okC3 <- runCheck "lint rejects arity mismatch" (hasMessage "disagrees with field count" (lintErrors negArity))
  okC4 <- runCheck "lint rejects unbound var" (hasMessage "unbound variable" (lintErrors negUnbound))
  okC5 <- runCheck "lint rejects depth 66" (hasMessage "maxDepth" (lintErrors negDepth))
  okC6 <- runCheck "lint rejects negative charge" (hasMessage "non-negative" (lintErrors negCharge))
  okC7 <- runCheck "lint rejects hole escape" (hasMessage "hole" (lintErrors negHole))
  -- D. Semantic equivalence across pipelines.
  let passes = defaultPipeline
  okD1 <- checkEquiv "fib" fibModule fibIdent [VInt 20] passes
  okD2 <- checkEquiv "mapInc" mapIncModule mapIncIdent [testList [1, 2, 3]] passes
  okD3 <- checkEquiv "virtualPairSum" virtualPairModule sumPairIdent [] passes
  okD4 <- checkEquiv "knownCaseFold" knownCaseModule (g "eval1") [] passes
  okD5 <- checkDiamond passes
  okD6 <- checkEquiv "selectorProj" selectorModule (g "proj") [] passes
  okD7 <- checkEquiv "chargeCoalesce" chargeModule (g "c") [] passes
  okD8 <- checkEquiv "keepBinder" keepBinderModule keepBinderIdent [] passes
  okD9 <- checkEquiv "wideUnboxed" wideUnboxedModule (g "wide") [] passes
  -- E. Expected values (oracle pins).
  okE1 <- runCheck "fib20 == 6765" (evalModule fibModule fibIdent [VInt 20] == Right (VInt 6765))
  okE2 <- runCheck "mapInc [1,2,3]" (evalModuleNF mapIncModule mapIncIdent [testList [1, 2, 3]] == Right (testList [2, 3, 4]))
  okE3 <- runCheck "virtualPairSum == 7" (evalModule virtualPairModule sumPairIdent [] == Right (VInt 7))
  okE4 <- runCheck "knownCaseFold == 3" (evalModule knownCaseModule (g "eval1") [] == Right (VInt 3))
  okE5 <- runCheck "selectorProj == 4" (evalModule selectorModule (g "proj") [] == Right (VInt 4))
  okE6 <- runCheck "keepBinder == 3" (evalModule keepBinderModule keepBinderIdent [] == Right (VInt 3))
  okE7 <- runCheck "wideUnboxed 9 fields" (evalModule wideUnboxedModule (g "wide") [] == Right (VCon wideConIdent (map VInt ([1 .. 9] :: [Integer]))))
  -- F. Pipe chain on synthetic fib module.
  okF <- pipeChainTest mstgOptBin bootList fibModule
  -- G. General Mstg2Mstg passes (Track H slice 3): positive rewrites,
  -- fail-closed negatives, lint invariance, and eval equivalence.
  okG1 <- checkLambdaLift
  okG2 <- checkLambdaLiftNegative
  okG3 <- checkContify
  okG4 <- checkContifyNegative
  okG5 <- checkFusionProd
  okG6 <- checkFusionSink
  okG7 <- checkFusionNegative
  okG8 <- checkWorkerTier
  okG9 <- checkWorkerTierNegatives
  okG10 <- checkGeneralEquiv
  okG11 <- checkGeneralLint
  -- H. Phase-2 perf metamorphic fuzzing: -O0/-O1/-O2 equality under
  -- bounded step budgets (INV-QUAL-003).
  okH <- checkOptMetamorphic
  -- J. Blackhole/thunk-sharing parity across -O0/-O1/-O2 (w280-s6c).
  okJ <- checkSharingParity
  let allOk =
        [ okA1, okA2, okA3, okA4, okA5, okA6, okB
        , okC1, okC2, okC3, okC4, okC5, okC6, okC7
        , okD1, okD2, okD3, okD4, okD5, okD6, okD7, okD8, okD9
        , okE1, okE2, okE3, okE4, okE5, okE6, okE7, okF
        , okG1, okG2, okG3, okG4, okG5, okG6, okG7, okG8, okG9, okG10, okG11
        , okH, okJ
        ]
  putStrLn (show (length (filter id allOk)) ++ "/" ++ show (length allOk) ++ " check groups green")
  if and allOk then exitSuccess else exitFailure

-- | Total @--limit@ parse: absent means unbounded, malformed input is
-- refused on stderr with a nonzero exit instead of a 'read' crash.
parseLimit :: Maybe String -> IO Int
parseLimit Nothing = return maxBound
parseLimit (Just text) = case readMaybe text of
  Just n -> return n
  Nothing -> do
    hPutStrLn stderr ("mstg-check: bad --limit value: " ++ text)
    exitFailure

flagValue :: String -> [String] -> Maybe String
flagValue _ [] = Nothing
flagValue flag (x : rest) = case break (== '=') x of
  (name, '=' : value) | name == flag -> Just value
  _ | x == flag -> case rest of
    (value : _) | not (isFlag value) -> Just value
    _ -> flagValue flag rest
  _ -> flagValue flag rest
  where
    isFlag text = take 1 text == "-"

liftModule :: TargetProfile -> (FilePath, AstDoc) -> IO (FilePath, Maybe MstgModule)
liftModule profile (path, doc) = case fromJstgDoc profile doc of
  Left err -> do
    putStrLn ("FAIL lift " ++ path ++ ": " ++ err)
    return (path, Nothing)
  Right mm -> return (path, Just mm)

checkRealRoundTrips :: [MstgModule] -> Check
checkRealRoundTrips mods = do
  let badBin = [mstgName mm | mm <- mods, thawBinary (freezeBinary mm) /= Right mm]
      badText = [mstgName mm | mm <- mods, thawText (freezeText mm) /= Right mm]
      badDet = [mstgName mm | mm <- mods, freezeBinary mm /= freezeBinary mm]
  ok1 <- runCheck ("real binary round-trip (" ++ show (length mods - length badBin) ++ "/" ++ show (length mods) ++ ")") (null badBin)
  ok2 <- runCheck ("real text round-trip (" ++ show (length mods - length badText) ++ "/" ++ show (length mods) ++ ")") (null badText)
  ok3 <- runCheck "real binary determinism" (null badDet)
  mapM_ (\name -> hPutStrLn stderr ("  mismatch: " ++ name)) (take 5 (badBin ++ badText))
  return (ok1 && ok2 && ok3)

checkRealLint :: [MstgModule] -> Check
checkRealLint mods = do
  let bad = [(mstgName mm, take 2 (lintErrors mm)) | mm <- mods, lintModule mm /= Right ()]
  mapM_ (\(name, errs) -> hPutStrLn stderr ("  lint: " ++ name ++ " " ++ show errs)) (take 5 bad)
  runCheck ("real modules lint-clean (" ++ show (length mods - length bad) ++ "/" ++ show (length mods) ++ ")") (null bad)

checkBridgeIdentity :: [(FilePath, AstDoc, MstgModule)] -> Check
checkBridgeIdentity triples = do
  let bad = [(path, err) | (path, doc, mm) <- triples, Left err <- [bridgeRoundTrip doc mm]]
  mapM_ (\(path, err) -> hPutStrLn stderr ("  bridge: " ++ path ++ " " ++ err)) (take 5 bad)
  runCheck ("bridge -O0 identity (" ++ show (length triples - length bad) ++ "/" ++ show (length triples) ++ ")") (null bad)
  where
    bridgeRoundTrip doc mm = case toJstgDoc mm of
      Left err -> Left err
      Right doc2
        | doc2 == doc -> Right ()
        | otherwise -> Left "lowered doc differs"

checkRealLower :: [MstgModule] -> Check
checkRealLower mods = do
  let bad = [mstgName mm | mm <- mods, isLeft (toJstgDoc mm)]
  runCheck ("real modules lower (" ++ show (length mods - length bad) ++ "/" ++ show (length mods) ++ ")") (null bad)
  where
    isLeft (Left _) = True
    isLeft _ = False

checkRealOpt :: [MstgModule] -> Check
checkRealOpt mods = do
  let env = defaultOptEnv jvm25Profile
      bad = [(mstgName mm, detail (runMstgPipeline env defaultPipeline mm)) | mm <- mods, isBad (runMstgPipeline env defaultPipeline mm)]
      isBad (Left _) = True
      isBad (Right optimized) = lintModule optimized /= Right ()
      detail (Left errs) = "pipeline lint: " ++ show (take 1 errs)
      detail (Right optimized) = case lintModule optimized of
        Left errs -> "post lint: " ++ show (take 1 errs)
        Right () -> "clean"
  mapM_ (\(name, why) -> hPutStrLn stderr ("  opt: " ++ name ++ " " ++ why)) (take 8 bad)
  badIdem <- fmap concat (mapM (checkIdem env) (take 25 mods))
  mapM_ (hPutStrLn stderr . ("  idempotence: " ++)) (take 5 badIdem)
  ok <- runCheck ("real modules optimize+lint (" ++ show (length mods - length bad) ++ "/" ++ show (length mods) ++ ")") (null bad)
  ok2 <- runCheck "real modules pipeline idempotent (sample 25)" (null badIdem)
  return (ok && ok2)
  where
    checkIdem env mm = case runMstgPipeline env defaultPipeline mm of
      Left _ -> return []
      Right once -> case runMstgPipeline env defaultPipeline once of
        Left _ -> return [mstgName mm ++ " second run failed"]
        Right twice
          | twice == once -> return []
          | otherwise -> return [mstgName mm]

checkDiamond :: [MstgToDo] -> Check
checkDiamond passes = do
  rawVal <- expectRight "diamond raw eval" (evalEntry diamondModule (g "d") [])
  case rawVal of
    Nothing -> return False
    Just (want, forces) -> do
      okShare <- runCheck "diamond shares (1 force)" (want == VInt 400 && forces == 1)
      let env = defaultOptEnv (targetProfileFor (mstgTarget diamondModule))
      results <- mapM (runVariant want env) variants
      return (okShare && and results)
  where
    variants = ("0 passes", []) : [(passName p, [p]) | p <- passes] ++ [("full", passes), ("full-x2", passes ++ passes)]
    runVariant want env (label, selected) = do
      case runMstgPipeline env selected diamondModule of
        Left errs -> do
          putStrLn ("FAIL diamond [" ++ label ++ "] lint: " ++ show (take 1 errs))
          return False
        Right optimized -> case evalEntry optimized (g "d") [] of
          Left err -> do
            putStrLn ("FAIL diamond [" ++ label ++ "] eval: " ++ err)
            return False
          Right (got, forces) -> runCheck ("diamond [" ++ label ++ "]") (got == want && forces == 1)

-- J. Sharing parity (w280-s6c): -O0/-O1/-O2 must preserve thunk-update
-- (blackhole-sharing) counts, never duplicating expensive thunk work
-- across 'MCase' arms. Values alone cannot see duplication, so every
-- case asserts 'sharingParity' force equality, not just 'evalModule'.

checkSharingParity :: Check
checkSharingParity = do
  oks <- mapM checkShareCase shareCases
  okBlackhole <- checkBlackholeParity
  let dupParity = sharingParity diamondModule dupDiamondModule (g "d") []
      mixedParity = sharingParity diamondModule blackholeModule (g "d") []
  okDup <- runCheck "sharingParity rejects duplicated thunk (1 vs 2 forces)"
    (dupParity == SharingParity 1 2 True False && not (sharingPreserved diamondModule dupDiamondModule (g "d") []))
  okMixed <- runCheck "sharingParity rejects one-sided failure" (not (spPreserved mixedParity))
  return (and oks && okBlackhole && okDup && okMixed)
  where
    shareCases =
      [ ("diamond", diamondModule, g "d", VInt 400)
      , ("caseArm", caseArmModule, g "caseShare", VInt 400)
      , ("cafCase", cafCaseModule, g "cafShare", VInt 84)
      ]
    checkShareCase (name, raw, entry, want) = do
      let env = defaultOptEnv (targetProfileFor (mstgTarget raw))
      results <- mapM (runLevel env) allOptLevels
      okRaw <- runCheck ("sharingParity " ++ name ++ " raw value+1 force")
        (evalModuleCount raw entry [] == Right (want, 1))
      return (okRaw && and results)
      where
        runLevel env level = case runMstgPipeline env (optLevelPipeline level) raw of
          Left errs -> do
            putStrLn ("FAIL sharingParity " ++ name ++ " [" ++ optLevelLabel level ++ "] lint: " ++ show (take 1 errs))
            return False
          Right optimized -> do
            let parity = sharingParity raw optimized entry []
            runCheck ("sharingParity " ++ name ++ " [" ++ optLevelLabel level ++ "] forces preserved")
              (parity == SharingParity 1 1 True True && evalModule optimized entry [] == Right want)
    checkBlackholeParity = do
      let env = defaultOptEnv (targetProfileFor (mstgTarget blackholeModule))
          rawFailsBlackhole = case evalModuleCount blackholeModule (g "loopX") [] of
            Left (EvalError msg) -> "blackhole" `isInfixOf` msg
            Right _ -> False
      okRaw <- runCheck "sharingParity blackhole raw fails closed (blackhole)" rawFailsBlackhole
      case runMstgPipeline env (optLevelPipeline Opt2) blackholeModule of
        Left errs -> do
          putStrLn ("FAIL sharingParity blackhole [-O2] lint: " ++ show (take 1 errs))
          return False
        Right optimized -> do
          let parity = sharingParity blackholeModule optimized (g "loopX") []
          okOpt <- runCheck "sharingParity blackhole [-O2] identical failure (0 forces)"
            (parity == SharingParity 0 0 True True)
          return (okRaw && okOpt)

hasMessage :: String -> [LintError] -> Bool
hasMessage sub = any (\err -> sub `isInfixOf` lintMessage err || sub `isInfixOf` lintScope err)

-- G. General-pass helpers and checks.

-- | Run one pass under lint; @Left@ carries the first error.
applySingle :: MstgToDo -> MstgModule -> Either String MstgModule
applySingle pass mm = case runMstgPipeline (defaultOptEnv (targetProfileFor (mstgTarget mm))) [pass] mm of
  Left errs -> Left (show (take 1 errs))
  Right m2 -> Right m2

-- | Top-level binding count.
topBindCount :: MstgModule -> Int
topBindCount mm = sum [length binds | MBindGroup _ binds <- mstgItems mm]

-- | Every expression in the module (top-level bodies and nested).
allExprs :: MstgModule -> [MstgExpr]
allExprs mm = concatMap itemExprs (mstgItems mm)
  where
    itemExprs (MBindGroup _ binds) = concatMap bindExprs binds
    itemExprs (MStringItem _ _) = []
    bindExprs (MstgBind _ rhs) = rhsExprs rhs
    rhsExprs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> body : nestedExprs body
      MThunk body -> body : nestedExprs body
      MSingleEntry body -> body : nestedExprs body
      _ -> []
    nestedExprs expr = case expr of
      MCase scrut _ _ alts -> nestedExprs scrut ++ concatMap (\(MstgAlt _ _ rhs) -> rhs : nestedExprs rhs) alts
      MLet _ binds body -> concatMap bindExprs binds ++ [body] ++ nestedExprs body
      MLetNoEscape _ binds body -> concatMap bindExprs binds ++ [body] ++ nestedExprs body
      MTick _ body -> nestedExprs body
      MSpeculativeEval _ fast fallback -> nestedExprs fast ++ nestedExprs fallback
      MTmcLoop _ _ nil _ _ _ -> nestedExprs nil
      MSimdCountedLoop _ _ _ body -> nestedExprs body
      MChargeBytes _ body -> nestedExprs body
      _ -> []

hasNoEscapeMod :: MstgModule -> Bool
hasNoEscapeMod mm = any isNoEscape (allExprs mm)
  where
    isNoEscape (MLetNoEscape _ _ _) = True
    isNoEscape _ = False

hasDirectCallMod :: MstgModule -> Bool
hasDirectCallMod mm = any isDirect (allExprs mm)
  where
    isDirect (MDirectCall _ _ _) = True
    isDirect _ = False

-- | Count 'MLet' nodes anywhere (join points use 'MLetNoEscape').
countMLet :: MstgModule -> Int
countMLet mm = length [() | MLet _ _ _ <- allExprs mm]

checkLambdaLift :: Check
checkLambdaLift = do
  lifted <- expectRight "lambdaLift runs" (applySingle passLambdaLift llModule)
  case lifted of
    Nothing -> return False
    Just m2 -> do
      okLint <- runCheck "lambdaLift lints clean" (lintModule m2 == Right ())
      okHoist <- runCheck "lambdaLift hoists one worker" (topBindCount m2 == topBindCount llModule + 1)
      okNoLet <- runCheck "lambdaLift drops the local let" (countMLet m2 == 0)
      okEval <- runCheck "lambdaLift llApply 3 4 == 7" (evalModule m2 llApplyIdent [VInt 3, VInt 4] == Right (VInt 7))
      return (okLint && okHoist && okNoLet && okEval)

checkLambdaLiftNegative :: Check
checkLambdaLiftNegative = do
  lifted <- expectRight "lambdaLiftNegative runs" (applySingle passLambdaLift llUnsatModule)
  case lifted of
    Nothing -> return False
    Just m2 -> do
      okSame <- runCheck "lambdaLiftNegative unchanged" (m2 == llUnsatModule)
      okLint <- runCheck "lambdaLiftNegative lints clean" (lintModule m2 == Right ())
      return (okSame && okLint)

checkContify :: Check
checkContify = do
  looped <- expectRight "contify runs" (applySingle passContify contModule)
  mutual <- expectRight "contify mutual runs" (applySingle passContify evodModule)
  case (looped, mutual) of
    (Just m2, Just m3) -> do
      okLint <- runCheck "contify lints clean" (lintModule m2 == Right () && lintModule m3 == Right ())
      okJoin <- runCheck "contify marks join points" (hasNoEscapeMod m2 && hasNoEscapeMod m3)
      okEval <- runCheck "contify contLoop 5 0 == 5" (evalModule m2 contLoopIdent [VInt 5, VInt 0] == Right (VInt 5))
      okMutual <- runCheck "contify evod 10 == 1" (evalModule m3 evodIdent [VInt 10] == Right (VInt 1))
      return (okLint && okJoin && okEval && okMutual)
    _ -> return False

checkContifyNegative :: Check
checkContifyNegative = do
  m2 <- expectRight "contifyNegative runs" (applySingle passContify contNonTailModule)
  case m2 of
    Nothing -> return False
    Just m2b -> do
      okSame <- runCheck "contifyNegative unchanged" (m2b == contNonTailModule)
      okLint <- runCheck "contifyNegative lints clean" (lintModule m2b == Right ())
      okEval <- runCheck "contifyNegative evaluates to 10" (evalModule m2b contNonTailIdent [] == Right (VInt 10))
      return (okSame && okLint && okEval)

checkFusionProd :: Check
checkFusionProd = do
  m2 <- expectRight "fusionProd runs" (applySingle passStrictFusion fusR1Module)
  case m2 of
    Nothing -> return False
    Just m2b -> do
      okLint <- runCheck "fusionProd lints clean" (lintModule m2b == Right ())
      okInline <- runCheck "fusionProd inlines the producer" (countMLet m2b == 0)
      okEval <- runCheck "fusionProd evaluates to 7" (evalModule m2b fusedIdent [] == Right (VInt 7))
      return (okLint && okInline && okEval)

checkFusionSink :: Check
checkFusionSink = do
  m2 <- expectRight "fusionSink runs" (applySingle passStrictFusion fusR2Module)
  case m2 of
    Nothing -> return False
    Just m2b -> do
      okLint <- runCheck "fusionSink lints clean" (lintModule m2b == Right ())
      okSink <- runCheck "fusionSink pushes the seed into one branch" (countMLet m2b == 1)
      okNil <- runCheck "fusionSink [] == 0" (evalModule m2b sunkIdent [testList []] == Right (VInt 0))
      okCons <- runCheck "fusionSink [5] == 5" (evalModule m2b sunkIdent [testList [5]] == Right (VInt 5))
      return (okLint && okSink && okNil && okCons)

checkFusionNegative :: Check
checkFusionNegative = do
  m2 <- expectRight "fusionNegative runs" (applySingle passStrictFusion diamondModule)
  case m2 of
    Nothing -> return False
    Just m2b -> do
      okSame <- runCheck "fusionNegative unchanged on shared thunk" (m2b == diamondModule)
      okLint <- runCheck "fusionNegative lints clean" (lintModule m2b == Right ())
      return (okSame && okLint)

checkWorkerTier :: Check
checkWorkerTier = do
  single <- expectRight "workerTier runs" (applySingle passGeneralWorkerTier workerModule)
  mutual <- expectRight "workerTier mutual runs" (applySingle passGeneralWorkerTier workerMutModule)
  case (single, mutual) of
    (Just m2, Just m3) -> do
      okLint <- runCheck "workerTier lints clean" (lintModule m2 == Right () && lintModule m3 == Right ())
      okMark <- runCheck "workerTier marks direct workers" (hasDirectCallMod m2 && hasDirectCallMod m3)
      okLanes <- runCheck "workerTier carries scalar result lanes" (directLanesOk m2 && directLanesOk m3)
      okEval <- runCheck "workerTier workerMain == 42" (evalModule m2 workerMainIdent [] == Right (VInt 42))
      okMutual <- runCheck "workerTier workerMutMain == 1" (evalModule m3 workerMutMainIdent [] == Right (VInt 1))
      return (okLint && okMark && okLanes && okEval && okMutual)
    _ -> return False
  where
    directLanesOk mm = all (== [intR]) [reps | MDirectCall _ _ reps <- allExprs mm]

checkWorkerTierNegatives :: Check
checkWorkerTierNegatives = do
  foreigned <- expectRight "workerTierForeign runs" (applySingle passGeneralWorkerTier workerForeignModule)
  unsat <- expectRight "workerTierUnsat runs" (applySingle passGeneralWorkerTier workerUnsatModule)
  mapped <- expectRight "workerTier lifted runs" (applySingle passGeneralWorkerTier mapIncModule)
  case (foreigned, unsat, mapped) of
    (Just m2, Just m3, Just m4) -> do
      okForeign <- runCheck "workerTierForeign unchanged" (m2 == workerForeignModule)
      okUnsat <- runCheck "workerTierUnsat unchanged" (m3 == workerUnsatModule)
      okLifted <- runCheck "workerTier leaves lifted workers alone" (not (hasDirectCallMod m4))
      okLint <- runCheck "workerTierNegatives lint clean" (lintModule m2 == Right () && lintModule m3 == Right ())
      return (okForeign && okUnsat && okLifted && okLint)
    _ -> return False

checkGeneralEquiv :: Check
checkGeneralEquiv = do
  let passes = defaultPipeline
  ok1 <- checkEquiv "genLambdaLift" llModule llApplyIdent [VInt 3, VInt 4] passes
  ok2 <- checkEquiv "genContify" contModule contLoopIdent [VInt 5, VInt 0] passes
  ok3 <- checkEquiv "genContifyMutual" evodModule evodIdent [VInt 10] passes
  ok4 <- checkEquiv "genFusionProd" fusR1Module fusedIdent [] passes
  ok5 <- checkEquiv "genFusionSink" fusR2Module sunkIdent [testList [5]] passes
  ok6 <- checkEquiv "genWorker" workerModule workerMainIdent [] passes
  ok7 <- checkEquiv "genWorkerMutual" workerMutModule workerMutMainIdent [] passes
  return (ok1 && ok2 && ok3 && ok4 && ok5 && ok6 && ok7)

checkGeneralLint :: Check
checkGeneralLint = runCheck "general fixtures lint clean" (all (== Right ()) (map lintModule fixtures))
  where
    fixtures =
      [ llModule, llUnsatModule, contModule, evodModule, contNonTailModule
      , fusR1Module, fusR2Module, workerModule, workerMutModule
      , workerForeignModule, workerUnsatModule
      ]

-- H. Opt-level metamorphic harness (INV-QUAL-003).

-- | Pass pipeline per tier: @-O0@ is the identity reference, @-O1@
-- the cheap peephole/CSE/selector subset, @-O2@ the full pipeline.
optLevelPipeline :: OptLevel -> [MstgToDo]
optLevelPipeline Opt0 = []
optLevelPipeline Opt1 =
  [passPeephole, passLocalCse, passSingleEntrySelector, passVirtualCon, passChargeCoalesce]
optLevelPipeline Opt2 = defaultPipeline

-- | Bounded step budget shared by every metamorphic case.
metaBudget :: Int
metaBudget = 1000000

data MetaCase = MetaCase
  { mcName :: String
  , mcModule :: MstgModule
  , mcEntry :: MstgIdent
  , mcArgs :: [EvalValue]
  , mcDeep :: Bool
  }

-- | Arithmetic (fib, known-case fold), loop (contified countdown,
-- list map) and closure (lambda-lifted adder, worker tier) corpora.
metaCases :: [MetaCase]
metaCases =
  [ MetaCase "arith-fib" fibModule fibIdent [VInt 18] False
  , MetaCase "arith-known" knownCaseModule (g "eval1") [] False
  , MetaCase "loop-cont" contModule contLoopIdent [VInt 7, VInt 0] False
  , MetaCase "loop-map" mapIncModule mapIncIdent [testList [1, 2, 3, 4]] True
  , MetaCase "closure-lift" llModule llApplyIdent [VInt 3, VInt 4] False
  , MetaCase "closure-worker" workerModule workerMainIdent [] False
  ]

evalMeta :: Bool -> Int -> MstgModule -> MstgIdent -> [EvalValue] -> Either EvalError (EvalValue, Int, Int)
evalMeta True budget mm entry args = evalModuleNFBoundedCount budget mm entry args
evalMeta False budget mm entry args = evalModuleBoundedCount budget mm entry args

isMetaLeft :: Either a b -> Bool
isMetaLeft (Left _) = True
isMetaLeft _ = False

checkOptMetamorphic :: Check
checkOptMetamorphic = do
  okLabels <- runCheck "meta opt labels -O0/-O1/-O2"
    (map optLevelLabel allOptLevels == ["-O0", "-O1", "-O2"])
  okCounts <- runCheck "meta opt pass counts (0/5/full)"
    (map (length . optLevelPipeline) allOptLevels == [0, 5, length defaultPipeline]
       && length defaultPipeline > 5)
  oks <- mapM checkMetaCase metaCases
  okNeg0 <- runCheck "meta budget 0/-1 fails closed"
    (all isMetaLeft [evalMeta (mcDeep c) b (mcModule c) (mcEntry c) (mcArgs c) | c <- metaCases, b <- [0, -1]])
  okNegTiny <- runCheck "meta tiny budget fails closed (fib)"
    (isMetaLeft (evalModuleBounded 1 fibModule fibIdent [VInt 18]))
  return (okLabels && okCounts && and oks && okNeg0 && okNegTiny)
  where
    checkMetaCase :: MetaCase -> Check
    checkMetaCase mc = do
      let env = defaultOptEnv (targetProfileFor (mstgTarget (mcModule mc)))
      let results = map (runMetaLevel env mc) allOptLevels
      case collectRights results of
        Left err -> runCheck ("meta " ++ mcName mc ++ " eval: " ++ show err) False
        Right vals -> do
          let same = case vals of
                [] -> False
                ((ref, _) : _) -> all (\(v, steps) -> v == ref && steps <= metaBudget) vals
          runCheck ("meta " ++ mcName mc ++ " -O0=-O1=-O2 within budget") same

collectRights :: [Either String a] -> Either String [a]
collectRights [] = Right []
collectRights (Left err : _) = Left err
collectRights (Right val : rest) = case collectRights rest of
  Left err -> Left err
  Right vals -> Right (val : vals)

runMetaLevel :: MstgOptEnv -> MetaCase -> OptLevel -> Either String (EvalValue, Int)
runMetaLevel env c level = case runMstgPipeline env (optLevelPipeline level) (mcModule c) of
  Left errs -> Left (optLevelLabel level ++ " lint: " ++ show (take 1 errs))
  Right optimized -> case evalMeta (mcDeep c) metaBudget optimized (mcEntry c) (mcArgs c) of
    Left err -> Left (optLevelLabel level ++ " eval: " ++ show err)
    Right (val, _, steps) -> Right (val, steps)

-- I. Boot-corpus metamorphic sweep (w279-s6c, INV-QUAL-003): every
-- lifted real module must lint clean at -O0/-O1/-O2, and the first
-- few nullary top-level entries must evaluate identically at -O0
-- (raw) and -O2 (full pipeline) under a bounded fuel budget.
-- Entries that fail closed at both tiers (foreign calls, machine
-- slices, blackholes, fuel exhaustion) are recorded skips, never
-- hangs: every evaluation is 'evalModuleBoundedCount'-capped, and
-- global CAFs are memoized in 'MstgEval', so shared boot-module
-- graphs stay linear instead of re-evaluating per reference.

-- | Per-entry fuel cap for the boot sweep: large enough for the
-- finite CAF projections in boot modules, small enough that a
-- diverging entry fails closed in well under a second.
bootMetaBudget :: Int
bootMetaBudget = 100000

-- | Nullary entries tried per boot module (deterministic prefix).
bootMetaEntries :: Int
bootMetaEntries = 3

bootMetaEval :: MstgModule -> MstgIdent -> Either EvalError (EvalValue, Int, Int)
bootMetaEval mm entry = evalModuleBoundedCount bootMetaBudget mm entry []

-- | @-O0 == -O2@ for one entry: equal values when both tiers
-- produce one; a one-sided value is a failure unless the raw tier
-- alone exhausted fuel (its step count legitimately exceeds the
-- optimized tier's at the same cap).
bootMetaAgree :: Either EvalError (EvalValue, Int, Int) -> Either EvalError (EvalValue, Int, Int) -> Bool
bootMetaAgree (Right (v0, _, _)) (Right (v2, _, _)) = v0 == v2
bootMetaAgree (Right _) (Left _) = False
bootMetaAgree (Left (EvalError msg)) (Right _) = "fuel exhausted" `isInfixOf` msg
bootMetaAgree (Left _) (Left _) = True

checkBootMetamorphic :: [MstgModule] -> Check
checkBootMetamorphic mods = do
  let env = defaultOptEnv jvm25Profile
      tierOf level mm = case runMstgPipeline env (optLevelPipeline level) mm of
        Left errs -> Left (optLevelLabel level ++ " " ++ show (take 1 errs))
        Right m2
          | lintModule m2 == Right () -> Right m2
          | otherwise -> Left (optLevelLabel level ++ " post-lint")
      tiers = [(mm, tierOf Opt1 mm, tierOf Opt2 mm) | mm <- mods]
      lintBad =
        [ mstgName mm
        | (mm, t1, t2) <- tiers
        , isMetaLeft t1 || isMetaLeft t2
        ]
      pairs = [(mm, either (const mm) id t2) | (mm, _, t2) <- tiers]
      results =
        [ (mm, entry, r0, r2)
        | (mm, o2) <- pairs
        , entry <- take bootMetaEntries (nullaryEntries mm)
        , let r0 = bootMetaEval mm entry
        , let r2 = bootMetaEval o2 entry
        ]
      tried = [(mm, entry) | (mm, entry, _, _) <- results]
      evalBad =
        [ mstgName mm ++ ":" ++ miName entry
        | (mm, entry, r0, r2) <- results
        , not (bootMetaAgree r0 r2)
        ]
      evalOk = length [() | (_, _, r0@(Right _), r2) <- results, bootMetaAgree r0 r2]
  mapM_ (hPutStrLn stderr . ("  boot-meta lint: " ++)) (take 5 lintBad)
  mapM_ (hPutStrLn stderr . ("  boot-meta eval: " ++)) (take 5 evalBad)
  okLint <- runCheck
    ("boot-meta lint -O0=-O1=-O2 (" ++ show (length mods - length lintBad) ++ "/" ++ show (length mods) ++ ")")
    (null lintBad && all (\mm -> lintModule mm == Right ()) mods)
  okEval <- runCheck
    ("boot-meta eval -O0==-O2 bounded (ok " ++ show evalOk ++ ", tried " ++ show (length tried) ++ ")")
    (null evalBad)
  return (okLint && okEval)

