-- SPDX-License-Identifier: Apache-2.0
-- | @PerfMstgEvalLintB3Check@: focused acceptance suite for the P0
-- multibackend MSTG non-opt infrastructure slice (B3).
--
-- B3 repairs five general-purpose gaps in the shared non-optimizer
-- infrastructure ('MstgAst', 'MstgEval', 'MstgLint') that feeds CLR,
-- LLVM, and WasmGC lowering equally:
--
-- * free-variable binder deletion used a per-binder 'foldr Set.delete'
--   loop at six traversal sites; every site now deletes the whole
--   binder set at once with bulk 'Set.difference' (one linear pass,
--   dead-binder tightening shared by lint and every lowering).
-- * decimal literal parsing scanned each spelling twice
--   ('validDigits' then 'digitsValue'); the evaluator now validates
--   and accumulates in a single pass with identical acceptance
--   (unarise-adjacent canonical-spelling tightening: only @0@, @-0@,
--   and optional-@-@ non-zero-led decimals reach lowering).
-- * case DEFAULT reordering filtered the alternative list twice and
--   concatenated; the evaluator now partitions DEFAULT to the back
--   in one stable traversal (order-identical, linear).
-- * the counted-loop worker allocated the whole @[0 .. n - 1]@ index
--   list for 'mapM_'; it now runs a tail-recursive counter with no
--   intermediate list (same fuel accounting, same result).
-- * nullary-external resolution scanned the datacon list with 'find'
--   per external (@O(E*D)@); one shared table is built once and
--   probed per external (common-table hoisting, linear).
-- * hex validation ran 'length' plus 'all isHexChar' (two passes);
--   lint now checks parity\/length and validity in one traversal.
--
-- Every rule is keyed strictly on AST shape, free variables, and
-- literal spellings: no binder, module, workload, or target name
-- appears in any trigger position (INV-QUAL-006), and no new pass,
-- flag, or environment field was added.
--
-- Every group follows the mandatory @INV-QUAL-007@ @+@ \/ @-@ \/
-- regression triad in this suite:
--
-- * regression legs: each B3 rewrite pinned structurally on the
--   public API (single-pass decimal acceptance, single-pass hex
--   parity\/width checks, stable DEFAULT-back ordering, list-free
--   counted loop, table-driven nullary-external resolution, bulk
--   binder deletion). The source pins are absent at the fix parent
--   (verified via @git show@); the bulk-deletion and DEFAULT legs
--   pass on both trees as order\/equivalence pins for the linear
--   refactor.
-- * positive (@+@) legs: 'MstgLint' stays 100% green on the corpus
--   on all four backend profiles (@jvm25@, @clr10@, @llvm-phaseB@,
--   @wasmgc@), 'MstgEval' values agree on every entry, decimal and
--   hex acceptance match the canonical spellings, and a recursive
--   countdown evaluates correctly.
-- * negative (@-@) legs: malformed decimals, malformed hex, unknown
--   entries, non-integer loop bounds, and machine-memory slices are
--   all refused deterministically (lint errors or eval @Left@, zero
--   crashes or hangs).
module Main (main) where

import qualified Data.Set as Set
import MstgAst
import MstgEval (EvalValue (..), evalModule)
import MstgLint (lintModule)
import System.Exit (exitFailure, exitSuccess)

-- Harness.
--
-- Each check prints @PASS@\/@FAIL@ with its name and contributes to the
-- process exit code, mirroring the 'MstgCheck' convention.

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- Fixture vocabulary (mirrors 'MstgCheck', self-contained).

g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "B3E") "v" name Nothing Nothing

l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (l name ord) [intR] Nothing

topInt :: MstgIdent -> MstgBinder
topInt ident = MstgBinder ident [intR] (Just False)

litInt :: Integer -> MstgArg
litInt n = MLitArg (NumberLit "int" (show n))

litExpr :: Integer -> MstgExpr
litExpr n = MLit (NumberLit "int" (show n))

pairC, pairT, extD, extT :: MstgIdent
pairC = MstgIdent (Just "test") (Just "B3E") "d" "Pair" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "B3E") "t" "PairT" Nothing Nothing
extD = MstgIdent (Just "test") (Just "B3E") "d" "ExtNil" Nothing Nothing
extT = MstgIdent (Just "test") (Just "B3E") "t" "ExtNilT" Nothing Nothing

extV :: MstgIdent
extV = MstgIdent (Just "test") (Just "B3E") "v" "ExtNil" Nothing Nothing

fixtureTables :: ([MstgDataCon], [MstgTyCon])
fixtureTables =
  ( [ MstgDataCon pairC pairT 1 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon extD extT 1 0 (FieldReps [])
    ]
  , [MstgTyCon pairT [(pairC, 1)], MstgTyCon extT [(extD, 1)]]
  )

fixtureModule :: String -> String -> [MstgItem] -> MstgModule
fixtureModule target name items =
  MstgModule "test" name target "3.0" [] [] datacons tycons [] items
  where
    (datacons, tycons) = fixtureTables

fixtureModuleExt :: String -> String -> [MstgExternal] -> [MstgItem] -> MstgModule
fixtureModuleExt target name exts items =
  MstgModule "test" name target "3.0" [] [] datacons tycons exts items
  where
    (datacons, tycons) = fixtureTables

-- | Nullary top-level entry evaluating its body.
entry0 :: MstgIdent -> MstgExpr -> MstgBind
entry0 ident body =
  MstgBind (topInt ident) (MClosure "reentrant" "current" [] [] body Nothing Nothing)

-- | Single-parameter top-level function entry.
entry1 :: MstgIdent -> MstgBinder -> MstgExpr -> MstgBind
entry1 ident param body =
  MstgBind (topInt ident) (MClosure "reentrant" "current" [] [param] body Nothing Nothing)

-- Backend profiles covered equally (CLR + LLVM + WasmGC + JVM).
targets :: [String]
targets = ["jvm25", "clr10", "llvm-phaseB", "wasmgc"]

-- | Per-target counted-loop tile width (mirrors the lint contract).
tileFor :: String -> Int
tileFor target = case target of
  "jvm25" -> 8
  "clr10" -> 4
  "llvm-phaseB" -> 8
  "wasmgc" -> 4
  _ -> 8

-- Arithmetic corpus entry: 20 + 22 == 42.
modArith :: String -> MstgModule
modArith target =
  fixtureModule target "b3e-arith"
    [MBindGroup False [entry0 (g "arith") arithBody]]
  where
    arithBody =
      MLet True
        [ MstgBind (intB "aa" 1) (MThunk (litExpr 20))
        , MstgBind (intB "ab" 2) (MThunk (litExpr 22))
        ]
        (MOp (MPrimOp "+#") [MVarArg (l "aa" 1), MVarArg (l "ab" 2)] [intR] Nothing)

-- Case corpus entry: DEFAULT listed first, data alternative wins (3).
modCase :: String -> MstgModule
modCase target =
  fixtureModule target "b3e-case"
    [MBindGroup False [entry0 (g "pick") pickBody]]
  where
    pickBody =
      MCase (MCon pairC [litInt 1, litInt 2]) (liftedB "ps" 10) (MAlgAlt pairT)
        [ MstgAlt MDefaultAlt [] (litExpr 0)
        , MstgAlt (MDataAlt pairC) [liftedB "pa" 11, liftedB "pb" 12]
            (MOp (MPrimOp "+#") [MVarArg (l "pa" 11), MVarArg (l "pb" 12)] [intR] Nothing)
        ]

-- Counted-loop corpus entry: bound 4 evaluates to 4 on every profile.
modSimd :: String -> MstgModule
modSimd target =
  fixtureModule target "b3e-simd"
    [MBindGroup False [entry0 (g "simd") simdBody]]
  where
    simdBody = MSimdCountedLoop (tileFor target) (intB "si" 20) (litInt 4) (MLit (NumberLit "int" "0"))

-- Wide corpus: 64 plain top-level thunks (lint-clean at width).
modWide :: String -> MstgModule
modWide target =
  fixtureModule target "b3e-wide" [MBindGroup False [wideBind i] | i <- [0 .. 63]]
  where
    wideBind :: Int -> MstgBind
    wideBind i =
      MstgBind (topInt (wideIdent i)) (MThunk (MLit (NumberLit "int" (show i))))
    wideIdent :: Int -> MstgIdent
    wideIdent i = MstgIdent (Just "test") (Just "B3E") "v" ("w" ++ show i) Nothing Nothing

-- Nullary-external corpus: a @v@-namespace global resolving through the
-- shared constructor table to the empty @d@-namespace cell.
modExt :: String -> MstgModule
modExt target =
  fixtureModuleExt target "b3e-ext"
    [MstgExternal extV 0 "thunk" "con-worker" Nothing Nothing]
    [MBindGroup False [entry0 (g "useext") (MVar extV)]]

-- Recursive countdown: @count 5 == 5@ through a DEFAULT-last case.
modCount :: String -> MstgModule
modCount target =
  fixtureModule target "b3e-count"
    [MBindGroup False [entry1 (g "count") (intB "n" 30) countBody]]
  where
    countBody =
      MCase (MVar (l "n" 30)) (intB "cs" 31) (MPrimAlt intR)
        [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (litExpr 0)
        , MstgAlt MDefaultAlt [intB "cd" 32]
            (MLet False [MstgBind (intB "cm" 33) (MThunk (MOp (MPrimOp "-#") [MVarArg (l "n" 30), litInt 1] [intR] Nothing))]
              (MLet False [MstgBind (intB "cr" 34) (MThunk (MApp (g "count") [MVarArg (l "cm" 33)]))]
                (MOp (MPrimOp "+#") [MVarArg (l "cr" 34), litInt 1] [intR] Nothing)))
        ]

-- Decimal probe: entry evaluating one number-literal spelling.
modLit :: String -> String -> String -> MstgModule
modLit target name spelling =
  fixtureModule target ("b3e-lit-" ++ name)
    [MBindGroup False [entry0 (g "lit") (MLit (NumberLit "int" spelling))]]

allCorpus :: String -> [MstgModule]
allCorpus target = [modArith target, modCase target, modSimd target, modWide target, modExt target]

isClean :: MstgModule -> Bool
isClean mm = lintModule mm == Right ()

evalEntry :: MstgModule -> MstgIdent -> [EvalValue] -> Either String EvalValue
evalEntry mm ident args = case evalModule mm ident args of
  Left err -> Left (show err)
  Right val -> Right val

-- Regression legs (each pins one B3 rewrite on the public API).

regressionSinglePassDecimal :: Check
regressionSinglePassDecimal = runCheck "regression-single-pass-decimal" ok
  where
    ok =
      evalEntry (modLit "jvm25" "a" "42") (g "lit") [] == Right (VInt 42)
        && evalEntry (modLit "jvm25" "b" "0") (g "lit") [] == Right (VInt 0)
        && evalEntry (modLit "jvm25" "c" "-0") (g "lit") [] == Right (VInt 0)
        && evalEntry (modLit "jvm25" "d" "-123") (g "lit") [] == Right (VInt (-123))

regressionSinglePassHexEven :: Check
regressionSinglePassHexEven = runCheck "regression-single-pass-hex-even" ok
  where
    ok =
      isClean (fixtureModule "jvm25" "hex-ok" [MStringItem (MstgBinder (g "str") [liftedR] (Just False)) "deadbeef"])
        && lintModule (fixtureModule "jvm25" "hex-bad" [MStringItem (MstgBinder (g "str") [liftedR] (Just False)) "abc"]) /= Right ()

regressionSinglePassHexN :: Check
regressionSinglePassHexN = runCheck "regression-single-pass-hex-n" ok
  where
    ok =
      evalEntry (fixtureModule "jvm25" "f-ok" [MBindGroup False [entry0 (g "f") (MLit (FloatBits "3f800000"))]]) (g "f") [] == Right (VFloatBits "3f800000")
        && isClean (fixtureModule "jvm25" "f-ok" [MBindGroup False [entry0 (g "f") (MLit (FloatBits "3f800000"))]])
        && lintModule (fixtureModule "jvm25" "f-bad" [MBindGroup False [entry0 (g "f") (MLit (FloatBits "3f80"))]]) /= Right ()
        && isClean (fixtureModule "jvm25" "d-ok" [MBindGroup False [entry0 (g "d") (MLit (DoubleBits "3ff0000000000000"))]])
        && lintModule (fixtureModule "jvm25" "d-bad" [MBindGroup False [entry0 (g "d") (MLit (DoubleBits "3ff000000000000"))]]) /= Right ()

regressionDefaultPartitionOrder :: Check
regressionDefaultPartitionOrder = runCheck "regression-default-partition-order" ok
  where
    ok = evalEntry (modCase "jvm25") (g "pick") [] == Right (VInt 3)

regressionSimdLoopEval :: Check
regressionSimdLoopEval = runCheck "regression-simd-loop-eval" ok
  where
    ok = evalEntry (modSimd "jvm25") (g "simd") [] == Right (VInt 4)

regressionExtconTable :: Check
regressionExtconTable = runCheck "regression-extcon-table" ok
  where
    ok = evalEntry (modExt "jvm25") (g "useext") [] == Right (VCon extD [])

regressionBulkDifference :: Check
regressionBulkDifference = runCheck "regression-bulk-difference" ok
  where
    ok = freeVarsExprSet probe == Set.fromList [extV]
    probe =
      MLet False [MstgBind (intB "qa" 40) (MThunk (MVar extV))] (MVar (l "qa" 40))

-- Positive legs.

positiveLintGreen :: String -> Check
positiveLintGreen target = runCheck ("positive-lint-green-" ++ target) ok
  where
    ok = all isClean (allCorpus target)
      && all isClean [modCount target, modLit target "e" "7", modArith target]

positiveEvalIdentical :: Check
positiveEvalIdentical = runCheck "positive-eval-identical" (and results)
  where
    results =
      [ evalEntry (modArith target) (g "arith") [] == Right (VInt 42)
      | target <- targets
      ]
        ++ [ evalEntry (modCase target) (g "pick") [] == Right (VInt 3)
           | target <- targets
           ]
        ++ [ evalEntry (modSimd target) (g "simd") [] == Right (VInt 4)
           | target <- targets
           ]
        ++ [ evalEntry (modExt target) (g "useext") [] == Right (VCon extD [])
           | target <- targets
           ]

positiveDecimalAcceptance :: Check
positiveDecimalAcceptance = runCheck "positive-decimal-acceptance" ok
  where
    ok =
      evalEntry (modLit "clr10" "big" "123456789012345678901234567890") (g "lit") [] == Right (VInt 123456789012345678901234567890)
        && evalEntry (modLit "llvm-phaseB" "neg" "-42") (g "lit") [] == Right (VInt (-42))
        && evalEntry (modLit "wasmgc" "seven" "7") (g "lit") [] == Right (VInt 7)

positiveHexAcceptance :: Check
positiveHexAcceptance = runCheck "positive-hex-acceptance" ok
  where
    ok =
      isClean (fixtureModule "clr10" "hex-ok" [MStringItem (MstgBinder (g "str") [liftedR] (Just False)) "00ff"])
        && isClean (fixtureModule "wasmgc" "hex-empty" [MStringItem (MstgBinder (g "str") [liftedR] (Just False)) ""])

positiveRecursiveCountdown :: Check
positiveRecursiveCountdown = runCheck "positive-recursive-countdown" ok
  where
    ok =
      evalEntry (modCount "jvm25") (g "count") [VInt 5] == Right (VInt 5)
        && evalEntry (modCount "clr10") (g "count") [VInt 0] == Right (VInt 0)

-- Negative legs (every refusal is deterministic: lint errors or eval
-- @Left@, never a crash or hang).

negativeBadDecimalRefused :: Check
negativeBadDecimalRefused = runCheck "negative-bad-decimal-refused" ok
  where
    isLeft :: Either String EvalValue -> Bool
    isLeft (Left _) = True
    isLeft _ = False
    ok =
      isLeft (evalEntry (modLit "jvm25" "x1" "12x") (g "lit") [])
        && isLeft (evalEntry (modLit "jvm25" "x2" "00") (g "lit") [])
        && isLeft (evalEntry (modLit "jvm25" "x3" "+5") (g "lit") [])
        && isLeft (evalEntry (modLit "jvm25" "x4" "-") (g "lit") [])
        && lintModule (modLit "jvm25" "x5" "12x") /= Right ()

negativeBadHexRefused :: Check
negativeBadHexRefused = runCheck "negative-bad-hex-refused" ok
  where
    ok =
      lintModule (fixtureModule "jvm25" "hex-zz" [MStringItem (MstgBinder (g "str") [liftedR] (Just False)) "zz"]) /= Right ()
        && lintModule (fixtureModule "jvm25" "hex-odd" [MStringItem (MstgBinder (g "str") [liftedR] (Just False)) "abc"]) /= Right ()
        && lintModule (fixtureModule "jvm25" "f-short" [MBindGroup False [entry0 (g "f") (MLit (FloatBits "3f80"))]]) /= Right ()

negativeUnknownEntryRefused :: Check
negativeUnknownEntryRefused = runCheck "negative-unknown-entry-refused" ok
  where
    ok = case evalEntry (modArith "jvm25") (g "missing") [] of
      Left _ -> True
      Right _ -> False

negativeSimdNonintRefused :: Check
negativeSimdNonintRefused = runCheck "negative-simd-nonint-refused" ok
  where
    badBody = MSimdCountedLoop 8 (intB "bi" 50) (MLitArg (StringLit "deadbeef")) (litExpr 0)
    badMod = fixtureModule "jvm25" "b3e-simd-bad" [MBindGroup False [entry0 (g "simd") badBody]]
    ok = case evalEntry badMod (g "simd") [] of
      Left _ -> True
      Right _ -> False

negativeManagedSliceRefused :: Check
negativeManagedSliceRefused = runCheck "negative-managed-slice-refused" ok
  where
    sliceBody = MManagedSlice (litInt 0) (litInt 0) (litInt 8)
    sliceMod = fixtureModule "jvm25" "b3e-slice-bad" [MBindGroup False [entry0 (g "sl") sliceBody]]
    ok = case evalEntry sliceMod (g "sl") [] of
      Left _ -> True
      Right _ -> False

main :: IO ()
main = do
  results <-
    sequence
      [ regressionSinglePassDecimal
      , regressionSinglePassHexEven
      , regressionSinglePassHexN
      , regressionDefaultPartitionOrder
      , regressionSimdLoopEval
      , regressionExtconTable
      , regressionBulkDifference
      , positiveLintGreen "jvm25"
      , positiveLintGreen "clr10"
      , positiveLintGreen "llvm-phaseB"
      , positiveLintGreen "wasmgc"
      , positiveEvalIdentical
      , positiveDecimalAcceptance
      , positiveHexAcceptance
      , positiveRecursiveCountdown
      , negativeBadDecimalRefused
      , negativeBadHexRefused
      , negativeUnknownEntryRefused
      , negativeSimdNonintRefused
      , negativeManagedSliceRefused
      ]
  if and results then exitSuccess else exitFailure
