#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC Tier-2 PAP / over-applied /
unboxed-sum closure parity (w258-02).

Defect (owned file ``native-hs/wasmgc/MstgToWasmGc.hs``): GHC STG's
surviving mis-saturated applications of known globals (``let f =
add2 10 in ...``, kept as a ``StgApp`` PAP when GHC cannot inline it)
reached the WasmGC backend with no lowering: the stock call path
refused every under-saturated site (``call argument count disagrees``)
even for the fully first-order shapes the JVM (``Pap.apply`` chain)
and CLR (``PapApplyK``) lanes already lower, and there was no closure
identity, no apply dispatcher, and no dedicated refusal separating
lowerable Paps from genuinely unsupported ones (unknown heads,
void/function captures, over-/under-application, Pap values leaking
into primop / unboxed-return / higher-order-argument / selector /
scrutinee positions, ``MPureRecCall`` mis-saturation).

Fix (``Tier-2 ap/pap dispatch`` in ``MstgToWasmGc``): ``optPapEta``
declares one synthetic ``\\0pap`` tycon plus constructor per
under-saturated site class (bare-funcref function slot plus native
capture fields, subtyping ``$Closure``), rewrites creation sites to
heap allocations and apply sites to direct calls of one synthesized
apply function per shape (plus one forcing ``gapply`` per
nullary-held global Pap), then vets every residual mis-saturated site
with a dedicated ``slow-apply:`` refusal. Saturated programs gain no
declarations and keep the exact stock lowering.

Triad (INV-QUAL-007), real ``.hs``-shaped MSTG 3.0 modules through the
real ``compileModule`` / ``verifyWasmModule`` / ``writeWasmEither`` /
``verifyWasmGcBytes`` pipeline (no benchmark emitters, INV-TEST-004
scope discipline):

* regression (exact failing-first reproducers -- every leg refused
  before the fix by the stock arity gate): the direct held-PAP
  program lowers, the nullary-held global PAP program lowers, the
  saturated baseline stays byte-stable (2 funcs / 6 types, no Pap
  decls), the direct-PAP shape carries exactly one synthesized apply
  (3 funcs / 9 types), ``main`` stays exported, and AST/bytes
  summaries agree;
* positive (+): the Pap module verifies (Pap struct closure parity
  with Con/Thunk), int-literal and parameter captures lower,
  nullary-held Paps apply through the forcing ``gapply`` (5 funcs),
  the saturated fast path verifies, and an unboxed-``sum`` descriptor
  coexists with the Pap pipeline (parity);
* negative (-): over-applied, under-applied, primop-argument,
  scrutinee, selector, and untracked let-local-capture Paps, plus
  over-saturated first-order calls and malformed ``funcref`` / arity
  descriptors, all fail closed with ``refuse-wasmgc:`` (``slow-apply:``
  for the Pap-specific legs), zero crashes or hangs;
* external validators (``wasm-tools validate`` / ``wasmtime compile``)
  run against the emitted Pap bytes when present on ``PATH`` and
  report ``SKIP`` otherwise (informational).

Failing-first evidence: against the pre-patch sources the regression
programs are refused (``call argument count disagrees with parameter
count``) and none of the ``\\0pap`` entry points exist; after the fix
all legs pass. No Nix evaluation is spawned here: ``javac`` is present
on ``PATH`` and the probe builds with the resolved GHC directly, so
tests running inside an active Nix shell never nest evaluations.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC`` and
# ``PATH`` win, then ghcup, then the pinned Nix store path.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w258-02 probe: WasmGC Tier-2 PAP / over-applied / unboxed-sum
-- closure parity triad over real MSTG 3.0 modules.
module Main (main) where

import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst
  ( WasmExport (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  )
import WasmGcBinaryWriter (writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ------------------------------------------------------------ builders

intR :: MstgRep
intR = MstgRep "int"

funR :: MstgRep
funR = MstgRep "fun"

liftedR :: MstgRep
liftedR = MstgRep "lifted"

-- | Global value ident in this probe's namespace.
gV :: String -> String -> MstgIdent
gV mod_ name = MstgIdent (Just "wu07") (Just mod_) "v" name Nothing Nothing

-- | Global constructor ident in this probe's namespace.
gC :: String -> String -> MstgIdent
gC mod_ name = MstgIdent (Just "wu07") (Just mod_) "c" name Nothing Nothing

-- | Global tycon ident in this probe's namespace.
gT :: String -> String -> MstgIdent
gT mod_ name = MstgIdent (Just "wu07") (Just mod_) "t" name Nothing Nothing

-- | Local int binder.
lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (MstgIdent Nothing Nothing "v" name Nothing (Just ord)) [intR] Nothing

-- | Local lifted (heap reference) binder.
lL :: String -> Integer -> MstgBinder
lL name ord = MstgBinder (MstgIdent Nothing Nothing "v" name Nothing (Just ord)) [liftedR] Nothing

-- | Canonical decimal int literal argument.
num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

-- | Variable argument.
var :: MstgIdent -> MstgArg
var = MVarArg

-- | Integer primop expression.
iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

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

-- | Closed module with the wasmgc target.
mkModule :: String -> [MstgDataCon] -> [MstgTyCon] -> [MstgItem] -> MstgModule
mkModule mod_ cons tys items =
  MstgModule
    { mstgUnit = "wu07"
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

-- | @add2 x y = x +# y@ (known global of arity 2).
add2Bind :: String -> MstgBind
add2Bind mod_ =
  gFn mod_ "add2" [lI "x" 1, lI "y" 2] (iop "+#" [var x1, var y2])
  where
    x1 = MstgIdent Nothing Nothing "v" "x" Nothing (Just 1)
    y2 = MstgIdent Nothing Nothing "v" "y" Nothing (Just 2)

-- | @add3 x y z = (x +# y) +# z@ (known global of arity 3).
add3Bind :: String -> MstgBind
add3Bind mod_ =
  gFn mod_ "add3" [lI "x" 1, lI "y" 2, lI "z" 3]
    (mlet (lI "t" 4) (thunkOf (iop "+#" [var x1, var y2])) (iop "+#" [var t4, var z3]))
  where
    x1 = MstgIdent Nothing Nothing "v" "x" Nothing (Just 1)
    y2 = MstgIdent Nothing Nothing "v" "y" Nothing (Just 2)
    z3 = MstgIdent Nothing Nothing "v" "z" Nothing (Just 3)
    t4 = MstgIdent Nothing Nothing "v" "t" Nothing (Just 4)

-- ------------------------------------------------------------ programs

m7 :: MstgIdent
m7 = MstgIdent Nothing Nothing "v" "m" Nothing (Just 7)

p3 :: MstgIdent
p3 = MstgIdent Nothing Nothing "v" "p" Nothing (Just 3)

-- | Direct held PAP: @main m = let p = <add2 10> in p m@.
progDirect :: (MstgModule, MstgIdent)
progDirect = (mkModule "PapA" [] [] [fnItem (add2Bind "PapA"), fnItem mainBind], gV "PapA" "main")
  where
    mainBind =
      gFn "PapA" "main" [lI "m" 7]
        (mlet (lL "p" 3) (thunkOf (MApp (gV "PapA" "add2") [num 10])) (MApp p3 [var m7]))

-- | Parameter capture: @main m c = let p = <add2 c> in p m@.
progParamCap :: (MstgModule, MstgIdent)
progParamCap = (mkModule "PapP" [] [] [fnItem (add2Bind "PapP"), fnItem mainBind], gV "PapP" "main")
  where
    c8 = MstgIdent Nothing Nothing "v" "c" Nothing (Just 8)
    mainBind =
      gFn "PapP" "main" [lI "m" 7, lI "c" 8]
        (mlet (lL "p" 3) (thunkOf (MApp (gV "PapP" "add2") [var c8])) (MApp p3 [var m7]))

-- | Nullary-held PAP: top-level @f = add2 10@ applied as @main m = f m@.
-- The holder is function-typed, as GHC emits it (@f :: Int -> Int@).
progNullary :: (MstgModule, MstgIdent)
progNullary = (mkModule "PapB" [] [] [fnItem (add2Bind "PapB"), fnItem fBind, fnItem mainBind], gV "PapB" "main")
  where
    fBind =
      MstgBind
        (MstgBinder (gV "PapB" "f") [funR] Nothing)
        (MClosure "updatable" "dont-care" [] [] (MApp (gV "PapB" "add2") [num 10]) Nothing Nothing)
    mainBind = gFn "PapB" "main" [lI "m" 7] (MApp (gV "PapB" "f") [var m7])

-- | Saturated baseline: @main m = add2 m 32@ (no Pap decls).
progSaturated :: (MstgModule, MstgIdent)
progSaturated = (mkModule "PapC" [] [] [fnItem (add2Bind "PapC"), fnItem mainBind], gV "PapC" "main")
  where
    mainBind = gFn "PapC" "main" [lI "m" 7] (MApp (gV "PapC" "add2") [var m7, num 32])

-- | Unboxed-sum parity: an unboxed @sum@ descriptor coexists with the
-- Pap pipeline on the saturated program.
progUnboxedSum :: (MstgModule, MstgIdent)
progUnboxedSum = (mkModule "PapU" [uCon] [uTy] [fnItem (add2Bind "PapU"), fnItem mainBind], gV "PapU" "main")
  where
    uCon = MstgDataCon (gC "PapU" "MkU") (gT "PapU" "U") 1 2 (UnboxedLayout "sum")
    uTy = MstgTyCon (gT "PapU" "U") [(gC "PapU" "MkU", 1)]
    mainBind = gFn "PapU" "main" [lI "m" 7] (MApp (gV "PapU" "add2") [var m7, num 1])

-- | Over-applied Pap: @main m n = let p = <add2 10> in p m n@.
progOverApplied :: (MstgModule, MstgIdent)
progOverApplied = (mkModule "PapN1" [] [] [fnItem (add2Bind "PapN1"), fnItem mainBind], gV "PapN1" "main")
  where
    n9 = MstgIdent Nothing Nothing "v" "n" Nothing (Just 9)
    mainBind =
      gFn "PapN1" "main" [lI "m" 7, lI "n" 9]
        (mlet (lL "p" 3) (thunkOf (MApp (gV "PapN1" "add2") [num 10])) (MApp p3 [var m7, var n9]))

-- | Pap in primop position: @main m = let p = <add2 10> in p +# m@.
progPrimopArg :: (MstgModule, MstgIdent)
progPrimopArg = (mkModule "PapN2" [] [] [fnItem (add2Bind "PapN2"), fnItem mainBind], gV "PapN2" "main")
  where
    mainBind =
      gFn "PapN2" "main" [lI "m" 7]
        (mlet (lL "p" 3) (thunkOf (MApp (gV "PapN2" "add2") [num 10])) (iop "+#" [var p3, var m7]))

-- | Pap scrutinee under a primitive case (must stay a single-default
-- polymorphic case to flow opaquely; a primitive case refuses).
progScrutinee :: (MstgModule, MstgIdent)
progScrutinee = (mkModule "PapN3" [] [] [fnItem (add2Bind "PapN3"), fnItem mainBind], gV "PapN3" "main")
  where
    scrutAlt = MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0"))
    scrutDef = MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))
    mainBind =
      gFn "PapN3" "main" [lI "m" 7]
        (mlet (lL "p" 3) (thunkOf (MApp (gV "PapN3" "add2") [num 10]))
          (MCase (MVar p3) (lI "w" 4) (MPrimAlt intR) [scrutAlt, scrutDef]))

-- | Pap in selector scrutinee: @select 1 MkBox p@.
progSelector :: (MstgModule, MstgIdent)
progSelector = (mkModule "PapN7" [bxCon] [bxTy] [fnItem (add2Bind "PapN7"), fnItem mainBind], gV "PapN7" "main")
  where
    bxCon = MstgDataCon (gC "PapN7" "MkBox") (gT "PapN7" "Box") 1 1 (FieldReps [intR])
    bxTy = MstgTyCon (gT "PapN7" "Box") [(gC "PapN7" "MkBox", 1)]
    mainBind =
      gFn "PapN7" "main" [lI "m" 7]
        (mlet (lL "p" 3) (thunkOf (MApp (gV "PapN7" "add2") [num 10]))
          (MAllocSelector 1 (gC "PapN7" "MkBox") (var p3)))

-- | Under-applied Pap: @add3@ needs 2 more after 1 supplied, but the
-- site applies only 1 (nested Pap-of-Pap shape).
progUnderApplied :: (MstgModule, MstgIdent)
progUnderApplied = (mkModule "PapN6" [] [] [fnItem (add3Bind "PapN6"), fnItem mainBind], gV "PapN6" "main")
  where
    mainBind =
      gFn "PapN6" "main" [lI "m" 7]
        (mlet (lL "p" 3) (thunkOf (MApp (gV "PapN6" "add3") [num 10])) (MApp p3 [var m7]))

-- | Over-saturated first-order call: @main m = add2 m 1 2@.
progOverSaturated :: (MstgModule, MstgIdent)
progOverSaturated = (mkModule "PapN4" [] [] [fnItem (add2Bind "PapN4"), fnItem mainBind], gV "PapN4" "main")
  where
    mainBind = gFn "PapN4" "main" [lI "m" 7] (MApp (gV "PapN4" "add2") [var m7, num 1, num 2])

-- | Malformed descriptor: user constructor carrying a bare-funcref
-- field (only synthetic @\\0pap@ constructors may).
progFuncrefDescriptor :: (MstgModule, MstgIdent)
progFuncrefDescriptor = (mkModule "PapN5" [fCon] [fTy] [fnItem (add2Bind "PapN5"), fnItem mainBind], gV "PapN5" "main")
  where
    fCon = MstgDataCon (gC "PapN5" "MkF") (gT "PapN5" "F") 1 1 (FieldReps [MstgRep "funcref"])
    fTy = MstgTyCon (gT "PapN5" "F") [(gC "PapN5" "MkF", 1)]
    mainBind = gFn "PapN5" "main" [lI "m" 7] (MApp (gV "PapN5" "add2") [var m7, num 1])

-- | Malformed descriptor: constructor rep arity disagrees with the
-- field count.
progArityDescriptor :: (MstgModule, MstgIdent)
progArityDescriptor = (mkModule "PapN8" [bCon] [bTy] [fnItem (add2Bind "PapN8"), fnItem mainBind], gV "PapN8" "main")
  where
    bCon = MstgDataCon (gC "PapN8" "MkB") (gT "PapN8" "B") 1 2 (FieldReps [intR])
    bTy = MstgTyCon (gT "PapN8" "B") [(gC "PapN8" "MkB", 1)]
    mainBind = gFn "PapN8" "main" [lI "m" 7] (MApp (gV "PapN8" "add2") [var m7, num 1])

-- | Untracked capture: a let-bound local (not a closure parameter) as
-- the supplied argument stays fail-closed by design.
progLetLocalCapture :: (MstgModule, MstgIdent)
progLetLocalCapture = (mkModule "PapN9" [] [] [fnItem (add2Bind "PapN9"), fnItem mainBind], gV "PapN9" "main")
  where
    c8 = MstgIdent Nothing Nothing "v" "c" Nothing (Just 8)
    mainBind =
      gFn "PapN9" "main" [lI "m" 7]
        (mlet (lI "c" 8) (thunkOf (MLit (NumberLit "int" "10")))
          (mlet (lL "p" 3) (thunkOf (MApp (gV "PapN9" "add2") [var c8])) (MApp p3 [var m7])))

-- ------------------------------------------------------------ checks

-- | True for function exports.
isFuncExp :: WasmExport -> Bool
isFuncExp exp_ = case exp_ of
  ExpFunc _ _ -> True
  ExpGlobal _ _ -> False
  ExpMem _ _ -> False

-- | Exported names of a verified summary.
exportNames :: WasmModuleSummary -> [String]
exportNames summary = [name | (name, _) <- sumExports summary]

-- | 'True' exactly when the refusal carries the uniform compiler
-- prefix (every 'compileModule' failure does).
hasPrefix :: String -> Bool
hasPrefix err = "refuse-wasmgc:" `isInfixOf` err

main :: IO ()
main = do
  failures <- newIORef ([] :: [String])
  outPath <- lookupEnv "W258_WASM_OUT"
  let pass label = putStrLn ("PASS " ++ label)
      fail_ label detail = do
        modifyIORef' failures (label :)
        hPutStrLn stderr ("FAIL " ++ label ++ ": " ++ detail)
      compiled label prog = case prog of
        (mod_, entry) -> case compileModule wasmGcProfile mod_ entry of
          Right wmod -> do
            pass label
            return (Just wmod)
          Left err -> do
            fail_ label ("refused: " ++ take 200 err)
            return Nothing
      refused label prog = case prog of
        (mod_, entry) -> case compileModule wasmGcProfile mod_ entry of
          Right _ -> fail_ label "compiled but must refuse"
          Left err
            | hasPrefix err -> pass label
            | otherwise -> fail_ label ("missing refuse-wasmgc: prefix: " ++ take 200 err)
      refusedSlow label prog = case prog of
        (mod_, entry) -> case compileModule wasmGcProfile mod_ entry of
          Right _ -> fail_ label "compiled but must refuse"
          Left err
            | hasPrefix err && "slow-apply:" `isInfixOf` err -> pass label
            | otherwise -> fail_ label ("missing slow-apply: refusal: " ++ take 200 err)
  -- regression: exact failing-first reproducers ---------------------
  mDirect <- compiled "reg-pap-direct-lowers" progDirect
  _ <- compiled "reg-pap-nullary-held-lowers" progNullary
  mSaturated <- compiled "reg-pap-saturated-stable" progSaturated
  case mDirect of
    Just wmod -> case verifyWasmModule wmod of
      Right summary -> case (sumFuncCount summary, sumTypeCount summary) of
        (3, 9) -> pass "reg-pap-direct-shape"
        (f, t) -> fail_ "reg-pap-direct-shape" ("funcs=" ++ show f ++ " types=" ++ show t ++ ", want 3/9")
      Left err -> fail_ "reg-pap-direct-shape" ("verify: " ++ take 200 err)
    Nothing -> fail_ "reg-pap-direct-shape" "no module"
  case mSaturated of
    Just wmod -> case verifyWasmModule wmod of
      Right summary -> case (sumFuncCount summary, sumTypeCount summary) of
        (2, 6) -> pass "reg-pap-saturated-counts"
        (f, t) -> fail_ "reg-pap-saturated-counts" ("funcs=" ++ show f ++ " types=" ++ show t ++ ", want 2/6")
      Left err -> fail_ "reg-pap-saturated-counts" ("verify: " ++ take 200 err)
    Nothing -> fail_ "reg-pap-saturated-counts" "no module"
  case mDirect of
    Just wmod -> case verifyWasmModule wmod of
      Right summary
        | "main" `elem` exportNames summary -> pass "reg-pap-main-exported"
        | otherwise -> fail_ "reg-pap-main-exported" ("exports=" ++ show (exportNames summary))
      Left err -> fail_ "reg-pap-main-exported" ("verify: " ++ take 200 err)
    Nothing -> fail_ "reg-pap-main-exported" "no module"
  case mDirect of
    Just wmod -> case (verifyWasmModule wmod, writeWasmEither wmod) of
      (Right summaryA, Right bs) -> case verifyWasmGcBytes bs of
        Right summaryB
          | sumTypeCount summaryA == sumTypeCount summaryB
          , sumFuncCount summaryA == sumFuncCount summaryB -> do
              pass "reg-pap-module-bytes-agree"
              case outPath of
                Just path -> do
                  BS.writeFile path bs
                  pass "bytes-pap-written"
                Nothing -> fail_ "bytes-pap-written" "W258_WASM_OUT unset"
          | otherwise -> fail_ "reg-pap-module-bytes-agree" "AST/bytes summary disagreement"
        Left err -> fail_ "reg-pap-module-bytes-agree" ("bytes verify: " ++ take 200 err)
      (Left err, _) -> fail_ "reg-pap-module-bytes-agree" ("AST verify: " ++ take 200 err)
      (_, Left err) -> fail_ "reg-pap-module-bytes-agree" ("emit: " ++ take 200 err)
    Nothing -> fail_ "reg-pap-module-bytes-agree" "no module"
  -- positive (+) ----------------------------------------------------
  case mDirect of
    Just wmod -> case verifyWasmModule wmod of
      Right _ -> pass "pos-pap-verify-ast"
      Left err -> fail_ "pos-pap-verify-ast" ("verify: " ++ take 200 err)
    Nothing -> fail_ "pos-pap-verify-ast" "no module"
  mParam <- compiled "pos-pap-param-capture" progParamCap
  case mParam of
    Just wmod -> case verifyWasmModule wmod of
      Right _ -> pass "pos-pap-param-capture-verified"
      Left err -> fail_ "pos-pap-param-capture-verified" ("verify: " ++ take 200 err)
    Nothing -> fail_ "pos-pap-param-capture-verified" "no module"
  case progNullary of
    (mod_, entry) -> case compileModule wasmGcProfile mod_ entry of
      Right wmod -> case verifyWasmModule wmod of
        Right summary
          | sumFuncCount summary == 5 -> pass "pos-pap-gapply-forcing"
          | otherwise -> fail_ "pos-pap-gapply-forcing" ("funcs=" ++ show (sumFuncCount summary) ++ ", want 5 (apply + gapply)")
        Left err -> fail_ "pos-pap-gapply-forcing" ("verify: " ++ take 200 err)
      Left err -> fail_ "pos-pap-gapply-forcing" ("refused: " ++ take 200 err)
  case progUnboxedSum of
    (mod_, entry) -> case compileModule wasmGcProfile mod_ entry of
      Right wmod -> case verifyWasmModule wmod of
        Right _ -> pass "pos-pap-unboxed-sum-parity"
        Left err -> fail_ "pos-pap-unboxed-sum-parity" ("verify: " ++ take 200 err)
      Left err -> fail_ "pos-pap-unboxed-sum-parity" ("refused: " ++ take 200 err)
  case mSaturated of
    Just wmod -> case verifyWasmModule wmod of
      Right _ -> pass "pos-pap-saturated-fast-path"
      Left err -> fail_ "pos-pap-saturated-fast-path" ("verify: " ++ take 200 err)
    Nothing -> fail_ "pos-pap-saturated-fast-path" "no module"
  _ <- case mDirect of
    Just wmod
      | any isFuncExp (wmExports wmod) -> pass "pos-pap-func-export-kind"
      | otherwise -> fail_ "pos-pap-func-export-kind" "main is not a function export"
    Nothing -> fail_ "pos-pap-func-export-kind" "no module"
  -- negative (-) ----------------------------------------------------
  refusedSlow "neg-pap-overapplied" progOverApplied
  refusedSlow "neg-pap-underapplied" progUnderApplied
  refusedSlow "neg-pap-primop-arg" progPrimopArg
  refusedSlow "neg-pap-scrutinee" progScrutinee
  refusedSlow "neg-pap-selector" progSelector
  refusedSlow "neg-pap-letlocal-untracked" progLetLocalCapture
  refused "neg-pap-first-order-oversaturated" progOverSaturated
  refused "neg-pap-funcref-descriptor" progFuncrefDescriptor
  refused "neg-pap-arity-descriptor" progArityDescriptor
  -- verdict ---------------------------------------------------------
  remaining <- readIORef failures
  case remaining of
    [] -> exitSuccess
    _ -> do
      hPutStrLn stderr ("failures: " ++ show (length remaining))
      exitFailure
"""


REGRESSION_LINES = (
    "PASS reg-pap-direct-lowers",
    "PASS reg-pap-nullary-held-lowers",
    "PASS reg-pap-saturated-stable",
    "PASS reg-pap-direct-shape",
    "PASS reg-pap-saturated-counts",
    "PASS reg-pap-main-exported",
    "PASS reg-pap-module-bytes-agree",
)

POSITIVE_LINES = (
    "PASS pos-pap-verify-ast",
    "PASS pos-pap-param-capture",
    "PASS pos-pap-param-capture-verified",
    "PASS pos-pap-gapply-forcing",
    "PASS pos-pap-unboxed-sum-parity",
    "PASS pos-pap-saturated-fast-path",
    "PASS pos-pap-func-export-kind",
)

NEGATIVE_LINES = (
    "PASS neg-pap-overapplied",
    "PASS neg-pap-underapplied",
    "PASS neg-pap-primop-arg",
    "PASS neg-pap-scrutinee",
    "PASS neg-pap-selector",
    "PASS neg-pap-letlocal-untracked",
    "PASS neg-pap-first-order-oversaturated",
    "PASS neg-pap-funcref-descriptor",
    "PASS neg-pap-arity-descriptor",
)

BYTES_LINES = (
    "PASS bytes-pap-written",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    home = os.path.expanduser("~")
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  os.path.join(home, ".ghcup", "bin", "ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _tool(name: str) -> str | None:
    """Resolve an external validator on PATH (``$NAME`` wins)."""
    override = os.environ.get(name.upper().replace("-", "_"))
    for cand in ([override] if override else []) + [shutil.which(name)]:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the Tier-2 PAP probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW258PapProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers",
         "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    env = dict(os.environ)
    env["W258_WASM_OUT"] = str(tmp / "w258-tier2-pap-probe.wasm")
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return build, run


class MbW258WasmgcPapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.wasm_path = tmp / "w258-tier2-pap-probe.wasm"

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: exact failing-first reproducers -----------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (patched lowering not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) ------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- emitted bytes land on disk; external engines validate -------

    def test_bytes_emitted(self) -> None:
        for line in BYTES_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w258-tier2-pap-probe.wasm")

    def test_wasm_tools_validates_probe_bytes(self) -> None:
        tool = _tool("wasm-tools")
        if tool is None:
            self.skipTest("no wasm-tools available (WASM_TOOLS/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w258-tier2-pap-probe.wasm")
        run = subprocess.run(
            [tool, "validate", str(self.wasm_path)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasm-tools validate rejected the Tier-2 PAP module:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")

    def test_wasmtime_compiles_probe_bytes(self) -> None:
        tool = _tool("wasmtime")
        if tool is None:
            self.skipTest("no wasmtime available (WASMTIME/PATH)")
        self.assertTrue(
            self.wasm_path.is_file(),
            msg="probe did not emit w258-tier2-pap-probe.wasm")
        out = self.wasm_path.with_suffix(".cwasm")
        run = subprocess.run(
            [tool, "compile", str(self.wasm_path), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(
            run.returncode, 0,
            msg="wasmtime compile rejected the Tier-2 PAP module:\n"
            f"{(run.stdout + run.stderr)[-4000:]}")


if __name__ == "__main__":
    unittest.main(verbosity=2)

