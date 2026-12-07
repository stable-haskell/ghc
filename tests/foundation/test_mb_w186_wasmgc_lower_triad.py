#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: MSTG->WasmGC unboxed-tuple/sum-tag lowering + JSFFI site checks (w186).

Defect (owned files ``native-hs/wasmgc/MstgToWasmGc.hs`` and
``native-hs/wasmgc/MstgJsFfiSites.hs``): the multi-value lowering
accepted malformed unboxed shapes fail-open and two boundary gates
were missing or imprecise.

* Sum-tag/alternative mismatch: ``multiLaneEnv`` checked only the
  lane-count arity of an ``MDataAlt`` alternative under ``MMultiAlt``.
  A syntactic ``MUnboxedReturn SumA`` scrutinee paired with
  ``MDataAlt SumB`` (or ``MUnboxedReturn HLeaf`` with
  ``MDataAlt HLeaf2`` -- same field count, different tag) compiled
  successfully, binding the wrong constructor's descriptor, tag and
  field layout to the flowing lanes with no diagnostic.
* Negative unboxed arity: ``conInfo`` recorded ``UnboxedLayout``
  declarations verbatim, so a ``-1`` rep arity was accepted at
  declaration (the ``FieldReps`` shape rejects count mismatches; the
  unboxed shape had no parallel bound).
* Multi-result JS exports: ``specExport`` emitted an ``ExpFunc`` for
  any compiled result list, so a two-lane closure exported via
  ``foreign export javascript`` compiled while the companion
  (``mstgExportSig``), the import side (``siteKeyOf``, ``cmpJsCall``
  and every sort mirror) unanimously refuse multi-value results --
  the two pipelines disagreed on the same module.
* Void JS arguments: ``collectJsSites`` refused a zero-lane (``void``)
  argument with the misleading ``multi-lane argument unsupported``
  message.

Fix: ``multiLaneEnv`` requires (``checkAltCon``) a data alternative
over a syntactic ``MUnboxedReturn`` scrutinee to name that same
constructor (See Note [Unboxed layouts in WasmGC]); ``conInfo``
refuses a negative unboxed rep arity at declaration; ``specExport``
refuses multi-result exports with the companion's own vocabulary;
the void-argument refusal carries its own message. Non-syntactic
scrutinees (calls, primops) keep the lane-arity-only discipline, so
the established single-lane ``Box`` corpus pattern (syntactic and
call scrutinees naming the same constructor) still lowers.

Triad (INV-QUAL-007), self-contained Haskell probe over the pure
slice (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: canonical sum/tuple/heap-box lowerings evaluate to
  pinned values in the sim oracle (sim/bytes agreement), call
  scrutinees with data alternatives keep working, the JS import plan
  pins field order and signatures, and every plan entry self-resolves;
* positive (+): B3/reference planner agreement, both valid safety
  spellings, first-occurrence plan de-duplication;
* negative (-): constructor-identity mismatches, negative unboxed
  arity, multi-result exports (all fail-closed only after the fix),
  plus the holding gates -- placeholder over-arity, dynamic target,
  multi-result imports, bad safety, unmappable reps, missing dynamic
  target, bad placeholder shapes, multi-arity disagreements, and
  unboxed constructors in heap positions.

Failing-first evidence: against the pre-fix sources the new
``negative/sum-tag-mismatch``, ``negative/heap-con-mismatch`` and
``negative/neg-unboxed-arity`` legs report ``FAIL`` (malformed
modules accepted as ``Right``), ``negative/js-export-multi-result``
reports ``FAIL`` (two-lane export emitted), and
``negative/js-void-arg`` reports ``FAIL`` (old ``multi-lane``
message); after the fix all legs pass.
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
# ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Mandated make binary (realized store path); ``PATH`` make is the
# fallback.
MANDATED_MAKES = (
    "/nix/store/306s97mvw5slpgg7nh26xy37dhy4xk0-gnumake-4.4.1/bin/make",
    "/nix/store/531s4mzdnqpmnqfni3lj4kh98yy0-gnumake-4.4.1/bin/make",
)

# wasmtime 47 on this host; ``$WASMTIME`` and ``PATH`` win when
# present (mirrors the PINNED_GHC convention above).
WASMTIME_DEFAULT = (
    "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3"
    "/bin/wasmtime"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w186 probe: unboxed-tuple/sum-tag lowering and JSFFI site checks.
module Main (main) where

import Data.List (isInfixOf)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS

import MstgAst
import MstgJsFfiSites
  ( JsImportEntry (..)
  , lookupSiteIndex
  , lookupSiteIndexB3
  , planJsImports
  , planJsImportsB3
  )
import MstgToWasmGc (compileModule, compileModuleWithJsExports)
import WasmGcAst
import WasmGcBinaryWriter (writeWasm)
import WasmGcSimOracle (SimOutcome (..), runWasmBytes, runWasmModule)
import WasmGcVerifier (verifyWasmModule)

intR :: MstgRep
intR = MstgRep "int"

extSort :: ValType
extSort = VT_Ref (RefType True HT_Extern)

glob :: String -> MstgIdent
glob name = MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing

gC :: String -> MstgIdent
gC name = MstgIdent (Just "main") (Just "Main") "d" name Nothing Nothing

gT :: String -> MstgIdent
gT name = MstgIdent (Just "main") (Just "Main") "t" name Nothing Nothing

bnd :: MstgIdent -> [MstgRep] -> MstgBinder
bnd ident reps = MstgBinder ident reps Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

v :: String -> Integer -> MstgArg
v name o = MVarArg (localIdent name o)

nullAddr :: MstgArg
nullAddr = MLitArg NullAddrLit

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

jsStatic :: String -> [MstgArg] -> [MstgRep] -> MstgExpr
jsStatic snippet args res =
  MOp (MForeignStatic "javascript" "unsafe" snippet False) args res Nothing

jsDyn :: [MstgArg] -> [MstgRep] -> MstgExpr
jsDyn args res = MOp (MForeignDynamic "javascript" "unsafe") args res Nothing

mkTops
  :: [MstgDataCon]
  -> [MstgTyCon]
  -> [(MstgIdent, [MstgBinder], Maybe [MstgRep], MstgExpr)]
  -> MstgModule
mkTops cons tys tops =
  MstgModule
    { mstgUnit = "main", mstgName = "Main", mstgTarget = "wasmgc"
    , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
    , mstgDataCons = cons
    , mstgTyCons = tys, mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind (bnd name [])
                (MClosure "updatable" "dont-care" [] args body res Nothing)
            | (name, args, res, body) <- tops
            ]
        ]
    }

mkModule :: [MstgDataCon] -> [MstgTyCon] -> MstgExpr -> MstgModule
mkModule cons tys body = mkTops cons tys [(glob "main", [], Just [intR], body)]

-- | Unboxed sum fixture: two one-lane alternatives, tags 1 and 2.
sumA, sumB, sumTy :: MstgIdent
sumA = gC "SumA"
sumB = gC "SumB"
sumTy = gT "SumTy"

sumCons :: [MstgDataCon]
sumCons =
  [ MstgDataCon sumA sumTy 1 1 (UnboxedLayout "sum")
  , MstgDataCon sumB sumTy 2 1 (UnboxedLayout "sum")
  ]

sumTys :: [MstgTyCon]
sumTys = [MstgTyCon sumTy [(sumA, 1), (sumB, 2)]]

-- | Heap fixture: two one-field constructors, tags 1 and 2 (the
-- single-lane @Box@ corpus pattern names the same constructor on
-- both sides).
hLeaf, hLeaf2, hTy :: MstgIdent
hLeaf = gC "HLeaf"
hLeaf2 = gC "HLeaf2"
hTy = gT "HTy"

heapCons :: [MstgDataCon]
heapCons =
  [ MstgDataCon hLeaf hTy 1 1 (FieldReps [intR])
  , MstgDataCon hLeaf2 hTy 2 1 (FieldReps [intR])
  ]

heapTys :: [MstgTyCon]
heapTys = [MstgTyCon hTy [(hLeaf, 1), (hLeaf2, 2)]]

-- | Unboxed pair fixture: one two-lane tuple constructor.
tupC, tupTy :: MstgIdent
tupC = gC "TupC"
tupTy = gT "TupTy"

tupCons :: [MstgDataCon]
tupCons = [MstgDataCon tupC tupTy 1 2 (UnboxedLayout "tuple")]

tupTys :: [MstgTyCon]
tupTys = [MstgTyCon tupTy [(tupC, 1)]]

-- | Malformed declaration fixture: negative unboxed rep arity.
badC, badTy :: MstgIdent
badC = gC "BadC"
badTy = gT "BadTy"

negArityMod :: MstgModule
negArityMod =
  mkModule
    [MstgDataCon badC badTy 1 (-1) (UnboxedLayout "sum")]
    [MstgTyCon badTy [(badC, 1)]]
    (MLit (NumberLit "int" "0"))

letInt :: String -> Integer -> Integer -> MstgExpr -> MstgExpr
letInt name ord val body =
  MLet False [MstgBind (bnd (localIdent name ord) [intR])
    (MThunk (MLit (NumberLit "int" (show val))))] body

-- | @case (# 42 #) of SumA y -> y@: the canonical single-alternative
-- sum rebind (argument names the alternative constructor).
sumAltBody :: MstgIdent -> MstgExpr
sumAltBody altCon =
  letInt "x" 1 42
    (MCase (MUnboxedReturn sumA [v "x" 1]) (bnd (localIdent "uw" 2) [])
      (MMultiAlt 1) [MstgAlt (MDataAlt altCon) [bnd (localIdent "y" 3) [intR]]
        (MVar (localIdent "y" 3))])

-- | @case (# 7 #) of HLeaf y -> y@: the corpus @Box@ pattern over a
-- syntactic unboxed return (argument names the same constructor).
heapAltBody :: MstgIdent -> MstgExpr
heapAltBody altCon =
  letInt "x" 1 7
    (MCase (MUnboxedReturn hLeaf [v "x" 1]) (bnd (localIdent "uw" 2) [])
      (MMultiAlt 1) [MstgAlt (MDataAlt altCon) [bnd (localIdent "y" 3) [intR]]
        (MVar (localIdent "y" 3))])

-- | @case (# 1, 2 #) of (a, b) -> a + b@: canonical tuple default.
tupleBody :: MstgExpr
tupleBody =
  MCase (MUnboxedReturn tupC [num 1, num 2]) (bnd (localIdent "uw" 1) [])
    (MMultiAlt 2)
    [MstgAlt MDefaultAlt [bnd (localIdent "a" 2) [intR], bnd (localIdent "b" 3) [intR]]
      (iop "+#" [v "a" 2, v "b" 3])]

pairFn :: MstgIdent
pairFn = glob "pairFn"

-- | Helper returning its argument twice through an unboxed pair.
pairFnTop :: (MstgIdent, [MstgBinder], Maybe [MstgRep], MstgExpr)
pairFnTop =
  ( pairFn, [bnd (localIdent "n" 1) [intR]], Just [intR, intR]
  , MUnboxedReturn tupC [v "n" 1, v "n" 1] )

-- | @case pairFn 1 of TupC p q -> p + q@: data alternative over a
-- call scrutinee keeps the lane-arity-only discipline.
pairCallBody :: MstgExpr
pairCallBody =
  MCase (MApp pairFn [num 1]) (bnd (localIdent "uw" 4) []) (MMultiAlt 2)
    [MstgAlt (MDataAlt tupC) [bnd (localIdent "p" 5) [intR], bnd (localIdent "q" 6) [intR]]
      (iop "+#" [v "p" 5, v "q" 6])]

pairCallMod :: MstgModule
pairCallMod = mkTops tupCons tupTys
  [(glob "main", [], Just [intR], pairCallBody), pairFnTop]

hHelper :: MstgIdent
hHelper = glob "hHelper"

-- | The corpus @useBox@ shape: helper boxes through a heap
-- constructor, caller unwraps over the call scrutinee.
hHelperTop :: (MstgIdent, [MstgBinder], Maybe [MstgRep], MstgExpr)
hHelperTop =
  ( hHelper, [bnd (localIdent "n" 1) [intR]], Just [intR]
  , MUnboxedReturn hLeaf [v "n" 1] )

hboxCallMod :: MstgModule
hboxCallMod = mkTops heapCons heapTys
  [ ( glob "main", [], Just [intR]
    , MCase (MApp hHelper [num 7]) (bnd (localIdent "uw" 4) []) (MMultiAlt 1)
        [MstgAlt (MDataAlt hLeaf) [bnd (localIdent "y" 5) [intR]]
          (MVar (localIdent "y" 5))])
  , hHelperTop
  ]

-- | Module with one static and one dynamic JavaScript site.
modJ :: MstgModule
modJ = mkModule [] []
  (letInt "a" 1 3
    (MLet False [MstgBind (bnd (localIdent "s" 2) [intR])
      (MThunk (jsStatic "$1+$2" [v "a" 1, nullAddr] [intR]))]
      (jsDyn [nullAddr, v "a" 1] [intR])))

-- | The static site twice: the plan still holds two imports.
modJdup :: MstgModule
modJdup = mkModule [] []
  (letInt "a" 1 3
    (MLet False [MstgBind (bnd (localIdent "s" 2) [intR])
      (MThunk (jsStatic "$1+$2" [v "a" 1, nullAddr] [intR]))]
      (MLet False [MstgBind (bnd (localIdent "t" 3) [intR])
        (MThunk (jsStatic "$1+$2" [v "a" 1, nullAddr] [intR]))]
        (jsDyn [nullAddr, v "a" 1] [intR]))))

-- | Two-lane closure exported to JavaScript (refused: the boundary
-- carries at most one result lane).
exportMod :: MstgModule
exportMod = mkTops tupCons tupTys
  [ ( glob "main", [], Just [intR], MLit (NumberLit "int" "0"))
  , ( glob "pair2", [], Just [intR, intR]
    , letInt "x" 1 1
        (MLet False [MstgBind (bnd (localIdent "y" 2) [intR])
          (MThunk (MLit (NumberLit "int" "2")))]
          (MUnboxedReturn tupC [v "x" 1, v "y" 2])))
  ]

-- | Zero-lane (@void@) binder passed to a JavaScript site.
voidArgMod :: MstgModule
voidArgMod =
  mkModule [] []
    (MLet False [MstgBind (bnd (localIdent "w" 9) []) (MThunk (MLit (NumberLit "int" "5")))]
      (jsStatic "$1" [MVarArg (localIdent "w" 9)] [intR]))

runBoth :: WasmModule -> Either String [Integer]
runBoth wm = case verifyWasmModule wm of
  Left verr -> Left ("verify: " ++ verr)
  Right _ -> case (runWasmModule wm [], runWasmBytes (writeWasm wm) []) of
    (Right o1, Right o2)
      | outValues o1 == outValues o2 -> Right (outValues o1)
      | otherwise -> Left "sim/bytes disagree"
    (Left e, _) -> Left ("sim: " ++ e)
    (_, Left e) -> Left ("bytes: " ++ e)

runVals :: MstgModule -> Either String [Integer]
runVals mod_ = compileModule wasmGcProfile mod_ (glob "main") >>= runBoth

refusesWith :: MstgModule -> String -> Bool
refusesWith mod_ frag = case compileModule wasmGcProfile mod_ (glob "main") of
  Left err -> frag `isInfixOf` err
  Right _ -> False

refusesExportWith :: MstgModule -> [(String, MstgIdent)] -> String -> Bool
refusesExportWith mod_ specs frag =
  case compileModuleWithJsExports wasmGcProfile mod_ (glob "main") specs of
    Left err -> frag `isInfixOf` err
    Right _ -> False

planSigs :: MstgModule -> Either String [FuncType]
planSigs mod_ = map jieSig <$> planJsImports mod_

planSelfResolves :: MstgModule -> Bool
planSelfResolves mod_ = case planJsImports mod_ of
  Left _ -> False
  Right plan ->
    and [ lookupSiteIndex plan (jieSnippet e, jieSafety e, jieDynamic e, jieSig e)
            == Right (fromIntegral i)
        | (i, e) <- zip [0 :: Int ..] plan
        ]

planB3Agrees :: MstgModule -> Bool
planB3Agrees mod_ =
  planJsImportsB3 mod_ == planJsImports mod_
    && case (planJsImports mod_, planJsImportsB3 mod_) of
      (Right plan, Right planB3) ->
        and [ lookupSiteIndexB3 planB3 (jieSnippet e, jieSafety e, jieDynamic e, jieSig e)
                == lookupSiteIndex plan (jieSnippet e, jieSafety e, jieDynamic e, jieSig e)
            | e <- plan
            ]
      _ -> False

emit :: String -> MstgModule -> IO Bool
emit envName mod_ = do
  mOut <- lookupEnv envName
  case mOut of
    Nothing -> return True
    Just path ->
      case compileModule wasmGcProfile mod_ (glob "main") of
        Left err -> hPutStrLn stderr ("compile failed: " ++ err) >> return False
        Right wm -> case verifyWasmModule wm of
          Left verr -> hPutStrLn stderr ("bytes verify failed: " ++ verr) >> return False
          Right _ -> BS.writeFile path (writeWasm wm) >> return True

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/sum-match-value"
          (runVals (mkModule sumCons sumTys (sumAltBody sumA)) == Right [42])
      , check "regression/tuple-default-value"
          (runVals (mkModule tupCons tupTys tupleBody) == Right [3])
      , check "regression/heap-box-value"
          (runVals (mkModule heapCons heapTys (heapAltBody hLeaf)) == Right [7])
      , check "regression/call-data-alt-value"
          (runVals pairCallMod == Right [2])
      , check "regression/call-heap-box-value"
          (runVals hboxCallMod == Right [7])
      , check "regression/sum-default-value"
          (runVals (mkModule sumCons sumTys
            (letInt "x" 1 42
              (MCase (MUnboxedReturn sumA [v "x" 1]) (bnd (localIdent "uw" 2) [])
                (MMultiAlt 1)
                [MstgAlt MDefaultAlt [bnd (localIdent "y" 3) [intR]]
                  (MVar (localIdent "y" 3))]))) == Right [42])
      , check "regression/js-plan-sigs"
          (planSigs modJ == Right [FuncType [VT_I64, extSort] [VT_I64]
                                  , FuncType [extSort, VT_I64] [VT_I64]])
      , check "regression/js-plan-self-resolves" (planSelfResolves modJ)
      , check "regression/js-static-compiles"
          (case compileModule wasmGcProfile modJ (glob "main") of
            Left _ -> False
            Right _ -> True)
      , check "regression/js-dynamic-compiles"
          (case compileModule wasmGcProfile
                  (mkModule [] [] (letInt "a" 1 3 (jsDyn [nullAddr, v "a" 1] [intR])))
                  (glob "main") of
            Left _ -> False
            Right _ -> True)
      , check "positive/b3-plan-agrees" (planB3Agrees modJ)
      , check "positive/js-safe-safety"
          (case compileModule wasmGcProfile
                  (mkModule [] []
                    (letInt "a" 1 3
                      (MOp (MForeignStatic "javascript" "safe" "$1" False) [v "a" 1] [intR] Nothing)))
                  (glob "main") of
            Left _ -> False
            Right _ -> True)
      , check "positive/js-interruptible-safety"
          (case compileModule wasmGcProfile
                  (mkModule [] []
                    (letInt "a" 1 3
                      (MOp (MForeignStatic "javascript" "interruptible" "$1" False) [v "a" 1] [intR] Nothing)))
                  (glob "main") of
            Left _ -> False
            Right _ -> True)
      , check "positive/plan-dedup-first-occurrence"
          (planSigs modJdup == planSigs modJ)
      , check "negative/sum-tag-mismatch"
          (refusesWith (mkModule sumCons sumTys (sumAltBody sumB))
            "disagrees with scrutinee constructor")
      , check "negative/heap-con-mismatch"
          (refusesWith (mkModule heapCons heapTys (heapAltBody hLeaf2))
            "disagrees with scrutinee constructor")
      , check "negative/neg-unboxed-arity"
          (refusesWith negArityMod "unboxed rep arity must be non-negative")
      , check "negative/js-export-multi-result"
          (refusesExportWith exportMod [("pair", glob "pair2")]
            "multi-value JavaScript results are unsupported")
      , check "negative/js-void-arg"
          (refusesWith voidArgMod "void argument cannot cross the JavaScript boundary")
      , check "negative/js-placeholder-over-arity"
          (refusesWith (mkModule [] [] (letInt "a" 1 3
            (jsStatic "$3" [v "a" 1, nullAddr] [intR])))
            "snippet placeholder $3 out of range for arity 2")
      , check "negative/js-dynamic-target"
          (refusesWith (mkModule [] [] (letInt "a" 1 3
            (jsDyn [v "a" 1] [intR])))
            "dynamic JavaScript target must be a JS reference")
      , check "negative/js-multi-result"
          (refusesWith (mkModule [] [] (letInt "a" 1 3
            (jsStatic "$1" [v "a" 1] [intR, intR])))
            "multi-value JavaScript results are unsupported")
      , check "negative/js-safety-bogus"
          (refusesWith (mkModule [] []
            (letInt "a" 1 3
              (MOp (MForeignStatic "javascript" "turbo" "$1" False) [v "a" 1] [intR] Nothing)))
            "unknown JavaScriptFFI safety")
      , check "negative/js-double-rep"
          (refusesWith (mkModule [] []
            (jsStatic "$1" [MLitArg (NumberLit "double" "1.5")] [intR]))
            "unsupported representation crossing the JavaScript boundary")
      , check "negative/js-dyn-no-args"
          (refusesWith (mkModule [] []
            (MOp (MForeignDynamic "javascript" "unsafe") [] [intR] Nothing))
            "dynamic JavaScript call without a target")
      , check "negative/js-snippet-zero"
          (refusesWith (mkModule [] [] (letInt "a" 1 3
            (jsStatic "$0" [v "a" 1] [intR])))
            "placeholder index must start at $1")
      , check "negative/js-snippet-empty"
          (refusesWith (mkModule [] [] (letInt "a" 1 3
            (jsStatic "" [v "a" 1] [intR])))
            "empty JavaScript snippet")
      , check "negative/js-snippet-wrapper"
          (refusesWith (mkModule [] [] (letInt "a" 1 3
            (jsStatic "wrapper" [v "a" 1] [intR])))
            "callback creation is unsupported")
      , check "negative/unboxed-arity-mismatch"
          (refusesWith (mkModule sumCons sumTys
            (letInt "x" 1 42
              (MCase (MUnboxedReturn sumA [v "x" 1]) (bnd (localIdent "uw" 2) [])
                (MMultiAlt 2)
                [MstgAlt MDefaultAlt [bnd (localIdent "y" 3) [intR]]
                  (MVar (localIdent "y" 3))])))
            "multi arity disagrees with unboxed lane count")
      , check "negative/unboxed-in-heap-position"
          (refusesWith (mkModule sumCons sumTys
            (letInt "x" 1 42 (MCon sumA [v "x" 1])))
            "unboxed constructor cannot be heap-allocated")
      ]
  bytesOk <- emit "W186_WASM_OUT" (mkModule sumCons sumTys (sumAltBody sumA))
  bytesCheck <- check "bytes/emit-ok" bytesOk
  if and results && bytesCheck
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w186 wasmgc lower triad"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/sum-match-value",
    "PASS regression/tuple-default-value",
    "PASS regression/heap-box-value",
    "PASS regression/call-data-alt-value",
    "PASS regression/call-heap-box-value",
    "PASS regression/sum-default-value",
    "PASS regression/js-plan-sigs",
    "PASS regression/js-plan-self-resolves",
    "PASS regression/js-static-compiles",
    "PASS regression/js-dynamic-compiles",
)

POSITIVE_LINES = (
    "PASS positive/b3-plan-agrees",
    "PASS positive/js-safe-safety",
    "PASS positive/js-interruptible-safety",
    "PASS positive/plan-dedup-first-occurrence",
)

NEGATIVE_LINES = (
    "PASS negative/sum-tag-mismatch",
    "PASS negative/heap-con-mismatch",
    "PASS negative/neg-unboxed-arity",
    "PASS negative/js-export-multi-result",
    "PASS negative/js-void-arg",
    "PASS negative/js-placeholder-over-arity",
    "PASS negative/js-dynamic-target",
    "PASS negative/js-multi-result",
    "PASS negative/js-safety-bogus",
    "PASS negative/js-double-rep",
    "PASS negative/js-dyn-no-args",
    "PASS negative/js-snippet-zero",
    "PASS negative/js-snippet-empty",
    "PASS negative/js-snippet-wrapper",
    "PASS negative/unboxed-arity-mismatch",
    "PASS negative/unboxed-in-heap-position",
)

BYTES_LINES = ("PASS bytes/emit-ok",)

MAKE_TARGETS = (
    "check-wasmgc-writer",
    "check-wasmgc-canonical-e2e",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _make() -> str:
    for cand in MANDATED_MAKES:
        if Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    found = shutil.which("make")
    return found if found else "make"


def _wasmtime() -> str | None:
    """Resolve wasmtime 47, or None (the wasmtime leg skips)."""
    candidates = [os.environ.get("WASMTIME"), shutil.which("wasmtime"),
                  WASMTIME_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the w186 probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW186Probe.hs"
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
    env["W186_WASM_OUT"] = str(tmp / "w186-lower-probe.wasm")
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return build, run


def _run_make(target: str, timeout: int) -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    env["PINNED_GHC"] = _ghc() or env.get("PINNED_GHC", PINNED_GHC_DEFAULT)
    return subprocess.run(
        [_make(), "--no-print-directory", target],
        capture_output=True, text=True, timeout=timeout, cwd=str(ROOT),
        env=env,
    )


class MbW186LowerTriad(unittest.TestCase):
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
        cls.wasm_path = tmp / "w186-lower-probe.wasm"
        cls.make_runs = {t: _run_make(t, 900) for t in MAKE_TARGETS}

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- probe triad ---------------------------------------------

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg=f"probe build failed:\n{self.probe_build.stderr}",
        )

    def test_probe_regression_lines(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_probe_positive_lines(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_probe_negative_lines(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_probe_bytes_emit(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        for line in BYTES_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertTrue(self.wasm_path.is_file(), "no probe wasm emitted")

    # -- external oracles -----------------------------------------

    def test_wasmtime_invoke_main(self) -> None:
        wasmtime = _wasmtime()
        if wasmtime is None:
            raise unittest.SkipTest("no wasmtime available (WASMTIME/PATH)")
        if not self.wasm_path.is_file():
            raise unittest.SkipTest("no probe wasm emitted")
        run = subprocess.run(
            [wasmtime, "run", "--invoke", "main", str(self.wasm_path)],
            capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(run.returncode, 0,
                         msg=f"wasmtime invoke failed:\n{run.stderr}")
        self.assertIn("42", run.stdout)

    def test_wasmgc_make_targets(self) -> None:
        for target in MAKE_TARGETS:
            with self.subTest(target=target):
                run = self.make_runs[target]
                self.assertEqual(run.returncode, 0,
                                 msg=f"make {target} failed:\n"
                                     f"{run.stdout[-4000:]}\n{run.stderr[-4000:]}")


if __name__ == "__main__":
    unittest.main()

