#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""w262-08 triad: MSTG -> WasmGC multi-constructor ADT subtyping,
``br_on_cast`` / ``br_table`` tag-switch dispatch, and indirect
PAP/closure call-table element emission.

Defect/gap (owned files ``native-hs/wasmgc/MstgToWasmGc.hs``,
``WasmGcClosureLayout.hs``, ``WasmGcBinaryWriter.hs``): algebraic
cases lowered through a ``struct.get 0`` tag if-chain only. The
``br_on_cast`` and ``br_table`` instructions existed in the AST,
writer and verifier but the production lowering never emitted them,
so constructor dispatch never used the GC subtyping relation
(constructor structs subtyping their per-tycon base struct in the
leading ``rec`` group) as a safe typed switch. Duplicate or negative
constructor tags were accepted silently. The declarative element
segment (the ``ref.func`` call table) was collected by an MSTG-level
walk that could miss ``ref.func`` sites the compiled bodies actually
emit (e.g. lifted-let closures), and the checked writer path had no
dispatch-immediate bounds gate of its own.

Fix: ``cmpAlgCase`` now dispatches dense-tag ADT cases through a
nested-block ``br_table`` tag switch (``struct.get`` on the base tag
field, normalised by the minimum tag) with a per-arm ``br_on_cast``
narrowing block before field ``struct.get`` reads, and sparse-tag
cases through a sequential ``br_on_cast`` matched-block chain.
``buildTypeEnv`` refuses duplicate/negative per-tycon tags fail
closed. The element segment is unioned with every ``I_RefFunc``
index present in the compiled bodies. ``WasmGcBinaryWriter`` gains
``checkDispatchBounds`` on the checked emission path (type/label/
field indices and ``ref.func`` call-table cover). ``WasmGcClosureLayout``
gains ``adtGroupsOf`` (per-tycon base/constructor ``rec``-group
subtyping census over real MSTG declarations), ``dispatchCensus``
and ``checkCallTable``.

Triad (INV-QUAL-007), real MSTG 3.0 modules through the production
``compileModule -> verifyWasmModule -> writeWasmEither ->
verifyWasmGcBytes`` pipeline (INV-TEST-004: no hand-coded benchmark
emitters):

* regression (failing before the fix): a three-constructor ADT case
  emits both ``br_on_cast`` and ``br_table`` dispatch (the stock
  if-chain emitted neither), duplicate-tag declarations refuse, and
  the ``adtGroupsOf``/``dispatchCensus``/``checkCallTable`` layout
  entry points exist and agree with the declarations;
* positive (+): dense-tag, sparse-tag (``br_on_cast`` chain),
  single-constructor, with-default, and PAP call-table programs
  compile, verify (AST and bytes), and carry the expected ``rec``
  subtyping groups (base supers ``[0]``, constructor supers
  ``[base]``, tag field first);
* negative (-): duplicate tag, negative tag, alt binder arity
  mismatch, foreign-tycon alternative, unknown constructor, a
  tampered supertype edge, and writer-level bad ``struct.get`` /
  ``br_on_cast`` type indices plus an uncovered ``ref.func`` all
  fail closed (``refuse-wasmgc:`` / ``writer:``), zero crashes;
* external validators: emitted bytes must pass ``wasmtime compile``
  and/or ``wasm-tools validate`` when present (at least one must be
  present in the Nix dev shell; no silent skips).

Failing-first evidence: against the pre-patch sources the probe does
not build (no ``adtGroupsOf``/``dispatchCensus``/``checkCallTable``
exports) and the stock lowering emits zero ``I_BrOnCast`` /
``I_BrTable`` sites for the ADT program.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

MSTG_TO_WASMG = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
CLOSURE_LAYOUT = ROOT / "native-hs" / "wasmgc" / "WasmGcClosureLayout.hs"
BINARY_WRITER = ROOT / "native-hs" / "wasmgc" / "WasmGcBinaryWriter.hs"

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w262-08 probe: WasmGC multi-constructor ADT subtyping +
-- br_on_cast/br_table dispatch + PAP/closure call-table triad over
-- real MSTG 3.0 modules through the production pipeline.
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
  ( CompositeType (..)
  , Instr (..)
  , RecGroup (..)
  , RefType (..)
  , HeapType (..)
  , FieldType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , flattenTypes
  )
import WasmGcBinaryWriter (writeWasmEither)
import WasmGcClosureLayout
  ( AdtConDesc (..)
  , AdtGroupDesc (..)
  , DispatchCensus (..)
  , adtGroupsOf
  , checkCallTable
  , dispatchCensus
  )
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ------------------------------------------------------------ builders

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

gV, gC, gT :: String -> String -> MstgIdent
gV mod_ name = MstgIdent (Just "wu07") (Just mod_) "v" name Nothing Nothing
gC mod_ name = MstgIdent (Just "wu07") (Just mod_) "c" name Nothing Nothing
gT mod_ name = MstgIdent (Just "wu07") (Just mod_) "t" name Nothing Nothing

lI :: String -> Integer -> MstgBinder
lI name ord = MstgBinder (MstgIdent Nothing Nothing "v" name Nothing (Just ord)) [intR] Nothing

lL :: String -> Integer -> MstgBinder
lL name ord = MstgBinder (MstgIdent Nothing Nothing "v" name Nothing (Just ord)) [liftedR] Nothing

num :: Integer -> MstgArg
num n = MLitArg (NumberLit "int" (show n))

var :: MstgIdent -> MstgArg
var = MVarArg

iop :: String -> [MstgArg] -> MstgExpr
iop op args = MOp (MPrimOp op) args [intR] Nothing

gFn :: String -> String -> [MstgBinder] -> MstgExpr -> MstgBind
gFn mod_ name args body =
  MstgBind
    (MstgBinder (gV mod_ name) [intR] Nothing)
    (MClosure "updatable" "dont-care" [] args body Nothing Nothing)

mlet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
mlet binder rhs body = MLet False [MstgBind binder rhs] body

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

fnItem :: MstgBind -> MstgItem
fnItem bind = MBindGroup False [bind]

-- ------------------------------------------------------------ Shape ADT

-- | @Shape@: MkCircle Int (tag t1), MkRect Int Int (tag t2),
-- MkPoint (tag t3); tags are parameters so dense/sparse/duplicate/
-- negative variants share one builder.
shapeCons :: String -> Integer -> Integer -> Integer -> [MstgDataCon]
shapeCons mod_ t1 t2 t3 =
  [ MstgDataCon (gC mod_ "MkCircle") (gT mod_ "Shape") t1 1 (FieldReps [intR])
  , MstgDataCon (gC mod_ "MkRect") (gT mod_ "Shape") t2 2 (FieldReps [intR, intR])
  , MstgDataCon (gC mod_ "MkPoint") (gT mod_ "Shape") t3 0 (FieldReps [])
  ]

shapeTy :: String -> Integer -> Integer -> Integer -> MstgTyCon
shapeTy mod_ t1 t2 t3 =
  MstgTyCon (gT mod_ "Shape")
    [(gC mod_ "MkCircle", t1), (gC mod_ "MkRect", t2), (gC mod_ "MkPoint", t3)]

s1, x10, w11, h12 :: MstgIdent
s1 = MstgIdent Nothing Nothing "v" "s" Nothing (Just 1)
x10 = MstgIdent Nothing Nothing "v" "x" Nothing (Just 10)
w11 = MstgIdent Nothing Nothing "v" "w" Nothing (Just 11)
h12 = MstgIdent Nothing Nothing "v" "h" Nothing (Just 12)

-- | @main s = case s of MkCircle x -> x+1; MkRect w h -> w+h;
-- MkPoint -> 0@ (no default), parameterised over tags/constructor
-- set so negative variants reuse the shape.
shapeMain :: String -> [MstgAlt] -> MstgBind
shapeMain mod_ alts =
  gFn mod_ "main" [lL "s" 1]
    (MCase (MVar s1) (lL "cs" 2) (MAlgAlt (gT mod_ "Shape")) alts)

shapeAlts :: String -> [MstgAlt]
shapeAlts mod_ =
  [ MstgAlt (MDataAlt (gC mod_ "MkCircle")) [lI "x" 10] (iop "+#" [var x10, num 1])
  , MstgAlt (MDataAlt (gC mod_ "MkRect")) [lI "w" 11, lI "h" 12] (iop "+#" [var w11, var h12])
  , MstgAlt (MDataAlt (gC mod_ "MkPoint")) [] (MLit (NumberLit "int" "0"))
  ]

progAlg3 :: (MstgModule, MstgIdent)
progAlg3 = mkShape "Alg3" 1 2 3 (shapeAlts "Alg3")

progAlgSparse :: (MstgModule, MstgIdent)
progAlgSparse = mkShape "AlgS" 1 3 7 (shapeAlts "AlgS")

progAlgDefault :: (MstgModule, MstgIdent)
progAlgDefault = mkShape "AlgD" 1 2 3
  (shapeAlts "AlgD" ++ [MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "99"))])

mkShape :: String -> Integer -> Integer -> Integer -> [MstgAlt] -> (MstgModule, MstgIdent)
mkShape mod_ t1 t2 t3 alts =
  ( mkModule mod_ (shapeCons mod_ t1 t2 t3) [shapeTy mod_ t1 t2 t3]
      [fnItem (shapeMain mod_ alts)]
  , gV mod_ "main"
  )

-- | Single-constructor ADT: @One = MkOne Int@.
progAlgSingle :: (MstgModule, MstgIdent)
progAlgSingle =
  ( mkModule "Alg1" [con] [ty] [fnItem mainBind], gV "Alg1" "main" )
  where
    con = MstgDataCon (gC "Alg1" "MkOne") (gT "Alg1" "One") 1 1 (FieldReps [intR])
    ty = MstgTyCon (gT "Alg1" "One") [(gC "Alg1" "MkOne", 1)]
    mainBind =
      gFn "Alg1" "main" [lL "s" 1]
        (MCase (MVar s1) (lL "cs" 2) (MAlgAlt (gT "Alg1" "One"))
          [MstgAlt (MDataAlt (gC "Alg1" "MkOne")) [lI "x" 10] (iop "+#" [var x10, num 1])])

-- | PAP call-table program: @main m = let p = <add2 10> in p m@.
add2Bind' :: String -> MstgBind
add2Bind' mod_ =
  MstgBind
    (MstgBinder (gV mod_ "add2") [intR] Nothing)
    (MClosure "updatable" "dont-care" [] [lI "x" 21, lI "y" 22]
      (iop "+#" [MVarArg x21, MVarArg y22]) Nothing Nothing)
  where
    x21 = MstgIdent Nothing Nothing "v" "x" Nothing (Just 21)
    y22 = MstgIdent Nothing Nothing "v" "y" Nothing (Just 22)

progPap :: (MstgModule, MstgIdent)
progPap = (mkModule "AlgPap" [] [] [fnItem (add2Bind' "AlgPap"), fnItem mainBind], gV "AlgPap" "main")
  where
    m7 = MstgIdent Nothing Nothing "v" "m" Nothing (Just 7)
    p3 = MstgIdent Nothing Nothing "v" "p" Nothing (Just 3)
    mainBind =
      gFn "AlgPap" "main" [lI "m" 7]
        (mlet (lL "p" 3) (MThunk (MApp (gV "AlgPap" "add2") [num 10])) (MApp p3 [MVarArg m7]))

-- ------------------------------------------------------------ negatives

-- Duplicate tags (MkCircle and MkRect both tag 1).
progDupTag :: (MstgModule, MstgIdent)
progDupTag = mkShape "AlgDup" 1 1 3 (shapeAlts "AlgDup")

-- Negative tag (MkPoint tag -1).
progNegTag :: (MstgModule, MstgIdent)
progNegTag = mkShape "AlgNeg" 1 2 (-1) (shapeAlts "AlgNeg")

-- Alt binder arity mismatch: MkCircle arm binds two fields.
progBadArity :: (MstgModule, MstgIdent)
progBadArity = mkShape "AlgAr" 1 2 3 alts
  where
    alts =
      [ MstgAlt (MDataAlt (gC "AlgAr" "MkCircle")) [lI "x" 10, lI "w" 11] (MLit (NumberLit "int" "0")) ]

-- Foreign-tycon alternative under a Shape case.
progWrongTycon :: (MstgModule, MstgIdent)
progWrongTycon = (mkModule "AlgWrong" cons tys [fnItem mainBind], gV "AlgWrong" "main")
  where
    cons = shapeCons "AlgWrong" 1 2 3
      ++ [MstgDataCon (gC "AlgWrong" "MkBox") (gT "AlgWrong" "Box") 1 1 (FieldReps [intR])]
    tys = [shapeTy "AlgWrong" 1 2 3, MstgTyCon (gT "AlgWrong" "Box") [(gC "AlgWrong" "MkBox", 1)]]
    mainBind = shapeMain "AlgWrong"
      [MstgAlt (MDataAlt (gC "AlgWrong" "MkBox")) [lI "x" 10] (MLit (NumberLit "int" "0"))]

-- Unknown constructor alternative.
progUnknownCon :: (MstgModule, MstgIdent)
progUnknownCon = mkShape "AlgUnk" 1 2 3
  [MstgAlt (MDataAlt (gC "AlgUnk" "MkNope")) [] (MLit (NumberLit "int" "0"))]

-- ------------------------------------------------------------ checks

hasPrefix :: String -> Bool
hasPrefix err = "refuse-wasmgc:" `isInfixOf` err

writerPrefix :: String -> Bool
writerPrefix err = "writer:" `isInfixOf` err

-- | Tamper: drop the supertype edge of the first Shape constructor
-- subtype (flattened index 3) in the leading rec group.
tamperSuper :: WasmModule -> WasmModule
tamperSuper wmod = wmod {wmTypes = go (wmTypes wmod)}
  where
    go (RecGroup subs : rest) = RecGroup (zipWith tame [(0 :: Int) ..] subs) : rest
      where
        tame 3 sub = sub {stSupers = []}
        tame _ sub = sub
    go other = other

main :: IO ()
main = do
  failures <- newIORef ([] :: [String])
  outPath <- lookupEnv "W262_WASM_OUT"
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
      verified label mwmod = case mwmod of
        Just wmod -> case (verifyWasmModule wmod, writeWasmEither wmod) of
          (Right _, Right bs) -> case verifyWasmGcBytes bs of
            Right _ -> pass label
            Left err -> fail_ label ("bytes verify: " ++ take 200 err)
          (Left err, _) -> fail_ label ("ast verify: " ++ take 200 err)
          (_, Left err) -> fail_ label ("emit: " ++ take 200 err)
        Nothing -> fail_ label "no module"
  -- regression: exact failing-first reproducers ----------------------
  mAlg <- compiled "reg-adt3-lowers" progAlg3
  case mAlg of
    Just wmod -> case dispatchCensus wmod of
      Right cen
        | dcBrOnCast cen >= 3 -> pass "reg-adt3-br-on-cast"
        | otherwise -> fail_ "reg-adt3-br-on-cast" ("br_on_cast=" ++ show (dcBrOnCast cen) ++ ", want >=3")
      Left err -> fail_ "reg-adt3-br-on-cast" ("census: " ++ take 200 err)
    Nothing -> fail_ "reg-adt3-br-on-cast" "no module"
  case mAlg of
    Just wmod -> case dispatchCensus wmod of
      Right cen
        | dcBrTable cen == 1 -> pass "reg-adt3-br-table"
        | otherwise -> fail_ "reg-adt3-br-table" ("br_table=" ++ show (dcBrTable cen) ++ ", want 1")
      Left err -> fail_ "reg-adt3-br-table" ("census: " ++ take 200 err)
    Nothing -> fail_ "reg-adt3-br-table" "no module"
  case mAlg of
    Just wmod -> case progAlg3 of
      (mod_, _) -> case adtGroupsOf mod_ wmod of
        Right [grp]
          | map acTag (agCons grp) == [1, 2, 3]
          , map acFields (agCons grp) == [2, 3, 1]
          , all (\c -> acSupers c == [agBaseIdx grp]) (agCons grp) ->
            pass "reg-adt3-rec-group"
          | otherwise -> fail_ "reg-adt3-rec-group" ("groups=" ++ show grp)
        Right grps -> fail_ "reg-adt3-rec-group" ("want 1 group, got " ++ show (length grps))
        Left err -> fail_ "reg-adt3-rec-group" ("adtGroupsOf: " ++ err)
    Nothing -> fail_ "reg-adt3-rec-group" "no module"
  refused "reg-adt-dup-tag-refuses" progDupTag
  case mAlg of
    Just wmod -> case (verifyWasmModule wmod, writeWasmEither wmod) of
      (Right summaryA, Right bs) -> case verifyWasmGcBytes bs of
        Right summaryB
          | sumTypeCount summaryA == sumTypeCount summaryB
          , sumFuncCount summaryA == sumFuncCount summaryB -> do
              pass "reg-adt3-module-bytes-agree"
              case outPath of
                Just path -> do
                  BS.writeFile path bs
                  pass "bytes-adt3-written"
                Nothing -> fail_ "bytes-adt3-written" "W262_WASM_OUT unset"
          | otherwise -> fail_ "reg-adt3-module-bytes-agree" "AST/bytes summary disagreement"
        Left err -> fail_ "reg-adt3-module-bytes-agree" ("bytes verify: " ++ take 200 err)
      (Left err, _) -> fail_ "reg-adt3-module-bytes-agree" ("AST verify: " ++ take 200 err)
      (_, Left err) -> fail_ "reg-adt3-module-bytes-agree" ("emit: " ++ take 200 err)
    Nothing -> fail_ "reg-adt3-module-bytes-agree" "no module"
  -- positive (+) ------------------------------------------------------
  verified "pos-adt3-verified" mAlg
  mSparse <- compiled "pos-adt-sparse-lowers" progAlgSparse
  verified "pos-adt-sparse-verified" mSparse
  case mSparse of
    Just wmod -> case dispatchCensus wmod of
      Right cen
        | dcBrOnCast cen >= 3 && dcBrTable cen == 0 -> pass "pos-adt-sparse-br-on-cast-chain"
        | otherwise -> fail_ "pos-adt-sparse-br-on-cast-chain"
            ("br_on_cast=" ++ show (dcBrOnCast cen) ++ " br_table=" ++ show (dcBrTable cen))
      Left err -> fail_ "pos-adt-sparse-br-on-cast-chain" ("census: " ++ take 200 err)
    Nothing -> fail_ "pos-adt-sparse-br-on-cast-chain" "no module"
  case mSparse of
    Just wmod -> case progAlgSparse of
      (mod_, _) -> case adtGroupsOf mod_ wmod of
        Right [grp]
          | map acTag (agCons grp) == [1, 3, 7] -> pass "pos-adt-sparse-tags"
          | otherwise -> fail_ "pos-adt-sparse-tags" ("tags=" ++ show (map acTag (agCons grp)))
        Right grps -> fail_ "pos-adt-sparse-tags" ("want 1 group, got " ++ show (length grps))
        Left err -> fail_ "pos-adt-sparse-tags" ("adtGroupsOf: " ++ err)
    Nothing -> fail_ "pos-adt-sparse-tags" "no module"
  mDefault <- compiled "pos-adt-default-lowers" progAlgDefault
  verified "pos-adt-default-verified" mDefault
  mSingle <- compiled "pos-adt-single-lowers" progAlgSingle
  verified "pos-adt-single-verified" mSingle
  case mSingle of
    Just wmod -> case dispatchCensus wmod of
      Right cen
        | dcBrOnCast cen >= 1 -> pass "pos-adt-single-br-on-cast"
        | otherwise -> fail_ "pos-adt-single-br-on-cast" ("br_on_cast=" ++ show (dcBrOnCast cen))
      Left err -> fail_ "pos-adt-single-br-on-cast" ("census: " ++ take 200 err)
    Nothing -> fail_ "pos-adt-single-br-on-cast" "no module"
  -- Pap call table: the pap target funcref must be elem-covered.
  mPap <- compiled "pos-pap-lowers" progPap
  case mPap of
    Just wmod -> case checkCallTable wmod of
      Right idxs
        | 0 `elem` idxs -> pass "pos-pap-call-table-covered"
        | otherwise -> fail_ "pos-pap-call-table-covered" ("elem idxs=" ++ show idxs ++ ", want add2 (0)")
      Left err -> fail_ "pos-pap-call-table-covered" ("checkCallTable: " ++ take 200 err)
    Nothing -> fail_ "pos-pap-call-table-covered" "no module"
  verified "pos-pap-verified" mPap
  -- rec-group shape: base supers [0] and i32 tag field first.
  case mAlg of
    Just wmod -> case flattenTypes (wmTypes wmod) of
      (_closure : _thunk : base : con1 : _rest)
        | stSupers base == [0]
        , stComp base == CT_Struct [FieldType False (ST_Val VT_I32)]
        , stSupers con1 == [2] ->
          pass "pos-rec-base-shape"
        | otherwise -> fail_ "pos-rec-base-shape"
            ("base=" ++ show base ++ " con1=" ++ show con1)
      _ -> fail_ "pos-rec-base-shape" "leading rec group too short"
    Nothing -> fail_ "pos-rec-base-shape" "no module"
  -- negative (-) --------------------------------------------------------
  refused "neg-adt-neg-tag" progNegTag
  refused "neg-adt-binder-arity" progBadArity
  refused "neg-adt-wrong-tycon-alt" progWrongTycon
  refused "neg-adt-unknown-con" progUnknownCon
  case mAlg of
    Just wmod -> case progAlg3 of
      (mod_, _) -> case adtGroupsOf mod_ (tamperSuper wmod) of
        Left err
          | "refuse-wasmgc:" `isInfixOf` err -> pass "neg-adt-tampered-super"
          | otherwise -> fail_ "neg-adt-tampered-super" ("wrong refusal: " ++ take 200 err)
        Right _ -> fail_ "neg-adt-tampered-super" "accepted tampered supertype edge"
    Nothing -> fail_ "neg-adt-tampered-super" "no module"
  -- Writer-level fail-closed dispatch bounds.
  case mAlg of
    Just wmod -> case funcsWithBody tamperStructGet wmod of
      Nothing -> fail_ "neg-writer-bad-struct-get" "no funcs to tamper"
      Just bad -> case writeWasmEither bad of
        Left err
          | writerPrefix err -> pass "neg-writer-bad-struct-get"
          | otherwise -> fail_ "neg-writer-bad-struct-get" ("wrong refusal: " ++ take 200 err)
        Right _ -> fail_ "neg-writer-bad-struct-get" "emitted bytes for struct.get 9999"
    Nothing -> fail_ "neg-writer-bad-struct-get" "no module"
  case mAlg of
    Just wmod -> case funcsWithBody tamperBrOnCast wmod of
      Nothing -> fail_ "neg-writer-bad-br-on-cast" "no funcs to tamper"
      Just bad -> case writeWasmEither bad of
        Left err
          | writerPrefix err -> pass "neg-writer-bad-br-on-cast"
          | otherwise -> fail_ "neg-writer-bad-br-on-cast" ("wrong refusal: " ++ take 200 err)
        Right _ -> fail_ "neg-writer-bad-br-on-cast" "emitted bytes for br_on_cast HT_Var 9999"
    Nothing -> fail_ "neg-writer-bad-br-on-cast" "no module"
  case mPap of
    Just wmod -> case writeWasmEither wmod {wmElems = []} of
      Left err
        | writerPrefix err -> pass "neg-writer-uncovered-ref-func"
        | otherwise -> fail_ "neg-writer-uncovered-ref-func" ("wrong refusal: " ++ take 200 err)
      Right _ -> fail_ "neg-writer-uncovered-ref-func" "emitted uncovered ref.func"
    Nothing -> fail_ "neg-writer-uncovered-ref-func" "no module"
  -- verdict -------------------------------------------------------------
  remaining <- readIORef failures
  case remaining of
    [] -> exitSuccess
    _ -> do
      hPutStrLn stderr ("failures: " ++ show (length remaining))
      exitFailure
  where
    funcsWithBody body wmod = case wmFuncs wmod of
      [] -> Nothing
      (f0 : rest) -> Just wmod {wmFuncs = f0 {wfBody = body} : rest}
    tamperStructGet = [I_StructGet 9999 0]
    tamperBrOnCast =
      [I_BrOnCast 0 (RefType True (HT_Var 9999)) (RefType True HT_Any)]
"""

REGRESSION_LINES = (
    "PASS reg-adt3-lowers",
    "PASS reg-adt3-br-on-cast",
    "PASS reg-adt3-br-table",
    "PASS reg-adt3-rec-group",
    "PASS reg-adt-dup-tag-refuses",
    "PASS reg-adt3-module-bytes-agree",
)

POSITIVE_LINES = (
    "PASS pos-adt3-verified",
    "PASS pos-adt-sparse-lowers",
    "PASS pos-adt-sparse-verified",
    "PASS pos-adt-sparse-br-on-cast-chain",
    "PASS pos-adt-sparse-tags",
    "PASS pos-adt-default-lowers",
    "PASS pos-adt-default-verified",
    "PASS pos-adt-single-lowers",
    "PASS pos-adt-single-verified",
    "PASS pos-adt-single-br-on-cast",
    "PASS pos-pap-lowers",
    "PASS pos-pap-call-table-covered",
    "PASS pos-pap-verified",
    "PASS pos-rec-base-shape",
)

NEGATIVE_LINES = (
    "PASS neg-adt-neg-tag",
    "PASS neg-adt-binder-arity",
    "PASS neg-adt-wrong-tycon-alt",
    "PASS neg-adt-unknown-con",
    "PASS neg-adt-tampered-super",
    "PASS neg-writer-bad-struct-get",
    "PASS neg-writer-bad-br-on-cast",
    "PASS neg-writer-uncovered-ref-func",
)

BYTES_LINES = (
    "PASS bytes-adt3-written",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs fail, not skip)."""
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
    """Build the ADT/table probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW262AdtProbe.hs"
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
        capture_output=True, text=True, timeout=900, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    env = dict(os.environ)
    env["W262_WASM_OUT"] = str(tmp / "w262-adt3.wasm")
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return build, run


class MbW262WasmgcAdtTableTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise AssertionError("no GHC available (PINNED_GHC/PATH/~/.ghcup)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        cls.wasm_path = tmp / "w262-adt3.wasm"

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- source discipline: production pipeline, owned files -----------

    def test_owned_sources_carry_dispatch(self) -> None:
        lower = MSTG_TO_WASMG.read_text(encoding="utf-8")
        self.assertIn("I_BrOnCast", lower)
        self.assertIn("I_BrTable", lower)
        writer = BINARY_WRITER.read_text(encoding="utf-8")
        self.assertIn("checkDispatchBounds", writer)
        layout = CLOSURE_LAYOUT.read_text(encoding="utf-8")
        self.assertIn("adtGroupsOf", layout)
        self.assertIn("dispatchCensus", layout)
        self.assertIn("checkCallTable", layout)

    def test_no_handcoded_benchmark_emitters(self) -> None:
        for path in (MSTG_TO_WASMG, CLOSURE_LAYOUT, BINARY_WRITER):
            src = path.read_text(encoding="utf-8")
            for forbidden in ("WasmGcLiveWasiEmitter", "WasmGcLiveBenchCorpus",
                              "WasmGcBenchCorpus", "LlvmPhaseB"):
                self.assertNotIn(forbidden, src, msg=f"{path.name} mentions {forbidden}")

    # -- regression: exact failing-first reproducers -------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (lowering not -Wall -Werror clean):\n"
            f"{self.probe_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) ----------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) ----------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- emitted bytes: independent opcode scan + external engines -----

    def test_bytes_emitted_and_carry_gc_dispatch_opcodes(self) -> None:
        for line in BYTES_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertTrue(self.wasm_path.is_file(),
                        msg="probe did not emit w262-adt3.wasm")
        data = self.wasm_path.read_bytes()
        self.assertTrue(data.startswith(b"\x00asm\x01\x00\x00\x00"))
        # br_on_cast is the GC-prefixed opcode 0xFB 0x18; the nested
        # tag switch uses br_table 0x0E. Raw byte presence alone can
        # false-positive, so the Haskell census legs above are the
        # authoritative count; this is the independent byte witness.
        self.assertIn(b"\xfb\x18", data)

    def test_external_validator_accepts_probe_bytes(self) -> None:
        self.assertTrue(self.wasm_path.is_file(),
                        msg="probe did not emit w262-adt3.wasm")
        validators: list[tuple[str, list[str]]] = []
        wasmtime = _tool("wasmtime")
        if wasmtime is not None:
            validators.append((wasmtime, ["compile", str(self.wasm_path),
                                            "-o", str(self.wasm_path.with_suffix(".cwasm"))]))
        wasm_tools = _tool("wasm-tools")
        if wasm_tools is not None:
            validators.append((wasm_tools, ["validate", str(self.wasm_path)]))
        self.assertTrue(
            validators,
            msg="no external Wasm validator available "
                "(wasmtime/wasm-tools on PATH in the Nix dev shell is required)")
        for tool, args in validators:
            with self.subTest(tool=tool, args=args[0]):
                run = subprocess.run(
                    [tool, *args], capture_output=True, text=True, timeout=300)
                self.assertEqual(
                    run.returncode, 0,
                    msg=f"{tool} {args[0]} rejected the ADT module:\n"
                        f"{(run.stdout + run.stderr)[-4000:]}")


if __name__ == "__main__":
    unittest.main(verbosity=2)
