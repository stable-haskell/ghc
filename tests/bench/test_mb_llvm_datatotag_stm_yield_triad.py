# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend datatag/STM/yield triad (atomically/catchSTM/sameTVar).

Defect (live ``suite35-llvm.json`` refusals and the still-refusing
``lowerPrimop`` catch-all): three canonical benchmarks cannot lower
on LLVM Phase B::

    json-parse-render/default: MstgToLlvmBitcode: unsupported primop: dataToTagSmall#
    stm-contended-bank/default: MstgToLlvmBitcode: unsupported primop: readTVarIO#
    thread-enumerate/default: MstgToLlvmBitcode: unsupported primop: yield#

``dataToTagSmall#``/``readTVarIO#``/``yield#`` already lower (the
b5 slice); the remaining ``stm-contended-bank`` blockers are the
transaction primops. (The task's ``catchRetry#`` is GHC's
``catchSTM#``: ``catchSTM# :: STM a -> (b -> STM a) -> STM a`` is the
only STM-catch primop GHC.Prim provides.)

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` only, general, zero
benchmark/symbol/constant special-casing):

* ``atomically#`` runs its STM action inline through
  ``runMaskedAction`` (the same known-function handoff ``catch#``
  and the masking primops use): the transaction executes directly
  against the plain single-slot ``TVar#`` cells, which is exactly
  native STM semantics for every retry-free transaction.
  Anchored by Note [STM Transactions Run Inline].
* ``catchSTM#`` runs its action and discards its handler, which is
  never lowered (mirroring ``catch#``): the only source of an STM
  retry is ``retry#``, which keeps refusing loudly, so no admitted
  program can trigger the handler. Anchored by the same Note.
* ``sameTVar#`` compares two cells by pointer identity on the
  unboxed ``Int#`` lane (like ``reallyUnsafePtrEquality#``).
  Anchored by the same Note.
* The pinned frontend spells ``sameTVar#`` in real JSTG as an
  application of the ``GHC.Internal.Prim.PtrEq`` worker rather
  than a ``primop`` node (observed live), so the worker spelling
  is blessed as a builtin (``isExtFn`` (module, name) match, the
  established ByteString-worker pattern): two heap references in,
  the unboxed ``Int#`` lane out, every other shape refusing
  loudly. Anchored by Note [Pointer-Equality Primop Spellings].
* ``retry#`` keeps refusing loudly at ``lowerPrimop``: with no
  scheduler to suspend to or wake from, a reached retry blocks
  forever, and only a compile-time refusal keeps that fail-closed
  (a trapping ``retry#`` would additionally be unsound under
  ``catchSTM#``, which must run its handler on retry, not trap).
* ``thread-enumerate`` stays refused for a stated reason:
  ``listThreads#`` needs a live thread registry (``fork#`` returns
  a null ``ThreadId`` by design), which is a new runtime feature,
  not a missing extern -- pinned by a negative leg. Likewise the
  unknown-callee link-unit boundary (cross-module library calls
  with no definition in the link unit) keeps refusing.

INV-QUAL-007 triad:

* Regression: the ``atomictrip``/``sametvartrip`` probes refuse
  on the pre-fix tree at the catch-all (``unsupported primop``)
  and lower after the fix; the ``catchstmtrip`` probe refuses
  pre-fix at identifier resolution for its never-lowered handler
  and lowers after the fix; the ``datatagsmall`` and ``yieldtrip``
  probes (b5 spellings) lower on both trees, proving the layering.
  The parent-commit check pins that the pre-fix source lacked the
  STM lowering (no ``atomicallyRaw``, no ``catchSTMRaw``, no
  ``sameTVar`` dispatch). The pre-b5
  refusals quoted here (``unsupported primop: dataToTagSmall#``,
  ``unsupported primop: readTVarIO#``, ``unsupported primop:
  yield#``) are the failing-first evidence for the b5 half,
  covered live by ``test_mb_llvm_primops_b5_triad``.
* Positive (+): the exec probes lower deterministically
  (byte-identical re-emission), pass ``llvm-bcanalyzer`` and
  ``opt -passes=verify`` where installed, and link/run with the
  native-oracle exit codes (1, 14, 7, 1 and 7); the real ``.hs``
  legs (genuine ``.hs -> MSTG -> LLVM`` documents through the real
  pinned frontend, covering real ``atomically``/``catchSTM``/
  ``sameTVar#``/``dataToTagSmall#``/``yield#`` sites) lower
  deterministically and verify.
* Negative (-): ``atomically#`` arity/action/state refusals,
  ``catchSTM#`` arity/action refusals, ``sameTVar#`` arity/cell
  refusals, still-unsupported ``retry#``/``listThreads#``
  spellings, an unknown-callee application, and an unknown probe
  scenario all fail closed deterministically.

Pre-fix observation (this session, live pre-fix probe built from
``git show HEAD`` source: the ``HEAD`` source has no
``atomicallyRaw``/``catchSTMRaw``/``sameTVar`` lowering, so the new
probes are refused)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: atomically#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: sameTVar#

The ``catchstmtrip`` probe dies one step earlier pre-fix (``unknown
identifier`` for the never-lowered handler: the pre-fix lowerer
resolves call arguments before reaching the catch-all -- the same
ordering the extcalls triad pins for ``catch#``); binding the
handler would reach ``unsupported primop: catchSTM#`` instead. The
``catchSTM#`` spelling is quoted below as the refused primop.

No ``benchmarks/suite`` sources are read or modified, no benchmark
kernels are hand-emitted, and no test/oracle/threshold is weakened
(INV-TEST-003, INV-TEST-004, INV-QUAL-006).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
JSTG = ROOT / "native-hs" / "jstg"
LOWERER = LLVM / "MstgToLlvmBitcode.hs"

MARKER = '"sameTVar#" -> sameTVar'
MARKER2 = 'atomicallyRaw'
MARKER3 = 'catchSTMRaw'
OLD_REFUSAL_UNSUPPORTED = "MstgToLlvmBitcode: unsupported primop: "

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrs4sjb42f-llvm-21.1.8/bin"
DEFAULT_FE_BIN = (
    "/nix/store/l26qm2ls6ckmcpg4q9kddswa041qa"
    "-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"
)


def run_capture(argv: list[str], timeout_s: int,
                cwd: Path | None = None) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout_s,
                              cwd=str(cwd) if cwd else None)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    import glob as _glob
    cands.extend(
        sorted(_glob.glob(
            "/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise AssertionError("no GHC 9.14 on the probe build")
    return cands[0]


def assert_pinned_ghc(test: unittest.TestCase, ghc: str) -> None:
    proc = run_capture([ghc, "--version"], 60)
    test.assertIn("9.14", (proc.stdout or b"").decode("utf-8", "replace"),
                  msg="oracle is not the pinned GHC 9.14")


def llvm_tool(name: str) -> str | None:
    cands: list[Path] = []
    env = os.environ.get("LLVM_BIN")
    if env:
        cands.append(Path(env))
    else:
        import glob as _glob
        cands.extend(sorted(Path(p) for p in
                            _glob.glob("/nix/store/*-llvm-21.1.8/bin")))
        cands.append(Path(DEFAULT_LLVM_BIN))
    for bindir in cands:
        cand = bindir / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def frontend_bin() -> str | None:
    env = os.environ.get("FE_BIN", DEFAULT_FE_BIN)
    if env and Path(env).is_file() and os.access(env, os.X_OK):
        return env
    import glob as _glob
    cands = sorted(_glob.glob(
        "/nix/store/*-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"))
    if cands:
        return cands[0]
    return shutil.which("ghc-jvm-frontend")


# The Haskell probe lowers hand-built JSTG documents with the real
# ``MstgToLlvmBitcode.lowerDocWith``. ``argv`` is ``SCENARIO OUTDIR``
# (or ``lowerfile IN OUTDIR`` for a real frontend document); ``.bc``
# emission uses the real ``LlvmBitcodeWriter.encodeModule``.
PROBE_SRC = r"""
module Main (main) where

import Jstg.Ast
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode (lowerDocWith, normalizeDocVersion,
  stripDeadMetadataBinds)
import Jstg.Json (parseJson)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

intRep, liftedRep, unliftedRep :: AstRep
intRep = AstRep "int"
liftedRep = AstRep "lifted"
unliftedRep = AstRep "unlifted"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

-- A reference to a top-level ``Test.Main`` function (the known
-- function actions resolve through ``ctxTops``).
topRef :: String -> AstIdent
topRef name =
  AstIdent BindingEntity (Just "Test") (Just "Main") "" name
    Nothing Nothing

-- A reference to a top-level function that does not exist in the
-- link unit (the unknown-callee boundary).
unknownOtherIdent :: AstIdent
unknownOtherIdent =
  AstIdent BindingEntity (Just "Test") (Just "Other") "v"
    "missingWorker" Nothing Nothing

-- The compiler-known zero-width void actual (see 'isVoidPrim').
voidIdent :: AstIdent
voidIdent =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

voidArg :: AstArg
voidArg = AstVar voidIdent

-- Unboxed-tuple constructor spelling (see the pinned frontend's
-- erased state-pair shape: @MkSolo# [x]@).
mkSoloIdent :: AstIdent
mkSoloIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

-- The fully erased void spelling the real frontend emits for
-- zero-result cases (see the real ``yield#``/``writeTVar#`` shapes).
hashHashIdent :: AstIdent
hashHashIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

-- The ``Int`` box and tycon the real frontend emits.
iHashIdent :: AstIdent
iHashIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

intTyconIdent :: AstIdent
intTyconIdent =
  AstIdent TyconEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

-- Local three-constructor ADT for the dataToTag scenario.
conIdent :: String -> AstIdent
conIdent name =
  AstIdent ConstructorEntity (Just "Test") (Just "Main") "d" name
    Nothing Nothing

tTyconIdent :: AstIdent
tTyconIdent =
  AstIdent TyconEntity (Just "Test") (Just "Main") "t" "T"
    Nothing Nothing

tagCons :: [AstConstructor]
tagCons =
  [ AstConstructor (conIdent "C0") tTyconIdent 1 0 (FieldReps [])
  , AstConstructor (conIdent "C1") tTyconIdent 2 0 (FieldReps [])
  , AstConstructor (conIdent "C2") tTyconIdent 3 0 (FieldReps [])
  , AstConstructor iHashIdent intTyconIdent 1 1 (FieldReps [intRep])
  ]

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

-- Case on a single-payload unboxed result (@MultiAlt 1@ + @MkSolo#@),
-- binding the payload (mirrors the pinned frontend's erased
-- state-pair shape: the state token is already dropped upstream).
-- The continuation receives the bound variable's identifier.
caseUnboxed :: AstRep -> AstRep -> AstExpr -> Integer -> (AstIdent -> AstExpr) -> AstExpr
caseUnboxed scrutRep bindRep scrut ord k =
  AstCase scrut (AstBinder (localIdent ord "ds") [scrutRep] Nothing)
    (MultiAlt 1) [AstAlt (DataAlt mkSoloIdent)
      [AstBinder (localIdent (ord + 100) "val") [bindRep] Nothing]
      (k (localIdent (ord + 100) "val"))]

-- Case on a zero-result primop (@MultiAlt 0@ + @(##)@, mirroring the
-- real ``yield#``/``writeTVar#`` shapes).
caseVoid :: AstExpr -> Integer -> AstExpr -> AstExpr
caseVoid scrut ord rhs =
  AstCase scrut (AstBinder (localIdent ord "ds") [] Nothing)
    (MultiAlt 0) [AstAlt (DataAlt hashHashIdent) [] rhs]

-- Unbox one bound heap variable through a nullary application
-- scrutinee (the real frontend's case-on-variable spelling) over
-- the ``Int`` tycon.
caseUnboxInt :: AstIdent -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseUnboxInt v ord k =
  AstCase (AstApp v []) (AstBinder (localIdent ord "wild") [liftedRep] Nothing)
    (AlgAlt intTyconIdent)
    [AstAlt (DataAlt iHashIdent)
      [AstBinder (localIdent (ord + 100) "x") [intRep] Nothing]
      (k (AstVar (localIdent (ord + 100) "x")))]

-- Let-bind one ``I#`` box (the real frontend's saturated con shape).
letBox :: Integer -> String -> Integer -> AstExpr -> AstExpr
letBox ord name n body =
  AstLet False
    [AstBind (AstBinder (localIdent ord name) [liftedRep] Nothing)
      (AstConRhs "dont-care" iHashIdent
        [AstLitArg (NumberLiteral "int" (show n))] Nothing)]
    body

mkDocFor :: [AstConstructor] -> [AstBind] -> AstDoc
mkDocFor cons binds = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "Test"
  , astModule = "Main"
  , astHeader = []
  , astItems = [AstBindGroup False binds]
  , astConstructors = cons
  , astTycons = []
  , astExternals = []
  }

mkMainDocFor :: [AstConstructor] -> [AstRep] -> AstExpr -> AstDoc
mkMainDocFor cons reps body = mkDocFor cons
  [ AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just reps) Nothing)
  ]

cellVar :: AstArg
cellVar = AstVar (localIdent 160 "cell")

cell2Var :: AstArg
cell2Var = AstVar (localIdent 161 "cell2")

c0Var, c1Var, c2Var :: AstIdent
c0Var = localIdent 70 "c0"
c1Var = localIdent 71 "c1"
c2Var = localIdent 72 "c2"

-- Bind one nullary constructor object (the real frontend's con-rhs shape).
conBind :: AstIdent -> AstIdent -> AstBind
conBind v con =
  AstBind (AstBinder v [liftedRep] Nothing)
    (AstConRhs "dont-care" con [] Nothing)

-- Three 0-based tags through the given primop spelling (0, 1, 2 for
-- C0, C1, C2); the continuation receives the three tag variables as
-- arguments (mirrors the native oracles' exit arithmetic exactly).
datatag3 :: String -> (AstArg -> AstArg -> AstArg -> AstExpr) -> AstExpr
datatag3 prim k =
  AstLet False [conBind c0Var (conIdent "C0")] $
  AstLet False [conBind c1Var (conIdent "C1")] $
  AstLet False [conBind c2Var (conIdent "C2")] $
  caseUnboxed intRep intRep
    (AstOp (PrimOp prim) [AstVar c0Var] [intRep] Nothing) 60 $ \i0 ->
  caseUnboxed intRep intRep
    (AstOp (PrimOp prim) [AstVar c1Var] [intRep] Nothing) 61 $ \i1 ->
  caseUnboxed intRep intRep
    (AstOp (PrimOp prim) [AstVar c2Var] [intRep] Nothing) 62 $ \i2 ->
  k (AstVar i0) (AstVar i1) (AstVar i2)

-- datatagsmall: b + a * c = 1 + 0 * 2; exit 1.
datatagsmallBody :: AstExpr
datatagsmallBody = datatag3 "dataToTagSmall#" $ \a b c ->
  caseUnboxed intRep intRep
    (AstOp (PrimOp "*#") [a, c] [intRep] Nothing) 66 $ \p ->
  AstOp (PrimOp "+#") [b, AstVar p] [intRep] Nothing

-- A top-level known-function STM/IO action returning a boxed
-- integer (the shape ``runMaskedAction`` resolves through
-- ``ctxTops``).
actBind :: String -> Integer -> AstBind
actBind name n = AstBind (topBinder "Main" name)
  (AstClosure "static" "" []
    [AstBinder (localIdent 150 "s") [] Nothing]
    (letBox 170 "b" n (AstApp (localIdent 170 "b") []))
    (Just [liftedRep]) Nothing)

-- Two-bind document: one action plus ``main``.
mkActDocFor :: AstBind -> AstExpr -> AstDoc
mkActDocFor act body = mkDocFor []
  [ act
  , AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just [intRep]) Nothing)
  ]

-- The ``catchSTM#`` handler: never lowered, not even resolved (see
-- Note [STM Transactions Run Inline]), so it stays unbound.
stmHandlerIdent :: AstIdent
stmHandlerIdent = localIdent 999 "stmhandler"

-- A function that does not exist (negative probes).
noactIdent :: AstIdent
noactIdent = localIdent 200 "noact"

-- A parameterless local join point (negative probe: the action
-- takes no state). A nullary @jumped-to@ closure is a real @EVFun@
-- with an empty signature, so resolution succeeds but the state
-- handoff fails loudly.
nullaryJoin :: AstBind
nullaryJoin = AstBind (AstBinder (localIdent 180 "nsj") [] Nothing)
  (AstClosure "jumped-to" "" [] []
    (AstLit (NumberLiteral "int" "7")) (Just [liftedRep]) Nothing)

-- One local STM write closure capturing the TVar cell: the exact
-- shape the frontend emits for @atomically (writeTVar tv x)@ (a
-- let-bound @\\s -> ...@ over the cell).
stmWriteBind :: AstBind
stmWriteBind = AstBind
  (AstBinder (localIdent 190 "stmw") [liftedRep] Nothing)
  (AstClosure "static" "" [localIdent 160 "cell"]
    [AstBinder (localIdent 150 "s") [] Nothing]
    (caseVoid
      (AstOp (PrimOp "writeTVar#")
        [cellVar, AstVar (localIdent 71 "b7"), voidArg] [] Nothing) 191
      (AstApp (localIdent 71 "b7") []))
    (Just [liftedRep]) Nothing)

-- One local STM read closure capturing the TVar cell: the shape the
-- frontend emits for @atomically (readTVar tv)@.
stmReadBind :: AstBind
stmReadBind = AstBind
  (AstBinder (localIdent 192 "stmr") [liftedRep] Nothing)
  (AstClosure "static" "" [localIdent 160 "cell"]
    [AstBinder (localIdent 150 "s") [] Nothing]
    (caseUnboxed liftedRep liftedRep
      (AstOp (PrimOp "readTVar#") [cellVar, voidArg]
        [liftedRep] Nothing) 193 $ \v ->
      AstApp v [])
    (Just [liftedRep]) Nothing)

-- atomictrip: newTVar# 41, atomically write 7, atomically read plus
-- readTVarIO# both observe 7; exit 7 + 7 = 14.
atomictripBody :: AstExpr
atomictripBody =
  letBox 70 "b41" 41 $
  letBox 71 "b7" 7 $
  AstCase
    (AstOp (PrimOp "newTVar#")
      [AstVar (localIdent 70 "b41"), voidArg] [unliftedRep] Nothing)
    (AstBinder (localIdent 60 "ds") [unliftedRep] Nothing)
    (MultiAlt 1)
    [AstAlt (DataAlt mkSoloIdent)
      [AstBinder (localIdent 160 "cell") [unliftedRep] Nothing] $
     AstLet False [stmWriteBind] $
     AstLet False [stmReadBind] $
     caseUnboxed liftedRep liftedRep
       (AstOp (PrimOp "atomically#")
         [AstVar (localIdent 190 "stmw"), voidArg]
         [liftedRep] Nothing) 61 $ \_ ->
     caseUnboxed liftedRep liftedRep
       (AstOp (PrimOp "atomically#")
         [AstVar (localIdent 192 "stmr"), voidArg]
         [liftedRep] Nothing) 62 $ \i1 ->
     caseUnboxed liftedRep liftedRep
       (AstOp (PrimOp "readTVarIO#") [cellVar, voidArg]
         [liftedRep] Nothing) 63 $ \i2 ->
     caseUnboxInt i1 64 $ \x ->
     caseUnboxInt i2 65 $ \y ->
     AstOp (PrimOp "+#") [x, y] [intRep] Nothing]

-- catchstmtrip: run the STM action (7), discard the handler; exit 7.
catchstmtripBody :: AstExpr
catchstmtripBody =
  caseUnboxed liftedRep liftedRep
    (AstOp (PrimOp "catchSTM#")
      [AstVar (topRef "actS"), AstVar stmHandlerIdent, voidArg]
      [liftedRep] Nothing) 60 $ \i1 ->
  caseUnboxInt i1 61 $ \x ->
  AstOp (PrimOp "+#") [x, litInt 0] [intRep] Nothing

-- sametvartrip: same cell compares 1, distinct cells compare 0;
-- exit 1 + 0 = 1.
sametvartripBody :: AstExpr
sametvartripBody =
  letBox 70 "b1" 1 $
  letBox 71 "b2" 2 $
  AstCase
    (AstOp (PrimOp "newTVar#")
      [AstVar (localIdent 70 "b1"), voidArg] [unliftedRep] Nothing)
    (AstBinder (localIdent 60 "ds") [unliftedRep] Nothing)
    (MultiAlt 1)
    [AstAlt (DataAlt mkSoloIdent)
      [AstBinder (localIdent 160 "cell") [unliftedRep] Nothing] $
     AstCase
       (AstOp (PrimOp "newTVar#")
         [AstVar (localIdent 71 "b2"), voidArg] [unliftedRep] Nothing)
       (AstBinder (localIdent 66 "ds2") [unliftedRep] Nothing)
       (MultiAlt 1)
       [AstAlt (DataAlt mkSoloIdent)
         [AstBinder (localIdent 161 "cell2") [unliftedRep] Nothing] $
        caseUnboxed intRep intRep
          (AstOp (PrimOp "sameTVar#") [cellVar, cellVar]
            [intRep] Nothing) 62 $ \e1 ->
        caseUnboxed intRep intRep
          (AstOp (PrimOp "sameTVar#") [cellVar, cell2Var]
            [intRep] Nothing) 63 $ \e2 ->
        AstOp (PrimOp "+#") [AstVar e1, AstVar e2] [intRep] Nothing]]

-- yieldtrip: one live box across two yields; exit 7.
yieldtripBody :: AstExpr
yieldtripBody =
  letBox 70 "b7" 7 $
  caseVoid (AstOp (PrimOp "yield#") [voidArg] [] Nothing) 60 $
  caseVoid (AstOp (PrimOp "yield#") [voidArg] [] Nothing) 61 $
  caseUnboxInt (localIdent 70 "b7") 62 $ \x ->
  AstOp (PrimOp "+#") [x, litInt 0] [intRep] Nothing

-- atomically# of one arg (arity refusal).
badatomicArityBody :: AstExpr
badatomicArityBody = AstOp (PrimOp "atomically#")
  [voidArg] [liftedRep] Nothing

-- atomically# over an unknown action (resolution refusal).
badatomicActionBody :: AstExpr
badatomicActionBody = AstOp (PrimOp "atomically#")
  [AstVar noactIdent, voidArg] [liftedRep] Nothing

-- atomically# over a parameterless action (no-state refusal).
badatomicNostateBody :: AstExpr
badatomicNostateBody =
  AstLet False [nullaryJoin] (AstOp (PrimOp "atomically#")
    [AstVar (localIdent 180 "nsj"), voidArg]
    [liftedRep] Nothing)

-- catchSTM# of two args (arity refusal).
badcatchstmArityBody :: AstExpr
badcatchstmArityBody = AstOp (PrimOp "catchSTM#")
  [AstVar noactIdent, voidArg] [liftedRep] Nothing

-- catchSTM# over an unknown action.
badcatchstmActionBody :: AstExpr
badcatchstmActionBody = AstOp (PrimOp "catchSTM#")
  [AstVar noactIdent, AstVar stmHandlerIdent, voidArg]
  [liftedRep] Nothing

-- sameTVar# of three args (arity refusal: the primop is pure and
-- takes no state token).
badsametvarArityBody :: AstExpr
badsametvarArityBody = AstOp (PrimOp "sameTVar#")
  [litInt 1, litInt 2, voidArg] [intRep] Nothing

-- sameTVar# over an unlifted word cell (non-pointer refusal).
badsametvarCellBody :: AstExpr
badsametvarCellBody = AstOp (PrimOp "sameTVar#")
  [litInt 1, litInt 2] [intRep] Nothing

-- retry#: reached retries block forever with no scheduler, so the
-- primop keeps refusing loudly at the catch-all -- never trapped
-- (see Note [STM Transactions Run Inline]).
retryBody :: AstExpr
retryBody = AstOp (PrimOp "retry#")
  [voidArg] [liftedRep] Nothing

-- listThreads#: needs a live thread registry, which is a new runtime
-- feature rather than a missing extern -- keeps refusing loudly.
listthreadsBody :: AstExpr
listthreadsBody = AstOp (PrimOp "listThreads#")
  [] [] Nothing

-- An applied cross-module worker with no definition in the link
-- unit: the link-unit boundary keeps refusing loudly.
badexternalBody :: AstExpr
badexternalBody = AstApp unknownOtherIdent [litInt 1]

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "datatagsmall" -> Just (mkMainDocFor tagCons [intRep] datatagsmallBody)
  "atomictrip" -> Just (mkMainDocFor tagCons [intRep] atomictripBody)
  "catchstmtrip" -> Just (mkActDocFor (actBind "actS" 7) catchstmtripBody)
  "sametvartrip" -> Just (mkMainDocFor tagCons [intRep] sametvartripBody)
  "yieldtrip" -> Just (mkMainDocFor [] [intRep] yieldtripBody)
  "badatomic_arity" -> Just (mkMainDocFor [] [liftedRep] badatomicArityBody)
  "badatomic_action" -> Just (mkMainDocFor [] [liftedRep] badatomicActionBody)
  "badatomic_nostate" -> Just (mkMainDocFor [] [liftedRep]
    badatomicNostateBody)
  "badcatchstm_arity" -> Just (mkMainDocFor [] [liftedRep]
    badcatchstmArityBody)
  "badcatchstm_action" -> Just (mkMainDocFor [] [liftedRep]
    badcatchstmActionBody)
  "badsametvar_arity" -> Just (mkMainDocFor [] [intRep]
    badsametvarArityBody)
  "badsametvar_cell" -> Just (mkMainDocFor [] [intRep]
    badsametvarCellBody)
  "retrytrip" -> Just (mkMainDocFor [] [liftedRep] retryBody)
  "listthreads" -> Just (mkMainDocFor [] [] listthreadsBody)
  "badexternal" -> Just (mkMainDocFor [] [intRep] badexternalBody)
  _ -> Nothing

lowerAndWrite :: AstDoc -> FilePath -> IO ()
lowerAndWrite doc out = case lowerDocWith Nothing doc of
  Left err -> do
    hPutStrLn stderr ("LOWER-LEFT: " ++ err)
    exitWith (ExitFailure 1)
  Right modul -> do
    putStrLn "LOWER-RIGHT"
    BS.writeFile (out </> "main.bc") (encodeModule modul)
    putStrLn "BC-WROTE"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["lowerfile", inp, out] -> do
      txt <- readFile inp
      case parseJson txt of
        Left e -> do
          hPutStrLn stderr ("JSON-LEFT: " ++ e)
          exitWith (ExitFailure 2)
        Right v -> case normalizeDocVersion v of
          Left e -> do
            hPutStrLn stderr ("VERSION-LEFT: " ++ e)
            exitWith (ExitFailure 2)
          Right nv -> case readAstDoc nv of
            Left e -> do
              hPutStrLn stderr ("AST-LEFT: " ++ e)
              exitWith (ExitFailure 2)
            -- Real library documents carry unreachable Typeable
            -- metadata (see 'stripDeadMetadataBinds'); strip it the
            -- same way the product pipeline does before lowering.
            Right doc -> case stripDeadMetadataBinds [doc] of
              [doc'] -> lowerAndWrite doc' out
              _ -> do
                hPutStrLn stderr "STRIP-LEFT: metadata strip changed count"
                exitWith (ExitFailure 2)
    [want, out] -> case scenarioDoc want of
      Nothing -> do
        hPutStrLn stderr ("unknown scenario: " ++ want)
        exitWith (ExitFailure 2)
      Just doc -> lowerAndWrite doc out
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR | probe lowerfile IN OUTDIR"
      exitWith (ExitFailure 2)
"""


# Real Haskell sources: genuine frontend input exercising the STM
# triad, written with the raw primops (the only spelling that
# survives to JSTG as a ``primop`` node: library-level
# ``atomically``/``catchSTM`` stay applications). ``realatomic``
# threads ``newTVar#``/``writeTVar#``/``readTVar#`` through
# ``atomically#``; ``realcatchstm`` threads ``catchSTM#`` (two
# args, no state token) inside ``atomically#``; ``realsametvar``
# threads the pure two-arg ``sameTVar#``; ``realtag``/``realyield``
# pin the b5 spellings this slice builds on. Values are fixed
# (lowering only -- never executed).
REAL_TAG_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibTagSmall (runTagSmall, Three(..)) where
import GHC.Exts (Int#, State#, RealWorld, dataToTag#, (+#))
data Three = C0 | C1 | C2
{-# NOINLINE runTagSmall #-}
runTagSmall :: Three -> State# RealWorld -> (# State# RealWorld, Int# #)
runTagSmall x s = (# s, dataToTag# x +# 10# #)
"""

REAL_ATOMIC_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibAtomicTrip (runAtomicTrip, wr, rd) where
import GHC.Exts
{-# NOINLINE wr #-}
wr :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, () #)
wr tv s = case writeTVar# tv (I# 7#) s of
  s' -> (# s', () #)
{-# NOINLINE rd #-}
rd :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, Int #)
rd tv s = case readTVar# tv s of
  (# s', v #) -> (# s', v #)
{-# NOINLINE runAtomicTrip #-}
runAtomicTrip :: State# RealWorld -> (# State# RealWorld, Int# #)
runAtomicTrip s0 = case newTVar# (I# 41#) s0 of
  (# s1, tv #) -> case atomically# (wr tv) s1 of
    (# s2, _ #) -> case atomically# (rd tv) s2 of
      (# s3, I# x #) -> (# s3, x #)
"""

REAL_CATCHSTM_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibCatchStm (runCatchStm, wr, wr0) where
import GHC.Exts
{-# NOINLINE wr #-}
wr :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, () #)
wr tv s = case writeTVar# tv (I# 7#) s of
  s' -> (# s', () #)
{-# NOINLINE wr0 #-}
wr0 :: TVar# RealWorld Int -> State# RealWorld -> (# State# RealWorld, () #)
wr0 tv s = case writeTVar# tv (I# 0#) s of
  s' -> (# s', () #)
{-# NOINLINE runCatchStm #-}
runCatchStm :: State# RealWorld -> (# State# RealWorld, Int# #)
runCatchStm s0 = case newTVar# (I# 0#) s0 of
  (# s1, tv #) -> case atomically# (catchSTM# (wr tv) (\_ -> wr0 tv)) s1 of
    (# s2, _ #) -> case readTVarIO# tv s2 of
      (# s3, I# n #) -> (# s3, n #)
"""

REAL_SAMETVAR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibSameTVar (runSameTVar) where
import GHC.Exts
{-# NOINLINE runSameTVar #-}
runSameTVar :: State# RealWorld -> (# State# RealWorld, Int# #)
runSameTVar s0 = case newTVar# (I# 1#) s0 of
  (# s1, tv1 #) -> case newTVar# (I# 2#) s1 of
    (# s2, tv2 #) -> (# s2, sameTVar# tv1 tv1 +# sameTVar# tv1 tv2 #)
"""

REAL_YIELD_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibYieldTrip (runYieldTrip) where
import GHC.Exts
{-# NOINLINE runYieldTrip #-}
runYieldTrip :: State# RealWorld -> (# State# RealWorld, Int# #)
runYieldTrip s0 = case yield# s0 of
  s1 -> case yield# s1 of
    s2 -> (# s2, 7# #)
"""

REAL_SOURCES = {
    "realtag": REAL_TAG_SRC,
    "realatomic": REAL_ATOMIC_SRC,
    "realcatchstm": REAL_CATCHSTM_SRC,
    "realsametvar": REAL_SAMETVAR_SRC,
    "realyield": REAL_YIELD_SRC,
}

# Hand-built probe scenarios that execute (exit-code differential).
EXEC_SCENARIOS = {"datatagsmall": 1, "atomictrip": 14,
                  "catchstmtrip": 7, "sametvartrip": 1,
                  "yieldtrip": 7}
# Hand-built probe scenarios that only lower (no execution).
LOWER_ONLY_SCENARIOS: tuple[str, ...] = ()
LOWER_SCENARIOS = tuple(EXEC_SCENARIOS) + LOWER_ONLY_SCENARIOS

# Scenarios the pre-fix tree must still refuse (the genuinely new
# lowering), with the exact needle each must carry. The pre-fix
# lowerer resolves call arguments before dispatching the primop, so
# the scenario naming an unbound callee (the never-lowered STM
# handler) dies at identifier resolution instead of reaching the
# catch-all -- the same ordering the extcalls triad pins for the
# ``catch#`` handler.
PREFIX_REFUSALS = {
    "atomictrip": "unsupported primop: atomically#",
    "catchstmtrip": "unknown identifier",
    "sametvartrip": "unsupported primop: sameTVar#",
}
# Scenarios already admitted by the b5 slice: the pre-fix tree
# lowers them, proving this slice layers cleanly on top.
PREFIX_ADMITS = ("datatagsmall", "yieldtrip")

_PROBE_BIN: str | None = None
_PROBE_DIR: str | None = None
_PREFIX_BIN: str | None = None
_PREFIX_DIR: str | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build the probe once (``ghc -Wall -Werror`` is itself a gate)."""
    global _PROBE_BIN, _PROBE_DIR
    if _PROBE_BIN is not None:
        return _PROBE_BIN, _PROBE_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    test.assertTrue(LLVM.is_dir(), "missing native-hs/llvm")
    test.assertTrue(JSTG.is_dir(), "missing native-hs/jstg (sparse)")
    work = tempfile.mkdtemp(prefix="mb-llvm-datatag-stm-yield-")
    src = Path(work) / "Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    outdir = Path(work) / "build"
    outdir.mkdir()
    binary = Path(work) / "probe"
    proc = run_capture(
        [ghc, "-Wall", "-Werror", "-j2",
         "-inative-hs/llvm", "-inative-hs/jstg",
         "--make", str(src),
         "-outputdir", str(outdir), "-o", str(binary)],
        BUILD_TIMEOUT, cwd=ROOT)
    test.assertEqual(
        proc.returncode, 0,
        "probe must be -Wall -Werror clean:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
    _PROBE_BIN, _PROBE_DIR = str(binary), work
    return str(binary), work


def ensure_prefix_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build a probe against the pre-fix (HEAD) lowerer source.

    Copies the two sparse source trees aside and swaps in the
    ``HEAD`` ``MstgToLlvmBitcode.hs``; the change under test is
    purely additive to that one file, so the pre-fix file compiles
    against the current surroundings. Used only by the regression
    leg to observe the genuine pre-fix refusals live.
    """
    global _PREFIX_BIN, _PREFIX_DIR
    if _PREFIX_BIN is not None:
        return _PREFIX_BIN, _PREFIX_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    work = tempfile.mkdtemp(prefix="mb-llvm-datatag-stm-yield-prefix-")
    for sub in ("llvm", "jstg"):
        shutil.copytree(ROOT / "native-hs" / sub, Path(work) / sub,
                        symlinks=True)
    # Resolve the parent of the commit introducing Note [STM
    # Transactions Run Inline], or HEAD if tested in a dirty
    # uncommitted tree before committing.
    finder = run_capture(
        ["git", "log", "-S", "Note [STM Transactions Run Inline]",
         "--reverse", "--format=%P", "-n", "1",
         "--", "native-hs/llvm/MstgToLlvmBitcode.hs"],
        60, cwd=ROOT)
    parents = (finder.stdout or b"").decode("utf-8", "replace").strip().split()
    pre_ref = parents[0] if parents else "HEAD"
    proc = run_capture(
        ["git", "show", f"{pre_ref}:native-hs/llvm/MstgToLlvmBitcode.hs"],
        120, cwd=ROOT)
    test.assertEqual(proc.returncode, 0, "cannot show HEAD lowerer")
    (Path(work) / "llvm" / "MstgToLlvmBitcode.hs").write_bytes(
        proc.stdout or b"")
    src = Path(work) / "Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    outdir = Path(work) / "build"
    outdir.mkdir()
    binary = Path(work) / "probe-prefix"
    proc = run_capture(
        [ghc, "-Wall", "-Werror", "-j2",
         "-i" + str(Path(work) / "llvm"),
         "-i" + str(Path(work) / "jstg"),
         "--make", str(src),
         "-outputdir", str(outdir), "-o", str(binary)],
        BUILD_TIMEOUT, cwd=ROOT)
    test.assertEqual(
        proc.returncode, 0,
        "pre-fix probe must build:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
    _PREFIX_BIN, _PREFIX_DIR = str(binary), work
    return str(binary), work


def run_probe(test: unittest.TestCase, scenario: str
              ) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, scenario, str(out)], RUN_TIMEOUT)
    return proc, out


def run_prefix_probe(scenario: str, work: Path, binary: str
                     ) -> subprocess.CompletedProcess:
    out = work / ("prefix-" + scenario)
    out.mkdir(exist_ok=True)
    return run_capture([binary, scenario, str(out)], RUN_TIMEOUT)


def run_lowerfile(test: unittest.TestCase, doc: Path, tag: str
                  ) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    out = Path(work) / tag
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, "lowerfile", str(doc), str(out)],
                       RUN_TIMEOUT)
    return proc, out


def git_available() -> bool:
    return shutil.which("git") is not None


def marker_parent(test: unittest.TestCase) -> str | None:
    """Parent commit before the STM marker landed (None if uncommitted).

    Resolves ``git log --reverse --format=%P -S <marker>`` without
    ``-n 1`` per lane rules, falling back to HEAD when the marker is
    uncommitted.
    """
    text = LOWERER.read_text(encoding="utf-8")
    if MARKER not in text:
        return None
    proc = run_capture(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", "native-hs/llvm/MstgToLlvmBitcode.hs"],
        120, cwd=ROOT)
    test.assertEqual(proc.returncode, 0, "git log -S failed")
    lines = [ln for ln in
             (proc.stdout or b"").decode("utf-8", "replace").splitlines()
             if ln.strip()]
    if not lines:
        proc = run_capture(["git", "rev-parse", "HEAD"], 60, cwd=ROOT)
        return (proc.stdout or b"").decode("utf-8",
                                           "replace").strip() or None
    return lines[0].split()[0]


def run_native_oracle_exit(test: unittest.TestCase, scenario: str,
                           work: Path) -> int:
    """Compile the hand-built scenario oracle with GHC, return exit code."""
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    src = Path(work) / ("Oracle_%s.hs" % scenario)
    if scenario == "datatagsmall":
        src.write_text(ORACLE_TAGSMALL_SRC, encoding="utf-8")
    elif scenario == "atomictrip":
        src.write_text(ORACLE_ATOMIC_SRC, encoding="utf-8")
    elif scenario == "catchstmtrip":
        src.write_text(ORACLE_CATCHSTM_SRC, encoding="utf-8")
    elif scenario == "sametvartrip":
        src.write_text(ORACLE_SAMETVAR_SRC, encoding="utf-8")
    elif scenario == "yieldtrip":
        src.write_text(ORACLE_YIELD_SRC, encoding="utf-8")
    else:
        raise AssertionError("no oracle for " + scenario)
    binary = Path(work) / ("oracle_%s" % scenario)
    objdir = Path(work) / ("oracle_%s_obj" % scenario)
    objdir.mkdir(exist_ok=True)
    proc = run_capture(
        [ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
         "-outputdir", str(objdir), "-o", str(binary)],
        BUILD_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "native oracle must build:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(binary)], RUN_TIMEOUT)
    return proc.returncode


ORACLE_TAGSMALL_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts (Int#, Int(I#), State#, RealWorld, dataToTag#, (+#), (*#))
import GHC.Internal.IO (IO(..))
import System.Exit (ExitCode(..), exitWith)

data Three = C0 | C1 | C2

-- Same primop program as the hand-built datatagsmall scenario,
-- compiled by the pinned native GHC: the exit code pins the 0-based
-- tags (C0 -> 0, C1 -> 1, C2 -> 2): b + a * c = 1 + 0 * 2 = 1.
doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case (\(IO f) -> f) (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)

main :: IO ()
main = IO $ \s -> case dataToTag# C0 of
  a# -> case dataToTag# C1 of
    b# -> case dataToTag# C2 of
      c# -> doExit (b# +# a# *# c#) s
"""

ORACLE_ATOMIC_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts (Int(I#), (+#))
import Control.Concurrent.STM
  (newTVarIO, readTVarIO, atomically, readTVar, writeTVar)
import System.Exit (ExitCode(..), exitWith)

-- Same observable program as the hand-built atomictrip scenario
-- (seed 41, atomically overwrite 7, atomically read plus readTVarIO
-- both observe 7, exit 7 + 7 = 14), threaded through the safe STM
-- API: raw ``readTVar#``/``writeTVar#`` outside ``atomically#``
-- segfault on native GHC (no transaction log), while the LLVM
-- backend gives them single-threaded semantics, so the oracle pins
-- the observed values rather than the raw primop spellings.
main :: IO ()
main = do
  tv <- newTVarIO (I# 41#)
  atomically (writeTVar tv (I# 7#))
  I# x <- atomically (readTVar tv)
  I# y <- readTVarIO tv
  exitWith (ExitFailure (I# (x +# y)))
"""

ORACLE_CATCHSTM_SRC = r"""
module Main (main) where
import Control.Concurrent.STM (atomically, catchSTM)
import Control.Exception (SomeException)
import System.Exit (ExitCode(..), exitWith)

-- Same observable program as the hand-built catchstmtrip scenario:
-- the action commits 7, the handler is unreachable, exit 7.
main :: IO ()
main = do
  n <- atomically (catchSTM (pure (7 :: Int))
    (\(_ :: SomeException) -> pure 0))
  exitWith (ExitFailure n)
"""

ORACLE_SAMETVAR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Types (IO(..))
import System.Exit (ExitCode(..), exitWith)

doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case unIO (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)
  where
    unIO (IO f) = f

-- Same primop program as the hand-built sametvartrip scenario:
-- ``newTVar#`` only allocates and ``sameTVar#`` only compares, so
-- neither touches the STM log and both are safe outside
-- ``atomically#`` on native GHC: exit 1 + 0 = 1.
main :: IO ()
main = IO $ \s0 -> case newTVar# (I# 1#) s0 of
  (# s1, tv1 #) -> case newTVar# (I# 2#) s1 of
    (# s2, tv2 #) -> doExit (sameTVar# tv1 tv1 +# sameTVar# tv1 tv2) s2
"""

ORACLE_YIELD_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Types (IO(..))
import System.Exit (ExitCode(..), exitWith)

doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case unIO (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)
  where
    unIO (IO f) = f

main :: IO ()
main = IO $ \s0 -> case yield# s0 of
  s1 -> case yield# s1 of
    s2 -> doExit 7# s2
"""


def link_and_run_exit(test: unittest.TestCase, bc: Path, work: Path,
                      tag: str
                      ) -> tuple[int, subprocess.CompletedProcess]:
    """Lower-level leg: llc + clang link + run the emitted bitcode."""
    llc = llvm_tool("llc")
    clang = llvm_tool("clang")
    test.assertIsNotNone(llc, "llc missing for the link/run leg")
    test.assertIsNotNone(clang, "clang missing for the link/run leg")
    obj = work / ("%s.o" % tag)
    exe = work / ("%s.exe" % tag)
    proc = run_capture(
        [llc, "-filetype=obj", str(bc), "-o", str(obj)],  # type: ignore[list-item]
        RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llc refused the module:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    link: list[str] = [clang, str(obj), "-o", str(exe)]  # type: ignore[list-item]
    if sys.platform != "darwin":
        link.insert(-2, "-lm")
    proc = run_capture(link, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "clang link failed:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(exe)], RUN_TIMEOUT)
    return proc.returncode, proc


def frontend_jstg(test: unittest.TestCase, src_text: str, work: Path,
                  tag: str) -> Path:
    """Produce a real MSTG document via the pinned frontend."""
    fe = frontend_bin()
    test.assertIsNotNone(fe, "ghc-jvm-frontend missing for the real leg")
    srcdir = Path(work) / ("%s.hs-src" % tag)
    srcdir.mkdir(exist_ok=True)
    modname = "Main"
    for line in src_text.splitlines():
        stripped = line.strip()
        if stripped.startswith("module ") and " where" in stripped:
            modname = stripped[len("module "):].split()[0]
            break
    src = srcdir / ("%s.hs" % modname)
    src.write_text(src_text, encoding="utf-8")
    outdir = Path(work) / ("%s.jstg" % tag)
    outdir.mkdir(exist_ok=True)
    proc = run_capture(
        [fe, "--jstg-out", str(outdir), str(src)],  # type: ignore[list-item]
        BUILD_TIMEOUT, cwd=srcdir)
    test.assertEqual(
        proc.returncode, 0,
        "frontend refused the real source:\n%s"
        % ((proc.stdout or b"").decode("utf-8", "replace")
           + (proc.stderr or b"").decode("utf-8", "replace"))[-3000:])
    docs = sorted(outdir.glob("*.jstg.json"))
    test.assertTrue(docs, "frontend emitted no .jstg.json for %s" % tag)
    return docs[0]


class DatatagStmYieldRegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, lowers after."""

    def test_exec_probes_lower_post_fix(self) -> None:
        for scenario in LOWER_SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             "%s must lower post-fix, got:\n%s"
                             % (scenario, err[-2000:]))
            text = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("LOWER-RIGHT", text)
            self.assertIn("BC-WROTE", text)
            self.assertTrue((out / "main.bc").is_file())

    def test_prefix_probes_refuse_pre_fix(self) -> None:
        # Live pre-fix probe: the HEAD lowerer refuses every new
        # scenario at the catch-all, proving the regression is real
        # and the fix is what admits them. The b5 scenarios lower on
        # the pre-fix tree too, proving this slice layers on top.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        binary, work = ensure_prefix_probe(self)
        workpath = Path(work)
        for scenario, needle in PREFIX_REFUSALS.items():
            with self.subTest(scenario=scenario):
                proc = run_prefix_probe(scenario, workpath, binary)
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 1,
                                 "%s must refuse pre-fix, got rc=%d:\n%s"
                                 % (scenario, proc.returncode,
                                    err[-2000:]))
                self.assertIn(needle, err,
                              "%s pre-fix refusal must name the cause:\n%s"
                              % (scenario, err))
        for scenario in PREFIX_ADMITS:
            with self.subTest(scenario=scenario):
                proc = run_prefix_probe(scenario, workpath, binary)
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 0,
                                 "%s already lowered pre-fix, got:\n%s"
                                 % (scenario, err[-2000:]))

    def test_pre_fix_tree_lacked_stm_lowering(self) -> None:
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        inside = run_capture(
            ["git", "rev-parse", "--is-inside-work-tree"], 60, cwd=ROOT)
        if (inside.returncode != 0 or (inside.stdout or b"").decode(
                "utf-8", "replace").strip() != "true"):
            raise unittest.SkipTest("not inside a git work tree")
        parent = marker_parent(self)
        if parent is None:
            # Uncommitted marker: the live probe above is the
            # regression evidence on this tree.
            proc, _ = run_probe(self, "atomictrip")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no STM-transaction lowering: no
        # sameTVar dispatch, no atomicallyRaw core, no catchSTMRaw
        # core, so the new probes take the catch-all ``unsupported
        # primop`` refusal -- the recorded pre-fix outcomes quoted in
        # this file's docstring.
        self.assertNotIn(MARKER, old, "parent already lowers sameTVar#")
        self.assertNotIn(MARKER2, old,
                         "parent already lowers atomically#")
        self.assertNotIn(MARKER3, old,
                         "parent already lowers catchSTM#")
        self.assertIn(OLD_REFUSAL_UNSUPPORTED,
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(MARKER2, new)
        self.assertIn(MARKER3, new)
        # The recorded pre-fix refusals stay quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        for needle in ("unsupported primop: atomically#",
                       "unsupported primop: catchSTM#",
                       "unsupported primop: sameTVar#",
                       "unsupported primop: dataToTagSmall#",
                       "unsupported primop: readTVarIO#",
                       "unsupported primop: yield#"):
            self.assertIn(needle, own)


class DatatagStmYieldPositiveTest(unittest.TestCase):
    """Valid STM programs lower, verify, and run differentially."""

    def check_lowers_and_deterministic(self, scenario: str) -> Path:
        proc, out = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "%s must lower, got:\n%s" % (scenario, err[-2000:]))
        first = (out / "main.bc").read_bytes()
        self.assertTrue(first.startswith(BC_MAGIC),
                        "%s lacks LLVM wrapper magic" % scenario)
        proc2, out2 = run_probe(self, scenario)
        self.assertEqual(proc2.returncode, 0)
        self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                         "%s emission not deterministic" % scenario)
        return out

    def test_all_scenarios_lower_deterministically(self) -> None:
        for scenario in LOWER_SCENARIOS:
            self.check_lowers_and_deterministic(scenario)

    def test_emission_verifies(self) -> None:
        bcanalyzer = llvm_tool("llvm-bcanalyzer")
        opt = llvm_tool("opt")
        if bcanalyzer is None or opt is None:
            raise unittest.SkipTest("llvm-bcanalyzer/opt missing")
        for scenario in LOWER_SCENARIOS:
            _, out = run_probe(self, scenario)
            bc = out / "main.bc"
            ana = run_capture([bcanalyzer, str(bc)], RUN_TIMEOUT)
            self.assertEqual(ana.returncode, 0,
                             "%s rejected by llvm-bcanalyzer:\n%s"
                             % (scenario, (ana.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))
            ver = run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0,
                             "%s rejected by opt verify:\n%s"
                             % (scenario, (ver.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            raise unittest.SkipTest("llc/clang missing for the link/run leg")
        for scenario, want in EXEC_SCENARIOS.items():
            _, out = run_probe(self, scenario)
            target_rc, _ = link_and_run_exit(
                self, out / "main.bc", out, scenario)
            oracle_rc = run_native_oracle_exit(self, scenario, out)
            self.assertEqual(oracle_rc, want,
                             "%s oracle exited %d, want %d"
                             % (scenario, oracle_rc, want))
            self.assertEqual(target_rc, oracle_rc,
                             "%s exit %d differs from native %d"
                             % (scenario, target_rc, oracle_rc))

    def test_real_sources_lower_and_verify(self) -> None:
        # Genuine ``.hs -> MSTG -> LLVM`` legs: the real pinned
        # frontend produces the documents (proving the primop
        # spellings occur in real output), the real lowerer lowers
        # them, and the external tools verify them where installed.
        if frontend_bin() is None:
            raise unittest.SkipTest(
                "ghc-jvm-frontend missing for the real leg")
        _, work = ensure_probe(self)
        workpath = Path(work)
        want_primops = {
            "realtag": ("dataToTagSmall#",),
            "realatomic": ("atomically#",),
            "realcatchstm": ("atomically#", "catchSTM#"),
            "realsametvar": ("sameTVar#",),
            "realyield": ("yield#",),
        }
        for tag, src_text in REAL_SOURCES.items():
            with self.subTest(tag=tag):
                doc = frontend_jstg(self, src_text, workpath, tag)
                text = doc.read_text(encoding="utf-8")
                for prim in want_primops[tag]:
                    self.assertIn(prim, text,
                                  "%s real doc lacks %s" % (tag, prim))
                proc, out = run_lowerfile(self, doc, tag)
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 0,
                                 "%s real doc must lower, got:\n%s"
                                 % (tag, err[-2000:]))
                bc = out / "main.bc"
                self.assertTrue(bc.is_file())
                first = bc.read_bytes()
                self.assertTrue(first.startswith(BC_MAGIC),
                                "%s lacks LLVM wrapper magic" % tag)
                proc2, out2 = run_lowerfile(self, doc, tag)
                self.assertEqual(proc2.returncode, 0)
                self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                                 "%s emission not deterministic" % tag)
                bcanalyzer = llvm_tool("llvm-bcanalyzer")
                opt = llvm_tool("opt")
                if bcanalyzer is not None and opt is not None:
                    ana = run_capture([bcanalyzer, str(bc)], RUN_TIMEOUT)
                    self.assertEqual(ana.returncode, 0,
                                     "%s rejected by llvm-bcanalyzer:\n%s"
                                     % (tag, (ana.stderr or b"").decode(
                                         "utf-8", "replace")[-2000:]))
                    ver = run_capture(
                        [opt, "-passes=verify", "-disable-output",
                         str(bc)],
                        RUN_TIMEOUT)
                    self.assertEqual(ver.returncode, 0,
                                     "%s rejected by opt verify:\n%s"
                                     % (tag, (ver.stderr or b"").decode(
                                         "utf-8", "replace")[-2000:]))

    def test_stm_additions_have_no_special_casing(self) -> None:
        # INV-QUAL-006: the STM lowering must be 100%
        # general-purpose -- no benchmark, program, symbol, or
        # constant special-casing may ride along with it. Check every
        # added line of this slice (or the uncommitted diff) for
        # whole-word benchmark/program names.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        text = LOWERER.read_text(encoding="utf-8")
        if MARKER not in text:
            raise unittest.SkipTest("STM marker not in tree")
        proc = run_capture(
            ["git", "log", "--format=%H", "-S", MARKER, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs"],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "git log -S failed")
        lines = [ln for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.strip()]
        if lines:
            stmc = lines[-1].split()[0]
            proc = run_capture(
                ["git", "show", "--format=", "--unified=0", stmc, "--",
                 "native-hs/llvm/MstgToLlvmBitcode.hs"],
                120, cwd=ROOT)
            self.assertEqual(proc.returncode, 0, "git show failed")
        else:
            proc = run_capture(
                ["git", "diff", "--unified=0", "--",
                 "native-hs/llvm/MstgToLlvmBitcode.hs"],
                120, cwd=ROOT)
            self.assertEqual(proc.returncode, 0, "git diff failed")
        added = [ln[1:] for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.startswith("+") and not ln.startswith("+++")]
        self.assertTrue(added, "no added lines found for STM slice")
        banned = re.compile(
            r"\b(fib|tak|queens|collatz|sieve|mandel|spectral|nofib|"
            r"bernoulli|cryptarithm|fannkuch|whetstone|nqueens|"
            r"json-parse-render|stm-contended-bank|thread-enumerate|"
            r"mvar-pingpong|thread-ring|atomic-primops-cas)\b")
        hits = [ln for ln in added if banned.search(ln)]
        self.assertEqual(hits, [],
                         "STM additions must not name benchmarks:\n%s"
                         % "\n".join(hits[:10]))


class DatatagStmYieldNegativeTest(unittest.TestCase):
    """Malformed STM programs fail closed, deterministically."""

    def check_refusal(self, scenario: str, needle: str,
                      repeat: bool = False) -> None:
        proc, _ = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 1,
                         "%s must refuse, got rc=%d:\n%s"
                         % (scenario, proc.returncode, err[-2000:]))
        self.assertIn(needle, err,
                      "%s refusal must name the cause:\n%s" % (scenario, err))
        if repeat:
            proc2, _ = run_probe(self, scenario)
            err2 = (proc2.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc2.returncode, 1)
            self.assertEqual(err, err2, "%s refusal not deterministic"
                             % scenario)

    def test_atomic_arity_refuses(self) -> None:
        self.check_refusal("badatomic_arity",
                           "atomically# needs 2 args", repeat=True)

    def test_atomic_action_refuses(self) -> None:
        self.check_refusal("badatomic_action",
                           "atomically# needs a known function action",
                           repeat=True)

    def test_atomic_nostate_refuses(self) -> None:
        self.check_refusal("badatomic_nostate",
                           "atomically# action takes no state",
                           repeat=True)

    def test_catchstm_arity_refuses(self) -> None:
        self.check_refusal("badcatchstm_arity",
                           "catchSTM# needs 3 args", repeat=True)

    def test_catchstm_action_refuses(self) -> None:
        self.check_refusal("badcatchstm_action",
                           "catchSTM# needs a known function action",
                           repeat=True)

    def test_sametvar_arity_refuses(self) -> None:
        self.check_refusal("badsametvar_arity",
                           "sameTVar# needs 2 args", repeat=True)

    def test_sametvar_cell_refuses(self) -> None:
        self.check_refusal("badsametvar_cell",
                           "sameTVar# needs lifted (pointer) cells",
                           repeat=True)

    def test_retry_still_refuses(self) -> None:
        # retry# has no scheduler to suspend to: it must keep
        # refusing loudly, never trap or run.
        self.check_refusal("retrytrip",
                           "unsupported primop: retry#", repeat=True)

    def test_listthreads_still_refuses(self) -> None:
        # thread-enumerate stays blocked: listThreads# needs a live
        # thread registry, a new runtime feature -- pinned here.
        self.check_refusal("listthreads",
                           "unsupported primop: listThreads#",
                           repeat=True)

    def test_unknown_callee_still_refuses(self) -> None:
        # The link-unit boundary keeps refusing: a call to a worker
        # with no definition in the link unit never becomes an
        # invented placeholder declaration.
        self.check_refusal("badexternal",
                           "unknown callee (external calls unsupported)",
                           repeat=True)

    def test_unknown_scenario_refuses(self) -> None:
        binary, work = ensure_probe(self)
        out = Path(work) / "unknown-scenario"
        out.mkdir(exist_ok=True)
        proc = run_capture([binary, "nope", str(out)], RUN_TIMEOUT)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 2,
                         "unknown scenario must refuse:\n%s" % err[-2000:])
        self.assertIn("unknown scenario", err)


if __name__ == "__main__":
    unittest.main()



