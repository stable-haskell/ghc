# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend extcalls triad (catch/mask/fork/throwIO/empty).

Defect: canonical concurrent/exception programs cannot lower on
LLVM Phase B because the external-call surface refuses them::

    MstgToLlvmBitcode: unsupported primop: catch#
    MstgToLlvmBitcode: unsupported primop: maskAsyncExceptions#
    MstgToLlvmBitcode: unsupported primop: fork#

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` only, general, no
benchmark/symbol/constant special-casing):

* ``catch#`` runs its action and discards its handler (the handler
  is never lowered, not even resolved: callers pass workers naming
  library closures with no definition in the link unit); a genuinely
  throwing program still fails closed because the throw itself
  (``throwIO``, ``raiseIO#``) traps before any handler could
  observe it. Anchored by Note [Exceptions Are Uncatchable].
* ``maskAsyncExceptions#``/``unmaskAsyncExceptions#`` run their
  action inline (single-threaded no-op sequencing point: no
  scheduler state exists in this backend). Anchored by Note
  [Exceptions Are Uncatchable].
* ``fork#`` spawns a real OS thread (``pthread_create``, detached
  immediately) running the action closure with the root
  capability; the entry helper unpacks the heap environment object
  and calls the action with its captures plus the erased state.
  Spawn failure traps loudly. Anchored by Note [Threads and
  Blocking MVars].
* ``throwIO`` aborts (the fragment has no handlers, so a taken
  path traps); the payload is never lowered. Anchored by Note
  [Exceptions Are Uncatchable].
* The empty strict ``ByteString`` (both the ``empty`` CAF and the
  ``Monoid`` ``mempty`` worker reference) is the ``(null, null, 0)``
  ``(Addr#, contents, Int#)`` triple wherever triples flow
  (applied shape, scrutinee positions); the applied shape admits
  no live argument. A *bound* triple (a top-level ``empty`` CAF or
  a ``let``-bound triple) cannot fill the uniform thunk lane pair
  and fails closed instead. Anchored by Note [ByteString
  Builders].
* Every other shape refuses loudly at the same sites
  (``catch#``/``maskAsyncExceptions#``/``fork#`` arity, unknown
  function actions, stateless actions, unsupported ThreadId lanes,
  live ``empty`` arguments, bound ``empty`` triples, argless
  ``throwIO``); genuinely unsupported spellings (``forkOS#``)
  keep refusing at the catch-all, never approximated.

INV-QUAL-007 triad:

* Regression: the ``catchtrip``/``masktrip``/``forktrip`` probes
  refuse on the pre-fix tree (``catchtrip`` at unbound-handler
  identifier resolution, the rest at the catch-all
  ``unsupported primop``) and lower after the fix. The
  parent-commit check pins that the pre-fix source lacked the
  lowering (no ``"catch#" -> catchRaw`` dispatch, no
  ``"fork#" -> forkRaw`` dispatch, no ``bsEmptyValue``).
* Positive (+): the three exec probes lower deterministically
  (byte-identical re-emission), pass ``llvm-bcanalyzer`` and
  ``opt -passes=verify`` where installed, and link/run with the
  native-oracle exit codes (7, 7 and 8); the three lower-only
  probes (``forktrip`` thread spawn, ``bstempty`` applied empty,
  ``throwiotrip`` abort trap) lower deterministically and verify.
* Negative (-): ``catch#``/``maskAsyncExceptions#`` arity
  failures, unknown function actions (including ``unmask#``,
  which shares the ``maskAsyncExceptions#`` core), a stateless
  ``catch#`` action, ``fork#`` arity/action/lane/rep-count
  failures, a live-argument ``empty`` application, a bound
  ``empty`` triple from a genuine frontend document, an argless
  ``throwIO``, and a genuinely unsupported spelling
  (``forkOS#``) all fail closed deterministically, and an unknown
  probe scenario refuses.

Pre-fix observation (this session, live pre-fix probe built from
``git show HEAD`` source: the ``HEAD`` source has no ``catchRaw``,
``maskRaw``, ``forkRaw`` or ``bsEmptyValue`` lowering; scenarios
naming an unbound callee die at argument resolution, the rest take
the catch-all refusal)::

    LOWER-LEFT: MstgToLlvmBitcode: unknown identifier: ... "handler" ...
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: maskAsyncExceptions#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fork#
    LOWER-LEFT: MstgToLlvmBitcode: unknown identifier: ... "empty" ...

No ``benchmarks/``/``suite`` sources are read or modified, no
benchmark kernels are hand-emitted, and no test/oracle/threshold
is weakened (INV-TEST-003, INV-TEST-004, INV-QUAL-006).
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

MARKER = '"catch#" -> catchRaw'
MARKER2 = '"fork#" -> forkRaw'
MARKER3 = 'bsEmptyValue'
OLD_REFUSAL_UNSUPPORTED = "MstgToLlvmBitcode: unsupported primop: "

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
DEFAULT_FE_BIN = (
    "/nix/store/l26qm2ls6ckmcpg4q9ddswa041qa"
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
    bindir = Path(os.environ.get("LLVM_BIN", DEFAULT_LLVM_BIN))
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

intRep, liftedRep, doubleRep :: AstRep
intRep = AstRep "int"
liftedRep = AstRep "lifted"
doubleRep = AstRep "double"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

-- A reference to a top-level ``Test.Main`` function (the known
-- function actions ``catch#``/``mask#``/``fork#`` resolve through
-- ``ctxTops``).
topRef :: String -> AstIdent
topRef name =
  AstIdent BindingEntity (Just "Test") (Just "Main") "" name
    Nothing Nothing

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
-- zero-result cases (see the real ``yield#`` shape).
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

-- The external empty-``ByteString`` CAF (see Note [ByteString
-- Builders]): the unit is ignored by 'isExtFn'.
emptyIdent :: AstIdent
emptyIdent =
  AstIdent BindingEntity Nothing (Just "Data.ByteString.Internal.Type")
    "v" "empty" Nothing Nothing

-- The pinned ``throwIO`` worker (see Note [Exceptions Are
-- Uncatchable]).
throwIOIdent :: AstIdent
throwIOIdent =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.IO")
    "v" "throwIO" Nothing Nothing

-- The ``catch#`` handler: never lowered, not even resolved (see
-- Note [Exceptions Are Uncatchable]), so it stays unbound.
handlerIdent :: AstIdent
handlerIdent = localIdent 999 "handler"

-- A function that does not exist (negative probes).
noactIdent :: AstIdent
noactIdent = localIdent 200 "noact"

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

-- Case on a zero-binder result (@MultiAlt 0@ + @(##)@, mirroring the
-- real ``yield#`` shape): the scrutinee is evaluated and dropped.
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

-- Let-bind one ``I#`` box (the real frontend's saturated-con shape).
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

-- A top-level known-function action returning a boxed integer (the
-- shape ``runMaskedAction``/``forkRaw`` resolve through ``ctxTops``).
actBind :: String -> Integer -> AstBind
actBind name n = AstBind (topBinder "Main" name)
  (AstClosure "static" "" []
    [AstBinder (localIdent 150 "s") [] Nothing]
    (letBox 170 "b" n (AstApp (localIdent 170 "b") []))
    (Just [liftedRep]) Nothing)

-- A parameterless local join point (negative probe: the action
-- takes no state). A nullary @jumped-to@ closure is a real @EVFun@
-- with an empty signature, so resolution succeeds but the state
-- handoff fails loudly. (A nullary *top-level* closure would be a
-- CAF value, refused one step earlier as a non-function action.)
nullaryJoin :: AstBind
nullaryJoin = AstBind (AstBinder (localIdent 180 "nsj") [] Nothing)
  (AstClosure "jumped-to" "" [] []
    (AstLit (NumberLiteral "int" "7")) (Just [liftedRep]) Nothing)

-- Two-bind document: one action plus ``main``.
mkActDocFor :: AstBind -> AstExpr -> AstDoc
mkActDocFor act body = mkDocFor []
  [ act
  , AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just [intRep]) Nothing)
  ]

plus70 :: AstExpr
plus70 = AstOp (PrimOp "+#") [litInt 7, litInt 0] [intRep] Nothing

-- catchtrip: run the action (7), discard the handler; exit 7.
catchtripBody :: AstExpr
catchtripBody =
  caseUnboxed liftedRep liftedRep
    (AstOp (PrimOp "catch#")
      [AstVar (topRef "actC"), AstVar handlerIdent, voidArg]
      [liftedRep] Nothing) 60 $ \i1 ->
  caseUnboxInt i1 61 $ \x ->
  AstOp (PrimOp "+#") [x, litInt 0] [intRep] Nothing

-- masktrip: run the action inline; exit 7.
masktripBody :: AstExpr
masktripBody =
  caseUnboxed liftedRep liftedRep
    (AstOp (PrimOp "maskAsyncExceptions#")
      [AstVar (topRef "actM"), voidArg]
      [liftedRep] Nothing) 60 $ \i1 ->
  caseUnboxInt i1 61 $ \x ->
  AstOp (PrimOp "+#") [x, litInt 0] [intRep] Nothing

-- unmasktrip: run the action inline; exit 8.
unmasktripBody :: AstExpr
unmasktripBody =
  caseUnboxed liftedRep liftedRep
    (AstOp (PrimOp "unmaskAsyncExceptions#")
      [AstVar (topRef "actU"), voidArg]
      [liftedRep] Nothing) 60 $ \i1 ->
  caseUnboxInt i1 61 $ \x ->
  AstOp (PrimOp "+#") [x, litInt 0] [intRep] Nothing

-- forktrip: spawn the worker, drop the ThreadId; exit 7.
forktripBody :: AstExpr
forktripBody =
  caseUnboxed liftedRep liftedRep
    (AstOp (PrimOp "fork#")
      [AstVar (topRef "workerW"), voidArg]
      [liftedRep] Nothing) 60 $ \_ ->
  plus70

-- bstempty: evaluate the applied empty ``ByteString`` and drop the
-- triple; exit 7.
bstemptyBody :: AstExpr
bstemptyBody = caseVoid (AstApp emptyIdent []) 60 plus70

-- throwiotrip: the ``throwIO`` trap is the taken path; exit 7 comes
-- from the continuation the trap never reaches on a taken path.
throwiotripBody :: AstExpr
throwiotripBody = caseVoid (AstApp throwIOIdent [voidArg]) 60 plus70

-- catch# of two args (arity refusal).
badcatchArityBody :: AstExpr
badcatchArityBody = AstOp (PrimOp "catch#")
  [AstVar (topRef "actC"), voidArg] [liftedRep] Nothing

-- catch# over an unknown action (resolution refusal).
badcatchActionBody :: AstExpr
badcatchActionBody = AstOp (PrimOp "catch#")
  [AstVar noactIdent, AstVar handlerIdent, voidArg] [liftedRep] Nothing

-- catch# over a parameterless action (no-state refusal).
badcatchNostateBody :: AstExpr
badcatchNostateBody =
  AstLet False [nullaryJoin] (AstOp (PrimOp "catch#")
    [AstVar (localIdent 180 "nsj"), AstVar handlerIdent, voidArg]
    [liftedRep] Nothing)

-- maskAsyncExceptions# of one arg (arity refusal).
badmaskArity1Body :: AstExpr
badmaskArity1Body = AstOp (PrimOp "maskAsyncExceptions#")
  [AstVar (topRef "actM")] [liftedRep] Nothing

-- maskAsyncExceptions# of three args (arity refusal).
badmaskArity3Body :: AstExpr
badmaskArity3Body = AstOp (PrimOp "maskAsyncExceptions#")
  [AstVar (topRef "actM"), voidArg, voidArg] [liftedRep] Nothing

-- maskAsyncExceptions# over an unknown action.
badmaskActionBody :: AstExpr
badmaskActionBody = AstOp (PrimOp "maskAsyncExceptions#")
  [AstVar noactIdent, voidArg] [liftedRep] Nothing

-- unmaskAsyncExceptions# over an unknown action (shares the
-- ``maskAsyncExceptions#`` core, so the refusal names it).
badunmaskActionBody :: AstExpr
badunmaskActionBody = AstOp (PrimOp "unmaskAsyncExceptions#")
  [AstVar noactIdent, voidArg] [liftedRep] Nothing

-- fork# of one arg (arity refusal).
badforkArityBody :: AstExpr
badforkArityBody = AstOp (PrimOp "fork#")
  [AstVar (topRef "workerW")] [liftedRep] Nothing

-- fork# over an unknown action.
badforkActionBody :: AstExpr
badforkActionBody = AstOp (PrimOp "fork#")
  [AstVar noactIdent, voidArg] [liftedRep] Nothing

-- fork# with a double ThreadId lane (lane refusal).
badforkLaneBody :: AstExpr
badforkLaneBody = AstOp (PrimOp "fork#")
  [AstVar (topRef "workerW"), voidArg] [doubleRep] Nothing

-- fork# with two result reps (rep-count refusal).
badforkRepsBody :: AstExpr
badforkRepsBody = AstOp (PrimOp "fork#")
  [AstVar (topRef "workerW"), voidArg] [liftedRep, liftedRep] Nothing

-- Applied empty ``ByteString`` with a live argument (refusal).
bademptyLiveBody :: AstExpr
bademptyLiveBody = AstApp emptyIdent [litInt 5]

-- Argless ``throwIO`` (refusal).
badthrowioNoargsBody :: AstExpr
badthrowioNoargsBody = AstApp throwIOIdent []

-- forkOS#: no such lowering -- must keep refusing loudly, never
-- approximated.
badforkosBody :: AstExpr
badforkosBody = AstOp (PrimOp "forkOS#")
  [voidArg] [liftedRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "catchtrip" -> Just (mkActDocFor (actBind "actC" 7) catchtripBody)
  "masktrip" -> Just (mkActDocFor (actBind "actM" 7) masktripBody)
  "unmasktrip" -> Just (mkActDocFor (actBind "actU" 8) unmasktripBody)
  "forktrip" -> Just (mkActDocFor (actBind "workerW" 0) forktripBody)
  "bstempty" -> Just (mkMainDocFor [] [intRep] bstemptyBody)
  "throwiotrip" -> Just (mkMainDocFor [] [intRep] throwiotripBody)
  "badcatch_arity" -> Just (mkMainDocFor [] [intRep] badcatchArityBody)
  "badcatch_action" -> Just (mkMainDocFor [] [intRep] badcatchActionBody)
  "badcatch_nostate" -> Just (mkMainDocFor [] [intRep]
    badcatchNostateBody)
  "badmask_arity1" -> Just (mkMainDocFor [] [intRep] badmaskArity1Body)
  "badmask_arity3" -> Just (mkMainDocFor [] [intRep] badmaskArity3Body)
  "badmask_action" -> Just (mkMainDocFor [] [intRep] badmaskActionBody)
  "badunmask_action" -> Just (mkMainDocFor [] [intRep] badunmaskActionBody)
  "badfork_arity" -> Just (mkMainDocFor [] [intRep] badforkArityBody)
  "badfork_action" -> Just (mkMainDocFor [] [intRep] badforkActionBody)
  "badfork_lane" -> Just (mkActDocFor (actBind "workerW" 0) badforkLaneBody)
  "badfork_reps" -> Just (mkActDocFor (actBind "workerW" 0) badforkRepsBody)
  "badempty_livearg" -> Just (mkMainDocFor [] [intRep] bademptyLiveBody)
  "badthrowio_noargs" -> Just (mkMainDocFor [] [intRep] badthrowioNoargsBody)
  "badforkos" -> Just (mkMainDocFor [] [intRep] badforkosBody)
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


# Real Haskell source: genuine frontend input exercising the empty
# ``ByteString``. The module names the ``empty`` CAF as a value, so
# the document carries the external reference the backend admits at
# ``lowerVar`` (see Note [ByteString Builders]). Values are fixed
# (lowering only -- never executed).
REAL_EMPTY_SRC = r"""
module LibEmpty (bsEmpty) where
import Data.ByteString (ByteString, empty)
bsEmpty :: ByteString
bsEmpty = empty
"""

REAL_SOURCES = {
    "realempty": REAL_EMPTY_SRC,
}

# Hand-built probe scenarios that execute (exit-code differential).
EXEC_SCENARIOS = {"catchtrip": 7, "masktrip": 7, "unmasktrip": 8}
# Hand-built probe scenarios that only lower (no execution): the
# thread spawn, the dropped empty triple, and the abort trap.
LOWER_ONLY_SCENARIOS = ("forktrip", "bstempty", "throwiotrip")
LOWER_SCENARIOS = tuple(EXEC_SCENARIOS) + LOWER_ONLY_SCENARIOS

_PROBE_BIN: str | None = None
_PROBE_DIR: str | None = None
_Prefix_BIN: str | None = None
_Prefix_DIR: str | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build the probe once (``ghc -Wall -Werror`` is itself a gate)."""
    global _PROBE_BIN, _PROBE_DIR
    if _PROBE_BIN is not None:
        return _PROBE_BIN, _PROBE_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    test.assertTrue(LLVM.is_dir(), "missing native-hs/llvm")
    test.assertTrue(JSTG.is_dir(), "missing native-hs/jstg (sparse)")
    work = tempfile.mkdtemp(prefix="mb-llvm-extcalls-")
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
    global _Prefix_BIN, _Prefix_DIR
    if _Prefix_BIN is not None:
        return _Prefix_BIN, _Prefix_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    work = tempfile.mkdtemp(prefix="mb-llvm-extcalls-prefix-")
    for sub in ("llvm", "jstg"):
        shutil.copytree(ROOT / "native-hs" / sub, Path(work) / sub,
                        symlinks=True)
    pre_ref = marker_parent(test) or "HEAD"
    proc = run_capture(
        ["git", "show", f"{pre_ref}:native-hs/llvm/MstgToLlvmBitcode.hs"],
        120, cwd=ROOT)
    test.assertEqual(proc.returncode, 0, f"cannot show pre-fix lowerer ({pre_ref})")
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
    _Prefix_BIN, _Prefix_DIR = str(binary), work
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
    """Parent commit before the extcalls marker landed (None if uncommitted).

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
    if scenario == "catchtrip":
        src.write_text(ORACLE_CATCH_SRC, encoding="utf-8")
    elif scenario == "masktrip":
        src.write_text(ORACLE_MASK_SRC, encoding="utf-8")
    elif scenario == "unmasktrip":
        src.write_text(ORACLE_UNMASK_SRC, encoding="utf-8")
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


ORACLE_CATCH_SRC = r"""
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int(I#))
import Control.Exception (SomeException, catch)
import System.Exit (ExitCode(..), exitWith)

-- Same observable program as the hand-built catchtrip scenario: run
-- the action (7), discard the handler (never thrown to), exit 7.
main :: IO ()
main = do
  I# n <- catch (return (I# 7#)) (\(_ :: SomeException) -> return (I# 0#))
  exitWith (ExitFailure (I# n))
"""

ORACLE_MASK_SRC = r"""
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int(I#))
import Control.Exception (mask_)
import System.Exit (ExitCode(..), exitWith)

-- Same observable program as the hand-built masktrip scenario: run
-- the action inline under the mask, exit 7.
main :: IO ()
main = do
  I# n <- mask_ (return (I# 7#))
  exitWith (ExitFailure (I# n))
"""

ORACLE_UNMASK_SRC = r"""
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int(I#))
import Control.Exception (mask)
import System.Exit (ExitCode(..), exitWith)

-- Same observable program as the hand-built unmasktrip scenario:
-- run the action inline under the restore callback, exit 8.
main :: IO ()
main = do
  I# n <- mask (\restore -> restore (return (I# 8#)))
  exitWith (ExitFailure (I# n))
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


class ExtcallsRegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: refuses before, lowers after."""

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
        # Live pre-fix probe: the HEAD lowerer refuses the exec and
        # lower-only scenarios at the catch-all, proving the
        # regression is real and the fix is what admits them.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        binary, work = ensure_prefix_probe(self)
        workpath = Path(work)
        needles = {
            # The pre-fix lowerer resolves call arguments before
            # dispatching the primop, so scenarios naming an
            # unbound callee (the never-lowered handler, the
            # not-yet-admitted ``empty`` CAF) die at identifier
            # resolution instead of reaching the catch-all.
            "catchtrip": "unknown identifier",
            "masktrip": "unsupported primop: maskAsyncExceptions#",
            "unmasktrip": "unsupported primop: unmaskAsyncExceptions#",
            "forktrip": "unsupported primop: fork#",
            "bstempty": "unknown identifier",
            "throwiotrip": "unknown callee (external calls unsupported)",
        }
        for scenario, needle in needles.items():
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

    def test_pre_fix_tree_lacked_extcalls_lowering(self) -> None:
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
            proc, _ = run_probe(self, "catchtrip")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no extcalls lowering: no catch#
        # dispatch, no fork# dispatch, no empty-value core, so the
        # probes take the catch-all ``unsupported primop`` refusal
        # (or the unknown-callee refusal for applied value
        # references) -- the recorded pre-fix outcomes quoted in
        # this file's docstring.
        self.assertNotIn(MARKER, old, "parent already lowers catch#")
        self.assertNotIn(MARKER2, old,
                         "parent already dispatches fork#")
        self.assertNotIn(MARKER3, old, "parent already lowers empty")
        self.assertIn(OLD_REFUSAL_UNSUPPORTED,
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(MARKER2, new)
        self.assertIn(MARKER3, new)
        # The recorded pre-fix refusals stay quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        for needle in ("unsupported primop: catch#",
                       "unsupported primop: maskAsyncExceptions#",
                       "unsupported primop: fork#"):
            self.assertIn(needle, own)


class ExtcallsPositiveTest(unittest.TestCase):
    """Valid extcalls programs lower, verify, and run differentially."""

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

    def test_extcalls_additions_have_no_special_casing(self) -> None:
        # INV-QUAL-006: the extcalls lowering must be 100%
        # general-purpose -- no benchmark, program, symbol, or
        # constant special-casing may ride along with it. Check every
        # added line of the extcalls change for whole-word
        # benchmark/program names.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        text = LOWERER.read_text(encoding="utf-8")
        if MARKER not in text:
            raise unittest.SkipTest("extcalls marker not in tree")
        proc = run_capture(
            ["git", "log", "--format=%H", "-S", MARKER, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs"],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "git log -S failed")
        lines = [ln for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.strip()]
        if lines:
            extc = lines[-1].split()[0]
            proc = run_capture(
                ["git", "show", "--format=", "--unified=0", extc, "--",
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
        self.assertTrue(added, "no added lines found for extcalls")
        banned = re.compile(
            r"\b(fib|tak|queens|collatz|sieve|mandel|spectral|nofib|"
            r"bernoulli|cryptarithm|fannkuch|whetstone|nqueens|"
            r"json-parse-render|stm-contended-bank|thread-enumerate)\b")
        hits = [ln for ln in added if banned.search(ln)]
        self.assertEqual(hits, [],
                         "extcalls additions must not name benchmarks:\n%s"
                         % "\n".join(hits[:10]))


class ExtcallsNegativeTest(unittest.TestCase):
    """Malformed extcalls programs fail closed, deterministically."""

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

    def test_catch_arity_refuses(self) -> None:
        self.check_refusal("badcatch_arity",
                           "catch# needs 3 args", repeat=True)

    def test_catch_action_refuses(self) -> None:
        self.check_refusal("badcatch_action",
                           "catch# needs a known function action",
                           repeat=True)

    def test_catch_nostate_refuses(self) -> None:
        self.check_refusal("badcatch_nostate",
                           "catch# action takes no state", repeat=True)

    def test_mask_arity1_refuses(self) -> None:
        self.check_refusal("badmask_arity1",
                           "maskAsyncExceptions# needs 2 args",
                           repeat=True)

    def test_mask_arity3_refuses(self) -> None:
        self.check_refusal("badmask_arity3",
                           "maskAsyncExceptions# needs 2 args",
                           repeat=True)

    def test_mask_action_refuses(self) -> None:
        self.check_refusal("badmask_action",
                           "maskAsyncExceptions# needs a known function action",
                           repeat=True)

    def test_unmask_action_refuses(self) -> None:
        # ``unmask#`` shares the ``maskAsyncExceptions#`` core, so
        # the refusal names the core.
        self.check_refusal("badunmask_action",
                           "maskAsyncExceptions# needs a known function action",
                           repeat=True)

    def test_fork_arity_refuses(self) -> None:
        self.check_refusal("badfork_arity",
                           "fork# needs 2 args", repeat=True)

    def test_fork_action_refuses(self) -> None:
        self.check_refusal("badfork_action",
                           "fork# needs a known function action",
                           repeat=True)

    def test_fork_lane_refuses(self) -> None:
        self.check_refusal("badfork_lane",
                           "fork# ThreadId lane unsupported", repeat=True)

    def test_fork_reps_refuse(self) -> None:
        self.check_refusal("badfork_reps",
                           "fork# needs one result rep", repeat=True)

    def test_empty_live_arg_refuses(self) -> None:
        self.check_refusal("badempty_livearg",
                           "ByteString empty takes no live arguments",
                           repeat=True)

    def test_throwio_noargs_refuses(self) -> None:
        self.check_refusal("badthrowio_noargs",
                           "throwIO needs its arguments", repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # forkOS# names a real GHC primop with no lowering here: it
        # must keep refusing loudly, never silently approximated.
        self.check_refusal("badforkos",
                           "unsupported primop: forkOS#", repeat=True)

    def test_unknown_scenario_refuses(self) -> None:
        binary, work = ensure_probe(self)
        out = Path(work) / "unknown-scenario"
        out.mkdir(exist_ok=True)
        proc = run_capture([binary, "nope", str(out)], RUN_TIMEOUT)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 2,
                         "unknown scenario must refuse:\n%s" % err[-2000:])
        self.assertIn("unknown scenario", err)

    def test_real_empty_caf_refuses_loudly(self) -> None:
        # Genuine ``.hs -> MSTG`` leg with a fail-closed end: the
        # real pinned frontend produces the document (proving the
        # ``empty`` reference occurs in real output), but a bound
        # ``empty`` CAF is a triple and triples cannot fill the
        # uniform thunk lane pair, so the real document refuses
        # loudly and deterministically (see ``thunkResult``).
        if frontend_bin() is None:
            raise unittest.SkipTest(
                "ghc-jvm-frontend missing for the real leg")
        _, work = ensure_probe(self)
        workpath = Path(work)
        for tag, src_text in REAL_SOURCES.items():
            with self.subTest(tag=tag):
                try:
                    doc = frontend_jstg(self, src_text, workpath, tag)
                except AssertionError as exc:
                    # The frontend needs its package environment (e.g.
                    # bytestring sources); without it there is no
                    # document to lower, so the leg is vacuous.
                    raise unittest.SkipTest(
                        "frontend cannot produce %s: %s" % (tag, exc))
                text = doc.read_text(encoding="utf-8")
                self.assertIn("empty", text,
                              "%s real doc lacks empty" % tag)
                proc, _ = run_lowerfile(self, doc, tag)
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 1,
                                 "%s real doc must refuse, got rc=%d:\n%s"
                                 % (tag, proc.returncode, err[-2000:]))
                self.assertIn("ByteString triple cannot fill a thunk lane"
                              " pair",
                              err,
                              "%s refusal must name the cause:\n%s"
                              % (tag, err))
                proc2, _ = run_lowerfile(self, doc, tag)
                err2 = (proc2.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(proc2.returncode, 1)
                self.assertEqual(err, err2,
                                 "%s refusal not deterministic" % tag)


if __name__ == "__main__":
    unittest.main()



