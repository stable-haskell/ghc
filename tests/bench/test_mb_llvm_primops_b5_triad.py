# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend primops-b5 triad (dataToTag/TVar/yield).

Defect (live evidence ``suite35-llvm.json`` @ ``7127e0f8e`` on
``darwin-3``): three canonical benchmarks cannot lower on LLVM
Phase B because the primop catch-all refuses them::

    json-parse-render/default: MstgToLlvmBitcode: unsupported primop: dataToTagSmall#
    stm-contended-bank/default: MstgToLlvmBitcode: unsupported primop: readTVarIO#
    thread-enumerate/default: MstgToLlvmBitcode: unsupported primop: yield#

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` only, general, zero
benchmark/symbol/constant special-casing):

* ``dataToTag#``/``dataToTagSmall#``/``dataToTagLarge#`` force the
  operand to WHNF (``forceObj``, the same forcing every ``AlgAlt``
  case performs) and read field 0 (``loadTag``, the same lane every
  case switches on), emitting the stored 1-based tag minus one: GHC
  numbers constructors from zero while this backend stores 1-based
  ``dataConTag`` values, so the subtraction converts exactly.
  Anchored by Note [Data-Tag Small/Large Lowering].
* ``newTVar#``/``readTVar#``/``readTVarIO#``/``writeTVar#`` lower
  onto the exact ``MutVar#`` cell representation (one ``mstg.alloc``
  slot at the value's natural type, pointers staying pointers):
  allocate, plain typed loads, plain store. The STM/IO tokens are
  operationally null (erased state, like every other state token
  here). Anchored by Note [TVar Cells].
* ``yield#`` takes the erased state token and answers the empty
  struct: a single-threaded no-op sequencing point (no scheduler
  state exists in this backend). Anchored by Note [Scheduler Yield].
* Every other STM primop (``atomically#``, ``retry#``,
  ``catchSTM#``, ``sameTVar#``, ...) still refuses loudly at
  ``lowerPrimop``; every new primop fails closed on invalid
  arity/rep (non-pointer scrutinee/cell, wrong arg count, wrong
  result count).

INV-QUAL-007 triad:

* Regression: the ``datatagsmall``/``tvartrip``/``yieldtrip`` probes
  refuse on the pre-fix tree (catch-all ``unsupported primop``) and
  lower after the fix. The parent-commit check pins that the
  pre-fix source lacked the lowering (no ``"newTVar#"`` dispatch
  case, no ``"dataToTagSmall#"`` dispatch case, no ``yieldPrim``).
* Positive (+): the four exec probes lower deterministically
  (byte-identical re-emission), pass ``llvm-bcanalyzer`` and
  ``opt -passes=verify`` where installed, and link/run with the
  native-oracle exit codes (1, 2, 14 and 7); the four real ``.hs``
  legs (genuine ``.hs -> MSTG -> LLVM`` documents through the real
  pinned frontend, covering both the small-ADT ``dataToTagSmall#``
  and the 300-constructor ``dataToTagLarge#`` spellings plus real
  ``newTVar#``/``writeTVar#``/``readTVar#``/``readTVarIO#`` and
  ``yield#`` sites) lower deterministically and verify.
* Negative (-): two ``dataToTagSmall#`` arity failures, a non-lifted
  scrutinee, a doubled result rep, ``newTVar#``/``writeTVar#``
  arity failures, a non-pointer TVar cell, ``yield#`` zero/two-arg
  failures, and a genuinely unsupported spelling
  (``readTVarBad#``) all fail closed deterministically, and an
  unknown probe scenario refuses.

Pre-fix observation (this session, live pre-fix probe built from
``git show HEAD`` source: the ``HEAD`` source has no ``dataToTag``,
``newTVar``/``readTVar``/``writeTVar`` or ``yieldPrim`` lowering, so
the probes take the catch-all refusal)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: dataToTagSmall#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: newTVar#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: yield#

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

MARKER = '"newTVar#" -> newTVar'
MARKER2 = '"dataToTagSmall#" -> dataToTag'
MARKER3 = 'yieldPrim'
OLD_REFUSAL_UNSUPPORTED = "MstgToLlvmBitcode: unsupported primop: "

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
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

-- Local three-constructor ADT for the dataToTag scenarios.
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

nullAddr :: AstArg
nullAddr = AstLitArg NullAddrLiteral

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

cellVar :: AstArg
cellVar = AstVar (localIdent 160 "cell")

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

-- datataglarge: c + a * b = 2 + 0 * 1; exit 2.
datataglargeBody :: AstExpr
datataglargeBody = datatag3 "dataToTagLarge#" $ \a b c ->
  caseUnboxed intRep intRep
    (AstOp (PrimOp "*#") [a, b] [intRep] Nothing) 66 $ \p ->
  AstOp (PrimOp "+#") [c, AstVar p] [intRep] Nothing

-- tvartrip: newTVar# 41, writeTVar# 7, readTVar# + readTVarIO# both
-- observe 7; exit 7 + 7 = 14.
tvartripBody :: AstExpr
tvartripBody =
  letBox 70 "b41" 41 $
  letBox 71 "b7" 7 $
  AstCase
    (AstOp (PrimOp "newTVar#")
      [AstVar (localIdent 70 "b41"), voidArg] [unliftedRep] Nothing)
    (AstBinder (localIdent 60 "ds") [unliftedRep] Nothing)
    (MultiAlt 1)
    [AstAlt (DataAlt mkSoloIdent)
      [AstBinder (localIdent 160 "cell") [unliftedRep] Nothing] $
     caseVoid
       (AstOp (PrimOp "writeTVar#")
         [cellVar, AstVar (localIdent 71 "b7"), voidArg] [] Nothing) 61 $
     caseUnboxed liftedRep liftedRep
       (AstOp (PrimOp "readTVar#") [cellVar, voidArg]
         [liftedRep] Nothing) 62 $ \i1 ->
     caseUnboxed liftedRep liftedRep
       (AstOp (PrimOp "readTVarIO#") [cellVar, voidArg]
         [liftedRep] Nothing) 63 $ \i2 ->
     caseUnboxInt i1 64 $ \x ->
     caseUnboxInt i2 65 $ \y ->
     AstOp (PrimOp "+#") [x, y] [intRep] Nothing]

-- yieldtrip: one live box across two yields; exit 7.
yieldtripBody :: AstExpr
yieldtripBody =
  letBox 70 "b7" 7 $
  caseVoid (AstOp (PrimOp "yield#") [voidArg] [] Nothing) 60 $
  caseVoid (AstOp (PrimOp "yield#") [voidArg] [] Nothing) 61 $
  caseUnboxInt (localIdent 70 "b7") 62 $ \x ->
  AstOp (PrimOp "+#") [x, litInt 0] [intRep] Nothing

-- dataToTagSmall# of two args (arity refusal).
baddatatagArityBody :: AstExpr
baddatatagArityBody = AstOp (PrimOp "dataToTagSmall#")
  [nullAddr, nullAddr] [intRep] Nothing

-- dataToTagSmall# over an unlifted word (non-pointer refusal).
baddatatagUnliftedBody :: AstExpr
baddatatagUnliftedBody = AstOp (PrimOp "dataToTagSmall#")
  [litInt 5] [intRep] Nothing

-- dataToTagSmall# with two result reps (rep-count refusal).
baddatatagResultsBody :: AstExpr
baddatatagResultsBody = AstOp (PrimOp "dataToTagSmall#")
  [nullAddr] [intRep, intRep] Nothing

-- newTVar# of one arg (arity refusal).
badnewtvarArityBody :: AstExpr
badnewtvarArityBody = AstOp (PrimOp "newTVar#")
  [litInt 5] [unliftedRep] Nothing

-- readTVar# over an unlifted word cell (non-pointer refusal).
badreadtvarCellBody :: AstExpr
badreadtvarCellBody = AstOp (PrimOp "readTVar#")
  [litInt 1, voidArg] [liftedRep] Nothing

-- writeTVar# of two args (arity refusal).
badwritetvarArityBody :: AstExpr
badwritetvarArityBody = AstOp (PrimOp "writeTVar#")
  [litInt 1, voidArg] [] Nothing

-- yield# of zero args (arity refusal).
badyieldArity0Body :: AstExpr
badyieldArity0Body = AstOp (PrimOp "yield#") [] [] Nothing

-- yield# of two args (arity refusal).
badyieldArity2Body :: AstExpr
badyieldArity2Body = AstOp (PrimOp "yield#")
  [voidArg, voidArg] [] Nothing

-- readTVarBad#: no such primop in GHC.Prim -- must keep refusing
-- loudly, never approximated.
unknowntvarBody :: AstExpr
unknowntvarBody = AstOp (PrimOp "readTVarBad#")
  [voidArg] [liftedRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "datatagsmall" -> Just (mkMainDocFor tagCons [intRep] datatagsmallBody)
  "datataglarge" -> Just (mkMainDocFor tagCons [intRep] datataglargeBody)
  "tvartrip" -> Just (mkMainDocFor tagCons [intRep] tvartripBody)
  "yieldtrip" -> Just (mkMainDocFor tagCons [intRep] yieldtripBody)
  "baddatatag_arity" -> Just (mkMainDocFor [] [intRep] baddatatagArityBody)
  "baddatatag_unlifted" -> Just (mkMainDocFor [] [intRep] baddatatagUnliftedBody)
  "baddatatag_results" -> Just (mkMainDocFor [] [intRep] baddatatagResultsBody)
  "badnewtvar_arity" -> Just (mkMainDocFor [] [unliftedRep] badnewtvarArityBody)
  "badreadtvar_cell" -> Just (mkMainDocFor [] [liftedRep] badreadtvarCellBody)
  "badwritetvar_arity" -> Just (mkMainDocFor [] [] badwritetvarArityBody)
  "badyield_arity0" -> Just (mkMainDocFor [] [] badyieldArity0Body)
  "badyield_arity2" -> Just (mkMainDocFor [] [] badyieldArity2Body)
  "unknowntvar" -> Just (mkMainDocFor [] [liftedRep] unknowntvarBody)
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


# Real Haskell sources: genuine frontend input exercising the b5
# triad. Library modules (no ``main`` -- the probe lowers them
# through the product's own ``stripDeadMetadataBinds`` first, the
# same way the pipeline treats main-less members, since GHC 9.14
# emits unreachable ``Typeable`` metadata the backend refuses):
# ``realtag`` threads ``dataToTag#`` over a three-constructor ADT
# (the frontend emits ``dataToTagSmall#``); ``realtaglarge`` threads
# ``dataToTag#`` over a 300-constructor ADT (the frontend emits
# ``dataToTagLarge#``); ``realtvar`` threads a
# ``newTVar#``/``writeTVar#``/``readTVar#``/``readTVarIO#`` round
# trip; ``realyield`` threads two ``yield#`` sites. Values are fixed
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

def _big_adt_src(n: int = 300) -> str:
    # A 300-constructor ADT: the pinned frontend emits
    # ``dataToTagLarge#`` for it (10 constructors still emit
    # ``dataToTagSmall#`` -- observed live).
    ctors = " | ".join("B%d" % i for i in range(n))
    return (
        "{-# LANGUAGE MagicHash, UnboxedTuples #-}\n"
        "module LibTagLarge (runTagLarge, Big(..)) where\n"
        "import GHC.Exts (Int#, State#, RealWorld, dataToTag#, (+#))\n"
        "data Big = %s\n"
        "{-# NOINLINE runTagLarge #-}\n"
        "runTagLarge :: Big -> State# RealWorld"
        " -> (# State# RealWorld, Int# #)\n"
        "runTagLarge x s = (# s, dataToTag# x +# 10# #)\n"
    ) % ctors


REAL_TAGLARGE_SRC = _big_adt_src()

REAL_TVAR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibTVarTrip (runTVarTrip) where
import GHC.Exts
{-# NOINLINE runTVarTrip #-}
runTVarTrip :: State# RealWorld -> (# State# RealWorld, Int# #)
runTVarTrip s0 = case newTVar# (I# 41#) s0 of
  (# s1, tv #) -> case writeTVar# tv (I# 7#) s1 of
    s2 -> case readTVar# tv s2 of
      (# s3, I# x #) -> case readTVarIO# tv s3 of
        (# s4, I# y #) -> (# s4, x +# y #)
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
    "realtaglarge": REAL_TAGLARGE_SRC,
    "realtvar": REAL_TVAR_SRC,
    "realyield": REAL_YIELD_SRC,
}

# Hand-built probe scenarios that execute (exit-code differential).
EXEC_SCENARIOS = {"datatagsmall": 1, "datataglarge": 2,
                  "tvartrip": 14, "yieldtrip": 7}
# Hand-built probe scenarios that only lower (no execution).
LOWER_ONLY_SCENARIOS: tuple[str, ...] = ()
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
    work = tempfile.mkdtemp(prefix="mb-llvm-primops-b5-")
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
    work = tempfile.mkdtemp(prefix="mb-llvm-primops-b5-prefix-")
    for sub in ("llvm", "jstg"):
        shutil.copytree(ROOT / "native-hs" / sub, Path(work) / sub,
                        symlinks=True)
    # Resolve the parent of the commit introducing Note [Data-Tag Small/Large Lowering],
    # or HEAD if tested in a dirty uncommitted tree before committing.
    finder = run_capture(
        ["git", "log", "-S", "Note [Data-Tag Small/Large Lowering]",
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
    """Parent commit before the b5 marker landed (None if uncommitted).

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
    elif scenario == "datataglarge":
        src.write_text(ORACLE_TAGLARGE_SRC, encoding="utf-8")
    elif scenario == "tvartrip":
        src.write_text(ORACLE_TVAR_SRC, encoding="utf-8")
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

ORACLE_TAGLARGE_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts (Int#, Int(I#), State#, RealWorld, dataToTag#, (+#), (*#))
import GHC.Internal.IO (IO(..))
import System.Exit (ExitCode(..), exitWith)

data Three = C0 | C1 | C2

-- Same primop program as the hand-built datataglarge scenario:
-- c + a * b = 2 + 0 * 1 = 2.
doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case (\(IO f) -> f) (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)

main :: IO ()
main = IO $ \s -> case dataToTag# C0 of
  a# -> case dataToTag# C1 of
    b# -> case dataToTag# C2 of
      c# -> doExit (c# +# a# *# b#) s
"""

ORACLE_TVAR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts (Int(I#), (+#))
import Control.Concurrent.STM
  (newTVarIO, readTVarIO, atomically, readTVar, writeTVar)
import System.Exit (ExitCode(..), exitWith)

-- Same observable program as the hand-built tvartrip scenario (seed
-- 41, overwrite 7, observe 7 twice, exit 7 + 7 = 14), threaded
-- through the safe STM API: raw ``readTVar#``/``writeTVar#`` outside
-- ``atomically#`` segfault on native GHC (no transaction log), while
-- the LLVM backend gives them single-threaded semantics, so the
-- oracle pins the observed values rather than the raw primop
-- spellings.
main :: IO ()
main = do
  tv <- newTVarIO (I# 41#)
  atomically (writeTVar tv (I# 7#))
  I# x <- readTVarIO tv
  I# y <- atomically (readTVar tv)
  exitWith (ExitFailure (I# (x +# y)))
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


class PrimopsB5RegressionTest(unittest.TestCase):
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
        # Live pre-fix probe: the HEAD lowerer refuses every exec
        # scenario at the catch-all, proving the regression is real
        # and the fix is what admits them.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        binary, work = ensure_prefix_probe(self)
        workpath = Path(work)
        needles = {
            "datatagsmall": "unsupported primop: dataToTagSmall#",
            "datataglarge": "unsupported primop: dataToTagLarge#",
            "tvartrip": "unsupported primop: newTVar#",
            "yieldtrip": "unsupported primop: yield#",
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

    def test_pre_fix_tree_lacked_b5_lowering(self) -> None:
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
            proc, _ = run_probe(self, "tvartrip")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no b5 lowering: no TVar dispatch, no
        # dataToTag dispatch, no yieldPrim core, so the probes take
        # the catch-all ``unsupported primop`` refusal -- the
        # recorded pre-fix outcomes quoted in this file's docstring.
        self.assertNotIn(MARKER, old, "parent already lowers newTVar#")
        self.assertNotIn(MARKER2, old,
                         "parent already dispatches dataToTagSmall#")
        self.assertNotIn(MARKER3, old, "parent already lowers yield#")
        self.assertIn(OLD_REFUSAL_UNSUPPORTED,
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(MARKER2, new)
        self.assertIn(MARKER3, new)
        # The recorded pre-fix refusals stay quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        for needle in ("unsupported primop: dataToTagSmall#",
                       "unsupported primop: newTVar#",
                       "unsupported primop: yield#"):
            self.assertIn(needle, own)


class PrimopsB5PositiveTest(unittest.TestCase):
    """Valid b5 programs lower, verify, and run differentially."""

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
            "realtaglarge": ("dataToTagLarge#",),
            "realtvar": ("newTVar#", "writeTVar#", "readTVar#",
                         "readTVarIO#"),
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

    def test_b5_additions_have_no_special_casing(self) -> None:
        # INV-QUAL-006: the b5 lowering must be 100%
        # general-purpose -- no benchmark, program, symbol, or
        # constant special-casing may ride along with it. Check every
        # added line of the b5 commit (or the uncommitted diff) for
        # whole-word benchmark/program names.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        text = LOWERER.read_text(encoding="utf-8")
        if MARKER not in text:
            raise unittest.SkipTest("b5 marker not in tree")
        proc = run_capture(
            ["git", "log", "--format=%H", "-S", MARKER, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs"],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "git log -S failed")
        lines = [ln for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.strip()]
        if lines:
            b5c = lines[-1].split()[0]
            proc = run_capture(
                ["git", "show", "--format=", "--unified=0", b5c, "--",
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
        self.assertTrue(added, "no added lines found for b5")
        banned = re.compile(
            r"\b(fib|tak|queens|collatz|sieve|mandel|spectral|nofib|"
            r"bernoulli|cryptarithm|fannkuch|whetstone|nqueens|"
            r"json-parse-render|stm-contended-bank|thread-enumerate)\b")
        hits = [ln for ln in added if banned.search(ln)]
        self.assertEqual(hits, [],
                         "b5 additions must not name benchmarks:\n%s"
                         % "\n".join(hits[:10]))


class PrimopsB5NegativeTest(unittest.TestCase):
    """Malformed b5 programs fail closed, deterministically."""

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

    def test_datatag_arity_refuses(self) -> None:
        self.check_refusal("baddatatag_arity",
                           "dataToTagSmall# needs 1 arg", repeat=True)

    def test_datatag_unlifted_refuses(self) -> None:
        self.check_refusal("baddatatag_unlifted",
                           "needs a lifted (pointer) scrutinee",
                           repeat=True)

    def test_datatag_results_refuse(self) -> None:
        self.check_refusal("baddatatag_results",
                           "needs one integer result rep", repeat=True)

    def test_newtvar_arity_refuses(self) -> None:
        self.check_refusal("badnewtvar_arity",
                           "newTVar# needs 2 args", repeat=True)

    def test_readtvar_cell_refuses(self) -> None:
        self.check_refusal("badreadtvar_cell",
                           "readTVar# needs a lifted (pointer) cell",
                           repeat=True)

    def test_writetvar_arity_refuses(self) -> None:
        self.check_refusal("badwritetvar_arity",
                           "writeTVar# needs 3 args", repeat=True)

    def test_yield_arity0_refuses(self) -> None:
        self.check_refusal("badyield_arity0",
                           "yield# needs 1 arg", repeat=True)

    def test_yield_arity2_refuses(self) -> None:
        self.check_refusal("badyield_arity2",
                           "yield# needs 1 arg", repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # readTVarBad# has no such primop in the pinned GHC: it must
        # keep refusing loudly, never silently approximated.
        self.check_refusal("unknowntvar",
                           "unsupported primop: readTVarBad#", repeat=True)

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




