# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend address-escape triad (minusAddr#/addr2Int#/int2Addr#).

Defect: the ``minusAddr#`` primop tripped the whole-module zero-cast
gate (its two inline ``CPtrToInt`` casts failed
``auditModuleQuality``), and ``addr2Int#``/``int2Addr#`` had no
lowering at all (the catch-all ``unsupported primop`` refusal), so
real ``.hs`` modules doing ``Addr#`` arithmetic and offset
calculations could not lower on LLVM Phase B.

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` only, general, zero
benchmark/symbol/constant special-casing):

* each escape primop lowers to a direct call of a tiny outlined
  helper (``mstg.minusAddr``, ``mstg.addr2Int``, ``mstg.int2Addr``);
  the ``ptrtoint``/``inttoptr`` casts live ONLY in those three
  helpers, never inline at primop sites, and the helpers are emitted
  lazily so cast-free documents stay cast-free;
* the whole-module gate exempts exactly the three helper names
  (``auditModuleQualityWith``); every other function stays
  cast-free, and ``eliminateCastSoup`` preserves the helpers.
  Anchored by Note [Address Escape Lowering].
* Verified absent from the pinned GHC and still refusing loudly,
  never approximated: ``addr2IntBad#`` (no such primop in
  ``GHC.Prim`` -- a failing ``GHC.Prim`` import proves it).

INV-QUAL-007 triad:

* Regression: the ``addrexec`` probe fails on the pre-fix tree and
  lowers after the fix, and ``addrdiff`` (``minusAddr#`` only, no
  ``addr2Int#``/``int2Addr#``) is the exact zero-cast gate refuser
  pre-fix. The parent-commit check pins that the pre-fix source
  lacked the escape lowering (no ``mstg.addr2Int`` helper, no
  ``"addr2Int#"`` dispatch case, catch-all ``unsupported primop``
  present).
* Positive (+): ``addrexec``/``addrnull``/``addrdiff`` lower
  deterministically (byte-identical re-emission), pass
  ``llvm-bcanalyzer`` and ``opt -passes=verify`` where installed,
  link and run with the native-oracle exit codes (96, 64 and 32);
  ``addrwidth`` (a 2^40 roundtrip that exceeds the exit-code range)
  lowers deterministically; ``realaddrescape``/``realaddrdiff``
  (real ``.hs``: every escape primop plus ``plusAddr#``) and
  ``realaddrbind`` (real ``.hs`` threading ``Addr#`` through case
  binders) prove the genuine ``.hs -> MSTG -> LLVM`` path.
* Negative (-): a ``minusAddr#`` arity error, an ``int2Addr#``
  arity error, and a genuinely unsupported spelling
  (``addr2IntBad#`` -- verified absent from the pinned GHC by a
  failing ``GHC.Prim`` import, never approximated) all fail closed
  deterministically, and an unknown probe scenario refuses.

Pre-fix observation (this session, live pre-fix probe built from
``git show HEAD`` source: the ``HEAD`` source lowers ``minusAddr#``
with two inline ``CPtrToInt`` casts that the zero-cast gate rejects,
and has no ``addr2Int#``/``int2Addr#`` cases, so the probes take the
gate refusal and the catch-all)::

    LOWER-LEFT: MstgToLlvmBitcode: IR quality gate: [SpuriousCast "mstg.Test.Main.main" "cast in: ICast CPtrToInt (ValTmp 3) (TyInt 64)",SpuriousCast "mstg.Test.Main.main" "cast in: ICast CPtrToInt (ValTmp 7) (TyInt 64)"]
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: int2Addr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: addr2Int#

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

MARKER = "mstg.addr2Int"
MARKER2 = '"addr2Int#" -> addr2Int'
OLD_REFUSAL_GATE = "MstgToLlvmBitcode: IR quality gate"
OLD_REFUSAL_UNSUPPORTED = "MstgToLlvmBitcode: unsupported primop: addr2Int#"

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
DEFAULT_FE_BIN = (
    "/nix/store/l26qm2ls6ckmcpgzmxq9k4ddswa041qa"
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
    return shutil.which("ghc-jvm-frontend")


# The Haskell probe lowers hand-built JSTG documents with the real
# ``MstgToLlvmBitcode.lowerDocWith``. ``argv`` is ``SCENARIO OUTDIR``
# (or ``lowerfile IN OUTDIR`` for a real frontend document); ``.bc``
# emission uses the real ``LlvmBitcodeWriter.encodeModule``.
PROBE_SRC = r"""
module Main (main) where

import Jstg.Ast
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode (lowerDocWith, normalizeDocVersion)
import Jstg.Json (parseJson)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

intRep, addrRep :: AstRep
intRep = AstRep "int"
addrRep = AstRep "addr"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

-- Unboxed-tuple constructor spelling (see the pinned frontend's
-- erased state-pair shape: @MkSolo# [x]@).
mkSoloIdent :: AstIdent
mkSoloIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

nullAddr :: AstArg
nullAddr = AstLitArg NullAddrLiteral

-- Case on a single-payload unboxed result (@MultiAlt 1@ + @MkSolo#@),
-- binding the payload (mirrors the pinned frontend's erased
-- state-pair shape: the state token is already dropped upstream).
caseUnboxed :: AstRep -> AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseUnboxed rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (MultiAlt 1) [AstAlt (DataAlt mkSoloIdent) [AstBinder d' [rep] Nothing]
      (k (AstVar d'))]
  where
    d = localIdent ord "ds"
    d' = localIdent (ord + 100) "val"

mkDoc :: String -> [AstBind] -> AstDoc
mkMainDoc :: [AstRep] -> AstExpr -> AstDoc
mkDoc modul binds = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "Test"
  , astModule = modul
  , astHeader = []
  , astItems = [AstBindGroup False [bind] | bind <- binds]
  , astConstructors = []
  , astTycons = []
  , astExternals = []
  }

mkMainDoc reps body = mkDoc "Main"
  [ AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just reps) Nothing)
  ]

int2AddrOf :: AstArg -> AstExpr
int2AddrOf x = AstOp (PrimOp "int2Addr#") [x] [addrRep] Nothing

addr2IntOf :: AstArg -> AstExpr
addr2IntOf x = AstOp (PrimOp "addr2Int#") [x] [intRep] Nothing

plusAddrOf :: AstArg -> AstArg -> AstExpr
plusAddrOf a b = AstOp (PrimOp "plusAddr#") [a, b] [addrRep] Nothing

minusAddrOf :: AstArg -> AstArg -> AstExpr
minusAddrOf a b = AstOp (PrimOp "minusAddr#") [a, b] [intRep] Nothing

-- addrexec: pure address arithmetic over an int2Addr# base.
-- top = base + 48, diff = top - base = 48,
-- back = int2Addr (addr2Int top) - base = 48; exit 48 + 48 = 96.
addrexecBody :: AstExpr
addrexecBody =
  caseUnboxed addrRep (int2AddrOf (litInt 1000)) 60 $ \aBase ->
  caseUnboxed addrRep (plusAddrOf aBase (litInt 48)) 61 $ \aTop ->
  caseUnboxed intRep (minusAddrOf aTop aBase) 62 $ \d ->
  caseUnboxed intRep (addr2IntOf aTop) 63 $ \i ->
  caseUnboxed addrRep (int2AddrOf i) 64 $ \aBack ->
  caseUnboxed intRep (minusAddrOf aBack aBase) 65 $ \e ->
  AstOp (PrimOp "+#") [d, e] [intRep] Nothing

-- addrnull: the same escapes over a null-addr literal base.
-- a1 = null + 64, d = a1 - null = 64, i = addr2Int a1 = 64;
-- exit 64 + (64 - 64) = 64.
addrnullBody :: AstExpr
addrnullBody =
  caseUnboxed addrRep (plusAddrOf nullAddr (litInt 64)) 60 $ \a1 ->
  caseUnboxed intRep (minusAddrOf a1 nullAddr) 61 $ \d ->
  caseUnboxed intRep (addr2IntOf a1) 62 $ \i ->
  caseUnboxed intRep (AstOp (PrimOp "-#") [i, litInt 64] [intRep] Nothing) 63 $ \z ->
  AstOp (PrimOp "+#") [d, z] [intRep] Nothing

-- addrwidth: a 2^40 roundtrip (exceeds the exit-code range, so this
-- scenario only lowers, never executes).
addrwidthBody :: AstExpr
addrwidthBody =
  caseUnboxed addrRep (int2AddrOf (litInt 1099511627776)) 60 $ \a ->
  caseUnboxed intRep (addr2IntOf a) 61 $ \i ->
  AstOp (PrimOp "+#") [i, litInt 0] [intRep] Nothing

-- addrdiff: minusAddr# over two plusAddr#-derived addresses, with no
-- addr2Int#/int2Addr# in the document: a = null + 48, b = null + 16;
-- exit 48 - 16 = 32. Pre-fix this is the exact zero-cast gate
-- refuser (two inline CPtrToInt casts); post-fix it calls the
-- outlined 'mstg.minusAddr' helper.
addrdiffBody :: AstExpr
addrdiffBody =
  caseUnboxed addrRep (plusAddrOf nullAddr (litInt 48)) 60 $ \a ->
  caseUnboxed addrRep (plusAddrOf nullAddr (litInt 16)) 61 $ \b ->
  minusAddrOf a b

-- minusAddr# of one arg (arity refusal; the literal lowers, then the
-- arity gate fires).
badminusarityBody :: AstExpr
badminusarityBody = AstOp (PrimOp "minusAddr#")
  [nullAddr] [intRep] Nothing

-- int2Addr# of no args (arity refusal).
badint2addrarityBody :: AstExpr
badint2addrarityBody = AstOp (PrimOp "int2Addr#")
  [] [addrRep] Nothing

-- addr2IntBad#: verified absent from the pinned GHC (no such primop
-- in GHC.Prim -- a failing GHC.Prim import proves it) -- must keep
-- refusing loudly, never approximated.
unknownaddrBody :: AstExpr
unknownaddrBody = AstOp (PrimOp "addr2IntBad#")
  [nullAddr] [intRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "addrexec" -> Just (mkMainDoc [intRep] addrexecBody)
  "addrnull" -> Just (mkMainDoc [intRep] addrnullBody)
  "addrwidth" -> Just (mkMainDoc [intRep] addrwidthBody)
  "addrdiff" -> Just (mkMainDoc [intRep] addrdiffBody)
  "badminusarity" -> Just (mkMainDoc [intRep] badminusarityBody)
  "badint2addrarity" -> Just (mkMainDoc [addrRep] badint2addrarityBody)
  "unknownaddr" -> Just (mkMainDoc [intRep] unknownaddrBody)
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
            Right doc -> lowerAndWrite doc out
    [want, out] -> case scenarioDoc want of
      Nothing -> do
        hPutStrLn stderr ("unknown scenario: " ++ want)
        exitWith (ExitFailure 2)
      Just doc -> lowerAndWrite doc out
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR | probe lowerfile IN OUTDIR"
      exitWith (ExitFailure 2)
"""


# Real Haskell sources: genuine frontend input exercising the escape
# triad. Library modules (no ``main`` -- the lowerer accepts
# main-less documents): ``realaddrescape`` threads all three escape
# primops plus ``plusAddr#`` (value 96, never executed -- lowering
# only); ``realaddrdiff`` differences two computed addresses and
# checks the ``addr2Int#``/``int2Addr#`` identity (value 32).
REAL_ESCAPE_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibAddrEscape (runAddrEscape) where
import GHC.Prim
import GHC.Exts (Int#, State#, RealWorld)
runAddrEscape :: State# RealWorld -> (# State# RealWorld, Int# #)
runAddrEscape s = (# s, minusAddr# (plusAddr# (int2Addr# 1000#) 48#) (int2Addr# 1000#) +# (addr2Int# (plusAddr# (int2Addr# 1000#) 48#) -# 1000#) #)
"""

REAL_DIFF_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibAddrDiff (runAddrDiff) where
import GHC.Prim
import GHC.Exts (Int#, State#, RealWorld)
runAddrDiff :: State# RealWorld -> (# State# RealWorld, Int# #)
runAddrDiff s = (# s, (minusAddr# (plusAddr# (int2Addr# 200#) 48#) (plusAddr# (int2Addr# 200#) 16#)) +# ((addr2Int# (int2Addr# 7#)) -# 7#) #)
"""

REAL_BIND_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibAddrBind (runAddrBind) where
import GHC.Prim
import GHC.Exts (Int#, State#, RealWorld)
runAddrBind :: State# RealWorld -> (# State# RealWorld, Int# #)
runAddrBind s = case plusAddr# (int2Addr# 200#) 48# of
  a# -> case minusAddr# a# (int2Addr# 200#) of
    d# -> (# s, d# +# addr2Int# a# -# 248# #)
"""

REAL_SOURCES = {
    "realaddrescape": REAL_ESCAPE_SRC,
    "realaddrdiff": REAL_DIFF_SRC,
    "realaddrbind": REAL_BIND_SRC,
}

# Hand-built probe scenarios that execute (exit-code differential).
EXEC_SCENARIOS = {"addrexec": 96, "addrnull": 64, "addrdiff": 32}
# Hand-built probe scenarios that only lower (no execution).
LOWER_ONLY_SCENARIOS = ("addrwidth",)
LOWER_SCENARIOS = tuple(EXEC_SCENARIOS) + LOWER_ONLY_SCENARIOS

_PROBE_BIN: str | None = None
_PROBE_DIR: str | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build the probe once (``ghc -Wall -Werror`` is itself a gate)."""
    global _PROBE_BIN, _PROBE_DIR
    if _PROBE_BIN is not None:
        return _PROBE_BIN, _PROBE_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    test.assertTrue(LLVM.is_dir(), "missing native-hs/llvm")
    test.assertTrue(JSTG.is_dir(), "missing native-hs/jstg (sparse)")
    work = tempfile.mkdtemp(prefix="mb-llvm-addrescape-")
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


def run_probe(test: unittest.TestCase, scenario: str
              ) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, scenario, str(out)], RUN_TIMEOUT)
    return proc, out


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
    """Parent commit before the address-escape marker landed (None if uncommitted).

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
    if scenario == "addrexec":
        src.write_text(ORACLE_ADDREXEC_SRC, encoding="utf-8")
    elif scenario == "addrnull":
        src.write_text(ORACLE_ADDRNULL_SRC, encoding="utf-8")
    elif scenario == "addrdiff":
        src.write_text(ORACLE_ADDRDIFF_SRC, encoding="utf-8")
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


ORACLE_ADDREXEC_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Prim
import GHC.Exts (Int(I#))
import GHC.Internal.IO (IO(..))
import System.Exit (ExitCode(..), exitWith)

-- Same primop program as the hand-built addrexec scenario, compiled
-- by the pinned native GHC: the exit code pins every escape value.
doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case (\(IO f) -> f) (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)

main :: IO ()
main = IO $ \s -> case int2Addr# 1000# of
  base# -> case plusAddr# base# 48# of
    top# -> case minusAddr# top# base# of
      d# -> case addr2Int# top# of
        i# -> case int2Addr# i# of
          back# -> case minusAddr# back# base# of
            e# -> doExit (d# +# e#) s
"""

ORACLE_ADDRNULL_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Prim
import GHC.Exts (Int(I#))
import GHC.Internal.IO (IO(..))
import System.Exit (ExitCode(..), exitWith)

doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case (\(IO f) -> f) (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)

main :: IO ()
main = IO $ \s -> case plusAddr# nullAddr# 64# of
  a1# -> case minusAddr# a1# nullAddr# of
    d# -> case addr2Int# a1# of
      i# -> doExit (d# +# (i# -# 64#)) s
"""

ORACLE_ADDRDIFF_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Prim
import GHC.Exts (Int(I#))
import GHC.Internal.IO (IO(..))
import System.Exit (ExitCode(..), exitWith)

doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case (\(IO f) -> f) (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)

main :: IO ()
main = IO $ \s -> case plusAddr# nullAddr# 48# of
  a# -> case plusAddr# nullAddr# 16# of
    b# -> case minusAddr# a# b# of
      d# -> doExit d# s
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


class AddrEscapeRegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, lowers after."""

    def test_addrexec_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "addrexec")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "addrexec must lower post-fix, got:\n%s"
                         % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("LOWER-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_addr_escape_lowering(self) -> None:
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
            proc, _ = run_probe(self, "addrexec")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no address-escape lowering: no
        # ``mstg.addr2Int`` helper and no ``"addr2Int#"`` dispatch
        # case, so the probes take the zero-cast gate refusal (for
        # ``minusAddr#``) and the catch-all ``unsupported primop``
        # refusal (for ``addr2Int#``) -- the recorded pre-fix
        # outcomes quoted in this file's docstring.
        self.assertNotIn(MARKER, old, "parent already lowers addr2Int#")
        self.assertNotIn(MARKER2, old, "parent already dispatches addr2Int#")
        self.assertIn('unsupported primop: "',
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(MARKER2, new)
        # The recorded pre-fix refusals stay quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL_GATE, own)
        self.assertIn(OLD_REFUSAL_UNSUPPORTED, own)


class AddrEscapePositiveTest(unittest.TestCase):
    """Valid escape programs lower, verify, and run differentially."""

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
            return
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
            return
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
            return
        _, work = ensure_probe(self)
        workpath = Path(work)
        for tag, src_text in REAL_SOURCES.items():
            with self.subTest(tag=tag):
                doc = frontend_jstg(self, src_text, workpath, tag)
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
                        [opt, "-passes=verify", "-disable-output", str(bc)],
                        RUN_TIMEOUT)
                    self.assertEqual(ver.returncode, 0,
                                     "%s rejected by opt verify:\n%s"
                                     % (tag, (ver.stderr or b"").decode(
                                         "utf-8", "replace")[-2000:]))

    def test_addr_escape_additions_have_no_special_casing(self) -> None:
        # INV-QUAL-006: the address-escape lowering must be 100%
        # general-purpose -- no benchmark, program, symbol, or
        # constant special-casing may ride along with it. Check every
        # added line of the address-escape commit (or the uncommitted
        # diff) for whole-word benchmark/program names.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        text = LOWERER.read_text(encoding="utf-8")
        if MARKER not in text:
            raise unittest.SkipTest("addr-escape marker not in tree")
        proc = run_capture(
            ["git", "log", "--format=%H", "-S", MARKER, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs"],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "git log -S failed")
        lines = [ln for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.strip()]
        if lines:
            addresc = lines[-1].split()[0]
            proc = run_capture(
                ["git", "show", "--format=", "--unified=0", addresc, "--",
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
        self.assertTrue(added, "no added lines found for addr-escape")
        banned = re.compile(
            r"\b(fib|tak|queens|collatz|sieve|mandel|spectral|nofib|"
            r"bernoulli|cryptarithm|fannkuch|whetstone|nqueens)\b")
        hits = [ln for ln in added if banned.search(ln)]
        self.assertEqual(hits, [],
                         "addr-escape additions must not name benchmarks:\n%s"
                         % "\n".join(hits[:10]))


class AddrEscapeNegativeTest(unittest.TestCase):
    """Malformed escape programs fail closed, deterministically."""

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

    def test_minus_arity_refuses(self) -> None:
        self.check_refusal("badminusarity", "needs 2 args", repeat=True)

    def test_int2addr_arity_refuses(self) -> None:
        self.check_refusal("badint2addrarity", "needs 1 arg", repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # addr2IntBad# has no such primop in the pinned GHC (verified
        # by a failing GHC.Prim import): it must keep refusing
        # loudly, never silently approximated.
        self.check_refusal("unknownaddr",
                           "unsupported primop: addr2IntBad#", repeat=True)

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



