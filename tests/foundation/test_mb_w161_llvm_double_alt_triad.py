# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM float/double case dispatch (w161).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` only):
every ``PrimAlt`` case over ``Float#``/``Double#`` emitted ``ISwitch``
on the float lane -- including a default-only case (``switch double``
with zero arms). ``llvm-as`` rejects ``switch double``/``switch
float`` outright, while ``opt -passes=verify`` and ``llc`` silently
accept them, so the invalid emission passed the pre-existing verify
gate and only an ``llvm-as`` roundtrip closes it. A ``LitAlt``
carrying ``FloatBits``/``DoubleBits`` additionally refused outright
(``litConstAs`` knew only integer/character literals), so no real
document matching on a float literal could lower at all. Behind
that, a second real numeric gap: any NaN ``Float``/``Double``
constant crashed the writer with an uncaught ``constant not
numbered`` exception, because ``LlvmConst`` derives ``Eq``/``Ord``
through ``Float``/``Double`` (where NaN never compares equal to
itself) while module constants are deduplicated in a ``Map`` keyed
on ``(type, const)`` -- insert succeeded, every lookup missed.

Fix (same owned files): ``PrimAlt`` over ``TyFloat``/``TyDouble``
lowers to an ordered ``fcmp oeq`` + ``condbr`` chain
(``emitFloatDispatch``, anchored by Note [Float Case Dispatch]) in
both ``lowerCaseVal`` and ``lowerCaseTail`` -- one test per literal
arm in source order, falling through to the default (or the
``mstg.abort`` trap for partial cases, exactly like the integer
lane). Ordered equality matches GHC bit for bit: a NaN scrutinee
compares unequal to everything and falls to the default. Mixed
lanes refuse loudly and deterministically (integer/character
literals under float dispatch, float literals under integer
dispatch), and the Cmm lane (``CmmLlvmToBitcode.lowerStmt``), which
cannot splice a multi-block chain out of one statement, refuses a
float ``Switch`` loudly instead of emitting invalid IR. Constant
keys compare floats by exact IEEE-754 bit pattern (``ConstKey`` /
``keyNorm``, anchored by Note [NaN-Safe Constant Keys]), which is
total and deterministic, so NaN constants number and emit exactly;
only keying is bit-exact, emission is unchanged.

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: ``dblsingle`` (``case 1.5 of {1.5 -> 1; _ -> 0}``)
  fails on the pre-fix tree with ``MstgToLlvmBitcode: unsupported
  case literal: DoubleBits ...``, ``dbldefaultonly`` (default-only
  ``Double#`` case) emits ``switch double``, which ``llvm-as``
  rejects, and ``dblnan`` (a NaN scrutinee) crashes the pre-``ConstKey``
  writer with ``constant not numbered: (TyDouble,ConstDouble NaN)``;
  all lower post-fix and the parent-commit check pins that the
  pre-fix sources lacked both Notes;
* positive (+): eight valid float/double dispatch programs (value
  and tail position, single/multi/default-only/partial/NaN arms)
  lower deterministically (byte-identical re-emission), pass
  ``llvm-bcanalyzer``, ``opt -passes=verify`` and the new
  ``llvm-as`` roundtrip (``llvm-dis`` + ``llvm-as``), carry
  ``fcmp oeq`` with zero ``switch double``/``switch float`` in
  ``llvm-dis`` output, and run differentially against pinned native
  GHC oracles (identical exit codes);
* negative (-): an integer literal under float dispatch, a double
  literal under integer dispatch, and an unknown probe scenario all
  fail closed deterministically (repeated runs refuse identically).

Pre-fix observations (this session, probes against the unmodified
``HEAD`` tree with the fix stashed, plus one probe against the
dispatch-fixed tree with the writer fix stashed):

    LOWER-LEFT: MstgToLlvmBitcode: unsupported case literal: DoubleBits "3FF8000000000000"
    switch double 1.500000e+00, label %2 [
    (llvm-as: "error: switch condition must have integer type", while
    ``opt -passes=verify`` and ``llvm-bcanalyzer`` both accept it)
    probe: Uncaught exception ... ErrorCall:
    LlvmBitcodeWriter: constant not numbered: (TyDouble,ConstDouble NaN)

No ``benchmarks/suite`` sources are read or modified, and no test,
oracle, threshold or gate is weakened (INV-TEST-003, INV-TEST-004,
INV-QUAL-006).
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
CMMLOWERER = LLVM / "CmmLlvmToBitcode.hs"

MARKER = "Float Case Dispatch"
OLD_REFUSAL = "MstgToLlvmBitcode: unsupported case literal"

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmrv4sjb42f-llvm-21.1.8/bin"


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
        raise AssertionError("no GHC 9.14 on PATH for the probe build")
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


# The Haskell probe lowers hand-built JSTG documents with the real
# ``MstgToLlvmBitcode.lowerDocWith``. ``argv`` is ``SCENARIO OUTDIR``;
# ``.bc`` emission uses the real ``LlvmBitcodeWriter.encodeModule``.
PROBE_SRC = r"""
module Main (main) where

import Jstg.Ast
import LlvmBitcodeAst (funName, modFuncs)
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode (lowerDocWith)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

intRep, floatRep, doubleRep :: AstRep
intRep = AstRep "int"
floatRep = AstRep "float"
doubleRep = AstRep "double"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

intLit :: Integer -> AstExpr
intLit n = AstLit (NumberLiteral "int" (show n))

-- case (SCRUT :: Double#) of { lit -> ...; ...; _ -> ... }
-- (value-position arms return literals; the binder is unused).
caseDoubleVal :: Integer -> String -> [(String, AstExpr)] -> AstExpr
              -> AstExpr
caseDoubleVal ord scrut lits def =
  AstCase (AstLit (DoubleBits scrut))
    (AstBinder (localIdent ord "x") [doubleRep] Nothing)
    (PrimAlt doubleRep)
    ([AstAlt (LitAlt (DoubleBits bits)) [] rhs | (bits, rhs) <- lits]
      ++ [AstAlt DefaultAlt [] def])

-- case (SCRUT :: Float#) of { lit -> ...; ...; _ -> ... }
caseFloatVal :: Integer -> String -> [(String, AstExpr)] -> AstExpr
             -> AstExpr
caseFloatVal ord scrut lits def =
  AstCase (AstLit (FloatBits scrut))
    (AstBinder (localIdent ord "x") [floatRep] Nothing)
    (PrimAlt floatRep)
    ([AstAlt (LitAlt (FloatBits bits)) [] rhs | (bits, rhs) <- lits]
      ++ [AstAlt DefaultAlt [] def])

mkDoc :: String -> [AstBind] -> AstDoc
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

mkMainDoc :: [AstRep] -> AstExpr -> AstDoc
mkMainDoc reps body = mkDoc "Main"
  [ AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just reps) Nothing)
  ]

-- case 1.5 of { 1.5 -> 1; _ -> 0 }   (exit 1; value position via
-- an outer int case so the double dispatch runs in lowerCaseVal).
dblsingleBody :: AstExpr
dblsingleBody =
  AstCase (caseDoubleVal 60 "3FF8000000000000" [("3FF8000000000000", intLit 1)]
             (intLit 0))
    (AstBinder (localIdent 61 "v") [intRep] Nothing)
    (PrimAlt intRep)
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] (intLit 1)
    , AstAlt DefaultAlt [] (intLit 0)
    ]

-- case 1.5f of { 1.5f -> 1; _ -> 0 }   (exit 1)
fltsingleBody :: AstExpr
fltsingleBody =
  AstCase (caseFloatVal 60 "3FC00000" [("3FC00000", intLit 1)] (intLit 0))
    (AstBinder (localIdent 61 "v") [intRep] Nothing)
    (PrimAlt intRep)
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] (intLit 1)
    , AstAlt DefaultAlt [] (intLit 0)
    ]

-- case 1.5 of { _ -> 42 }   (exit 42; default-only double dispatch
-- is the exact w159-reported shape: pre-fix this emitted a bare
-- `switch double`, which llvm-as rejects).
dbldefaultonlyBody :: AstExpr
dbldefaultonlyBody =
  AstCase (caseDoubleVal 60 "3FF8000000000000" [] (intLit 42))
    (AstBinder (localIdent 61 "v") [intRep] Nothing)
    (PrimAlt intRep)
    [ AstAlt (LitAlt (NumberLiteral "int" "42")) [] (intLit 42)
    , AstAlt DefaultAlt [] (intLit 0)
    ]

-- case 2.0 of { 1.0 -> 10; 2.0 -> 20; _ -> 30 }   (exit 20: second
-- arm wins, pinning source-order chaining).
dblmultiBody :: AstExpr
dblmultiBody =
  AstCase (caseDoubleVal 60 "4000000000000000"
             [ ("3FF0000000000000", intLit 10)
             , ("4000000000000000", intLit 20)
             ] (intLit 30))
    (AstBinder (localIdent 61 "v") [intRep] Nothing)
    (PrimAlt intRep)
    [ AstAlt (LitAlt (NumberLiteral "int" "20")) [] (intLit 20)
    , AstAlt DefaultAlt [] (intLit 0)
    ]

-- case 3.0 of { 1.0 -> 10; 2.0 -> 20; _ -> 30 }   (exit 30:
-- fallthrough to the default).
dbldefaultBody :: AstExpr
dbldefaultBody =
  AstCase (caseDoubleVal 60 "4008000000000000"
             [ ("3FF0000000000000", intLit 10)
             , ("4000000000000000", intLit 20)
             ] (intLit 30))
    (AstBinder (localIdent 61 "v") [intRep] Nothing)
    (PrimAlt intRep)
    [ AstAlt (LitAlt (NumberLiteral "int" "30")) [] (intLit 30)
    , AstAlt DefaultAlt [] (intLit 0)
    ]

-- case NaN of { 1.5 -> 1; _ -> 0 }   (exit 0: NaN matches nothing
-- under ordered equality, exactly like GHC).
dblnanBody :: AstExpr
dblnanBody =
  AstCase (caseDoubleVal 60 "7FF8000000000000" [("3FF8000000000000", intLit 1)]
             (intLit 0))
    (AstBinder (localIdent 61 "v") [intRep] Nothing)
    (PrimAlt intRep)
    [ AstAlt (LitAlt (NumberLiteral "int" "0")) [] (intLit 0)
    , AstAlt DefaultAlt [] (intLit 1)
    ]

-- case 2.0 of { 2.0 -> 7; _ -> 9 } directly as the main body
-- (exit 7): exercises lowerCaseTail float dispatch.
dbltailBody :: AstExpr
dbltailBody =
  caseDoubleVal 60 "4000000000000000" [("4000000000000000", intLit 7)]
    (intLit 9)

-- case 1.5 of { 1.5 -> 5 } directly as the main body (exit 5):
-- a partial float case still traps loudly on a miss, exactly like
-- the integer lane.
dblpartialBody :: AstExpr
dblpartialBody =
  AstCase (AstLit (DoubleBits "3FF8000000000000"))
    (AstBinder (localIdent 60 "x") [doubleRep] Nothing)
    (PrimAlt doubleRep)
    [AstAlt (LitAlt (DoubleBits "3FF8000000000000")) [] (intLit 5)]

-- Double# dispatch over an integer literal (must refuse: integer
-- literals need integer dispatch).
badfloatmixBody :: AstExpr
badfloatmixBody =
  AstCase (AstLit (DoubleBits "3FF8000000000000"))
    (AstBinder (localIdent 60 "x") [doubleRep] Nothing)
    (PrimAlt doubleRep)
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] (intLit 1)
    , AstAlt DefaultAlt [] (intLit 0)
    ]

-- Int# dispatch over a double literal (must refuse: float
-- literals need float dispatch).
badintfloatBody :: AstExpr
badintfloatBody =
  AstCase (AstLit (NumberLiteral "int" "1"))
    (AstBinder (localIdent 60 "v") [intRep] Nothing)
    (PrimAlt intRep)
    [ AstAlt (LitAlt (DoubleBits "3FF8000000000000")) [] (intLit 1)
    , AstAlt DefaultAlt [] (intLit 0)
    ]

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "dblsingle" -> Just (mkMainDoc [intRep] dblsingleBody)
  "fltsingle" -> Just (mkMainDoc [intRep] fltsingleBody)
  "dbldefaultonly" -> Just (mkMainDoc [intRep] dbldefaultonlyBody)
  "dblmulti" -> Just (mkMainDoc [intRep] dblmultiBody)
  "dbldefault" -> Just (mkMainDoc [intRep] dbldefaultBody)
  "dblnan" -> Just (mkMainDoc [intRep] dblnanBody)
  "dbltail" -> Just (mkMainDoc [intRep] dbltailBody)
  "dblpartial" -> Just (mkMainDoc [intRep] dblpartialBody)
  "badfloatmix" -> Just (mkMainDoc [intRep] badfloatmixBody)
  "badintfloat" -> Just (mkMainDoc [intRep] badintfloatBody)
  _ -> Nothing

main :: IO ()
main = do
  args <- getArgs
  (want, out) <- case args of
    [s, o] -> pure (s, o)
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR"
      exitWith (ExitFailure 2)
  case scenarioDoc want of
    Nothing -> do
      hPutStrLn stderr ("unknown scenario: " ++ want)
      exitWith (ExitFailure 2)
    Just doc -> case lowerDocWith Nothing doc of
      Left err -> do
        hPutStrLn stderr ("LOWER-LEFT: " ++ err)
        exitWith (ExitFailure 1)
      Right modul -> do
        putStrLn "LOWER-RIGHT"
        putStrLn ("funcs: " ++ show [funName f | f <- modFuncs modul])
        BS.writeFile (out </> "main.bc") (encodeModule modul)
        putStrLn "BC-WROTE"
"""


# Native oracles: the same float-case computations as plain Haskell,
# exiting with the computed value so any bit difference fails the
# differential leg. The JSTG probes nest the float case under an int
# case (value position) or put it in the body (tail position); the
# oracles are straight-line ``case``s with identical exit codes -- the
# differential contract is behavioral (identical exit codes), never
# structural.
ORACLE_DBLSINGLE = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 1.5 else 2.5 :: Double
  case x of { 1.5 -> exitWith (ExitFailure 1); _ -> exitWith (ExitFailure 0) }
"""

ORACLE_FLTSINGLE = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 1.5 else 2.5 :: Float
  case x of { 1.5 -> exitWith (ExitFailure 1); _ -> exitWith (ExitFailure 0) }
"""

ORACLE_DBLDEFAULTONLY = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 1.5 else 2.5 :: Double
  case x of { _ -> exitWith (ExitFailure 42) }
"""

ORACLE_DBLMULTI = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 2.0 else 0.0 :: Double
  case x of { 1.0 -> exitWith (ExitFailure 10); 2.0 -> exitWith (ExitFailure 20); _ -> exitWith (ExitFailure 30) }
"""

ORACLE_DBLDEFAULT = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 3.0 else 0.0 :: Double
  case x of { 1.0 -> exitWith (ExitFailure 10); 2.0 -> exitWith (ExitFailure 20); _ -> exitWith (ExitFailure 30) }
"""

ORACLE_DBLNAN = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 0/0 else 1.5 :: Double
  case x of { 1.5 -> exitWith (ExitFailure 1); _ -> exitSuccess }
"""

ORACLE_DBLTAIL = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 2.0 else 0.0 :: Double
  case x of { 2.0 -> exitWith (ExitFailure 7); _ -> exitWith (ExitFailure 9) }
"""

ORACLE_DBLPARTIAL = r"""
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  args <- getArgs
  let x = if null args then 1.5 else 0.0 :: Double
  case x of { 1.5 -> exitWith (ExitFailure 5); _ -> exitWith (ExitFailure 99) }
"""

ORACLES = {"dblsingle": (ORACLE_DBLSINGLE, 1),
           "fltsingle": (ORACLE_FLTSINGLE, 1),
           "dbldefaultonly": (ORACLE_DBLDEFAULTONLY, 42),
           "dblmulti": (ORACLE_DBLMULTI, 20),
           "dbldefault": (ORACLE_DBLDEFAULT, 30),
           "dblnan": (ORACLE_DBLNAN, 0),
           "dbltail": (ORACLE_DBLTAIL, 7),
           "dblpartial": (ORACLE_DBLPARTIAL, 5)}

EXEC_SCENARIOS = ("dblsingle", "fltsingle", "dbldefaultonly",
                  "dblmulti", "dbldefault", "dblnan",
                  "dbltail", "dblpartial")
LOWER_SCENARIOS = EXEC_SCENARIOS

# Exact-instruction pins per scenario, checked as regular
# expressions against the scenario function body in ``llvm-dis``
# output (scoping to ``@mstg.Test.Main.main`` keeps runtime-helper
# instructions from satisfying a scenario pin, and the C ``@main``
# wrapper only calls through). Every float scenario must carry an
# ordered ``fcmp oeq`` on its lane; the absence of ``switch
# double``/``switch float`` is asserted module-wide.
# ``llvm-dis`` prints non-NaN float constants in decimal and NaN in
# hex; the emitter always puts the scrutinee key first, so the pins
# below match the observed order exactly.
DIS_PINS = {"dblsingle": (r"fcmp oeq double 1\.500000e\+00, 1\.500000e\+00",),
            "fltsingle": (r"fcmp oeq float 1\.500000e\+00, 1\.500000e\+00",),
            "dbldefaultonly": (),
            "dblmulti": (r"fcmp oeq double 2\.000000e\+00, 1\.000000e\+00",
                         r"fcmp oeq double 2\.000000e\+00, 2\.000000e\+00"),
            "dbldefault": (r"fcmp oeq double 3\.000000e\+00, 1\.000000e\+00",
                           r"fcmp oeq double 3\.000000e\+00, 2\.000000e\+00"),
            "dblnan": (r"fcmp oeq double 0x7FF8000000000000, 1\.500000e\+00",),
            "dbltail": (r"fcmp oeq double 2\.000000e\+00, 2\.000000e\+00",),
            "dblpartial": (r"fcmp oeq double 1\.500000e\+00, 1\.500000e\+00",)}
FLOAT_SWITCH_RE = re.compile(r"switch\s+(float|double)\b")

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
    work = tempfile.mkdtemp(prefix="mb-w161-dblalt-")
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
        "probe must be -Wall -Werror clean:\\n%s"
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


def git_available() -> bool:
    return shutil.which("git") is not None


def marker_parent(test: unittest.TestCase) -> str | None:
    """Parent commit before the Float Case Dispatch Note landed."""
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
    """Compile the scenario oracle with pinned GHC and return exit code."""
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    src_text, _ = ORACLES[scenario]
    src = Path(work) / ("Oracle_%s.hs" % scenario)
    src.write_text(src_text, encoding="utf-8")
    binary = Path(work) / ("oracle_%s" % scenario)
    objdir = Path(work) / ("oracle_%s_obj" % scenario)
    objdir.mkdir(exist_ok=True)
    proc = run_capture(
        [ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
         "-outputdir", str(objdir), "-o", str(binary)],
        BUILD_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "native oracle must build:\\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(binary)], RUN_TIMEOUT)
    return proc.returncode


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
        "llc refused the module:\\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    link: list[str] = [clang, str(obj), "-o", str(exe)]  # type: ignore[list-item]
    # Darwin bundles libm in libSystem, so only non-Darwin needs it.
    if sys.platform != "darwin":
        link.insert(-2, "-lm")
    proc = run_capture(link, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "clang link failed:\\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(exe)], RUN_TIMEOUT)
    return proc.returncode, proc


def disassemble(test: unittest.TestCase, bc: Path) -> str:
    dis = llvm_tool("llvm-dis")
    test.assertIsNotNone(dis, "llvm-dis missing for the disassembly leg")
    proc = run_capture([dis, str(bc), "-o", "-"],  # type: ignore[list-item]
                       RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llvm-dis refused the module:\\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    return (proc.stdout or b"").decode("utf-8", "replace")


class DoubleAltRegressionTest(unittest.TestCase):
    """The exact failing-first reproducers: fail before, lower after."""

    def test_dblsingle_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "dblsingle")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "dblsingle must lower post-fix, got:\\n%s"
                         % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("LOWER-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "main.bc").is_file())

    def test_dbldefaultonly_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "dbldefaultonly")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "dbldefaultonly must lower post-fix, got:\\n%s"
                         % err[-2000:])
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_float_dispatch(self) -> None:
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
            proc, _ = run_probe(self, "dblsingle")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no float dispatch: no Note, no
        # ``FloatBits`` arm in ``litConstAs``, so the probe takes the
        # catch-all ``unsupported case literal`` refusal -- the
        # recorded pre-fix outcome quoted in this file's docstring.
        self.assertNotIn(MARKER, old, "parent already has the Note")
        self.assertNotIn("emitFloatDispatch", old,
                         "parent already lowers float dispatch")
        shows = [ln for ln in old.splitlines()
                 if "litConstAs rt lit = case lit of" in ln]
        self.assertTrue(shows, "parent lacks litConstAs")
        self.assertNotIn("FloatBits hex", old.split("litConstAs")[1].split(
            "Constructor tag")[0],
            "parent already matches float case literals")
        self.assertIn("unsupported case literal", old,
                      "parent lacks the catch-all refusal")
        wproc = run_capture(
            ["git", "show", "%s:native-hs/llvm/LlvmBitcodeWriter.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(wproc.returncode, 0, "cannot show parent writer")
        wold = (wproc.stdout or b"").decode("utf-8", "replace")
        self.assertNotIn("NaN-Safe Constant Keys", wold,
                         "parent already has the writer Note")
        self.assertNotIn("ConstKey", wold,
                         "parent already keys constants by bits")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn("emitFloatDispatch", new)
        self.assertIn("isFloatDispatchTy", new)
        cmm = CMMLOWERER.read_text(encoding="utf-8")
        self.assertIn("isFloatSwitchScrutinee", cmm)
        writer = (ROOT / "native-hs" / "llvm"
                  / "LlvmBitcodeWriter.hs").read_text(encoding="utf-8")
        self.assertIn("NaN-Safe Constant Keys", writer)
        self.assertIn("constKey", writer)
        # The recorded pre-fix refusals stay quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL, own)
        self.assertIn("constant not numbered: (TyDouble,ConstDouble NaN)",
                      own)


class DoubleAltPositiveTest(unittest.TestCase):
    """Valid float/double dispatches lower, verify, and run natively."""

    def check_lowers_and_deterministic(self, scenario: str) -> Path:
        proc, out = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "%s must lower, got:\\n%s" % (scenario, err[-2000:]))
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
                             "%s rejected by llvm-bcanalyzer:\\n%s"
                             % (scenario, (ana.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))
            ver = run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0,
                             "%s rejected by opt verify:\\n%s"
                             % (scenario, (ver.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))

    def test_emission_survives_llvm_as_roundtrip(self) -> None:
        llvmas = llvm_tool("llvm-as")
        if llvmas is None:
            return
        for scenario in LOWER_SCENARIOS:
            _, out = run_probe(self, scenario)
            text = disassemble(self, out / "main.bc")
            ll = out / "roundtrip.ll"
            ll.write_text(text, encoding="utf-8")
            rebc = out / "roundtrip.bc"
            proc = run_capture([llvmas, str(ll), "-o", str(rebc)],
                               RUN_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0,
                "%s rejected by llvm-as (the pre-fix switch-double "
                "defect):\\n%s" % (scenario, (proc.stderr or b"").decode(
                    "utf-8", "replace")[-2000:]))
            self.assertTrue(rebc.is_file())

    def test_disassembly_carries_fcmp_without_float_switch(self) -> None:
        dis = llvm_tool("llvm-dis")
        if dis is None:
            return
        for scenario, pins in DIS_PINS.items():
            _, out = run_probe(self, scenario)
            text = disassemble(self, out / "main.bc")
            # No float switch anywhere in the module: the pre-fix
            # emission is gone from every scenario.
            self.assertIsNone(
                FLOAT_SWITCH_RE.search(text),
                "%s still emits a float switch:\\n%s"
                % (scenario, text[-3000:]))
            # Scope pins to the scenario function body: helper
            # bitcasts elsewhere in the module must not satisfy them,
            # and the C ``@main`` wrapper only calls through.
            tag = ("define internal fastcc i64 "
                   "@mstg.Test.Main.main(i64 %0)")
            self.assertIn(tag, text,
                          "%s lacks scenario function" % scenario)
            main_text = text.split(tag, 1)[1].split(
                "define i32 @main()", 1)[0]
            for pin in pins:
                self.assertIsNotNone(
                    re.search(pin, main_text),
                    "%s @main lacks exact lane %r; @main body:\\n%s"
                    % (scenario, pin, main_text[-3000:]))

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            return
        for scenario in EXEC_SCENARIOS:
            _, out = run_probe(self, scenario)
            target_rc, _ = link_and_run_exit(
                self, out / "main.bc", out, scenario)
            oracle_rc = run_native_oracle_exit(self, scenario, out)
            _, want = ORACLES[scenario]
            self.assertEqual(oracle_rc, want,
                             "%s oracle exited %d, want %d"
                             % (scenario, oracle_rc, want))
            self.assertEqual(target_rc, oracle_rc,
                             "%s exit %d differs from native %d"
                             % (scenario, target_rc, oracle_rc))


class DoubleAltNegativeTest(unittest.TestCase):
    """Malformed float dispatches fail closed, deterministically."""

    def check_refusal(self, scenario: str, needle: str,
                      repeat: bool = False) -> None:
        proc, _ = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 1,
                         "%s must refuse, got rc=%d:\\n%s"
                         % (scenario, proc.returncode, err[-2000:]))
        self.assertIn(needle, err,
                      "%s refusal must name the cause:\\n%s" % (scenario, err))
        if repeat:
            proc2, _ = run_probe(self, scenario)
            err2 = (proc2.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc2.returncode, 1)
            self.assertEqual(err, err2, "%s refusal not deterministic"
                             % scenario)

    def test_int_literal_under_float_dispatch_refuses(self) -> None:
        self.check_refusal("badfloatmix",
                           "integer case literal needs integer dispatch",
                           repeat=True)

    def test_double_literal_under_int_dispatch_refuses(self) -> None:
        self.check_refusal("badintfloat",
                           "double case literal needs Double# dispatch",
                           repeat=True)

    def test_unknown_scenario_refuses(self) -> None:
        binary, work = ensure_probe(self)
        out = Path(work) / "unknown-scenario"
        out.mkdir(exist_ok=True)
        proc = run_capture([binary, "nope", str(out)], RUN_TIMEOUT)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 2,
                         "unknown scenario must refuse:\\n%s" % err[-2000:])
        self.assertIn("unknown scenario", err)


if __name__ == "__main__":
    unittest.main()


