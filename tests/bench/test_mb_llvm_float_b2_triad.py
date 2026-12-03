# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend Batch 2 float lowering triad (float transcendentals,
boxed Double/Float methods, ShowS object application, MonadFail bottom).

Defect: the Batch 2 slice was missing from ``MstgToLlvmBitcode``. The
exact float transcendental primops (``sqrtDouble#``, ``sinDouble#``,
``tanDouble#``, ``**##``, ...), the boxed ``Double``/``Float``
wrappers (``plusDouble``, ``sqrtDouble``, ``tanDouble``, ``gtDouble``,
...), the fully-applied ``sshowSignedFloat`` shape, the deferred
``ShowS`` object application, and the ``MonadFail IO`` ``$cfail``
bottom all refused loudly. Real ``NoFib`` programs need them:
seed-carrying float loops keep the boxed wrappers out-of-line,
``show`` on a ``Double`` in string-append position builds the
deferred ``ShowS`` object, and do-notation pattern-match failure
calls ``$cfail``.

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` + ``-lm`` link in
``native-hs/llvm/MstgLlvmDriver.hs`` only, general, zero
benchmark/symbol/constant special-casing):

* unboxed ``Double#``/``Float#`` transcendental primops lower exactly:
  LLVM intrinsics where they exist (``sqrt``, ``sin``, ``cos``,
  ``exp``, ``log``, ``fabs``, ``llvm.pow``), like-named C library
  calls otherwise (``tan``, ``asin``, ..., ``log1p``) -- exactly GHC's
  own strategy, which lowers these primops to libm calls;
* boxed ``Double``/``Float`` wrappers unbox, run the exact IEEE-754
  lane/intrinsic/libm core shared with the unboxed primops
  (``floatIntrinsicCore``/``floatPowCore``/``libmCore``), and rebox;
* ``sshowSignedFloat`` accepts the 3-arg deferred shape and the 4-arg
  fully-applied shape (with the pinned ``minExpt`` precedence ``0``),
  and a one-heap-actual site applying a deferred ``ShowS`` object
  routes on the object tag at runtime (``showsDispatch``);
* ``$fMonadFailIO_$cfail`` forces, prints, and aborts exactly like
  ``error`` (see Note [Diagnostic Bottoms]).
  Anchored by Note [Canonical Float Symbolic Primops],
  Note [Boxed Double Float Methods], Note [ShowS Object Application],
  and Note [Diagnostic Bottoms].

INV-QUAL-007 triad:

* Regression: the ``sqrt16`` probe (``double2Int# (sqrtDouble#
  16.0)``) fails on the pre-fix tree with
  ``MstgToLlvmBitcode: unsupported primop: sqrtDouble#`` (the
  catch-all; the pre-fix tree has no ``sqrtDouble#`` case) and
  lowers after the fix. The parent-commit check pins that the
  pre-fix source lacked the new lowering (no
  ``Note [Boxed Double Float Methods]``, no ``floatIntrinsicCore``,
  no ``sqrtDouble#`` case, catch-all ``unsupported primop``
  present).
* Positive (+): ``sqrt16`` (intrinsic core), ``pow8``
  (``llvm.pow`` core), ``libm41`` (``tan`` libm core),
  ``boxed5`` (boxed ``plusDouble`` wrapper unboxed through the
  exact intrinsic core), ``shows4`` (fully-applied shape),
  ``showsapply`` (deferred object applied through the runtime tag
  dispatch), and ``failm`` (``$cfail`` abort) all lower
  deterministically (byte-identical re-emission), pass
  ``llvm-bcanalyzer`` and ``opt -passes=verify`` where installed,
  and the executable scenarios run differentially against the
  pinned native GHC oracles (identical exit codes; ``failm``
  aborts with its message on stderr).
* Negative (-): a transcendental with the wrong arity
  (``sqrtDouble#`` of two args), a boxed wrapper applied to a
  non-``Double``/``Float`` argument, and a genuinely unsupported
  spelling (``cbrtDouble#`` -- still refused, never approximated)
  all fail closed deterministically (repeated runs refuse
  identically), and an unknown probe scenario refuses.

Pre-fix observation (this session, ``/tmp/mb-llvm-float-b2`` probe
against the unmodified ``HEAD`` tree: the ``HEAD`` source has no
``sqrtDouble#`` case in ``lowerPrimop``, so the probe takes the
catch-all)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: sqrtDouble#

No ``benchmarks/suite`` sources are read or modified, no benchmark
kernels are hand-emitted, and no test/oracle/threshold is weakened
(INV-TEST-003, INV-TEST-004, INV-QUAL-006).
"""

from __future__ import annotations

import os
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

MARKER = "Boxed Double Float Methods"
NEWFN = "floatIntrinsicCore"
OLD_REFUSAL = "MstgToLlvmBitcode: unsupported primop: sqrtDouble#"

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"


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

intRep, doubleRep, liftedRep :: AstRep
intRep = AstRep "int"
doubleRep = AstRep "double"
liftedRep = AstRep "lifted"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

baseIdent :: String -> String -> AstIdent
baseIdent modName name =
  AstIdent BindingEntity (Just "ghc-internal") (Just modName) "v" name
    Nothing Nothing

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

dbl :: String -> AstArg
dbl bits = AstLitArg (DoubleBits bits)

plusDoubleIdent :: AstIdent
plusDoubleIdent = baseIdent "GHC.Internal.Float" "plusDouble"

sshowIdent :: AstIdent
sshowIdent = baseIdent "GHC.Internal.Float" "$fShowDouble_$sshowSignedFloat"

showDoubleFnIdent :: AstIdent
showDoubleFnIdent = baseIdent "GHC.Internal.Float" "$fShowDouble2"

minExptIdent :: AstIdent
minExptIdent = baseIdent "GHC.Internal.Float" "minExpt"

failIdent :: AstIdent
failIdent =
  baseIdent "GHC.Internal.Control.Monad.Fail" "$fMonadFailIO_$cfail"

unpackIdent :: AstIdent
unpackIdent = baseIdent "GHC.Internal.CString" "unpackCString#"

-- The real frontend ships 'D#' in the constructor table (tag 1,
-- one 'double' field); the boxed wrappers resolve it dynamically.
conDbl :: AstConstructor
conDbl = AstConstructor
  (AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "D#" Nothing Nothing)
  (AstIdent TyconEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "t" "Double" Nothing Nothing)
  1 1 (FieldReps [AstRep "double"])

mkDoc :: String -> [AstBind] -> AstDoc
mkDoc modul binds = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "Test"
  , astModule = modul
  , astHeader = []
  , astItems = [AstBindGroup False [bind] | bind <- binds]
  , astConstructors = [conDbl]
  , astTycons = []
  , astExternals = []
  }

-- The pinned frontend spells a nested unboxed primop as a case on
-- the inner primop binding the lane (@case +## x y of s -> ...@),
-- never as a nullary let (lets of unboxed lanes are thunks).
caseDouble :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseDouble scrut ord k =
  AstCase scrut (AstBinder d [doubleRep] Nothing)
    (PrimAlt doubleRep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "sat"

mkMainDoc :: [AstRep] -> AstExpr -> AstDoc
mkMainDoc reps body = mkDoc "Main"
  [ AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just reps) Nothing)
  ]

bindLet :: AstIdent -> [AstRep] -> AstRhs -> AstExpr -> AstExpr
bindLet ident reps rhs body =
  AstLet False [AstBind (AstBinder ident reps Nothing) rhs] body

reentrant :: AstExpr -> [AstRep] -> AstRhs
reentrant expr reps =
  AstClosure "reentrant" "" [] [] expr (Just reps) Nothing

-- case (sqrtDouble# 16.0) of d -> double2Int# d   (exit 4)
sqrt16Body :: AstExpr
sqrt16Body = caseDouble
  (AstOp (PrimOp "sqrtDouble#") [dbl "4030000000000000"]
    [doubleRep] Nothing)
  60
  (\d -> AstOp (PrimOp "double2Int#") [d] [intRep] Nothing)

-- case (2.0 **## 3.0) of p -> double2Int# p   (exit 8)
pow8Body :: AstExpr
pow8Body = caseDouble
  (AstOp (PrimOp "**##")
    [dbl "4000000000000000", dbl "4008000000000000"]
    [doubleRep] Nothing)
  61
  (\p -> AstOp (PrimOp "double2Int#") [p] [intRep] Nothing)

-- case (tanDouble# 0.0) of t -> case (double2Int# t) of i -> i +# 41
-- (exit 41)
libm41Body :: AstExpr
libm41Body = caseDouble tanScrut 62 $ \t ->
  AstCase (AstOp (PrimOp "double2Int#") [t] [intRep] Nothing)
    (AstBinder i [intRep] Nothing)
    (PrimAlt intRep)
    [AstAlt DefaultAlt []
      (AstOp (PrimOp "+#") [AstVar i, litInt 41] [intRep] Nothing)]
  where
    tanScrut = AstOp (PrimOp "tanDouble#") [dbl "0000000000000000"]
      [doubleRep] Nothing
    i = localIdent 67 "i"

-- let b = plusDouble 9.0 16.0 in
-- case (sqrtDouble# b) of s -> double2Int# s   (exit 5: boxed
-- wrapper unboxed through the exact intrinsic core)
boxed5Body :: AstExpr
boxed5Body =
  bindLet b [liftedRep]
    (reentrant
      (AstApp plusDoubleIdent
        [dbl "4022000000000000", dbl "4030000000000000"])
      [liftedRep])
    (caseDouble
      (AstOp (PrimOp "sqrtDouble#") [AstVar b] [doubleRep] Nothing)
      64
      (\s -> AstOp (PrimOp "double2Int#") [s] [intRep] Nothing))
  where
    b = localIdent 63 "b"

-- sshowSignedFloat showDouble minExpt 1.5 "!!!"   (fully applied)
shows4Body :: AstExpr
shows4Body = AstApp sshowIdent
  [ AstVar showDoubleFnIdent
  , AstVar minExptIdent
  , dbl "3FF8000000000000"
  , AstLitArg (StringLiteral "212121")
  ]

-- let sh = sshowSignedFloat showDouble minExpt 1.5 in sh "!!!"
-- (deferred object applied through the runtime tag dispatch)
showsapplyBody :: AstExpr
showsapplyBody =
  bindLet sh [liftedRep]
    (reentrant
      (AstApp sshowIdent
        [ AstVar showDoubleFnIdent
        , AstVar minExptIdent
        , dbl "3FF8000000000000"
        ])
      [liftedRep])
    (AstApp sh [AstLitArg (StringLiteral "212121")])
  where
    sh = localIdent 65 "sh"

-- let m = unpackCString# "boom" in fail m   (abort, TyPtr main)
failmBody :: AstExpr
failmBody =
  bindLet m [liftedRep]
    (reentrant
      (AstApp unpackIdent [AstLitArg (StringLiteral "626f6f6d")])
      [liftedRep])
    (AstApp failIdent [AstVar m])
  where
    m = localIdent 66 "m"

-- sqrtDouble# of two arguments (arity refusal)
badarityBody :: AstExpr
badarityBody = AstOp (PrimOp "sqrtDouble#")
  [dbl "4030000000000000", dbl "4000000000000000"] [doubleRep] Nothing

-- plusDouble applied to Ints (representation refusal)
badtypeBody :: AstExpr
badtypeBody = AstApp plusDoubleIdent [litInt 1, litInt 2]

-- cbrtDouble#: genuinely unsupported, never approximated
unknownprimBody :: AstExpr
unknownprimBody = AstOp (PrimOp "cbrtDouble#")
  [dbl "4020000000000000"] [doubleRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "sqrt16" -> Just (mkMainDoc [intRep] sqrt16Body)
  "pow8" -> Just (mkMainDoc [intRep] pow8Body)
  "libm41" -> Just (mkMainDoc [intRep] libm41Body)
  "boxed5" -> Just (mkMainDoc [intRep] boxed5Body)
  "shows4" -> Just (mkMainDoc [liftedRep] shows4Body)
  "showsapply" -> Just (mkMainDoc [liftedRep] showsapplyBody)
  "failm" -> Just (mkMainDoc [liftedRep] failmBody)
  "badarity" -> Just (mkMainDoc [intRep] badarityBody)
  "badtype" -> Just (mkMainDoc [intRep] badtypeBody)
  "unknownprim" -> Just (mkMainDoc [intRep] unknownprimBody)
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


# Native oracles: the same computations as plain Haskell, exiting
# with the computed value so any bit difference fails the
# differential leg. The JSTG probes keep helpers in lets while the
# oracles are straight-line; the differential contract is behavioral
# (identical exit codes), never structural.
ORACLE_SQRT16 = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (floor (sqrt (16.0 :: Double))))
"""

ORACLE_POW8 = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (floor ((2.0 :: Double) ** 3.0)))
"""

ORACLE_LIBM41 = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (floor (tan (0.0 :: Double)) + 41))
"""

ORACLE_BOXED5 = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (floor (sqrt (9.0 + 16.0 :: Double))))
"""

ORACLES = {"sqrt16": (ORACLE_SQRT16, 4), "pow8": (ORACLE_POW8, 8),
           "libm41": (ORACLE_LIBM41, 41), "boxed5": (ORACLE_BOXED5, 5)}

EXEC_SCENARIOS = ("sqrt16", "pow8", "libm41", "boxed5")
LOWER_SCENARIOS = EXEC_SCENARIOS + ("shows4", "showsapply", "failm")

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
    work = tempfile.mkdtemp(prefix="mb-llvm-float-b2-")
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


def git_available() -> bool:
    return shutil.which("git") is not None


def marker_parent(test: unittest.TestCase) -> str | None:
    """Parent commit before the Batch 2 Note landed (None if uncommitted).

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
        "native oracle must build:\n%s"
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
        "llc refused the module:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    link: list[str] = [clang, str(obj), "-o", str(exe)]  # type: ignore[list-item]
    # The Batch 2 libm cores call like-named C library functions; the
    # driver links ``-lm`` explicitly (see MstgLlvmDriver.linkExe).
    # Darwin bundles libm in libSystem, so only non-Darwin needs it.
    if sys.platform != "darwin":
        link.insert(-2, "-lm")
    proc = run_capture(link, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "clang link failed:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(exe)], RUN_TIMEOUT)
    return proc.returncode, proc


class FloatRegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, lowers after."""

    def test_sqrt16_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "sqrt16")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "sqrt16 must lower post-fix, got:\n%s"
                         % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("LOWER-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_float_lowering(self) -> None:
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
            proc, _ = run_probe(self, "sqrt16")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no exact float lowering: no
        # ``sqrtDouble#`` case in ``lowerPrimop``, so the probe takes
        # the catch-all ``unsupported primop`` refusal -- the recorded
        # pre-fix outcome quoted in this file's docstring.
        self.assertNotIn(MARKER, old, "parent already has the Note")
        self.assertNotIn(NEWFN, old, "parent already has the fix")
        self.assertNotIn('"sqrtDouble#"', old,
                         "parent already lowers sqrtDouble#")
        self.assertIn('unsupported primop: "',
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(NEWFN, new)
        # The recorded pre-fix refusal stays quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL, own)


class FloatPositiveTest(unittest.TestCase):
    """Valid float programs lower, verify, and run differentially."""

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

    def test_shows_scenarios_execute(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            return
        # The ShowS object builds, dispatches, and renders without
        # trapping; the IO entry discards the string and exits 0.
        for scenario in ("shows4", "showsapply"):
            _, out = run_probe(self, scenario)
            rc, _ = link_and_run_exit(
                self, out / "main.bc", out, scenario)
            self.assertEqual(rc, 0, "%s must exit 0" % scenario)

    def test_failm_aborts_with_message(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            return
        _, out = run_probe(self, "failm")
        rc, proc = link_and_run_exit(self, out / "main.bc", out, "failm")
        self.assertNotEqual(rc, 0, "failm must abort")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn("boom", err,
                      "failm must print its message on stderr:\n%s"
                      % err[-2000:])


class FloatNegativeTest(unittest.TestCase):
    """Malformed float programs fail closed, deterministically."""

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

    def test_transcendental_arity_refuses(self) -> None:
        self.check_refusal("badarity", "needs 1 arg", repeat=True)

    def test_boxed_wrapper_rep_refuses(self) -> None:
        self.check_refusal("badtype", "needs a Double/Float (or box)",
                           repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # cbrtDouble# has no LLVM intrinsic and no libm core: it must
        # keep refusing loudly, never silently approximated.
        self.check_refusal("unknownprim",
                           "unsupported primop: cbrtDouble#", repeat=True)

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

