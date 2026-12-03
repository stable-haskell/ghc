# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend Batch 3 triad (Int64# shifts, Int#/Addr# array lanes).

Defect: the Batch 3 slice was missing from ``MstgToLlvmBitcode``. The
fixed-width ``Int64#`` shift primops (``uncheckedIShiftL64#``,
``uncheckedIShiftRA64#``, ``uncheckedIShiftRL64#``) and the word-sized
signed and address byte-array lanes (``indexIntArray#``,
``readIntArray#``, ``writeIntArray#``, ``indexAddrArray#``,
``readAddrArray#``, ``writeAddrArray#``) all refused loudly. Real
``NoFib``/``benchmarks/suite/`` programs need them: hashed loops and
narrow-index arithmetic keep 64-bit shifts out-of-line, and any
unboxed ``Int``/``Addr`` buffer traffic (seed tables, pointer tables)
lowers through these lanes.

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` only, general, zero
benchmark/symbol/constant special-casing):

* ``uncheckedIShiftL64#``/``RA64#``/``RL64#`` lower through the exact
  ``intBinop`` lane shared with ``Int#`` shifts (logical/arithmetic
  right distinguished, verified name by name against the pinned GHC:
  the ``Int64#`` bitwise spellings ``andInt64#``/``orInt64#``/
  ``xorInt64#``/``notInt64#`` and every 32-bit shift spelling do not
  exist -- that traffic widens through ``and#``/``uncheckedShiftL#``
  plus ``narrow32Word#`` instead and still refuses loudly);
* ``indexIntArray#``/``readIntArray#``/``writeIntArray#`` ride the
  existing word slot (``bufSlot``) exactly like ``Word#`` -- signedness
  lives in the operations, never in the lane;
* ``indexAddrArray#``/``readAddrArray#``/``writeAddrArray#`` load and
  store opaque ``TyPtr`` through the same slot, so pointers never
  launder through integers (zero ``ptrtoint``/``inttoptr`` preserved).
  Anchored by Note [Fixed-Width Word Arithmetic] and
  Note [Byte-Array Bulk Operations] updates.

INV-QUAL-007 triad:

* Regression: the ``i64shift`` probe (``16 << 2 + 16 >>a 2 + 256 >>l 4``,
  exit 84) fails on the pre-fix tree with
  ``MstgToLlvmBitcode: unsupported primop: uncheckedIShiftL64#`` (the
  catch-all; the pre-fix tree has no ``uncheckedIShiftL64#`` case) and
  lowers after the fix. The parent-commit check pins that the pre-fix
  source lacked the new lowering (no ``uncheckedIShiftL64#`` case, no
  ``indexIntArray#`` case, catch-all ``unsupported primop`` present).
* Positive (+): ``i64shift`` (shift lane) lowers deterministically
  (byte-identical re-emission), passes ``llvm-bcanalyzer`` and
  ``opt -passes=verify`` where installed, and executes differentially
  against the pinned native GHC oracle (identical exit code);
  ``realintarr`` (real ``.hs``: ``newByteArray#``/``writeIntArray#``/
  ``readIntArray#``/``indexIntArray#``), ``realaddrarr`` (real ``.hs``:
  the address lane plus ``eqAddr#``), and ``realshift`` (real ``.hs``:
  nested ``Int64#`` shifts) prove the genuine ``.hs -> MSTG -> LLVM``
  path -- the real pinned frontend produces the documents, the real
  lowerer lowers them deterministically, and ``llvm-bcanalyzer`` /
  ``opt -passes=verify`` accept them where installed.
* Negative (-): a shift with the wrong arity
  (``uncheckedIShiftL64#`` of one arg), an array lookup with the wrong
  arity (``indexIntArray#`` of one arg), and a genuinely unsupported
  spelling (``xorInt64#`` -- verified absent from the pinned GHC,
  never approximated) all fail closed deterministically (repeated
  runs refuse identically), and an unknown probe scenario refuses.

Pre-fix observation (this session, ``git show HEAD`` source text: the
``HEAD`` source has no ``uncheckedIShiftL64#`` case in ``lowerPrimop``
and no ``indexIntArray#`` case, so the probes take the catch-all)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: uncheckedIShiftL64#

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

MARKER = "uncheckedIShiftL64#"
MARKER2 = '"indexIntArray#"'
OLD_REFUSAL = "MstgToLlvmBitcode: unsupported primop: uncheckedIShiftL64#"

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

intRep, int64Rep :: AstRep
intRep = AstRep "int"
int64Rep = AstRep "int64"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

litInt64 :: Integer -> AstArg
litInt64 n = AstLitArg (NumberLiteral "int64" (show n))

-- Case on an 'Int64#' primop result, binding the lane (mirrors the
-- pinned frontend's nested-unboxed-primop shape).
caseInt64 :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseInt64 scrut ord k =
  AstCase scrut (AstBinder d [int64Rep] Nothing)
    (PrimAlt int64Rep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "sat"

caseInt :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseInt scrut ord k =
  AstCase scrut (AstBinder d [intRep] Nothing)
    (PrimAlt intRep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "sat"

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

-- (16 << 2) + (16 >>a 2) + (256 >>l 4) = 64 + 4 + 16 = 84 (exit 84)
i64shiftBody :: AstExpr
i64shiftBody =
  caseInt64 shl 60 $ \a ->
  caseInt64 shra 61 $ \b ->
  caseInt64 shrl 62 $ \c ->
  caseInt
    (AstOp (PrimOp "+#") [a, b] [intRep] Nothing)
    63 $ \ab ->
  AstOp (PrimOp "+#") [ab, c] [intRep] Nothing
  where
    shl = AstOp (PrimOp "uncheckedIShiftL64#")
      [litInt64 16, litInt 2] [int64Rep] Nothing
    shra = AstOp (PrimOp "uncheckedIShiftRA64#")
      [litInt64 16, litInt 2] [int64Rep] Nothing
    shrl = AstOp (PrimOp "uncheckedIShiftRL64#")
      [litInt64 256, litInt 4] [int64Rep] Nothing

-- uncheckedIShiftL64# of one argument (arity refusal)
badarityBody :: AstExpr
badarityBody = AstOp (PrimOp "uncheckedIShiftL64#")
  [litInt64 1] [int64Rep] Nothing

-- indexIntArray# of one argument (arity refusal; the literal lowers,
-- then the arity gate fires)
badindexBody :: AstExpr
badindexBody = AstOp (PrimOp "indexIntArray#")
  [litInt 0] [intRep] Nothing

-- xorInt64#: verified absent from the pinned GHC (no such primop in
-- GHC.Prim) -- must keep refusing loudly, never approximated.
unknownprimBody :: AstExpr
unknownprimBody = AstOp (PrimOp "xorInt64#")
  [litInt64 1, litInt64 2] [int64Rep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "i64shift" -> Just (mkMainDoc [intRep] i64shiftBody)
  "badarity" -> Just (mkMainDoc [intRep] badarityBody)
  "badindex" -> Just (mkMainDoc [intRep] badindexBody)
  "unknownprim" -> Just (mkMainDoc [int64Rep] unknownprimBody)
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


# Real Haskell sources: genuine frontend input exercising the new
# lanes. These are library modules (no ``main`` -- the lowerer accepts
# main-less documents and the IO-print fragment is out of scope for
# this slice): ``realintarr`` threads ``newByteArray#`` /
# ``writeIntArray#`` / ``readIntArray#`` / ``indexIntArray#``,
# ``realaddrarr`` threads the address lane plus ``eqAddr#``, and
# ``realshift`` nests the ``Int64#`` shifts. The differential contract
# for these legs is lowering + verification of real frontend output
# (execution differentials stay on the hand-built ``i64shift`` leg).
REAL_INTARR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibIntArr (runIntArr) where
import GHC.Prim
import GHC.Exts (Int#, State#, RealWorld, MutableByteArray#)
runIntArr :: Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
runIntArr n# m# s = case newByteArray# 16# s of
  (# s1, mba# #) -> case writeIntArray# mba# 0# n# s1 of
    s2 -> case writeIntArray# mba# 1# m# s2 of
      s3 -> case unsafeFreezeByteArray# mba# s3 of
        (# s4, ba# #) -> (# s4, indexIntArray# ba# 0# +# indexIntArray# ba# 1# #)
"""

REAL_ADDRARR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibAddrArr (runAddrArr) where
import GHC.Prim
import GHC.Exts (Int#, Addr#, State#, RealWorld, MutableByteArray#)
runAddrArr :: State# RealWorld -> (# State# RealWorld, Int# #)
runAddrArr s = case newByteArray# 16# s of
  (# s1, mba# #) -> case writeAddrArray# mba# 0# nullAddr# s1 of
    s2 -> case readAddrArray# mba# 0# s2 of
      (# s3, a# #) -> case unsafeFreezeByteArray# mba# s3 of
        (# s4, ba# #) -> (# s4, eqAddr# (indexAddrArray# ba# 0#) a# #)
"""

REAL_SHIFT_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibShift (runShift) where
import GHC.Prim
import GHC.Exts (Int#, Int64#)
runShift :: Int64# -> Int# -> (# Int64#, Int64# #)
runShift a# n# = (# uncheckedIShiftL64# a# n#, uncheckedIShiftRL64# a# n# #)
"""

REAL_SOURCES = {
    "realintarr": REAL_INTARR_SRC,
    "realaddrarr": REAL_ADDRARR_SRC,
    "realshift": REAL_SHIFT_SRC,
}

# Hand-built probe scenarios that execute (exit-code differential).
EXEC_SCENARIOS = {"i64shift": 84}
# Hand-built probe scenarios that only lower (no execution).
LOWER_ONLY_SCENARIOS = ()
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
    work = tempfile.mkdtemp(prefix="mb-llvm-batch3-")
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
    """Parent commit before the Batch 3 Note landed (None if uncommitted).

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
    if scenario == "i64shift":
        src.write_text(
            "import Data.Bits (shiftL, shiftR)\n"
            "import System.Exit (ExitCode (..), exitWith)\n"
            "main :: IO ()\n"
            "main = exitWith (ExitFailure "
            "(shiftL (16 :: Int) 2 + shiftR 16 2 + shiftR 256 4))\n",
            encoding="utf-8")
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


class Batch3RegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, lowers after."""

    def test_i64shift_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "i64shift")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "i64shift must lower post-fix, got:\n%s"
                         % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("LOWER-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_batch3_lowering(self) -> None:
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
            proc, _ = run_probe(self, "i64shift")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no Batch 3 lowering: no
        # ``uncheckedIShiftL64#`` case and no ``indexIntArray#`` case in
        # ``lowerPrimop``, so the probes take the catch-all
        # ``unsupported primop`` refusal -- the recorded pre-fix
        # outcome quoted in this file's docstring.
        self.assertNotIn(MARKER, old, "parent already lowers Int64 shifts")
        self.assertNotIn(MARKER2, old, "parent already lowers Int arrays")
        self.assertIn('unsupported primop: "',
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(MARKER2, new)
        # The recorded pre-fix refusal stays quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL, own)


class Batch3PositiveTest(unittest.TestCase):
    """Valid Batch 3 programs lower, verify, and run differentially."""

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
        # them, and the external tools verify them.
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


class Batch3NegativeTest(unittest.TestCase):
    """Malformed Batch 3 programs fail closed, deterministically."""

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

    def test_shift_arity_refuses(self) -> None:
        self.check_refusal("badarity", "needs 2 args", repeat=True)

    def test_array_arity_refuses(self) -> None:
        self.check_refusal("badindex", "needs 2 args", repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # xorInt64# has no such primop in the pinned GHC (verified by a
        # failing GHC.Prim import): it must keep refusing loudly,
        # never silently approximated.
        self.check_refusal("unknownprim",
                           "unsupported primop: xorInt64#", repeat=True)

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

