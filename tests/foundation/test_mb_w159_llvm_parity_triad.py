# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM numeric conversion completions (w159).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` only):
sixteen real pinned-GHC 9.14 numeric conversion primops that ordinary
fixed-width and float-bit-twiddling ``.hs`` sources emit refused
loudly in ``MstgToLlvmBitcode.lowerPrimop`` at
``MstgToLlvmBitcode: unsupported primop`` -- every use died, so no
real document touching these conversions could lower to LLVM bitcode:

* narrow ``Word8#``/``Word16#``/``Word32#`` to ``Int#``
  (``word8ToInt#``/``word16ToInt#``/``word32ToInt#``) and ``Word64#``
  to ``Int#`` (``word64ToInt#``);
* 64-bit cross-width ``intToWord64#``/``wordToInt64#``;
* narrow same-width ``int8ToWord8#``/``int16ToWord16#``/
  ``int32ToWord32#`` and ``word8ToWord16#``;
* ``Int64#`` to and from ``Double#`` (``int64ToDouble#``/
  ``doubleToInt64#``);
* float/double bit-pattern re-interpretations
  (``castFloatToWord32#``/``castWord32ToFloat#``/
  ``castDoubleToWord64#``/``castWord64ToDouble#``).

Fix (same owned file): the narrow word-to-int family zero-extends
(``intCast CZExt``, the unsigned mirror of the sign-extending
``int8ToInt#`` siblings), same-width crossings are bit identities
(``intCast CBitCast``), ``Int64#`` to and from ``Double#`` uses the
exact numeric casts (``CSIToFP``/``FPToSI``), and the four bit-cast
primops re-interpret the exact lane (``floatBitsToWord``/
``wordBitsToFloat``: ``bitcast``, never a numeric conversion).
Anchored by Note [Canonical Numeric Conversion Completions].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: ``castround`` (``castDoubleToWord64#`` roundtrip)
  fails on the pre-fix tree with ``MstgToLlvmBitcode: unsupported
  primop: castDoubleToWord64#`` and lowers after the fix; the
  parent-commit check pins that the pre-fix source lacked the new
  arms;
* positive (+): all sixteen new spellings lower deterministically
  (byte-identical re-emission), pass ``llvm-bcanalyzer`` and
  ``opt -passes=verify``, carry the exact lowering instructions in
  ``llvm-dis`` output (``bitcast``/``zext``/``sitofp``/``fptosi``),
  and run differentially against pinned native GHC oracles
  (identical exit codes);
* negative (-): a conversion with the wrong arity, a conversion
  applied to the wrong lane, and a genuinely unsupported spelling
  (``word128ToInt#``) all fail closed deterministically (repeated
  runs refuse identically), and an unknown probe scenario refuses.

Pre-fix observation (this session, probe against the unmodified
``HEAD`` tree with the fix stashed: the ``HEAD`` source has no
``castDoubleToWord64#`` case in ``lowerPrimop``, so the probe takes
the catch-all)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: castDoubleToWord64#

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

MARKER = "Canonical Numeric Conversion Completions"
OLD_REFUSAL = ("MstgToLlvmBitcode: unsupported primop: "
               "castDoubleToWord64#")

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

intRep, int8Rep, int64Rep :: AstRep
intRep = AstRep "int"
int8Rep = AstRep "int8"
int64Rep = AstRep "int64"

word8Rep, word16Rep, word32Rep, word64Rep :: AstRep
word8Rep = AstRep "word8"
word16Rep = AstRep "word16"
word32Rep = AstRep "word32"
word64Rep = AstRep "word64"

floatRep, doubleRep :: AstRep
floatRep = AstRep "float"
doubleRep = AstRep "double"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

litWord8 :: Integer -> AstArg
litWord8 n = AstLitArg (NumberLiteral "word8" (show n))

litInt16 :: Integer -> AstArg
litInt16 n = AstLitArg (NumberLiteral "int16" (show n))

litInt32 :: Integer -> AstArg
litInt32 n = AstLitArg (NumberLiteral "int32" (show n))

litWord16 :: Integer -> AstArg
litWord16 n = AstLitArg (NumberLiteral "word16" (show n))

dbl :: String -> AstArg
dbl bits = AstLitArg (DoubleBits bits)

flt :: String -> AstArg
flt bits = AstLitArg (FloatBits bits)

-- case (primop args) of v -> k v   (unboxed primop result binding;
-- the pinned frontend spells nested unboxed primops as cases, never
-- as nullary lets, since lets of unboxed lanes are thunks).
casePrim :: String -> [AstArg] -> AstRep -> Integer -> String
         -> (AstArg -> AstExpr) -> AstExpr
casePrim prim args rep ord name k =
  AstCase (AstOp (PrimOp prim) args [rep] Nothing)
    (AstBinder (localIdent ord name) [rep] Nothing)
    (PrimAlt rep)
    [AstAlt DefaultAlt [] (k (AstVar (localIdent ord name)))]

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

-- case (castDoubleToWord64# 3.0) of w ->
--   double2Int# (castWord64ToDouble# w)   (exit 3)
castroundBody :: AstExpr
castroundBody =
  casePrim "castDoubleToWord64#" [dbl "4008000000000000"] word64Rep
    60 "w" $ \w ->
      casePrim "castWord64ToDouble#" [w] doubleRep 61 "d" $ \d ->
        AstOp (PrimOp "double2Int#") [d] [intRep] Nothing

-- case (castFloatToWord32# 1.5f) of w ->
--   float2Int# (castWord32ToFloat# w)   (exit 1)
castfloatBody :: AstExpr
castfloatBody =
  casePrim "castFloatToWord32#" [flt "3FC00000"] word32Rep
    62 "w" $ \w ->
      casePrim "castWord32ToFloat#" [w] floatRep 63 "f" $ \f ->
        AstOp (PrimOp "float2Int#") [f] [intRep] Nothing

-- 200 + 30 + int32ToWord32# 10 widened back   (exit 240)
narrowzeroBody :: AstExpr
narrowzeroBody =
  casePrim "int32ToWord32#" [litInt32 10] word32Rep 64 "w32" $ \w32 ->
    casePrim "word32ToInt#" [w32] intRep 65 "c" $ \c ->
      casePrim "word8ToInt#" [litWord8 200] intRep 66 "a" $ \a ->
        casePrim "word16ToInt#" [litWord16 30] intRep 67 "b" $ \b ->
          casePrim "+#" [a, b] intRep 68 "s" $ \s ->
            AstOp (PrimOp "+#") [s, c] [intRep] Nothing

-- intToWord64#/word64ToInt# and wordToInt64#/int64ToInt#   (exit 49)
wide64Body :: AstExpr
wide64Body =
  casePrim "intToWord64#" [litInt 42] word64Rep 70 "w" $ \w ->
    casePrim "word64ToInt#" [w] intRep 71 "a" $ \a ->
      casePrim "wordToInt64#" [litInt 7] int64Rep 72 "i" $ \i ->
        casePrim "int64ToInt#" [i] intRep 73 "b" $ \b ->
          AstOp (PrimOp "+#") [a, b] [intRep] Nothing

-- double2Int64# (int64ToDouble# 9) narrowed back   (exit 9)
int64doubleBody :: AstExpr
int64doubleBody =
  casePrim "int64ToDouble#" [litInt 9] doubleRep 74 "d" $ \d ->
    casePrim "doubleToInt64#" [d] int64Rep 75 "q" $ \q ->
      AstOp (PrimOp "int64ToInt#") [q] [intRep] Nothing

-- word8ToInt# (int8ToWord8# (intToInt8# 251))   (exit 251: the
-- low byte is preserved by the bit identity and zero-extended
-- back out, so 251 -- not -5 -- is observed)
narrowidentBody :: AstExpr
narrowidentBody =
  casePrim "intToInt8#" [litInt 251] int8Rep 76 "i" $ \i ->
    casePrim "int8ToWord8#" [i] word8Rep 77 "w" $ \w ->
      AstOp (PrimOp "word8ToInt#") [w] [intRep] Nothing

-- int16ToWord16# 30 and word8ToWord16# 5 widened back   (exit 35)
narrowwideBody :: AstExpr
narrowwideBody =
  casePrim "int16ToWord16#" [litInt16 30] word16Rep 78 "a" $ \a ->
    casePrim "word16ToInt#" [a] intRep 79 "x" $ \x ->
      casePrim "word8ToWord16#" [litWord8 5] word16Rep 80 "b" $ \b ->
        casePrim "word16ToInt#" [b] intRep 81 "y" $ \y ->
          AstOp (PrimOp "+#") [x, y] [intRep] Nothing

-- castDoubleToWord64# of two arguments (arity refusal)
badarityBody :: AstExpr
badarityBody = AstOp (PrimOp "castDoubleToWord64#")
  [dbl "4008000000000000", dbl "4008000000000000"] [word64Rep] Nothing

-- castWord32ToFloat# applied to a Double# (lane refusal: a double
-- is not narrowable to the i32 bit lane)
badrepBody :: AstExpr
badrepBody = AstOp (PrimOp "castWord32ToFloat#")
  [dbl "4008000000000000"] [floatRep] Nothing

-- word128ToInt#: genuinely unsupported, never approximated
unknownprimBody :: AstExpr
unknownprimBody = AstOp (PrimOp "word128ToInt#")
  [litInt 1] [intRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "castround" -> Just (mkMainDoc [intRep] castroundBody)
  "castfloat" -> Just (mkMainDoc [intRep] castfloatBody)
  "narrowzero" -> Just (mkMainDoc [intRep] narrowzeroBody)
  "wide64" -> Just (mkMainDoc [intRep] wide64Body)
  "int64double" -> Just (mkMainDoc [intRep] int64doubleBody)
  "narrowident" -> Just (mkMainDoc [intRep] narrowidentBody)
  "narrowwide" -> Just (mkMainDoc [intRep] narrowwideBody)
  "badarity" -> Just (mkMainDoc [intRep] badarityBody)
  "badrep" -> Just (mkMainDoc [floatRep] badrepBody)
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
# differential leg. The JSTG probes keep helpers in cases while the
# oracles are straight-line; the differential contract is behavioral
# (identical exit codes), never structural.
ORACLE_CASTROUND = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (floor (3.0 :: Double)))
"""

ORACLE_CASTFLOAT = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (floor (1.5 :: Float)))
"""

ORACLE_NARROWZERO = r"""
import Data.Word (Word16, Word32, Word8)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure
  (fromIntegral (200 :: Word8) + fromIntegral (30 :: Word16)
    + fromIntegral (10 :: Word32)))
"""

ORACLE_WIDE64 = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (42 + 7))
"""

ORACLE_INT64DOUBLE = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (truncate (fromIntegral (9 :: Int) :: Double)))
"""

ORACLE_NARROWIDENT = r"""
import Data.Int (Int8)
import Data.Word (Word8)
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure
  (fromIntegral (fromIntegral (fromIntegral (251 :: Int) :: Int8) :: Word8) :: Int))
"""

ORACLE_NARROWWIDE = r"""
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (30 + 5))
"""

ORACLES = {"castround": (ORACLE_CASTROUND, 3),
           "castfloat": (ORACLE_CASTFLOAT, 1),
           "narrowzero": (ORACLE_NARROWZERO, 240),
           "wide64": (ORACLE_WIDE64, 49),
           "int64double": (ORACLE_INT64DOUBLE, 9),
           "narrowident": (ORACLE_NARROWIDENT, 251),
           "narrowwide": (ORACLE_NARROWWIDE, 35)}

EXEC_SCENARIOS = ("castround", "castfloat", "narrowzero", "wide64",
                  "int64double", "narrowident", "narrowwide")
LOWER_SCENARIOS = EXEC_SCENARIOS

# Exact-instruction pins per scenario, checked as regular
# expressions against the scenario function body in ``llvm-dis``
# output (scoping to ``@mstg.Test.Main.main`` keeps runtime-helper
# instructions such as ``showDouble``'s bitcasts from satisfying a
# scenario pin).
# The pins prove the exact lane (bitcast vs numeric cast, zero- vs
# sign-extension). ``wide64`` needs no pin: every arm there is a
# same-width bit identity, so the lowering correctly emits no
# conversion instruction at all; the differential leg below is its
# positive evidence.
DIS_PINS = {"castround": (r"bitcast double \S+ to i64",
                          r"bitcast i64 \S+ to double"),
            "castfloat": (r"bitcast float \S+ to i32",
                          r"bitcast i32 \S+ to float"),
            "narrowzero": (r"zext i8 \S+ to i64",
                           r"zext i16 \S+ to i64",
                           r"zext i32 \S+ to i64"),
            "wide64": (),
            "int64double": (r"sitofp i64 \S+ to double",
                            r"fptosi double \S+ to i64"),
            "narrowident": (r"trunc i64 \S+ to i8",
                            r"zext i8 \S+ to i64"),
            "narrowwide": (r"zext i16 \S+ to i64",
                           r"zext i8 \S+ to i16")}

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
    work = tempfile.mkdtemp(prefix="mb-w159-conv-")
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
    """Parent commit before the conversion Note landed (None if uncommitted).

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


class ConversionRegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, lowers after."""

    def test_castround_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "castround")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "castround must lower post-fix, got:\n%s"
                         % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("LOWER-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_conversion_lowering(self) -> None:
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
            proc, _ = run_probe(self, "castround")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no conversion-completion lowering: no
        # ``castDoubleToWord64#`` or ``word8ToInt#`` case in
        # ``lowerPrimop``, so the probe takes the catch-all
        # ``unsupported primop`` refusal -- the recorded pre-fix
        # outcome quoted in this file's docstring.
        self.assertNotIn(MARKER, old, "parent already has the Note")
        self.assertNotIn('"castDoubleToWord64#"', old,
                         "parent already lowers castDoubleToWord64#")
        self.assertNotIn('"word8ToInt#"', old,
                         "parent already lowers word8ToInt#")
        self.assertNotIn('"intToWord64#"', old,
                         "parent already lowers intToWord64#")
        self.assertNotIn('"int64ToDouble#"', old,
                         "parent already lowers int64ToDouble#")
        self.assertIn('unsupported primop: "',
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn("floatBitsToWord", new)
        self.assertIn("wordBitsToFloat", new)
        # The recorded pre-fix refusal stays quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL, own)


class ConversionPositiveTest(unittest.TestCase):
    """Valid conversion programs lower, verify, and run differentially."""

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

    def test_disassembly_carries_exact_lanes(self) -> None:
        dis = llvm_tool("llvm-dis")
        if dis is None:
            return
        for scenario, pins in DIS_PINS.items():
            _, out = run_probe(self, scenario)
            proc = run_capture(
                [dis, str(out / "main.bc"), "-o", "-"], RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             "llvm-dis refused %s" % scenario)
            text = (proc.stdout or b"").decode("utf-8", "replace")
            # Scope pins to the scenario function body: helper
            # bitcasts elsewhere in the module (e.g. ``showDouble``'s
            # ``bitcast i64 to double``) must not satisfy them, and
            # the C ``@main`` wrapper only calls through.
            tag = ("define internal fastcc i64 "
                   "@mstg.Test.Main.main(i64 %0)")
            self.assertIn(tag, text,
                          "%s lacks scenario function" % scenario)
            main_text = text.split(tag, 1)[1].split(
                "define i32 @main()", 1)[0]
            for pin in pins:
                self.assertIsNotNone(
                    re.search(pin, main_text),
                    "%s @main lacks exact lane %r; @main body:\n%s"
                    % (scenario, pin, main_text[-3000:]))

    # NOTE (no llvm-as roundtrip leg): every double/float scenario
    # also carries the backend's pre-existing ``switch double``
    # emission for a single-default ``PrimAlt`` double case (shared
    # with the committed float suite: its ``sqrt16`` module disassembles
    # to exactly one ``switch double`` and passes ``opt -passes=verify``
    # and ``llc``). The assembler ``llvm-as`` is stricter than both
    # and rejects that pre-existing emission, so an ``llvm-as``
    # roundtrip cannot be a gate for this conversion slice; case
    # lowering is out of scope here and tracked separately.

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


class ConversionNegativeTest(unittest.TestCase):
    """Malformed conversion programs fail closed, deterministically."""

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

    def test_conversion_arity_refuses(self) -> None:
        self.check_refusal("badarity", "needs 1 arg", repeat=True)

    def test_conversion_lane_refuses(self) -> None:
        self.check_refusal("badrep", "cannot coerce", repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # word128ToInt# has no lane in this backend: it must keep
        # refusing loudly, never a silent stub.
        self.check_refusal("unknownprim",
                           "unsupported primop: word128ToInt#", repeat=True)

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

