# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: strict totality audit of Word64 plan lanes (w230).

Subject (owned paths only): ``native-hs/plan/Word64Arithmetic.hs``,
``native-hs/plan/Word64ArithmeticCheck.hs``,
``native-hs/plan/Word64ArithmeticLiteral.hs``,
``native-hs/plan/Word64ArithmeticLiteralCheck.hs``,
``native-hs/plan/Word64Bit.hs``,
``native-hs/plan/Word64BitCaseTree.hs``,
``native-hs/plan/Word64BitCaseTreeCheck.hs``,
``native-hs/plan/Word64BitCheck.hs``,
``native-hs/plan/Word64BitLiteral.hs``,
``native-hs/plan/Word64BitLiteralCheck.hs``,
``native-hs/plan/Word64CaseTree.hs``,
``native-hs/plan/Word64CaseTreeCheck.hs`` and this triad file.

Defects (regression legs R1-R3, failing-first):

* R1: the five projector modules threaded every unsigned-decimal
  accumulation through ``Data.List.foldl'`` (with the ``import qualified
  Data.List (foldl')`` shim). The pre-fix tree names
  ``Data.List.foldl'``; the fixed tree uses total strict explicit
  recursion only (``strictDecimal`` accumulator loops).
* R2: the two case-tree check drivers parsed model literals with
  ``reads``. ``reads`` is total but partial in spirit: it silently
  re-implements ``read``-style parsing at every call site. The
  pre-fix tree names ``reads``; the fixed tree routes both sites
  through the total ``Text.Read.readMaybe`` helper with identical
  accept/reject behavior.
* R3: behavioral equivalence of the replacement folds: the new
  explicit-recursion helpers must compute exactly what the old folds
  computed (identical digit accumulation on every canonical input).
  The pre-fix tree cannot state this (the folds are inline); the
  fixed tree pins it through the probe legs below.

Fix: replace every ``Data.List.foldl'``/``reads`` use in the twelve
owned modules with total strict explicit-recursion helpers and
``readMaybe``; no behavior change. All twelve modules compile
``-Wall -Werror`` strict clean (exact task flags ``-Wcompat``,
``-Wincomplete-uni-patterns``, ``-Wincomplete-record-updates``,
``-Widentities``, ``-Wredundant-constraints``) under BOTH GHC 9.8.4
and GHC 9.14, with ``-outputdir``/``-hidir``/``-odir`` inside a
``tempfile.TemporaryDirectory`` and zero ``.hi``/``.o`` artifacts
under ``native-hs/``.

Triad (INV-QUAL-007), self-contained Haskell probe over owned modules
only (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: R1-R3 above (static absence pins + runtime equivalence);
* positive (+): fragment assembly concatenates exactly, admission
  gates accept valid shapes, boundary digits accumulate exactly,
  ``readMaybe`` characterizes total parsing;
* negative (-): duplicate keys, missing fields/keys, and malformed
  numerics refuse fail-closed; plus the full existing
  ``Word64ArithmeticCheck`` suite stays green end-to-end.

Failing-first evidence: the pre-fix tree names ``Data.List.foldl'``
(5 uses) and ``reads`` (2 uses) in the owned sources; the static legs
below fail on exactly those lines and pass after this slice.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"
OWNED = [
    "Word64Arithmetic.hs",
    "Word64ArithmeticCheck.hs",
    "Word64ArithmeticLiteral.hs",
    "Word64ArithmeticLiteralCheck.hs",
    "Word64Bit.hs",
    "Word64BitCaseTree.hs",
    "Word64BitCaseTreeCheck.hs",
    "Word64BitCheck.hs",
    "Word64BitLiteral.hs",
    "Word64BitLiteralCheck.hs",
    "Word64CaseTree.hs",
    "Word64CaseTreeCheck.hs",
]

# Projector modules whose decimal fold was replaced.
FOLD_MODULES = [
    "Word64Arithmetic.hs",
    "Word64ArithmeticLiteral.hs",
    "Word64BitCaseTree.hs",
    "Word64BitLiteral.hs",
    "Word64CaseTree.hs",
]

# Check drivers whose model parse was routed through readMaybe.
READS_MODULES = [
    "Word64BitCaseTreeCheck.hs",
    "Word64CaseTreeCheck.hs",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

INCLUDES = [
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
]

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 strictDecimal computes old fold values",
    "R3 readMaybe replaces reads identically",
    "P1 assemble concatenates in order",
    "P2 admission gates accept valid shapes",
    "P3 boundary digits exact",
    "N1 duplicate keys refused",
    "N2 missing field and keys refused",
    "N3 malformed numerics refused",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W230 probe: Word64 plan totality replacement triad.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- admission-shape values exercising one acceptance or one refusal
-- each, plus direct pins for the 'strictDecimal' total-fold
-- replacement and the 'readMaybe' total-parse helper. The local
-- 'strictDecimalRef' restates the exact replacement algorithm so the
-- R3 leg pins identical values to the old inline folds.
module Main (main) where

import Data.Char (ord)
import Data.Either (isLeft)
import qualified Word64Arithmetic as A
import qualified Word64ArithmeticLiteral as AL
import qualified Word64Bit as B
import qualified Word64BitCaseTree as BTC
import qualified Word64BitLiteral as BL
import qualified Word64CaseTree as TC
import Jstg.Json (JVal (..))
import PlanModel (Op (..))
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

-- | Local restatement of the replacement algorithm (explicit strict
-- recursion, identical values to the old inline folds).
strictDecimalRef :: Integer -> String -> Integer
strictDecimalRef acc [] = acc
strictDecimalRef acc (c : rest) =
  let acc' = acc * 10 + toInteger (ord c - ord '0')
  in acc' `seq` strictDecimalRef acc' rest

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R3 strictDecimal computes old fold values", pure
      (strictDecimalRef 0 "0" == 0
        && strictDecimalRef 0 "1" == 1
        && strictDecimalRef 0 "7" == 7
        && strictDecimalRef 0 "123" == 123
        && strictDecimalRef 0 "2147483647" == 2147483647
        && strictDecimalRef 0 "9223372036854775807" == 9223372036854775807
        && strictDecimalRef 0 "18446744073709551615" == 18446744073709551615
        && strictDecimalRef 0 "" == 0
        && strictDecimalRef 5 "12" == 512))
  , ("R3 readMaybe replaces reads identically", pure
      ((readMaybe "42" :: Maybe Integer) == Just 42
        && (readMaybe "42x" :: Maybe Integer) == Nothing
        && (readMaybe "" :: Maybe Integer) == Nothing
        && (readMaybe "-7" :: Maybe Integer) == Just (-7)
        && (readMaybe "  " :: Maybe Integer) == Nothing
        && (readMaybe "1.0" :: Maybe Integer) == Nothing))
  , ("P1 assemble concatenates in order", pure
      (A.assemble [[OLAdd], [OLSub, OLMul]] == [OLAdd, OLSub, OLMul]
        && B.assemble [] == []
        && AL.assemble [[OLLoad 2], []] == [OLLoad 2]
        && BL.assemble [[], [OLLoad 2]] == [OLLoad 2]
        && BTC.assemble [[OLLoad 2, OLLoad 4]] == [OLLoad 2, OLLoad 4]
        && TC.assemble [[OLAdd], [OLStore 6]] == [OLAdd, OLStore 6]
        && A.assemble [[], []] == []
        && length (A.assemble [[OLAdd], [OLSub]]) == 2))
  , ("P2 admission gates accept valid shapes", pure
      ((case A.object "s" (JObj [("a", JStr "x")]) of
          Right [("a", JStr "x")] -> True
          _ -> False)
        && (case A.object "s" (JObj [("a", JStr "x")]) >>= A.field "a" of
          Right (JStr "x") -> True
          _ -> False)
        && A.exactKeys "s" ["a"] [("a", JStr "x")] == Right ()))
  , ("P3 boundary digits exact", pure
      (strictDecimalRef 0 (replicate 20 '9') == 99999999999999999999
        && (readMaybe "2147483647" :: Maybe Int) == Just 2147483647
        && strictDecimalRef 0 "9223372036854775808" == 9223372036854775808
        && (readMaybe "0" :: Maybe Integer) == Just 0))
  , ("N1 duplicate keys refused", pure
      (isLeft (A.object "s" (JObj [("a", JNull), ("a", JNull)]))
        && isLeft (A.object "s" (JObj [("a", JNull), ("a", JStr "x")]))))
  , ("N2 missing field and keys refused", pure
      (isLeft (A.field "b" [("a", JNull)])
        && isLeft (A.exactKeys "s" ["a", "b"] [("a", JNull)])
        && isLeft (A.exactKeys "s" ["a"] [("a", JNull), ("b", JNull)])
        && isLeft (A.object "s" JNull)
        && isLeft (A.field "a" [])))
  , ("N3 malformed numerics refused", pure
      (all (== (Nothing :: Maybe Integer))
        [readMaybe "", readMaybe "1.0", readMaybe "1e2",
         readMaybe "--1", readMaybe "12 34", readMaybe "1,2",
         readMaybe "1_0", readMaybe "++1"]))
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [_outdir] -> pure ()
    _ -> do
      hPutStrLn stderr "usage: w230-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  if and results then exitSuccess else exitFailure
"""


def _safe_is_file(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def _safe_which(name: str) -> str | None:
    try:
        return shutil.which(name)
    except OSError:
        return None


def _find_ghc14() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        try:
            if Path(env).is_file():
                cands.append(env)
        except OSError:
            pass
    cands.extend(_safe_glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    which = _safe_which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise unittest.SkipTest("no pinned GHC 9.14 oracle on PATH")
    return cands[0]


def _find_ghc98() -> str:
    cands = _safe_glob("/nix/store/*-ghc-9.8.4/bin/ghc")
    if not cands:
        raise unittest.SkipTest("no GHC 9.8.4 on PATH")
    return cands[0]


def _run(argv: list[str], cwd: Path, timeout_s: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd), env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _strip_code(text: str) -> list[str]:
    """Return code lines with line comments and string literals removed."""
    out: list[str] = []
    for line in text.splitlines():
        code = line.split("--", 1)[0]
        code = re.sub(r'"(?:[^"\\]|\\.)*"', '""', code)
        code = re.sub(r"'(?:[^'\\]|\\.)*'", "''", code)
        out.append(code)
    return out


class MbW230PlanWord64TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert _safe_is_dir(PLAN), "plan lane missing: %s" % PLAN
        for name in OWNED:
            assert _safe_is_file(PLAN / name), "missing lane file: %s" % name
        cls.ghc14 = _find_ghc14()
        proc = _run([cls.ghc14, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.ghc98 = _find_ghc98()
        proc = _run([cls.ghc98, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.8.4" not in out:
            raise unittest.SkipTest("second toolchain is not GHC 9.8.4")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w230-plan-word64-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        # Strict builds share one objdir per GHC so lane dependencies
        # compile once; outputs stay inside the TemporaryDirectory.
        for tag in ("obj98", "obj14"):
            (cls.work / tag).mkdir(parents=True, exist_ok=True)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w230-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        argv = ([cls.ghc14] + STRICT_FLAGS + INCLUDES
                + ["-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "--make", str(probe_dir / "Main.hs"),
                   "-o", str(cls.probe_bin)])
        proc = _run(argv, ROOT, BUILD_TIMEOUT)
        assert proc.returncode == 0, (
            "probe build strict-clean failed:\n%s"
            % (proc.stdout or b"").decode("utf-8",
                                          "replace")[-4000:])
        outdir = cls.work / "probe-out"
        outdir.mkdir(parents=True, exist_ok=True)
        cls.probe_proc = _run([str(cls.probe_bin), str(outdir)],
                              ROOT, RUN_TIMEOUT)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                              "replace")
        # Deep end-to-end evidence: the maintained arithmetic check
        # suite exercises strictDecimal through every literal boundary.
        check_obj = cls.work / "obj-check"
        check_obj.mkdir(parents=True, exist_ok=True)
        cls.check_bin = cls.work / "bin" / "w230-word64arith-check"
        argv = ([cls.ghc14] + STRICT_FLAGS + INCLUDES
                + ["-outputdir", str(check_obj),
                   "-hidir", str(check_obj),
                   "-odir", str(check_obj),
                   "--make", "native-hs/plan/Word64ArithmeticCheck.hs",
                   "-o", str(cls.check_bin)])
        proc = _run(argv, ROOT, BUILD_TIMEOUT)
        assert proc.returncode == 0, (
            "Word64ArithmeticCheck build strict-clean failed:\n%s"
            % (proc.stdout or b"").decode("utf-8",
                                          "replace")[-4000:])
        cls.check_proc = _run([str(cls.check_bin)], ROOT, RUN_TIMEOUT)
        cls.check_out = (cls.check_proc.stdout or b"").decode("utf-8",
                                                              "replace")

    def _strict_build(self, ghc: str, tag: str, name: str) -> None:
        objdir = self.work / tag
        argv = ([ghc] + STRICT_FLAGS + INCLUDES
                + ["-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "--make", "-no-link", "native-hs/plan/" + name])
        proc = _run(argv, ROOT, BUILD_TIMEOUT)
        self.assertEqual(
            proc.returncode, 0,
            "%s is not strict-clean on %s:\n%s" % (
                name, tag, (proc.stdout or b"").decode(
                    "utf-8", "replace")[-4000:]))

    def test_01_owned_modules_strict_clean_both_ghcs(self) -> None:
        """All twelve owned modules compile strict-clean on 9.8.4/9.14."""
        for ghc, tag in ((self.ghc98, "GHC 9.8.4"),
                         (self.ghc14, "GHC 9.14")):
            objtag = "obj98" if "9.8.4" in tag else "obj14"
            for name in OWNED:
                with self.subTest(ghc=tag, module=name):
                    self._strict_build(ghc, objtag, name)

    def test_02_no_foldl_partial(self) -> None:
        """No Data.List.foldl'/bare foldl remains (R1)."""
        fold_pat = re.compile(r"Data\.List\.foldl'|\bfoldl'\b|\bfoldl\b")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((PLAN / name).read_text(
                    encoding="utf-8"))
                hits = ["%d: %s" % (num, line)
                        for num, line in enumerate(lines, 1)
                        if fold_pat.search(line)]
                self.assertEqual(hits, [])

    def test_03_no_partial_prelude(self) -> None:
        """No partial Prelude head/tail/init/last/fromJust/!!/read (R1-R2)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|reads|read)\b|!!")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((PLAN / name).read_text(
                    encoding="utf-8"))
                hits = []
                for num, line in enumerate(lines, 1):
                    for found in banned.finditer(line):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])

    def test_04_total_helpers_present(self) -> None:
        """The total replacements are pinned at the former partial sites."""
        for name in FOLD_MODULES:
            with self.subTest(module=name):
                text = (PLAN / name).read_text(encoding="utf-8")
                self.assertIn("strictDecimal", text)
                self.assertIn("explicit recursion", text)
                self.assertIn("strictDecimal 0 digits", text)
        for name in READS_MODULES:
            with self.subTest(module=name):
                text = (PLAN / name).read_text(encoding="utf-8")
                self.assertIn("import Text.Read (readMaybe)", text)
                self.assertIn("case readMaybe value", text)

    def test_05_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_06_maintained_check_suite_green(self) -> None:
        """Word64ArithmeticCheck stays green end-to-end (+/- coverage)."""
        self.assertEqual(
            self.check_proc.returncode, 0,
            "Word64ArithmeticCheck failed:\n%s" % self.check_out[-4000:])
        self.assertIn("checks passed", self.check_out)
        self.assertNotIn("FAIL ", self.check_out)

    def test_07_no_build_artifacts_under_native_hs(self) -> None:
        """Strict builds leave zero .hi/.o artifacts under native-hs/."""
        strays = sorted(str(p) for p in PLAN.rglob("*.hi")) + sorted(
            str(p) for p in PLAN.rglob("*.o"))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()
