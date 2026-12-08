# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w242 (Goal 0005 / INV-QUAL-004): Double/Float/FP plan strict totality.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
audit of the 22 Double/Float/FP projector modules (``native-hs/plan/``):

* ``DoubleAdd``, ``DoubleAddLiteral``, ``DoubleDiv``,
  ``DoubleDivLiteral``, ``DoubleMul``, ``DoubleMulLiteral``,
  ``DoubleSubLiteral``, ``FloatAdd``, ``FloatAddLiteral``, ``FloatDiv``,
  ``FloatDivLiteral``, ``FloatMul``, ``FloatMulLiteral``,
  ``FloatSubLiteral``, ``FpAbs``, ``FpBitcast``, ``FpCompare``,
  ``FpCompareCase``, ``FpConvert``, ``FpNegate``, ``FpSqrt``,
  ``FpSubtract``.

* regression: every owned module compiles clean under the exact strict
  flag set (``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``)
  on BOTH GHC 9.8.4 and GHC 9.14.1 with one shared tempfile
  ``-outputdir`` per compiler, and the source scan finds zero
  partial-Prelude calls (``head``, ``tail``, ``init``, ``last``,
  ``fromJust``, bare ``read``, ``maximum``, ``minimum``,
  ``undefined``, ``error``), zero lazy ``foldl`` / bare ``foldl'``
  (which GHC 9.8.4 ``Prelude`` does not even export -- the slice uses
  explicit strict tail recursion instead), and zero unsafe catch-alls.
  The pre-fix base ``0b032d521a1edb80ad6d9126bc4156ac84ee25f5``
  carries three ``error`` sites in ``FpCompare`` (``classRank CNaN``,
  the ``simulate`` cascade-result fallthrough, the empty-cascade arm);
  the static legs fail on that text and pass only after the total port
  (NaN sentinel rank, ``normalize``/fallthrough refusal value) with
  byte-identical verdicts on every reachable input.
* positive (+): every owned module is strict-clean on both GHC
  families; the self-authored probe pins ``decide``/``simulate``
  agreement with the literal ``truthTable`` over the full
  6-relation x 9-class x 9-class grid, the ``classRank`` NaN sentinel,
  lane/relation/op/kind goldens, and every ``cascadeFor`` ending in a
  fallthrough arm.
* negative (-): malformed inputs fail closed deterministically --
  every projector (all 14 ``JVal`` lanes plus all 10 ``AstDoc``
  entry points) refuses a malformed document, unknown comparison
  spellings and mixed lanes refuse, and zero ``.hi``/``.o`` artifacts
  remain under ``native-hs/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"

# Pinned base commit for this audit slice. All git references in this file
# resolve through this constant; the moving ref is never consulted.
PINNED_COMMIT = "0b032d521a1edb80ad6d9126bc4156ac84ee25f5"

OWNED = [
    "DoubleAdd.hs",
    "DoubleAddLiteral.hs",
    "DoubleDiv.hs",
    "DoubleDivLiteral.hs",
    "DoubleMul.hs",
    "DoubleMulLiteral.hs",
    "DoubleSubLiteral.hs",
    "FloatAdd.hs",
    "FloatAddLiteral.hs",
    "FloatDiv.hs",
    "FloatDivLiteral.hs",
    "FloatMul.hs",
    "FloatMulLiteral.hs",
    "FloatSubLiteral.hs",
    "FpAbs.hs",
    "FpBitcast.hs",
    "FpCompare.hs",
    "FpCompareCase.hs",
    "FpConvert.hs",
    "FpNegate.hs",
    "FpSqrt.hs",
    "FpSubtract.hs",
]

OWNED_NAMES = {name: name.removesuffix(".hs") for name in OWNED}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (PlanModel/PlanLower/PlanAdmission in plan/, JSTG
# carriers in jstg/).
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 decide matches truthTable on full grid",
    "R2 simulate matches truthTable on full grid",
    "R3 classRank total with NaN sentinel",
    "P1 lane rel op and cascade shape exact",
    "N1 all projectors refuse malformed input",
    "N2 unknown ops and mixed lanes refused",
]


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
    # NOTE: ``error`` is a partial Prelude landmine of its own (it throws
    # instead of returning): the pre-fix tree raised it in ``FpCompare``
    # and the total port below removes every code use.
    re.compile(r"(?<![\w'.])error(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` spelling; the bare spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (if any) stay allowed; only a
            # fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/plan/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


class MbW242Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All 22 audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(PLAN / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            self.assertRegex(text,
                             r"module\s+" + re.escape(OWNED_NAMES[name])
                             + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls (R1)."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R2)."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old error sites."""
        text = (PLAN / "FpCompare.hs").read_text(encoding="utf-8")
        for marker in (
            "Note [B4 Fp Total Rank]",
            "classRank CNaN = -1",
            "normalize :: Integer -> Int",
            "runCascade [] _ = 0",
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, text,
                              "total helper drift in FpCompare.hs")

    def test_regression_pinned_base_carried_error(self) -> None:
        """Regression pin: the base still names the partial ``error``."""
        blob = _ancestor_blob("FpCompare.hs")
        for marker in (
            'classRank CNaN = error "classRank: NaN is unordered"',
            'error "simulate: cascade result is not 0/1"',
            'error "simulate: cascade has no fallthrough arm"',
        ):
            with self.subTest(marker=marker):
                self.assertIn(marker, blob,
                              "pinned base lost its error site: " + marker)

    def test_regression_pinned_base_fails_clean_scanners(self) -> None:
        """Regression pin: the base blob fails the R1/R2 scanners."""
        lines = _code_lines_of_text(_ancestor_blob("FpCompare.hs"))
        with self.subTest(scanner="partial"):
            self.assertNotEqual(
                _partial_hits_lines(lines, "FpCompare.hs"), [],
                "pinned base unexpectedly clean under partial scanner")
        with self.subTest(note="sentinel absent pre-fix"):
            self.assertNotIn("classRank CNaN = -1",
                             _ancestor_blob("FpCompare.hs"))

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x !! 0\n"
            "i n = read n + maximum n - minimum n\n"
            "j = undefined\n"
            "e = error \"boom\"\n"
            "k xs = foldl (+) 0 xs\n"
            "l xs = foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")
        for tok, rx in zip(
                ["head", "tail", "init", "last", "fromJust", "read",
                 "maximum", "minimum", "undefined", "error"], PARTIAL_RES):
            with self.subTest(token=tok):
                self.assertTrue(any(rx.search(code) for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(FOLDL_PRIME_RE.search(code)
                                for code in codes),
                            "scanner missed foldl'")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    plain = shutil.which("ghc")
    if plain is None:
        return None
    try:
        proc = subprocess.run(
            [plain, "--numeric-version"],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except OSError:
        return None
    if proc.returncode == 0 and proc.stdout.strip() == version:
        return plain
    return None


def _strict_object_compile(ghc: str, names: list[str], objdir: Path,
                           tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    caller-owned tempdir, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. One shared ``objdir`` per compiler keeps the
    22-module sweep fast: dependencies build once, then hit the cache.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        out = objdir / (OWNED_NAMES[name] + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS,
               *INCLUDE_DIRS, "-c", "native-hs/plan/" + name,
               "-outputdir", str(objdir),
               "-hidir", str(objdir),
               "-odir", str(objdir),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, name, proc.stderr[-4000:]))
        if not _safe_is_file(out):
            raise AssertionError("missing object output for " + name)


def _native_artifacts() -> set[str]:
    found = set()
    root = ROOT / "native-hs"
    for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
        for path in root.rglob("*" + suffix):
            found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL total helpers: decide/simulate
# agreement with the literal truthTable over the full class grid, the
# classRank NaN sentinel, lane/relation/op/kind goldens, cascade
# fallthrough shape, and every projector's malformed-input refusal.
# Expected values are hand-computed, independent of the port.
PROBE_SRC = r"""module Main (main) where

import qualified DoubleAdd as DAdd
import qualified DoubleAddLiteral as DAddL
import qualified DoubleDiv as DDiv
import qualified DoubleDivLiteral as DDivL
import qualified DoubleMul as DMul
import qualified DoubleMulLiteral as DMulL
import qualified DoubleSubLiteral as DSubL
import qualified FloatAdd as FAdd
import qualified FloatAddLiteral as FAddL
import qualified FloatDiv as FDiv
import qualified FloatDivLiteral as FDivL
import qualified FloatMul as FMul
import qualified FloatMulLiteral as FMulL
import qualified FloatSubLiteral as FSubL
import qualified FpAbs as Abs
import qualified FpBitcast as Bit
import qualified FpCompare as C
import qualified FpCompareCase as CCase
import qualified FpConvert as Conv
import qualified FpNegate as Neg
import qualified FpSqrt as Sqrt
import qualified FpSubtract as Sub
import qualified Jstg.Ast as Ast
import qualified Jstg.Json as J
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

want :: WantedWorker
want = WantedWorker "u" "M" "w" "v"

meth :: MethodSpec
meth = MethodSpec "o" "b0" 0 1

badJ :: J.JVal
badJ = J.JStr "nope"

badAst :: Ast.AstDoc
badAst = Ast.AstDoc "bogus" "u" "M" [] [] [] [] []

refused :: Either String a -> Bool
refused (Left _) = True
refused (Right _) = False

rels :: [C.FpRel]
rels = [C.FpLt, C.FpLe, C.FpEq, C.FpNe, C.FpGe, C.FpGt]

endsFallthrough :: [C.Arm] -> Bool
endsFallthrough [] = False
endsFallthrough [arm] = case arm of
  C.Arm Nothing _ -> True
  C.Arm (Just _) _ -> False
endsFallthrough (_ : rest) = endsFallthrough rest

main :: IO ()
main = do
  results <- sequence
    [ check "R1 decide matches truthTable on full grid"
        (and [ C.decide rel left right == cell
             | rel <- rels
             , (left, row) <- zip C.allClasses (C.truthTable rel)
             , (right, cell) <- zip C.allClasses row ])
    , check "R2 simulate matches truthTable on full grid"
        (and [ C.simulate rel left right == cell
             | rel <- rels
             , (left, row) <- zip C.allClasses (C.truthTable rel)
             , (right, cell) <- zip C.allClasses row ])
    , check "R3 classRank total with NaN sentinel"
        (C.classRank C.CNaN == -1
          && C.classRank C.CNegInf == 0
          && C.classRank C.CNegNum == 1
          && C.classRank C.CNegDenorm == 2
          && C.classRank C.CNegZero == 3
          && C.classRank C.CPosZero == 3
          && C.classRank C.CPosDenorm == 4
          && C.classRank C.CPosNum == 5
          && C.classRank C.CPosInf == 6)
    , check "P1 lane rel op and cascade shape exact"
        (C.laneOfFormals ["float"] ["float"] == Right C.FpFloat
          && C.laneOfFormals ["double"] ["double"] == Right C.FpDouble
          && C.relOfOp C.FpFloat "gtFloat#" == Right C.FpGt
          && C.relOfOp C.FpDouble ">##" == Right C.FpGt
          && C.cmpKindFor C.FpLt == C.KStrandedHigh
          && C.cmpKindFor C.FpGt == C.KStrandedLow
          && C.cmpOpFor C.FpFloat C.FpLt == C.FCmpG
          && C.cmpOpFor C.FpDouble C.FpGt == C.DCmpL
          && C.proposedWireOp C.DCmpG == "dcmpg"
          && C.proposedGate == "native-plan-v1.6"
          && all (not . null . C.cascadeFor) rels
          && all endsFallthrough (map C.cascadeFor rels))
    , check "N1 all projectors refuse malformed input"
        (and
          [ refused (DAdd.projectDoubleAddPlan want meth "h" "s" badJ)
          , refused (DAddL.projectDoubleAddLiteralPlan want meth "h" "s" badJ)
          , refused (DDiv.projectDoubleDivPlan want meth "h" "s" badJ)
          , refused (DDivL.projectDoubleDivLiteralPlan want meth "h" "s" badJ)
          , refused (DMul.projectDoubleMulPlan want meth "h" "s" badJ)
          , refused (DMulL.projectDoubleMulLiteralPlan want meth "h" "s" badJ)
          , refused (DSubL.projectDoubleSubLiteralPlan want meth "h" "s" badJ)
          , refused (FAdd.projectFloatAddPlan want meth "h" "s" badJ)
          , refused (FAddL.projectFloatAddLiteralPlan want meth "h" "s" badJ)
          , refused (FDiv.projectFloatDivPlan want meth "h" "s" badJ)
          , refused (FDivL.projectFloatDivLiteralPlan want meth "h" "s" badJ)
          , refused (FMul.projectFloatMulPlan want meth "h" "s" badJ)
          , refused (FMulL.projectFloatMulLiteralPlan want meth "h" "s" badJ)
          , refused (FSubL.projectFloatSubLiteralPlan want meth "h" "s" badJ)
          , refused (Abs.projectFpAbsPlan want meth "h" "s" badAst)
          , refused (Bit.projectFpBitcastPlan want meth "h" "s" badAst)
          , refused (CCase.projectFpCompareCasePlan want meth "h" "s" badAst)
          , refused (Conv.projectFpConvertPlan want meth "h" "s" badAst)
          , refused (Conv.projectFloatConvertPlan want meth "h" "s" badAst)
          , refused (Conv.projectDoubleConvertPlan want meth "h" "s" badAst)
          , refused (Neg.projectFpNegatePlan want meth "h" "s" badAst)
          , refused (Sqrt.projectFpSqrtPlan want meth "h" "s" badAst)
          , refused (Sqrt.projectFloatSqrtPlan want meth "h" "s" badAst)
          , refused (Sqrt.projectDoubleSqrtPlan want meth "h" "s" badAst)
          , refused (Sub.projectFpSubtractPlan want meth "h" "s" badAst)
          , refused (C.projectFpCompareSpec want meth "h" "s" badJ)
          ])
    , check "N2 unknown ops and mixed lanes refused"
        (refused (C.relOfOp C.FpFloat "bogus#")
          && refused (C.relOfOp C.FpDouble "+##")
          && refused (C.laneOfFormals ["float"] ["double"])
          && refused (C.laneOfFormals ["double"] [])
          && C.relOfOp C.FpFloat "gtFloat#" == Right C.FpGt)
    ]
  if and results then exitSuccess else exitFailure
"""


class MbW242Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs: dict[str, str] = {}
        for version in ("9.8.4", "9.14.1"):
            found = _ghc_for(version)
            if found is None:
                raise unittest.SkipTest("GHC %s unavailable" % version)
            cls.ghcs[version] = found
        # One shared tempdir for the whole sweep: one ``-outputdir``
        # per compiler keeps the 22-module strict compile fast.
        cls.tmp = Path(tempfile.mkdtemp(prefix="w242-plan-fp-total-"))
        cls.before = _native_artifacts()
        cls.objdirs: dict[str, Path] = {}
        for version, ghc in cls.ghcs.items():
            objdir = cls.tmp / ("obj-" + version.replace(".", ""))
            objdir.mkdir(parents=True, exist_ok=True)
            cls.objdirs[version] = objdir
            _strict_object_compile(ghc, OWNED, objdir, "GHC-" + version)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for version, ghc in cls.ghcs.items():
            probe_dir = cls.tmp / ("probe-" + version.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w242-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS,
                   *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_strict_build_914(self) -> None:
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for name in OWNED:
            src = PLAN / name
            self.assertTrue(_safe_is_file(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_both_ghcs(self) -> None:
        for version in ("9.8.4", "9.14.1"):
            with self.subTest(ghc=version):
                self.assertEqual(
                    self.probe_rc[version], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        version, self.probe_out[version][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[version])
                self.assertNotIn("FAIL ", self.probe_out[version])

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_native_artifacts_leaked(self) -> None:
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/")

    # -- environment: permission-safe toolchain probes --------------------

    def test_linux9_ghcup_perm_triad(self) -> None:
        home = Path.home()
        self.assertTrue(_safe_is_dir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = home / ".ghcup" / "ghc" / version / "bin" / "ghc"
            present = _safe_is_file(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)
        self.assertEqual(rev.stdout.strip(), PINNED_COMMIT)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()
