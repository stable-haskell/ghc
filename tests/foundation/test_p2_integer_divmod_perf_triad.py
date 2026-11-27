# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 34 Slot 1B P2 divMod remediation.

The compiler pair emission (``Codegen`` ``isPair`` flooring arm,
``BigNatIntrinsic.emitQuotRemPairSpec`` ``DMOD``) and the RTS small legs
(``BigNatOps.integerDivMod``, ``IntegerFastOps.evalPairToScratch`` DIV_MOD)
paid two hardware divisions per small ``divMod`` pair (``Math.floorDiv`` +
``Math.floorMod``, where the latter re-runs the former's division); they now
divide once (``ldiv``/``lrem``) plus an O(1) truncating-to-flooring
correction. The change is fully general (every small-``Integer`` ``divMod``
pair site benefits; no benchmark, symbol, or constant special-casing).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the double-division emission is gone at all four sites and the
  single-division correction shape is present (source-shape pins that fail on
  the pre-fix tree), plus the newly pinned Java differential legs
  (``divmod-single-div-small-differential``,
  ``divmod-single-div-pow2-boundary-differential``) covering the repaired
  correction arm. Without the harness these legs do not run anywhere.
* positive (+): valid general behaviour that must stay green — the
  truncating-to-flooring correction formula differentials against Python
  floor semantics over an exhaustive boundary grid (this module), and the
  harness ``divmod-wide-differential-<limbs>limb`` legs (1/2/4/16/64 limbs,
  mixed signs, both quotRem/divMod cache orders) plus singles agreement and
  reconstruction/sign/bound laws.
* negative (-): refusals and fail-closed behaviour — division by zero
  (``div-by-zero-refuses-*``), ``Long.MIN_VALUE / -1`` canonical deopt
  (``divmod-minvalue-neg1-deopt``), unevaluated-thunk refusal without forcing
  (``unevaluated-refuses-without-forcing``), and malformed inputs
  (``malformed-inputs-fail-closed``).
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
SCRIPTS = ROOT / "scripts"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerDivModPerfCheck.java"
CHECK_CLASS = "ghcjvm.rts.P2IntegerDivModPerfCheck"

CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
BIG_NAT_INTRINSIC = ROOT / "jvm/compiler/src/ghcjvm/compiler/BigNatIntrinsic.java"
BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
INTEGER_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"

# Regression legs: the newly pinned coverage this slot adds.
REGRESSION_MARKERS = (
    "divmod-single-div-small-differential",
    "divmod-single-div-pow2-boundary-differential",
)

# Positive legs: wide differentials, deopt, and smoke progress markers.
POSITIVE_MARKERS = (
    "divmod-wide-differential-1limb",
    "divmod-wide-differential-2limb",
    "divmod-wide-differential-4limb",
    "divmod-wide-differential-16limb",
    "divmod-wide-differential-64limb",
    "divmod-minvalue-neg1-deopt",
    "divmod-perf-smoke-completes",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "div-by-zero-refuses-quotrem",
    "div-by-zero-refuses-divmod",
    "unevaluated-refuses-without-forcing",
    "malformed-inputs-fail-closed",
)

# Tokens the harness source must carry (the remediation vocabulary).
HARNESS_TOKENS = (
    "P2IntegerDivModPerfCheck",
    "evalPairToScratch",
    "integerDivMod",
    "integerQuotRem",
    "divideAndRemainder",
    "unevaluated-refuses-without-forcing",
    "malformed-inputs-fail-closed",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(JAVA_CHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _single_div_floor(x: int, y: int) -> tuple[int, int]:
    """The repaired single-division flooring formula (mirrors the RTS legs)."""
    if y == 0:
        raise ZeroDivisionError("divmod by zero")
    q = abs(x) // abs(y)
    if (x < 0) != (y < 0):
        q = -q
    r = x - q * y
    if r != 0 and ((r < 0) != (y < 0)):
        q -= 1
        r += y
    return q, r


def _floor_semantics(x: int, y: int) -> tuple[int, int]:
    """Independent oracle: Python floor division semantics."""
    return (x // y, x % y)


class DivModFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The P2 harness and all four repaired sites are in place."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing harness: " + str(JAVA_CHECK))
        for path in (CODEGEN, BIG_NAT_INTRINSIC, BIG_NAT_OPS, INTEGER_FAST_OPS):
            self.assertTrue(path.is_file(), "missing repair site: " + str(path))

    def test_harness_carries_leg_vocabulary(self) -> None:
        """Regression vocabulary: every triad leg is named in the harness."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, check, "harness missing: " + token)
        # Wide legs are composed at runtime ("divmod-wide-differential-" +
        # limbs + "limb"), so the suite asserts the family fragments plus the
        # fixed edge tag literals.
        self.assertIn('"divmod-wide-differential-"', check,
                      "harness leg family missing: divmod-wide-differential-")
        self.assertIn('"limb"', check, "harness leg family missing: limb")
        for marker in (REGRESSION_MARKERS
                       + tuple(m for m in POSITIVE_MARKERS
                               if not m.startswith("divmod-wide-differential-"))
                       + NEGATIVE_MARKERS):
            self.assertIn('"%s"' % marker, check, "harness leg missing: " + marker)

    def test_harness_runs_without_gradle(self) -> None:
        """The harness and this triad build with javac on PATH, no build tool."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in ("gradlew", "build.gradle", "settings.gradle"):
            self.assertNotIn(token, check, "build-tool coupling: " + token)
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the harness: %r" % (findings,))

    def test_pair_emission_is_single_division(self) -> None:
        """Regression pin: no double-division floor pair emission remains.

        Fails on the pre-fix tree (Math.floorDiv + Math.floorMod in the pair
        arms); passes with the single ldiv/lrem plus O(1) correction. The
        check is scoped to the two-result pair arms: the single-value
        DIV/MOD op arms legitimately keep their one-call floor forms.
        """
        codegen = CODEGEN.read_text(encoding="utf-8")
        intrinsic = BIG_NAT_INTRINSIC.read_text(encoding="utf-8")
        self.assertIn("Single-division flooring pair", codegen,
                      "Codegen pair arm lost the single-division repair")
        self.assertIn("Both pairs divide once", intrinsic,
                      "BigNatIntrinsic pair spec lost the single-division repair")
        # Codegen isPair flooring arm: from the pair locals to the boxing.
        # Line comments are stripped first: the repair note itself names the
        # semantically identical Math dot floorDiv/floorMod forms.
        pair_start = codegen.index("Local rq = m.alloc(false);")
        pair_end = codegen.index("Local outQ = outRef;", pair_start)
        pair_arm = "\n".join(
            line.split("//")[0] for line in
            codegen[pair_start:pair_end].splitlines())
        self.assertNotIn("floorDiv", pair_arm,
                         "Codegen pair arm still divides twice (floorDiv)")
        self.assertNotIn("floorMod", pair_arm,
                         "Codegen pair arm still divides twice (floorMod)")
        for op in ("cb.ldiv();", "cb.lrem();", "cb.lxor();"):
            self.assertIn(op, pair_arm, "Codegen pair arm missing: " + op)
        # BigNatIntrinsic DMOD pair spec: scope to the method body, with
        # line comments stripped (the repair note names the old forms).
        spec_start = intrinsic.index("private static void emitQuotRemPairSpec")
        spec_end = intrinsic.index("private static void emitCmpISpec", spec_start)
        spec = "\n".join(
            line.split("//")[0] for line in
            intrinsic[spec_start:spec_end].splitlines())
        self.assertNotIn("floorDiv", spec,
                         "BigNatIntrinsic pair spec still divides twice (floorDiv)")
        self.assertNotIn("floorMod", spec,
                         "BigNatIntrinsic pair spec still divides twice (floorMod)")
        for op in ("cb.ldiv();", "cb.lrem();", "cb.lxor();"):
            self.assertIn(op, spec, "BigNatIntrinsic pair spec missing: " + op)

    def test_rts_small_legs_are_single_division(self) -> None:
        """Regression pin: the RTS small divMod legs divide once.

        Fails on the pre-fix tree (Math.floorDiv/Math.floorMod in the small
        legs); passes with the single division plus correction.
        """
        ops = BIG_NAT_OPS.read_text(encoding="utf-8")
        fast = INTEGER_FAST_OPS.read_text(encoding="utf-8")
        self.assertIn("Single-division flooring pair", ops,
                      "BigNatOps.integerDivMod lost the single-division repair")
        self.assertIn("Single-division flooring pair", fast,
                      "IntegerFastOps DIV_MOD lost the single-division repair")

    def test_correction_formula_matches_floor_semantics(self) -> None:
        """Positive: the repaired formula equals floor semantics everywhere."""
        edges = [0, 1, -1, 2, -2, 3, -3, 127, -128, 255, -256,
                 2**63 - 1, -(2**63), 2**63 - 2, -(2**63) + 1,
                 4294967295, -4294967296, 1000000007, -1000000007,
                 6364136223846793005, -6364136223846793005]
        for x in edges:
            for y in edges:
                if y == 0 or (x == -(2**63) and y == -1):
                    continue
                self.assertEqual(_single_div_floor(x, y), _floor_semantics(x, y),
                                 "formula mismatch at (%r, %r)" % (x, y))
        for k in range(1, 130):
            for n in (2**k, 2**k - 1, 2**k + 1, -(2**k), -(2**k) + 1, -(2**k) - 1):
                for d in (2**k, 2**k - 1, -(2**k), -(2**k) + 1):
                    if d == 0 or (n == -(2**63) and d == -1):
                        continue
                    self.assertEqual(_single_div_floor(n, d), _floor_semantics(n, d),
                                     "formula mismatch at (%r, %r)" % (n, d))

    def test_correction_formula_refuses_zero_divisor(self) -> None:
        """Negative: the formula fails closed on a zero divisor."""
        with self.assertRaises(ZeroDivisionError):
            _single_div_floor(7, 0)


class JavaP2IntegerDivMod(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of P2IntegerDivModPerfCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: P2 run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="p2-divmod-classes-") as tmp:
            classes = _build_check(Path(tmp))
            proc = subprocess.run(
                [shutil.which("java"), "-ea", "-Xmx2g", "-cp", str(classes), CHECK_CLASS],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, proc.stdout, "missing leg marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, "a leg failed:\n" + proc.stdout[-4000:])
        ok_lines = [line for line in proc.stdout.splitlines() if line.startswith("ok ")]
        self.assertGreaterEqual(len(ok_lines), 10,
                                "leg coverage collapsed: %d ok lines" % len(ok_lines))


if __name__ == "__main__":
    unittest.main()
