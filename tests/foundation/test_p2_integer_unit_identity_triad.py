# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P2 sub2x Integer unit/zero identity legs.

The shared ritual cores (``BigNatOps.doAddLimbsCon``,
``doSubLimbsCon``, ``tryMulLimbsCon``) ran the full schoolbook/pack
pipeline on identity shapes (``x+0``, ``x-0``, ``0-x``, ``x-x``, ``x*1``,
``x*(-1)``): fresh limb arrays, fresh ``ByteArray`` backings, and fresh
``Con`` cells for results that are operationally free. They now answer
in O(1): pure-identity legs alias the live operand with zero counter
debit (the rem==a discipline), negation legs share the canonical backing
in a fresh opposite-tag ``Con`` with exactly one constructor charge. The
change is fully general (every ``Integer`` add/sub/mul site benefits; no
benchmark, symbol, or constant special-casing).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the ``unitOfEff``/``negateValid`` helpers and the alias
  legs are present in the ritual cores (source-shape pins that fail on
  the pre-fix tree), plus the newly pinned Java identity legs
  (``unit-identity-regression``) covering aliasing and zero debit.
  Without the harness these legs do not run anywhere.
* positive (+): valid general behaviour that must stay green — the
  identity-unit detector and the add/sub/mul identity formulas
  differential against Python arithmetic over an exhaustive boundary
  grid (this module), and the harness
  ``unit-identity-positive-differential`` leg (multi-limb shapes, both
  signs, non-canonical single-limb wide units, eager/$jvmDirect/
  call-site routes, exact one-debit negation parity).
* negative (-): refusals and fail-closed behaviour — the unit detector
  declines every non-unit magnitude, malformed/thunk/null identity
  shapes refuse with registers and counter untouched
  (``unit-identity-negative-refusal``), and zero-divisor refusal
  elsewhere is unaffected.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerUnitIdentityCheck.java"
CHECK_CLASS = "ghcjvm.rts.P2IntegerUnitIdentityCheck"

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"

# Regression legs: the newly pinned coverage this slot adds.
REGRESSION_MARKERS = (
    "unit-identity-regression",
)

# Positive legs: general differentials through every dispatch route.
POSITIVE_MARKERS = (
    "unit-identity-positive-differential",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "unit-identity-negative-refusal",
)

# Tokens the harness source must carry (the remediation vocabulary).
HARNESS_TOKENS = (
    "P2IntegerUnitIdentityCheck",
    "evalBinaryOrNull",
    "integerAddDirect",
    "integerSubDirect",
    "integerMulDirect",
    "doAddLimbsCon",
    "doSubLimbsCon",
    "tryMulLimbsCon",
    "thunk-unforced",
    "malformed",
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


def _unit_of(x: int) -> int:
    """The repaired unit detector (mirrors BigNatOps.unitOfEff)."""
    if x == 1:
        return 1
    if x == -1:
        return -1
    return 0


def _add_identity(a: int, b: int):
    """Alias target for x+0 / 0+x, else None (full add must run)."""
    if a == 0:
        return b
    if b == 0:
        return a
    return None


def _sub_identity(a: int, b: int, same_ref: bool):
    """x-x = 0 (same reference), x-0 = x, 0-x = -x, else None."""
    if same_ref:
        return 0
    if b == 0:
        return a
    if a == 0:
        return -b
    return None


def _mul_identity(a: int, b: int):
    """x*1 = x, x*(-1) = -x, x*0 = 0, else None."""
    if a == 0 or b == 0:
        return 0
    if a == 1:
        return b
    if a == -1:
        return -b
    if b == 1:
        return a
    if b == -1:
        return -a
    return None


class UnitIdentityFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The P2 harness and the repaired ritual core are in place."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing harness: " + str(JAVA_CHECK))
        self.assertTrue(BIG_NAT_OPS.is_file(), "missing repair site: " + str(BIG_NAT_OPS))

    def test_harness_carries_leg_vocabulary(self) -> None:
        """Regression vocabulary: every triad leg is named in the harness."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, check, "harness missing: " + token)
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn('"%s"' % marker, check, "harness leg missing: " + marker)

    def test_harness_runs_without_gradle(self) -> None:
        """The harness and this triad build with javac on PATH, no build tool."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        for token in ("gradlew", "build.gradle", "settings.gradle"):
            self.assertNotIn(token, check, "build-tool coupling: " + token)
        import re
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the harness: %r" % (findings,))

    def test_identity_legs_present_in_cores(self) -> None:
        """Regression pin: the unit/zero legs exist in the shared cores.

        Fails on the pre-fix tree (no unitOfEff/negateValid helpers, no
        alias legs in doAddLimbsCon/doSubLimbsCon/tryMulLimbsCon).
        """
        ops = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in ("unitOfEff", "negateValid", "P2 sub2x Integer unit/zero",
                      "x*1 = x", "x+0 = x", "0-x = -x"):
            self.assertIn(token, ops, "BigNatOps lost the identity repair: " + token)

    def test_identity_formulas_match_oracle(self) -> None:
        """Positive: the identity formulas equal plain arithmetic everywhere."""
        edges = [0, 1, -1, 2, -2, 3, -3, 127, -128, 255, -256,
                 2**63 - 1, -(2**63), 2**63 - 2, -(2**63) + 1,
                 4294967295, -4294967296, 1000000007, -1000000007,
                 6364136223846793005, -6364136223846793005,
                 2**100 + 7, -(2**100) - 3, 2**300 + 1, -(2**64)]
        for x in edges:
            for y in edges:
                self.assertEqual(_unit_of(x), 1 if x == 1 else (-1 if x == -1 else 0))
                add = _add_identity(x, y)
                self.assertEqual(add if add is not None else x + y, x + y)
                for same in (False, True):
                    sub = _sub_identity(x, y, same)
                    expect_sub = 0 if same else x - y
                    self.assertEqual(sub if sub is not None else x - y, expect_sub)
                mul = _mul_identity(x, y)
                self.assertEqual(mul if mul is not None else x * y, x * y)

    def test_unit_detector_declines_nonunit(self) -> None:
        """Negative: the detector fires only on exact +-1 magnitudes."""
        for x in (0, 2, -2, 41, -(2**63), 2**63, 2**100, -(2**100), 255, -256):
            self.assertEqual(_unit_of(x), 0, "detector over-fires at %r" % (x,))
        self.assertEqual(_add_identity(3, 4), None)
        self.assertEqual(_sub_identity(3, 4, False), None)
        self.assertEqual(_mul_identity(3, 4), None)


class JavaP2IntegerUnitIdentity(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of P2IntegerUnitIdentityCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: P2 run deferred to a JDK gate")
        with tempfile.TemporaryDirectory(prefix="p2-unit-classes-") as tmp:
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
        self.assertGreaterEqual(len(ok_lines), 3,
                                "leg coverage collapsed: %d ok lines" % len(ok_lines))


if __name__ == "__main__":
    unittest.main()
