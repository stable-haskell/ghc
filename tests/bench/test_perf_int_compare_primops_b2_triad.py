# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for scalar Int/Float/Double primop codegen compactness.

Covers ``jvm/compiler/src/ghcjvm/compiler/IntFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/CompareFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/FloatFamily.java``,
``jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java`` and
``jvm/compiler/src/ghcjvm/compiler/MinMaxFamily.java`` (compact
single-block emitters, branch-free selects, sign-bit negation, single
``Math`` min/max calls) with
``jvm/compiler/test/ghcjvm/compiler/PerfScalarPrimopsB2Check.java`` as the
executable leg:

* Regression: the optimized emitters carry no branch and no helper call
  where the pre-fix tree needed branch pairs and conversion calls
  (``negateFloat#``/``negateDouble#`` sign-bit flips,
  ``timesInt2#``/``mulIntMayOflo#`` branch-free selects), while every
  other scalar lane keeps its pinned compact shape. Every emitted class
  passes ``ClassFile.verify`` and every probe stays under
  ``FreqInlineSize``.
* Positive (+): every ``Int#`` arithmetic/shift/bitwise lane,
  ``quotRem``/``addIntC``/``subIntC``/``timesInt2``/``mulIntMayOflo``,
  all six ``Int#`` relations, the ``Int8#``/``Int16#``/``Int32#``
  arithmetic/quot/rem/shift/compare/narrow lanes, every
  ``Float#``/``Double#`` arithmetic/fused/cmp/convert/sqrt lane, and all
  four min/max rows agree with independent oracles over boundary
  vectors (``Long.MIN_VALUE``, ``MIN_VALUE``/``-1``, division edges,
  NaN payloads, ``-0.0``) through both the family map and the
  registered spec path.
* Negative (-): short operand lists and null builders fail closed
  deterministically; wrong arity, wrong operand/result reps, unknown
  primop names and phantom narrow widths refuse admission or resolve
  to nothing; no new flags, no per-name special-casing.

No timing assertions: this module pins the mechanism (admission
verdicts, emitted bytecode shape, linked outputs), not wall-clock
ratios.
"""

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OWNED_SOURCES = [
    ROOT / "jvm/compiler/src/ghcjvm/compiler/IntFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/CompareFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/DoubleFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/MinMaxFamily.java",
]
NEW_CHECKS = [
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfScalarPrimopsB2Check.java"
]
CHECK = "ghcjvm.compiler.PerfScalarPrimopsB2Check"
TAIL = "perf-scalar-primops-b2-cases ok"

# Markers introduced by this slice: absent before the fix, present after.
# The branch-free select pins the compact comparison policy; the sign-bit
# comment pins the call-free negation; the CompareFamily construction pins
# the single-owning-map int-lane rewiring.
REGRESSION_MARKERS = (
    "selectNonzero",
    "Sign-bit flip on the long carrier",
    "new CompareFamily()",
)

# Behavioral pins the new check exercises (present post-fix).
POSITIVE_PINS = (
    "positive int binary",
    "positive narrow",
    "positive float",
    "positive double",
    "positive minmax",
    "regression negate branch-free",
    "negative short operand list declines",
)

# Refusal machinery that must stay fail-closed (present post-fix).
NEGATIVE_SOURCE_PINS = (
    "selectNonzero",
    "Sign-bit flip on the long carrier",
    "single owning map",
)

FORBIDDEN_TOKENS = (
    "nofib",
    "spectral",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
    "word-bitops",
)


def _code_without_comments(text, suffix):
    if suffix == ".py":
        text = re.sub(r"(?m)^\s*#.*$", "", text)
    elif suffix == ".java":
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.S)
        text = re.sub(r"(?m)//.*$", "", text)
    return text.lower()


def _pre_change_parent(path, marker):
    """Revision before ``marker`` appeared in ``path`` (commit or worktree).

    Committed slices resolve through ``git log -S``; uncommitted working-tree
    changes resolve against ``HEAD`` when the tree introduces the marker.
    Returns ``None`` when absence before this slice cannot be established.
    """
    rev = subprocess.run(
        ["git", "log", "-S", marker, "--format=%H", "-1", "--", str(path)],
        cwd=ROOT, capture_output=True, text=True, check=True,
    ).stdout.strip().split()
    if rev:
        parent = subprocess.run(
            ["git", "rev-parse", rev[0] + "^"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.strip()
        blob = subprocess.run(
            ["git", "show", f"{parent}:{path}"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        if blob.returncode != 0:
            return parent
        return None if marker in blob.stdout else parent
    try:
        wt_has = marker in (ROOT / path).read_text()
    except OSError:
        return None
    if not wt_has:
        return None
    blob = subprocess.run(
        ["git", "show", f"HEAD:{path}"],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    if blob.returncode != 0:
        return "HEAD"
    return None if marker in blob.stdout else "HEAD"


def _run_java(extra_args=()):
    import os
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    cp = ":".join(
        str(ROOT / ".build/jvm" / p) for p in ("rts", "compiler", "compiler-test")
    )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args, "-cp", cp, CHECK],
        cwd=ROOT, capture_output=True, text=True, timeout=900,
    )
    return proc


class B2RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self):
        for marker in REGRESSION_MARKERS:
            found = any(marker in p.read_text()
                        for p in list(OWNED_SOURCES) + list(NEW_CHECKS))
            self.assertTrue(found, f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self):
        targets = {
            "selectNonzero": OWNED_SOURCES[1],
            "Sign-bit flip on the long carrier": OWNED_SOURCES[2],
            "new CompareFamily()": OWNED_SOURCES[0],
        }
        for marker, path in targets.items():
            rel = str(path.relative_to(ROOT))
            parent = _pre_change_parent(rel, marker)
            self.assertIsNotNone(
                parent, f"marker {marker!r} already present before this slice")

    def test_regression_java_check_passes(self):
        proc = _run_java()
        self.assertEqual(proc.returncode, 0,
                         f"java check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn(TAIL, proc.stdout)

    def test_regression_java_check_passes_interpreted(self):
        proc = _run_java(("-Xint",))
        self.assertEqual(proc.returncode, 0,
                         f"java -Xint check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn(TAIL, proc.stdout)


class B2PositiveTest(unittest.TestCase):
    def test_positive_source_pins_present(self):
        text = NEW_CHECKS[0].read_text()
        for pin in POSITIVE_PINS:
            self.assertIn(pin, text, f"missing positive pin: {pin}")

    def test_positive_java_legs_green(self):
        proc = _run_java()
        for leg in ("positive int binary", "positive int compares",
                    "positive narrow Int8#", "positive narrow Int16#",
                    "positive narrow Int32#", "positive float arith",
                    "positive float compares", "positive float converts",
                    "positive double arith", "positive double compares",
                    "positive double converts", "positive minmax",
                    "regression int compare shape",
                    "regression minmax shape",
                    "regression arith shape"):
            self.assertIn(leg, proc.stdout, f"missing leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java()
        self.assertNotIn("FAIL", proc.stdout)
        self.assertIn("PASS", proc.stdout)


class B2NegativeTest(unittest.TestCase):
    def test_negative_source_pins_present(self):
        haystack = "\n".join(p.read_text() for p in OWNED_SOURCES)
        for pin in NEGATIVE_SOURCE_PINS:
            self.assertIn(pin, haystack, f"missing negative pin: {pin}")

    def test_negative_java_refusals_green(self):
        proc = _run_java()
        for leg in ("negative short operand list declines",
                    "negative null builder declines",
                    "negative unknown and phantom names decline",
                    "negative admission refusals decline"):
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_no_special_casing_or_flags(self):
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("-dghcjvm", code, f"{path.name} adds a -D flag")
            self.assertNotIn("system.getproperty", code,
                             f"{path.name} reads system properties")
            self.assertNotIn("system.getenv", code,
                             f"{path.name} reads the environment")
            self.assertNotIn("getmodule(", code,
                             f"{path.name} reaches into modules")
            self.assertNotIn("benchmarkharness", code,
                             f"{path.name} couples to the harness")

    def test_negative_added_lines_have_no_new_flags(self):
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", *[str(p.relative_to(ROOT))
                                           for p in OWNED_SOURCES if p.exists()]],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            if status.startswith("??"):
                added += "\n" + path.read_text()
        lowered = added.lower()
        for tok in ("-dghcjvm", "system.getproperty", "system.getenv",
                    "benchmarkharness", "int-compare-primops"):
            self.assertNotIn(tok, lowered, f"added lines contain {tok!r}")

    def test_negative_flag_sprawl_audit_clean(self):
        audit = ROOT / "scripts/audit_flag_sprawl.py"
        if not audit.exists():
            self.skipTest("flag-sprawl auditor not present in this checkout")
        proc = subprocess.run(["python3", str(audit), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"flag-sprawl audit failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
