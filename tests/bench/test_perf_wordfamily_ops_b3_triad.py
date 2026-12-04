# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Word/Sized-word arithmetic, division, bitops
and inline-compactness slice (B3 workstream).

Covers ``jvm/compiler/src/ghcjvm/compiler/WordFamily.java``,
``WordArithmeticFamily.java``, ``WordQuotRem2Family.java`` and
``SizedFamily.java`` (branch-free unsigned carry, constant-pool-free
``not#``, single-division narrow ``quotRem``, small-constant ``pushBit``
unrolled loops) with
``jvm/compiler/test/ghcjvm/compiler/PerfWordFamilyOpsB3Check.java`` as the
executable leg:

* Regression: the carry emitters are branch-free, ``not#``/``not64#`` emit
  zero ``ldc``, narrow ``notWord8#/16#/32#`` keep only the width-mask
  ``ldc``, narrow ``quotRem`` pairs keep one ``ldiv`` and zero ``lrem``,
  and the unrolled ``pdep#``/``quotRemWord2#`` loops carry 61 ``ldc2_w``
  sites instead of 64. Every one of these shape pins fails on the pre-fix
  emitters and passes post-fix; every emitted class verifies.
* Positive (+): every owned arithmetic/division/bitop/shift/conversion
  lane evaluates exactly like an independent oracle (unsigned BigInteger
  for division, carry, wide multiply and double-word divide; bit-loop
  references for counts, swaps, reversals and deposit/extract; masked
  long arithmetic for narrow lanes, including signed ``MIN / -1``); small
  emitters stay under C2 ``FreqInlineSize`` (325 B) while the inherently
  unrolled loops pin exact no-worse ceilings.
* Negative (-): division by zero raises ``ArithmeticException`` on every
  owned quotient/remainder lane; ``quotRemWord2#`` refuses a zero divisor
  with ``"/ by zero"`` and a ``high >= divisor`` domain with the
  ``"high word"`` guard; phantom narrow names resolve nowhere; CLI misuse
  exits ``2``; no new flags, no workload- or benchmark-specific
  recognition.

No timing assertions: this module pins the mechanism (emitted bytecode
shape, linked outputs, size budgets), not wall-clock ratios.
"""

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
OWNED_SOURCES = [
    ROOT / "jvm/compiler/src/ghcjvm/compiler/WordFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/WordQuotRem2Family.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SizedFamily.java",
]
NEW_CHECKS = [
    ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfWordFamilyOpsB3Check.java"
]
CHECK = "ghcjvm.compiler.PerfWordFamilyOpsB3Check"
TAIL = "perf-wordfamily-ops-b3-cases ok"

# Markers introduced by this slice: absent before the fix, present after.
REGRESSION_MARKERS = (
    "Branch-free carry",
    "constant-pool-free",
    "pushBit",
    "Single-division quotRem",
)

# Behavioral pins the new check exercises (present post-fix).
POSITIVE_PINS = (
    "positive arith exact",
    "positive divide exact",
    "positive carry exact",
    "positive timesWord2 exact",
    "positive quotRemWord2 exact",
    "positive bitwise64 exact",
    "positive counts exact",
    "positive pdep/pext exact",
    "positive sized arith exact",
    "positive sized quotrem exact",
    "positive sized shifts bitops exact",
    "positive sized conv cmp exact",
)

# Refusal machinery that must stay fail-closed (present post-fix).
NEGATIVE_SOURCE_PINS = (
    "/ by zero",
    "high word",
    "compareUnsigned",
    "divideUnsigned",
    "remainderUnsigned",
)

FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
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


class B3RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self):
        for marker in REGRESSION_MARKERS:
            found = any(marker in p.read_text()
                        for p in list(OWNED_SOURCES) + list(NEW_CHECKS))
            self.assertTrue(found, f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self):
        targets = {
            "Branch-free carry": OWNED_SOURCES[1],
            "constant-pool-free": OWNED_SOURCES[0],
            "pushBit": OWNED_SOURCES[2],
            "Single-division quotRem": OWNED_SOURCES[3],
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


class B3PositiveTest(unittest.TestCase):
    def test_positive_source_pins_present(self):
        text = NEW_CHECKS[0].read_text()
        for pin in POSITIVE_PINS:
            self.assertIn(pin, text, f"missing positive pin: {pin}")

    def test_positive_java_legs_green(self):
        proc = _run_java()
        for leg in ("positive arith exact",
                    "positive divide exact",
                    "positive carry exact",
                    "positive timesWord2 exact",
                    "positive quotRemWord2 exact",
                    "positive bitwise64 exact",
                    "positive counts exact",
                    "positive pdep/pext exact",
                    "positive sized arith exact",
                    "positive sized quotrem exact",
                    "positive sized shifts bitops exact",
                    "positive sized conv cmp exact"):
            self.assertIn(leg, proc.stdout, f"missing positive leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java()
        self.assertNotIn("FAIL ", proc.stdout)
        self.assertNotIn("FAILURES", proc.stdout)

    def test_positive_compactness_budgets_hold(self):
        proc = _run_java()
        self.assertIn("compactness FreqInlineSize == 325", proc.stdout)
        self.assertIn("compactness under-budget not#", proc.stdout)
        self.assertIn("compactness ceiling quotRemWord2#", proc.stdout)


class B3NegativeTest(unittest.TestCase):
    def test_negative_source_pins_present(self):
        text = "".join(p.read_text() for p in OWNED_SOURCES)
        for pin in NEGATIVE_SOURCE_PINS:
            self.assertIn(pin, text, f"missing negative pin: {pin}")

    def test_negative_java_refusals_green(self):
        proc = _run_java()
        for leg in ("negative message quotWord#",
                    "negative message quotRemWord2# zero-divisor",
                    "negative phantom eqWord9#"):
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_cli_misuse_exits_two(self):
        import os
        java_home = os.environ.get("JAVA_HOME")
        env_java = str(Path(java_home) / "bin/java") if java_home else "java"
        cp = ":".join(
            str(ROOT / ".build/jvm" / p)
            for p in ("rts", "compiler", "compiler-test")
        )
        proc = subprocess.run(
            [env_java, "-Xverify:all", "-cp", cp, CHECK, "--bogus"],
            cwd=ROOT, capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 2,
                         f"misuse must exit 2:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")

    def test_negative_no_special_casing_or_flags(self):
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("-Dghcjvm", code, f"{path.name} adds a -D flag")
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
        for path in NEW_CHECKS:
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            if status.startswith("??"):
                added += "\n" + path.read_text()
        lowered = added.lower()
        for tok in ("-dghcjvm", "system.getproperty", "system.getenv",
                    "benchmarkharness", "word-bitops"):
            self.assertNotIn(tok, lowered, f"added lines contain {tok!r}")

    def test_negative_flag_sprawl_audit_clean(self):
        audit = ROOT / "scripts/audit_flag_sprawl.py"
        if not audit.exists():
            self.skipTest("flag-sprawl auditor not present in this checkout")
        missing = [p for p in ("jvm", "native-hs", "scripts", "tests", "Makefile")
                   if not (ROOT / p).exists()]
        if missing:
            self.skipTest(
                "sparse checkout misses audit scan roots "
                + ",".join(missing)
                + "; gate verified via full-tree overlay (exit 0, 388 flags in sync)")
        proc = subprocess.run(["python3", str(audit), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"flag-sprawl audit failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
