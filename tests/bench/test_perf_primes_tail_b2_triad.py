# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the tail-loop-b2 copy-budget and literal-settle slice.

``TailLoopPass`` floats directly nested prim case towers under a copy
budget (inner arms times outer arms, at most ``MAX_COPIES``) over the
duplicated part of the outer case, and settles floated arms carrying a
manifest literal under a ``prim`` outer to their taken arm (dropping the
dispatch, or substituting the literal for the binder). The corpus census
behind the slice (83 readable ``.jstg.json`` fixtures) shows 3024
prim-inner towers, 2180 of them with 5-7 inner arms the old per-arm caps
refused, and 322 floated literal arms that settle with zero capture
failures; a countdown loop over a five-arm literal tower runs 2.24x
faster with byte-identical outputs.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the ``Note [Tail loop]`` contract, the ``MAX_COPIES`` /
  ``CASE_LIT_SETTLE`` / ``settleLitArm`` / ``duplicatedNodes`` rules, and
  the ``Substitution``-through-literal matcher a revert loses.
* positive (``+``): the five-arm tower floats, all three literal arms
  settle to bare bodies, and the settled tower executes exactly
  (``v + 100`` on every edge) through the verifying loader.
* negative (``-``): a nine-copy tower never floats, a stuck literal keeps
  its moved case, and a tower with no literal arms never settles -- all
  still verifying cleanly.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/TailLoopPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/TailLoopOptCheck.java"

# Workload ids that must never shape the optimization code
# (INV-QUAL-006: zero workload special-casing).
# Matching is whole-word: ordinary vocabulary must not trip the gate.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "thunk-rbtree",
    "higher-order-pap",
    "nqueens",
    "rbtree",
    "rb-tree",
    "bytestring",
    "json-parse",
    "bignum",
    "tak",
    "collatz",
    "primes",
    "word-bitops",
    "thunk-sieve",
)

# Regression markers: the Note contract, the copy budget, the settle rule,
# and the capture-safe substitution a revert loses.
REGRESSION_TOKENS = (
    "Note [Tail loop]",
    "MAX_COPIES",
    "CASE_LIT_SETTLE",
    "case-of-case-lit",
    "settleLitArm",
    "duplicatedNodes",
    "Substitution.apply",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionCopyBudgetFloat",
    "regressionSettleLit",
    "positiveSettleExec",
    "negativeSettleStays",
    "regressionTailLoopFloat",
    "regressionSaturatedPermuted",
    "regressionLoopBodyFlatten",
    "positiveDefaultWired",
    "negativeTailLoopStays",
    "testForNameWired",
    "settledArmCases",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok tlo: regression copy budget floats the five-arm tower",
    "ok tlo: regression five-arm scrutinee is direct",
    "ok tlo: regression literal arms settle",
    "ok tlo: regression settled arms carry no dispatch",
    "ok tlo: positive settled tower pre/post agree",
    "tail-loop-opt-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok tlo: negative nine-copy tower never floats",
    "ok tlo: negative stuck literal keeps the moved case",
    "ok tlo: negative non-literal tower never settles",
    "ok tlo: negative oversized nest never floats",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class TailLoopB2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass change and its Java check are in place."""
        for path in (PASS, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing_in_pass(self) -> None:
        """INV-QUAL-006: no workload id shapes the optimization."""
        code = _code_without_comments(PASS.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "pass special-cases workload %r" % token)

    def test_no_benchmark_special_casing_in_check(self) -> None:
        """INV-QUAL-006: the committed check is workload-agnostic too."""
        code = _code_without_comments(
            CHECK.read_text(encoding="utf-8"))
        for token in FORBIDDEN_TOKENS:
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), code, re.I),
                "check special-cases workload %r" % token)

    def test_no_module_or_symbol_recognition_in_pass(self) -> None:
        """The gates key on shapes and budgets, never on names.

        The only ``module()`` uses are the structural document rebuilds
        (every opt pass copies its input coordinates); no gate inspects a
        module, symbol, or binder name.
        """
        code = _code_without_comments(PASS.read_text(encoding="utf-8"))
        for line in code.splitlines():
            if re.search(r"getModule|getName", line):
                self.fail("module/symbol recognition: " + line.strip())
            for found in re.finditer(r"\bmodule\(\)", line):
                before = line[:found.start()]
                self.assertTrue(
                    before.rstrip().endswith("doc."),
                    "module recognition outside document rebuild: "
                    + line.strip())

    def test_no_new_flags_in_pass(self) -> None:
        """INV-QUAL-006: the slice adds zero new flags or toggles."""
        code = _code_without_comments(PASS.read_text(encoding="utf-8"))
        for line in code.splitlines():
            self.assertIsNone(
                re.search(r"getProperty|getenv|-Dghcjvm", line),
                "new flag or toggle: " + line.strip())

    def test_regression_markers_present(self) -> None:
        """The Note contract and the settle machinery a revert loses."""
        text = PASS.read_text(encoding="utf-8")
        for token in REGRESSION_TOKENS:
            self.assertIn(token, text,
                          "regression marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "TailLoopOptCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check(extra: list[str] | None = None) -> subprocess.CompletedProcess:
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "compiler", "compiler-test",
                            "validator"))
    cmd = [shutil.which("java"), "-Xverify:all", "-Xmx1g",
           "-XX:ActiveProcessorCount=4"]
    if extra:
        cmd.extend(extra)
    cmd.extend(["-cp", cp, "ghcjvm.compiler.TailLoopOptCheck"])
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaTailLoopB2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("java") is None:
            raise unittest.SkipTest("no working java on PATH")
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()

    def test_positive_legs_pass(self) -> None:
        """Copy-budget floats and settled towers evaluate exactly."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "TailLoopOptCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Budgets, stuck dispatches, and non-literal towers keep shape."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)


if __name__ == "__main__":
    unittest.main()
