# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the fold-case/loop-body-normalize P0 slice
(fix-foldcase-jstgverify).

Two Batch 98 soundness defects, fixed in general pass logic:

* ``FoldCasePass.foldConCase`` (and ``TailLoopPass.settleConArm`` by the
  same shape) substituted the taken arm's binders and returned the arm
  body outright while the body still read the deleted case binder,
  leaving an uncaptured outer local in a top-level closure body. The
  fix narrows such arms to the single taken case, keeping the binder.
* ``LoopBodyNormalizePass.flattenLet`` merged nested plain lets into
  one multi-bind non-recursive ``LetE``, which the wire format refuses
  (Reader V6.5). The fix emits nested single-bind lets instead.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the minimal failing-first JSTG shapes for both defects
  (a case-binder-reading taken arm through fold-case and tail-loop
  settling; nested plain lets through loop-body-normalize) verify and
  round-trip after the passes, never escaping a bare binder or a
  multi-bind non-recursive let;
* positive (``+``): valid constructor folds still eliminate the
  dispatch outright, tick-through normalization still floats (as nested
  singletons), everything verifies, passes ``Loader.check``, executes
  pre/post identically, and the wired pass list carries the fixes;
* negative (``-``): stuck dispatches, arity mismatches, colliding
  nests, and multi-bind groups keep their shape fail-closed, all still
  verifying cleanly.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PASSES = (
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/FoldCasePass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/LoopBodyNormalizePass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/TailLoopPass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/SaturatedTailCallPass.java",
)
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/FixFoldCaseJstgVerifyCheck.java"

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

# Regression markers per pass file: the Note contracts plus the exact
# new guard machinery a revert loses.
REGRESSION_TOKENS = {
    "FoldCasePass.java": (
        "Note [Fold case]",
        "foldConCase",
        "substConArgs",
        "disappears with the case",
    ),
    "LoopBodyNormalizePass.java": (
        "Note [Loop body normalize]",
        "innerBody",
        "Reader V6.5",
        "single-bind",
    ),
    "TailLoopPass.java": (
        "Note [Tail loop]",
        "settleConArm",
        "disappears with the dispatch",
    ),
    "SaturatedTailCallPass.java": (
        "Note [Saturated tail call]",
        "rebuildSite",
        "rewrapTicks",
    ),
}

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionBinderDangleFold",
    "regressionSettleDangle",
    "regressionNestedLetRoundTrip",
    "nestedLetDoc",
    "positiveValidConFold",
    "positiveNestedLets",
    "positiveWiredFixes",
    "negativeStays",
    "stuckConStays",
    "arityMismatchNarrows",
    "collidingLetsStay",
    "multiBindNeverMerges",
    "withProfGate",
    "topBody",
    "maxNonRecBinds",
    "roundTrip",
    "compileDoc",
    "checkLoader",
    "runInts",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok fx: regression binder-dangle fold verifies",
    "ok fx: regression binder-dangle fold keeps its dispatch",
    "ok fx: regression binder-dangle fold round-trips",
    "ok fx: regression settle-dangle verifies",
    "ok fx: regression settle-dangle keeps its dispatch",
    "ok fx: regression settle-dangle round-trips",
    "ok fx: regression nested lets verify",
    "ok fx: regression nested lets stay single-bind",
    "ok fx: regression nested lets round-trip",
    "ok fx: positive valid constructor fold eliminates the dispatch",
    "ok fx: positive valid fold pre/post agree",
    "ok fx: positive nested lets float through ticks",
    "ok fx: positive nested lets stay single-bind",
    "ok fx: positive nested lets pre/post agree",
    "ok fx: positive wired passes carry the fixes",
    "fix-foldcase-jstgverify-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok fx: negative stuck constructor keeps its shape",
    "ok fx: negative arity mismatch narrows fail-closed",
    "ok fx: negative colliding lets keep their nest",
    "ok fx: negative multi-bind groups never merge",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class FixFoldCaseJstgVerifyFiles(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The pass changes and their Java check are in place."""
        for path in (*PASSES, CHECK):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_no_benchmark_special_casing_in_pass(self) -> None:
        """INV-QUAL-006: no workload id shapes the optimization."""
        for path in PASSES:
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            for token in FORBIDDEN_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code, re.I),
                    "%s special-cases workload %r" % (path.name, token))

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
        for path in PASSES:
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            self._assert_no_recognition(path.name, code)

    @staticmethod
    def _assert_no_recognition(name: str, code: str) -> None:
        for line in code.splitlines():
            if re.search(r"getModule|getName", line):
                raise AssertionError(
                    name + " module/symbol recognition: " + line.strip())
            for found in re.finditer(r"\bmodule\(\)", line):
                before = line[:found.start()]
                if not before.rstrip().endswith("doc."):
                    raise AssertionError(
                        name + " module recognition outside document "
                        "rebuild: " + line.strip())

    def test_no_new_flags_in_pass(self) -> None:
        """INV-QUAL-006: the slice adds zero new flags or toggles."""
        for path in PASSES:
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            for line in code.splitlines():
                self.assertIsNone(
                    re.search(r"getProperty|getenv|-Dghcjvm", line),
                    "%s new flag or toggle: %s" % (path.name, line.strip()))

    def test_regression_markers_present(self) -> None:
        """The Note contracts and the new guard machinery a revert loses."""
        for path in PASSES:
            text = path.read_text(encoding="utf-8")
            for token in REGRESSION_TOKENS[path.name]:
                self.assertIn(token, text,
                              path.name + " marker missing: " + token)

    def test_check_covers_triad_legs(self) -> None:
        """The committed Java check covers the full triad."""
        text = CHECK.read_text(encoding="utf-8")
        for leg in CHECK_LEGS:
            self.assertIn(leg, text, "check leg missing: " + leg)


def _java_home_bin(tool: str) -> str | None:
    """Pinned JDK tool when JAVA_HOME names one, else PATH lookup."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / tool
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    found = shutil.which(tool)
    return found


def _built_classes() -> Path | None:
    """Built compiler-test classes, or None when not yet built."""
    test_classes = ROOT / ".build" / "jvm" / "compiler-test"
    probe = (test_classes / "ghcjvm" / "compiler"
             / "FixFoldCaseJstgVerifyCheck.class")
    if probe.is_file():
        return test_classes
    return None


def _run_check(extra: list[str] | None = None) -> subprocess.CompletedProcess:
    java = _java_home_bin("java")
    if java is None:
        raise unittest.SkipTest("no working java (JAVA_HOME or PATH)")
    cp = ":".join(str(ROOT / ".build" / "jvm" / m)
                  for m in ("rts", "rts-test", "compiler", "compiler-test",
                            "validator"))
    cmd = [java, "-Xverify:all", "-Xmx1g",
           "-XX:ActiveProcessorCount=4"]
    if extra:
        cmd.extend(extra)
    cmd.extend(["-cp", cp, "ghcjvm.compiler.FixFoldCaseJstgVerifyCheck"])
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


class JavaFixFoldCaseJstgVerifyTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()
        cls.proc_int = _run_check(["-Xint"])

    def test_positive_legs_pass(self) -> None:
        """Dangle/nest regressions verify and valid shapes still fire."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "FixFoldCaseJstgVerifyCheck failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "check refusal failure:\n" + proc.stdout[-4000:])

    def test_negatives_fail_closed(self) -> None:
        """Stuck/escaping/multi-bind shapes keep their shape."""
        out = self.proc.stdout
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out, "missing negative marker: " + marker)

    def test_interpreted_mode_agrees(self) -> None:
        """The triad is green under -Xint as well."""
        proc = self.proc_int
        self.assertEqual(proc.returncode, 0,
                         "FixFoldCaseJstgVerifyCheck (-Xint) failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL ", proc.stdout,
                         "check refusal failure (-Xint):\n"
                         + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
