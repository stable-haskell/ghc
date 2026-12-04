# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the lambda/spec-loop B3 slice.

``LambdaLiftPass`` repairs nested captures with one free-key sweep per
closure body (replacing one ``occursFree`` scan per inserted capture) and
returns the input identically when the extra-argument list is empty;
``OptimisticEval`` speculates a second Tier-2 level through a different
callee (``tier2:speculated-total-chained``) while every level still
re-checks self-reference and Tier-1 totality; ``SpeculativeIsLoopLowering``
validates update-chain single-use with one use-count sweep over the
recursive arm (replacing one counter scan pair per spine binder). No
workload, module, symbol, literal, or constant is recognized anywhere.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the closed-loop zero-parameter float, the literal-through-
  chain Tier-2 admission, the chained-wrapper Tier-2 admission, and the
  exact 8-case fused add shape a revert loses;
* positive (``+``): the nested-capture repair with threaded parameter, the
  wired ``default`` pipeline end to end, and the smaller mul/xor fast
  shapes (overflow-checked vs. bitwise-direct);
* negative (``-``): escaping locals, over-budget captures, no-escape
  joins, word-lane literals, raising primops, three-deep chains, partial
  operators, boxed indices, and escaping entries all refuse fail-closed.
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
    ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/LambdaLiftPass.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java",
    ROOT / "jvm/compiler/src/ghcjvm/compiler/SpeculativeIsLoopLowering.java",
)
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfLambdaSpecLoopB3Check.java"

# Workload ids that must never shape the optimization code
# (INV-QUAL-006: zero workload special-casing).
# Matching is whole-word: ordinary vocabulary must not trip the gate.
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "sieve",
    "spectral",
    "rbtree",
    "rb-tree",
    "bytestring",
    "json-parse",
    # NOTE: "bignum" is intentionally absent: GHC.Internal.Bignum.Integer
    # is the domain module path the loop matcher validates, not a workload.
    "tak",
    "collatz",
    "primes",
    "word-bitops",
    "thunk-sieve",
)

# Regression markers per pass file: the new machinery a revert loses.
REGRESSION_TOKENS = {
    "LambdaLiftPass.java": (
        "sweepFreeKeys",
        "sweepFreeKeysInto",
        "sweepFreeArgs",
        "extra.isEmpty()",
        "Single-pass free keys",
    ),
    "OptimisticEval.java": (
        "speculated-total-chained",
        "headCalleeKey",
        "different callee",
    ),
    "SpeculativeIsLoopLowering.java": (
        "countUses",
        "UseCounts",
        "getOrDefault",
    ),
}

# Only pre-existing system-property read allowed (INV-QUAL-006: no new flags).
ALLOWED_PROPERTIES = (
    "ghcjvm.optimisticEval",
)

# Java-check legs that must exist in the committed check.
CHECK_LEGS = (
    "regressionClosedLoopFloat",
    "closedLoopDoc",
    "regressionLitThunk",
    "intBoxCon",
    "regressionChainedWrapper",
    "regressionLoopFusesAdd",
    "loopDoc",
    "docLoop",
    "countCaseE",
    "findWorker",
    "positiveNestedCapture",
    "nestedLoopDoc",
    "nestedCaptureRepaired",
    "positiveDefaultWiredLift",
    "positiveLoopMul",
    "positiveLoopXor",
    "negativeEscapeLift",
    "escapingDoc",
    "negativeOversizedFree",
    "negativeNoEscapeJoin",
    "markLoopNoEscape",
    "negativeNumberLit",
    "negativeRaiseOp",
    "negativeThreeChain",
    "negativeLoopMod",
    "negativeLoopIndex",
    "negativeLoopEntry",
    "loopLet",
    "loopExternals",
    "hasPrimop",
    "compileDoc",
    "checkLoader",
    "allocatesThunk",
    "runEntry3",
    "runEntry3Nest",
    "siteReason",
)

# Positive (+) markers the Java check must print.
POSITIVE_MARKERS = (
    "ok b3: b3: regression closed loop lifts once",
    "ok b3: b3: regression closed float adds zero parameters",
    "ok b3: b3: regression closed pre/post agree",
    "ok b3: b3: regression literal chain is tier-2 eager",
    "ok b3: b3: regression literal site is tier-2",
    "ok b3: b3: regression literal allocates no thunk",
    "ok b3: b3: regression literal executes exactly",
    "ok b3: b3: regression chained wrapper is tier-2 eager",
    "ok b3: b3: regression add loop fuses",
    "ok b3: b3: regression add fusion accounts once",
    "ok b3: b3: regression add fast shape is 8 cases",
    "ok b3: b3: regression add carries the overflow check",
    "ok b3: b3: regression add worker has 3 formals",
    "ok b3: b3: positive nested capture lifts once",
    "ok b3: b3: positive nested float carries the parameter",
    "ok b3: b3: positive nested capture repaired",
    "ok b3: b3: positive nested pre/post agree",
    "ok b3: b3: positive default pipeline lifts",
    "ok b3: b3: positive default pre/post agree",
    "ok b3: b3: positive mul loop fuses",
    "ok b3: b3: positive mul fast shape is 5 cases",
    "ok b3: b3: positive mul carries the overflow check",
    "ok b3: b3: positive xor loop fuses",
    "ok b3: b3: positive xor fast shape is 4 cases",
    "ok b3: b3: positive xor needs no overflow check",
    "perf-lambda-spec-loop-b3-cases ok",
)

# Negative (-) markers the Java check must print.
NEGATIVE_MARKERS = (
    "ok b3: b3: negative escaping local never lifts",
    "ok b3: b3: negative over-budget capture never lifts",
    "ok b3: b3: negative no-escape join never lifts",
    "ok b3: b3: negative number literal stays lazy",
    "ok b3: b3: negative raise stays lazy",
    "ok b3: b3: negative three-chain stays lazy",
    "ok b3: b3: negative mod operator refuses fusion",
    "ok b3: b3: negative mod refusal names the operator",
    "ok b3: b3: negative boxed index refuses fusion",
    "ok b3: b3: negative boxed index refusal names the index",
    "ok b3: b3: negative escaping entry refuses fusion",
    "ok b3: b3: negative escaping entry refusal names the call",
)


def _code_without_comments(source: str) -> str:
    """Strip line/block comments; doc comments may name workload shapes."""
    no_line = re.sub(r"//.*", "", source)
    return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)


class LambdaSpecLoopB3Files(unittest.TestCase):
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

    def test_no_new_flags_in_pass(self) -> None:
        """INV-QUAL-006: the slice adds zero new flags or toggles."""
        for path in PASSES:
            code = _code_without_comments(path.read_text(encoding="utf-8"))
            for line in code.splitlines():
                self.assertIsNone(
                    re.search(r"getenv|-Dghcjvm", line),
                    "%s new flag or toggle: %s" % (path.name, line.strip()))
            props = set(re.findall(r"getProperty\(\"([^\"]+)\"", code))
            self.assertLessEqual(
                props, set(ALLOWED_PROPERTIES),
                "%s reads unexpected properties: %s" % (path.name, props))

    def test_regression_markers_present(self) -> None:
        """The new machinery a revert loses."""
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
             / "PerfLambdaSpecLoopB3Check.class")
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
    cmd.extend(["-cp", cp, "ghcjvm.compiler.PerfLambdaSpecLoopB3Check"])
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=600)


class JavaLambdaSpecLoopB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _built_classes() is None:
            raise unittest.SkipTest(
                "built compiler-test classes absent "
                "(run compiler-test-build-fast first)")
        cls.proc = _run_check()
        cls.proc_int = _run_check(["-Xint"])

    def test_positive_legs_pass(self) -> None:
        """Closed floats, chained speculation, and fused loops agree."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "PerfLambdaSpecLoopB3Check failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "check reported failures:\n" + proc.stdout[-4000:])

    def test_negative_legs_pass(self) -> None:
        """Refusals stay fail-closed with exact reasons."""
        proc = self.proc
        self.assertEqual(proc.returncode, 0,
                         "PerfLambdaSpecLoopB3Check failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)

    def test_xint_legs_pass(self) -> None:
        """The full triad holds under the interpreter too."""
        proc = self.proc_int
        self.assertEqual(proc.returncode, 0,
                         "PerfLambdaSpecLoopB3Check (-Xint) failed:\n"
                         + proc.stderr[-4000:] + "\n" + proc.stdout[-4000:])
        for marker in (*POSITIVE_MARKERS, *NEGATIVE_MARKERS):
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "check reported failures:\n" + proc.stdout[-4000:])


if __name__ == "__main__":
    unittest.main()
