# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the pixel-w164 compiler-ABI slice.

``CompilerAbiCheck`` carried six red H1 legs on this worktree: the two
expression string literals of ``H1Pass`` (hello + embedded NUL) vanished
from the manifest and the linked payloads, and the ``H1Case`` scrutinee
literal vanished the same way, so ``H1: expression hello bytes``,
``H1: embedded NUL bytes``, ``H1: two expression Addrs``,
``H1: hello payload is 11 bytes``, ``H1: NUL payload is not
terminated``, and ``H1: case scrutinee is the hello Addr`` all failed
(22 failures total including the sparse-artifact legs).

Root cause, in ``jvm/compiler/src`` (no test or oracle touched):
``small-wrapper-inline`` beta-reduced a saturated call by substituting
actuals for formals and silently deleting actuals whose formal is
unused in the wrapper body. For variables and scalar literals that
deletion is unobservable, but a deleted string literal is a deleted
static ``Addr`` (H1): the manifest loses its bytes row and the payload
count drops. The ``H1Case`` leg shared the root cause: an earlier pass
had already narrowed ``case "hello..." of sat { default -> f sat n }``
to ``App(f, ["hello...", n])``, and the wrapper inline then deleted the
substituted scrutinee literal with the unused formal. The pass now
fails closed at any site that would delete a string-literal actual;
every other shape inlines exactly as before. See Note [Wrapper inline
preserves string literal actuals] in ``SmallWrapperInlinePass``.

Scope: static pins over the repaired source plus fast runtime legs
over the affected Java checks. The full ``CompilerAbiCheck`` run stays
a measured gate (one bounded run asserting the H1 legs are gone and the
count strictly decreased).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the six H1 symptoms are gone -- the fail-closed gate and
  its ``Note`` / ``See Note`` anchors are present, and a bounded
  ``CompilerAbiCheck`` run reports no ``FAIL H1:`` leg with a strictly
  smaller failure count than the 22-leg pre-fix baseline.
* positive (``+``): valid inlining still fires -- number-literal and
  variable actuals keep inlining (``SmallWrapperInlineCheck`` is
  green), neighboring collapse passes are unaffected
  (``ForwarderCallThroughCheck``, ``ClosureEnvSlimCheck``), and the
  H1 programs still evaluate correctly (the ``returns i +# 100#``
  runtime legs inside the same ``CompilerAbiCheck`` run).
* negative (``-``): string-literal evidence is never deleted or
  admitted elsewhere -- string case alternatives still refuse
  (``H1Alt``), string literals in ``Int#`` position still refuse with
  the ``[addr]`` / ``[int]`` mismatch (``H1Bad``), and only the
  ``"string"`` literal kind trips the gate (scalar literals keep
  inlining through the same ``SmallWrapperInlineCheck`` cases).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
OPT_SRC = COMPILER_SRC / "opt"
CHECKS = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"

# Pre-fix baseline on this worktree: 22 CompilerAbiCheck failures,
# six of them H1 legs. The gate below pins the strict decrease.
PRE_FIX_FAILURE_COUNT = 22
H1_FAIL_LEGS = (
    "H1: expression hello bytes",
    "H1: embedded NUL bytes",
    "H1: two expression Addrs",
    "H1: hello payload is 11 bytes",
    "H1: NUL payload is not terminated",
    "H1: case scrutinee is the hello Addr",
)


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _java() -> str | None:
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _built_classes() -> Path | None:
    build = ROOT / ".build" / "jvm"
    probe = (build / "compiler-test" / "ghcjvm" / "compiler"
             / "CompilerAbiCheck.class")
    if probe.is_file():
        return build
    return None


def _run_check(class_name: str, timeout_s: int = 180) -> subprocess.CompletedProcess:
    java = _java()
    build = _built_classes()
    assert java is not None and build is not None
    cp = ":".join(str(build / m) for m in ("rts", "compiler", "compiler-test"))
    cmd = [java, "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp,
           "ghcjvm.compiler." + class_name]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=timeout_s)


class W164RegressionTests(unittest.TestCase):
    """Regression leg: the six H1 symptoms are gone."""

    def test_gate_present_with_note_anchors(self) -> None:
        text = read(OPT_SRC / "SmallWrapperInlinePass.java")
        self.assertIn("Note [Wrapper inline preserves string literal actuals]",
                      text)
        self.assertIn("See Note [Wrapper inline preserves string literal actuals]",
                      text)
        self.assertIn("private static boolean dropsStringLiteral", text)

    def test_gate_fails_closed_on_dropped_string(self) -> None:
        text = read(OPT_SRC / "SmallWrapperInlinePass.java")
        body = text[text.index("private static Expr rewriteApp"):]
        body = body[:body.index("private static boolean dropsStringLiteral")]
        # The gate keeps the call at the site.
        self.assertIn("dropsStringLiteral(renamed, a.args())", body)
        self.assertIn("return a;", body)
        helper = text[text.index("private static boolean dropsStringLiteral"):]
        helper = helper[:helper.index("collectStaticCallees")]
        # Only string-literal actuals trip it.
        self.assertIn('"string".equals(la.lit().kind())', helper)

    def test_gate_tests_usage_on_renamed_copy(self) -> None:
        text = read(OPT_SRC / "SmallWrapperInlinePass.java")
        body = text[text.index("private static boolean dropsStringLiteral"):]
        body = body[:body.index("collectStaticCallees")]
        # Scope-exact: fresh formal keys, so a nested binder can never
        # masquerade as a formal use.
        self.assertIn("PeepholeLicmPass.occursFree", body)
        self.assertIn("renamed.body()", body)

    def test_compiler_abi_check_has_no_h1_failures(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("CompilerAbiCheck", timeout_s=600)
        out = proc.stdout + proc.stderr
        for leg in H1_FAIL_LEGS:
            self.assertNotIn("FAIL " + leg, out,
                             f"regression: H1 leg still red: {leg}")
        m = re.search(r"^failed: \[(.*?)\]", out,
                      flags=re.DOTALL | re.MULTILINE)
        self.assertIsNotNone(m, "regression: no CompilerAbiCheck summary")
        failed = m.group(1)
        for leg in H1_FAIL_LEGS:
            self.assertNotIn(leg, failed,
                             f"regression: H1 leg still failing: {leg}")
        names = [line.split(":", 1)[0].strip()
                 for line in failed.splitlines() if line.strip()]
        self.assertLess(len(names), PRE_FIX_FAILURE_COUNT,
                        f"regression: failure count did not decrease: {names}")


class W164PositiveTests(unittest.TestCase):
    """Positive leg: valid inlining still fires and H1 programs still run."""

    def test_wrapper_inline_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("SmallWrapperInlineCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: SmallWrapperInlineCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])

    def test_forward_collapse_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("ForwarderCallThroughCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: ForwarderCallThroughCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])

    def test_closure_env_slim_check_passes(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("ClosureEnvSlimCheck")
        self.assertEqual(proc.returncode, 0,
                         "positive: ClosureEnvSlimCheck failed:\n"
                         + proc.stdout[-2000:] + proc.stderr[-2000:])

    def test_h1_runtime_legs_pass(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("CompilerAbiCheck", timeout_s=600)
        out = proc.stdout + proc.stderr
        # The kept calls still evaluate: both H1 programs return i +# 100#.
        self.assertIn("ok H1: pass string lit returns i +# 100#", out,
                      "positive: H1Pass runtime leg lost")
        self.assertIn("ok H1: case scrutinee returns i +# 100#", out,
                      "positive: H1Case runtime leg lost")

    def test_scalar_actuals_still_inline(self) -> None:
        # Number-literal actuals carry no static: the pass must keep
        # inlining them (covered behaviorally by SmallWrapperInlineCheck;
        # pinned here at the source so the gate cannot widen silently).
        text = read(OPT_SRC / "SmallWrapperInlinePass.java")
        body = text[text.index("private static boolean dropsStringLiteral"):]
        body = body[:body.index("collectStaticCallees")]
        self.assertIn('"string"', body)
        self.assertNotIn('"number"', body)


class W164NegativeTests(unittest.TestCase):
    """Negative leg: string-literal evidence still fails closed elsewhere."""

    def test_h1alt_string_alternative_still_refused(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("CompilerAbiCheck", timeout_s=600)
        out = proc.stdout + proc.stderr
        self.assertIn("ok H1: string alternative", out,
                      "negative: H1Alt string-alternative refusal lost")

    def test_h1bad_string_rep_mismatch_still_refused(self) -> None:
        if _java() is None or _built_classes() is None:
            raise unittest.SkipTest("no built compiler-test classes")
        proc = _run_check("CompilerAbiCheck", timeout_s=600)
        out = proc.stdout + proc.stderr
        self.assertIn("ok H1: argReps of a string literal is addr", out,
                      "negative: H1Bad rep-mismatch refusal lost")

    def test_no_benchmark_recognition_in_edit(self) -> None:
        text = read(OPT_SRC / "SmallWrapperInlinePass.java")
        no_block = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        lines = [ln.split("//", 1)[0] for ln in no_block.splitlines()]
        code = "\n".join(lines)
        lits = " ".join(re.findall(r'"(?:[^"\\]|\\.)*"', code))
        for token in ("nofib", "benchmark", "sieve", "H1Pass", "H1Case",
                      "48656c6c6f"):
            self.assertNotIn(token, lits,
                             f"negative: fixture token in {token}")


if __name__ == "__main__":
    unittest.main()
