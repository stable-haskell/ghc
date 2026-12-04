# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for wave-B2 general HOF specialization.

Repair (``KnownHofSpecializePass`` only): recursive higher-order loops
that thread their function parameter through tail calls previously
failed to specialize (the beta guards veto a formal occurring as a
call argument, so no clone existed); single-formal HOFs fully mapped
by a local lambda or staged PAP were refused as would-be thunks even
when carried variables keep the clone callable; boxes bound in
recursive groups were never indexed; and staging bindings orphaned
inside a finished clone body survived (the call-site dead-bind sweep
never visits synthesized bodies).

The fix is 100% general: saturated self-calls carrying the same
mapping thread directly to the freshly minted clone (divergent sites
stay generic, dangling kept positions fail the clone); full mappings
with carried lambda/PAP/box variables are admitted (the empty-formals
guard still refuses true thunks); rec-group boxes index like rec-group
lambdas/PAPs; and a bottom-up dead-bind sweep prunes the finished
clone body with the same unticked-closure/unticked-box rule. No
benchmark, module, symbol, literal, or constant participates in any
gate, and no product flag is added.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check):

* regression: source pins that fail pre-fix (``rewriteSelfCalls``,
  ``deepPruneDeadBinds``, both ``Note`` anchors) plus the live
  recursive-loop specialization (self-recursive clone, staging lambda
  dropped, generic calls threaded, pre/post execution agrees).
* positive (+): single-formal full-map cloning, staged PAP multi-arg
  completion, and the nested-known-combinator worker -- each asserted
  live by the Java check with byte-identical execution.
* negative (-): recursive unknown callees, escaping functions,
  saturated PAPs, and over-budget bodies decline with the document
  unchanged (asserted live), and the pass adds no benchmark
  special-casing or product flags.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/KnownHofSpecializePass.java"
B2_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfKnownHofB2Check.java"

# Regression legs: the newly repaired mechanisms (fail pre-fix).
REGRESSION_TOKENS = (
    "rewriteSelfCalls",
    "deepPruneDeadBinds",
    "Note [Self-recursive HOF specialization]",
    "Note [Clone-body dead-bind pruning]",
)

# Positive legs asserted live by the Java check.
POSITIVE_MARKERS = (
    "b2: regression synthesizes the clone",
    "b2: regression clone is self-recursive",
    "b2: regression threads self calls to the clone",
    "b2: single-formal full map clones",
    "b2: staged PAP completes",
    "b2: nested worker clone is self-recursive",
    "b2: pre/post agree",
)

# Negative legs asserted live by the Java check.
NEGATIVE_MARKERS = (
    "b2: recursive unknown callee declines",
    "b2: escaping function declines",
    "b2: saturated PAP declines",
    "b2: over-budget body declines",
    "b2: none is identity",
)

# Workload/benchmark literals that must never appear in the repaired
# compiler path (INV-QUAL-006: zero benchmark/symbol/constant
# special-casing) or in its check documents.
FORBIDDEN_LITERALS = (
    "bernoulli",
    "primes",
    "higher-order-pap",
    "json-parse",
    "nofib",
    "streamly",
)


def _java() -> str | None:
    return shutil.which("java")


def _build_roots() -> tuple[Path, Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    comp = ROOT / ".build/jvm/compiler"
    compt = ROOT / ".build/jvm/compiler-test"
    if rts.is_dir() and comp.is_dir() and compt.is_dir():
        return rts, comp, compt
    return None


def _run_java(main: str) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild first"
    rts, comp, compt = roots
    java = _java()
    assert java is not None, "no JDK available"
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx1g",
         "-cp", str(rts) + ":" + str(comp) + ":" + str(compt), main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired mechanisms are present (fail pre-fix)."""

    def test_self_recursive_threading_present(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("rewriteSelfCalls", text)
        self.assertIn("Note [Self-recursive HOF specialization]", text)

    def test_clone_body_pruning_present(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertIn("deepPruneDeadBinds", text)
        self.assertIn("Note [Clone-body dead-bind pruning]", text)

    def test_note_anchors_bidirectional(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("See Note [Self-recursive HOF specialization]"), 2)
        self.assertGreaterEqual(
            text.count("See Note [Clone-body dead-bind pruning]"), 2)
        check_text = B2_CHECK.read_text(encoding="utf-8")
        self.assertIn("See Note [Self-recursive HOF specialization]", check_text)
        self.assertIn("Note [Clone-body dead-bind pruning] in KnownHofSpecializePass",
                      check_text)

    def test_no_benchmark_special_casing(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, text, lit)
        check_text = B2_CHECK.read_text(encoding="utf-8")
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, check_text, lit)

    def test_no_new_product_flags(self) -> None:
        text = PASS.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", text)
        self.assertNotIn('Boolean.getBoolean("ghcjvm', text)


class NegativeRefusalPins(unittest.TestCase):
    """Negative (-): refusal shapes stay pinned in the Java check."""

    def test_refusal_shapes_present(self) -> None:
        check_text = B2_CHECK.read_text(encoding="utf-8")
        for token in (
            "recursive unknown callee",
            "escaping function",
            "saturated",
            "over-budget",
            "post == pre",
        ):
            self.assertIn(token, check_text, token)


class JavaTriadChecks(unittest.TestCase):
    """Live legs: the B2 check plus the retained dead-box check."""

    def test_perf_knownhof_b2_check_live(self) -> None:
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        out = _run_java("ghcjvm.compiler.PerfKnownHofB2Check")
        for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(marker, out, marker)
        self.assertIn("PASS PerfKnownHofB2Check", out)

    def test_retained_dead_box_prune_live(self) -> None:
        if _java() is None or _build_roots() is None:
            self.skipTest("no JDK build available")
        out = _run_java("ghcjvm.compiler.KnownHofDeadBoxPruneCheck")
        self.assertIn("PASS KnownHofDeadBoxPruneCheck", out)


if __name__ == "__main__":
    unittest.main()
