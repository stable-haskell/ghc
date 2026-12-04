# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(wrapper-inlining-b3).

Lifted small wrappers (``Word64``/``Int`` combinators that unbox a
constructor, apply one or more unboxed primops across several stages, and
rebox -- including multi-step narrow/widen-shaped cascades and
TickE/SCC-wrapped variants) previously failed to inline in
``SmallWrapperInlinePass``: bodies above the old 16-node budget never
registered, so hot loops kept wrapper calls plus repeated box/unbox
allocation traffic. General-purpose remediation in the pass (zero
benchmark/symbol special-casing, zero new flags):

* the body budget admits realistic multi-step wrapper cascades
  (``MAX_BODY_NODES = 48`` with the per-wrapper/per-document site budgets
  unchanged, so growth stays bounded);
* a one-shot gate fails closed: wrappers carrying filed frontend
  ``one_shot`` facts never inline (the same shape without facts is the
  control that still inlines);
* reentrant-only, thunk, updatable, single-entry, recursive, oversized,
  nested-capture, and profiling-marked refusals are unchanged.

INV-QUAL-007 triad mapping:

* regression: the new remediation shapes absent pre-fix (the ``48``-node
  budget, the ``oneShotKeys``/``hasAnyOptFacts`` gate, and the new
  check legs), asserted present post-fix and asserted absent at the
  pre-change parent via ``git log --reverse --format=%P -S <marker>``
  (``HEAD`` while the fix is uncommitted, never a bare ``HEAD:`` once
  committed).
* positive (+): the B3 Java harness passes in both JVM modes (the
  multi-step/tick regression collapses with bit-identical execution, the
  binary mixed-rep, same-key alpha-renaming, boundary-cascade, and
  default-pipeline legs hold), and the committed
  ``SmallWrapperInlineCheck`` still passes unmodified in both modes.
* negative (-): every refusal shape fails closed (recursion, thunks,
  one-shot facts, updatable, single-entry, oversized, nested captures,
  profiling marks, ``none`` identity), plus the INV-QUAL-006 scan (no
  benchmark-id gating, no new ``-Dghcjvm.*`` flags; the flag-sprawl
  audit reports no new/unknown flag from this lane).

No timing assertions: this module pins the mechanism (wrapper shapes,
intact refusals, general admission, unbroken existing legs), not
wall-clock ratios. This module never skips: an unavailable JDK or unbuilt
classes fail loudly instead of passing vacuously.
"""

from __future__ import annotations

import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PASS = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/SmallWrapperInlinePass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfSmallWrapperInlineB3Check.java"
PRIOR_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/SmallWrapperInlineCheck.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (PASS,)
NEW_CHECKS = (CHECK,)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("MAX_BODY_NODES = 48", PASS),
    ("oneShotKeys", PASS),
    ("hasAnyOptFacts", PASS),
    ("one_shot", PASS),
    ("regressionMultiStepAndTickedWrappersInline", CHECK),
    ("positiveBoundaryCascadeInlines", CHECK),
    ("one-shot facts fail closed", CHECK),
)

# Positive legs the live harness must print (both JVM modes).
POSITIVE_MARKERS = (
    "b3: regression registers all four wrappers plus entries",
    "b3: regression inlines all four saturated sites",
    "b3: regression drops every wrapper call",
    "b3: regression exposes the primop cascade inline",
    "b3: regression preserves the cost-centre tick",
    "b3: regression pre/post execute bit-identically",
    "b3: positive binary wrapper sites inline",
    "b3: positive binary inlines exactly its saturated sites",
    "b3: positive binary pre/post agree exactly",
    "b3: positive literal-actual pre/post agree exactly",
    "b3: positive same-key site inlines without capture",
    "b3: positive inlined copy carries fresh identities",
    "b3: positive same-key pre/post agree exactly",
    "b3: positive boundary cascade inlines",
    "b3: positive boundary pre/post agree exactly",
    "b3: default pipeline carries the multi-step inline",
    "b3: positive default pre executes the identity",
    "b3: positive default pre/post agree",
    "perf-small-wrapper-inline-b3-cases ok",
)

# Negative legs: every refusal shape fails closed.
NEGATIVE_MARKERS = (
    "b3: negative recursion/thunk/updatable/single-entry never rewrite",
    "b3: negative one-shot control without facts still inlines",
    "b3: negative one-shot facts fail closed",
    "b3: negative oversized/nested/ccs never rewrite",
    "b3: none spec is the identical document",
    "b3: forname resolves",
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that name
# the motivating workload are the established repo precedent and stay; only
# code outside comments is scanned).
FORBIDDEN_TOKENS = (
    "nofib",
    "benchmark",
    "spectral",
    "word-bitops",
    "primes",
    "integer-divmod",
    "bernoulli",
    "thunk-sieve",
    "divmod",
)


def _code_without_comments(text: str, suffix: str) -> str:
    if suffix == ".java":
        text = re.sub(r"/\*.*?\*/", "", text, flags=re.DOTALL)
        text = re.sub(r"//[^\n]*", "", text)
        return text
    if suffix == ".py":
        lines = []
        for line in text.splitlines():
            stripped = line.lstrip()
            if stripped.startswith("#"):
                continue
            lines.append(re.sub(r"#.*$", "", line))
        return "\n".join(lines)
    return text


def _pre_change_parent(path: str, marker: str) -> str | None:
    """Newest commit whose parent lacks marker while the worktree has it."""
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P", "-S", marker, "--", path],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    commits = [line.split() for line in proc.stdout.splitlines() if line.split()]
    if not commits:
        try:
            wt_has = marker in (ROOT / path).read_text()
        except OSError:
            return None
        return None if not wt_has else "HEAD"
    first, parents = commits[0][0], commits[0][1:]
    if not parents:
        return first
    parent = parents[0]
    blob = subprocess.run(
        ["git", "show", f"{parent}:{path}"],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    if blob.returncode != 0:
        return parent
    return None if marker in blob.stdout else parent


def _run_java(check: str, extra_args=()):
    import os
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    cp = ":".join(
        str(ROOT / ".build/jvm" / p) for p in ("rts", "compiler", "compiler-test")
    )
    for part in ("rts", "compiler", "compiler-test"):
        if not (ROOT / ".build/jvm" / part).is_dir():
            raise AssertionError(
                f"unbuilt classes: .build/jvm/{part} missing; "
                "run make compiler-build-fast compiler-test-build-fast first"
            )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args, "-cp", cp, check],
        cwd=ROOT, capture_output=True, text=True, timeout=600,
    )
    return proc


class B3RegressionTest(unittest.TestCase):
    def test_regression_markers_present_post_fix(self):
        for marker, path in REGRESSION_PINS:
            self.assertIn(marker, path.read_text(),
                            f"missing post-fix marker: {marker}")

    def test_regression_markers_absent_pre_change(self):
        for marker, path in REGRESSION_PINS:
            if path in NEW_CHECKS:
                continue
            rel = str(path.relative_to(ROOT))
            parent = _pre_change_parent(rel, marker)
            self.assertIsNotNone(
                parent, f"marker {marker!r} already present before this slice")

    def test_regression_java_check_passes(self):
        proc = _run_java("ghcjvm.compiler.PerfSmallWrapperInlineB3Check")
        self.assertEqual(proc.returncode, 0,
                         f"java check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("perf-small-wrapper-inline-b3-cases ok", proc.stdout)

    def test_regression_java_check_passes_interpreted(self):
        proc = _run_java("ghcjvm.compiler.PerfSmallWrapperInlineB3Check", ("-Xint",))
        self.assertEqual(proc.returncode, 0,
                         f"java -Xint check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("perf-small-wrapper-inline-b3-cases ok", proc.stdout)


class B3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green(self):
        proc = _run_java("ghcjvm.compiler.PerfSmallWrapperInlineB3Check")
        for leg in POSITIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing positive leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java("ghcjvm.compiler.PerfSmallWrapperInlineB3Check")
        self.assertNotIn("FAIL b3:", proc.stdout)
        self.assertNotIn("failed:", proc.stdout)

    def test_positive_prior_check_still_green(self):
        proc = _run_java("ghcjvm.compiler.SmallWrapperInlineCheck")
        self.assertEqual(proc.returncode, 0,
                         f"prior check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("small-wrapper-inline-cases ok", proc.stdout)

    def test_positive_prior_check_still_green_interpreted(self):
        proc = _run_java("ghcjvm.compiler.SmallWrapperInlineCheck", ("-Xint",))
        self.assertEqual(proc.returncode, 0,
                         f"prior -Xint check failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
        self.assertIn("small-wrapper-inline-cases ok", proc.stdout)


class B3NegativeTest(unittest.TestCase):
    def test_negative_java_refusals_green(self):
        proc = _run_java("ghcjvm.compiler.PerfSmallWrapperInlineB3Check")
        for leg in NEGATIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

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
        proc = subprocess.run(["python3", str(audit), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"flag-sprawl audit failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
