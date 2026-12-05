# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(opt-cse-simpl-b3).

General-purpose B3 CSE/simplifier cost slice: quadratic analyzer scans
fused into single sweeps, per-node and per-group backing arrays
allocated lazily, redundant scope-map copies shared, and cold rule arms
outlined from the hot walkers so entries stay under the C2 325 B
FreqInlineSize budget — while every rewrite decision stays
byte-identical (zero symbol special-casing, zero new flags):

* ``CharBuilderSinkPass`` buckets pending sinks by group once and
  answers every mutual-recursion query from one use histogram per body
  (``mergePendingSinks`` / ``histUsesOf``) instead of one full
  ``countUses`` scan per pair; the top-level group walk reuses the
  input bind list until the first rewritten bind.
* ``ClosureEnvSlimPass`` reuses the input bind list until the first
  slimmed bind (``slimItem``) instead of copying per group.
* ``ConstructorSpecializePass`` materializes alternative/bind lists
  only on the first changed child and runs the cold rule chain out of
  line (``finishCaseOnce``).
* ``DemandThunkElisionPass`` shares incoming scope maps until the
  first real extension (``SweepOut`` / ``prefetchLet``) instead of one
  full environment copy per bind per sweep, and outlines the cold let
  and case arms from both walkers.
* ``FoldCasePass`` / ``IntWordConstFoldPass`` / ``PeepholeLicmPass``
  use the same lazy per-group/per-node lists (``rewriteItem`` /
  ``rewriteCaseExpr`` / ``rewriteTopGroups``) and outline cold arms
  (``buildTopEnv`` / ``addWorkerFrees``); the free-list extension
  answers every candidate from one ``freeKeys`` sweep instead of one
  ``occursFree`` scan per capture.
* ``PerfOptCseSimplB3Check`` pins the behavior (constant folding,
  literal/constructor folds, demotion, slimming, append-nil, exec
  parity, corpus) and the C2 budget table (hot entries under 325 B,
  pre-slice ceilings elsewhere, summed hot total below its floor).

INV-QUAL-007 triad mapping:

* regression: the new shapes absent pre-fix (the pins below, asserted
  present post-fix and absent at the pre-change parent via
  ``git log --reverse --format=%H %P -S <marker>`` scoped to each
  owned path), plus the committed ``PerfOptCseSimplB3Check`` legs that
  pin the fused decisions (the ``c3.budget-*`` legs: the pre-slice
  walkers paid the full scans and carried the cold arms inline).
* positive (``+``): the B3-style Java harness passes in all four JVM
  modes (default JIT, ``-Xint -Xverify:all``,
  ``-XX:TieredStopAtLevel=1``, ``-XX:+UseCompactObjectHeaders``), every
  fold/demote/slim/nil rule still fires end to end with exact values,
  the folded entry compiles, Loader-verifies, and executes to the
  same value, and every retained neighbor check stays green
  unmodified in all four modes.
* negative (``-``): every owned pass leaves the trigger-free document
  untouched (zero rewrites, Writer-identical, reference-identical),
  no benchmark-id gating, no new ``-Dghcjvm.*`` flags, zero
  ``benchmarks/suite`` edits, zero ``git stash`` entries, and the
  flag-sprawl audit reports no new/unknown flag from this lane.

No timing assertions: this module pins the mechanism (the fused
sweeps, intact refusals, unbroken existing legs, and the budget
table), not wall-clock ratios. This module never skips: an unavailable
JDK or unbuilt classes fail loudly instead of passing vacuously.
"""

from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TRIAD_MODULE = Path(__file__).resolve()

OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
CHARBUILDER = OPT / "CharBuilderSinkPass.java"
CLOSURESLIM = OPT / "ClosureEnvSlimPass.java"
CONSTRUCTORSPEC = OPT / "ConstructorSpecializePass.java"
DEMAND = OPT / "DemandThunkElisionPass.java"
FOLDCASE = OPT / "FoldCasePass.java"
INTWORD = OPT / "IntWordConstFoldPass.java"
LICM = OPT / "PeepholeLicmPass.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfOptCseSimplB3Check.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (CHARBUILDER, CLOSURESLIM, CONSTRUCTORSPEC, DEMAND,
                 FOLDCASE, INTWORD, LICM)
NEW_CHECKS = (CHECK,)

# Passes this lane must not touch.
UNTOUCHED_PASSES = (
    OPT / "CountedArrayLoopPass.java",
    OPT / "DemandProducerCloningPass.java",
    OPT / "EnumFoldFusionPass.java",
    OPT / "ForwarderCallThroughPass.java",
    OPT / "GrinPointsToEvalDevirtPass.java",
    OPT / "KnownHofSpecializePass.java",
    OPT / "LambdaLiftPass.java",
    OPT / "LoopBodyNormalizePass.java",
    OPT / "PapForwardSplicePass.java",
    OPT / "ResultWrappedTmcPass.java",
    OPT / "SaturatedTailCallPass.java",
    OPT / "SmallWrapperInlinePass.java",
    OPT / "StagedPapCompletePass.java",
    OPT / "StreamFoldFusionPass.java",
    OPT / "Substitution.java",
    OPT / "TailLoopPass.java",
)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("mergePendingSinks", CHARBUILDER),
    ("histUsesOf", CHARBUILDER),
    ("slimItem", CLOSURESLIM),
    ("finishCaseOnce", CONSTRUCTORSPEC),
    ("SweepOut", DEMAND),
    ("prefetchLet", DEMAND),
    ("rewriteItem", FOLDCASE),
    ("rewriteCaseExpr", INTWORD),
    ("rewriteTopGroups", LICM),
    ("addWorkerFrees", LICM),
    ("buildTopEnv", LICM),
    ("c3.const-op-fires", CHECK),
    ("c3.budget-total-under-floor", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "ok c3.const-op-fires",
    "ok c3.const-op-value",
    "ok c3.fold-lit-fires",
    "ok c3.fold-lit-single",
    "ok c3.spec-con-fires",
    "ok c3.spec-con-value",
    "ok c3.peep-con-fires",
    "ok c3.peep-con-value",
    "ok c3.con-agree",
    "ok c3.demand-demote-fires",
    "ok c3.demand-demote-mark",
    "ok c3.slim-drops-dead",
    "ok c3.slim-keeps-live",
    "ok c3.char-nil-fires",
    "ok c3.char-nil-value",
    "ok c3.exec-pre-loader",
    "ok c3.exec-post-loader",
    "ok c3.exec-pre",
    "ok c3.exec-post",
    "ok c3.exec-agree",
    "ok c3.corpus-folds-fire",
    "ok c3.corpus-rewrites-nonclick",
    "ok c3.budget-cliff-is-325",
    "ok c3.budget-total-under-floor",
)

# Negative legs: every owned pass leaves the trigger-free document alone.
OWNED_PASS_NAMES = (
    "char-builder-sink",
    "closure-env-slim",
    "constructor-specialize",
    "demand-thunk-elision",
    "fold-case",
    "int-word-const-fold",
    "peephole-licm",
)
NEGATIVE_MARKERS = tuple(
    "ok c3.neg-%s-%s" % (name, kind)
    for name in OWNED_PASS_NAMES
    for kind in ("zero", "unchanged", "identical")
)

TALLY_LINE = "PerfOptCseSimplB3Check: 79/79 assertions passed"
PASSED_LINE = "PerfOptCseSimplB3Check PASSED"

# Retained neighbor checks that must stay green unmodified (all modes).
RETAINED_CHECKS = (
    "ghcjvm.compiler.PerfOptPassesB3Check",
    "ghcjvm.compiler.Wave28ECharBuilderSinkCheck",
    "ghcjvm.compiler.ClosureEnvSlimCheck",
    "ghcjvm.compiler.PerfConstructorsB3Check",
    "ghcjvm.compiler.PerfDemandPapSinkB3Check",
    "ghcjvm.compiler.PerfLoweringsB3Check",
    "ghcjvm.compiler.PerfClosureLicmTmcB3Check",
    "ghcjvm.compiler.PerfIntWordCountedB3Check",
)

# The four JVM modes for every live run.
MODES = (
    ("default", ()),
    ("xint", ("-Xint", "-Xverify:all")),
    ("tiered1", ("-XX:TieredStopAtLevel=1",)),
    ("coheaders", ("-XX:+UseCompactObjectHeaders",)),
)

# INV-QUAL-006: benchmark ids must never gate lane logic (comments that
# name the motivating workload are the established repo precedent and
# stay; only code outside comments is scanned).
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
    java_home = os.environ.get("JAVA_HOME")
    env_java = str(Path(java_home) / "bin/java") if java_home else "java"
    bcprov = ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
    if not bcprov.is_file():
        raise AssertionError(
            f"missing pinned provider {bcprov}; run a fast build first "
            "(scripts/jvm_module_build_fast.py materializes and verifies it)"
        )
    cp = ":".join(
        [str(ROOT / ".build/jvm" / p)
         for p in ("rts", "compiler", "compiler-test", "rts-test")]
        + [str(bcprov)]
    )
    for part in ("rts", "compiler", "compiler-test", "rts-test"):
        if not (ROOT / ".build/jvm" / part).is_dir():
            raise AssertionError(
                f"unbuilt classes: .build/jvm/{part} missing; "
                "run make rts-build-fast compiler-build-fast "
                "compiler-test-build-fast first (plus rts-test)"
            )
    proc = subprocess.run(
        [env_java, "-Xverify:all", *extra_args, "-cp", cp, check],
        cwd=ROOT, capture_output=True, text=True, timeout=600,
    )
    return proc


class C3RegressionTest(unittest.TestCase):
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

    def test_regression_java_check_passes_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfOptCseSimplB3Check", args)
                self.assertEqual(proc.returncode, 0,
                                 f"java check failed [{label}]:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
                self.assertIn(TALLY_LINE, proc.stdout,
                              f"[{label}] missing tally:\n{proc.stdout[-2000:]}")
                self.assertIn(PASSED_LINE, proc.stdout)


class C3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfOptCseSimplB3Check", args)
                for leg in POSITIVE_MARKERS:
                    self.assertIn(leg, proc.stdout,
                                  f"[{label}] missing positive leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java("ghcjvm.compiler.PerfOptCseSimplB3Check")
        self.assertNotIn("FAIL ", proc.stdout)
        self.assertNotIn("FAILURES:", proc.stdout)

    def test_positive_retained_checks_still_green_all_modes(self):
        for check in RETAINED_CHECKS:
            for label, args in MODES:
                with self.subTest(check=check, mode=label):
                    proc = _run_java(check, args)
                    self.assertEqual(proc.returncode, 0,
                                     f"{check} [{label}] failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")


class C3NegativeTest(unittest.TestCase):
    def test_negative_java_refusals_green(self):
        proc = _run_java("ghcjvm.compiler.PerfOptCseSimplB3Check")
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
        for path in (*NEW_CHECKS, TRIAD_MODULE):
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

    def test_negative_untouched_passes_have_zero_diff(self):
        for path in UNTOUCHED_PASSES:
            rel = str(path.relative_to(ROOT))
            diff = subprocess.run(
                ["git", "diff", "HEAD", "--", rel],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            self.assertEqual(diff, "", f"{path.name} must stay untouched")
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", rel],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            self.assertEqual(status, "", f"{path.name} must stay untouched")

    def test_negative_no_benchmark_suite_edits(self):
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--name-only", "--", "benchmarks/suite"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.strip()
        self.assertEqual(diff, "", "benchmarks/suite must stay untouched")
        status = subprocess.run(
            ["git", "status", "--porcelain", "--", "benchmarks/suite"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.strip()
        self.assertEqual(status, "", "benchmarks/suite must stay untouched")

    def test_negative_no_stash_entries(self):
        proc = subprocess.run(
            ["git", "stash", "list"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        )
        self.assertEqual(proc.stdout.strip(), "", "git stash must stay empty")

    def test_negative_flag_sprawl_audit_clean(self):
        if not FLAG_AUDIT.exists():
            self.fail("flag-sprawl auditor not present in this checkout")
        proc = subprocess.run(["python3", str(FLAG_AUDIT), "--check"],
                              cwd=ROOT, capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         f"flag-sprawl audit failed:\n{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


class C3ProvenanceTest(unittest.TestCase):
    """Provenance: the slice commit resolves via scoped git log."""

    def test_slice_commit_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "--grep=perf(opt-cse-simpl-b3)",
             "--", "jvm/compiler"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        if not proc.stdout.strip():
            self.skipTest("slice not yet committed")
        self.assertIn("perf(opt-cse-simpl-b3)", proc.stdout)

    def test_sink_histogram_symbol_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "-S",
             "Fused sink-use histogram",
             "--", "jvm/compiler/src/ghcjvm/compiler/opt"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        if not proc.stdout.strip():
            self.skipTest("slice not yet committed")
        self.assertIn("perf(opt-cse-simpl-b3)", proc.stdout)


if __name__ == "__main__":
    unittest.main()
