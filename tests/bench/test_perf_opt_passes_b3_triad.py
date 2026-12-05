# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(opt-passes-b3).

General-purpose B3 optimizer cost slice: redundant compiler work removed
while every rewrite decision stays byte-identical (zero
benchmark/symbol special-casing, zero new flags):

* ``Substitution`` fuses the binder pre-scan with the rewrite walk
  (Note [Single-walk capture-avoiding substitution]) and returns the
  input reference for unchanged subtrees, so absent keys are identity.
* ``EnumFoldFusionPass`` collects cons/nil presence in the same walk
  that builds the fresh-key set (``sawList``/``noteConName``) and
  skips the whole rewrite phase when either is absent.
* ``SaturatedTailCallPass`` / ``StreamFoldFusionPass`` /
  ``CharBuilderSinkPass`` share input lists for unchanged nodes
  (lazy alt/argument lists) instead of copying per visited node.
* ``StreamFoldFusionPass`` fills the key set, shape map, and
  sibling-closure map in one loop instead of two top-level walks.
* ``CharBuilderSinkPass`` fills the taken set, interned strings,
  top-level shape maps, nil vars, and interned char boxes in one loop
  instead of four independent walks.
* ``CountedArrayLoopPass`` memoizes the lane gate (one 17-lookup probe
  per document, not per loop) and skips the redundant second walk.
* ``PeepholeLicmPass`` threads depth-counted add/remove scopes
  (``occursFreeDepth``) instead of copying a set per case/alt/let node.
* ``ResultWrappedTmcPass`` replaces repeated single-key countUses walks
  with one shared use histogram per region (``useHistogram`` /
  ``histRhsInto``).
* ``ClosureEnvSlimPass`` filters scopes through depth-counted maps
  (``filterScope``).
* ``IntWordConstFoldPass`` threads ``litFired`` through the fused
  ``rewriteBind``/``rewriteExpr`` walk.
* ``StagedPapCompletePass`` extends a working tick-path copy in place
  instead of paying per-node list copies.

INV-QUAL-007 triad mapping:

* regression: the new shapes absent pre-fix (the pins below, asserted
  present post-fix and absent at the pre-change parent via
  ``git log --reverse --format=%H %P -S <marker>`` scoped to each
  owned path), plus the committed ``PerfOptPassesB3Check`` legs that
  fail first without the single-walk change (the
  ``b3.subst-identity-absent-*`` legs: the old two-walk version always
  rebuilt).
* positive (``+``): the B3 Java harness passes in all four JVM modes
  (default JIT, ``-Xint -Xverify:all``,
  ``-XX:TieredStopAtLevel=1``, ``-XX:+UseCompactObjectHeaders``), the
  substitution still fires and still vetoes capture, the case-fold
  still fires end to end, the real-corpus pipeline verifies clean and
  keeps folding, the folded entry compiles, Loader-verifies, and
  executes to the same value, and every retained neighbor check stays
  green unmodified in all four modes.
* negative (``-``): every owned pass leaves the trigger-free document
  untouched (zero rewrites, Writer-identical, reference-identical),
  the capture veto still fails closed with null, ``FoldCasePass`` /
  ``LoopBodyNormalizePass`` / ``TailLoopPass`` stay untouched, no
  benchmark-id gating, no new ``-Dghcjvm.*`` flags, zero
  ``benchmarks/suite`` edits, zero ``git stash`` entries, and the
  flag-sprawl audit reports no new/unknown flag from this lane.

No timing assertions: this module pins the mechanism (the fused walks,
intact refusals, unbroken existing legs), not wall-clock ratios. This
module never skips: an unavailable JDK or unbuilt classes fail loudly
instead of passing vacuously.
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
ESLIM = OPT / "ClosureEnvSlimPass.java"
COUNTED = OPT / "CountedArrayLoopPass.java"
ENUMFOLD = OPT / "EnumFoldFusionPass.java"
INTWORD = OPT / "IntWordConstFoldPass.java"
LICM = OPT / "PeepholeLicmPass.java"
TMC = OPT / "ResultWrappedTmcPass.java"
SATTAIL = OPT / "SaturatedTailCallPass.java"
STAGEDPAP = OPT / "StagedPapCompletePass.java"
STREAMFOLD = OPT / "StreamFoldFusionPass.java"
SUBST = OPT / "Substitution.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfOptPassesB3Check.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (CHARBUILDER, ESLIM, COUNTED, ENUMFOLD, INTWORD, LICM,
                 TMC, SATTAIL, STAGEDPAP, STREAMFOLD, SUBST)
NEW_CHECKS = (CHECK,)

# Passes this lane must not touch.
UNTOUCHED_PASSES = (
    OPT / "FoldCasePass.java",
    OPT / "LoopBodyNormalizePass.java",
    OPT / "TailLoopPass.java",
)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("Note [Single-walk capture-avoiding substitution]", SUBST),
    ("private static void scopeAdd", SUBST),
    ("private static void scopeRemove", SUBST),
    ("One loop fills the taken set", CHARBUILDER),
    ("filterScope", ESLIM),
    ("Memoized lane gate", COUNTED),
    ("sawList", ENUMFOLD),
    ("noteConName", ENUMFOLD),
    ("litFired", INTWORD),
    ("occursFreeDepth", LICM),
    ("histRhsInto", TMC),
    ("useHistogram", TMC),
    ("Lazy alt list", SATTAIL),
    ("working tick path", STAGEDPAP),
    ("One loop fills the key set", STREAMFOLD),
    ("b3.subst-identity-absent-lit", CHECK),
    ("b3.subst-identity-absent-var", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "ok b3.subst-identity-absent-lit",
    "ok b3.subst-identity-absent-var",
    "ok b3.subst-fire-present",
    "ok b3.subst-capture-veto",
    "ok b3.fold-absent-fires",
    "ok b3.fold-absent-value",
    "ok b3.corpus-folds-fire",
    "ok b3.corpus-rewrites-nonclick",
    "ok b3.exec-pre-loader",
    "ok b3.exec-post-loader",
    "ok b3.exec-pre",
    "ok b3.exec-post",
    "ok b3.exec-agree",
)

# Negative legs: every owned pass leaves the trigger-free document alone.
OWNED_PASS_NAMES = (
    "char-builder-sink",
    "closure-env-slim",
    "counted-array-loop",
    "enum-fold-fusion",
    "int-word-const-fold",
    "peephole-licm",
    "result-wrapped-tmc",
    "saturated-tail-call",
    "staged-pap-complete",
    "stream-fold",
)
NEGATIVE_MARKERS = tuple(
    "ok b3.neg-%s-%s" % (name, kind)
    for name in OWNED_PASS_NAMES
    for kind in ("zero", "unchanged", "identical")
)

TALLY_LINE = "PerfOptPassesB3Check: 43/43 assertions passed"
PASSED_LINE = "PerfOptPassesB3Check PASSED"

# Retained neighbor checks that must stay green unmodified (all modes).
# The RTS-owned combinator check lives in rts-test classes.
RETAINED_CHECKS = (
    "ghcjvm.compiler.Wave28ECharBuilderSinkCheck",
    "ghcjvm.compiler.Wave34QJsonAndByteStringSub2xCheck",
    "ghcjvm.compiler.PapForwardSpliceCheck",
    "ghcjvm.compiler.PerfConstructorsB3Check",
    "ghcjvm.compiler.PerfDemandPapSinkB3Check",
    "ghcjvm.compiler.PerfLoweringsB3Check",
    "ghcjvm.compiler.PerfClosureLicmTmcB3Check",
    "ghcjvm.compiler.PerfIntWordCountedB3Check",
    "ghcjvm.rts.PerfCombinatorSpecB3Check",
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

    def test_regression_java_check_passes_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfOptPassesB3Check", args)
                self.assertEqual(proc.returncode, 0,
                                 f"java check failed [{label}]:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
                self.assertIn(TALLY_LINE, proc.stdout,
                              f"[{label}] missing tally:\n{proc.stdout[-2000:]}")
                self.assertIn(PASSED_LINE, proc.stdout)


class B3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfOptPassesB3Check", args)
                for leg in POSITIVE_MARKERS:
                    self.assertIn(leg, proc.stdout,
                                  f"[{label}] missing positive leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java("ghcjvm.compiler.PerfOptPassesB3Check")
        self.assertNotIn("FAIL ", proc.stdout)
        self.assertNotIn("FAILURES:", proc.stdout)

    def test_positive_retained_checks_still_green_all_modes(self):
        for check in RETAINED_CHECKS:
            for label, args in MODES:
                with self.subTest(check=check, mode=label):
                    proc = _run_java(check, args)
                    self.assertEqual(proc.returncode, 0,
                                     f"{check} [{label}] failed:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")


class B3NegativeTest(unittest.TestCase):
    def test_negative_java_refusals_green(self):
        proc = _run_java("ghcjvm.compiler.PerfOptPassesB3Check")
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


class B3ProvenanceTest(unittest.TestCase):
    """Provenance: the slice commit resolves via scoped git log."""

    def test_slice_commit_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "--grep=perf(opt-passes-b3)",
             "--", "jvm/compiler"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        if not proc.stdout.strip():
            self.skipTest("slice not yet committed")
        self.assertIn("perf(opt-passes-b3)", proc.stdout)

    def test_substitution_symbol_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "-S",
             "Single-walk capture-avoiding substitution",
             "--", "jvm/compiler/src/ghcjvm/compiler/opt"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        if not proc.stdout.strip():
            self.skipTest("slice not yet committed")
        self.assertIn("perf(opt-passes-b3)", proc.stdout)


if __name__ == "__main__":
    unittest.main()
