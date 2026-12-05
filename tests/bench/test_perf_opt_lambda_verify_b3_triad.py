# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for perf(opt-lambda-verify-b3).

General-purpose B3 optimizer cost slice over the lambda-lift,
staged-PAP, saturated-tail-call, substitution, verification,
facts-carry, and stats-context paths: redundant compiler work removed
while every rewrite and refusal decision stays byte-identical (zero
benchmark/symbol special-casing, zero new flags):

* ``Substitution`` skips binder accumulation entirely for literal-only
  maps (Note [Bound-free substitution fast path]).
* ``JstgVerify`` shares one working scope map per ``CaseE``/``LetE``
  (Note [Copy-free verifier scopes]), fails fast on the first
  uncaptured reference, and builds failure text only on failing paths
  (Note [Cold verifier diagnostics]).
* ``LambdaLiftPass`` threads one shared scope map plus one shared
  local-function set through the lift, saturation, and call-rewrite
  descents (Note [Depth-counted lift scopes]).
* ``PapForwardSplicePass`` and ``StagedPapCompletePass`` share scope
  sets, tick paths, closure stacks, and probe sets across their
  rewrite, search, and mention walks (Notes [Shared working scopes in
  pap-forward-splice] and [Shared working scopes in
  staged-pap-complete]).
* ``SaturatedTailCallPass`` shares one shadow set across its site
  rewrite (Note [Shared shadow set in saturated-tail-call rewrite]).
* ``JstgOpt`` files the empty facts intake directly when the input
  filed none and keeps pre/post-pass attribution in cold static gates
  (Notes [Facts-carry fast path] and [Outlined lint gates]).
* ``OptCtx`` keeps one counter row per pass instead of three parallel
  maps (Note [Single-row pass counters]).

INV-QUAL-007 triad mapping:

* regression: the new shapes absent pre-fix (the pins below, asserted
  present post-fix and absent at the pre-change parent via
  ``git log --reverse --format=%H %P -S <marker>`` scoped to each
  owned path), plus the committed ``PerfOptLambdaVerifyB3Check``
  reflection legs that fail first without the new members.
* positive (``+``): the B3 Java harness passes in all four JVM modes
  (default JIT, ``-Xint -Xverify:all``,
  ``-XX:TieredStopAtLevel=1``, ``-XX:+UseCompactObjectHeaders``), every
  owned pass still fires on its eligible shape, every rewritten
  document verifies, the real-corpus default pipeline verifies clean,
  is deterministic, and keeps folding, the staged-PAP pre/post pair
  Loader-verifies and executes to the same value, and every retained
  neighbor check stays green unmodified in all four modes.
* negative (``-``): every owned pass leaves the trigger-free document
  untouched (zero rewrites, Writer-identical, reference-identical),
  the capture veto and the uncaptured-free refusal still fail closed,
  ``FoldCasePass`` / ``LoopBodyNormalizePass`` / ``TailLoopPass`` stay
  untouched, no benchmark-id gating, no new ``-Dghcjvm.*`` flags, zero
  ``benchmarks/suite`` edits, zero ``docs/reports`` edits, only the
  owned paths plus the two new files differ, and the flag-sprawl audit
  reports no new/unknown flag from this lane.

Pre-existing reds outside this lane (identical on the base commit via
a HEAD-overlay classpath A/B, so unrelated to this slice):
``Wave28BJstgOptFoundationCheck`` (boot-sweep refusal budget),
``Wave30AOptSpineAndLiftCheck`` (fuel-tick assertion), and
``StagedPapCompleteCheck`` (default-pipeline count after
``small-wrapper-inline`` fires) are therefore NOT retained here.

No timing assertions: this module pins the mechanism (the fused walks,
intact refusals, unbroken existing legs), not wall-clock ratios. This
module never skips: an unavailable JDK or unbuilt classes fail loudly
instead of passing vacuously. The provenance legs require the slice
commit and fail (not skip) when it is missing.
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
JSTGOPT = OPT / "JstgOpt.java"
JSTGVERIFY = OPT / "JstgVerify.java"
LAMBDALIFT = OPT / "LambdaLiftPass.java"
OPTCTX = OPT / "OptCtx.java"
PAPFWD = OPT / "PapForwardSplicePass.java"
SATTAIL = OPT / "SaturatedTailCallPass.java"
STAGEDPAP = OPT / "StagedPapCompletePass.java"
SUBST = OPT / "Substitution.java"
CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/PerfOptLambdaVerifyB3Check.java"
FLAG_AUDIT = ROOT / "scripts/audit_flag_sprawl.py"

OWNED_SOURCES = (JSTGOPT, JSTGVERIFY, LAMBDALIFT, OPTCTX,
                 PAPFWD, SATTAIL, STAGEDPAP, SUBST)
NEW_CHECKS = (CHECK,)

# Lane scope: these files (plus the triad itself) are the only paths
# allowed to differ from HEAD.
ALLOWED_DIRTY = {str(p.relative_to(ROOT)) for p in (*OWNED_SOURCES, *NEW_CHECKS)}
ALLOWED_DIRTY.add(str(TRIAD_MODULE.relative_to(ROOT)))

# Passes this lane must not touch.
UNTOUCHED_PASSES = (
    OPT / "FoldCasePass.java",
    OPT / "LoopBodyNormalizePass.java",
    OPT / "TailLoopPass.java",
)

# Regression pins: new remediation shapes absent pre-fix.
REGRESSION_PINS = (
    ("Bound-free substitution fast path", SUBST),
    ("boundSetFor", SUBST),
    ("boundAdd", SUBST),
    ("Depth-counted lift scopes", LAMBDALIFT),
    ("scopePush", LAMBDALIFT),
    ("scopePop", LAMBDALIFT),
    ("fnsHide", LAMBDALIFT),
    ("fnsRestore", LAMBDALIFT),
    ("scopePushBinds", LAMBDALIFT),
    ("Shared working scopes in pap-forward-splice", PAPFWD),
    ("scopePushBinderKeys", PAPFWD),
    ("Shared working scopes in staged-pap-complete", STAGEDPAP),
    ("scopePushBinderKeys", STAGEDPAP),
    ("Shared shadow set in saturated-tail-call rewrite", SATTAIL),
    ("scopePushBinds", SATTAIL),
    ("Copy-free verifier scopes", JSTGVERIFY),
    ("Cold verifier diagnostics", JSTGVERIFY),
    ("needVarBound", JSTGVERIFY),
    ("needFunBound", JSTGVERIFY),
    ("coldUnboundVar", JSTGVERIFY),
    ("coldUnboundFun", JSTGVERIFY),
    ("Facts-carry fast path", JSTGOPT),
    ("Outlined lint gates", JSTGOPT),
    ("carryEmpty", JSTGOPT),
    ("verifyBeforePasses", JSTGOPT),
    ("verifyAfterPass", JSTGOPT),
    ("Single-row pass counters", OPTCTX),
    ("MATCHED_PREFIX", OPTCTX),
    ("REWROTE_PREFIX", OPTCTX),
    ("b3.subst-bound-pool", CHECK),
    ("b3.lift-floats", CHECK),
    ("b3.pap-fuses-call", CHECK),
    ("b3.spc-completes-call", CHECK),
    ("b3.stc-terminus", CHECK),
)

# Positive legs the live harness must print (every JVM mode).
POSITIVE_MARKERS = (
    "ok b3.subst-bound-pool",
    "ok b3.subst-bound-add",
    "ok b3.lift-scopePush",
    "ok b3.lift-scopePop",
    "ok b3.lift-fnsHide",
    "ok b3.lift-fnsRestore",
    "ok b3.pap-scopeAdd",
    "ok b3.pap-scopePushBinds",
    "ok b3.pap-scopePushBinderKeys",
    "ok b3.staged-scopeAdd",
    "ok b3.staged-scopePushBinds",
    "ok b3.staged-scopePushBinderKeys",
    "ok b3.sattail-scopeAdd",
    "ok b3.sattail-scopePushBinds",
    "ok b3.sattail-scopePushBinderKeys",
    "ok b3.opt-carry-empty",
    "ok b3.opt-verify-before",
    "ok b3.opt-verify-after",
    "ok b3.verify-need-var",
    "ok b3.verify-need-fun",
    "ok b3.verify-cold-var",
    "ok b3.verify-cold-fun",
    "ok b3.optctx-row",
    "ok b3.optctx-consts",
    "ok b3.subst-identity-absent-lit",
    "ok b3.subst-identity-absent-var",
    "ok b3.subst-fire-present",
    "ok b3.subst-capture-veto",
    "ok b3.lift-floats",
    "ok b3.lift-rewrites-once",
    "ok b3.pap-rewrites-once",
    "ok b3.pap-drops-staging",
    "ok b3.pap-fuses-call",
    "ok b3.spc-rewrites-once",
    "ok b3.spc-completes-call",
    "ok b3.spc-drops-staging",
    "ok b3.stc-rewrites-once",
    "ok b3.stc-retargets",
    "ok b3.stc-terminus",
    "ok b3.corpus-folds-fire",
    "ok b3.corpus-rewrites-nonzero",
    "ok b3.corpus-deterministic",
    "ok b3.exec-pre-loader",
    "ok b3.exec-post-loader",
    "ok b3.exec-pre",
    "ok b3.exec-post",
    "ok b3.exec-agree",
)

# Negative legs: every owned pass leaves the trigger-free document alone.
OWNED_PASS_NAMES = (
    "lambda-lift",
    "pap-forward-splice",
    "saturated-tail-call",
    "staged-pap-complete",
)
NEGATIVE_MARKERS = tuple(
    "ok b3.neg-%s-%s" % (name, kind)
    for name in OWNED_PASS_NAMES
    for kind in ("zero", "unchanged", "identical")
) + (
    "ok b3.neg-none-identical",
    "ok b3.neg-subst-capture-veto",
    "ok b3.neg-uncaptured-refuses",
    "ok b3.neg-uncaptured-path",
)

TALLY_LINE = "PerfOptLambdaVerifyB3Check: 63/63 assertions passed"
PASSED_LINE = "PerfOptLambdaVerifyB3Check PASSED"

# Retained neighbor checks that must stay green unmodified (all modes).
# Wave28B/Wave30A/StagedPapComplete are red on the base commit too
# (HEAD-overlay A/B), so they are not retained here.
RETAINED_CHECKS = (
    "ghcjvm.compiler.PerfOptPassesB3Check",
    "ghcjvm.compiler.PapForwardSpliceCheck",
    "ghcjvm.compiler.FixFoldCaseJstgVerifyCheck",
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
    env_java = str(Path(java_home) / "bin/java" if java_home else "java")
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
                proc = _run_java("ghcjvm.compiler.PerfOptLambdaVerifyB3Check", args)
                self.assertEqual(proc.returncode, 0,
                                 f"java check failed [{label}]:\n{proc.stdout[-4000:]}\n{proc.stderr[-2000:]}")
                self.assertIn(TALLY_LINE, proc.stdout,
                              f"[{label}] missing tally:\n{proc.stdout[-2000:]}")
                self.assertIn(PASSED_LINE, proc.stdout)


class B3PositiveTest(unittest.TestCase):
    def test_positive_java_legs_green_all_modes(self):
        for label, args in MODES:
            with self.subTest(mode=label):
                proc = _run_java("ghcjvm.compiler.PerfOptLambdaVerifyB3Check", args)
                for leg in POSITIVE_MARKERS:
                    self.assertIn(leg, proc.stdout,
                                  f"[{label}] missing positive leg: {leg}")

    def test_positive_no_failures_reported(self):
        proc = _run_java("ghcjvm.compiler.PerfOptLambdaVerifyB3Check")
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
        proc = _run_java("ghcjvm.compiler.PerfOptLambdaVerifyB3Check")
        for leg in NEGATIVE_MARKERS:
            self.assertIn(leg, proc.stdout, f"missing refusal leg: {leg}")

    def test_negative_no_special_casing_or_flags(self):
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            code = _code_without_comments(path.read_text(), path.suffix)
            for tok in FORBIDDEN_TOKENS:
                self.assertNotIn(tok, code, f"{path.name} mentions {tok!r}")
            self.assertNotIn("-Dghcjvm", code, f"{path.name} adds a -D flag")
            # System properties/env reads are covered by
            # test_negative_no_new_system_properties below (HEAD
            # grandfathering), since JstgOpt already names
            # pre-existing properties at HEAD.
            self.assertNotIn("getmodule(", code,
                             f"{path.name} reaches into modules")
            self.assertNotIn("benchmarkharness", code,
                             f"{path.name} couples to the harness")

    def test_negative_no_new_system_properties(self):
        # JstgOpt already reads pre-existing properties at HEAD
        # (ghcjvm.cpuprof / GHCJVM_CPU_PROFILE for the CPU-profile
        # switch predating this lane); this lane must add no new
        # System.getProperty/System.getenv literals. Anything HEAD
        # already names is grandfathered; anything new fails.
        for path in list(OWNED_SOURCES) + list(NEW_CHECKS):
            rel = str(path.relative_to(ROOT))
            code = _code_without_comments(path.read_text(), path.suffix)
            cur = set(re.findall(
                r"System\.get(?:Property|env)\(\s*\"([^\"]+)\"", code))
            head_proc = subprocess.run(
                ["git", "show", f"HEAD:{rel}"],
                cwd=ROOT, capture_output=True, text=True, check=False)
            head = set()
            if head_proc.returncode == 0:
                head = set(re.findall(
                    r"System\.get(?:Property|env)\(\s*\"([^\"]+)\"",
                    _code_without_comments(head_proc.stdout, path.suffix)))
            new = cur - head
            self.assertEqual(new, set(),
                             f"{path.name} adds new system properties: {new}")

    def test_negative_added_lines_have_no_new_flags(self):
        # Only the owned diffs and the new check files are scanned (never
        # this triad module itself), so the gate cannot match its own
        # token spellings.
        texts = []
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--", *[str(p.relative_to(ROOT))
                                           for p in OWNED_SOURCES if p.exists()]],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout
        texts.append("\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++")))
        for path in NEW_CHECKS:
            status = subprocess.run(
                ["git", "status", "--porcelain", "--", str(path.relative_to(ROOT))],
                cwd=ROOT, capture_output=True, text=True, check=True,
            ).stdout.strip()
            if status.startswith("??"):
                texts.append(path.read_text())
            elif status:
                rel = str(path.relative_to(ROOT))
                staged = subprocess.run(
                    ["git", "diff", "HEAD", "--", rel],
                    cwd=ROOT, capture_output=True, text=True, check=True,
                ).stdout
                texts.append("\n".join(
                    line[1:] for line in staged.splitlines()
                    if line.startswith("+") and not line.startswith("+++")))
        lowered = "\n".join(texts).lower()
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

    def test_negative_scope_pin(self):
        # Verify the committed opt-lambda-verify-b3 slice stayed confined
        # to ALLOWED_DIRTY, and that no uncommitted source edits leaked
        # into code trees even when coordinator root hosts live
        # dashboard/scratch outputs.
        committed = subprocess.run(
            ["git", "log", "-1", "--grep=opt-lambda-verify-b3",
             "--name-only", "--pretty="],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.split()
        if committed:
            for path in committed:
                self.assertIn(path, ALLOWED_DIRTY, f"{path} outside slice scope")
        status = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm", "native-hs",
             "benchmarks", "scripts", "tests", "Makefile", "flake.nix"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.splitlines()
        for line in status:
            parts = line.split()
            if len(parts) >= 2:
                self.assertIn(parts[-1], ALLOWED_DIRTY,
                              f"{parts[-1]} outside lane scope")

    def test_negative_no_report_or_benchmark_edits(self):
        committed = subprocess.run(
            ["git", "log", "-1", "--grep=opt-lambda-verify-b3",
             "--name-only", "--pretty="],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.split()
        for tree in ("benchmarks/suite/", "docs/reports/"):
            hits = [p for p in committed if p.startswith(tree)]
            self.assertEqual(hits, [], f"{tree} must stay untouched")
        bench_diff = subprocess.run(
            ["git", "diff", "HEAD", "--name-only", "--", "benchmarks/suite"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        ).stdout.strip()
        self.assertEqual(bench_diff, "", "benchmarks/suite must stay untouched")

    def test_negative_no_stash_entries(self):
        # The worktree shares pre-existing stashes from other lanes
        # (never delete another lane's stash); this lane must add none.
        # A stash created on this branch would carry the branch name.
        proc = subprocess.run(
            ["git", "stash", "list"],
            cwd=ROOT, capture_output=True, text=True, check=True,
        )
        for line in proc.stdout.splitlines():
            lowered = line.lower()
            self.assertNotIn("perf/opt-lambda-verify-b3", lowered,
                             f"this lane stashed work: {line}")
            self.assertNotIn("lambda-verify-b3", lowered,
                             f"this lane stashed work: {line}")
            self.assertNotIn("lambdaverifyb3", lowered,
                             f"this lane stashed work: {line}")

    def test_negative_flag_sprawl_audit_clean(self):
        # Lane-scoped flag-sprawl gate: this lane must introduce zero
        # unregistered flags. The stock `--check` exit code cannot go
        # green here by design: this worktree is sparse (missing
        # dirs flip live buckets to retire-dead), the HEAD-committed
        # registry already drifts on unrelated flags at base, and a
        # `--write` refresh would touch docs/reports, which this lane
        # must not modify. So the committed registry is used read-only
        # (extracted via git, never into docs/) and only the hard
        # failure -- a flag the registry never saw -- fails the lane.
        if not FLAG_AUDIT.exists():
            self.fail("flag-sprawl auditor not present in this checkout")
        reg_blob = subprocess.run(
            ["git", "show", "HEAD:docs/reports/flag-sprawl-registry.json"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        self.assertEqual(reg_blob.returncode, 0,
                         "committed flag-sprawl registry missing at HEAD")
        import tempfile
        with tempfile.NamedTemporaryFile(
                mode="w", suffix=".json", delete=False) as tmp:
            tmp.write(reg_blob.stdout)
            reg_path = tmp.name
        try:
            proc = subprocess.run(
                ["python3", str(FLAG_AUDIT), "--check",
                 "--root", str(ROOT), "--registry", reg_path],
                cwd=ROOT, capture_output=True, text=True, timeout=300)
        finally:
            os.unlink(reg_path)
        unregistered = [line for line in proc.stdout.splitlines()
                        if "unregistered flag" in line]
        self.assertEqual(unregistered, [],
                         f"lane introduces unregistered flags:\n{unregistered}")


class B3ProvenanceTest(unittest.TestCase):
    """Provenance: the slice commit resolves via scoped git log."""

    def test_slice_commit_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "--grep=perf(opt-lambda-verify-b3)",
             "--", "jvm/compiler"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        self.assertTrue(proc.stdout.strip(), "slice commit missing")
        self.assertIn("perf(opt-lambda-verify-b3)", proc.stdout)

    def test_substitution_symbol_resolves(self):
        proc = subprocess.run(
            ["git", "log", "--format=%H %s", "-S",
             "Bound-free substitution fast path",
             "--", "jvm/compiler/src/ghcjvm/compiler/opt"],
            cwd=ROOT, capture_output=True, text=True, check=False,
        )
        self.assertTrue(proc.stdout.strip(), "slice commit missing")
        self.assertIn("perf(opt-lambda-verify-b3)", proc.stdout)


if __name__ == "__main__":
    unittest.main()
