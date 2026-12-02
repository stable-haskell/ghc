# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the RTS weak finalize-drain deep audit (Class M).

The Java check class under test is
``ghcjvm.rts.RtsWeakFinalizeDeepCheck``: it pins the commit-phase drain of
the Haskell semantic ``Weak`` pass — batch pre-validation of attached C
finalizers, claim-once delivery with newest-first C backing, holder
clearing without raw-reference leaks, stable-pointer root retention, and
the refusal gates around the drain (INV-HEAP-002/003, INV-RTS-004). It runs
live whenever a JDK plus the RTS sources are present (otherwise that leg
skips loudly instead of faking green).

Regression: the four ``drain.*`` legs below are the failing-first pin for
the invalid-finalizer drain abort (See Note [Weak Drain Invalid-Finalizer
Abort]): before the fix the pass-time pre-validation threw
``IllegalStateException`` past ``notePass`` (skipping pass bookkeeping and
stalling the coordinator idle retry behind an ever-pending pass) and the
claim-time validation threw mid-commit; after the fix the batch refusal is
a fail-closed pass abort (zero deaths, weak stays LIVE, ``lastPassFailed``
arms) and the claim-time refusal is a lost claim. The legs fail on the
pre-change tree and pass after.

Positive (+): ordered multi-weak delivery with newest-first C backing,
empty backing for no-finalizer deaths, attach-order observability,
takeover take-once semantics, explicit-finalize publish/clear/sweep,
action-free explicit miss shape, and stable-pointer-key retention with
unrooted-key death.

Negative (-): non-heap keys, data finalizer actions, and null lanes fault
closed without touching the registry; double finalization, dead-weak
attach, and stale dereference report the miss shape (w0=0 plus the
canonical DUMMY sentinel, never a bare null); non-Weak lanes refuse; and
the explicit path keeps its pre-claim throw with the weak left LIVE.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsWeakFinalizeDeepCheck.java"
WEAK_TRACE = ROOT / "jvm/rts/src/ghcjvm/rts/WeakTrace.java"
WEAK_SRC = ROOT / "jvm/rts/src/ghcjvm/rts/Weak.java"
RTS_SRC = ROOT / "jvm/rts/src"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "drain.drift-attached-under-ffi",
    "drain.invalid-claim-returns-null",
    "drain.drifted-explicit-finalize-refuses-live",
    "drain.invalid-finalizer-aborts-pass",
    "drain.weak-stays-live-after-abort",
    "drain.live-deref-after-abort",
    "drain.bookkeeping-consistent-after-abort",
    "drain.retry-aborts-again",
    "drain.newest-first-attach-order",
    "drain.take-empties-once",
    "drain.valid-batch-drains-in-order",
    "drain.no-finalizer-death-empty-backing",
    "drain.holders-cleared-no-raw-leak",
    "drain.batch-swept",
    "drain.explicit-finalize-publishes-then-sweeps",
    "drain.explicit-no-action-misses",
    "drain.stableptr-key-root-lives",
    "drain.unrooted-key-dies",
    "drain.non-heap-key-refuses",
    "drain.data-action-refuses",
    "drain.null-lane-refuses",
    "drain.double-finalize-second-misses",
    "drain.dead-addc-zero",
    "drain.stale-deref-sentinel",
    "drain.non-weak-lanes-refuse",
)

# Failing-first subset: these four legs fail on the pre-change tree (the
# pass-time validation escapes past notePass and the claim-time validation
# throws mid-commit) and pass after the drain-abort fix.
REGRESSION_LEGS = (
    "drain.invalid-claim-returns-null",
    "drain.invalid-finalizer-aborts-pass",
    "drain.bookkeeping-consistent-after-abort",
    "drain.retry-aborts-again",
)

# Marker introduced by the drain-abort fix; the pre-change baseline is the
# parent of the commit that first carries it (never bare HEAD:).
DRAIN_MARKER = "fail-closed pass abort (zero deaths,"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _resolve_head_source() -> str:
    """Parent commit(s) before the drain-abort marker, or HEAD fallback.

    Resolves the pre-change baseline through the marker's introducing
    commit (oldest commit changing the marker count), returning its parent
    list; when the marker is uncommitted (worktree-only) there is no such
    commit and the baseline is HEAD.
    """
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", "--reverse", "--format=%P",
             "-S", DRAIN_MARKER, "--", "jvm/rts/src/ghcjvm/rts/WeakTrace.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "HEAD"
    parents = (proc.stdout or "").strip()
    if proc.returncode != 0 or not parents:
        return "HEAD"
    return parents


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _run_java_check(extra_args=()):
    """Strict-compile the check against the RTS sources and run it live."""
    check_class = "ghcjvm.rts.RtsWeakFinalizeDeepCheck"
    with tempfile.TemporaryDirectory(prefix="weak-finalize-deep-classes-") as tmp:
        classes = Path(tmp) / "classes"
        classes.mkdir()
        build = subprocess.run(
            [shutil.which("javac"), "-Xlint:all", "-Werror",
             "-d", str(classes),
             "--source-path", str(RTS_SRC),
             str(JAVA_CHECK)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "strict javac failed:\n" + build.stderr[-4000:]
        proc = subprocess.run(
            [shutil.which("java"), *extra_args, "-Xmx1g", "-cp", str(classes),
             check_class],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        return proc


class DeepFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsWeakFinalizeDeepCheck", check)
        for token in (
                "WeakTrace", "RootSnapshot", "Weak.DUMMY", "DUMMY",
                "stablePtrs", "peekCFinalizers", "takeCFinalizers",
                "claimPassDeath", "validateCFinalizers",
                "Note [Weak Finalize Drain Shapes]",
                "rts-weak-finalize-deep-cases ok"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_fix_marker_present_in_current_tree(self) -> None:
        """The drain-abort fix marker is in the current pass sources."""
        trace = WEAK_TRACE.read_text(encoding="utf-8")
        self.assertIn(DRAIN_MARKER, trace, "drain-abort fix missing from WeakTrace")
        self.assertIn("catch (IllegalStateException e)", trace,
                      "pre-validation abort missing from WeakTrace")
        weak = WEAK_SRC.read_text(encoding="utf-8")
        self.assertIn("See Note [Weak Drain Invalid-Finalizer Abort]", weak,
                      "claim-hardening cross-reference missing from Weak")

    def test_head_source_baseline_predates_fix(self) -> None:
        """The pre-change baseline (marker parent, else HEAD) lacks the fix."""
        baseline = _resolve_head_source()
        self.assertTrue(
            baseline == "HEAD"
            or re.fullmatch(r"[0-9a-f]{40}( [0-9a-f]{40})*", baseline),
            "baseline is not a parent list or HEAD: " + baseline)
        if baseline == "HEAD":
            return
        parent = baseline.split()[0]
        proc = subprocess.run(
            ["git", "show", "%s:jvm/rts/src/ghcjvm/rts/WeakTrace.java" % parent],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "cannot read baseline: " + proc.stderr[-500:])
        self.assertNotIn(DRAIN_MARKER, proc.stdout,
                         "baseline already carries the fix: " + parent)

    def test_no_host_weak_ref_mechanism(self) -> None:
        """INV-HEAP-003: no host weak-ref mechanism (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.ref", check,
                         "host weak-ref import in deep check")
        self.assertNotIn("WeakReference", check,
                         "host WeakReference in deep check")
        for path in (WEAK_SRC, WEAK_TRACE,
                     RTS_SRC / "ghcjvm/rts/StablePtrCells.java",
                     RTS_SRC / "ghcjvm/rts/StablePtrOps.java",
                     RTS_SRC / "ghcjvm/rts/StableTable.java",
                     RTS_SRC / "ghcjvm/rts/WeakResume.java",
                     RTS_SRC / "ghcjvm/rts/WeakSnapshotTaker.java"):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("import java.lang.ref", text,
                             "host weak-ref import in " + path.name)

    def test_zero_new_flags(self) -> None:
        """The check reads no sysprop beyond fastRuntime/allowUserFfi."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in check")
        allowed = {"ghcjvm.fastRuntime", "ghcjvm.allowUserFfi"}
        for match in re.finditer(r"getProperty\(\"([^\"]+)\"\)", check):
            self.assertIn(match.group(1), allowed,
                          "new system property in check: " + match.group(1))
        for verb in ("setProperty", "clearProperty"):
            for match in re.finditer(
                    verb + r"\(\"([^\"]+)\"", check):
                self.assertEqual(match.group(1), "ghcjvm.allowUserFfi",
                                 "flag toggle outside allowUserFfi: " + match.group(1))
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in check: " + match.group(1))

    def test_flag_sprawl_registry_untouched(self) -> None:
        """The registry records no new flag: this lane adds none.

        Sparse lane worktrees may not materialize docs/: then the
        registry cannot have been modified from this checkout and the
        leg skips loudly (the zero-new-flags leg above still proves the
        invariant from the check source itself).
        """
        if not FLAG_REGISTRY.is_file():
            self.skipTest("flag-sprawl registry absent from this sparse checkout")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", str(FLAG_REGISTRY)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "git status failed: " + proc.stderr[-1000:])
        self.assertEqual(proc.stdout.strip(), "",
                         "flag-sprawl registry modified: " + proc.stdout.strip())

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        check = JAVA_CHECK.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[Weak Finalize Drain Shapes\]", bare)), 1,
            "Java Note defined exactly once")
        self.assertNotIn("See Note", check,
                         "dangling cross-file See Note in the check")
        trace = WEAK_TRACE.read_text(encoding="utf-8")
        trace_bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", trace)
        self.assertEqual(
            len(re.findall(r"Note \[Weak Drain Invalid-Finalizer Abort\]", trace_bare)), 1,
            "pass Note defined exactly once")
        weak = WEAK_SRC.read_text(encoding="utf-8")
        self.assertIn("See Note [Weak Drain Invalid-Finalizer Abort]", weak,
                      "claim-hardening cross-file reference missing")

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaWeakFinalizeDeep(unittest.TestCase):
    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: deep run deferred to a JDK gate")
        proc = _run_java_check()
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn("rts-weak-finalize-deep-cases ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: deep run deferred to a JDK gate")
        proc = _run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "Java check failed (fastRuntime):\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout,
                          "missing leg marker (fastRuntime): " + leg)
        self.assertIn("rts-weak-finalize-deep-cases ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line (fastRuntime)")


if __name__ == "__main__":
    unittest.main()
