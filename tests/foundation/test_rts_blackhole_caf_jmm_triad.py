#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the RTS black-hole/CAF/JMM audit lane.

The Java check class under test is
``ghcjvm.rts.RtsBlackholeCafJmmAuditCheck``: it audits the production
black-hole update/wake path with no lost wakeup, ``throwTo``-side
cancellation verdicts (``REMOVED`` only on a real unlink, ``LOST`` once
the wait ended), CAF link-stage atomicity and bootstrap seal/retry
discipline with no ``<clinit>`` reliance (INV-RTS-003), ``VarHandle``
release/acquire pairing plus the batched seal-fence drain (INV-RTS-004),
and explicit-stack flatness across park/wake/share cycles
(INV-STACK-001..005) — in both default and
``-Dghcjvm.fastRuntime=true`` RTS modes with identical verdicts. It runs
live whenever a JDK plus the RTS sources are present.

Regression: the canonical ``Note [Rts Blackhole CAF JMM Audit]``
anchor is the failing-first pin. Before this lane no single Note
anchored the wake/cancel/CAF-seal contracts (the claim/publish/revert
core already had ``Note [Thunk Single-Word Claim-Publish-Revert]``),
so the text legs fail on the pre-change source (anchor absent before
the marker commit) and pass after (defined exactly once, with eight or
more ``See Note`` cross-references); the live legs fail when the wake,
cancel, CAF, fence, or refusal behavior regresses.

Positive (+): valid boundary and real-corpus inputs across the audited
path — a real parked waiter reaches READY with its pins cleared and
re-enters to share the published value; four raced waiters all wake and
share with no lost wakeup; an owner-death revert wakes the waiter to a
retryable UNEVALUATED that re-claims and publishes; a live-edge cancel
removes exactly once (a second cancel is LOST, a post-publish cancel is
LOST, a hello-planted pin removes cleanly); acquire spinners observe
the revert release; a seal queues exactly one batched fence that drains
to zero; link stages publish atomically and a conflicting commit rolls
back earlier keys while keeping the resident; a demand hook
materializes a deferred cell; 200 park/wake/share cycles leave the
explicit stack depth flat.

Negative (-): malformed inputs fail closed deterministically — null
``MessageBlackHoleWake`` target/token, cancel on a never-parked fiber,
null CAF key/cell, commit/abort without a stage, double
``beginLinkStage``, a wrong-typed or null-arg bootstrap, a missing CAF
cell, and a throwing demand hook. No crashes, no stranded waiters, no
poisoned classes, no silent state change.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsBlackholeCafJmmAuditCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"

MARKER = "Note [Rts Blackhole CAF JMM Audit]"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "wake.parked-waiter-ready",
    "wake.waiter-shares-value",
    "wake.no-lost-wakeup-stress",
    "wake.revert-wakes-to-retry",
    "cancel.live-edge-removed",
    "cancel.second-cancel-lost",
    "cancel.after-publish-lost",
    "cancel.hello-pin-removed",
    "jmm.revert-visible-acquire",
    "jmm.seal-fence-flush",
    "caf.stage-commit-visible",
    "caf.commit-conflict-fails-closed",
    "caf.stage-refusals-retryable",
    "caf.bootstrap-blackhole-no-seal",
    "caf.bootstrap-missing-refuses-retryable",
    "caf.bootstrap-bad-args-refuse",
    "caf.demand-hook-materializes",
    "stack.wake-cycle-depth-flat",
    "neg.message-null-refuses",
    "neg.cancel-unparked-lost",
)

POSITIVE_LEGS = tuple(leg for leg in LEG_NAMES if not leg.startswith("neg."))

NEGATIVE_LEGS = tuple(leg for leg in LEG_NAMES if leg.startswith("neg."))

# Files this lane may never touch (production core owned by other lanes;
# the two historical names stay folded into Thunk.java and must not
# reappear as split files).
NEVER_EDIT_BASENAMES = (
    "Thunk.java",
    "Scheduler.java",
    "Fiber.java",
    "MVar.java",
    "StmTxn.java",
    "Loader.java",
    "Weak.java",
    "Stable.java",
    "CatchFrame.java",
    "MaskFrame.java",
    "RtsExceptions.java",
    "ApplyFrame.java",
    "RtsCounters.java",
    "BlackHole.java",
    "Caf.java",
)

# The only repo paths this lane may change.
OWNED_PREFIXES = (
    "jvm/rts/test/ghcjvm/rts/RtsBlackholeCafJmmAuditCheck.java",
    "tests/foundation/test_rts_blackhole_caf_jmm_triad.py",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _base_ref() -> str:
    """Parent commit before the Note marker landed (HEAD when uncommitted)."""
    proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", MARKER, "--", str(JAVA_CHECK.relative_to(ROOT))],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode == 0:
        parents = proc.stdout.strip().split()
        if parents:
            return parents[0]
    return "HEAD"


def _show(ref: str, rel: str) -> str | None:
    proc = subprocess.run(
        ["git", "show", "%s:%s" % (ref, rel)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        return None
    return proc.stdout


def _changed_paths() -> list[str]:
    proc = subprocess.run(
        ["git", "status", "--porcelain", "--", "."],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    paths: list[str] = []
    if proc.returncode != 0:
        return paths
    for line in proc.stdout.splitlines():
        line = line.rstrip()
        if not line or len(line) < 4:
            continue
        path = line[3:].strip().strip('"')
        if " -> " in path:
            path = path.split(" -> ", 1)[1].strip()
        paths.append(path)
    return paths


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
    check_class = "ghcjvm.rts.RtsBlackholeCafJmmAuditCheck"
    with tempfile.TemporaryDirectory(prefix="bh-caf-jmm-audit-classes-") as tmp:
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
            cwd=str(ROOT), capture_output=True, text=True, timeout=180)
        return proc


class AuditFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsBlackholeCafJmmAuditCheck", check)
        for token in (
                "INV-RTS-002",
                "INV-RTS-003",
                "INV-RTS-004",
                "INV-STACK-001",
                "CancelResult.REMOVED",
                "CancelResult.LOST",
                "See Note [Rts Blackhole CAF JMM Audit]",
                "Note [Rts Blackhole CAF JMM Audit]",
                "rts-blackhole-caf-jmm-audit"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_note_anchor_defined_once_and_referenced(self) -> None:
        """The canonical Note exists exactly once with 8+ See references."""
        text = JAVA_CHECK.read_text(encoding="utf-8")
        defs = re.findall(r"(?<!See )" + re.escape(MARKER), text)
        self.assertEqual(len(defs), 1, "Note must be defined exactly once")
        sees = re.findall(
            r"See\s+" + re.escape(MARKER), text)
        self.assertGreaterEqual(len(sees), 8,
                                "need 8+ See cross-references, saw %d" % len(sees))

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the audit never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("java.lang.ref.", check, "host weak-ref import in audit")
        self.assertNotIn("WeakReference", check, "host WeakReference in audit")

    def test_zero_special_casing(self) -> None:
        """INV-QUAL-006: no benchmark, symbol, or posture special-casing."""
        check = JAVA_CHECK.read_text(encoding="utf-8").lower()
        for token in ("nofib", "criterion", "jmh", "benchmark suite", "specialcase"):
            self.assertNotIn(token, check, "special-casing token in audit: " + token)

    def test_zero_new_flags(self) -> None:
        """The audit adds no env reads, no sysprops, and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in audit")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in audit: " + match.group(1))

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on lane files: %r" % (findings,))

    def test_owned_files_only(self) -> None:
        """This lane changes only its owned files, never forbidden ones."""
        for path in _changed_paths():
            self.assertIn(path, OWNED_PREFIXES,
                          "lane touched a file outside its scope: " + path)
            base = path.rsplit("/", 1)[-1]
            self.assertNotIn(base, NEVER_EDIT_BASENAMES,
                             "lane touched a forbidden file: " + path)

    def test_forbidden_names_stay_absent(self) -> None:
        """BlackHole.java / Caf.java stay folded into Thunk.java."""
        rts_dir = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
        for name in ("BlackHole.java", "Caf.java"):
            self.assertFalse((rts_dir / name).is_file(),
                             "forbidden split file reappeared: " + name)


class RegressionAnchor(unittest.TestCase):
    def test_anchor_absent_before_marker_commit(self) -> None:
        """Failing-first pin: the pre-change tree lacks the Note anchor."""
        base = _base_ref()
        text = _show(base, str(JAVA_CHECK.relative_to(ROOT)))
        if text is None:
            # The check file itself is new in this lane: absent file is
            # the failing-first state.
            return
        self.assertNotIn(MARKER, text,
                         "anchor already present at %s: not a failing-first pin" % base)


class JavaAudit(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        tally = "rts-blackhole-caf-jmm-audit-cases %d" % len(LEG_NAMES)
        self.assertIn(tally, proc.stdout.splitlines(),
                      "final tally must be its own line (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; fails (not skips) without a JDK."""
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        self._assert_green(_run_java_check(), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        self.assertTrue(_java_runs(), "no working java+javac on PATH")
        self._assert_green(_run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",)),
                           "fastRuntime")

    def test_positive_legs_cover_all_contracts(self) -> None:
        """The (+) legs span wake, cancel, jmm, caf, and stack."""
        prefixes = {leg.split(".")[0] for leg in POSITIVE_LEGS}
        for required in ("wake", "cancel", "jmm", "caf", "stack"):
            self.assertIn(required, prefixes, "positive contract missing: " + required)
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS), len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(len(NEGATIVE_LEGS), 2)
        for required in (
                "neg.message-null-refuses",
                "neg.cancel-unparked-lost"):
            self.assertIn(required, NEGATIVE_LEGS, "negative family missing: " + required)


if __name__ == "__main__":
    unittest.main()
