# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Batch 31 Slot 6C CAF/black-hole stress (Class M).

The Java check class under test is
``ghcjvm.rts.RtsCafBlackholeStressCheck``: it exercises RTS CAF ownership
(INV-RTS-003, no ``<clinit>``/``ExceptionInInitializerError`` poisoning),
concurrent multi-capability thunk claim and black-hole waiter wakeup queues
(``noDuplicate#`` single evaluation, deterministic cross-capability
resumption), re-entrant black-hole self-cycles (``<<loop>>`` NonTermination
detection) plus async ``throwTo`` unmasking of a black-hole waiter without
stranded queues, and fail-closed negative legs — in both default and
``-Dghcjvm.fastRuntime=true`` RTS modes with identical verdicts. It runs live
whenever a JDK plus the RTS sources are present (otherwise that leg skips
loudly instead of faking green).

Regression: the exact leg names below are the failing-first pin — they fail
when CAF ownership, the claim/wakeup path, self-cycle detection, async
unmasking, or any refusal gate regresses, and pass after. The suite names the
check class so the Java-gating test observes a whole-token mention.

Positive (+): a failing CAF body throws only its value to callers while the
fiber-level raise stays a USER HsException and the cell retries safely with
no stranded black hole and a live classloader/registry; exactly one of eight
racing carriers wins a contended claim; every parked waiter wakes once and
shares one published value on one capability and deterministically across
two capabilities (pinned by a mid-stack recorder, identical in both modes);
a self-cycle raises ``<<loop>>`` once and the retry re-raises the cached
failure with the body evaluated exactly once; an UNMASKED black-hole waiter
observes ``throwTo`` immediately while a MASKED_INTERRUPTIBLE waiter defers
(blocked, still parked, exactly one pending) and delivers exactly once after
unmasking with no stranded queue.

Negative (-): link without park staging, nested link stages, commit/abort
with no active stage, null CAF keys/cells, racing link-stage commits (peer
resident kept, no silent aliasing), and double CAF registration (first
resident wins) all refuse deterministically while published cells survive
revert and live cells and the registry stay untouched.

Fast-mode teardown note (pre-existing, out of lane): scheduler-driven
completion clears the completed fiber's ``r0`` under fastRuntime (also
visible in the committed ``BlackholeHelloCheck`` hello-share legs under fast
mode), so cross-mode resumption is pinned by the check's mid-stack
``ValueRecorder`` rather than the post-completion register; no production
behavior is changed by this lane.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsCafBlackholeStressCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "caf.eval-throws-to-callers: caf bit set",
    "caf.eval-throws-to-callers: caller sees thrown value",
    "caf.eval-throws-to-callers: uncaught raise stays HsException",
    "caf.eval-throws-to-callers: no EIIE leak",
    "caf.eval-throws-to-callers: cell not stranded",
    "caf.eval-throws-to-callers: owner done clean",
    "caf.no-clinit-poisoning: first registration wins",
    "caf.no-clinit-poisoning: failure is thrown value",
    "caf.no-clinit-poisoning: cell still registered",
    "caf.no-clinit-poisoning: classloader alive",
    "caf.no-clinit-poisoning: registry serves new keys",
    "caf.retry-reraise-safe: re-raises to caller",
    "caf.retry-reraise-safe: cell never stranded",
    "caf.waiter-shares-after-publish: waiter parks",
    "caf.waiter-shares-after-publish: owner publishes",
    "caf.waiter-shares-after-publish: waiter shares value",
    "claim.contended-single-winner: racers gathered",
    "claim.contended-single-winner: racers joined",
    "claim.contended-single-winner: exactly one winner",
    "claim.contended-single-winner: cell is black hole",
    "claim.contended-single-winner: winner publishes shared value",
    "claim.wait-queue-wakes-once: all waiters parked",
    "claim.wait-queue-wakes-once: publish wakes every waiter",
    "claim.wait-queue-wakes-once: every waiter shares one value",
    "cap.two-cap-deterministic-resumption: cap-1 waiter parks",
    "cap.two-cap-deterministic-resumption: owner publishes",
    "cap.two-cap-deterministic-resumption: waiter shares value",
    "bh.self-cycle-nontermination: owner raised <<loop>>",
    "bh.self-cycle-nontermination: no stranded black hole",
    "bh.self-cycle-nontermination: body ran once",
    "bh.retry-after-loop-clean: first force loops",
    "bh.retry-after-loop-clean: retry re-raises cached <<loop>>",
    "bh.retry-after-loop-clean: body evaluated once",
    "bh.retry-after-loop-clean: cell never stranded",
    "async.unmasked-bh-interrupt: waiter sees throwTo",
    "async.unmasked-bh-interrupt: waiter not stranded",
    "async.unmasked-bh-interrupt: queue drains after revert",
    "async.masked-defers-unmask-delivers-once: masked defers",
    "async.masked-defers-unmask-delivers-once: unmask polls RAISE",
    "async.masked-defers-unmask-delivers-once: delivered exactly once",
    "async.masked-defers-unmask-delivers-once: no stranded queue",
    "neg.link-without-staging-refuses: link refused",
    "neg.link-without-staging-refuses: cell untouched",
    "neg.revert-published-is-noop: value survives revert",
    "neg.double-link-stage-refuses: nested stage refused",
    "neg.commit-without-stage-refuses: commit refused",
    "neg.commit-without-stage-refuses: abort refused",
    "neg.null-caf-registration-refuses: all null inputs refused",
    "neg.double-caf-commit-conflicts: peer published",
    "neg.double-caf-commit-conflicts: conflicting commit refused",
    "neg.double-caf-commit-conflicts: peer resident kept",
    "neg.double-register-keeps-resident: first wins",
)

POSITIVE_LEGS = tuple(
    leg for leg in LEG_NAMES
    if leg.split(":")[0].split(".")[0] in ("caf", "claim", "cap", "bh", "async")
)

NEGATIVE_LEGS = tuple(
    leg for leg in LEG_NAMES if leg.startswith("neg.")
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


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
    check_class = "ghcjvm.rts.RtsCafBlackholeStressCheck"
    with tempfile.TemporaryDirectory(prefix="caf-bh-stress-classes-") as tmp:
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


class StressFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsCafBlackholeStressCheck", check)
        for token in (
                "INV-RTS-003", "noDuplicate#", "nonTermination",
                "ValueRecorder", "blackholeOwnerAcquire",
                "See Note [Caf Blackhole Stress Shapes]",
                "rts-caf-bh-stress-cases"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the stress never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.ref", check, "host weak-ref import in stress")
        self.assertNotIn("WeakReference", check, "host WeakReference in stress")

    def test_zero_new_flags(self) -> None:
        """The stress adds no env reads, no sysprops, and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in stress")
        self.assertNotIn("getProperty", check, "new system property in stress")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in stress: " + match.group(1))

    def test_flag_sprawl_registry_untouched(self) -> None:
        """The registry records no new flag: this lane adds none."""
        self.assertTrue(FLAG_REGISTRY.is_file(), "flag-sprawl registry missing")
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
            len(re.findall(r"Note \[Caf Blackhole Stress Shapes\]", bare)),
            1,
            "Java Note defined exactly once")
        self.assertIn("See Note [Caf Blackhole Stress Shapes]", check)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaCafBhStress(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        # The retry leg runs twice (two forced rounds), so the tally exceeds
        # the unique pinned-leg count by exactly one.
        self.assertEqual(
            proc.stdout.count("ok caf.retry-reraise-safe: re-raises to caller"), 2,
            "retry leg must fire once per round (%s)" % mode)
        tally = "rts-caf-bh-stress-cases %d" % (len(LEG_NAMES) + 1)
        self.assertIn(tally, proc.stdout.splitlines(),
                      "final tally must be its own line (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: stress run deferred to a JDK gate")
        self._assert_green(_run_java_check(), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: stress run deferred to a JDK gate")
        self._assert_green(_run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",)),
                           "fastRuntime")

    def test_positive_legs_cover_all_contracts(self) -> None:
        """The (+) legs span CAF ownership, claim, resume, loop, and async."""
        prefixes = {leg.split(":")[0] for leg in POSITIVE_LEGS}
        for required in (
                "caf.eval-throws-to-callers",
                "caf.no-clinit-poisoning",
                "caf.retry-reraise-safe",
                "caf.waiter-shares-after-publish",
                "claim.contended-single-winner",
                "claim.wait-queue-wakes-once",
                "cap.two-cap-deterministic-resumption",
                "bh.self-cycle-nontermination",
                "bh.retry-after-loop-clean",
                "async.unmasked-bh-interrupt",
                "async.masked-defers-unmask-delivers-once"):
            self.assertIn(required, prefixes, "positive contract missing: " + required)
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS), len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(len(NEGATIVE_LEGS), 11)
        for required in (
                "neg.link-without-staging-refuses",
                "neg.revert-published-is-noop",
                "neg.double-link-stage-refuses",
                "neg.commit-without-stage-refuses",
                "neg.null-caf-registration-refuses",
                "neg.double-caf-commit-conflicts",
                "neg.double-register-keeps-resident"):
            self.assertTrue(any(leg.split(":")[0] == required for leg in NEGATIVE_LEGS),
                            "negative family missing: " + required)


if __name__ == "__main__":
    unittest.main()
