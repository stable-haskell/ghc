# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Batch 31 Slot 6A weak/finalizer litmus (Class M).

The Java check class under test is
``ghcjvm.rts.RtsWeakFinalizerLitmusCheck``: it exercises Haskell semantic
``Weak`` key reachability vs collection with ordered Haskell finalizer
firing (no leaked raw closure refs, INV-HEAP-002/003), ephemeron
key->value liveness chains, ``BlockedIndefinitelyOnMVar`` /
``BlockedIndefinitelyOnSTM`` detection for unreachable waiters (live
waiters stay retained), stable names, and fail-closed negative legs — in
both default and ``-Dghcjvm.fastRuntime=true`` RTS modes with identical
verdicts. It runs live whenever a JDK plus the RTS sources are present
(otherwise that leg skips loudly instead of faking green).

Regression: the exact leg names below are the failing-first pin — they
fail when the semantic pass, the holder clear, the death ordering, or
any refusal gate regresses, and pass after. The suite names the check
class so the Java-gating test observes a whole-token mention.

Positive (+): rooted keys keep weaks live with live dereference; ordered
multi-weak deaths arrive in registry order with each action exactly
once; unrooted ephemeron cycles die while independently rooted values
(and key-rooted shapes) stay live; live-referenced MVar/STM waiters stay
retained and unblocked; same-referent stable names share one entry with
one id.

Negative (-): bogus weak-key registration (non-heap keys, null lanes,
data finalizer actions), non-Weak deRef/addC/finalize, double
finalization, dead-weak C attach, and post-GC stale dereference (always
w0=0 plus the canonical DUMMY sentinel, never a bare null or the dead
value) all fail closed deterministically.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsWeakFinalizerLitmusCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "weak.live-key-survives",
    "weak.live-deref",
    "weak.dead-key-dies",
    "weak.death-freezes-triple",
    "weak.holder-cleared-no-raw-leak",
    "weak.post-gc-deref-dummy",
    "weak.swept",
    "weak.ordered-finalizer-firing",
    "weak.ordered-swept",
    "eph.cycle-unrooted-dies",
    "eph.value-only-root-lives",
    "eph.value-only-deref",
    "eph.key-rooted-lives",
    "mvar.park-class",
    "mvar.live-waiter-retained",
    "mvar.stranded-waiter-unretained",
    "mvar.stranded-key-dies",
    "stm.live-waiter-retained",
    "stm.stranded-waiter-unretained",
    "stable.same-referent-same-entry",
    "stable.distinct-referents-distinct",
    "stable.non-name-refuses",
    "stable.null-refuses",
    "neg.non-heap-key-refuses",
    "neg.null-key-refuses",
    "neg.null-value-refuses",
    "neg.data-action-refuses",
    "neg.no-finalizer-non-heap-refuses",
    "neg.registry-untouched",
    "neg.non-weak-deref-refuses",
    "neg.non-weak-addc-refuses",
    "neg.non-weak-finalize-refuses",
    "neg.first-finalize-wins",
    "neg.double-finalize-refuses",
    "neg.dead-addc-reports-zero",
    "neg.gc-collects",
    "neg.stale-deref-sentinel",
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
    check_class = "ghcjvm.rts.RtsWeakFinalizerLitmusCheck"
    with tempfile.TemporaryDirectory(prefix="weak-finalizer-litmus-classes-") as tmp:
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


class LitmusFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsWeakFinalizerLitmusCheck", check)
        for token in (
                "WeakTrace", "RootSnapshot", "BlockedIndefinitelyOnMVar",
                "BlockedIndefinitelyOnSTM", "Weak#DUMMY", "DUMMY",
                "censusRetainedCopy", "makeStableName", "stableNameToInt",
                "See Note [Weak Litmus Reachability Shapes]",
                "rts-weak-finalizer-litmus-cases ok"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the litmus never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.ref", check, "host weak-ref import in litmus")
        self.assertNotIn("WeakReference", check, "host WeakReference in litmus")

    def test_zero_new_flags(self) -> None:
        """The litmus adds no env/sysprop reads beyond fastRuntime and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in litmus")
        for match in re.finditer(r"getProperty\(\"([^\"]+)\"\)", check):
            self.assertEqual(match.group(1), "ghcjvm.fastRuntime",
                             "new system property in litmus: " + match.group(1))
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in litmus: " + match.group(1))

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
            len(re.findall(r"Note \[Weak Litmus Reachability Shapes\]", bare)), 1,
            "Java Note defined exactly once")
        self.assertIn("See Note [Weak Litmus Reachability Shapes]", check)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaWeakFinalizerLitmus(unittest.TestCase):
    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: litmus run deferred to a JDK gate")
        proc = _run_java_check()
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn("rts-weak-finalizer-litmus-cases ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: litmus run deferred to a JDK gate")
        proc = _run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "Java check failed (fastRuntime):\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout,
                          "missing leg marker (fastRuntime): " + leg)
        self.assertIn("rts-weak-finalizer-litmus-cases ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line (fastRuntime)")


if __name__ == "__main__":
    unittest.main()
