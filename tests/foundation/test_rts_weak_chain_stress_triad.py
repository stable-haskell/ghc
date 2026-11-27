# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Batch 43 Slot 6B weak-chain stress check (Class M).

The Java check class under test is
``ghcjvm.rts.RtsStableNameWeakChainStressCheck``: it exercises deep
``mkWeak#`` finalizer dependency chains (multi-hop ``w1 -> v2 (key for w2) ->
...`` teardown with no premature finalization while the head key is live,
plus ``finalizeWeak#`` idempotence under a concurrent explicit-finalize /
GC-sweep storm), key survival across closure indirection / blackhole /
CAF updates (``IND``-published thunks and ``cafs``-rooted cells keep the
weak live; unrooted shapes die with no dangling key), ``StableName#``
structural hashing consistency, ``deRefWeak#`` vs finalizer-drain race
linearization (whole-state reads only; every action delivered exactly
once), and G1/Parallel GC storm pressure — in both default and
``-Dghcjvm.fastRuntime=true`` RTS modes with identical verdicts. It runs
live whenever a JDK plus the RTS sources are present (otherwise that leg
skips loudly instead of faking green).

Regression: the exact leg names below are the failing-first pin — they
fail when the semantic pass, the holder clear, the claim ordering, or any
refusal gate regresses, and pass after. The suite names the check class
so the Java-gating test observes a whole-token mention.

Positive (+): rooted chains stay fully live; partial rooting tears down
exactly the orphaned prefix in creation order with holders cleared and
sentinels on dereference; manual finalization wins once and a sweep
between claims changes nothing; IND/CAF-rooted keys survive updates;
stable entries share ids that survive passes and weak deaths; concurrent
deref/finalize reads stay whole; storms never flip a verdict.

Negative (-): double finalization is a dead-reporting no-op that never
redelivers; dereference after explicit finalization reports absent
(``0`` / sentinel); null-key / null-value / null-finalizer and corrupt
non-heap keys refuse; non-weak pointers to ``deRef`` / ``finalize`` /
``addC``, non-Addr function pointers, and nonzero-flag C finalizers
refuse; ``addC`` on a dead weak reports zero; post-GC stale dereference
yields the sentinel with an empty registry.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsStableNameWeakChainStressCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "chain.built-depth-8",
    "chain.rooted-all-live",
    "chain.rooted-all-deref-live",
    "chain.partial-teardown-3-dead",
    "chain.partial-survivors-live",
    "chain.partial-dead-sentinel",
    "chain.unrooted-full-teardown",
    "chain.topological-creation-order",
    "chain.holders-cleared",
    "chain.unrooted-deref-sentinel",
    "chain.swept-empty",
    "fin.explicit-wins-once",
    "fin.sweep-skips-manual-dead",
    "fin.second-finalize-dead-noop",
    "fin.manual-never-redelivered",
    "fin.explicit-chain-then-pass-clean",
    "fin.concurrent-sweep-exactly-once",
    "fin.concurrent-registry-empty",
    "key.ind-update-survives",
    "touch.keepalive-stable",
    "key.ind-update-unrooted-dies",
    "key.ind-payload-root-survives",
    "key.caf-rooted-live",
    "key.caf-ind-update-survives",
    "key.caf-unrooted-dies",
    "sn.same-referent-same-id",
    "sn.distinct-referents-distinct-ids",
    "sn.hash-is-identity",
    "sn.ind-resolves-to-payload",
    "sn.stable-across-passes",
    "sn.survives-weak-death",
    "race.deref-finalize-linear",
    "race.drain-exactly-once",
    "race.drain-registry-empty",
    "gc.storm-rooted-live",
    "gc.storm-unrooted-dies",
    "gc.storm-flip-consistent",
    "gc.storm-registry-empty",
    "neg.double-finalize-noop",
    "neg.deref-after-finalize-absent",
    "neg.null-key-refuses",
    "neg.null-value-refuses",
    "neg.null-finalizer-refuses",
    "neg.null-nofinalizer-refuses",
    "neg.corrupt-key-refuses",
    "neg.non-weak-deref-refuses",
    "neg.non-weak-finalize-refuses",
    "neg.non-weak-addc-refuses",
    "neg.bad-fp-addc-refuses",
    "neg.nonzero-flag-addc-refuses",
    "neg.dead-addc-reports-zero",
    "neg.gc-collects",
    "neg.stale-deref-sentinel",
    "neg.registry-untouched",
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
    check_class = "ghcjvm.rts.RtsStableNameWeakChainStressCheck"
    with tempfile.TemporaryDirectory(prefix="weak-chain-stress-classes-") as tmp:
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


class ChainFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsStableNameWeakChainStressCheck", check)
        for token in (
                "WeakTrace", "RootSnapshot", "Weak#DUMMY", "DUMMY",
                "makeStableName", "stableNameToInt",
                "finalizeExplicit", "Thunk.touch",
                "See Note [Weak Chain Stress Shapes]",
                "rts-weak-chain-stress-cases ok"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the stress check never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.ref", check, "host weak-ref import in check")
        self.assertNotIn("WeakReference", check, "host WeakReference in check")

    def test_zero_new_flags(self) -> None:
        """The check adds no env reads beyond fastRuntime and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in check")
        for match in re.finditer(r"getProperty\(\"([^\"]+)\"\)", check):
            self.assertEqual(match.group(1), "ghcjvm.fastRuntime",
                             "new system property in check: " + match.group(1))
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in check: " + match.group(1))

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
            len(re.findall(r"Note \[Weak Chain Stress Shapes\]", bare)), 1,
            "Java Note defined exactly once")
        self.assertIn("See Note [Weak Chain Stress Shapes]", check)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaWeakChainStress(unittest.TestCase):
    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: stress run deferred to a JDK gate")
        proc = _run_java_check()
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn("rts-weak-chain-stress-cases ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: stress run deferred to a JDK gate")
        proc = _run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",))
        self.assertEqual(proc.returncode, 0,
                         "Java check failed (fastRuntime):\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout,
                          "missing leg marker (fastRuntime): " + leg)
        self.assertIn("rts-weak-chain-stress-cases ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line (fastRuntime)")


if __name__ == "__main__":
    unittest.main()
