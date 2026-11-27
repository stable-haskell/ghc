# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Batch 38 Slot 6B weak/stablename litmus (Class M).

The Java check class under test is
``ghcjvm.rts.RtsWeakStableNameLitmusCheck``: it exercises ``eqStableName#``
identity determinism and hash-cons stability across GC cycles against
``mkWeak#``/``deRefWeak#`` explicit semantic liveness boundaries (the weak
registry is NON-semantic storage, INV-HEAP-002/003), multi-thread
``finalizeWeak#`` exactly-once execution with C-finalizer newest-first
ordering and a deRef/finalize race-coherence litmus plus ``touch#`` /
explicit keepAlive barriers (INV-RTS-004), and fail-closed negative legs
(use-after-finalize sentinel dereference, null key/value refusal,
corrupt/released ``StablePtr`` refusal, raw closure isolation INV-HEAP-005)
— in both default and ``-Dghcjvm.fastRuntime=true`` RTS modes with identical
verdicts. It runs live whenever a JDK plus the RTS sources are present
(otherwise that leg skips loudly instead of faking green).

Regression: the exact leg names below are the failing-first pin — they
fail when the semantic pass, the holder clear, the claim ordering, or any
refusal gate regresses, and pass after. The suite names the check class
so the Java-gating test observes a whole-token mention.

Positive (+): same-referent stable entries share one id that survives GC
cycles and weak deaths; rooted keys keep weaks live; start-gate finalize
races elect exactly one winner; C finalizers freeze newest-first with the
Haskell action delivered once; concurrent dereferences stay coherent;
touch#/keepAlive fences keep rooted values usable.

Negative (-): use-after-finalize dereference returns the canonical DUMMY
sentinel (never a bare null, never a throw); double finalization reports
dead; null/non-heap weak keys and values refuse; corrupt, null, and
released StablePtr carriers refuse loudly; double free refuses;
post-GC stale dereference yields the sentinel.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsWeakStableNameLitmusCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "sn.same-referent-same-entry",
    "sn.same-entry-same-int",
    "sn.hash-cons-repeatable",
    "sn.distinct-referents-distinct",
    "sn.eq-reflexive-identity",
    "sn.hash-cons-stable-across-gc",
    "sn.weak-death-keeps-stable-entry",
    "weak.rooted-key-live-deref",
    "weak.registry-nonsemantic-unrooted-dies",
    "weak.unrooted-deref-sentinel",
    "weak.holder-cleared-no-raw-leak",
    "weak.stable-name-survives-weak-death",
    "fin.exactly-once-races",
    "fin.winner-swept",
    "fin.attach-first",
    "fin.attach-second",
    "fin.c-newest-first-order",
    "fin.haskell-action-delivered-once",
    "fin.deref-finalize-race-coherent",
    "touch.null-noop",
    "touch.rooted-survives",
    "touch.keepalive-uses-value",
    "neg.finalize-wins-action",
    "neg.use-after-finalize-deref-clean",
    "neg.double-finalize-refuses",
    "neg.null-key-refuses",
    "neg.null-value-refuses",
    "neg.null-nofinalizer-refuses",
    "neg.non-heap-key-refuses",
    "neg.registry-untouched",
    "neg.corrupt-stableptr-deref-refuses",
    "neg.null-stableptr-deref-refuses",
    "neg.make-stableptr-null-refuses",
    "neg.stableptr-deref-live",
    "neg.stableptr-identity-not-payload",
    "neg.released-stableptr-deref-refuses",
    "neg.double-free-refuses",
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
    check_class = "ghcjvm.rts.RtsWeakStableNameLitmusCheck"
    with tempfile.TemporaryDirectory(prefix="weak-stablename-litmus-classes-") as tmp:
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
        self.assertIn("RtsWeakStableNameLitmusCheck", check)
        for token in (
                "WeakTrace", "RootSnapshot", "Weak#DUMMY", "DUMMY",
                "makeStableName", "stableNameToInt",
                "finalizeExplicit", "Thunk.touch",
                "See Note [Weak StableName Litmus Shapes]",
                "rts-weak-stablename-litmus-cases ok"):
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
            len(re.findall(r"Note \[Weak StableName Litmus Shapes\]", bare)), 1,
            "Java Note defined exactly once")
        self.assertIn("See Note [Weak StableName Litmus Shapes]", check)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaWeakStableNameLitmus(unittest.TestCase):
    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: litmus run deferred to a JDK gate")
        proc = _run_java_check()
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:])
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        self.assertIn("rts-weak-stablename-litmus-cases ok",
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
        self.assertIn("rts-weak-stablename-litmus-cases ok",
                      proc.stdout.splitlines(),
                      "final tally must be its own line (fastRuntime)")


if __name__ == "__main__":
    unittest.main()
