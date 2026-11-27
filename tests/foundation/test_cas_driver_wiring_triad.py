# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the WO-CAS-DRIVER-WIRING slice (Lane 9).

The intra-unit driver resolves each SCC's class bytes by content address:
after the transform gate observes a document, ``classForOrEmit`` serves a
verified class hit without re-emitting, emits once on a miss, and refuses
fail-closed on corrupt entries. This suite pins that wiring through the
existing ``DriverPhaseHooks`` seam with zero new flags:

Regression: ``CasPhaseHookAdapter.disabled`` always emits directly with no
store touch and no counter movement (default compilation stays
byte-identical), and alpha-renamed / source-tick-only equivalents share one
identical ``H_mstg`` key, so cosmetic edits never invalidate the class cache.

Positive (+): the first intra-unit resolution of an SCC misses once, emits
once, and stores the class; a fresh adapter over the same store (the next
build) serves a byte-identical hit with ``classHits >= 1`` and no second
emission; a semantic edit misses anew while the stale entry stays stored
but unreferenced.

Negative (-): a corrupted store envelope and a truncated class blob both
refuse with ``CorruptedException`` without consulting the emitter (never
serving, masking, or silently re-emitting suspect bytes); an unobserved
SCC and null wiring fail loudly.

The Java check class under test is
``ghcjvm.compiler.driver.CasDriverWiringCheck``: it is named here so the
Java-gating test observes a whole-token mention, and it runs live whenever
a JDK plus the compiler sources are present (otherwise that single leg
skips loudly instead of faking green). Enabling stays with the existing
``CasPhaseHookAdapter.of(store)`` hook: the suite additionally asserts the
adapter introduces no environment reads, no system-property reads, and no
new ``--`` flag literals, and that the flag-sprawl registry is untouched.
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
JAVA_ADAPTER = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/CasPhaseHookAdapter.java"
JAVA_SEAM = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java"
JAVA_PIPELINE = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java"
JAVA_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/driver/CasDriverWiringCheck.java"
HS_SEAM = ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"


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


class DriverWiringFiles(unittest.TestCase):
    def test_adapter_and_check_present_with_triad_legs(self) -> None:
        """The adapter extension, its check, and the wiring tokens are in place."""
        for path in (JAVA_ADAPTER, JAVA_SEAM, JAVA_PIPELINE, JAVA_CHECK):
            self.assertTrue(path.is_file(), "missing companion file: " + str(path))
        adapter = JAVA_ADAPTER.read_text(encoding="utf-8")
        for token in ("CasPhaseHookAdapter", "classForOrEmit", "ClassEmitter",
                      "classHits", "classMisses", "CLASS_ARTIFACT_NAME",
                      "MstgSccHasher", "CasStore",
                      "transformJstgJson", "beforePublishJar",
                      "disabled()", "observedDocuments",
                      "Note [Cas Driver Class Wiring]",
                      "See Note [DriverPhaseHooks Composition Order]"):
            self.assertIn(token, adapter, "adapter missing: " + token)
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("CasDriverWiringCheck", check)
        for token in ("disabledEmitsWithoutCaching", "alphaRenamedModulesShareKey",
                      "repeatedCompilationHitsCache", "semanticChangeMissesAndReemits",
                      "corruptEnvelopeRefuses", "truncatedClassRefuses",
                      "nullWiringFailsLoudly", "classHits() >= 1",
                      "never consults the emitter", "7/7 legs green"):
            self.assertIn(token, check, "check leg missing: " + token)

    def test_pipeline_invokes_the_hook_seam(self) -> None:
        """DriverPipeline runs the seam the adapter plugs (no driver edit needed)."""
        pipeline = JAVA_PIPELINE.read_text(encoding="utf-8")
        for token in ("transformJstgJson", "onMstgSccHash", "beforePublishJar",
                      "boundOrNoop"):
            self.assertIn(token, pipeline, "pipeline seam missing: " + token)
        adapter = JAVA_ADAPTER.read_text(encoding="utf-8")
        self.assertIn("implements DriverPhaseHooks", adapter,
                      "adapter must plug the DriverPhaseHooks seam")

    def test_zero_new_flags(self) -> None:
        """Enabling stays on the existing hook: no env/sysprop reads, no -- flags."""
        adapter = JAVA_ADAPTER.read_text(encoding="utf-8")
        for token in ("System.getenv", "System.getProperty", "getenv("):
            self.assertNotIn(token, adapter, "new config read: " + token)
        for match in re.finditer(r'"(--[A-Za-z][A-Za-z0-9_-]*)"', adapter):
            self.fail("new flag literal in adapter: " + match.group(1))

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
        import re as _re

        adapter = JAVA_ADAPTER.read_text(encoding="utf-8")
        # Mirror the linter: a See-reference is not a definition.
        bare = _re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", adapter)
        self.assertEqual(
            len(_re.findall(r"Note \[Cas Driver Class Wiring\]", bare)), 1,
            "Java Note defined exactly once")
        self.assertIn("See Note [DriverPhaseHooks Composition Order]", adapter)

    def test_companion_files_are_lint_clean(self) -> None:
        findings, _ = lint.lint_roots(
            [JAVA_ADAPTER, JAVA_SEAM, JAVA_CHECK, HS_SEAM])
        self.assertEqual(findings, [], "lint findings on the companion files: %r" % (findings,))


class JavaCasDriverWiring(unittest.TestCase):
    def test_java_check_runs_green_when_toolchain_present(self) -> None:
        """Live run of CasDriverWiringCheck; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: Java wiring run deferred to a JDK gate")
        check_class = "ghcjvm.compiler.driver.CasDriverWiringCheck"
        with tempfile.TemporaryDirectory(prefix="cas-driver-wiring-classes-") as tmp:
            classes = Path(tmp) / "classes"
            classes.mkdir()
            build = subprocess.run(
                [shutil.which("javac"), "-Xlint:all", "-Werror",
                 "-d", str(classes),
                 "--source-path", ":".join([
                     str(ROOT / "jvm/compiler/src"),
                     str(ROOT / "jvm/rts/src"),
                     str(ROOT / "jvm/validator/src"),
                 ]),
                 str(JAVA_CHECK)],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertEqual(build.returncode, 0,
                             "strict javac failed:\n" + build.stderr[-4000:])
            proc = subprocess.run(
                [shutil.which("java"), "-Xmx1g", "-cp", str(classes), check_class],
                cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "Java check failed:\n" + proc.stderr[-4000:])
        for marker in (
            "disabled adapter emits directly with no caching",
            "alpha-renamed equivalents share one H_mstg",
            "repeated intra-unit compilation hits cache",
            "semantic edit misses anew",
            "corrupt envelope refuses",
            "truncated class blob refuses",
            "unobserved SCC refused",
            "CasDriverWiringCheck: 7/7 legs green",
        ):
            self.assertIn(marker, proc.stdout, "missing leg marker: " + marker)
        self.assertIn("CasDriverWiringCheck: 7/7 legs green",
                      proc.stdout.splitlines(),
                      "final tally must be its own line")


if __name__ == "__main__":
    unittest.main()
