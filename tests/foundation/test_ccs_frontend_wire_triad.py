# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 18 (``-prof``/``-fprof-auto``/``-xc`` frontend wire).

``CcsPhaseHookAdapter`` wires the standard GHC profiling spellings
(compile-time ``-prof`` / ``-fprof-auto*`` / ``-fno-prof*``, the ``-px``
alias and the bare ``-xc`` spelling, runtime ``+RTS -p`` / ``+RTS -xc`` /
``-po``) consistently through ``DriverPhaseHooks`` onto the runtime launch
properties the RTS honors (``-Dghcjvm.rts.prof=true``,
``-Dghcjvm.rts.xc=true``) and the backend build-JVM properties the compiler
honors (``-Dghcjvm.codegen.prof=true`` plus ``-Dghcjvm.codegen.profScope``),
failing closed on invalid or conflicting combinations.

Positive (+): the adapter parses every documented spelling (static source
legs plus a live ``javac``-compiled probe run of ``CcsFrontendWireCheck``
against the built trees), ``runtimeJvmArgs`` / ``compileJvmArgs`` /
``compileJvmScopeArgs`` map options onto the exact ``-D`` flags, and the
``beforeFrontend`` gate passes valid requests while injecting no frontend
flags either way.

Negative (-): invalid ``-p...`` (``-p``, ``-pzzt``), empty/missing ``-po``,
and unterminated ``+RTS`` fail closed, and conflicting ``-po``-without-
``-prof`` combinations (bare, glued, ``+RTS``-wrapped, or orphaned by a
later ``-fno-prof*`` disarm) fail closed; with profiling OFF no ``.prof``
is written and hot ``Thunk`` paths still name no profiling class.

Regression: ``CcsFrontendWireCheck`` and ``DriverPhaseHooksCheck`` stay
green through the split main/test classpath, and the default (``NOOP`` /
``disabled``) frontend argv stays byte-identical.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
ADAPTER_SRC = (
    REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "driver" / "CcsPhaseHookAdapter.java"
)
CHECK_SRC = (
    REPO_ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "driver" / "CcsFrontendWireCheck.java"
)
JAVA_DRIVER = (
    REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    / "SourceDriver.java"
)
RTS_SWITCHES = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "RtsSwitchPoints.java"
THUNK_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Thunk.java"
SCRIPTS = REPO_ROOT / "scripts"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


class AdapterSourcesPresent(unittest.TestCase):
    """Positive (+): the adapter exists with the required shape."""

    def test_adapter_source_present(self) -> None:
        self.assertTrue(ADAPTER_SRC.is_file(), "CcsPhaseHookAdapter.java missing")
        text = ADAPTER_SRC.read_text(encoding="utf-8")
        for token in (
            "record CcsFrontendOptions",
            "public static CcsFrontendOptions parse",
            "public static List<String> runtimeJvmArgs",
            "public static List<String> compileJvmArgs",
            "public static List<String> compileJvmScopeArgs",
            "beforeFrontend",
            "unterminated +RTS",
            "unknown profiling option",
            "without -prof",
            "CcsPhaseHookAdapter",
        ):
            self.assertIn(token, text, "adapter missing: " + token)

    def test_check_source_present(self) -> None:
        self.assertTrue(CHECK_SRC.is_file(), "CcsFrontendWireCheck.java missing")
        text = CHECK_SRC.read_text(encoding="utf-8")
        for token in (
            "CcsFrontendWireCheck",
            "offMapsToNothing",
            "profArmsProfReport",
            "fprofAutoArmsCodegenWithScope",
            "xcSpellingsArmTraces",
            "poRoutesReportPath",
            "conflictingPoWithoutProfThrows",
        ):
            self.assertIn(token, text, "check missing: " + token)

    def test_rts_honors_launch_properties(self) -> None:
        text = RTS_SWITCHES.read_text(encoding="utf-8")
        for token in (
            "applySystemProperties",
            "ghcjvm.rts.prof",
            "ghcjvm.rts.xc",
        ):
            self.assertIn(token, text, "RTS missing: " + token)

    def test_seam_files_are_lint_clean(self) -> None:
        lint = _load("lint_ghc_quality")
        seam_note = (
            REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
            / "compiler" / "driver" / "DriverPhaseHooks.java"
        )
        # The Note definition travels with the reference: the linter
        # flags a See Note whose definition is outside the linted
        # roots, so the definition file rides along.
        hs_note = REPO_ROOT / "frontend" / "src" / "GhcJvm" / "Frontend" / "PhaseHooks.hs"
        findings, _ = lint.lint_roots(
            [ADAPTER_SRC, CHECK_SRC, JAVA_DRIVER, seam_note, hs_note])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))


class AdapterNegativeStatic(unittest.TestCase):
    """Negative (-): bad spellings and conflicts stay fail-closed statically."""

    def test_hot_thunk_names_no_profiling_class(self) -> None:
        text = THUNK_SRC.read_text(encoding="utf-8")
        for token in (
            "CostCentreStack",
            "CcsPhaseHookAdapter",
            "ProfReportEmitter",
            "isProfilingEnabled",
            "isXcEnabled",
            "ghcjvm.rts.prof",
        ):
            self.assertNotIn(token, text, "hot path names profiling: " + token)

    def test_no_unregistered_flags(self) -> None:
        text = ADAPTER_SRC.read_text(encoding="utf-8")
        # Only standard GHC spellings plus the already-registered -D
        # system properties may appear as flag literals.
        self.assertNotIn("--link-mode", text)
        self.assertIn("-Dghcjvm.rts.prof=true", text)
        self.assertIn("-Dghcjvm.rts.xc=true", text)
        self.assertIn("-Dghcjvm.codegen.prof=true", text)


def _built_dir(*rel: str) -> Path | None:
    cand = REPO_ROOT.joinpath(*rel)
    return cand if cand.is_dir() else None


def _probe_classpath() -> list[Path]:
    dirs = []
    for rel in ((".build", "jvm", "rts"), (".build", "jvm", "compiler")):
        cand = _built_dir(*rel)
        if cand is not None:
            dirs.append(cand)
    return dirs


class AdapterLiveProbe(unittest.TestCase):
    """Live legs: compile and run the wire check with javac/java on PATH."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = shutil.which("javac")
        cls.java = shutil.which("java")
        cls.cp_dirs = _probe_classpath()

    def _require(self) -> str:
        if not self.javac:
            self.skipTest("no javac on PATH; probe deferred")
        if not self.java:
            self.skipTest("no java on PATH; probe deferred")
        if len(self.cp_dirs) < 2:
            self.skipTest("built RTS+compiler classes missing; run make rts-build-fast compiler-build-fast")
        return os.pathsep.join(str(d) for d in self.cp_dirs)

    def _compile_adapter_and_check(self, tmp: str, cp: str) -> None:
        build = subprocess.run(
            [self.javac, "-cp", cp, "-d", tmp, str(ADAPTER_SRC), str(CHECK_SRC)],
            capture_output=True,
            text=True,
            timeout=300,
        )
        self.assertEqual(build.returncode, 0, build.stderr[-4000:])

    def test_wire_check_green_end_to_end(self) -> None:
        """+ / - legs live: parse, mapping, refusal, conflict, gate."""
        cp = self._require()
        with tempfile.TemporaryDirectory(prefix="ccs-wire-probe-") as tmp:
            self._compile_adapter_and_check(tmp, cp)
            run = subprocess.run(
                [self.java, "-cp", os.pathsep.join([tmp, cp]),
                 "ghcjvm.compiler.driver.CcsFrontendWireCheck"],
                capture_output=True,
                text=True,
                timeout=300,
            )
            self.assertEqual(
                run.returncode, 0,
                "check failed:\nstdout:\n%s\nstderr:\n%s" % (run.stdout, run.stderr),
            )
            self.assertIn("legs green", run.stdout)

    def test_neighboring_phase_hooks_check_stays_green(self) -> None:
        """Regression: the neighboring seam check stays green."""
        cp = self._require()
        assert self.java is not None
        test_dir = _built_dir(".build", "jvm", "compiler-test")
        if test_dir is None or not (
            test_dir / "ghcjvm" / "compiler" / "driver" / "DriverPhaseHooksCheck.class"
        ).is_file():
            self.skipTest("compiler-test classes not built")
        proc = subprocess.run(
            [self.java, "-Xmx1g", "-cp",
             os.pathsep.join([str(test_dir), cp]),
             "ghcjvm.compiler.driver.DriverPhaseHooksCheck"],
            capture_output=True,
            text=True,
            timeout=300,
        )
        self.assertEqual(
            proc.returncode, 0,
            "DriverPhaseHooksCheck failed:\nstdout:\n%s\nstderr:\n%s"
            % (proc.stdout, proc.stderr),
        )


if __name__ == "__main__":
    unittest.main()
