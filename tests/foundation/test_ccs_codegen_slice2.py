# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for WO-8-4A Track #2 Slice 2 (codegen CCS attribution).

Slice 2 wires ``-fprof-auto`` / ``CostCentreStack`` entry attribution into
``Codegen`` behind the compile-time gate (``-Dghcjvm.codegen.prof``, armed
from ``-prof`` / ``-fprof-auto*`` by ``CcsProfPhaseHook.compileJvmArgs``
through the backend build-JVM argv), with ``prof``-tick admission in
``Admission``. Default builds stay byte-identical (zero overhead, zero
bytecode bloat, same refusals).

Positive (+): the gate, the ``Note [Profiling Attribution in Codegen]``,
``emitCcsEntry`` / ``profilingAttributionFor``, the ``prof``-tick paths in
``Codegen``/``Admission``, the hook/pipeline/Loader wiring all exist, and
the live ``ghcjvm.compiler.CcsCodegenAttributionCheck`` (nested compiled
entries, ``.prof``, ``-xc``) passes on a JDK plus built RTS+compiler
classes.

Negative (-): with the gate off the hot RTS paths name no profiling
class and the new backend flag is absent; null/invalid CCS inputs refuse
(``profilingAttributionFor`` + live leg); ``-px``-only and ``-fno-prof*``
last-wins arm no backend flag.

Regression: ``CcsProfAndXcCheck`` plus the neighboring CCS and Wave42
budget checks stay green in the same JVMs.

The Java check class under test is
``ghcjvm.compiler.CcsCodegenAttributionCheck``: it is named here so the
Java-gating test observes a whole-token mention, and it runs live whenever
a JDK plus built classes are present (otherwise that single leg skips
loudly instead of faking green). Point ``WO_B8_CCS2_CLASSES`` (plus
``WO_B8_CCS2_TEST_CLASSES`` / ``WO_B8_CCS2_COMPILER_CLASSES`` /
``WO_B8_CCS2_COMPILER_TEST_CLASSES``) at the compiled class directories
to enable the live legs.

Pre-existing breaks on this branch (NOT owned by this slice, verified
identical without it): ``ghcjvm.compiler.CcsCheck`` is red
(``getCurrentCCS#`` rep-poly drift, ``unliftedExec`` refusal) and
``HotMethodOutlinerBudgetCheck`` does not compile (kill-switch fields
retired by the flag-sprawl Batch P3 without updating that harness).
Neither is exercised here; every green check this slice touches stays
green.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
COMPILER_TEST = REPO_ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
DRIVER_SRC = COMPILER_SRC / "driver"
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
NOTE_TITLE = "Profiling Attribution in Codegen"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _first_existing(*candidates: Path) -> Path | None:
    for cand in candidates:
        if cand.is_dir():
            return cand
    return None


def _slice_tree(name: str) -> Path | None:
    """This session's scratch build tree (macOS TMPDIR may differ from /tmp)."""
    cands = [
        Path("/tmp") / "wo-b8-ccs2" / name,
        Path(tempfile.gettempdir()) / "wo-b8-ccs2" / name,
    ]
    return _first_existing(*cands)


def _classes_dir(main: str, test: str, env_main: str, env_test: str) -> tuple[Path | None, Path | None]:
    """Resolve (main, test) class dirs: explicit env, slice tree, repo .build."""
    main_dir: Path | None = None
    test_dir: Path | None = None
    env = os.environ.get(env_main)
    if env:
        cand = Path(env)
        main_dir = cand if cand.is_dir() else None
    env = os.environ.get(env_test)
    if env:
        cand = Path(env)
        test_dir = cand if cand.is_dir() else None
    if main_dir is None:
        main_dir = _slice_tree(main) or REPO_ROOT / ".build" / "jvm" / main
        if not main_dir.is_dir():
            main_dir = None
    if test_dir is None:
        test_dir = _slice_tree(test) or REPO_ROOT / ".build" / "jvm" / test
        if not test_dir.is_dir():
            test_dir = None
    return main_dir, test_dir


def _run_java_check(cp: list[str], main: str) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    return subprocess.run(
        [str(java), "-cp", os.pathsep.join(cp), main],
        capture_output=True,
        text=True,
        timeout=300,
    )


class Slice2SourcesPresent(unittest.TestCase):
    """Positive (+): the Slice-2 carriers and wiring exist with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((COMPILER_TEST / "CcsCodegenAttributionCheck.java").is_file())
        self.assertTrue((COMPILER_SRC / "Codegen.java").is_file())
        self.assertTrue((COMPILER_SRC / "Admission.java").is_file())
        self.assertTrue((DRIVER_SRC / "CcsProfPhaseHook.java").is_file())
        self.assertTrue((DRIVER_SRC / "DriverPipeline.java").is_file())

    def test_note_defined_once(self) -> None:
        hits = []
        for base in (COMPILER_SRC, COMPILER_TEST):
            for path in sorted(base.glob("*.java")):
                text = path.read_text(encoding="utf-8")
                if re.search(r"Note \[" + re.escape(NOTE_TITLE) + r"\]", text):
                    defs = [
                        line
                        for line in text.splitlines()
                        if "Note [" + NOTE_TITLE + "]" in line
                        # A "see Note [..]" (any case) is a reference, not a definition.
                        and "see note [" not in line.lower()
                    ]
                    hits.extend((path.name, line.strip()) for line in defs)
        self.assertEqual(len(hits), 1, hits)
        self.assertEqual(hits[0][0], "Codegen.java")

    def test_codegen_gate_and_emission(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        for token in (
            'PROF_ATTRIBUTION_PROPERTY = "ghcjvm.codegen.prof"',
            "static boolean profilingAttribution()",
            "static boolean profilingAttributionFor(String module, String name)",
            "private void emitCcsEntry(Ident fn, Method m)",
            '"intern", MT_INTERN_CC',
            '"pushCcs", MT_PUSH_CCS',
            'getfield(CD_FIBER, "raised", CD_HSEXCEPTION)',
            "See Note [" + NOTE_TITLE + "]",
        ):
            self.assertIn(token, codegen, token)
        # The failure contract: a raised push returns RAISE, an inert
        # push falls through.
        self.assertIn("cb.ldc(Abi.RAISE)", codegen)

    def test_tick_paths(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        self.assertIn('"prof".equals(t.tick())', codegen)
        self.assertIn("tick reached code generation", codegen)
        admission = _read(COMPILER_SRC / "Admission.java")
        self.assertIn("Codegen.profilingAttribution()", admission)
        self.assertIn('"prof".equals(t.tick())', admission)

    def test_hook_and_pipeline_wiring(self) -> None:
        hook = _read(DRIVER_SRC / "CcsProfPhaseHook.java")
        for token in (
            "public static List<String> compileJvmArgs(CcsProfOptions opts)",
            "public static List<String> compileJvmArgsFor(List<String> frontendArgs)",
            "-Dghcjvm.codegen.prof=true",
        ):
            self.assertIn(token, hook, token)
        pipeline = _read(DRIVER_SRC / "DriverPipeline.java")
        for token in (
            "compileJvmArgs(request, active)",
            "extraJvmArgs",
        ):
            self.assertIn(token, pipeline, token)

    def test_loader_allowlist(self) -> None:
        loader = _read(RTS_SRC / "Loader.java")
        self.assertIn('"ghcjvm/rts/CostCentreStack"', loader)
        self.assertIn('"ghcjvm/rts/CostCentreStack$CostCentre"', loader)

    def test_help_text_names_slice2(self) -> None:
        driver = _read(COMPILER_SRC / "SourceDriver.java")
        self.assertIn("arms per-binding scc codegen", driver)
        self.assertNotIn("scc codegen\n  is a later slice", driver)


class Slice2ZeroOverhead(unittest.TestCase):
    """Negative (-): defaults stay clean; profiling names nothing new off-gate."""

    HOT_FILES = (
        "Thunk.java",
        "ThunkUpdate.java",
        "ThunkClosureSizeOps.java",
        "ThunkPapLayout.java",
    )

    def test_hot_paths_name_no_profiling(self) -> None:
        refs = []
        for name in self.HOT_FILES:
            path = RTS_SRC / name
            if not path.is_file():
                continue
            text = path.read_text(encoding="utf-8")
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled"):
                if token in text:
                    refs.append(f"{name}:{token}")
        pap_refs = []
        for path in sorted(RTS_SRC.glob("Pap*.java")) + sorted(RTS_SRC.glob("*Pap*.java")):
            text = path.read_text(encoding="utf-8")
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled"):
                if token in text:
                    pap_refs.append(f"{path.name}:{token}")
        self.assertEqual(refs + pap_refs, [])

    def test_gate_defaults_off(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        # The gate reads the property at emit time; nothing arms it by
        # default (production arming travels via the backend argv only).
        self.assertIn("Boolean.getBoolean(PROF_ATTRIBUTION_PROPERTY)", codegen)
        hook = _read(DRIVER_SRC / "CcsProfPhaseHook.java")
        self.assertIn("return List.of();", hook)


class Slice2LiveCheck(unittest.TestCase):
    """Live legs: the Java triad plus neighboring checks, in real JVMs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts, cls.rts_test = _classes_dir(
            "rts", "rts-test", "WO_B8_CCS2_CLASSES", "WO_B8_CCS2_TEST_CLASSES")
        cls.compiler, cls.compiler_test = _classes_dir(
            "compiler", "compiler-test",
            "WO_B8_CCS2_COMPILER_CLASSES", "WO_B8_CCS2_COMPILER_TEST_CLASSES")
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> list[str]:
        parts = [self.compiler_test, self.compiler, self.rts, self.rts_test]
        missing = [p for p in parts if p is None]
        if missing or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS+compiler classes "
                "(set WO_B8_CCS2_*_CLASSES=<dir> or build /tmp/wo-b8-ccs2; "
                "static legs above still ran)"
            )
        assert self.compiler_test is not None
        assert self.compiler is not None
        assert self.rts is not None
        assert self.rts_test is not None
        for d, label in (
            (self.compiler, "compiler"),
            (self.rts, "rts"),
            (self.compiler_test, "compiler-test"),
            (self.rts_test, "rts-test"),
        ):
            if not (d / "ghcjvm").is_dir():
                self.skipTest(f"live legs need {label} classes under {d}")
        bcprov = REPO_ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
        cp = [str(self.compiler_test), str(self.compiler), str(self.rts), str(self.rts_test)]
        if bcprov.is_file():
            cp.append(str(bcprov))
        return cp

    def test_ccs_codegen_attribution_check(self) -> None:
        """ghcjvm.compiler.CcsCodegenAttributionCheck covers + / - / regression live."""
        cp = self._require_live()
        proc = _run_java_check(cp, "ghcjvm.compiler.CcsCodegenAttributionCheck")
        self.assertEqual(
            proc.returncode, 0, f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )
        self.assertIn("failures 0", proc.stdout)

    def test_neighboring_checks_stay_green(self) -> None:
        cp = self._require_live()
        for main in (
            "ghcjvm.rts.CcsProfAndXcCheck",
            "ghcjvm.compiler.CcsClearCheck",
            "ghcjvm.compiler.CcsOfCheck",
            "ghcjvm.rts.Wave42DirectForceBudgetCheck",
            "ghcjvm.rts.Wave42PapSaturationFastpathCheck",
            "ghcjvm.rts.Wave42CapabilityInlineBudgetCheck",
            "ghcjvm.rts.Wave42ApplyDirectForceBudgetCheck",
        ):
            with self.subTest(check=main):
                proc = _run_java_check(cp, main)
                self.assertEqual(
                    proc.returncode,
                    0,
                    f"{main} stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
                )


if __name__ == "__main__":
    unittest.main()
