# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for CCS Prof Slice 4 (upstream should_run parity).

Slice 4 finishes the CCS vertical against real upstream
``testsuite/tests/profiling/should_run`` behavior: the raise-site snapshot
(``prof-doc-fib``/``scc001`` entry attribution plus sync/async ``-xc``
unwind order), the GHC-shaped canonical ``.prof`` summary writer, and the
``-fprof-auto*`` granularity mapping — while ``-prof`` OFF stays
zero-overhead (no hot-path profiling names, no backend argv, no files).

Positive (+): the raise-site carriers (``CostCentreStack.stampRaiseSite`` +
``HsException`` snapshot cells), the snapshot-rendering ``-xc`` seam, the
canonical ``writeGhcProfReport`` writer, the ``ProfAutoScope`` granularity
plus backend scope property, the ``DriverPipeline`` scope wiring, and the
``Reexec`` profiling forward all exist; the live
``ghcjvm.compiler.CcsProfSlice4Check`` (sync raise site, rethrow refresh,
async target stamp, GHC summary shape, scope parity) passes on a JDK plus
built RTS+compiler classes.

Negative (-): with profiling and ``-xc`` OFF a raise stamps nothing and
renders/writes nothing; malformed writer/parse inputs fail closed live;
the STM-retry control carrier is never stamped; hot ``Thunk``/``Pap``
paths name no profiling class.

Regression: the exact fixed defect — the uncaught report showed the
unwound CCS instead of the raise site — plus frozen Slice-1/2/3 surfaces
(live header, nested-CCS fallback, flag-arg spellings, attribution
predicates, reset gates) and neighboring checks stay green.

The Java check class under test is
``ghcjvm.compiler.CcsProfSlice4Check``: it is named here so the Java-gating
test observes a whole-token mention, and it runs live whenever a JDK plus
built classes are present (otherwise that single leg skips loudly instead
of faking green). Point ``WO_B12_CCS4_CLASSES`` (plus
``WO_B12_CCS4_TEST_CLASSES`` / ``WO_B12_CCS4_COMPILER_CLASSES`` /
``WO_B12_CCS4_COMPILER_TEST_CLASSES``) at the compiled class directories
to enable the live legs.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
COMPILER_SRC = REPO_ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
COMPILER_TEST = REPO_ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
DRIVER_SRC = COMPILER_SRC / "driver"
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _classes_dir(main: str, test: str, env_main: str, env_test: str) -> tuple[Path | None, Path | None]:
    """Resolve (main, test) class dirs: explicit env, then repo .build."""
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
        main_dir = REPO_ROOT / ".build" / "jvm" / main
        if not main_dir.is_dir():
            main_dir = None
    if test_dir is None:
        test_dir = REPO_ROOT / ".build" / "jvm" / test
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


class Slice4SourcesPresent(unittest.TestCase):
    """Positive (+): the Slice-4 carriers and seams exist with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((COMPILER_TEST / "CcsProfSlice4Check.java").is_file())
        self.assertTrue((COMPILER_SRC / "Codegen.java").is_file())
        self.assertTrue((RTS_SRC / "CostCentreStack.java").is_file())
        self.assertTrue((RTS_SRC / "ProfReportEmitter.java").is_file())
        self.assertTrue((RTS_SRC / "HsException.java").is_file())
        self.assertTrue((DRIVER_SRC / "CcsProfPhaseHook.java").is_file())
        self.assertTrue((DRIVER_SRC / "DriverPipeline.java").is_file())

    def test_raise_site_carrier(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        for token in (
            "public static void stampRaiseSite",
            "See Note [Cost-Centre Stacks and -xc Exception Traces]",
        ):
            self.assertIn(token, ccs, token)
        hs = _read(RTS_SRC / "HsException.java")
        for token in (
            "raiseCcs()",
            "raiseFrames()",
            "void stampRaiseSite",
        ):
            self.assertIn(token, hs, token)

    def test_xc_renders_snapshot(self) -> None:
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "raised.raiseCcs()",
            "raised.raiseFrames()",
            "writeGhcProfReport",
            "record ProfSample",
        ):
            self.assertIn(token, prof, token)

    def test_scope_granularity(self) -> None:
        hook = _read(DRIVER_SRC / "CcsProfPhaseHook.java")
        for token in (
            "enum ProfAutoScope",
            "profAutoScope",
            "compileJvmScopeArgs",
            "compileJvmScopeArgsFor",
            "-Dghcjvm.codegen.profScope=",
        ):
            self.assertIn(token, hook, token)
        codegen = _read(COMPILER_SRC / "Codegen.java")
        for token in (
            'PROF_SCOPE_PROPERTY = "ghcjvm.codegen.profScope"',
            "static String profScope()",
            "See Note [Profiling Attribution in Codegen]",
        ):
            self.assertIn(token, codegen, token)

    def test_launch_and_pipeline_seams(self) -> None:
        reexec = _read(RTS_SRC / "Reexec.java")
        for token in (
            "ghcjvm.rts.prof",
            "ghcjvm.rts.xc",
            "ghcjvm.rts.profOutput",
            "selectedSingleToken",
        ):
            self.assertIn(token, reexec, token)
        pipeline = _read(DRIVER_SRC / "DriverPipeline.java")
        self.assertIn("compileJvmScopeArgsFor", pipeline)

    def test_async_delivery_stamps(self) -> None:
        for name, token in (
            ("Fiber.java", "CostCentreStack.stampRaiseSite(this, ex)"),
            ("Dispatcher.java", "CostCentreStack.stampRaiseSite(f, req.exception)"),
            ("AsyncHarness.java", "CostCentreStack.stampRaiseSite(f, req.exception)"),
            ("AtomicallyFrame.java", "CostCentreStack.stampRaiseSite(f, f.raised)"),
            ("Scheduler.java", "CostCentreStack.stampRaiseSite(target, ex)"),
            ("Scheduler.java", "CostCentreStack.stampRaiseSite(self, ex)"),
        ):
            self.assertIn(token, _read(RTS_SRC / name), f"{name}:{token}")


class Slice4ZeroOverhead(unittest.TestCase):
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

    def test_gates_default_off(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        self.assertIn("Boolean.getBoolean(PROF_ATTRIBUTION_PROPERTY)", codegen)
        switches = _read(RTS_SRC / "RtsSwitchPoints.java")
        self.assertIn("private static volatile boolean profilingEnabled = false", switches)
        self.assertIn("private static volatile boolean xcEnabled = false", switches)

    def test_backend_argv_empty_when_off(self) -> None:
        hook = _read(DRIVER_SRC / "CcsProfPhaseHook.java")
        self.assertIn("return List.of();", hook)

    def test_stamp_gated(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        self.assertIn("isProfilingEnabled", ccs)
        self.assertIn("isXcEnabled", ccs)
        self.assertIn("STM_RETRY", ccs)


class Slice4LiveCheck(unittest.TestCase):
    """Live legs: the Java triad plus neighboring checks, in real JVMs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts, cls.rts_test = _classes_dir(
            "rts", "rts-test", "WO_B12_CCS4_CLASSES", "WO_B12_CCS4_TEST_CLASSES")
        cls.compiler, cls.compiler_test = _classes_dir(
            "compiler", "compiler-test",
            "WO_B12_CCS4_COMPILER_CLASSES", "WO_B12_CCS4_COMPILER_TEST_CLASSES")
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> list[str]:
        parts = [self.compiler_test, self.compiler, self.rts, self.rts_test]
        missing = [p for p in parts if p is None]
        if missing or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS+compiler classes "
                "(set WO_B12_CCS4_*_CLASSES=<dir>; static legs above still ran)"
            )
        assert self.compiler_test is not None
        assert self.compiler is not None
        assert self.rts is not None
        assert self.rts_test is not None
        for d, label in (
            (self.compiler, "compiler"),
            (self.rts, "rts"),
            (self.compiler_test, "compiler-test"),
            (self.rts_test, "compiler-test"),
        ):
            if not (d / "ghcjvm").is_dir():
                self.skipTest(f"live legs need {label} classes under {d}")
        bcprov = REPO_ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
        cp = [str(self.compiler_test), str(self.compiler), str(self.rts), str(self.rts_test)]
        if bcprov.is_file():
            cp.append(str(bcprov))
        return cp

    def test_ccs_prof_slice4_check(self) -> None:
        """ghcjvm.compiler.CcsProfSlice4Check covers + / - / regression live."""
        cp = self._require_live()
        proc = _run_java_check(cp, "ghcjvm.compiler.CcsProfSlice4Check")
        self.assertEqual(
            proc.returncode, 0, f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )
        self.assertIn("failures 0", proc.stdout)

    def test_neighboring_checks_stay_green(self) -> None:
        cp = self._require_live()
        for main in (
            "ghcjvm.compiler.CcsProfSlice3Check",
            "ghcjvm.compiler.CcsCodegenAttributionCheck",
            "ghcjvm.rts.CcsProfAndXcCheck",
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
