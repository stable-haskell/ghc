# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for CCS Prof Slice 5 (per-CC allocation bytes + top-first .prof).

Slice 5 turns the live ``.prof`` numbers into genuine per-cost-centre
allocation estimates: compiler-emitted ``CostCentreStack.noteAlloc`` calls
(batched per basic block behind the compile-time
``ghcjvm.codegen.prof`` gate, so ``-prof`` OFF emits zero extra
instructions) attribute constructor bytes to the flushing caller's current
head centre, the live report sorts top cost-centres first (ticks desc,
then alloc desc), and every top-level entry push satisfies
``-fprof-auto-top`` by construction.

Positive (+): the allocation seams (``CostCentreStack.noteAlloc`` +
``ProfReportEmitter.noteAlloc``, bytes-only with no tick/entry), the
top-first live writer, the batched Codegen attribution
(``pendingProfAllocBytes`` / ``profAllocOrAccumulate`` / ``flushProfAlloc``
behind ``PROF_ATTRIBUTION_PROPERTY``), the ``MT_NOTE_ALLOC`` descriptor,
and the live ``ghcjvm.compiler.CcsProfSlice5Check`` (alloc attribution,
sorted report with genuine totals, TOP entry parity, estimate basis,
gate-off silence, defect regressions, frozen neighbors) all exist and
pass on a JDK plus built RTS+compiler classes.

Negative (-): with profiling OFF nothing records and nothing is written;
null/empty/negative inputs fail closed live; malformed writer inputs fail
closed; hot ``Thunk``/``Pap`` paths name no profiling class; the
compile-time gate defaults OFF.

Regression: the exact fixed defects — allocation bytes were invisible
(entry-only attribution left ``TOTAL alloc`` at CCS node bytes) and the
live report sorted alphabetically (``(module, centre)``) so the heaviest
centres did not head the report — plus frozen Slice-1/2/3/4 surfaces
(live totals invariant, GHC writer shape, raise-site snapshot, scope
parsing, emission predicates) and neighboring checks stay green.

The Java check class under test is
``ghcjvm.compiler.CcsProfSlice5Check``: it is named here so the Java-gating
test observes a whole-token mention, and it runs live whenever a JDK plus
built classes are present (otherwise that single leg skips loudly instead
of faking green). Point ``WO_B12_CCS5_CLASSES`` (plus
``WO_B12_CCS5_TEST_CLASSES`` / ``WO_B12_CCS5_COMPILER_CLASSES`` /
``WO_B12_CCS5_COMPILER_TEST_CLASSES``) at the compiled class directories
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


class Slice5SourcesPresent(unittest.TestCase):
    """Positive (+): the Slice-5 carriers and seams exist with the required shape."""

    def test_sources_exist(self) -> None:
        self.assertTrue((COMPILER_TEST / "CcsProfSlice5Check.java").is_file())
        self.assertTrue((COMPILER_SRC / "Codegen.java").is_file())
        self.assertTrue((RTS_SRC / "CostCentreStack.java").is_file())
        self.assertTrue((RTS_SRC / "ProfReportEmitter.java").is_file())
        self.assertTrue((DRIVER_SRC / "CcsProfPhaseHook.java").is_file())

    def test_alloc_seam(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        for token in (
            "public static boolean noteAlloc",
            "Slice-5 allocation-site attribution",
        ):
            self.assertIn(token, ccs, token)
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "public static void noteAlloc",
            "Slice-5 allocation-site attribution",
        ):
            self.assertIn(token, prof, token)

    def test_live_report_sorted(self) -> None:
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "Slice 5, deterministic, entry-sampled, top-first",
            "comparingLong(ProfSample::ticks).reversed()",
            "comparingLong(ProfSample::allocBytes).reversed()",
        ):
            self.assertIn(token, prof, token)

    def test_codegen_batched_attribution(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        for token in (
            "MT_NOTE_ALLOC",
            "pendingProfAllocBytes",
            "m.pendingProfAllocBytes += bytes;",
            "static void flushProfAlloc",
            '"noteAlloc"',
            "Slice 5 attributes per-CC allocation bytes from constructor sites",
            "See Note [Profiling Attribution in Codegen]",
        ):
            self.assertIn(token, codegen, token)

    def test_gate_still_compile_time(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        self.assertIn("Boolean.getBoolean(PROF_ATTRIBUTION_PROPERTY)", codegen)
        self.assertIn('PROF_ATTRIBUTION_PROPERTY = "ghcjvm.codegen.prof"', codegen)


class Slice5ZeroOverhead(unittest.TestCase):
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
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled", "noteAlloc"):
                if token in text:
                    refs.append(f"{name}:{token}")
        pap_refs = []
        for path in sorted(RTS_SRC.glob("Pap*.java")) + sorted(RTS_SRC.glob("*Pap*.java")):
            text = path.read_text(encoding="utf-8")
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled", "noteAlloc"):
                if token in text:
                    pap_refs.append(f"{path.name}:{token}")
        self.assertEqual(refs + pap_refs, [])

    def test_gates_default_off(self) -> None:
        switches = _read(RTS_SRC / "RtsSwitchPoints.java")
        self.assertIn("private static volatile boolean profilingEnabled = false", switches)
        self.assertIn("private static volatile boolean xcEnabled = false", switches)

    def test_flush_gated(self) -> None:
        codegen = _read(COMPILER_SRC / "Codegen.java")
        self.assertIn("total != 0 && profilingAttribution()", codegen)
        self.assertIn("if (profilingAttribution()) {\n      m.pendingProfAllocBytes += bytes;", codegen)

    def test_note_alloc_gated(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        self.assertIn("isProfilingEnabled", ccs)
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        self.assertIn("bytes <= 0", prof)


class Slice5LiveCheck(unittest.TestCase):
    """Live legs: the Java triad plus neighboring checks, in real JVMs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rts, cls.rts_test = _classes_dir(
            "rts", "rts-test", "WO_B12_CCS5_CLASSES", "WO_B12_CCS5_TEST_CLASSES")
        cls.compiler, cls.compiler_test = _classes_dir(
            "compiler", "compiler-test",
            "WO_B12_CCS5_COMPILER_CLASSES", "WO_B12_CCS5_COMPILER_TEST_CLASSES")
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> list[str]:
        parts = [self.compiler_test, self.compiler, self.rts, self.rts_test]
        missing = [p for p in parts if p is None]
        if missing or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS+compiler classes "
                "(set WO_B12_CCS5_*_CLASSES=<dir>; static legs above still ran)"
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

    def test_ccs_prof_slice5_check(self) -> None:
        """ghcjvm.compiler.CcsProfSlice5Check covers + / - / regression live."""
        cp = self._require_live()
        proc = _run_java_check(cp, "ghcjvm.compiler.CcsProfSlice5Check")
        self.assertEqual(
            proc.returncode, 0, f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )
        self.assertIn("failures 0", proc.stdout)

    def test_neighboring_checks_stay_green(self) -> None:
        cp = self._require_live()
        for main in (
            "ghcjvm.compiler.CcsProfSlice4Check",
            "ghcjvm.compiler.CcsProfSlice3Check",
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
