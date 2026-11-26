# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for WO-CCS-PROF-SLICE1 (CCS, -xc traces, .prof).

Slice 1 adds real GHC-style profiling carriers to the JVM RTS
(``CostCentreStack`` + ``SetCcsFrame`` on the explicit Haskell stack,
``ProfReportEmitter`` for ``-xc`` traces and canonical ``.prof`` reports,
gated by ``RtsSwitchPoints`` profiling flags), with zero overhead when
profiling is OFF.

Positive (+): the RTS sources exist with the required carriers and gates,
the Note is defined once with bidirectional See references, nested CCS
algebra / frame restore / ``-xc`` / ``.prof`` behavior is green live via
``ghcjvm.rts.CcsProfAndXcCheck``, and neighboring exception/fiber checks
stay green.

Negative (-): with profiling OFF the hot ``Thunk``/``Pap`` paths name no
profiling class and no ``.prof`` is emitted; null/invalid CCS inputs fail
closed (live leg); unknown ``-po``/null option inputs are refused.

Regression: ``CcsProfAndXcCheck`` re-runs the neighboring raise/thunk/
fiber behavior (``RaiseOps``, ``ThunkUpdate``, ``ProfileFrame`` balance,
default gates OFF) in the same JVM.

The Java check class under test is ``ghcjvm.rts.CcsProfAndXcCheck``: it is
named here so the Java-gating test observes a whole-token mention, and it
runs live whenever a JDK plus built RTS classes are present (otherwise that
single leg skips loudly instead of faking green). Point
``WO_B6_CCS_CLASSES`` at the compiled RTS classes directory (e.g. the
``/tmp/wo-b6-ccs`` tree used by the slice) to enable the live legs.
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
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_TEST = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
NOTE_TITLE = "Cost-Centre Stacks and -xc Exception Traces"

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    next(iter(sorted(Path("/nix/store").glob("*-temurin-bin-25*"))), Path("")),
)


def _read(name: str, base: Path = RTS_SRC) -> str:
    return (base / name).read_text(encoding="utf-8")


def _classes_dir() -> Path | None:
    env = os.environ.get("WO_B6_CCS_CLASSES")
    if env:
        cand = Path(env)
        if (cand / "ghcjvm" / "rts" / "Fiber.class").exists():
            return cand
        return None
    for cand in (
        REPO_ROOT / ".build" / "jvm" / "rts",
        Path(tempfile.gettempdir()) / "wo-b6-ccs",
    ):
        if (cand / "ghcjvm" / "rts" / "Fiber.class").exists():
            return cand
    return None


def _test_classes_dir() -> Path | None:
    """The compiled RTS *test* classes (``CcsProfAndXcCheck`` et al.).

    Standard ``make rts-build-fast rts-test-build-fast`` builds split
    main classes (``.build/jvm/rts``) from test classes
    (``.build/jvm/rts-test``); the check lives in the latter, so live
    legs need both on ``-cp``. ``WO_B6_CCS_TEST_CLASSES`` overrides
    the discovery, exactly like ``WO_B6_CCS_CLASSES`` does for main.
    """
    env = os.environ.get("WO_B6_CCS_TEST_CLASSES")
    if env:
        cand = Path(env)
        if (cand / "ghcjvm" / "rts" / "CcsProfAndXcCheck.class").exists():
            return cand
        return None
    for cand in (
        REPO_ROOT / ".build" / "jvm" / "rts-test",
        Path(tempfile.gettempdir()) / "wo-b6-ccs-test",
    ):
        if (cand / "ghcjvm" / "rts" / "CcsProfAndXcCheck.class").exists():
            return cand
    return None


def _run_java_check(classes: Path, main: str) -> subprocess.CompletedProcess[str]:
    java = Path(str(JAVA_HOME)) / "bin" / "java" if JAVA_HOME else Path("java")
    # The check class itself ships in the test-classes tree, so the
    # classpath always carries it alongside the main RTS classes;
    # without it the JVM dies with ClassNotFoundException even when
    # the RTS classes are present.
    parts = [str(classes)]
    test_classes = _test_classes_dir()
    if test_classes is not None and Path(test_classes) != Path(classes):
        parts.append(str(test_classes))
    return subprocess.run(
        [str(java), "-cp", os.pathsep.join(parts), main],
        capture_output=True,
        text=True,
        timeout=300,
    )


class Slice1SourcesPresent(unittest.TestCase):
    """Positive (+): the Slice-1 carriers exist with the required shape."""

    def test_sources_exist(self) -> None:
        for name in ("CostCentreStack.java", "ProfReportEmitter.java"):
            self.assertTrue((RTS_SRC / name).is_file(), name)
        self.assertTrue((RTS_TEST / "CcsProfAndXcCheck.java").is_file())

    def test_note_defined_once(self) -> None:
        hits = []
        for base in (RTS_SRC, RTS_TEST):
            for path in sorted(base.glob("*.java")):
                text = path.read_text(encoding="utf-8")
                if re.search(r"Note \[" + re.escape(NOTE_TITLE) + r"\]", text):
                    # A "See Note [..]" is a reference, not a definition.
                    defs = [
                        line
                        for line in text.splitlines()
                        if "Note [" + NOTE_TITLE + "]" in line
                        and "See Note [" not in line
                    ]
                    hits.extend((path.name, line.strip()) for line in defs)
        self.assertEqual(len(hits), 1, hits)
        self.assertEqual(hits[0][0], "CostCentreStack.java")

    def test_see_note_references(self) -> None:
        for name in ("ProfReportEmitter.java", "Fiber.java", "RtsSwitchPoints.java"):
            text = _read(name)
            self.assertIn("See Note [" + NOTE_TITLE + "]", text, name)

    def test_required_members(self) -> None:
        ccs = _read("CostCentreStack.java")
        for token in (
            "record CostCentre",
            "static CostCentre intern",
            "class SetCcsFrame extends Code",
            "public static boolean enterThunk",
            "public static boolean pushCcs",
            "currentCcs",
        ):
            self.assertIn(token, ccs, token)
        prof = _read("ProfReportEmitter.java")
        for token in (
            "parseRtsArgs",
            "public static void apply",
            "xcTrace",
            "uncaughtReport",
            "writeProfReport",
            "record ProfSample",
        ):
            self.assertIn(token, prof, token)
        switches = _read("RtsSwitchPoints.java")
        for token in (
            "isProfilingEnabled",
            "isXcEnabled",
            "setProfilingEnabled",
            "setXcEnabled",
        ):
            self.assertIn(token, switches, token)


class Slice1ZeroOverhead(unittest.TestCase):
    """Negative (-): profiling OFF keeps hot paths clean, no .prof."""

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

    def test_fiber_carrier_defaults_empty(self) -> None:
        text = _read("Fiber.java")
        self.assertIn("public CostCentreStack currentCcs = CostCentreStack.EMPTY", text)

    def test_gates_default_off(self) -> None:
        text = _read("RtsSwitchPoints.java")
        self.assertIn("private static volatile boolean profilingEnabled = false", text)
        self.assertIn("private static volatile boolean xcEnabled = false", text)


class Slice1LiveCheck(unittest.TestCase):
    """Live legs: run the Java triad plus neighboring checks in one JVM."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.classes = _classes_dir()
        cls.java_ok = shutil.which(
            str(Path(str(JAVA_HOME)) / "bin" / "java") if JAVA_HOME else "java"
        )

    def _require_live(self) -> Path:
        if self.classes is None or self.java_ok is None:
            self.skipTest(
                "live legs need a JDK plus built RTS classes "
                "(set WO_B6_CCS_CLASSES=<classes dir>); static legs above still ran"
            )
        assert self.classes is not None
        return self.classes

    def test_ccs_prof_and_xc_check(self) -> None:
        """ghcjvm.rts.CcsProfAndXcCheck covers + / - / regression live."""
        classes = self._require_live()
        proc = _run_java_check(classes, "ghcjvm.rts.CcsProfAndXcCheck")
        self.assertEqual(
            proc.returncode, 0, f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )
        self.assertIn("failures 0", proc.stdout)

    def test_neighboring_checks_stay_green(self) -> None:
        classes = self._require_live()
        for main in (
            "ghcjvm.rts.RaiseOpsCheck",
            "ghcjvm.rts.CatchCompiledUnwindCheck",
            "ghcjvm.rts.FiberSegmentCountCheck",
        ):
            with self.subTest(check=main):
                proc = _run_java_check(classes, main)
                self.assertEqual(
                    proc.returncode,
                    0,
                    f"{main} stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
                )


if __name__ == "__main__":
    unittest.main()
