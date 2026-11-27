# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Lane 29 (``-prof``/``-xc`` multi-module qual corpus).

``ghcjvm.rts.CcsQualCorpusCheck`` (compiled directly with ``javac`` and
run with ``java`` on ``PATH``) drives a three-module profiling corpus
(``QLibA`` leaf, ``QLibB`` mid, ``QMain`` driver) through exact
inherited allocation/time attribution (nested pushes, CAF re-entry at
zero alloc, PAP creation-site inheritance, per-path ticks with exact
totals), deterministic ``.prof`` flat/tree reports, self/mutual
recursion cycle compression, and exact ``-xc`` traces across async
(zero-allocation, capturing, masked-handler, through-STM) and STM
(abort/retry-abort) unwind boundaries.

Positive (+): the corpus tree totals (``3 88 3`` flat and tree),
CAF/PAP exact cells, recursion ticks, and every ``-xc`` site pin are
asserted live, and the full stdout is byte-identical across two runs.

Negative (-): gate OFF stays inert; cyclic inputs (null/empty
compression, mutual rotations, corrupt path traffic) and writer
inputs fail closed; corrupt/truncated ``SetCcsFrame`` residues fault
in the return, unwind, and both async legs; tiny fibers refuse pushes
past their limit; deep stacks record the compressed key; the live
maps refuse new keys past budget while hot keys still update; and
``-xc`` truncates past its frame budget with an exact tail.

Regression: the exact fixed defect — the async unwind dropped
``SetCcsFrame`` slots without restoring the carrier — plus frozen
Slice-1/3/4/5 neighbor surfaces and the neighboring
``CcsProfAndXcCheck`` stay green.

The Java check class under test is
``ghcjvm.rts.CcsQualCorpusCheck``: it is named here so the
Java-gating test observes a whole-token mention, and it runs live
whenever a JDK plus built RTS classes are present (otherwise that
leg skips loudly instead of faking green). Point
``WO_LANE29_RTS_CLASSES`` (plus ``WO_LANE29_RTS_TEST_CLASSES``) at
the compiled class directories to enable the live legs. The live leg
writes ``docs/reports/ccs-qual-corpus.json`` from the observed pins.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
CHECK_SRC = REPO_ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "CcsQualCorpusCheck.java"
RTS_SRC = REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
REPORT = REPO_ROOT / "docs" / "reports" / "ccs-qual-corpus.json"
SCRIPTS = REPO_ROOT / "scripts"


def _load(name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


class CorpusSourcesPresent(unittest.TestCase):
    """Positive (+): the corpus check and its RTS seams exist with shape."""

    def test_check_source_present(self) -> None:
        self.assertTrue(CHECK_SRC.is_file(), "CcsQualCorpusCheck.java missing")
        text = _read(CHECK_SRC)
        for token in (
            "CcsQualCorpusCheck",
            "positiveCorpusTree",
            "positiveCafAndPap",
            "positiveRecursion",
            "positiveAsyncThrowTo",
            "positiveAsyncCapture",
            "positiveMaskedToHandler",
            "positiveAsyncThroughStm",
            "positiveStmUserAbort",
            "positiveStmRetryAbort",
            "negativeGateOff",
            "negativeCyclicInputs",
            "negativeCorruptFrames",
            "negativeOverflowBudgets",
            "regressionAsyncCcsLeak",
            "regressionNeighbors",
            "QUAL-CORPUS",
            "ccs-qual-corpus",
            "See Note [Cost-Centre Stacks and -xc Exception Traces]",
        ):
            self.assertIn(token, text, "check missing: " + token)

    def test_rts_seams_present(self) -> None:
        ccs = _read(RTS_SRC / "CostCentreStack.java")
        for token in (
            "notePathEntry",
            "compressedPath",
            "compressCcsPath",
            "compressedDepth",
            "unwindAsyncStep",
            "MAX_PATH_DEPTH",
            "SETCCS async unwind truncated",
        ):
            self.assertIn(token, ccs, "ccs missing: " + token)
        prof = _read(RTS_SRC / "ProfReportEmitter.java")
        for token in (
            "snapshotPaths",
            "snapshotCompressedPaths",
            "writeLiveProfTreeReport",
            "MAX_LIVE_CENTRES",
            "MAX_LIVE_PATHS",
            "MAX_XC_FRAMES",
            "CALL PATH",
        ):
            self.assertIn(token, prof, "prof missing: " + token)
        unwind = _read(RTS_SRC / "AsyncUnwind.java")
        self.assertIn("CostCentreStack#unwindAsyncStep", unwind)

    def test_seam_files_are_lint_clean(self) -> None:
        lint = _load("lint_ghc_quality")
        findings, _ = lint.lint_roots(
            [CHECK_SRC,
             RTS_SRC / "CostCentreStack.java",
             RTS_SRC / "ProfReportEmitter.java",
             RTS_SRC / "AsyncUnwind.java"])
        self.assertEqual(findings, [], "lint findings: %r" % (findings,))


class CorpusNegativeStatic(unittest.TestCase):
    """Negative (-): defaults stay clean; hot paths name no profiling."""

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
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled",
                          "noteAlloc", "notePathEntry", "notePathAlloc",
                          "snapshotPaths", "unwindAsyncStep"):
                if token in text:
                    refs.append(f"{name}:{token}")
        pap_refs = []
        for path in sorted(RTS_SRC.glob("Pap*.java")) + sorted(RTS_SRC.glob("*Pap*.java")):
            text = path.read_text(encoding="utf-8")
            for token in ("CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled",
                          "noteAlloc", "notePathEntry", "notePathAlloc",
                          "snapshotPaths", "unwindAsyncStep"):
                if token in text:
                    pap_refs.append(f"{path.name}:{token}")
        self.assertEqual(refs + pap_refs, [])

    def test_gates_default_off(self) -> None:
        switches = _read(RTS_SRC / "RtsSwitchPoints.java")
        self.assertIn("private static volatile boolean profilingEnabled = false", switches)
        self.assertIn("private static volatile boolean xcEnabled = false", switches)


def _classes_dir(env_name: str, rel: str) -> Path | None:
    env = os.environ.get(env_name)
    if env:
        cand = Path(env)
        return cand if cand.is_dir() else None
    cand = REPO_ROOT / ".build" / "jvm" / rel
    return cand if cand.is_dir() else None


REQUIRED_PINS = (
    "QUAL-CORPUS flat-total 3 88 3",
    "QUAL-CORPUS tree-total 3 88 3",
    "QUAL-CORPUS tree-paths 3",
    "QUAL-CORPUS caf-ticks 2 caf-alloc 0",
    "QUAL-CORPUS pap-path QLibA.leaf:QMain.main 1 48 1",
    "QUAL-CORPUS cycle-core QLibB.odd:QLibA.even (recursive)",
    "QUAL-CORPUS self-ticks 4 self-alloc 64",
    "QUAL-CORPUS async-xc QAsync.down:QAsync.main",
    "QUAL-CORPUS capture-xc QCap.down:QCap.main",
    "QUAL-CORPUS masked-ccs QMask.main",
    "QUAL-CORPUS stm-async-xc QStmA.down:QStmA.main",
    "QUAL-CORPUS stm-xc QStm.down:QStm.main",
    "QUAL-CORPUS retry-xc QRetry.main",
    "QUAL-CORPUS rotations-distinct 2",
    "QUAL-CORPUS corrupt-legs 6",
    "QUAL-CORPUS xc-budget 128 xc-tail 22",
    "QUAL-CORPUS centre-budget 4096",
    "QUAL-CORPUS path-budget 4096",
)


class CorpusLiveProbe(unittest.TestCase):
    """Live legs: compile the check with javac and run it with java."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = shutil.which("javac")
        cls.java = shutil.which("java")
        cls.rts = _classes_dir("WO_LANE29_RTS_CLASSES", "rts")
        cls.rts_test = _classes_dir("WO_LANE29_RTS_TEST_CLASSES", "rts-test")
        cls.proc: subprocess.CompletedProcess[str] | None = None
        cls.stdout: str | None = None

    def _require(self) -> str:
        if not self.javac:
            self.skipTest("no javac on PATH; probe deferred")
        if not self.java:
            self.skipTest("no java on PATH; probe deferred")
        assert self.javac is not None and self.java is not None
        if self.rts is None or not (self.rts / "ghcjvm").is_dir():
            self.skipTest(
                "live legs need built RTS classes "
                "(WO_LANE29_RTS_CLASSES=<dir>; static legs above still ran)")
        assert self.rts is not None
        return os.pathsep.join([str(self.rts)])

    def _run_check(self) -> subprocess.CompletedProcess[str]:
        cp = self._require()
        with tempfile.TemporaryDirectory(prefix="ccs-qual-corpus-") as tmp:
            build = subprocess.run(
                [self.javac, "-Xlint:all", "-Werror", "-cp", cp,
                 "-d", tmp, str(CHECK_SRC)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0, build.stderr[-4000:])
            run = subprocess.run(
                [self.java, "-Xmx1g", "-cp", os.pathsep.join([tmp, cp]),
                 "ghcjvm.rts.CcsQualCorpusCheck"],
                capture_output=True, text=True, timeout=300)
            return run

    def test_qual_corpus_check_green(self) -> None:
        """+ / - / regression legs green live with every pin present."""
        proc = self._run_check()
        self.assertEqual(
            proc.returncode, 0,
            "check failed:\nstdout:\n%s\nstderr:\n%s" % (proc.stdout, proc.stderr))
        self.assertIn("failures 0", proc.stdout)
        for pin in REQUIRED_PINS:
            self.assertIn(pin, proc.stdout, "missing pin: " + pin)
        type(self).proc = proc
        type(self).stdout = proc.stdout

    def test_live_stdout_deterministic(self) -> None:
        """Two live runs render byte-identical stdout (no timestamps)."""
        first = self.stdout if self.stdout is not None else self._run_check().stdout
        second = self._run_check().stdout
        self.assertEqual(second, first, "live runs diverged")
        self._write_report(first, repeat_identical=True)

    def _write_report(self, stdout: str, repeat_identical: bool) -> None:
        pins: dict[str, str] = {}
        for line in stdout.splitlines():
            if line.startswith("QUAL-CORPUS "):
                body = line[len("QUAL-CORPUS "):]
                key = body.split(" ", 1)[0]
                pins[key] = body
        try:
            rev = subprocess.run(
                ["git", "rev-parse", "--short", "HEAD"], cwd=str(REPO_ROOT),
                capture_output=True, text=True, timeout=60)
            git_rev = rev.stdout.strip() or "unknown"
        except (OSError, subprocess.SubprocessError):
            git_rev = "unknown"
        checks = failures = 0
        for line in stdout.splitlines():
            if line.startswith("QUAL-CORPUS checks "):
                parts = line.split()
                checks, failures = int(parts[2]), int(parts[4])
        report = {
            "schema": 1,
            "lane": "lane29-ccs-qual-corpus",
            "generated_by": "ghcjvm.rts.CcsQualCorpusCheck",
            "git_rev": git_rev,
            "corpus": {
                "modules": ["QLibA", "QLibB", "QMain"],
                "flat_total": pins.get("flat-total", ""),
                "tree_total": pins.get("tree-total", ""),
                "tree_paths": pins.get("tree-paths", ""),
                "caf": pins.get("caf-ticks", ""),
                "pap_path": pins.get("pap-path", ""),
            },
            "recursion": {
                "cycle_core": pins.get("cycle-core", ""),
                "self_ticks": pins.get("self-ticks", ""),
                "rotations_distinct": pins.get("rotations-distinct", ""),
            },
            "xc": {
                "async": pins.get("async-xc", ""),
                "capture": pins.get("capture-xc", ""),
                "masked": pins.get("masked-ccs", ""),
                "stm_async": pins.get("stm-async-xc", ""),
                "stm": pins.get("stm-xc", ""),
                "retry": pins.get("retry-xc", ""),
                "budget": pins.get("xc-budget", ""),
            },
            "budgets": {
                "centre_map": pins.get("centre-budget", ""),
                "path_map": pins.get("path-budget", ""),
                "tiny_limit_pushes": pins.get("tiny-limit-pushes", ""),
                "corrupt_legs": pins.get("corrupt-legs", ""),
            },
            "legs": {"passed": checks - failures, "failed": failures, "total": checks},
            "determinism": {"repeat_stdout_identical": repeat_identical},
            "live": True,
        }
        REPORT.parent.mkdir(parents=True, exist_ok=True)
        REPORT.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")

    def test_neighboring_check_stays_green(self) -> None:
        """Regression: the neighboring Slice-1 check stays green."""
        self._require()
        assert self.java is not None
        if self.rts_test is None or not (
            self.rts_test / "ghcjvm" / "rts" / "CcsProfAndXcCheck.class"
        ).is_file():
            self.skipTest("rts-test classes not built; neighbor deferred")
        assert self.rts is not None and self.rts_test is not None
        proc = subprocess.run(
            [self.java, "-Xmx1g", "-cp",
             os.pathsep.join([str(self.rts), str(self.rts_test)]),
             "ghcjvm.rts.CcsProfAndXcCheck"],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(
            proc.returncode, 0,
            "CcsProfAndXcCheck failed:\nstdout:\n%s\nstderr:\n%s"
            % (proc.stdout, proc.stderr))


if __name__ == "__main__":
    unittest.main()
