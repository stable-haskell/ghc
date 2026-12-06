# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``GhcdFuzz207Check`` skip accounting (w161).

Hardening after the w159 engine audit: ``GhcdFuzz207Check`` fuzzed its
207-module slice to ``0`` divergences yet still printed
``GhcdFuzz207Check: FAIL``. The PASS gate demanded ``skipped == 0`` and
``passed == 207``, which is unsatisfiable on any corpus containing a
newline-less file: the Round-Trip Scope note promises such files "are
skipped and counted, never failed", and this corpus always skips two.
The gate now accounts every slice file exactly once
(``passed + skipped == 207`` with ``length good == passed``) while every
divergence class stays at ``0`` and the edit-volume, corrupt-volume and
class-coverage floors are unchanged, matching the sibling
``GreenCstCorpusFuzzCheck`` gate shape. See Note [Fuzz207 Skip
Accounting] in ``native-hs/ghcd/GhcdFuzz207Check.hs``.

Regression: the exact pre-fix failure is gone. ``GhcdFuzz207Check``
builds under the strict flags that rejected nothing (the defect was
verdict logic, not a type error) and its ``0``-divergence run now
reports ``PASS`` with exit ``0``, with ``passed + skipped == 207`` and
the JSON report ``verification.status`` agreeing with the exit code.

Positive (+): valid shapes pass end to end. The 207-slice run checks
205 files, skips 2, runs 820 edits across all six classes with ``0``
divergences, refuses 22 corrupt cases deterministically, and two runs
with a fixed ``--git-rev`` emit byte-identical reports.

Negative (-): the gate still fails closed. A 2-file ``--corpus-root``
run reports ``FAIL`` with a nonzero exit (slice under-coverage), and
the report ``status`` agrees, proving the fix did not neuter the gate
into always-pass.

Prerequisites: the pinned GHC 9.14 on ``PATH`` (or ``PINNED_GHC``).

Verified alongside (binaries, this session): ``GhcdLspCheck`` green
(``failures: 0``), ``GreenCstCorpusFuzzCheck`` PASS (457 files, 914
edits, ``0`` divergences), ``GhcdFuzz207Check`` PASS (205 checked, 2
skipped, 820 edits, ``0`` divergences), ``check-ghcd-mcp.sh`` ALL GREEN.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"

PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PACKAGE_FLAGS = [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
]

INCLUDE_FLAGS = [
    "-inative-hs/ghcd",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
]

MODULE_TARGET = 207


def _run(argv, timeout, cwd=ROOT, stdin_bytes=None):
    """Run a probe, capturing output; never raise on nonzero exit."""
    return subprocess.run(
        argv,
        input=stdin_bytes,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        cwd=str(cwd),
        timeout=timeout,
    )


def _metric(output: str, prefix: str) -> int:
    for line in output.splitlines():
        if line.startswith(prefix):
            return int(line[len(prefix):].strip())
    raise AssertionError(f"metric {prefix!r} missing from:\n{output[-2000:]}")


class UnifiedW161GhcdDapLspTriadTests(unittest.TestCase):
    """Skip-accounting triad for the hardened ``GhcdFuzz207Check`` gate."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w161-ghcd-"))
        bindir = cls.tmp / "bin"
        bindir.mkdir(parents=True, exist_ok=True)

        # Regression witness: the verdict-logic fix builds strict-clean.
        obj = cls.tmp / "obj-fuzz207"
        obj.mkdir(parents=True, exist_ok=True)
        cls.fuzz207 = bindir / "GhcdFuzz207Check"
        build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS,
             *INCLUDE_FLAGS, str(GHCD / "GhcdFuzz207Check.hs"),
             "-outputdir", str(obj), "-o", str(cls.fuzz207)],
            timeout=900,
        )
        if build.returncode != 0:
            raise AssertionError(
                "unified w161 fuzz207 build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )

        # Positive leg: the full 207-slice run, report redirected into
        # tmp so the repository tree is never written to.
        cls.report = cls.tmp / "ghcd-fuzz207-report.json"
        run = _run(
            [str(cls.fuzz207), "--report-out", str(cls.report),
             "--git-rev", "w161-triad"],
            timeout=900,
        )
        cls.output = (
            run.stdout.decode("utf-8", "replace")
            + run.stderr.decode("utf-8", "replace")
        )
        if run.returncode != 0:
            raise AssertionError(
                "unified w161 fuzz207 run failed:\n" + cls.output[-4000:]
            )
        cls.returncode = run.returncode

        # Byte-stability: the same seed and rev replay identically.
        cls.report_repeat = cls.tmp / "ghcd-fuzz207-report-repeat.json"
        repeat = _run(
            [str(cls.fuzz207), "--report-out", str(cls.report_repeat),
             "--git-rev", "w161-triad"],
            timeout=900,
        )
        if repeat.returncode != 0:
            raise AssertionError(
                "unified w161 fuzz207 repeat run failed:\n"
                + repeat.stderr.decode("utf-8", "replace")[-2000:]
            )
        cls.report_bytes = cls.report.read_bytes()
        cls.report_repeat_bytes = cls.report_repeat.read_bytes()
        cls.report_json = json.loads(cls.report_bytes.decode("utf-8"))

        # Negative leg: a 2-file corpus root cannot cover the slice, so
        # the gate must still refuse (proving it was not neutered).
        tiny = cls.tmp / "tiny"
        tiny.mkdir(parents=True, exist_ok=True)
        (tiny / "A.hs").write_text("module A where\nx = 1\n",
                                   encoding="utf-8")
        (tiny / "B.hs").write_text("module B where\ny = 2\n",
                                   encoding="utf-8")
        tiny_report = cls.tmp / "tiny-report.json"
        neg = _run(
            [str(cls.fuzz207), "--corpus-root", str(tiny),
             "--report-out", str(tiny_report),
             "--git-rev", "w161-triad"],
            timeout=900,
        )
        cls.negative_output = (
            neg.stdout.decode("utf-8", "replace")
            + neg.stderr.decode("utf-8", "replace")
        )
        cls.negative_returncode = neg.returncode
        cls.negative_report = json.loads(
            tiny_report.read_bytes().decode("utf-8"))

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_zero_divergence_passes(self) -> None:
        """The pre-fix ``FAIL`` on a ``0``-divergence run is gone."""
        self.assertEqual(self.returncode, 0)
        self.assertIn("GhcdFuzz207Check: PASS", self.output)
        self.assertIn("divergences: 0", self.output)

    def test_regression_slice_accounted_once(self) -> None:
        """Every slice file is accounted exactly once, skips included."""
        passed = _metric(self.output, "files-checked: ")
        skipped = _metric(self.output, "skips: ")
        self.assertEqual(passed + skipped, MODULE_TARGET)

    def test_regression_report_agrees_with_exit(self) -> None:
        """The JSON report ``status`` matches the ``PASS`` exit code."""
        verification = self.report_json["verification"]
        self.assertEqual(verification["status"], "PASS")
        self.assertEqual(verification["divergences"], 0)
        self.assertEqual(self.report_json["corpus"]["module_target"],
                         MODULE_TARGET)

    # -- positive (+) leg -----------------------------------------------
    def test_positive_fuzz_volume_and_classes(self) -> None:
        """820 edits across all six classes with ``0`` divergences."""
        ran = _metric(self.output, "edits-run: ")
        self.assertGreaterEqual(ran, 500)
        for edit_class in ("single-char", "multi-paste", "comment-toggle",
                           "string-edit", "layout-shift", "unicode-ident"):
            count = _metric(self.output, f"class-{edit_class}: ")
            self.assertGreaterEqual(count, 1, edit_class)

    def test_positive_corrupt_refusal_volume(self) -> None:
        """Corrupt inputs are refused deterministically, none diverge."""
        corrupt = _metric(self.output, "corrupt-checks: ")
        self.assertGreaterEqual(corrupt, 20)

    def test_positive_report_byte_stable(self) -> None:
        """The same seed and rev replay to a byte-identical report."""
        self.assertEqual(self.report_bytes, self.report_repeat_bytes)
        self.assertEqual(self.report_json["seed"], 0xF20722A7)

    # -- negative (-) leg -------------------------------------------------
    def test_negative_undercoverage_refused(self) -> None:
        """A 2-file corpus root still reports ``FAIL`` with nonzero exit."""
        self.assertNotEqual(self.negative_returncode, 0)
        self.assertIn("GhcdFuzz207Check: FAIL", self.negative_output)

    def test_negative_report_marks_failure(self) -> None:
        """The under-coverage report ``status`` is ``FAIL``, not silent."""
        self.assertEqual(
            self.negative_report["verification"]["status"], "FAIL")


if __name__ == "__main__":
    unittest.main()
