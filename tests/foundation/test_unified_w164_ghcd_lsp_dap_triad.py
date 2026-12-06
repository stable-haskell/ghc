# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the ``PerfGhcdLspMcpB3Check`` GC-noise fix (w164).

Hardening after the w164 GHCD LSP/DAP parity audit: ``PerfGhcdLspMcpB3Check``
failed its ``green-chunk-scale`` leg (``failures: 2``) on a 4.4x measured
ratio against the 3.5x bound, yet the code under test scales linearly. An
isolated ``chunkModule`` 600/1200 probe scales 1.7x-1.8x, and the same check
binary passes under ``+RTS -N1`` or ``+RTS -N2 -A16m``: a parallel GC landing
inside the single N=1200 sample inflated it. The harness now settles each
sample with ``performGC`` and reports the best of three, with the 3.5x bound
byte-identical (See Note [B3 scaling robustness] in
``native-hs/ghcd/PerfGhcdLspMcpB3Check.hs``).

Regression: the exact pre-fix failure is gone. ``PerfGhcdLspMcpB3Check``
builds under the strict flags and its default ``+RTS -N2`` run reports
``failures: 0`` with exit ``0`` and no ``[FAIL]`` line.

Positive (+): all 17 legs report ``[PASS]`` (no leg skipped or deleted) and
a second consecutive default-RTS run is green too, proving the flake -- not
just one lucky sample -- is gone.

Negative (-): the gate still fails closed. The 3.5x bound expression and the
``scaling ratio exceeded`` refusal path are asserted present in the built
source alongside the fix Note, and the leg count is still 17, proving the
fix did not neuter the gate into pass-by-deletion or bound relaxation.

Prerequisites: the pinned GHC 9.14 on ``PATH`` (or ``PINNED_GHC``).

Verified alongside (binaries, this session): ``GhcdLspCheck`` green
(``failures: 0``), ``GhcdDapCheck`` green (108 checks), ``DapRuntimeGateCheck``
PASS (51 checks), ``GreenCstCorpusFuzzCheck`` PASS (531 files, 0
divergences), ``GhcdFuzz207Check`` PASS (205 checked, 2 skipped, 820 edits,
0 divergences), ``check-ghcd-mcp.sh`` ALL GREEN.
"""

from __future__ import annotations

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
    "-package", "time",
    "-package", "bytestring",
    "-package", "unix",
    "-package", "ghc",
    "-package", "ghc-boot",
]

INCLUDE_FLAGS = [
    "-inative-hs/ghcd",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
]

EXPECTED_LEGS = [
    "json-render-exact",
    "json-roundtrip-500",
    "json-refuses-malformed",
    "json-wide-scale",
    "jsonl-exact",
    "diag-validate",
    "jsonl-scale",
    "green-commute",
    "green-scale",
    "checker-scale",
    "lsp-refresh",
    "dap-filters",
    "dap-filter-scale",
    "dap-binders",
    "dap-hotswap",
    "core-sigvars",
    "sidecar-dedup",
]


def _run(argv, timeout, cwd=ROOT):
    """Run a probe, capturing output; never raise on nonzero exit."""
    return subprocess.run(
        argv,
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


class UnifiedW164GhcdLspDapTriadTests(unittest.TestCase):
    """Best-of-three GC-settled timing triad for the B3 perf gate."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w164-ghcd-"))
        bindir = cls.tmp / "bin"
        bindir.mkdir(parents=True, exist_ok=True)

        # Regression witness: the harness fix builds strict-clean.
        obj = cls.tmp / "obj-perf"
        obj.mkdir(parents=True, exist_ok=True)
        cls.perf = bindir / "PerfGhcdLspMcpB3Check"
        build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS,
             *INCLUDE_FLAGS, str(GHCD / "PerfGhcdLspMcpB3Check.hs"),
             "-outputdir", str(obj), "-o", str(cls.perf)],
            timeout=900,
        )
        if build.returncode != 0:
            raise AssertionError(
                "unified w164 perf build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )

        # Positive legs: two consecutive default-RTS runs must both be
        # green, proving the flake is gone rather than one lucky sample.
        cls.outputs = []
        cls.returncodes = []
        for _ in range(2):
            run = _run(
                [str(cls.perf), "+RTS", "-N2", "-RTS"],
                timeout=900,
            )
            output = (
                run.stdout.decode("utf-8", "replace")
                + run.stderr.decode("utf-8", "replace")
            )
            cls.outputs.append(output)
            cls.returncodes.append(run.returncode)
        cls.output = cls.outputs[0]
        cls.returncode = cls.returncodes[0]
        if cls.returncode != 0:
            raise AssertionError(
                "unified w164 perf run failed:\n" + cls.output[-4000:]
            )

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_no_failures_default_rts(self) -> None:
        """The pre-fix ``green-chunk-scale`` FAIL is gone on ``-N2``."""
        self.assertEqual(self.returncode, 0)
        self.assertIn("PerfGhcdLspMcpB3Check: failures: 0", self.output)
        self.assertNotIn("[FAIL]", self.output)
        self.assertEqual(_metric(self.output, "PerfGhcdLspMcpB3Check: failures:"), 0)

    # -- positive legs --------------------------------------------------
    def test_positive_all_legs_pass(self) -> None:
        """Every one of the 17 legs passes; none skipped or deleted."""
        for leg in EXPECTED_LEGS:
            self.assertIn(f"[PASS] {leg}", self.output)
        passes = sum(
            1 for line in self.output.splitlines() if line.startswith("[PASS] ")
        )
        self.assertEqual(passes, len(EXPECTED_LEGS))

    def test_positive_repeat_run_green(self) -> None:
        """A second consecutive run is green: the flake is gone."""
        self.assertEqual(self.returncodes[1], 0)
        self.assertIn("PerfGhcdLspMcpB3Check: failures: 0", self.outputs[1])
        self.assertNotIn("[FAIL]", self.outputs[1])

    # -- negative legs --------------------------------------------------
    def test_negative_bound_not_relaxed(self) -> None:
        """The 3.5x scaling bound is byte-identical in the built source."""
        src = (GHCD / "PerfGhcdLspMcpB3Check.hs").read_text(encoding="utf-8")
        self.assertIn("t2 <= 3.5 * max t1 0.005", src)
        self.assertIn("scaling ratio exceeded", src)
        self.assertIn("Note [B3 scaling robustness]", src)

    def test_negative_gate_counts_legs(self) -> None:
        """The binary still counts every leg; pass-by-deletion would show."""
        run_checks = sum(
            1 for line in self.output.splitlines()
            if line.startswith("[PASS] ") or line.startswith("[FAIL] ")
        )
        self.assertEqual(run_checks, len(EXPECTED_LEGS))


if __name__ == "__main__":
    unittest.main()
