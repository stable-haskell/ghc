# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the ``PerfGhcdLspMcpB3Check`` jsonl-scale fix (w167).

Follow-up to the w164 GC-noise hardening (``ba459dc5f``): under busy
multi-lane CPU load the ``jsonl-scale`` leg occasionally read ``3.51x``
(``t1=1.20e-2s t2=4.22e-2s``) against the unchanged ``3.5x`` bound even
though every leg already ran under the ``performGC`` + best-of-three
pattern. The audit found no ``O(N^2)`` work in the JSONL path
(``renderJsonl`` is a linear difference-list build, ``parseJson`` /
``parseJsonl`` are single-pass with reversed accumulators and one
``reverse`` at the closer), but the generic ``timeShown`` forcer
``length (show r)`` builds a second escaped copy of a ``String`` result:
for the N=3000 JSONL leg (~0.7MB) that copy allocates ~7.6x the
timed-region heap of a zero-copy force (``+RTS -s``: 638MB vs 84MB over
10 force iterations), doubling nursery churn exactly in the larger
sample and biasing ``t2`` upward when a parallel GC lands inside it.
``checkJsonlScale`` now times through ``timeShownStr`` (same
``performGC`` + best-of-three pattern, ``foldr seq ()`` forcing: one
pass, no allocation, observationally identical), with the ``3.5x`` bound
byte-identical (See Note [B3 scaling robustness] in
``native-hs/ghcd/PerfGhcdLspMcpB3Check.hs``).

The same slice re-verifies the unified-binary fold hardening:
``GhcdMain.hs``, ``GHC/Driver/Daemon.hs``, ``LspServer.hs`` and
``GhcdDapEngine.hs`` all compile clean under the strict warning set, and
the built single binary answers the shared daemon contract
(``--version`` / ``--health`` / ``--self-check`` green, combined and
unknown modes refused fail-closed).

Regression: ``checkJsonlScale`` is pinned to ``timeShownStr`` (the noisy
``timeShown (return (renderJsonl ...)`` shape is gone), and the fixed
harness reports ``failures: 0`` with no ``[FAIL]`` line on the default
``+RTS -N2`` run.

Positive (+): all 17 legs report ``[PASS]`` (none skipped or deleted), a
second consecutive default-RTS run is green too, the unified ``ghcd``
binary builds strict-clean, and its ``--version`` / ``--health`` /
``--self-check`` probes plus the fail-closed refusal probes behave.

Negative (-): the gate still fails closed. The ``3.5x`` bound expression
and the ``scaling ratio exceeded`` refusal path are asserted present in
the built source alongside the fix Note, the leg count is still 17, and
the shared daemon classifier still refuses unknown shapes
(``Left daemonUsage``), so the fix neither relaxed the bound nor
neutered the gate into pass-by-deletion.

Prerequisites: the pinned GHC 9.14 on ``PATH`` (or ``PINNED_GHC``).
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

PERF_PACKAGES = [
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

GHCD_PACKAGES = [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "time",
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


class UnifiedW167GhcdFoldTriadTests(unittest.TestCase):
    """Zero-copy String forcing triad for the jsonl-scale leg + fold hardening."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w167-ghcd-"))
        bindir = cls.tmp / "bin"
        bindir.mkdir(parents=True, exist_ok=True)

        # Regression witness: the harness fix builds strict-clean.
        obj = cls.tmp / "obj-perf"
        obj.mkdir(parents=True, exist_ok=True)
        cls.perf = bindir / "PerfGhcdLspMcpB3Check"
        build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PERF_PACKAGES,
             *INCLUDE_FLAGS, str(GHCD / "PerfGhcdLspMcpB3Check.hs"),
             "-outputdir", str(obj), "-o", str(cls.perf)],
            timeout=900,
        )
        if build.returncode != 0:
            raise AssertionError(
                "unified w167 perf build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )

        # Fold hardening witness: the unified single binary (GhcdMain +
        # shared GHC.Driver.Daemon dispatch + LspServer + GhcdDapEngine)
        # builds strict-clean under the same warning set.
        obj_ghcd = cls.tmp / "obj-ghcd"
        obj_ghcd.mkdir(parents=True, exist_ok=True)
        cls.ghcd = bindir / "ghcd"
        build_ghcd = _run(
            [ghc, "--make", *STRICT_FLAGS, *GHCD_PACKAGES,
             *INCLUDE_FLAGS, str(GHCD / "GhcdMain.hs"),
             "-outputdir", str(obj_ghcd), "-o", str(cls.ghcd)],
            timeout=900,
        )
        if build_ghcd.returncode != 0:
            raise AssertionError(
                "unified w167 ghcd build failed:\n"
                + build_ghcd.stderr.decode("utf-8", "replace")[-4000:]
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
                "unified w167 perf run failed:\n" + cls.output[-4000:]
            )

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_no_failures_default_rts(self) -> None:
        """The pre-fix ``jsonl-scale`` 3.51x flake is gone on ``-N2``."""
        self.assertEqual(self.returncode, 0)
        self.assertIn("PerfGhcdLspMcpB3Check: failures: 0", self.output)
        self.assertNotIn("[FAIL]", self.output)
        self.assertEqual(_metric(self.output, "PerfGhcdLspMcpB3Check: failures:"), 0)
        self.assertIn("[PASS] jsonl-scale", self.output)

    def test_regression_jsonl_uses_zero_copy_forcing(self) -> None:
        """``checkJsonlScale`` is pinned to ``timeShownStr``.

        The noisy ``timeShown (return (renderJsonl ...))`` shape (a full
        ``show`` copy of the multi-hundred-KB output inside the timed
        region) must not drive the JSONL leg again.
        """
        src = (GHCD / "PerfGhcdLspMcpB3Check.hs").read_text(encoding="utf-8")
        self.assertIn("timeShownStr (return (renderJsonl (diags 1500)))", src)
        self.assertIn("timeShownStr (return (renderJsonl (diags 3000)))", src)
        self.assertNotIn("timeShown (return (renderJsonl", src)
        self.assertIn("timeShownStr :: IO String -> IO (String, Double)", src)
        self.assertIn("foldr seq ()", src)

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

    def test_positive_unified_binary_contract(self) -> None:
        """The strict-built single binary serves the daemon contract."""
        version = _run([str(self.ghcd), "--version"], timeout=120)
        self.assertEqual(version.returncode, 0)
        self.assertIn(
            "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)",
            version.stdout.decode("utf-8", "replace"),
        )
        health = _run([str(self.ghcd), "--health"], timeout=120)
        self.assertEqual(health.returncode, 0)
        self.assertIn(
            "ghcd health: ok (lsp dap mcp)",
            health.stdout.decode("utf-8", "replace"),
        )
        selfcheck = _run([str(self.ghcd), "--self-check"], timeout=300)
        self.assertEqual(selfcheck.returncode, 0)
        refused = _run([str(self.ghcd), "--lsp", "--dap"], timeout=120)
        self.assertNotEqual(refused.returncode, 0)
        self.assertIn(
            "refusing unknown mode",
            refused.stderr.decode("utf-8", "replace"),
        )
        bogus = _run([str(self.ghcd), "--bogus"], timeout=120)
        self.assertNotEqual(bogus.returncode, 0)

    # -- negative legs --------------------------------------------------
    def test_negative_bound_not_relaxed(self) -> None:
        """The 3.5x scaling bound is byte-identical in the built source."""
        src = (GHCD / "PerfGhcdLspMcpB3Check.hs").read_text(encoding="utf-8")
        self.assertIn("t2 <= 3.5 * max t1 0.005", src)
        self.assertIn("scaling ratio exceeded", src)
        self.assertIn("Note [B3 scaling robustness]", src)
        # The quieted pattern (performGC + best-of-three) applies to both
        # timers; only noise filtering was added, never bound relief.
        self.assertGreaterEqual(src.count("performGC"), 2)

    def test_negative_gate_counts_legs(self) -> None:
        """The binary still counts every leg; pass-by-deletion would show."""
        run_checks = sum(
            1 for line in self.output.splitlines()
            if line.startswith("[PASS] ") or line.startswith("[FAIL] ")
        )
        self.assertEqual(run_checks, len(EXPECTED_LEGS))

    def test_negative_daemon_refusal_intact(self) -> None:
        """Shared daemon dispatch still refuses unknown shapes fail-closed."""
        src = (GHCD / "GHC" / "Driver" / "Daemon.hs").read_text(encoding="utf-8")
        self.assertIn("classifyDaemonArgs _other = Left daemonUsage", src)
        self.assertIn("Note [Unified daemon dispatch]", src)
        main_src = (GHCD / "GhcdMain.hs").read_text(encoding="utf-8")
        self.assertIn("refusing unknown mode", main_src)


if __name__ == "__main__":
    unittest.main()
