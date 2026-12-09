# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w259-12 L0 real-matrix wave.

``scripts/run_stackage_matrix.py`` grew the full 71-package Stackage L0
dependency-ordered wave: ``--layer L0 --all-layer`` (full-layer
selection in wave order), ``--variant stock|ghc-ng-ncg|temurin-jar|
graal-jar`` (canonical L0 four), ``--epoch <sha256>`` pinning the
``.pkg-cas`` epoch (``INV-COMP-008``), pure per-host offline
``cabal``/``ghc-pkg`` store resolution for ``x86_64-linux-9``, exact
``compiler_sha256``/``rts_sha256`` bytes hashes on executed cells, and
fail-closed refusal of partial/stale cached claims (never merged,
never overwritten).

Regression: ``--all-layer``/``--epoch`` did not exist (``argparse``
exited ``2`` on any full-wave plan) and a cached receipt carrying a
drifted epoch was silently merged over. A stale or partial cached
``--out`` is now refused with the file left untouched, and a drifted
process epoch refuses to execute at all.

Positive (+): L0 selection is dependency (wave, name) ordered;
``--all-layer`` covers exactly the L0 layer; the epoch round-trips
(``compute -> fingerprint -> sha256 -> parse``); offline store paths
and ``--offline``/``--package-db`` argv resolve per host
(``/build/cabal-store`` on the Linux builder); executed cells carry
exact SHAs and deterministic epoch stamps; a fresh ``--all-layer``
receipt passes the real ``ingest_stackage_results.check_receipt``
gates verbatim.

Negative (-): malformed ``--epoch`` values, unknown ``--variant``
keys, ``--all-layer`` contradictions (with ``--packages`` or without
an explicit ``--layer``), stale-epoch and partial cached receipts,
and unknown offline-store hosts are all refused fail-closed (exit
``2`` / non-empty problem list), with cached files left untouched.

100% hermetic: no builds, no network, no remote hosts, no Nix
evaluations (pure path/argv construction only; injected
``sys.executable`` probes at most), and no dependency on the
``docs/reports`` smoke-set file (selection-level CLI tests patch
``load_smoke_set`` with a synthetic set).
"""

from __future__ import annotations

import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_stackage_matrix as matrix
import ingest_stackage_results as ingest

LINUX = "x86_64-linux-9"

FAKE_SMOKE = [
    {"name": "zeta", "version": "1.0", "profile": "pure", "wave": 1,
     "buildStatus": "built", "layer": "L0", "suites": []},
    {"name": "alpha", "version": "2.1", "profile": "pure", "wave": 1,
     "buildStatus": "built", "layer": "L0", "suites": []},
    {"name": "base", "version": "4.18", "profile": "pure", "wave": 0,
     "buildStatus": "built", "layer": "L0", "suites": []},
    {"name": "webby", "version": "0.3", "profile": "pure", "wave": 2,
     "buildStatus": "built", "layer": "L1", "suites": []},
]

FIXED_EPOCH = {"cas-schema": "0" * 12, "codegen": "1" * 12,
               "compiler": "2" * 12, "rts": "3" * 12}


def _quiet_main(argv: list[str]) -> tuple[int, str]:
    buf = io.StringIO()
    with redirect_stdout(buf):
        return matrix.main(argv), buf.getvalue()


def _patched_smoke(testcase):
    return mock.patch.object(matrix, "load_smoke_set",
                             return_value=[dict(p) for p in FAKE_SMOKE])


class RegressionFullWaveSurface(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="w259-l0-")
        self.addCleanup(self._tmp.cleanup)

    def test_regression_all_layer_flag_accepted(self):
        """``--layer L0 --all-layer`` plans instead of exiting 2."""
        with _patched_smoke(self):
            code, out = _quiet_main(["--layer", "L0", "--all-layer",
                                     "--dry-run"])
        self.assertEqual(code, 0)
        last = out.strip().splitlines()[-1]
        self.assertIn("3 packages x 10 variants = 30 cells", last)
        self.assertIn("layer L0", last)

    def test_regression_epoch_flag_accepted_and_verified(self):
        """``--epoch`` pins the run; a drifted pin fails closed."""
        current = matrix.epoch_sha256(matrix.compute_matrix_epoch())
        with _patched_smoke(self):
            self.assertEqual(_quiet_main(
                ["--check", "--epoch", current])[0], 0)
            self.assertEqual(_quiet_main(
                ["--check", "--epoch", "f" * 64])[0], 2)

    def test_regression_stale_cached_out_refused_untouched(self):
        """A drifted cached receipt is never merged or overwritten."""
        current = matrix.epoch_sha256(matrix.compute_matrix_epoch())
        out = Path(self._tmp.name) / "matrix.json"
        stale_doc = {
            "schema": matrix.SCHEMA, "tool": matrix.TOOL,
            "tool_version": matrix.TOOL_VERSION, "shard": "old",
            "packages": ["alpha"], "variants": ["stock"],
            "pkg_cas_epoch": dict(FIXED_EPOCH),
            "pkg_cas_epoch_fingerprint": "stale",
            "epoch_sha256": "0" * 64, "cells": {},
            "summary": {"cells_total": 0, "status_counts": {}},
        }
        out.write_text(json.dumps(stale_doc, sort_keys=True),
                       encoding="utf-8")
        before = out.read_bytes()
        with _patched_smoke(self):
            code, _ = _quiet_main(["--layer", "L0", "--all-layer",
                                   "--variant", "stock",
                                   "--epoch", current,
                                   "--out", str(out)])
        self.assertEqual(code, 2)
        self.assertEqual(out.read_bytes(), before)

    def test_regression_partial_claim_refused(self):
        """A claimed-full wave missing cells is refused, not served."""
        current = matrix.epoch_sha256(matrix.compute_matrix_epoch())
        doc = matrix.run_shard(
            [dict(p) for p in FAKE_SMOKE if p["layer"] == "L0"],
            ["stock"], timeout=60.0, jobs=1, shard_label=None,
            epoch=matrix.compute_matrix_epoch())
        keys = matrix.expected_cell_keys(
            ["alpha", "base", "zeta"], ["stock"])
        self.assertEqual(matrix.stale_partial_problems(
            doc, expected_sha=current, expected_keys=keys,
            require_complete=True), [])
        partial = {k: v for k, v in doc["cells"].items()
                   if not k.startswith("zeta")}
        partial_doc = dict(doc, cells=partial)
        problems = matrix.stale_partial_problems(
            partial_doc, expected_sha=current, expected_keys=keys,
            require_complete=True)
        self.assertTrue(any("partial-claim" in p for p in problems))


class PositiveL0Wave(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="w259-l0-")
        self.addCleanup(self._tmp.cleanup)

    def test_positive_l0_selection_is_dependency_ordered(self):
        """Selection follows (wave, name) dependency order."""
        selected = matrix.select_packages(
            [dict(p) for p in FAKE_SMOKE], packages=None,
            waves=None, shard=None, layer="L0")
        self.assertEqual([p["name"] for p in selected],
                         ["base", "alpha", "zeta"])

    def test_positive_all_layer_covers_exactly_l0(self):
        """``--all-layer`` selects the whole L0 layer, nothing else."""
        with _patched_smoke(self):
            code, out = _quiet_main(["--layer", "L0", "--all-layer",
                                     "--list-packages"])
        self.assertEqual(code, 0)
        names = sorted(line.split("\t")[1]
                       for line in out.strip().splitlines() if line.strip())
        self.assertEqual(names, ["alpha-2.1", "base-4.18", "zeta-1.0"])

    def test_positive_epoch_roundtrip(self):
        """compute -> fingerprint -> sha256 -> parse is stable."""
        first = matrix.compute_matrix_epoch()
        second = matrix.compute_matrix_epoch()
        self.assertEqual(first, second)
        self.assertEqual(sorted(first),
                         ["cas-schema", "codegen", "compiler", "rts"])
        sha = matrix.epoch_sha256(first)
        self.assertEqual(len(sha), 64)
        self.assertEqual(matrix.parse_epoch(sha), sha)
        self.assertEqual(matrix.parse_epoch("  " + sha.upper() + " "), sha)
        self.assertIsNone(matrix.parse_epoch(None))

    def test_positive_canonical_l0_four(self):
        """The L0 real-matrix variants are the canonical four in order."""
        self.assertEqual(matrix.canonical_w259_variants(),
                         ["stock", "ghc-ng-ncg", "temurin-jar",
                          "graal-jar"])
        self.assertEqual(matrix.parse_variants(
            ["graal-jar,stock", "temurin-jar", "ghc-ng-ncg"]),
            ["stock", "ghc-ng-ncg", "temurin-jar", "graal-jar"])

    def test_positive_offline_store_linux9(self):
        """Linux builder store/argv resolve offline under /build."""
        self.assertEqual(matrix.cabal_store_dir(LINUX),
                         "/build/cabal-store")
        self.assertEqual(matrix.ghc_package_db(LINUX),
                         "/build/cabal-store/package.db")
        cabal_argv = matrix.cabal_offline_argv(LINUX)
        self.assertEqual(cabal_argv[0],
                         "/run/current-system/sw/bin/cabal")
        self.assertIn("--offline", cabal_argv)
        self.assertIn("--store-dir=/build/cabal-store", cabal_argv)
        ghc_pkg_argv = matrix.ghc_pkg_db_argv(LINUX)
        self.assertEqual(ghc_pkg_argv[0],
                         "/run/current-system/sw/bin/ghc-pkg")
        self.assertIn("--package-db=/build/cabal-store/package.db",
                      ghc_pkg_argv)
        self.assertEqual(matrix.check_offline_store(LINUX), [])
        status = matrix.offline_store_status(LINUX)
        self.assertEqual(status["store_dir"], "/build/cabal-store")

    def test_positive_offline_store_env_override(self):
        """Site-local store roots win over per-host defaults."""
        with mock.patch.dict("os.environ",
                             {"CABAL_STORE_DIR": "/srv/store",
                              "GHC_PACKAGE_DB": "/srv/store/db"}):
            self.assertEqual(matrix.cabal_store_dir(LINUX), "/srv/store")
            self.assertEqual(matrix.ghc_package_db(LINUX), "/srv/store/db")
            self.assertIn("--store-dir=/srv/store",
                          matrix.cabal_offline_argv(LINUX))

    def test_positive_offline_resolution_spawns_nothing(self):
        """Store resolution is pure construction (never a subprocess)."""
        with mock.patch.object(matrix.subprocess, "run",
                               side_effect=AssertionError("spawned")), \
             mock.patch.object(matrix.subprocess, "Popen",
                               side_effect=AssertionError("spawned")):
            matrix.cabal_offline_argv(LINUX)
            matrix.ghc_pkg_db_argv(LINUX)
            matrix.check_offline_store(LINUX)
            matrix.offline_store_status(None)
            matrix.parse_epoch("a" * 64)

    def test_positive_executed_cell_carries_exact_shas(self):
        """An executed cell stamps exact SHAs + epoch deterministically."""
        pkg = {"name": "text", "version": "2.1", "profile": "pure",
               "wave": 1, "buildStatus": "built", "layer": "L0",
               "suites": []}
        _, expected = matrix.probe_kernel_source("text", "2.1")
        build = [sys.executable, "-c", "import sys; sys.exit(0)"]
        run = [sys.executable, "-c",
               "import sys; sys.stdout.write(%r)" % expected]

        def stable(cell):
            suites = [
                {k: s.get(k) for k in
                 ("name", "origin", "legacy", "status", "exit_code",
                  "stdout", "stderr", "verdict_vs_stock", "detail")}
                for s in cell["suites"]
            ]
            base = {k: cell[k] for k in
                    ("status", "diff_vs_stock",
                     "test_suite_stdout_sha256", "pkg_cas_epoch",
                     "pkg_cas_epoch_fingerprint", "epoch_sha256",
                     "compiler_sha256", "rts_sha256")}
            base["suites"] = suites
            return base

        first = matrix.run_cell(dict(pkg), "temurin-jar", timeout=120.0,
                                build_argv=build, test_argv=list(run),
                                expected_stdout=expected,
                                epoch=dict(FIXED_EPOCH))
        second = matrix.run_cell(dict(pkg), "temurin-jar", timeout=120.0,
                                 build_argv=build, test_argv=list(run),
                                 expected_stdout=expected,
                                 epoch=dict(FIXED_EPOCH))
        self.assertEqual(first["status"], "PASS")
        self.assertEqual(stable(first), stable(second))
        self.assertEqual(first["epoch_sha256"],
                         matrix.epoch_sha256(FIXED_EPOCH))
        self.assertEqual(len(first["compiler_sha256"] or ""), 64)
        self.assertEqual(len(first["rts_sha256"] or ""), 64)

    def test_positive_all_layer_receipt_passes_ingest_verbatim(self):
        """A fresh ``--all-layer`` receipt is ingest-admissible."""
        out = Path(self._tmp.name) / "runs.json"
        with _patched_smoke(self):
            code, _ = _quiet_main(["--layer", "L0", "--all-layer",
                                   "--variant", "stock",
                                   "--out", str(out), "--jobs", "2"])
        self.assertEqual(code, 0)
        doc = json.loads(out.read_text(encoding="utf-8"))
        self.assertEqual(doc["layer"], "L0")
        self.assertIn("epoch_sha256", doc)
        self.assertEqual(
            doc["epoch_sha256"],
            matrix.epoch_sha256(matrix.compute_matrix_epoch()))
        self.assertEqual(ingest.check_receipt(doc), [])


class NegativeFailClosed(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory(prefix="w259-l0-")
        self.addCleanup(self._tmp.cleanup)

    def test_negative_bad_epoch_refused(self):
        """Malformed pins never become an epoch (exit 2 / ValueError)."""
        for bad in ("xyz", "a" * 63, "g" * 64, "0x" + "a" * 62, "epoch-1"):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    matrix.parse_epoch(bad)
                with _patched_smoke(self):
                    code, _ = _quiet_main(["--layer", "L0", "--all-layer",
                                           "--epoch", bad,
                                           "--dry-run"])
                self.assertEqual(code, 2)

    def test_negative_unknown_variant_refused(self):
        """A typo variant fails closed instead of running the matrix."""
        with _patched_smoke(self):
            code, _ = _quiet_main(["--layer", "L0", "--all-layer",
                                   "--variant", "temurin-jarr",
                                   "--dry-run"])
        self.assertEqual(code, 2)

    def test_negative_all_layer_contradictions_refused(self):
        """``--all-layer`` needs an explicit layer, not ``--packages``."""
        code, _ = _quiet_main(["--all-layer", "--dry-run"])
        self.assertEqual(code, 2)
        code, _ = _quiet_main(["--layer", "L0", "--all-layer",
                               "--packages", "alpha", "--dry-run"])
        self.assertEqual(code, 2)

    def test_negative_drifted_process_epoch_refuses_execution(self):
        """A run pinned to a stale epoch never executes nor writes."""
        out = Path(self._tmp.name) / "runs.json"
        with _patched_smoke(self):
            code, _ = _quiet_main(["--layer", "L0", "--all-layer",
                                   "--variant", "stock",
                                   "--epoch", "0" * 64,
                                   "--out", str(out)])
        self.assertEqual(code, 2)
        self.assertFalse(out.exists())

    def test_negative_stale_cell_epoch_refused(self):
        """Cells with a drifted epoch stamp fail a full-wave claim."""
        current = matrix.epoch_sha256(matrix.compute_matrix_epoch())
        doc = matrix.run_shard(
            [dict(p) for p in FAKE_SMOKE if p["layer"] == "L0"],
            ["stock"], timeout=60.0, jobs=1, shard_label=None,
            epoch=matrix.compute_matrix_epoch())
        keys = matrix.expected_cell_keys(
            ["alpha", "base", "zeta"], ["stock"])
        tampered = json.loads(json.dumps(doc))
        first_key = sorted(tampered["cells"])[0]
        tampered["cells"][first_key]["epoch_sha256"] = "f" * 64
        problems = matrix.stale_partial_problems(
            tampered, expected_sha=current, expected_keys=keys,
            require_complete=True)
        self.assertTrue(any("stale-pkg-cas-epoch" in p for p in problems))

    def test_negative_unknown_store_host_refused(self):
        """An unknown store host never resolves to a default machine."""
        with self.assertRaises(ValueError):
            matrix.cabal_store_dir("bogus-host")
        self.assertTrue(matrix.check_offline_store("bogus-host"))


if __name__ == "__main__":
    unittest.main()
