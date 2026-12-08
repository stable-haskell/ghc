# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Stackage matrix compiler provenance.

Regression: ``run_cell`` left ``compiler_bin``/``compiler_version``/
``commit``/``host`` unset (``None``) even for actually executed
(``PASS``/``FAIL``) cells, so the dashboard dossier could only render
"not yet executed" and could never clear the PRE-FIX warning for the
optimized stable-ghc build. An executed injected cell must carry
resolved provenance.

Positive (+): an actually executed cell records a resolved absolute
``compiler_bin``, a ``--version`` first line, a cached repo ``commit``,
and ``host``; ``--variant stock-stable-ghc`` honours
``RUN_STAMAGE_MATRIX_TOOLCHAIN_GHC_STABLE``; the optimized
``/nix/store/...-ghc-jvm-native-oracle-9.14/bin/ghc`` binary clears the
``PRE-FIX BUILD`` warning while a ``multi-9.14.0.stable.1`` path still
flags it.

Negative (-): unexecuted ``PENDING``/``UNRUN``/``MISSING_SDIST`` cells
keep ``None`` provenance (INV-TEST-002); the normalizer never invents
provenance for unrun cells; empty provenance renders "not yet executed"
with no warning.
"""

from __future__ import annotations

import importlib.util
import os
import socket
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_stackage_matrix")
render = _load("render_stackage_dashboard")

OPTIMIZED_BIN = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)
PREFIX_BIN = (
    "/home/user/.ghcup/ghc/multi-9.14.0.stable.1/bin/ghc"
)

ENV_NAME = "RUN_STAMAGE_MATRIX_TOOLCHAIN_GHC_STABLE"


def _built_pkg(name="Diff"):
    for pkg in matrix.load_smoke_set(REPO):
        if pkg["name"] == name:
            return dict(pkg, buildStatus="built")
    raise AssertionError(f"package {name} missing from smoke set")


def _expected_commit() -> str:
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "--short", "HEAD"],
            cwd=str(REPO),
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            timeout=15,
        )
        out = proc.stdout.decode("utf-8", "replace").strip()
        if proc.returncode == 0 and out:
            return out
    except Exception:
        pass
    return "unrecorded"


class RegressionTest(unittest.TestCase):
    """Executed cells must carry provenance (failed pre-fix)."""

    def test_executed_injected_pass_cell_records_provenance(self):
        cell = matrix.run_cell(
            _built_pkg(),
            "stock",
            timeout=120.0,
            build_argv=[sys.executable, "-c", "pass"],
            test_argv=None,
        )
        self.assertEqual(cell["status"], "PASS")
        # Pre-fix these were all None even though the cell executed.
        self.assertIsNotNone(cell["compiler_bin"])
        self.assertTrue(os.path.isabs(str(cell["compiler_bin"])))
        self.assertEqual(cell["commit"], _expected_commit())
        self.assertEqual(cell["host"], socket.gethostname())

    def test_executed_injected_fail_cell_records_provenance(self):
        cell = matrix.run_cell(
            _built_pkg(),
            "stock",
            timeout=120.0,
            build_argv=[sys.executable, "-c", "raise SystemExit(3)"],
            test_argv=None,
        )
        self.assertEqual(cell["status"], "FAIL")
        self.assertIsNotNone(cell["compiler_bin"])
        self.assertTrue(os.path.isabs(str(cell["compiler_bin"])))
        self.assertEqual(cell["commit"], _expected_commit())
        self.assertEqual(cell["host"], socket.gethostname())


class PositiveTest(unittest.TestCase):
    """Valid provenance values and warning clearance."""

    def test_injected_bin_resolves_to_realpath(self):
        import os.path as _p

        cell = matrix.run_cell(
            _built_pkg(),
            "stock",
            timeout=120.0,
            build_argv=[sys.executable, "-c", "pass"],
            test_argv=None,
        )
        self.assertEqual(
            cell["compiler_bin"], _p.realpath(sys.executable)
        )

    def test_stock_stable_ghc_env_override_executes_with_provenance(self):
        old = os.environ.get(ENV_NAME)
        try:
            os.environ[ENV_NAME] = sys.executable
            self.assertEqual(
                matrix.resolve_toolchain_prog(
                    "stock-stable-ghc", "ghc-stable"
                ),
                sys.executable,
            )
            # Real subprocess via the env-resolved driver (python cannot
            # build the Haskell probe, so FAIL is honest execution).
            cell = matrix.run_cell(
                _built_pkg(), "stock-stable-ghc", timeout=120.0
            )
        finally:
            if old is None:
                del os.environ[ENV_NAME]
            else:
                os.environ[ENV_NAME] = old
        self.assertIn(cell["status"], ("PASS", "FAIL"))
        import os.path as _p

        self.assertEqual(
            cell["compiler_bin"], _p.realpath(sys.executable)
        )
        self.assertEqual(cell["commit"], _expected_commit())
        self.assertEqual(cell["host"], socket.gethostname())

    def test_main_accepts_stock_stable_ghc_variant_slice(self):
        rc = matrix.main(
            ["--all", "--dry-run", "--variant", "stock-stable-ghc",
             "--out", "/tmp/stackage-prov-dryrun.json"]
        )
        self.assertEqual(rc, 0)

    def test_provenance_bar_clears_prefix_for_optimized_build(self):
        cell = {
            "build": {"command": [OPTIMIZED_BIN, "--version"]},
            "compiler_bin": OPTIMIZED_BIN,
            "compiler_version": "The Glorious Glasgow Haskell Compilation "
            "System, version 9.14.0",
            "commit": "abc1234",
            "host": "build-host",
        }
        html = render._compiler_provenance_bar(cell)
        self.assertIn("Compiler provenance", html)
        self.assertIn(OPTIMIZED_BIN, html)
        self.assertNotIn("PRE-FIX BUILD", html)

    def test_provenance_bar_still_flags_prefix_prefixed_build(self):
        cell = {
            "build": {"command": [PREFIX_BIN, "--version"]},
            "compiler_bin": PREFIX_BIN,
            "compiler_version": "The Glorious Glasgow Haskell Compilation "
            "System, version 9.14.0",
            "commit": "abc1234",
            "host": "build-host",
        }
        html = render._compiler_provenance_bar(cell)
        self.assertIn("PRE-FIX BUILD", html)

    def test_normalize_preserves_executed_provenance(self):
        pkg = {"name": "Diff", "version": "1.0",
               "wave": 0, "profile": "lib-only"}
        raw = {
            "status": "PASS",
            "telemetry": {
                "wall_seconds": 1.0,
                "peak_rss_mb": 64.0,
                "avg_cpu_pct": 50.0,
                "peak_cpu_pct": 90.0,
                "samples": [{"t": 0.0, "rss_mb": 64.0,
                             "cpu_pct": 50.0}],
                "truncated": False,
            },
            "build": {"command": [OPTIMIZED_BIN],
                      "exit_code": 0, "timed_out": False,
                      "stdout": "", "stderr": ""},
            "suites": [],
            "products": [],
            "artifact_bytes": 10,
            "meta": {},
            "note": "x",
            "compiler_bin": OPTIMIZED_BIN,
            "compiler_version": "ghc 9.14.0",
            "commit": "abc1234",
            "host": "h",
        }
        cell = render._normalize_cell(pkg, "stock-stable-ghc", raw)
        self.assertEqual(cell["status"], "PASS")
        self.assertEqual(cell["compiler_bin"], OPTIMIZED_BIN)
        self.assertEqual(cell["compiler_version"], "ghc 9.14.0")
        self.assertEqual(cell["commit"], "abc1234")
        self.assertEqual(cell["host"], "h")


class NegativeTest(unittest.TestCase):
    """Unexecuted cells stay None; empty provenance fails closed."""

    def test_unmapped_variant_keeps_none_provenance(self):
        cell = matrix.run_cell(
            _built_pkg(), "ghc-ng-wasmgc", timeout=30.0
        )
        self.assertEqual(cell["status"], "PENDING")
        self.assertIsNone(cell["compiler_bin"])
        self.assertIsNone(cell["compiler_version"])
        self.assertIsNone(cell["commit"])
        self.assertIsNone(cell["host"])
        self.assertEqual(cell["diff_vs_stock"], "UNRUN")

    def test_unknown_variant_keeps_none_provenance(self):
        cell = matrix.run_cell(
            _built_pkg(), "no-such-variant", timeout=30.0
        )
        self.assertEqual(cell["status"], "PENDING")
        self.assertIsNone(cell["compiler_bin"])
        self.assertIsNone(cell["compiler_version"])
        self.assertIsNone(cell["commit"])
        self.assertIsNone(cell["host"])

    def test_normalize_pending_never_invents_provenance(self):
        pkg = {"name": "Diff", "version": "1.0",
               "wave": 0, "profile": "lib-only"}
        cell = render._normalize_cell(
            pkg, "stock-stable-ghc",
            {"status": "PENDING", "note": "x",
             "build": {"command": [], "exit_code": None,
                       "timed_out": False, "stdout": "",
                       "stderr": ""},
             "suites": []},
        )
        self.assertEqual(cell["status"], "PENDING")
        self.assertIsNone(cell["compiler_bin"])
        self.assertIsNone(cell["compiler_version"])
        self.assertIsNone(cell["commit"])
        self.assertIsNone(cell["host"])

    def test_provenance_bar_empty_renders_not_executed_without_warn(self):
        html = render._compiler_provenance_bar({})
        self.assertIn("not yet executed", html)
        self.assertNotIn("PRE-FIX BUILD", html)


if __name__ == "__main__":
    unittest.main()
