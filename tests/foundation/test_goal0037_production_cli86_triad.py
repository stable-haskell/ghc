#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 production-default triad for direct ``compile_jvm`` (cli86).

Owned scope: ``scripts/run_nofib.py`` (this test file only).

The campaign path always resolves ``_USE_EXE_GHC`` via
``resolve_use_exe_ghc`` (production default ``exe:ghc``), but a direct
``compile_jvm`` caller with ``_USE_EXE_GHC is None`` used to fall
through ``exe_ghc_enabled(None)`` to the legacy warm driver whenever
``GHC_JVM_USE_EXE_GHC`` was unset, ignoring
``GHC_JVM_BACKEND_DRIVER`` and malformed values alike.

* regression: unset env + unresolved global selects the production
  lane (observable as its fail-closed production-boot-jar refusal),
  never the legacy "full-backend driver unavailable" note.
* positive (+): ``GHC_JVM_USE_EXE_GHC=1`` and
  ``GHC_JVM_BACKEND_DRIVER=exe-ghc`` select production; a
  campaign-resolved ``_USE_EXE_GHC=True`` wins over legacy env.
* negative (-): ``GHC_JVM_USE_EXE_GHC=0`` /
  ``GHC_JVM_BACKEND_DRIVER=java-compiler`` (the latter outranking
  ``=1``) and a resolved ``False`` select legacy only; malformed
  lane env refuses ``missing-prerequisite`` naming the variable.

Lane selection is observed through the public ``compile_jvm`` result
dict with a deliberately nonexistent production boot jar, so the
production lane refuses deterministically before any subprocess,
while the legacy lane with no driver returns its unavailable note.
All writes stay inside one temporary directory.
"""

from __future__ import annotations

import importlib.util
import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
_spec = importlib.util.spec_from_file_location(
    "run_nofib_cli86", ROOT / "scripts" / "run_nofib.py")
assert _spec is not None and _spec.loader is not None
run_nofib = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run_nofib
_spec.loader.exec_module(run_nofib)

LANE_ENV = ("GHC_JVM_USE_EXE_GHC", "GHC_JVM_BACKEND_DRIVER",
            "GHC_JVM_PRODUCTION_BOOT_JAR")
LEGACY_NOTE = "full-backend driver unavailable"
PRODUCTION_NOTE = "production boot jar"


class DirectCompileJvmLaneTest(unittest.TestCase):
    def setUp(self) -> None:
        self._env = {k: os.environ.get(k) for k in LANE_ENV}
        self._global = run_nofib._USE_EXE_GHC
        for key in LANE_ENV:
            os.environ.pop(key, None)
        run_nofib._USE_EXE_GHC = None
        self._tmp = tempfile.TemporaryDirectory(prefix="cli86-")
        tmp = Path(self._tmp.name)
        main = tmp / "Main.hs"
        main.write_text("module Main where\nmain :: IO ()\nmain = pure ()\n",
                        encoding="utf-8")
        self.plan = {"main": main, "roots": [tmp]}
        self.build = tmp / "build"
        # Nonexistent boot jar: the production lane must refuse here,
        # before spawning anything, with this path in the note.
        self.boot = tmp / "no-such-production-boot.jar"
        os.environ["GHC_JVM_PRODUCTION_BOOT_JAR"] = str(self.boot)

    def tearDown(self) -> None:
        run_nofib._USE_EXE_GHC = self._global
        for key, val in self._env.items():
            if val is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = val
        self._tmp.cleanup()

    def compile_direct(self) -> dict:
        return run_nofib.compile_jvm(
            None, "imaginary/ack", self.plan, [], self.build,
            self.build / "program.jar", 10.0)

    def assert_production_lane(self, result: dict) -> None:
        self.assertEqual(result["status"], "missing-prerequisite")
        self.assertIn(PRODUCTION_NOTE, result["note"])
        self.assertIn(str(self.boot), result["note"])
        self.assertNotEqual(result["note"], LEGACY_NOTE)

    def assert_legacy_lane(self, result: dict) -> None:
        self.assertEqual(result["status"], "missing-prerequisite")
        self.assertEqual(result["note"], LEGACY_NOTE)

    def test_regression_unset_env_defaults_to_production(self) -> None:
        self.assert_production_lane(self.compile_direct())

    def test_positive_use_exe_ghc_env_selects_production(self) -> None:
        os.environ["GHC_JVM_USE_EXE_GHC"] = "1"
        self.assert_production_lane(self.compile_direct())

    def test_positive_backend_driver_env_selects_production(self) -> None:
        os.environ["GHC_JVM_BACKEND_DRIVER"] = "exe-ghc"
        self.assert_production_lane(self.compile_direct())

    def test_positive_resolved_global_wins_over_legacy_env(self) -> None:
        run_nofib._USE_EXE_GHC = True
        os.environ["GHC_JVM_BACKEND_DRIVER"] = "java-compiler"
        os.environ["GHC_JVM_USE_EXE_GHC"] = "0"
        self.assert_production_lane(self.compile_direct())

    def test_negative_use_exe_ghc_zero_selects_legacy(self) -> None:
        os.environ["GHC_JVM_USE_EXE_GHC"] = "0"
        self.assert_legacy_lane(self.compile_direct())

    def test_negative_backend_driver_env_selects_legacy(self) -> None:
        os.environ["GHC_JVM_BACKEND_DRIVER"] = "java-compiler"
        self.assert_legacy_lane(self.compile_direct())

    def test_negative_backend_driver_outranks_use_env(self) -> None:
        os.environ["GHC_JVM_BACKEND_DRIVER"] = "java-compiler"
        os.environ["GHC_JVM_USE_EXE_GHC"] = "1"
        self.assert_legacy_lane(self.compile_direct())

    def test_negative_resolved_global_false_wins_over_env(self) -> None:
        run_nofib._USE_EXE_GHC = False
        os.environ["GHC_JVM_USE_EXE_GHC"] = "1"
        self.assert_legacy_lane(self.compile_direct())

    def test_negative_malformed_use_env_refuses(self) -> None:
        os.environ["GHC_JVM_USE_EXE_GHC"] = "bogus"
        result = self.compile_direct()
        self.assertEqual(result["status"], "missing-prerequisite")
        self.assertIn("GHC_JVM_USE_EXE_GHC", result["note"])
        self.assertNotEqual(result["note"], LEGACY_NOTE)

    def test_negative_malformed_backend_driver_env_refuses(self) -> None:
        os.environ["GHC_JVM_BACKEND_DRIVER"] = "bogus"
        result = self.compile_direct()
        self.assertEqual(result["status"], "missing-prerequisite")
        self.assertIn("GHC_JVM_BACKEND_DRIVER", result["note"])
        self.assertNotEqual(result["note"], LEGACY_NOTE)


if __name__ == "__main__":
    unittest.main()
