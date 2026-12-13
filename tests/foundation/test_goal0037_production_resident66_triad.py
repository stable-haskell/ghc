#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 resident66 triad: unified route never delegates legacy.

Evidence (boot65 concern): adapter ``main`` returns down its
production branch (``production_boot_jar is not None``) before the
resident-worker call, and runner ``main`` validates the exe-ghc
route before starting any worker -- so the canonical ``main`` paths
already cannot delegate. The public helpers could: adapter
``maybe_run_via_resident_worker`` on a production target (socket or
one-shot) and runner ``maybe_start_resident_worker`` on a jar lane
with a non-adapter ``--hc`` both reached the legacy Java
``ResidentSourceWorker``. Regression (-): those calls now strip/
fall back in-process and spawn/dial nothing. Positive (+): legacy
targets/lanes without the ``exe-ghc`` word keep the worker route.
Negative/boundary (-): driver-word-only production selection also
falls back; disabled and non-jar lanes stay untouched. Behavioural
through public APIs; worker boundaries mocked, writes only in tmp.
"""
from __future__ import annotations
import importlib.util, sys, tempfile, types, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
_spec = importlib.util.spec_from_file_location(
    "run_upstream_runtests_resident66", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(_spec); _spec.loader.exec_module(runner)
DRIVER, WORKER = adapter.BACKEND_DRIVER_ENV, adapter.RESIDENT_WORKER_ENV


def _target(d: Path, production: bool) -> adapter.InstalledTarget:
    return adapter.InstalledTarget(
        d / "ghc", d, d, "9.14", "0" * 64, "1" * 64, "25.0.3",
        production_boot_jar=(d / "boot.jar" if production else None))


class FakeWorker:
    made: list = []
    def __init__(self, argv, environ):
        self.argv, self.environ = list(argv), dict(environ); FakeWorker.made.append(self)
    def start(self):
        return str(Path(self.environ.get("TMPDIR", "/tmp")) / "resident-worker.sock")


class Fixture(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="resident66-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name); FakeWorker.made = []
        self.prod = _target(self.dir, True); self.legacy = _target(self.dir, False)
        java = self.dir / "jdk/bin/java"; java.parent.mkdir(parents=True)
        java.write_bytes(b"java"); java.chmod(0o755)
        self.jdk = str(self.dir / "jdk"); classpath = self.dir / "worker.jar"
        classpath.write_bytes(b"jar"); self.classpath = str(classpath)
    def adapter_guarded(self, clean, target):
        err = AssertionError("legacy worker consulted")
        with mock.patch.object(adapter, "_run_via_one_shot_worker", mock.Mock(side_effect=err)), \
             mock.patch.object(adapter, "_run_via_resident_socket", mock.Mock(side_effect=err)):
            return adapter.maybe_run_via_resident_worker(["Main.hs"], clean, target)
    def runner_env(self, **kw):
        env = {WORKER: "1", "JAVA_HOME": self.jdk, runner.RESIDENT_WORKER_CLASSPATH_ENV: self.classpath}
        env.update(kw); return {k: v for k, v in env.items() if v is not None}


class AdapterProductionTest(Fixture):
    def test_regression_production_target_never_delegates_spawn(self):
        self.assertIsNone(self.adapter_guarded({WORKER: "1"}, self.prod))
    def test_regression_production_target_never_delegates_socket(self):
        clean = {WORKER: "/tmp/resident66.sock"}  # short: socket validation runs first
        self.assertIsNone(self.adapter_guarded(clean, self.prod))
    def test_negative_driver_word_alone_selects_production(self):
        clean = {WORKER: "1", DRIVER: "exe-ghc"}
        self.assertIsNone(self.adapter_guarded(clean, self.legacy))
    def test_positive_legacy_target_no_driver_word_uses_worker(self):
        served = (0, "ok", "")
        with mock.patch.object(adapter, "_run_via_one_shot_worker",
                               mock.Mock(return_value=served)) as one_shot:
            got = adapter.maybe_run_via_resident_worker(["Main.hs"], {WORKER: "1"}, self.legacy)
        self.assertEqual(got, served); one_shot.assert_called_once()
    def test_negative_disabled_legacy_stays_cold(self):
        self.assertIsNone(self.adapter_guarded({}, self.legacy))


class RunnerProductionTest(Fixture):
    def start(self, hc, target, env):
        args = types.SimpleNamespace(hc=hc, target=target)
        with mock.patch.object(runner, "ManagedResidentWorker", FakeWorker):
            return runner.maybe_start_resident_worker(args, env)
    def test_regression_exe_ghc_jar_non_adapter_hc_spawns_nothing(self):
        hc = str(self.dir / "bin/jvm-unknown-java25-ghc")
        worker, env = self.start(hc, "temurin-jar", self.runner_env(**{DRIVER: "exe-ghc"}))
        self.assertIsNone(worker); self.assertEqual(FakeWorker.made, [])
        self.assertNotIn(WORKER, env)
        self.assertEqual(env[runner.RUNNER_JVM_HEAP_ENV], runner.RUNNER_JVM_HEAP_DEFAULT)
    def test_regression_exe_ghc_jar_adapter_hc_strips_pinned_socket(self):
        hc = str(self.dir / runner.COMPILER_ADAPTER_FILENAME)
        env = self.runner_env(**{DRIVER: "exe-ghc", WORKER: str(self.dir / "pinned.sock")})
        worker, out = self.start(hc, "graal-jar", env)
        self.assertIsNone(worker); self.assertEqual(FakeWorker.made, []); self.assertNotIn(WORKER, out)
    def test_positive_legacy_lane_without_driver_word_spawns_worker(self):
        hc = str(self.dir / "bin/jvm-unknown-java25-ghc")
        worker, env = self.start(hc, "temurin-jar", self.runner_env(TMPDIR=str(self.dir)))
        self.assertIsNotNone(worker); self.assertEqual(len(FakeWorker.made), 1)
        self.assertEqual(FakeWorker.made[0].argv[-1], runner.RESIDENT_WORKER_MAIN)
        self.assertTrue(FakeWorker.made[0].argv[0].endswith("/jdk/bin/java"))
        self.assertTrue(env[WORKER].endswith("resident-worker.sock"))
    def test_negative_non_jar_lane_with_driver_word_untouched(self):
        worker, env = self.start("ghc", "temurin-ncg", self.runner_env(**{DRIVER: "exe-ghc"}))
        self.assertIsNone(worker); self.assertEqual(FakeWorker.made, [])
        self.assertEqual(env[WORKER], "1")


if __name__ == "__main__":
    unittest.main()
