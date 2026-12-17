#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: unified warm Pixel daemon injection seam.

Regression: on the translated sandboxed production shape with
``GHC_JVM_PIXEL_DAEMON=1`` + a runner-pinned endpoint, a warm-pool
result is forwarded through the identical merged/split handling
(exact bytes, exit code) and a submitted request is never replayed
cold; ``None`` (never submitted) keeps the cold subprocess.
Positive (+): split and merged (`--testsuite-auto-link` joined)
results; runner eligibility on both jar lanes.
Negative (-): daemon off / head shape never call the pool; cold env
carries no ``GHC_JVM_PIXEL_*`` key; a broker ``OSError`` fails closed
with no cold replay; stale endpoint/timing never survive stripping.
"""
import contextlib
import importlib.util
import os
import subprocess
import sys
import tempfile
import types
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


adapter = _load("ghc_testsuite_compiler_adapter")
runner = _load("run_upstream_runtests")

FAKE_PIXEL = r'''
import os, subprocess
def run_pixel_request(argv, env, merged):
    with open(os.environ["FAKE_PIXEL_LOG"], "a") as fh:
        fh.write("merged=%s daemon=%s endpoint=%s\n" % (
            merged, env.get("GHC_JVM_PIXEL_DAEMON", ""),
            env.get("GHC_JVM_PIXEL_ENDPOINT", "")))
    mode = os.environ.get("FAKE_PIXEL_MODE", "result")
    if mode == "none":
        return None
    if mode == "raise":
        raise OSError("broker boom")
    if merged:
        return subprocess.CompletedProcess(argv, 5, b"PIXEL-MERGED\n", b"")
    return subprocess.CompletedProcess(argv, 3, b"PIXEL-OUT\n", b"PIXEL-ERR\n")
'''
FAKE_COMPILER = r'''
import os, sys
keys = sorted(k for k in os.environ if k.startswith("GHC_JVM_PIXEL_"))
open(os.environ["FAKE_MARKER"], "w").write(",".join(keys))
sys.stdout.write("COLD-OUT\n"); sys.stderr.write("COLD-ERR\n")
sys.exit(int(os.environ.get("FAKE_RC", "0")))
'''
FAKE_SANDBOX = "import os, sys\nos.execv(sys.argv[3], sys.argv[3:])\n"
DRIVER = r'''
import os, sys
sys.path.insert(0, sys.argv[2]); sys.path.insert(0, sys.argv[1])
import ghc_testsuite_compiler_adapter as adapter
fake, sandbox = sys.argv[3], sys.argv[4]
prod = ["--make", "--target=jvm", "--rts-abi=production",
        "--boot-jar", "boot.jar", "Sample.hs"]
shape = os.environ.get("FAKE_SHAPE", "split")
if shape == "merged":
    prod.append("--testsuite-auto-link")
argv = [fake, *prod] if shape == "head" else [sandbox, "-f", "profile.sb", fake, *prod]
sys.exit(adapter.run_compiler_and_forward(argv, dict(os.environ)))
'''
LIVE_PIXEL = {"GHC_JVM_PIXEL_DAEMON": "1",
              "GHC_JVM_PIXEL_ENDPOINT": "/tmp/pixel-test.sock"}


class AdapterSeam(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="pixel-seam-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        for name, body in (("pixel_daemon.py", FAKE_PIXEL),
                           ("fake_compiler.py", FAKE_COMPILER),
                           ("fake_sandbox.py", FAKE_SANDBOX),
                           ("driver.py", DRIVER)):
            path = self.dir / name
            path.write_text("#!%s\n%s" % (sys.executable, body)
                            if name != "pixel_daemon.py" and name != "driver.py"
                            else body)
            if name.startswith("fake_"):
                path.chmod(0o755)
        self.log = self.dir / "pixel.log"
        self.marker = self.dir / "cold.marker"

    def run_driver(self, shape="split", mode="result", pixel=None, joined=False):
        env = {"PATH": os.environ.get("PATH", "/usr/bin:/bin"),
               "FAKE_SHAPE": shape, "FAKE_PIXEL_MODE": mode,
               "FAKE_PIXEL_LOG": str(self.log), "FAKE_MARKER": str(self.marker)}
        env.update(LIVE_PIXEL if pixel is None else pixel)
        argv = [sys.executable, str(self.dir / "driver.py"), str(self.dir),
                str(SCRIPTS), str(self.dir / "fake_compiler.py"),
                str(self.dir / "fake_sandbox.py")]
        kw = dict(env=env, timeout=30, cwd=self.dir)
        if joined:
            return subprocess.run(argv, stdout=subprocess.PIPE,
                                  stderr=subprocess.STDOUT, **kw)
        return subprocess.run(argv, capture_output=True, **kw)

    def test_regression_split_result_forwarded_exactly(self):
        r = self.run_driver()
        self.assertEqual(r.returncode, 3)
        self.assertEqual(r.stdout, b"PIXEL-OUT\n")
        self.assertEqual(r.stderr, b"PIXEL-ERR\n")
        self.assertFalse(self.marker.exists())  # never replayed cold
        self.assertIn("merged=False", self.log.read_text())

    def test_positive_merged_result_forwarded_exactly(self):
        r = self.run_driver(shape="merged", joined=True)
        self.assertEqual(r.returncode, 5)
        self.assertEqual(r.stdout, b"PIXEL-MERGED\n")
        self.assertFalse(self.marker.exists())
        self.assertIn("merged=True", self.log.read_text())

    def test_positive_none_keeps_cold_on_stripped_env(self):
        r = self.run_driver(mode="none")
        self.assertEqual(r.returncode, 0)
        self.assertEqual(r.stdout, b"COLD-OUT\n")
        self.assertEqual(self.marker.read_text(), "")  # no pixel leak

    def test_negative_daemon_off_never_calls_pool(self):
        r = self.run_driver(pixel={"GHC_JVM_PIXEL_ENDPOINT": "/tmp/x.sock"})
        self.assertEqual(r.returncode, 0)
        self.assertFalse(self.log.exists())
        self.assertEqual(self.marker.read_text(), "")

    def test_negative_head_shape_never_calls_pool(self):
        r = self.run_driver(shape="head")
        self.assertEqual(r.returncode, 0)
        self.assertFalse(self.log.exists())
        self.assertEqual(self.marker.read_text(), "")

    def test_negative_broker_oserror_fails_closed_no_replay(self):
        r = self.run_driver(mode="raise")
        self.assertNotEqual(r.returncode, 0)
        self.assertTrue(self.log.exists())       # submitted once ...
        self.assertFalse(self.marker.exists())   # ... never replayed


class EnvSeam(unittest.TestCase):
    def test_compiler_environment_strips_all_pixel_keys(self):
        target = object.__new__(adapter.NativeTarget)
        clean = adapter.compiler_environment(
            {"GHC_JVM_PIXEL_ENDPOINT": "stale", "GHC_JVM_PIXEL_DAEMON": "1",
             "KEEP_ME": "yes"}, target)
        self.assertEqual(clean["KEEP_ME"], "yes")
        self.assertFalse(any(k.startswith("GHC_JVM_PIXEL_") for k in clean))

    def test_pixel_request_env_reattaches_only_live_keys(self):
        clean = {"KEEP": "1", "GHC_JVM_PIXEL_ENDPOINT": "stale",
                 "GHCJVM_TESTSUITE_BMSTG_ENABLE": "1"}
        out = adapter._pixel_request_env(clean, {
            "GHC_JVM_PIXEL_DAEMON": "1", "GHC_JVM_PIXEL_ENDPOINT": "/fresh.sock",
            "GHC_JVM_PIXEL_TIMING": "relative.log"})
        self.assertEqual(out["GHC_JVM_PIXEL_ENDPOINT"], "/fresh.sock")
        self.assertNotIn("GHC_JVM_PIXEL_TIMING", out)  # must be absolute
        self.assertEqual(out["GHCJVM_TESTSUITE_BMSTG_ENABLE"], "1")
        self.assertEqual(clean["GHC_JVM_PIXEL_ENDPOINT"], "stale")  # untouched
        out2 = adapter._pixel_request_env(clean, {
            "GHC_JVM_PIXEL_TIMING": "/abs/timing.log"})
        self.assertEqual(out2["GHC_JVM_PIXEL_TIMING"], "/abs/timing.log")


class RunnerSeam(unittest.TestCase):
    def args(self, target="temurin-jar", dry_run=False):
        return types.SimpleNamespace(target=target, dry_run=dry_run, hc="hc.py")

    def test_eligibility_matrix(self):
        live = {"GHC_JVM_PIXEL_DAEMON": "1"}
        self.assertTrue(runner._pixel_pool_eligible(
            self.args("temurin-jar"), live, "/exe/ghc"))
        self.assertTrue(runner._pixel_pool_eligible(
            self.args("graal-jar"), live, "/exe/ghc"))
        self.assertFalse(runner._pixel_pool_eligible(
            self.args(dry_run=True), live, "/exe/ghc"))
        self.assertFalse(runner._pixel_pool_eligible(
            self.args("temurin-ncg"), live, "/exe/ghc"))
        self.assertFalse(runner._pixel_pool_eligible(
            self.args(), live, None))
        self.assertFalse(runner._pixel_pool_eligible(
            self.args(), {"GHC_JVM_PIXEL_DAEMON": "true"}, "/exe/ghc"))

    def _install_fake_pool(self, fail=False):
        seen = {}

        @contextlib.contextmanager
        def managed_pixel_pool(args, env):
            seen["env"] = dict(env)
            if fail:
                raise OSError("pool boom")
            yield {**env, "GHC_JVM_PIXEL_ENDPOINT": "/fresh.sock"}

        fake = types.ModuleType("pixel_daemon")
        fake.managed_pixel_pool = managed_pixel_pool
        old = sys.modules.get("pixel_daemon")
        sys.modules["pixel_daemon"] = fake
        self.addCleanup(lambda: sys.modules.__setitem__("pixel_daemon", old)
                        if old is not None else sys.modules.pop("pixel_daemon", None))
        return seen

    def test_pool_yields_fresh_endpoint_over_stale(self):
        seen = self._install_fake_pool()
        env = {"GHC_JVM_PIXEL_DAEMON": "1",
               "GHC_JVM_PIXEL_ENDPOINT": "/stale.sock",
               "GHC_JVM_PIXEL_FOO": "x", "GHC_JVM_PIXEL_TIMING": "/abs/t.log",
               "KEEP": "1"}
        with runner._managed_pixel_pool(self.args(), env, "/exe/ghc") as out:
            self.assertEqual(out["GHC_JVM_PIXEL_ENDPOINT"], "/fresh.sock")
        self.assertNotIn("GHC_JVM_PIXEL_ENDPOINT", seen["env"])
        self.assertNotIn("GHC_JVM_PIXEL_FOO", seen["env"])
        self.assertEqual(seen["env"]["GHC_JVM_PIXEL_DAEMON"], "1")
        self.assertEqual(seen["env"]["GHC_JVM_PIXEL_TIMING"], "/abs/t.log")
        self.assertEqual(env["GHC_JVM_PIXEL_ENDPOINT"], "/stale.sock")

    def test_ineligible_and_pool_failure_use_stripped_cold_env(self):
        seen = self._install_fake_pool()
        env = {"GHC_JVM_PIXEL_DAEMON": "1", "GHC_JVM_PIXEL_ENDPOINT": "/stale.sock",
               "GHC_JVM_PIXEL_TIMING": "/abs/t.log"}
        with runner._managed_pixel_pool(self.args(dry_run=True), env, "/exe/ghc") as out:
            self.assertFalse(any(k.startswith("GHC_JVM_PIXEL_") for k in out))
        self.assertEqual(seen, {})  # pool never entered
        self._install_fake_pool(fail=True)
        with runner._managed_pixel_pool(self.args(), env, "/exe/ghc") as out:
            self.assertNotIn("GHC_JVM_PIXEL_ENDPOINT", out)  # cold, no stale


if __name__ == "__main__":
    unittest.main()
