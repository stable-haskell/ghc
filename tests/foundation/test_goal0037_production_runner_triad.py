#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: production ``exe-ghc`` routing in the runner.

Explicit ``GHC_JVM_BACKEND_DRIVER=exe-ghc`` on a jar target
(``temurin-jar``/``graal-jar``) with ``--hc`` naming the testsuite
compiler adapter must probe through that caller-bound adapter with
``GHC_JVM_TEST_COMPILER`` naming the absolute stage1 ``ghc`` exe --
exactly the path in ``GHC_JVM_EXE``.  A mismatched exe refuses
fail-closed before any adapter invocation (never a stale installed
prefix fallback); native targets ignore the jar routing entirely.
External probes are mocked at the ``subprocess.run`` boundary.
"""
import importlib.util, os, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
REPO = Path(__file__).resolve().parents[2]
spec = importlib.util.spec_from_file_location(
    "run_upstream_runtests_pixrunnercheck41",
    REPO / "scripts" / "run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
DRIVER = "GHC_JVM_" + "BACKEND_DRIVER"
TEST_COMPILER = "GHC_JVM_" + "TEST_COMPILER"
EXE = "GHC_JVM_" + "EXE"
ADAPTER_NAME = "ghc_testsuite_compiler_adapter.py"
INFO = ('[("Project version","9.14"),'
        '("target platform string","jvm-unknown-java25"),'
        '("target os string","java"),("target arch string","jvm"),'
        '("target word size in bits","64"),'
        '("Have native code generator","NO"),'
        '("Have interpreter","NO"),("target has RTS linker","NO"),'
        '("Tables next to code","NO"),("Leading underscore","YES")]')

def _router(hc, adapter, seen):
    def fake(argv, **kwargs):
        if list(argv[:2]) == [hc, "--info"]:
            return subprocess.CompletedProcess(argv, 2, "", "unrecognized arguments: --info")
        if list(argv[:3]) == [sys.executable, "-B", adapter]:
            if argv[-1] == "--numeric-version":
                return subprocess.CompletedProcess(argv, 0, "9.14.1\n", "")
            seen.append((list(argv), dict(kwargs.get("env") or {})))
            return subprocess.CompletedProcess(argv, 0, INFO, "")
        raise AssertionError("unexpected probe argv: %r" % (argv,))
    return fake

class ExeGhcProductionRunnerTriadTest(unittest.TestCase):
    def _setup(self, tmp, exe):
        root = Path(tmp); adapter = root / ADAPTER_NAME
        adapter.write_text("#!/usr/bin/env python3\n", encoding="utf-8")
        compiler = root / "stage1" / "ghc"
        compiler.parent.mkdir()
        compiler.write_bytes(b"\x7fELF")
        compiler.chmod(0o755)
        self.boot = root / "boot.jar"
        self.boot.write_bytes(b"PK")
        return str(adapter), str(compiler), str(exe)
    def _env(self, stage1, exe):
        return {DRIVER: "exe-ghc", TEST_COMPILER: stage1, EXE: exe,
                "GHC_JVM_PRODUCTION_BOOT_JAR": str(self.boot)}
    def _probe(self, adapter, target, stage1, exe, seen):
        with mock.patch.dict(os.environ, self._env(stage1, exe)), \
                mock.patch.object(runner.subprocess, "run", _router(adapter, adapter, seen)):
            return runner.probe_compiler_for_target(adapter, target, sys.executable)

    def test_positive_probe_routes_to_caller_adapter_with_stage1_exe(self):
        # Regression + positive: adapter --hc, exe-ghc driver, and the
        # stage1 exe in both env keys probe through the caller-bound
        # adapter; no installed-prefix path is substituted.
        for target in ("temurin-jar", "graal-jar"):
            with self.subTest(target=target), tempfile.TemporaryDirectory() as tmp:
                adapter, stage1, exe = self._setup(tmp, Path(tmp) / "stage1" / "ghc")
                seen = []; facts = self._probe(adapter, target, stage1, exe, seen)
                self.assertEqual(facts["platform"], "jvm-unknown-java25")
                self.assertEqual(seen[0][0], [sys.executable, "-B", adapter, "--info"])
                env = seen[0][1]
                self.assertEqual(env[DRIVER], "exe-ghc")
                self.assertEqual(env[TEST_COMPILER], stage1)
                self.assertEqual(env[EXE], exe)
                self.assertNotIn("jvm-unknown-java25-ghc", env[TEST_COMPILER])
                self.assertEqual(runner.resolve_test_hc(adapter, target, sys.executable),
                                 "%s -B %s" % (sys.executable, adapter))

    def test_negative_mismatched_exe_refused_before_adapter(self):
        # Negative: GHC_JVM_EXE naming a different exe than the bound
        # compiler refuses fail-closed; the adapter is never probed.
        for target in ("temurin-jar", "graal-jar"):
            with self.subTest(target=target), tempfile.TemporaryDirectory() as tmp:
                adapter, stage1, exe = self._setup(
                    tmp, Path(tmp) / "stale-install" / "bin" / "ghc")
                seen = []
                with self.assertRaises(SystemExit) as ctx:
                    self._probe(adapter, target, stage1, exe, seen)
                self.assertEqual(seen, [])
                msg = str(ctx.exception)
                self.assertTrue(EXE in msg or "exe-ghc" in msg, msg)

    def test_native_unaffected_by_exe_ghc_env(self):
        # Native targets keep their exact --hc and direct-probe failure
        # even under exe-ghc env with a mismatched exe: no adapter route.
        with tempfile.TemporaryDirectory() as tmp:
            adapter, stage1, exe = self._setup(tmp, Path(tmp) / "elsewhere" / "ghc")
            seen = []
            with self.assertRaises(SystemExit) as ctx:
                self._probe(adapter, "stock", stage1, exe, seen)
            self.assertEqual(seen, [])
            self.assertIn("unrecognized arguments", str(ctx.exception))
            self.assertEqual(runner.resolve_test_hc(adapter, "stock", sys.executable), adapter)

if __name__ == "__main__":
    unittest.main()
