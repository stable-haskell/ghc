#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w275): heap floor, RTS filter, response, stderr.
Regression (pre-fix): -Xmx1g rode both seams; Picked-up banner broke the
should_fail unwrap; @./ and @sub/../ response words refused; warm spawn
env inherited ambient JAVA_TOOL_OPTIONS. Positive: 4g defaults/overrides,
-K forward/-N2 drop, dot-form response + -package ride. Negative:
malformed/under-floor heaps, -M/-s/-t/-K0, cycles, -outputdir, foreign
-package refuse; diagnostics byte-identical. Stdlib only, fake warm pool.
"""
import os, sys, tempfile, types, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_target_wrapper as wrapper
ENV = wrapper.TARGET_JVM_HEAP_ENV
DIAG = b"Foo.hs:3:1: error: boom\n"
ENVELOPE = (b"frontend failed: ProcExit 1\n--- stderr ---\n" + DIAG +
            b"supervisor: tool-terminal si_code si_status 1 7\n"
            b"\n--- stdout ---\nCompiling Foo\n")
SEAMS = (wrapper.target_heap, adapter.resident_worker_heap)
ERRS = (wrapper.Refused, adapter.AdapterError)


class HeapTriad(unittest.TestCase):
    def test_regression_under_floor_refused(self):
        for flag in ("-Xmx1g", "-Xmx512m", "-Xmx2g", "-Xmx0", "-Xmx4"):
            for seam, err in zip(SEAMS, ERRS):
                with self.subTest(flag=flag), self.assertRaises(err):
                    seam({ENV: flag})
    def test_positive_default_and_overrides(self):
        for seam in SEAMS:
            self.assertEqual(seam({}), "-Xmx4g")
            self.assertEqual(seam({ENV: "  "}), "-Xmx4g")
            for flag in ("-Xmx4g", "-Xmx8g", "-Xmx4096m", "-Xmx4294967296"):
                self.assertEqual(seam({ENV: flag}), flag)
    def test_negative_malformed_refused(self):
        for flag in ("-Xmx", "-Xmxfoo", "-Xmx4.5g", "4g", "-Xms4g"):
            for seam, err in zip(SEAMS, ERRS):
                with self.subTest(flag=flag), self.assertRaises(err):
                    seam({ENV: flag})
class RtsEnvTriad(unittest.TestCase):
    def test_positive_k_forwards_n_dropped(self):
        opts, rest = wrapper.translate_rts_args(
            ["prog", "+RTS", "-K8k", "-N2", "-RTS", "tail"])
        self.assertEqual((opts, rest),
                         (["-Dghcjvm.rts.stackLimit=1024"], ["prog", "tail"]))
    def test_negative_controls_refused(self):
        for flag in ("-M10m", "-s", "-t", "-K0", "-N4"):
            with self.subTest(flag=flag), self.assertRaises(wrapper.Refused):
                wrapper.translate_rts_args(["+RTS", flag, "-RTS"])
    def test_negative_tool_options_stripped(self):
        clean = wrapper.child_environment(
            {"PATH": "/bin", "JAVA_TOOL_OPTIONS": "-Xmx512m",
             "JDK_JAVA_OPTIONS": "-Xmx1g", "_JAVA_OPTIONS": "-Xmx256m"})
        self.assertEqual(clean, {"PATH": "/bin"})
class ResponseTriad(unittest.TestCase):
    def setUp(self):
        self._cwd = os.getcwd()
        self.tmp = tempfile.TemporaryDirectory(prefix="w275-")
        self.addCleanup(self.tmp.cleanup)
        self.addCleanup(os.chdir, self._cwd)
        os.chdir(self.tmp.name)
        Path("sub").mkdir()
        Path("r.txt").write_text("-O1")
        Path("sub/r2.txt").write_text("-package containers")

    def _compile(self, word):
        return adapter.compile_arguments(
            ["--make", "-o", "out", "Main.hs", word])

    def test_regression_dot_forms_expand(self):
        for word in ("@r.txt", "@./r.txt", "@sub/../r.txt",
                     "@" + str(Path.cwd() / "r.txt")):
            with self.subTest(word=word):
                self.assertIn("-O1", self._compile(word))
    def test_positive_package_via_response(self):
        self.assertEqual(self._compile("@sub/r2.txt")[-2:],
                         ["-package", "containers"])
    def test_negative_cycle_outputdir_foreign_package(self):
        Path("self.txt").write_text("@self.txt")
        Path("od.txt").write_text("-outputdir stage")
        Path("bad.txt").write_text("-package boguspkg")
        for argv in (["@self.txt", ], ["@od.txt"], ["@bad.txt"]):
            with self.subTest(word=argv[0]), self.assertRaises(
                    adapter.AdapterError):
                self._compile(argv[0])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make", "-o", "out", "Main.hs",
                                       "-outputdir", "stage"])
class StderrTriad(unittest.TestCase):
    def test_regression_picked_up_unwraps(self):
        blob = b"Picked up JAVA_TOOL_OPTIONS: -Xmx512m\n" + ENVELOPE
        self.assertEqual(adapter.normalize_cli_stderr(blob), DIAG)
        self.assertEqual(adapter.forward_compiler_stderr(blob), DIAG)
        crlf = b"frontend failed: ProcExit 1\r\n--- stderr ---\r\n" + DIAG
        self.assertEqual(adapter.normalize_cli_stderr(crlf), DIAG)
    def test_negative_diag_byte_identical(self):
        diag = b"Foo.hs:1:1: error: mention --- stdout --- literally\n"
        self.assertEqual(adapter.forward_compiler_stderr(diag), diag)
        self.assertEqual(adapter.normalize_cli_stderr(diag), diag)
class WarmWorkerTriad(unittest.TestCase):
    def test_regression_spawn_env_blanks_traps(self):
        captured = {}

        class Pool:
            def __init__(self, worker_argv=None, env=None):
                captured["env"] = env
            def compile(self, argv, cwd, timeout_ms):
                return 0, "", ""
            def close(self): pass

        fake = types.ModuleType("testsuite_warm_worker")
        fake.WarmCompilerPool, fake.TIMEOUT_RC = Pool, 124
        fake.WarmWorkerError = type("WarmWorkerError", (Exception,), {})
        with tempfile.TemporaryDirectory(prefix="w275-w-") as tmp:
            root = Path(tmp)
            java = root / "jdk" / "bin" / "java"
            java.parent.mkdir(parents=True)
            java.write_text(""); java.chmod(0o755)
            jar = root / "worker.jar"; jar.write_text("")
            target = adapter.InstalledTarget(
                root / "bin" / "jvm-unknown-java25-ghc", root, root / "jdk",
                "9.14", "0" * 64, "0" * 64, "25.0.3")
            clean = {adapter.RESIDENT_WORKER_CLASSPATH_ENV: str(jar)}
            old = sys.modules.get("testsuite_warm_worker")
            sys.modules["testsuite_warm_worker"] = fake
            try:
                served = adapter._run_via_one_shot_worker(
                    ["-c", "Main.hs"], clean, target)
            finally:
                if old is None:
                    sys.modules.pop("testsuite_warm_worker", None)
                else:
                    sys.modules["testsuite_warm_worker"] = old
        self.assertEqual(served, (0, "", ""))
        for key in ("JAVA_TOOL_OPTIONS", "JDK_JAVA_OPTIONS",
                    "_JAVA_OPTIONS", "JAVA_OPTIONS"):
            self.assertEqual(captured["env"][key], "")


if __name__ == "__main__":
    unittest.main()
