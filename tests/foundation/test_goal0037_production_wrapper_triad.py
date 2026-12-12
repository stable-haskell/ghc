#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production wrapper triad: exe-ghc route in the target wrapper.

Regression: the runner accepts the real Pixel compiler
``<root>/stage1/ghc`` under ``GHC_JVM_BACKEND_DRIVER=exe-ghc``, but
``resolve_java`` demanded the legacy ``bin/jvm-unknown-java25-ghc``
plus ``libexec/ghc-jvm/jdk-home.txt`` layout and refused it.
Positive (+): exe-ghc resolves Java from the validated pinned
``JAVA_HOME`` (driver + ``GHC_JVM_EXE`` same-identity), the standalone
``-jar`` argv keeps sandbox/heap/RTS/native-access guarantees, and
the legacy recorded route still works when exe-ghc is not selected.
Negative (-): legacy layout under exe-ghc, identity mismatch,
missing/non-25/non-executable JAVA_HOME, script compilers, unknown
driver words and non-stage1 paths all refuse fail-closed with no
legacy fallback and no exec. Behavioural, real temp trees, exec mocked.
"""
from __future__ import annotations
import io, sys, tempfile, unittest, zipfile
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402
DRIVER = wrapper.BACKEND_DRIVER_ENV
MANIFEST = ("Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n"
            "Enable-Native-Access: ALL-UNNAMED\r\n\r\n")

def _exe(path: Path, magic: bytes = b"\xcf\xfa\xed\xfe") -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(magic + b"\0" * 32); path.chmod(0o755); return path

def _jdk(path: Path, version: str) -> Path:
    _exe(path / "bin/java")
    (path / "release").write_text(
        f'JAVA_VERSION="{version}"\nIMPLEMENTOR="Eclipse Temurin"\n'); return path

class ExecWitness(BaseException):
    pass

class Fixture(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="wrap43-"); self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.stage1 = _exe(self.dir / "goal0037/stage1/ghc")
        self.other = _exe(self.dir / "other/stage1/ghc")
        self.jdk = _jdk(self.dir / "jdk25", "25.0.3")
        self.jdk21 = _jdk(self.dir / "jdk21", "21.0.5")
        self.legacy = _exe(self.dir / "install/bin/jvm-unknown-java25-ghc")
        rec = self.legacy.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
        rec.parent.mkdir(parents=True, exist_ok=True); rec.write_text(str(self.jdk) + "\n")
        self.profile = self.dir / "runtime.sb"; self.profile.write_text("(version 1)\n")
        self.sandbox = _exe(self.dir / "sandbox-exec", b"\xcf\xfa\xed\xfe")
        self.target = self.dir / "T1"
        with zipfile.ZipFile(self.target, "w") as jar:
            jar.writestr("META-INF/MANIFEST.MF", MANIFEST)
    def env(self, **kw):
        base = {wrapper.COMPILER_ENV: str(self.stage1), DRIVER: "exe-ghc",
                wrapper.EXE_GHC_ENV: str(self.stage1), "JAVA_HOME": str(self.jdk),
                wrapper.PROFILE_ENV: str(self.profile)}
        base.update(kw); return {k: v for k, v in base.items() if v is not None}
    def run_main(self, env, args=("arg1", "+RTS", "-p", "-K8M", "-RTS")):
        execute = mock.patch.object(wrapper.os, "execve", side_effect=ExecWitness)
        err = io.StringIO()
        with mock.patch.object(wrapper, "SANDBOX_EXEC", str(self.sandbox)), \
             mock.patch.object(wrapper.sys, "platform", "darwin"), execute as ex, \
             redirect_stderr(err):
            try:
                code = wrapper.main([str(self.target), *args], env)
            except ExecWitness:
                code = "exec"
        return code, err.getvalue(), ex

class ExeGhcResolveTest(Fixture):
    def test_regression_stage1_ghc_accepted_via_java_home(self):
        self.assertEqual(wrapper.resolve_java(self.env()), self.jdk / "bin/java")
    def test_positive_legacy_route_unchanged_without_driver(self):
        for driver in (None, "java-compiler"):
            with self.subTest(driver=driver):
                env = {wrapper.COMPILER_ENV: str(self.legacy),
                       "JAVA_HOME": str(self.jdk21)}  # recorded home wins
                if driver is not None:
                    env[DRIVER] = driver
                self.assertEqual(wrapper.resolve_java(env), self.jdk / "bin/java")
    def test_negative_exe_ghc_never_falls_back_to_legacy(self):
        cases = [
            {wrapper.COMPILER_ENV: str(self.legacy), wrapper.EXE_GHC_ENV: str(self.legacy)},
            {wrapper.EXE_GHC_ENV: str(self.other)},
            {wrapper.EXE_GHC_ENV: None},
            {wrapper.COMPILER_ENV: str(self.dir / "stage1/nope/ghc")},
            {"JAVA_HOME": None}, {"JAVA_HOME": "relative/jdk"},
            {"JAVA_HOME": str(self.jdk21)}, {"JAVA_HOME": str(self.dir / "missing")},
            {DRIVER: "bogus"}, {DRIVER: " exe-ghc"},
        ]
        for kw in cases:
            with self.subTest(kw=list(kw)), self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(self.env(**kw))
    def test_negative_script_and_nonexecutable_compilers_refused(self):
        script = self.dir / "s/stage1/ghc"; script.parent.mkdir(parents=True)
        script.write_bytes(b"#!/bin/sh\n"); script.chmod(0o755)
        with self.assertRaises(wrapper.Refused):
            wrapper.resolve_java(self.env(**{wrapper.COMPILER_ENV: str(script),
                                             wrapper.EXE_GHC_ENV: str(script)}))
        self.stage1.chmod(0o644)
        with self.assertRaises(wrapper.Refused):
            wrapper.resolve_java(self.env())

class ExeGhcMainTest(Fixture):
    def test_positive_standalone_jar_argv_keeps_sandbox_and_flags(self):
        code, err, ex = self.run_main(self.env())
        self.assertEqual((code, err), ("exec", "")); ex.assert_called_once()
        path, argv, clean = ex.call_args.args
        self.assertEqual(path, str(self.sandbox))
        self.assertEqual(argv, [str(self.sandbox), "-f", str(self.profile),
                                str(self.jdk / "bin/java"), "-Xmx4g",
                                "-XX:ActiveProcessorCount=4",
                                "-Dghcjvm.rts.prof=true",
                                "-Dghcjvm.rts.stackLimit=1048576",
                                "-jar", str(self.target), "arg1"])
        self.assertNotIn("JAVA_HOME", clean)  # injection name never reaches guest
        self.assertEqual(clean[DRIVER], "exe-ghc")
    def test_positive_prim_bounds_marker_still_rides_before_jar(self):
        with zipfile.ZipFile(self.target, "a") as jar:
            jar.writestr(wrapper.PRIM_BOUNDS_MARKER, wrapper.PRIM_BOUNDS_MARKER_BYTES)
        code, _err, ex = self.run_main(self.env(), args=())
        self.assertEqual(code, "exec")
        argv = ex.call_args.args[1]
        self.assertEqual(argv[argv.index("-jar") - 1], wrapper.PRIM_BOUNDS_PROPERTY)
    def test_negative_refusals_return_2_without_exec(self):
        for kw in ({wrapper.EXE_GHC_ENV: str(self.other)}, {"JAVA_HOME": str(self.jdk21)},
                   {wrapper.COMPILER_ENV: str(self.legacy),
                    wrapper.EXE_GHC_ENV: str(self.legacy)}):
            with self.subTest(kw=list(kw)):
                code, err, ex = self.run_main(self.env(**kw), args=())
                self.assertEqual(code, 2); self.assertIn("UNSUPPORTED", err)
                ex.assert_not_called()

if __name__ == "__main__":
    unittest.main()
