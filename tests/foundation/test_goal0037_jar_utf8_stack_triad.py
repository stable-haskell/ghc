#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the ``JarWriter.decodeNameBytes`` stack overflow.

Regression: decoding a 17,387,607-byte ASCII entry name on the cold
installed route overflowed at ``+RTS -K64m -RTS`` (succeeded at
``-K512m``); the unit-level reproducer is
``native-hs/codegen/JarWriterUtf8StackCheck.hs``. This lane compiles
genuine upstream ``ioref001`` (``libraries/base/tests``) with the
installed ``exe:ghc``, upstream ``-rtsopts`` at compile time and
``+RTS -K64m -RTS`` at runtime, and compares stdout to the upstream
golden exactly.

Env: skip iff the ``G37_INSTALLED_GHC``/``G37_BOOT_JAR`` pair is
absent; ``GHC_SRC`` is then mandatory. On macOS compiles run under
``$GHC_JVM_TEST_COMPILER_PROFILE`` and jars under
``$GHC_JVM_TEST_RUNTIME_PROFILE`` (never an inline ``-p`` policy).
Children get a credentials-free allowlist env with ``JAVA_HOME``
set by this test to the JDK it runs.

Positive (+): ``ioref001`` without the compiler ``-K64m`` cap.
Negative (-): a corrupted copy (never the genuine source) refuses
fail-closed, stdout empty, and leaves no jar.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

TIMEOUT = 180
DIAG = ("-v0", "-fno-diagnostics-show-caret", "-fdiagnostics-color=never",
        "-fprint-error-index-links=never")
KEEP_ENV = ("HOME", "PATH", "TMPDIR", "LANG", "LC_ALL",
            "GHC_JVM_TEST_COMPILER_PROFILE", "GHC_JVM_TEST_RUNTIME_PROFILE")


def require(condition, message):
    if not condition:
        raise AssertionError(message)


class JarUtf8StackInstalledTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc_env = os.environ.get("G37_INSTALLED_GHC", "").strip()
        boot_env = os.environ.get("G37_BOOT_JAR", "").strip()
        if not ghc_env or not boot_env:
            raise unittest.SkipTest("needs G37_INSTALLED_GHC/G37_BOOT_JAR pair")
        src_env = os.environ.get("GHC_SRC", "").strip()
        require(src_env, "GHC_SRC mandatory on installed invocation")
        cls.ghc, cls.boot = Path(ghc_env), Path(boot_env)
        cls.upstream = Path(src_env) / "libraries/base/tests"
        require(cls.ghc.is_absolute() and cls.ghc.is_file()
                and os.access(cls.ghc, os.X_OK), f"installed ghc: {ghc_env}")
        require(cls.boot.is_absolute() and cls.boot.is_file(), f"boot: {boot_env}")
        for name in ("ioref001.hs", "ioref001.stdout"):
            require((cls.upstream / name).is_file(), f"upstream {name}")
        cls.compiler_profile = cls.runtime_profile = ""
        if sys.platform == "darwin":
            cls.compiler_profile = os.environ.get(
                "GHC_JVM_TEST_COMPILER_PROFILE", "").strip()
            cls.runtime_profile = os.environ.get(
                "GHC_JVM_TEST_RUNTIME_PROFILE", "").strip()
            require(Path(cls.compiler_profile).is_file(), "compiler profile (macOS)")
            require(Path(cls.runtime_profile).is_file(), "runtime profile (macOS)")
            require(Path("/usr/bin/sandbox-exec").is_file(), "sandbox-exec")
        java_home = os.environ.get("JAVA_HOME", "").strip()
        if java_home:
            java = Path(java_home) / "bin/java"
            home = Path(java_home)
        else:
            found = shutil.which("java")
            require(found, "java required (set JAVA_HOME)")
            java = Path(found)
            home = java.parent.parent
        require(java.is_file(), "java required (set JAVA_HOME)")
        cls.java = java
        cls.env = {k: os.environ[k] for k in KEEP_ENV if k in os.environ}
        cls.env["JAVA_HOME"] = str(home)

    def setUp(self):
        self._tmpdir = tempfile.TemporaryDirectory(prefix="jarutf8stack-")
        self.addCleanup(self._tmpdir.cleanup)
        self.root = Path(self._tmpdir.name).resolve()

    def land(self, name):
        path = self.root / name
        path.mkdir(parents=True)
        return path

    def compile_ioref(self, land, *, corrupt=False, capped=True):
        source = (self.upstream / "ioref001.hs").read_bytes()
        if corrupt:
            source += b"\nthis is not ((haskell\n"
        (land / "ioref001.hs").write_bytes(source)
        argv = [str(self.ghc)]
        if capped:
            argv.extend(("+RTS", "-K64m", "-RTS"))
        argv.extend(("--make", "--target=jvm", "--rts-abi=production",
                     "--boot-jar", str(self.boot), "ioref001.hs",
                     "-o", "ioref001.jar", "-O0", "-rtsopts", *DIAG))
        if sys.platform == "darwin":
            argv = ["/usr/bin/sandbox-exec", "-f", self.compiler_profile, *argv]
        return subprocess.run(argv, cwd=str(land), env=self.env,
                              capture_output=True, timeout=TIMEOUT)

    def run_jar(self, jar):
        argv = [str(self.java), "-Xmx2g", "-Xverify:all", "-jar", str(jar),
                "+RTS", "-K64m", "-RTS"]
        if sys.platform == "darwin":
            argv = ["/usr/bin/sandbox-exec", "-f", self.runtime_profile, *argv]
        return subprocess.run(argv, cwd=str(self.root), env=self.env,
                              capture_output=True, timeout=TIMEOUT)

    def assert_real_jar(self, jar):
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0, jar.name)
        self.assertEqual(jar.read_bytes()[:4], b"PK\x03\x04", jar.name)
        with zipfile.ZipFile(jar) as archive:
            self.assertIsNone(archive.testzip(), jar.name)
            names = archive.namelist()
            self.assertIn("META-INF/MANIFEST.MF", names)
            manifest = archive.read("META-INF/MANIFEST.MF").decode("utf-8", "replace")
            self.assertIn("Main-Class:", manifest)
            # Exact entry: a suffix match would also accept JarMain.class.
            self.assertIn("hs/main/Main.class", names)
            self.assertTrue(archive.read("hs/main/Main.class")
                            .startswith(b"\xca\xfe\xba\xbe"))
            for name in names:
                if name.endswith(".class"):
                    self.assertTrue(archive.read(name).startswith(b"\xca\xfe\xba\xbe"), name)

    def assert_runs_to_upstream_golden(self, land):
        self.assert_real_jar(land / "ioref001.jar")
        proc = self.run_jar(land / "ioref001.jar")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual(proc.stderr, b"")
        self.assertEqual(proc.stdout,
                         (self.upstream / "ioref001.stdout").read_bytes())

    def test_regression_k64m_cold_route_ioref001(self):
        land = self.land("capped")
        proc = self.compile_ioref(land, capped=True)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual((proc.stdout, proc.stderr), (b"", b""))
        self.assert_runs_to_upstream_golden(land)

    def test_positive_ioref001_without_cap(self):
        land = self.land("uncapped")
        proc = self.compile_ioref(land, capped=False)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual((proc.stdout, proc.stderr), (b"", b""))
        self.assert_runs_to_upstream_golden(land)

    def test_negative_corrupt_source_fails_closed_no_jar(self):
        land = self.land("corrupt")
        proc = self.compile_ioref(land, corrupt=True, capped=True)
        self.assertNotEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual(proc.stdout, b"")
        self.assertEqual(sorted(land.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
