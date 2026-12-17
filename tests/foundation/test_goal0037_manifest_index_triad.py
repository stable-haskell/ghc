#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for synthetic-row membership in ``planManifest``.

Regression: upstream ``barton-mangler-bug`` (``Expected.hs`` carries
5000 Float pairs) timed out in the manifests phase of the installed
production compile; it now compiles to a genuine jar whose run
stdout equals the upstream golden exactly. Positive (+): a small
genuine program with declared bindings and a string literal
compiles and runs to its exact stdout. Negative (-): a corrupted
copy (never the genuine source) refuses fail-closed and leaves no
jar. Env: skip iff the ``G37_INSTALLED_GHC``/``G37_BOOT_JAR`` pair
is absent; ``GHC_SRC`` is then mandatory. On macOS compiles run
under ``$GHC_JVM_TEST_COMPILER_PROFILE`` and jars under
``$GHC_JVM_TEST_RUNTIME_PROFILE``. Children get a credentials-free
allowlist env with ``JAVA_HOME`` set by this test to its JDK.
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

COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 180
DIAG = ("-v0", "-fno-diagnostics-show-caret", "-fdiagnostics-color=never",
        "-fprint-error-index-links=never")
KEEP_ENV = ("HOME", "PATH", "TMPDIR", "LANG", "LC_ALL",
            "GHC_JVM_TEST_COMPILER_PROFILE", "GHC_JVM_TEST_RUNTIME_PROFILE")
BARTON_FILES = ("Basic.hs", "Expected.hs", "Main.hs", "Physical.hs",
                "Plot.lhs", "PlotExample.lhs", "TypesettingTricks.hs")
SMALL_MAIN = (
    "module Main where\n"
    "greeting :: String\n"
    "greeting = \"manifest-ok\"\n"
    "main :: IO ()\n"
    "main = putStrLn greeting\n"
)


def require(condition, message):
    if not condition:
        raise AssertionError(message)


class ManifestIndexTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc_env = os.environ.get("G37_INSTALLED_GHC", "").strip()
        boot_env = os.environ.get("G37_BOOT_JAR", "").strip()
        if not ghc_env and not boot_env:
            raise unittest.SkipTest("needs G37_INSTALLED_GHC/G37_BOOT_JAR pair")
        src_env = os.environ.get("GHC_SRC", "").strip()
        require(src_env, "GHC_SRC mandatory on installed invocation")
        cls.ghc, cls.boot = Path(ghc_env), Path(boot_env)
        cls.upstream = (Path(src_env) / "testsuite/tests/programs"
                        / "barton-mangler-bug")
        require(cls.ghc.is_absolute() and cls.ghc.is_file()
                and os.access(cls.ghc, os.X_OK), f"installed ghc: {ghc_env}")
        require(cls.boot.is_absolute() and cls.boot.is_file(), "boot jar")
        for name in (*BARTON_FILES, "barton-mangler-bug.stdout"):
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
        self._tmpdir = tempfile.TemporaryDirectory(prefix="manifest-index-")
        self.addCleanup(self._tmpdir.cleanup)
        self.root = Path(self._tmpdir.name).resolve()

    def land(self, name):
        path = self.root / name
        path.mkdir(parents=True)
        return path

    def compile_land(self, land, entry, jar_name, timeout):
        argv = [str(self.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar", str(self.boot),
                entry, "-o", jar_name, "-O0", *DIAG]
        if sys.platform == "darwin":
            argv = ["/usr/bin/sandbox-exec", "-f",
                    self.compiler_profile, *argv]
        return subprocess.run(argv, cwd=str(land), env=self.env,
                              capture_output=True, timeout=timeout)

    def compile_barton(self, land, *, corrupt=False):
        for name in BARTON_FILES:
            data = (self.upstream / name).read_bytes()
            if corrupt and name == "Main.hs":
                data += b"\nthis is not ((haskell\n"
            (land / name).write_bytes(data)
        return self.compile_land(land, "Main.hs", "barton.jar",
                                 COMPILE_TIMEOUT)

    def run_jar(self, jar):
        argv = [str(self.java), "-Xmx640m", "-XX:ActiveProcessorCount=2",
                "-Xverify:all", "-jar", str(jar)]
        if sys.platform == "darwin":
            argv = ["/usr/bin/sandbox-exec", "-f",
                    self.runtime_profile, *argv]
        return subprocess.run(argv, cwd=str(self.root), env=self.env,
                              capture_output=True, timeout=RUN_TIMEOUT)

    def assert_real_jar(self, jar):
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0, jar.name)
        self.assertEqual(jar.read_bytes()[:4], b"PK\x03\x04", jar.name)
        with zipfile.ZipFile(jar) as archive:
            self.assertIsNone(archive.testzip(), jar.name)
            names = archive.namelist()
            self.assertIn("META-INF/MANIFEST.MF", names)
            manifest = archive.read("META-INF/MANIFEST.MF").decode(
                "utf-8", "replace")
            self.assertIn("Main-Class:", manifest)
            self.assertIn("hs/main/Main.class", names)
            for name in names:
                if name.endswith(".class"):
                    self.assertTrue(
                        archive.read(name).startswith(b"\xca\xfe\xba\xbe"),
                        name)

    def test_regression_barton_multimod_runs_to_golden(self):
        land = self.land("barton")
        proc = self.compile_barton(land)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assert_real_jar(land / "barton.jar")
        out = self.run_jar(land / "barton.jar")
        self.assertEqual(out.returncode, 0, out.stderr[-2000:])
        self.assertEqual(out.stderr, b"")
        self.assertEqual(out.stdout,
                         (self.upstream
                          / "barton-mangler-bug.stdout").read_bytes())

    def test_positive_small_declared_string_program(self):
        land = self.land("small")
        (land / "Main.hs").write_text(SMALL_MAIN, encoding="utf-8")
        proc = self.compile_land(land, "Main.hs", "prog.jar", COMPILE_TIMEOUT)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assert_real_jar(land / "prog.jar")
        out = self.run_jar(land / "prog.jar")
        self.assertEqual(out.returncode, 0, out.stderr[-2000:])
        self.assertEqual(out.stderr, b"")
        self.assertEqual(out.stdout, b"manifest-ok\n")

    def test_negative_corrupt_barton_copy_no_jar(self):
        land = self.land("corrupt")
        proc = self.compile_barton(land, corrupt=True)
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        self.assertIn(b"parse error", proc.stderr)
        self.assertEqual(sorted(land.rglob("*.jar")), [])


if __name__ == "__main__":
    unittest.main()
