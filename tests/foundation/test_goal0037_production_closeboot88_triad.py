#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 closeboot88: jvm/compiler retirement triad.

Regression: with no stage1 exe resolving, the default backend driver
used to fall back to the legacy ``java-compiler`` lane; an explicit
``java-compiler`` (incl. legacy-prefixed / legacy-env spellings) used
to select it. Positive (+): the default is now ``exe-ghc`` even when
the exe is absent, and every explicit exe-ghc selection resolves.
Negative (-): explicit Java selections refuse clearly through the
public resolver and both real CLIs (exit 2, nothing packaged), and a
missing exe fails closed at the real compiler need on the real jar
CLI route -- no fake success, no Java subprocess, no partial jar.
Behavioural only through public APIs/CLIs; writes only in temp dirs.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402

JAR_CLI = ROOT / "scripts/build_testsuite_closure_jar.py"
CLOSURE_CLI = ROOT / "scripts/build_testsuite_closure.py"
LEGACY_ENV = ("GHC_JVM_BACKEND_DRIVER", "GHC_JVM_USE_EXE_GHC", "GHC_JVM_EXE")


def clean_env(extra=None):
    env = {k: v for k, v in os.environ.items() if k not in LEGACY_ENV}
    env.update(extra or {})
    return env


def run_cli(script, args, env_extra=None):
    return subprocess.run(
        [sys.executable, str(script), *args],
        capture_output=True, text=True, timeout=120,
        env=clean_env(env_extra))


class Closeboot88TriadTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="closeboot88-")
        self.addCleanup(tmp.cleanup)
        self.tmp = Path(tmp.name)

    # Regression: exact pre-fix auto-fallback shape.
    def test_regression_default_never_falls_back_to_java(self):
        self.assertEqual(
            closure.resolve_backend_driver(None, env={}, exe=False), "exe-ghc")
        self.assertEqual(
            closure.resolve_backend_driver(None, env={}, exe=None), "exe-ghc")
        self.assertEqual(
            closure.resolve_backend_driver(env={}), "exe-ghc")

    # Positive (+): every explicit exe-ghc selection resolves.
    def test_positive_exe_ghc_selections(self):
        self.assertEqual(
            closure.resolve_backend_driver("exe-ghc", env={}), "exe-ghc")
        self.assertEqual(
            closure.resolve_backend_driver(
                None, env={"GHC_JVM_BACKEND_DRIVER": "exe-ghc"}), "exe-ghc")
        self.assertEqual(
            closure.resolve_backend_driver(
                None, env={"GHC_JVM_USE_EXE_GHC": "1"}), "exe-ghc")
        fake_exe = self.tmp / "ghc"
        fake_exe.write_text("not a compiler\n", encoding="utf-8")
        self.assertEqual(
            closure.resolve_exe_ghc(str(fake_exe), env={}), fake_exe)

    # Negative (-): explicit Java, incl. legacy prefix/env, refuses.
    def test_negative_explicit_java_refused_by_resolver(self):
        for explicit in ("java-compiler", "legacy-java-compiler",
                         "LEGACY-java-compiler", "java"):
            with self.subTest(explicit=explicit):
                with self.assertRaisesRegex(ValueError, "retired"):
                    closure.resolve_backend_driver(explicit, env={})
        with self.assertRaisesRegex(ValueError, "retired"):
            closure.resolve_backend_driver(
                None, env={"GHC_JVM_BACKEND_DRIVER": "java-compiler"})
        with self.assertRaisesRegex(ValueError, "retired"):
            closure.resolve_backend_driver(
                None, env={"GHC_JVM_USE_EXE_GHC": "0"})
        with self.assertRaisesRegex(ValueError, "unknown backend driver"):
            closure.resolve_backend_driver("wasm-gc", env={})
        with self.assertRaisesRegex(ValueError, "no stage1 exe:ghc"):
            closure.require_exe_ghc(
                "exe-ghc", explicit=str(self.tmp / "absent-ghc"), env={})

    def test_negative_java_refused_by_both_clis(self):
        build = self.tmp / "build"
        for script, args in (
                (JAR_CLI, ["--build-dir", str(build),
                           "--backend-driver", "java-compiler"]),
                (CLOSURE_CLI, ["--backend-driver", "legacy-java-compiler"])):
            with self.subTest(script=script.name):
                proc = run_cli(script, args)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn("retired", proc.stderr)
                self.assertIn("exe-ghc", proc.stderr)
        self.assertFalse(
            (build / "testsuite-closure/closure-archive.jar").exists())

    def test_negative_missing_exe_fails_at_real_need_via_jar_cli(self):
        # Real production route, default driver: fails closed at the
        # unified-producer need (never a Java fallback, never success).
        build = self.tmp / "build"
        proc = run_cli(JAR_CLI, ["--build-dir", str(build),
                                 "--exe", str(self.tmp / "absent-ghc")])
        self.assertNotEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("exe-ghc", proc.stderr)
        self.assertFalse(
            (build / "testsuite-closure/closure-archive.jar").exists())


if __name__ == "__main__":
    unittest.main()
