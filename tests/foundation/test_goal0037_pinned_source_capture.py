# SPDX-License-Identifier: Apache-2.0
"""Exercise source capture through the built driver, including IR resumption."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc")).resolve()


class PinnedSourceCapture(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.cwd = Path(tmp.name)
        self.env = {k: os.environ[k] for k in ("PATH", "GHC_JVM_GHC_LIBDIR") if k in os.environ}
        self.env.update(HOME=tmp.name, TMPDIR=tmp.name)
        self.assertTrue(EXE.is_file(), "build exe:ghc with mk/goal0037-stage12.mk")
        for tool in ("ghc", "java", "javac", "python", "python3"):
            path = self.cwd / tool
            path.write_text('#!/bin/sh\necho "$0" >> "$HOME/external"\nexit 99\n')
            path.chmod(0o700)
        self.env["PATH"] = tmp.name + os.pathsep + self.env["PATH"]

    def driver(self, *args, stdin=b"", success=True):
        result = subprocess.run([EXE, *args], cwd=self.cwd, env=self.env, input=stdin,
                                capture_output=True, timeout=45)
        self.assertFalse((self.cwd / "external").exists(), "external compiler invoked")
        self.assertEqual(result.returncode == 0, success, result.stderr[-1500:])
        return result

    def test_regression_language_pragma_and_graph(self):
        # The subset parser refused the pragma and the compiler rejected -i.
        lib = self.cwd / "imports" / "Nested"
        lib.mkdir(parents=True)
        (lib / "Value.hs").write_text("module Nested.Value where\nvalue :: Int\nvalue = 42\n")
        src = self.cwd / "Use.hs"
        original = ("{-# LANGUAGE BangPatterns #-}\nmodule Use where\n"
                    "import Nested.Value\nentry :: Int\nentry = let !x = value in x\n")
        src.write_text(original)
        self.driver("--target=jvm", "-O1", "-iimports", "-o", "use.jar", "Use.hs")
        self.assertTrue(zipfile.is_zipfile(self.cwd / "use.jar"))
        self.assertEqual(src.read_text(), original)
        for suffix in ("*.hi", "*.o", "*.hie"):
            self.assertEqual(list(self.cwd.rglob(suffix)), [])

    def test_real_suite_module_local_ordinals(self):
        # Independent top-level bindings and modules can reuse a name
        # with different reps. Both capture and the merged IR must lint.
        harness = ROOT / "benchmarks/harness/BenchmarkHarness.hs"
        for bench in ("fib", "collatz"):
            with self.subTest(bench=bench):
                src = ROOT / "benchmarks/suite/tier1" / bench / "Main.hs"
                ir = self.driver("--dump-bmstg", "-", "--entry", "main", "-O1",
                                 src, harness).stdout
                self.assertTrue(ir.startswith(b"BMSTG\x03\0\0"), ir[:80])
                self.assertIn(b"BenchmarkHarness", ir)
                truncated = self.driver("--from-bmstg", "-", "--to-target=jvm",
                                        stdin=ir[:-1], success=False)
                self.assertEqual(truncated.stdout, b"")

    def test_positive_serialized_stage(self):
        (self.cwd / "Value.hs").write_text(
            "{-# LANGUAGE NumericUnderscores #-}\nmodule Value where\nentry :: Int\nentry = 4_2\n")
        ir = self.driver("--dump-bmstg", "-", "Value.hs").stdout
        self.assertTrue(ir.startswith(b"BMSTG\x03\0\0"), ir[:80])
        jar = self.driver("--from-bmstg", "-", "--to-target=jvm", stdin=ir).stdout
        self.assertTrue(jar.startswith(b"PK"), jar[:80])

    def test_main_with_selected_entry_and_package_visibility(self):
        (self.cwd / "Main.hs").write_text("module Main where\nentry :: Int\nentry = 4_2\n")
        args = ["--target=jvm", "--entry", "entry", "-j2", "-O2",
                "-XNumericUnderscores", "-hide-all-packages"]
        error = self.driver(*args, "-o", "hidden.jar", "Main.hs", success=False)
        self.assertIn(b"Prelude", error.stderr)
        self.assertFalse((self.cwd / "hidden.jar").exists())
        self.driver(*args, "-package", "base", "-o", "main.jar", "Main.hs")
        self.assertTrue(zipfile.is_zipfile(self.cwd / "main.jar"))

    def test_negative_local_constructor_named_like_int(self):
        (self.cwd / "Fake.hs").write_text(
            "{-# LANGUAGE MagicHash #-}\nmodule Fake where\nimport GHC.Exts (Int#)\n"
            "data Fake = I# Int#\nentry :: Fake\nentry = I# 42#\n")
        error = self.driver("--target=jvm", "-o", "fake.jar", "Fake.hs", success=False)
        self.assertIn(b"entry right-hand side is not a function", error.stderr)
        self.assertFalse((self.cwd / "fake.jar").exists())

    def test_negative_type_error_does_not_fall_back(self):
        (self.cwd / "Bad.hs").write_text("module Bad where\nentry :: Bool\nentry = (42 :: Int)\n")
        result = self.driver("--target=jvm", "-o", "bad.jar", "Bad.hs", success=False)
        self.assertIn(b"GHC-", result.stderr)
        self.assertEqual(result.stdout, b"")
        self.assertFalse((self.cwd / "bad.jar").exists())
