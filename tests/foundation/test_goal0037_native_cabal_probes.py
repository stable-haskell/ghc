# SPDX-License-Identifier: Apache-2.0
"""Run Cabal's compiler queries and compilation probes through the real driver."""
import ast
import os
import shutil
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc")).resolve()


class NativeCabalProbes(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.cwd = Path(tmp.name)
        self.env = {k: os.environ[k] for k in ("PATH", "GHC_JVM_GHC_LIBDIR") if k in os.environ}
        self.env.update(HOME=tmp.name, TMPDIR=tmp.name)
        # A native compiler may drive the assembler and linker. Calling
        # out to another ghc to build a module would invalidate self-hosting.
        shim = self.cwd / "ghc"
        shim.write_text('#!/bin/sh\necho invoked >> "$HOME/called"\nexit 99\n')
        shim.chmod(0o700)
        self.env["PATH"] = tmp.name + os.pathsep + self.env["PATH"]

    def probe(self, *args, success=True, wrap=True):
        argv = ["-package-env=-", *args] if wrap else list(args)
        r = subprocess.run([EXE, *argv], cwd=self.cwd,
                           env=self.env, capture_output=True, text=True, timeout=60)
        self.assertFalse((self.cwd / "called").exists())
        self.assertEqual(r.returncode == 0, success, r.stderr[-1300:])
        return r.stdout.strip()

    def test_regression_configure_compiles_c(self):
        # guessTarget used to treat Cabal's configuration C file as a module.
        (self.cwd / "probe.c").write_text("int f(void) { return 1; }\n")
        self.probe("-hide-all-packages", "-c", "probe.c", "-o", "probe.o", "-O1")
        self.assertGreater((self.cwd / "probe.o").stat().st_size, 0)

    def test_regression_cabal_queries(self):
        self.assertIn("Haskell2010", self.probe("--supported-languages").splitlines())
        info = dict(ast.literal_eval(self.probe("--info")))
        self.assertEqual(info["Project version"], self.probe("--numeric-version"))
        lib = Path(self.probe("--print-libdir", "-hide-all-packages", "-O1"))
        self.assertTrue((lib / "settings").is_file())
        self.assertTrue((lib / "package.conf.d").samefile(self.probe("--print-global-package-db")))

    def test_make_unit(self):
        (self.cwd / "Value.hs").write_text("module Value where\nentry :: Int\nentry = 42\n")
        self.probe("--make", "-c", "-this-unit-id", "probe", "Value.hs")
        for ext in ("hi", "o"):
            self.assertGreater((self.cwd / ("Value." + ext)).stat().st_size, 0)

    def test_cabal_library_registration_abi(self):
        oracle = os.environ.get("PINNED_GHC") or shutil.which("ghc")
        self.assertTrue(oracle and not EXE.samefile(oracle), "independent GHC required")
        for name, value in [("Alpha", 42), ("Beta", 17)]:
            (self.cwd / f"{name}.hs").write_text(
                f"module {name} where\nvalue :: Int\nvalue = {value}\n")
        unit = ["-this-unit-id", "probe-0.1", "-hidir", "interfaces"]
        self.probe("--make", "-c", *unit, "Alpha.hs", "Beta.hs")
        args = ["--abi-hash", *unit, "-iinterfaces"]
        results = []
        for names in (["Alpha"], ["Alpha", "Beta"], ["Beta", "Alpha"]):
            expected = subprocess.run([oracle, "-package-env=-", *args, *names],
                                      cwd=self.cwd, env=self.env, capture_output=True,
                                      check=True, text=True, timeout=30).stdout.strip()
            results.append(self.probe(*args, *names))
            self.assertEqual(results[-1], expected)
        self.assertEqual(len(set(results)), 3)
        for bad in (["Missing"], ["Alpha", "Missing"], ["-c", "Alpha"]):
            self.assertEqual(self.probe(*args, *bad, success=False), "")
        (self.cwd / "interfaces/Alpha.hi").write_bytes(b"truncated")
        self.assertEqual(self.probe(*args, "Alpha", success=False), "")

    def test_regression_cabal_response_file(self):
        (self.cwd / "Value.hs").write_text("module Value where\nentry :: Int\nentry = 42\n")
        (self.cwd / "options.rsp").write_text(
            '-package-env=-\n--make\n-c\n-odir "object files"\n-hidir "object files"\nValue.hs\n')
        self.probe("@options.rsp", wrap=False)
        self.assertTrue((self.cwd / "object files/Value.o").is_file())
        self.probe("@missing.rsp", wrap=False, success=False)
        (self.cwd / "options.rsp").write_text("-package-env=-\n--make\n--bad-flag\nValue.hs\n")
        self.probe("@options.rsp", wrap=False, success=False)
        self.assertFalse((self.cwd / "Value.o").exists())

    def test_refuse_bad_flag_or_source(self):
        self.probe("--print-libdir", "--bad-query-flag", success=False)
        (self.cwd / "Bad.hs").write_text('module Bad where\nx :: Int\nx = "wrong"\n')
        self.probe("-c", "Bad.hs", success=False)
        self.probe("-M", "-MF", success=False)
        self.assertFalse((self.cwd / "Bad.o").exists())
