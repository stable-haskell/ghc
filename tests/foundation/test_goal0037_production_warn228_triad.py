#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 production warn228 triad: real make-lane progress bytes.

Regression: an implicit link invocation (``-o`` with no ``--make``)
carrying a name-shadowing warning reached the golden compare with
the warning only -- stock GHC's ``[1 of 2] Compiling Main`` and
``[2 of 2] Linking`` progress bytes were missing.  Root cause was
in the real compiler, not the adapter: capture parsed a hard
``-v0`` ahead of the forwarded flags, so the pinned batch messager
(compilationProgressMsg gates on verbosity >= 1) never emitted.
Positive (+): the make link lane now prepends ``-v1`` ahead of
the forwarded flags (capture's quiet ``-v0`` base parses first,
explicit ``-v`` still wins last), emitting real Compiling lines
before the real diagnostic;
explicit ``--make`` and explicit ``-v1`` keep working, and the
adapter still aligns the link step on the implicit shape.
Negative (-): explicit ``-v0`` (including last-wins ``-v1 -v0``)
stays silent, compile-only and library captures keep the quiet
base, and unsupported verbosity spellings refuse fail-closed."""
from __future__ import annotations
import io, os, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]
SHADOW = ("{-# OPTIONS -fwarn-name-shadowing #-}\nmodule Main (main) where\n"
          "g = 42 - 1 where f -1 = -1\nmain :: IO ()\nmain = print g\n")
BLOB = (b"[1 of 1] Compiling Main ( Hello.hs, Hello.o )\n"
        b"Hello.hs:3:20: warning: [GHC-63397] [-Wname-shadowing]\n")
EXE, PROF = "/opt/ghc/bin/ghc", "/tmp/trial.sb"

class Cap:
    def __init__(self): self.buffer = io.BytesIO()

class ProductionWarn228Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="warn228-")
        self.addCleanup(tmp.cleanup); self.dir = Path(tmp.name)
        self.boot = self.dir / "boot.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir); (self.dir / "Hello.hs").write_text(SHADOW)
    def translate(self, args): return argv_mod.production_argv(list(args), self.boot)

    def test_regression_implicit_link_translates_to_make_entry(self):
        got = self.translate(["Hello.hs", "-o", "Hello.jar"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["--entry", "main", "Hello.hs", "-o", "Hello.jar"])
        self.assertNotIn("-c", got); self.assertNotIn("-v0", got)
    def test_positive_explicit_make_and_c_shapes_preserved(self):
        self.assertEqual(self.translate(["--make", "Hello.hs", "-o", "Hello.jar"])[5:],
                         ["--entry", "main", "Hello.hs", "-o", "Hello.jar"])
        got = self.translate(["--make", "-c", "Hello.hs"])
        self.assertEqual(got[5:], ["-c", "Hello.hs"]); self.assertNotIn("--entry", got)
    def test_positive_keep_progress_last_wins(self):
        full = [EXE, *self.translate(["Hello.hs", "-o", "Hello.jar"])]
        self.assertTrue(adapter._keep_make_progress(full))
        self.assertTrue(adapter._keep_make_progress([*full, "-v1"]))
        self.assertFalse(adapter._keep_make_progress([*full, "-v0"]))
        self.assertFalse(adapter._keep_make_progress([*full, "-v1", "-v0"]))
        self.assertTrue(adapter._keep_make_progress([*full, "-v0", "-v1"]))
    def test_regression_adapter_aligns_real_progress_implicit(self):
        full = [adapter.SANDBOX, "-f", PROF, EXE,
                *self.translate(["Hello.hs", "-o", "Hello.jar"])]
        proc = subprocess.CompletedProcess(list(full), 0, stdout=b"", stderr=BLOB)
        co, ce = Cap(), Cap()
        with mock.patch.object(adapter.subprocess, "run", return_value=proc), \
                mock.patch.object(sys, "stdout", co), \
                mock.patch.object(sys, "stderr", ce):
            self.assertEqual(adapter.run_compiler_and_forward(list(full), {}), 0)
        err = ce.buffer.getvalue()
        self.assertIn(b"[1 of 2] Compiling Main ( Hello.hs, Hello.o )", err)
        self.assertIn(b"warning:", err); self.assertIn(b"[2 of 2] Linking Hello", err)
        self.assertLess(err.index(b"Compiling Main"), err.index(b"warning:"))
        self.assertLess(err.index(b"warning:"), err.index(b"Linking"))
    def test_negative_v0_strips_progress_and_no_linking(self):
        full = [EXE, *self.translate(["-v0", "Hello.hs", "-o", "Hello.jar"])]
        proc = subprocess.CompletedProcess(list(full), 0, stdout=b"", stderr=BLOB)
        co, ce = Cap(), Cap()
        with mock.patch.object(adapter.subprocess, "run", return_value=proc), \
                mock.patch.object(sys, "stdout", co), \
                mock.patch.object(sys, "stderr", ce):
            self.assertEqual(adapter.run_compiler_and_forward(list(full), {}), 0)
        err = ce.buffer.getvalue()
        self.assertIn(b"warning:", err); self.assertNotIn(b"Compiling", err)
        self.assertNotIn(b"Linking", err)
    def test_positive_progress_base_chain_in_sources(self):
        capture = (ROOT / "native-hs/mstg/GHC/Driver/MstgCapture.hs").read_text(encoding="utf-8")
        self.assertIn('dynFlags = [optArg, "-no-link", "-v0"] ++ flags', capture)
        self.assertIn("captureWith Library", capture)
        self.assertIn("captureWith Executable", capture)
        self.assertIn("runCaptureWith Library", capture)
        self.assertNotIn("progressByDefault", capture)
        ghcd = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text(encoding="utf-8")
        self.assertNotIn("ccProgressByDefault", ghcd)
        self.assertEqual(ghcd.count('ccFrontendFlags = "-v1" : ccFrontendFlags cfg'), 1)
        self.assertIn("captureWith mode onLoadFailure", ghcd)
    def test_negative_unsupported_verbosity_refuses(self):
        for bad in ("-v4", "-v5", "-v00", "-v=1", "-v1x"):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate([bad, "Hello.hs", "-o", "Hello.jar"])
        with self.assertRaises(ValueError):
            self.translate(["-v0"])


class Warn228Compiler(InstalledCompilerFixture):
    def _source(self, land): (land / "Hello.hs").write_text(SHADOW)
    def _compile(self, land, args):
        cmd = argv_mod.production_argv(list(args), self.libexec / "boot.jar")
        result = self.compile(self.ghc, cmd, "Hello.jar", land)
        return result.stdout + result.stderr
    def test_regression_implicit_link_emits_real_compiling_before_warning(self):
        land = self.workdir("warn228impl"); self._source(land)
        merged = self._compile(land, ["Hello.hs", "-o", "Hello.jar"])
        self.assertIn(b"Compiling Main", merged); self.assertIn(b"shadows", merged)
        self.assertLess(merged.index(b"Compiling Main"), merged.index(b"warning:"))
    def test_positive_explicit_make_and_v1_emit_progress(self):
        for name, args in (("warn228make", ["--make", "Hello.hs", "-o", "Hello.jar"]),
                           ("warn228v1", ["-v1", "Hello.hs", "-o", "Hello.jar"])):
            with self.subTest(name=name):
                land = self.workdir(name); self._source(land)
                self.assertIn(b"Compiling Main", self._compile(land, args))
    def test_negative_v0_and_last_wins_stay_silent(self):
        for name, args in (("warn228v0", ["-v0", "Hello.hs", "-o", "Hello.jar"]),
                           ("warn228last", ["-v1", "-v0", "Hello.hs", "-o", "Hello.jar"])):
            with self.subTest(name=name):
                land = self.workdir(name); self._source(land)
                merged = self._compile(land, args)
                self.assertIn(b"shadows", merged); self.assertNotIn(b"Compiling", merged)


if __name__ == "__main__":
    unittest.main()
