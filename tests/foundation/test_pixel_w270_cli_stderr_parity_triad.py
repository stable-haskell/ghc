#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w270-04): should_fail usage-banner/stderr parity.

Pixel ``should_fail`` rows compare stderr byte-for-byte against GHC
goldens (``ghc: unrecognised flag: X`` + ``Usage:`` trailer, exit 1).
The Java drivers answered unknown options with seam chrome
(``jvm-unknown-java25-ghc-java: unknown option: X`` + long lowercase
``usage:`` dump / ``ghc-jvm-compiler: unknown option X`` + Main usage
line, exit 2), so unrecognised-flag goldens (T17045b/T20200loop/
T22315a-class shapes, top banner clusters in testsuite-pixel-normal)
could never match. Fix: SourceDriver's three unknown-option sites
(joined ``-o``, bad ``-p``, generic dash) and Main's emit GHC's banner
exit 1; the adapter translates the same owned shapes and remaps exit
2 -> 1. Other usage refusals keep exit 2; no golden/oracle changes.
Regression: pre-fix adapter (git show) forwards blobs unchanged.
Positive (+): blobs -> pinned GHC banner (cold + worker, exit 1).
Negative (-): bare usage chrome, internal errors, near-misses and
American spellings pass through untouched at exit 2.
"""
from __future__ import annotations
import importlib.util as _ilu
import io
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
import ghc_testsuite_compiler_adapter as adapter  # noqa: E402
import pixel_pkg_and_banner_compat as compat  # noqa: E402

PRE_FIX = "d0037d230c111d0b39a40870e852ad68bc0021cd"
TRAILER = "Usage: For basic information, try the `--help' option."
SD_BLOB = (b"jvm-unknown-java25-ghc-java: unknown option: --frobnicate\n"
           b"usage: jvm-unknown-java25-ghc-java [--help] [-o OUT]\n")
SD_PROF = (b"jvm-unknown-java25-ghc-java: unknown profiling option: -pfoo"
           b" (want -prof, -px)\nusage: jvm-unknown-java25-ghc-java x\n")
MAIN_BLOB = (b"ghc-jvm-compiler: unknown option --frobnicate\n"
             b"usage: ghcjvm.compiler.Main [--require-entry] --jar O D\n")
BANNER = (compat.unknown_flag_banner("--frobnicate") + "\n").encode()


def _load_at(rev, rel, name):
    src = subprocess.run(["git", "show", f"{rev}:{rel}"], cwd=ROOT,
                         capture_output=True, check=True).stdout
    p = Path(tempfile.mkdtemp()) / (name + ".py")
    p.write_bytes(src)
    spec = _ilu.spec_from_file_location(name, p)
    mod = _ilu.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod

def _fake(tmp, err, rc):
    f = Path(tmp) / "hc"
    q = err.decode().replace("'", "'\\''")
    f.write_text(f"#!/bin/sh\nprintf '%s' '{q}' >&2\nexit {rc}\n")
    f.chmod(0o755); return str(f)
def _forward(fake, argv=("-c", "M.hs")):
    out, err = io.BytesIO(), io.BytesIO()
    with mock.patch.object(sys, "stdout", SimpleNamespace(buffer=out)):
        with mock.patch.object(sys, "stderr", SimpleNamespace(buffer=err)):
            rc = adapter.run_compiler_and_forward([fake, *argv], {})
    return rc, out.getvalue(), err.getvalue()
class Regression(unittest.TestCase):
    def test_prefix_adapter_forwards_java_usage_chrome(self):
        old = _load_at(PRE_FIX, "scripts/ghc_testsuite_compiler_adapter.py",
                       "w270_old_adapter")
        for blob in (SD_BLOB, MAIN_BLOB):
            self.assertEqual(old.forward_compiler_stderr(blob), blob)
class Positive(unittest.TestCase):
    def test_blobs_translate_to_ghc_banner(self):
        self.assertEqual(adapter.forward_compiler_stderr(SD_BLOB), BANNER)
        self.assertEqual(adapter.forward_compiler_stderr(MAIN_BLOB), BANNER)
        self.assertEqual(adapter.forward_compiler_stderr(SD_PROF),
                         (compat.unknown_flag_banner("-pfoo") + "\n").encode())
        self.assertTrue(compat.is_real_ghc_diagnostic(BANNER))
    def test_cold_and_worker_routes_remap_exit(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, _o, err = _forward(_fake(tmp, SD_BLOB, 2))
        self.assertEqual((rc, err), (1, BANNER))
        out, serr = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, "stdout", SimpleNamespace(buffer=out)):
            with mock.patch.object(sys, "stderr", SimpleNamespace(buffer=serr)):
                rc = adapter.forward_worker_result(
                    (2, "", MAIN_BLOB.decode()), ["-c", "M.hs"])
        self.assertEqual((rc, serr.getvalue()), (1, BANNER))
    def test_java_sources_pin_banner_other_usage_intact(self):
        sd = (ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java").read_text()
        mn = (ROOT / "jvm/compiler/src/ghcjvm/compiler/Main.java").read_text()
        for text in (sd, mn):
            self.assertIn("ghc: unrecognised flag: ", text)
            self.assertIn("Usage: For basic information", text)
        self.assertIn("usageError(", sd)  # non-flag refusals stay exit 2
        self.assertIn("usage: ghcjvm.compiler.Main", mn)  # Main banner kept
class Negative(unittest.TestCase):
    def test_chrome_and_near_miss_untouched(self):
        for raw in (b"usage: jvm-unknown-java25-ghc [OPTION] Main.hs\n",
                    b"ghc-jvm-compiler: internal error: missing doc\n",
                    b"jvm-unknown-java25-ghc-java: unknown option: --x\n",
                    b"ghc: unrecognized flag: --frobnicate\n"):
            self.assertEqual(adapter.forward_compiler_stderr(raw), raw)
    def test_non_banner_exit_stays(self):
        err = b"ghc-jvm-compiler: internal error: missing doc\n"
        with tempfile.TemporaryDirectory() as tmp:
            rc, _o, got = _forward(_fake(tmp, err, 2))
        self.assertEqual((rc, got), (2, err))
    def test_real_diagnostic_passthrough(self):
        diag = b"M.hs:1:1: error: [GHC-12345]\n    boom\n"
        self.assertEqual(adapter.forward_compiler_stderr(diag), diag)
class JavaRun(unittest.TestCase):
    def test_drivers_exit1_ghc_banner(self):
        src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        built = [ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"]
        if not shutil.which("javac") or not all(
                (b / "ghcjvm").is_dir() for b in built):
            self.skipTest("javac or built compiler classes unavailable")
        from _jvm_test_cache import cached_javac
        classes = cached_javac([src / "Main.java", src / "SourceDriver.java"],
                               classpath=built)
        cp = ":".join([str(classes)] + [str(b) for b in built])
        for cls, argv in (("ghcjvm.compiler.SourceDriver", ["--frobnicate"]),
                          ("ghcjvm.compiler.Main", ["--frobnicate"])):
            p = subprocess.run(["java", "-cp", cp, cls, *argv],
                               capture_output=True, text=True, timeout=60)
            self.assertEqual(p.returncode, 1, p.stderr)
            self.assertIn("ghc: unrecognised flag: --frobnicate", p.stderr)
            self.assertIn(TRAILER, p.stderr)
            self.assertNotIn("usage: jvm-unknown", p.stderr)
            self.assertNotIn("usage: ghcjvm", p.stderr)
if __name__ == "__main__":
    unittest.main()
