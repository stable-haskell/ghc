#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w300): iconv -no-hs-main links and checked-C matching."""
import importlib.util, os, shlex, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
def _load(n, p):
    s = importlib.util.spec_from_file_location(n, ROOT / p); m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
R = _load("w300_runner", "scripts/run_upstream_runtests.py")
CC = shutil.which("cc") or ""
EXE = {R.BACKEND_DRIVER_ENV: "exe-ghc"}
FLAG = "-L/nix/store/pinned-libiconv/lib"
def _stubs(root):
    (root / "ad.py").write_text("import sys\nprint('ADAPTER',*sys.argv[1:]);sys.exit(2)\n")
    nat = root / "nat.sh"; nat.write_text("#!/bin/sh\necho NATIVE \"$@\"\n"); nat.chmod(0o755)
    return shlex.join([sys.executable, "-B", str(root / "ad.py")]), str(nat)
class IconvNoHsMainTest(unittest.TestCase):
    def _shim(self, t):
        cmd, nat = _stubs(Path(t))
        p = mock.patch.object(R, "_prewarm_iconv_flags", return_value=[FLAG]); p.start(); self.addCleanup(p.stop)
        c = mock.patch.dict(os.environ, EXE); c.start(); self.addCleanup(c.stop)
        return R.test_hc_shim_for_make(cmd, nat)
    def _run(self, shim, t, *a):
        return subprocess.run([shim, *a], cwd=t, capture_output=True, text=True, timeout=60)
    def test_regression_no_hs_main_c_links_get_iconv(self):
        with tempfile.TemporaryDirectory() as t:
            shim = self._shim(t)
            for a in (["T3236.c", "-no-hs-main", "-o", "T3236"],
                      ["-no-hs-main", "-o", "atomicinc", "atomicinc.C"],
                      ["ipe_lib.c", "-no-hs-main", "-o", "ipeMap"]):
                p = self._run(shim, t, *a)
                self.assertEqual(p.stdout.strip(), "NATIVE %s %s" % (FLAG, " ".join(a)), a)
    def test_positive_resolver_sibling_fallback(self):
        b = "/nix/store/%s-oracle/bin/ghc" % ("a" * 32); sib = "/nix/store/%s-oracle/bin/ghc-pkg" % ("a" * 32)
        lib = "/nix/store/pinned-libiconv/lib/libiconv.2.dylib"
        def fake(cmd, **kw):
            return ("%s:\n  %s (compat)\n" % (cmd[-1], lib)) if cmd[-1] == sib else ("%s:\n  /usr/lib/libSystem.dylib (c)\n" % cmd[-1])
        with mock.patch.object(R.sys, "platform", "darwin"), mock.patch.object(R.subprocess, "check_output", side_effect=fake), mock.patch.object(Path, "is_file", return_value=True):
            self.assertEqual(R._prewarm_iconv_flags(b), ["-L" + str(Path(lib).parent)])
    def test_negative_mixed_and_compile_only_unchanged(self):
        with tempfile.TemporaryDirectory() as t:
            shim = self._shim(t)
            p = self._run(shim, t, "Main.hs", "helper.c", "-no-hs-main", "-o", "Main")
            self.assertTrue(p.stdout.startswith("ADAPTER "), p.stdout); self.assertNotIn(FLAG, p.stdout)
            p = self._run(shim, t, "-c", "hello.c")
            self.assertEqual(p.stdout.strip(), "NATIVE -c hello.c")
            p = self._run(shim, t, "-c", "Foo.hs")
            self.assertTrue(p.stdout.startswith("ADAPTER "), p.stdout)
class CheckedCMatchingTest(unittest.TestCase):
    def test_regression_stdint_and_longlong_signatures(self):
        sig = R.checked_c_signature_for_c_source
        self.assertEqual(sig("void f(int32_t a, long long b) { }", "f"), "int32,int64->void")
        self.assertEqual(sig("void f(\n  int8_t a,\n  int64_t b\n) { }", "f"), "int8,int64->void")
        self.assertEqual(sig("void f(signed long long int a);", "f"), "int64->void")
    def test_positive_candidate_transitive_headers(self):
        if not CC: self.skipTest("cc absent")
        with tempfile.TemporaryDirectory() as t:
            d = Path(t); (d / "b.h").write_text("void t_f(int);\n")
            (d / "a.h").write_text('#include "b.h"\n')
            (d / "x_c.c").write_text('#include "a.h"\nvoid t_f(int a) { (void)a; }\n')
            (d / "work").mkdir()
            row = R.checked_c_candidate_row(d / "x_c.c", CC, d / "work")
            self.assertIsNotNone(row); self.assertEqual(sorted(row["sources"]), ["a.h", "b.h", "x_c.c"])
            self.assertEqual(row["symbols"], {"t_f": "int32->void"})
    def test_positive_nm_two_token_and_dup_basename(self):
        fake = SimpleNamespace(returncode=0, stdout="t_add T\n", stderr="")
        with mock.patch.object(R.subprocess, "run", return_value=fake):
            self.assertEqual(R.checked_c_exported_symbols(Path("/nonexistent/x.dylib")), ["t_add"])
        if not (CC and shutil.which("nix") and shutil.which("nm")): self.skipTest("cc/nix/nm absent")
        with tempfile.TemporaryDirectory() as t:
            root = Path(t)
            for sub in ("d1", "d2"):
                d = root / "tests" / sub; d.mkdir(parents=True)
                (d / "dup_c.c").write_text("void t_dup(int a) { (void)a; }\n")
            idx = R.provision_checked_c_index(root / "tests", CC, env={})
            self.assertTrue(idx and Path(idx).is_file(), idx)
    def test_negative_unsigned_pointer_nonvoid_overlong_refused(self):
        sig = R.checked_c_signature_for_c_source
        for bad in ("void f(uint16_t a);", "void f(int *a);", "int32_t f(int);",
                    "void f(int,int,int,int,int,int,int,int,int);", "void f(float);"):
            self.assertIsNone(sig(bad, "f"), bad)
        if CC:
            with tempfile.TemporaryDirectory() as t:
                d = Path(t); (d / "two_c.c").write_text("void a1(int x) { (void)x; }\nvoid a2(int x) { (void)x; }\n")
                self.assertIsNone(R.checked_c_candidate_row(d / "two_c.c", CC, d))
if __name__ == "__main__":
    unittest.main()
