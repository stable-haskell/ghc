#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w300): iconv -no-hs-main links and mixed-language routing."""
import importlib.util, os, shlex, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
def _load(n, p):
    s = importlib.util.spec_from_file_location(n, ROOT / p); m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
R = _load("w300_runner", "scripts/run_upstream_runtests.py")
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

    def test_link_mode_is_not_native_input(self):
        with tempfile.TemporaryDirectory() as t:
            shim = self._shim(t)
            for args in (["--make", "-no-hs-main", "-o", "prog", "Main"],
                         ["-no-hs-main", "foo.cmm", "-o", "prog"],
                         ["-shared", "Main", "-o", "prog"],
                         ["-no-hs-main", "Main", "-o", "prog.o"],
                         ["foo.cmm", "helper.c", "-no-hs-main"]):
                with self.subTest(args=args):
                    p = self._run(shim, t, *args)
                    self.assertEqual(p.stdout.strip(), "ADAPTER " + " ".join(args))
                    self.assertEqual(p.returncode, 2)

if __name__ == "__main__":
    unittest.main()
