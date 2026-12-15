#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w299): runner dynamic checked-C provisioning + shim.

Regression: on the exe-ghc lane ``test_hc_shim_for_make`` dropped the
native companion wholesale, so pure-C pre_cmds (``T2615``,
``process007``, ``T4198``, ``multipleHomeUnits_o-files``) hit the
adapter and died ``[pre_cmd failed: 2]``; and no runner-side index
ever declared upstream ``.c`` companions (``ffi002_c.c`` class), so
the adapter refused them ``not a manifest-declared companion``.
Positive (+): pure-C shapes route native on the exe route too;
a schema-fitting companion (one symbol, void(int,long)) compiles
to a row, provisions into a real pinned-shape store index that
``checked_c_companion.load_index`` accepts, and binds by hash.
Negative (-): Haskell ``-c`` stays on the adapter on the exe route
(production identity), C-main/multi-symbol/unsigned/pointer/path-
include companions classify to nothing, provisioning opt-out and
missing nix/cc fail open to the pinned index (never acceptance).
"""
from __future__ import annotations
import importlib.util, os, shlex, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
def _load(n, p):
    s = importlib.util.spec_from_file_location(n, ROOT / p)
    m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
R = _load("w299_runner", "scripts/run_upstream_runtests.py")
CC = shutil.which("cc") or ""
EXE = {R.BACKEND_DRIVER_ENV: "exe-ghc"}


def _stubs(root):
    (root / "ad.py").write_text("import sys\nprint('ADAPTER',*sys.argv[1:]);sys.exit(2)\n")
    nat = root / "nat.sh"
    nat.write_text("#!/bin/sh\necho NATIVE \"$@\"\n"); nat.chmod(0o755)
    return shlex.join([sys.executable, "-B", str(root / "ad.py")]), str(nat)


class ShimTest(unittest.TestCase):
    def _run(self, shim, cwd, *a):
        return subprocess.run([shim, *a], cwd=cwd, capture_output=True, text=True, timeout=60)
    def test_regression_pure_c_native_on_exe_route(self):
        with tempfile.TemporaryDirectory() as t, mock.patch.dict(os.environ, EXE):
            shim = R.test_hc_shim_for_make(*_stubs(Path(t)))
            for a in (["-c", "hello.c"], ["-shared", "x.o", "-o", "x.so"],
                      ["exitminus1.c", "-no-hs-main", "-o", "exitminus1"]):
                p = self._run(shim, t, *a)
                self.assertEqual((p.returncode, p.stdout[:6]), (0, "NATIVE"), a)
    def test_positive_haskell_c_identity_split(self):
        with tempfile.TemporaryDirectory() as t:
            cmd, nat = _stubs(Path(t))
            with mock.patch.dict(os.environ, EXE):
                exe_shim = R.test_hc_shim_for_make(cmd, nat)
                p = self._run(exe_shim, t, "-c", "Foo.hs")
                self.assertTrue(p.stdout.startswith("ADAPTER "), p.stdout)
            with mock.patch.dict(os.environ, {}, clear=False):
                os.environ.pop(R.BACKEND_DRIVER_ENV, None)
                leg = R.test_hc_shim_for_make(cmd, nat)
                p = self._run(leg, t, "-c", "Foo.hs")
                self.assertTrue(p.stdout.startswith("NATIVE "), p.stdout)
            p = self._run(leg, t, "Main.hs", "helper.c", "-o", "Main")
            self.assertTrue(p.stdout.startswith("ADAPTER "), p.stdout)


class ProvisionTest(unittest.TestCase):
    def _tree(self, root):
        d = root / "tests" / "ffi"; d.mkdir(parents=True)
        (d / "ffi999.h").write_text("void t_add(int, long);\n")
        (d / "ffi999_c.c").write_text('#include "ffi999.h"\nvoid t_add(int a, long b) { (void)a; (void)b; }\n')
        (d / "cmain_c.c").write_text("int main(void) { return 0; }\n")
        (d / "two_c.c").write_text("void a1(int x) { (void)x; }\nvoid a2(int x) { (void)x; }\n")
        return root / "tests"
    def test_positive_signature_and_candidate(self):
        sig = R.checked_c_signature_for_c_source
        self.assertEqual(sig("void f(int, long) { }", "f"), "int32,int64->void")
        self.assertEqual(sig("void f(signed long a, signed char d) { }", "f"), "int64,int8->void")
        self.assertEqual(sig("void f(void);", "f"), "void->void")
        for bad in ("void f(unsigned int);", "void f(int *);", "int f(int);", "void f(double);"):
            self.assertIsNone(sig(bad, "f"), bad)
        self.assertIsNone(sig("void g(int);", "f"))
    @unittest.skipUnless(CC and shutil.which("nix") and shutil.which("nm"), "cc/nix/nm absent")
    def test_positive_end_to_end_store_index_binds(self):
        comp = _load("w299_checked_c", "scripts/checked_c_companion.py")
        with tempfile.TemporaryDirectory() as t:
            tests = self._tree(Path(t)); work = Path(t) / "work"; work.mkdir()
            row = R.checked_c_candidate_row(tests / "ffi" / "ffi999_c.c", CC, work)
            self.assertEqual(row["symbols"], {"t_add": "int32,int64->void"})
            self.assertEqual(sorted(row["sources"]), ["ffi999.h", "ffi999_c.c"])
            self.assertIsNone(R.checked_c_candidate_row(tests / "ffi" / "cmain_c.c", CC, work))
            self.assertIsNone(R.checked_c_candidate_row(tests / "ffi" / "two_c.c", CC, work))
            idx = R.provision_checked_c_index(tests, CC, env={})
            self.assertTrue(idx and Path(idx).is_file(), idx)
            libs = comp.load_index(idx)
            self.assertEqual([list(r["symbols"]) for r in libs], [["t_add"]])
            staged = Path(t) / "run"; staged.mkdir()
            for n in libs[0]["sources"]:
                shutil.copy2(tests / "ffi" / n, staged / n)
            cwd = os.getcwd(); os.chdir(staged)
            try:
                b = comp.binding_for_libraries(libs, "ffi999_c.c")
            finally:
                os.chdir(cwd)
            self.assertEqual(b, "%s:t_add:int32,int64->void" % libs[0]["sha256"])
    def test_negative_fail_closed_and_opt_out(self):
        with tempfile.TemporaryDirectory() as t:
            tests = self._tree(Path(t))
            self.assertIsNone(R.checked_c_candidate_row(tests / "ffi" / "ffi999.h", CC, Path(t)))
            self.assertEqual(R.provision_checked_c_index(tests, CC, nix_prog="nix-absent-xyz", env={}), "")
            self.assertEqual(R.provision_checked_c_index(tests, "", env={}), "")
            env = {}
            self.assertEqual(R.maybe_provision_checked_c_index(tests, "", env), "")
            self.assertEqual(R.maybe_provision_checked_c_index(
                tests, "/exe/ghc", {R._CHECKED_C_PROVISION_ENV: "0"}), "")
            self.assertNotIn(R.TEST_C_INDEX_ENV, env)


if __name__ == "__main__":
    unittest.main()
