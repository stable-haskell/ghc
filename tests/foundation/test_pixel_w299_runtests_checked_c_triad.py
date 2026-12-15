#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w299): checked-C provisioning, shim, multimod gates.
Regression: exe-lane shim dropped native dispatch (pure-C pre_cmds exit 2);
no index declared upstream .c companions; multimod no-o --make synthesized
-c ([1 of 3] vs golden [1 of 4]); extras -trust never reached main compile
(Check03 [GHC-75165], verified vs stage1 exe). Positive (+): pure-C native
on exe route; fitting .c binds via real store index; -main-is Main only for
unnamed/Main tops defining main; trust propagates deduped; pre_cmd marker
routes setup -c native. Negative (-): Haskell -c adapter absent marker;
C-main/multi-symbol/bad-signature companions, named tops, -no-hs-main,
trust-free extras unchanged; opt-out/missing nix fail open to pinned index.
"""
import importlib.util, os, re, shlex, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
def _load(n, p):
    s = importlib.util.spec_from_file_location(n, ROOT / p); m = importlib.util.module_from_spec(s); s.loader.exec_module(m); return m
R = _load("w299_runner", "scripts/run_upstream_runtests.py")
CC = shutil.which("cc") or ""
EXE = {R.BACKEND_DRIVER_ENV: "exe-ghc"}
def _stubs(root):
    (root / "ad.py").write_text("import sys\nprint('ADAPTER',*sys.argv[1:]);sys.exit(2)\n")
    nat = root / "nat.sh"; nat.write_text("#!/bin/sh\necho NATIVE \"$@\"\n"); nat.chmod(0o755)
    return shlex.join([sys.executable, "-B", str(root / "ad.py")]), str(nat)
class ShimTest(unittest.TestCase):
    def _run(self, shim, cwd, *a, env=None):
        e = dict(os.environ); e.update(env or {})
        return subprocess.run([shim, *a], cwd=cwd, capture_output=True, text=True, timeout=60, env=e)
    def test_regression_pure_c_and_setup_marker_on_exe_route(self):
        with tempfile.TemporaryDirectory() as t, mock.patch.dict(os.environ, EXE):
            shim = R.test_hc_shim_for_make(*_stubs(Path(t)))
            for a in (["-c", "hello.c"], ["-shared", "x.o", "-o", "x.so"], ["exitminus1.c", "-no-hs-main", "-o", "exitminus1"]):
                p = self._run(shim, t, *a); self.assertEqual((p.returncode, p.stdout[:6]), (0, "NATIVE"), a)
            # ffi023-style setup -c: native only under the pre_cmd marker.
            p = self._run(shim, t, "-c", "ffi023.hs"); self.assertTrue(p.stdout.startswith("ADAPTER "), p.stdout)
            p = self._run(shim, t, "-c", "ffi023.hs", env={R.PRE_CMD_SETUP_ENV: "1"})
            self.assertTrue(p.stdout.startswith("NATIVE "), p.stdout); self.assertEqual(p.returncode, 0)
    def test_positive_haskell_c_identity_split(self):
        with tempfile.TemporaryDirectory() as t:
            cmd, nat = _stubs(Path(t))
            with mock.patch.dict(os.environ, EXE):
                p = self._run(R.test_hc_shim_for_make(cmd, nat), t, "-c", "Foo.hs")
                self.assertTrue(p.stdout.startswith("ADAPTER "), p.stdout)
            with mock.patch.dict(os.environ, {}, clear=False):
                os.environ.pop(R.BACKEND_DRIVER_ENV, None)
                leg = R.test_hc_shim_for_make(cmd, nat)
                self.assertTrue(self._run(leg, t, "-c", "Foo.hs").stdout.startswith("NATIVE "))
            self.assertTrue(self._run(leg, t, "Main.hs", "helper.c", "-o", "Main").stdout.startswith("ADAPTER "))
class GatesTest(unittest.TestCase):
    def _gated_ns(self, root):
        top = root / "testsuite"; (top / "driver").mkdir(parents=True)
        fake = (R._MULTIMOD_MAIN_IS_PRISTINE + R._MULTIMOD_MAIN_IS_FAIL_PRISTINE
                + "async def extras_build(way, extra_mods, extra_hc_opts):\n" + R._EXTRAS_TRUST_PRISTINE
                + R._PRE_CMD_PRISTINE.replace("exit_code = await runCmd", "exit_code = await runCmd"))
        (top / "driver" / "testlib.py").write_text(fake)
        rs = [R.apply_multimod_main_is_gate_to_staged_driver(str(top)),
              R.apply_extras_trust_gate_to_staged_driver(str(top)),
              R.apply_pre_cmd_setup_gate_to_staged_driver(str(top))]
        self.assertEqual(rs, [1, 1, 1]); self.assertEqual(R.apply_multimod_main_is_gate_to_staged_driver(str(top)), 0)
        text = (top / "driver" / "testlib.py").read_text()
        self.assertIn("os.environ['JVM_GHC_PRE_CMD_SETUP'] = '1'", text)
        self.assertIn("finally:", text)
        seen = {}
        async def fake_compile(name, way, fail, top_mod, a, b, opts): seen['opts'] = opts; return opts
        ns = {"os": os, "re": re, "Path": Path, "do_compile": fake_compile, "passed": lambda hc_opts=None: hc_opts,
              "in_testdir": lambda name, rel: Path(root) / rel}
        exec(text.split("        _w299_prev_setup")[0], ns)  # pre_cmd fragment is in-function
        return ns, seen
    def test_positive_multimod_main_is_and_trust(self):
        import asyncio
        with tempfile.TemporaryDirectory() as t:
            root = Path(t); (root / "Top.hs").write_text("main = putStrLn \"x\"\n")
            (root / "Main.hs").write_text("module Main where\nmain = pure ()\n")
            (root / "Lib.hs").write_text("module Lib where\nmain = pure ()\n")
            ns, seen = self._gated_ns(root)
            for top, want in (("Top", True), ("Main", True), ("Lib", False)):
                asyncio.run(ns["multimod_compile"]("n", "normal", top, "-Wtype-defaults"))
                self.assertEqual(seen["opts"].endswith("-main-is Main"), want, top)
            asyncio.run(ns["multimod_compile"]("n", "normal", "Top", "-no-hs-main"))
            self.assertNotIn("-main-is Main", seen["opts"])
            h = ns["_w299_extras_trust_opts"]
            self.assertEqual(h([("B.hs", "-trust base")], "-fpackage-trust"), "-fpackage-trust -trust base")
            self.assertEqual(h([("B.hs", "-trust base -trust base")], "-trust base"), "-trust base")
            self.assertEqual(h([("B.hs", "")], "-fpackage-trust"), "-fpackage-trust")
    def test_negative_gate_anchor_drift(self):
        with tempfile.TemporaryDirectory() as t:
            top = Path(t) / "testsuite"; (top / "driver").mkdir(parents=True)
            p = top / "driver" / "testlib.py"; p.write_text("x = 1\n")
            for g in (R.apply_multimod_main_is_gate_to_staged_driver, R.apply_extras_trust_gate_to_staged_driver, R.apply_pre_cmd_setup_gate_to_staged_driver):
                self.assertEqual(g(str(top)), 0); self.assertEqual(p.read_text(), "x = 1\n")

class SizeMeasurandTest(unittest.TestCase):
    def _gated(self, root):
        top = root / "testsuite"; (top / "driver").mkdir(parents=True)
        p = top / "driver" / "testlib.py"; p.write_text(R._SIZE_MEASURAND_PRISTINE)
        self.assertEqual(R.apply_size_measurand_gate_to_staged_driver(str(top)), 1)
        self.assertEqual(R.apply_size_measurand_gate_to_staged_driver(str(top)), 0)
        return p.read_text()
    def test_regression_missing_measurand_clean_refusal(self):
        # size_hello_obj: exe -c emits no .o; upstream getsize crashed the
        # driver (FileNotFoundError traceback) instead of a clean failure.
        with tempfile.TemporaryDirectory() as t:
            root = Path(t); text = self._gated(root)
            seen = {}
            def fake_collect(name, dev, fn): seen["fn"] = fn; return fn
            class StatsException(Exception): pass
            ns = {"os": os, "collect_generic_stat": fake_collect,
                  "in_testdir": lambda p: root / str(p), "StatsException": StatsException}
            exec(text, ns)
            ns["collect_size_func"](5, lambda: "size_hello_obj.o")
            with self.assertRaises(StatsException): seen["fn"]("normal")
            (root / "size_hello_obj.o").write_bytes(b"12345")
            self.assertEqual(seen["fn"]("normal"), 5)
    def test_positive_upstream_channel_counts_missing_as_failure(self):
        # Actual pinned upstream outcome channel: report_stats catches
        # StatsException -> failBecause (passed=False), and
        # check_generic_stats propagates it. A missing measurand must
        # never come back as a pass through the real driver code.
        pinned = Path(os.environ.get("GHC_SRC", "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")) / "testsuite/driver"
        if not (pinned / "testlib.py").is_file(): self.skipTest("pinned upstream driver unavailable")
        from types import SimpleNamespace
        with tempfile.TemporaryDirectory() as t:
            root = Path(t); top = root / "testsuite"; (top / "driver").mkdir(parents=True)
            for f in pinned.iterdir():
                if f.is_file(): shutil.copy2(f, top / "driver" / f.name)
            self.assertEqual(R.apply_size_measurand_gate_to_staged_driver(str(top)), 1)
            self.assertEqual(R.apply_size_measurand_gate_to_staged_driver(str(top)), 0)
            sys.path.insert(0, str(top / "driver"))
            try:
                s = importlib.util.spec_from_file_location("w299_upstream_testlib", top / "driver/testlib.py")
                mod = importlib.util.module_from_spec(s); sys.modules[s.name] = mod; s.loader.exec_module(mod)
            finally:
                sys.path.remove(str(top / "driver")); sys.modules.pop("w299_upstream_testlib", None)
            mod.in_testdir = lambda p, suffix="": root / str(p)
            opts = SimpleNamespace(generic_stats_test={})
            mod.collect_size_func(5, lambda: "size_hello_obj.o")("size_hello_obj", opts)
            gen = opts.generic_stats_test["size"]
            res = mod.report_stats("size_hello_obj", "normal", "size", gen)
            self.assertFalse(res.passed); self.assertIn("unmeasurable size", res.reason)
            res2 = mod.check_generic_stats("size_hello_obj", "normal", {"size": gen})
            self.assertFalse(res2.passed); self.assertTrue(mod.badResult(res2))
            # Positive leg on the real channel pieces: existing file sizes exactly.
            (root / "size_hello_obj.o").write_bytes(b"12345")
            self.assertEqual(gen["current"]("normal"), 5)
    def test_negative_anchor_drift_unchanged(self):
        with tempfile.TemporaryDirectory() as t:
            top = Path(t) / "testsuite"; (top / "driver").mkdir(parents=True)
            p = top / "driver" / "testlib.py"; p.write_text("x = 1\n")
            self.assertEqual(R.apply_size_measurand_gate_to_staged_driver(str(top)), 0)
            self.assertEqual(p.read_text(), "x = 1\n")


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
            libs = comp.load_index(idx); self.assertEqual([list(r["symbols"]) for r in libs], [["t_add"]])
            staged = Path(t) / "run"; staged.mkdir()
            for n in libs[0]["sources"]: shutil.copy2(tests / "ffi" / n, staged / n)
            cwd = os.getcwd(); os.chdir(staged)
            try: b = comp.binding_for_libraries(libs, "ffi999_c.c")
            finally: os.chdir(cwd)
            self.assertEqual(b, "%s:t_add:int32,int64->void" % libs[0]["sha256"])
    def test_negative_fail_closed_and_opt_out(self):
        with tempfile.TemporaryDirectory() as t:
            tests = self._tree(Path(t))
            self.assertIsNone(R.checked_c_candidate_row(tests / "ffi" / "ffi999.h", CC, Path(t)))
            self.assertEqual(R.provision_checked_c_index(tests, CC, nix_prog="nix-absent-xyz", env={}), "")
            self.assertEqual(R.provision_checked_c_index(tests, "", env={}), "")
            env = {}; self.assertEqual(R.maybe_provision_checked_c_index(tests, "", env), "")
            self.assertEqual(R.maybe_provision_checked_c_index(tests, "/exe/ghc", {R._CHECKED_C_PROVISION_ENV: "0"}), "")
            self.assertNotIn(R.TEST_C_INDEX_ENV, env)
if __name__ == "__main__":
    unittest.main()
