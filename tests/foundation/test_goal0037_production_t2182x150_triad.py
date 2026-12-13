#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 t2182x150 triad: exe-ghc pure compile-only makefile_test.
Regression: blanket wrapper-skip kept the literal ``$MAKE -s
--no-print-directory T2182`` (pinned rule: ``$(RM)`` cleanup plus
``! "$(TEST_HC)" $(TEST_HC_OPTS) --make *.hs -v0``) from running.
Positive (+): it runs unwrapped via untouched upstream simple_run
(runCmdPerf stubbed; real GNU Make is the coordinator lane).
Negative (-): other pinned rules, unrelated run_command, direct
simple_run, bypass/skip-comparison channels, bad lane env
(MAKEFLAGS/MFLAGS, unpinned MAKE/exe, bad SHELL), divergence,
unpinned roots, anchor drift, dirty arming config stay skipped.
"""
from __future__ import annotations
import asyncio, copy, importlib.util, os, shutil, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
PINNED_SRC = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")
PINNED_TS = PINNED_SRC / "testsuite"
spec = importlib.util.spec_from_file_location("mkc150_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
WRAP = "TARGETWRAP"
MAKE_CMD = "$MAKE -s --no-print-directory T2182"
class Mkc150Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (PINNED_TS / "driver/testlib.py").is_file():
            raise unittest.SkipTest("pinned testlib.py absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="mkc150-")); cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.top = cls.tmp / "staged-root" / "testsuite"; (cls.top / "driver").mkdir(parents=True)
        for f in (PINNED_TS / "driver").iterdir():
            if f.is_file(): shutil.copy2(f, cls.top / "driver" / f.name)
        cls.srcdir = cls.top / "tests" / "driver"; cls.srcdir.mkdir(parents=True)
        cls.pinned_mk = (PINNED_TS / "tests/driver/Makefile").read_bytes()
        (cls.srcdir / "Makefile").write_bytes(cls.pinned_mk)
        cls.shim = cls.tmp / "test-hc-shim"; cls.shim.write_text("#!/bin/sh\nexit 0\n"); cls.shim.chmod(0o755)
        cls.link = cls.tmp / "test-hc-link"; cls.link.symlink_to(cls.shim)
        env = mock.patch.dict(os.environ, {"TEST_HC": str(cls.shim), "GHC_JVM_EXE": str(cls.shim),
            "MAKE": runner.verified_make_path() or "make", "GHC_JVM_BACKEND_DRIVER": "exe-ghc"})
        env.start(); cls.addClassCleanup(env.stop)
        cls.applied_hpc = runner.apply_hpc_host_tool_gate_to_staged_driver(str(cls.top))
        cls.applied = runner.apply_makefile_compile_gate_to_staged_driver(str(cls.top), str(PINNED_SRC), expected_exe=str(cls.shim))
        sys.path.insert(0, str(cls.top / "driver"))
        mspec = importlib.util.spec_from_file_location("mkc150_testlib", cls.top / "driver/testlib.py")
        cls.m = importlib.util.module_from_spec(mspec); sys.modules["mkc150_testlib"] = cls.m
        mspec.loader.exec_module(cls.m)
        if not cls.m.allTestNames: cls.m.allTestNames.add("T2182")
        cls.m.config.target_wrapper = WRAP; cls.m.config.top = cls.top
        cls.m.config.compile_ways = ["normal"]; cls.m.config.run_ways = ["normal"]; cls.m.config.cleanup = False
        cls.captured = []
        async def fake_run(*a, **k):
            cls.captured.append(a[1]); return 0
        cls.m.runCmdPerf = fake_run
    def _opts(self, **kw):
        o = copy.deepcopy(self.m.default_testopts); o.srcdir = self.srcdir
        o.testdir_raw = Path(tempfile.mkdtemp(dir=str(self.tmp)))
        for k, v in kw.items(): setattr(o, k, v)
        return o
    def via_common(self, func_name, args, **kw):
        self.captured.clear(); o = self._opts(**kw); self.m.setLocalTestOpts(o)
        asyncio.run(self.m.test_common_work("T2182", o, getattr(self.m, func_name), args))
        return list(self.captured)
    def via_simple(self, prog, extra="", **kw):
        self.captured.clear(); o = self._opts(**kw); self.m.setLocalTestOpts(o)
        asyncio.run(self.m.simple_run("T2182", "", prog, extra))
        return list(self.captured)
    def test_regression_t2182_rule_runs_unwrapped_exact_make(self):
        self.assertEqual((self.applied_hpc, self.applied), (1, 1))
        for args in ([], ["T2182"]):
            got = self.via_common("makefile_test", args)
            self.assertEqual([g.split() for g in got], [MAKE_CMD.split()], args)
            self.assertNotIn(WRAP, got[0])
        got = self.via_simple("./probe")
        self.assertTrue(got and got[0].startswith(WRAP + " ./probe"), got)
        got = self.via_simple(MAKE_CMD)  # direct simple_run: no marker
        self.assertTrue(got and got[0].startswith(WRAP + " " + MAKE_CMD), got)
    def test_negative_real_pinned_rules_stay_skipped(self):
        # test062a executes ./prog; test011 is -c + test -f; T12955 has
        # no .hs; T703 uses -rf/readelf; T7060 has prerequisites.
        for target in ("test062a", "test011", "T12955", "T703", "T7060"):
            cmd = "$MAKE -s --no-print-directory " + target
            self.assertEqual(self.via_common("makefile_test", [target]), [], target)
            got = self.via_simple(cmd)
            self.assertTrue(got and got[0].startswith(WRAP + " "), (target, got))
    def test_make_must_resolve_to_the_store(self):
        self.assertTrue(runner.verified_make_path().startswith("/nix/store/"))
        with mock.patch.object(runner, "_which_non_sip", return_value=str(self.shim)):
            self.assertEqual(runner.verified_make_path(), "")

    def test_negative_unrelated_bypass_and_env(self):
        self.assertEqual(self.via_common("run_command", [MAKE_CMD]), [])
        self.assertEqual(self.via_common("makefile_test", [], cmd_wrapper=lambda c: c), [])
        self.assertEqual(self.via_common("makefile_test", [], target_wrapper="X"), [])
        self.assertEqual(self.via_common("makefile_test", [], pre_cmd="echo hi"), [])
        self.assertEqual(self.via_common("makefile_test", [], extra_run_opts="+RTS -s"), [])
        for kw in ({"stdin": "in"}, {"ignore_stdout": True}, {"ignore_stderr": True},
                   {"combined_output": True}, {"exit_code": 1}):
            self.assertEqual(self.via_common("makefile_test", [], **kw), [], kw)
        for env in ({"GHC_JVM_BACKEND_DRIVER": ""}, {"TEST_HC": "ghc"}, {"TEST_HC": str(self.link)},
                    {"MAKE": "make;evil"}, {"MAKE": "/nonexistent/gmake"}, {"GHC_JVM_EXE": "/tmp/other"},
                    {"MAKEFILES": "/tmp/other.mk"}, {"GNUMAKEFLAGS": "--eval=evil"},
                    {"MAKEFLAGS": "--file=/evil"}, {"MFLAGS": "-x"}, {"SHELL": "sh;evil"}):
            with mock.patch.dict(os.environ, env):
                self.assertEqual(self.via_common("makefile_test", []), [], env)
    def test_negative_diverged_staged_makefile_refused(self):
        mk = self.srcdir / "Makefile"
        try:
            mk.write_bytes(self.pinned_mk + b"# tampered\n")
            self.assertEqual(self.via_common("makefile_test", []), [])
        finally:
            mk.write_bytes(self.pinned_mk)
        got = self.via_common("makefile_test", [])
        self.assertEqual([g.split() for g in got], [MAKE_CMD.split()])
    def test_negative_unpinned_and_anchor_drift_fail_closed(self):
        clean = runner._mkc_arming_config_clean
        self.assertTrue(clean(None, None, None, False))
        for d in (("cfg", None, None, False), (None, "top", None, False), (None, None, ["root"], False), (None, None, None, True)):
            self.assertFalse(clean(*d), d)
        self.assertEqual(runner.pinned_nix_ghc_src(str(PINNED_SRC)), str(PINNED_SRC))
        for bad in ("", "relative/path", "/tmp/x", str(PINNED_SRC) + "/../x"):
            self.assertEqual(runner.pinned_nix_ghc_src(bad), "", bad)
        self.assertEqual(runner.apply_makefile_compile_gate_to_staged_driver(str(self.top), "/tmp/nope"), 0)
        self.assertEqual(runner.apply_makefile_compile_gate_to_staged_driver(str(self.top), str(PINNED_SRC)), 0)  # already gated
        drift = self.tmp / "drift" / "testsuite"; (drift / "driver").mkdir(parents=True)
        dst = drift / "driver/testlib.py"
        text = (PINNED_TS / "driver/testlib.py").read_text(encoding="utf-8").replace("cmd = '$MAKE -s --no-print-directory {target}'.format(target=target)", "cmd = 'make drifted'", 1)
        dst.write_text(text, encoding="utf-8")
        self.assertEqual(runner.apply_hpc_host_tool_gate_to_staged_driver(str(drift)), 1)
        before = dst.read_text(encoding="utf-8")
        self.assertEqual(runner.apply_makefile_compile_gate_to_staged_driver(str(drift), str(PINNED_SRC)), 0)
        self.assertEqual(dst.read_text(encoding="utf-8"), before)
        self.assertNotIn("def _mkc_ok(", before)
if __name__ == "__main__":
    unittest.main()
