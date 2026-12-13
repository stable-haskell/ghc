#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 make178 triad: widened exe-ghc compile-only makefile_test.

Regression: blanket wrapper-skip kept the literal ``$MAKE -s
--no-print-directory tc170`` (pinned rule: ``$(RM)`` cleanup plus
single-quoted ``'$(TEST_HC)' $(TEST_HC_OPTS) -c <plain .hs>`` lines)
from running; the f1aa11891 subset admitted only double-quoted
``--make`` lines.
Positive (+): tc170, T6054 (Make ``-`` prefix), T5252 (``$(RM) -f``),
T1133 (``.hs-boot``), T2182 (f1aa11891 shape) run unwrapped via
untouched upstream simple_run (runCmdPerf stubbed; real GNU Make is
the coordinator lane).
Negative (-): pinned pipe/C/double-colon/executing rules, unrelated
run_command, direct simple_run, bypass/skip-comparison channels, bad
lane env (incl. quote-bearing TEST_HC), divergence, unpinned roots
stay skipped.
"""
from __future__ import annotations
import asyncio, copy, importlib.util, os, shutil, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
PINNED_SRC = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")
PINNED_TS = PINNED_SRC / "testsuite"
spec = importlib.util.spec_from_file_location("mkc178_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
WRAP = "TARGETWRAP"
def make_cmd(t): return "$MAKE -s --no-print-directory " + t
class Mkc178Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (PINNED_TS / "driver/testlib.py").is_file():
            raise unittest.SkipTest("pinned testlib.py absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="mkc178-")); cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.top = cls.tmp / "staged-root" / "testsuite"; (cls.top / "driver").mkdir(parents=True)
        for f in (PINNED_TS / "driver").iterdir():
            if f.is_file(): shutil.copy2(f, cls.top / "driver" / f.name)
        cls.srcdirs = {}
        for rel in ("tests/driver", "tests/typecheck/should_compile", "tests/polykinds",
                    "tests/deSugar/should_compile", "tests/deriving/should_compile",
                    "tests/module", "tests/ghci/linking"):
            dst = cls.top / rel; dst.mkdir(parents=True)
            (dst / "Makefile").write_bytes((PINNED_TS / rel / "Makefile").read_bytes())
            cls.srcdirs[rel] = dst
        cls.pinned_tc = (PINNED_TS / "tests/typecheck/should_compile/Makefile").read_bytes()
        cls.shim = cls.tmp / "test-hc-shim"; cls.shim.write_text("#!/bin/sh\nexit 0\n"); cls.shim.chmod(0o755)
        cls.link = cls.tmp / "test-hc-link"; cls.link.symlink_to(cls.shim)
        env = mock.patch.dict(os.environ, {"TEST_HC": str(cls.shim), "GHC_JVM_EXE": str(cls.shim),
            "MAKE": runner.verified_make_path() or "make", "GHC_JVM_BACKEND_DRIVER": "exe-ghc"})
        env.start(); cls.addClassCleanup(env.stop)
        cls.applied_hpc = runner.apply_hpc_host_tool_gate_to_staged_driver(str(cls.top))
        cls.applied = runner.apply_makefile_compile_gate_to_staged_driver(str(cls.top), str(PINNED_SRC), expected_exe=str(cls.shim))
        sys.path.insert(0, str(cls.top / "driver"))
        mspec = importlib.util.spec_from_file_location("mkc178_testlib", cls.top / "driver/testlib.py")
        cls.m = importlib.util.module_from_spec(mspec); sys.modules["mkc178_testlib"] = cls.m
        mspec.loader.exec_module(cls.m)
        cls.m.allTestNames.update({"tc170", "T6054", "T5252", "T1133", "T2182",
            "InlinePatSyn_NoInlineMatcher", "test062a", "mod144", "T15729"})
        cls.m.config.target_wrapper = WRAP; cls.m.config.top = cls.top
        cls.m.config.compile_ways = ["normal"]; cls.m.config.run_ways = ["normal"]; cls.m.config.cleanup = False
        cls.captured = []
        async def fake_run(*a, **k):
            cls.captured.append(a[1]); return 0
        cls.m.runCmdPerf = fake_run
    def _opts(self, rel, **kw):
        o = copy.deepcopy(self.m.default_testopts); o.srcdir = self.srcdirs[rel]
        o.testdir_raw = Path(tempfile.mkdtemp(dir=str(self.tmp)))
        for k, v in kw.items(): setattr(o, k, v)
        return o
    def via_common(self, name, args, rel, func_name="makefile_test", **kw):
        self.captured.clear(); o = self._opts(rel, **kw); self.m.setLocalTestOpts(o)
        asyncio.run(self.m.test_common_work(name, o, getattr(self.m, func_name), args))
        return list(self.captured)
    def via_simple(self, prog, rel, name="tc170"):
        self.captured.clear(); o = self._opts(rel); self.m.setLocalTestOpts(o)
        asyncio.run(self.m.simple_run(name, "", prog, ""))
        return list(self.captured)
    def assert_unwrapped_make(self, name, rel):
        for args in ([], [name]):
            got = self.via_common(name, args, rel)
            self.assertEqual([g.split() for g in got], [make_cmd(name).split()], (name, args))
            self.assertNotIn(WRAP, got[0])
    def test_regression_tc170_runs_unwrapped_exact_make(self):
        self.assertEqual((self.applied_hpc, self.applied), (1, 1))
        self.assertTrue(runner.verified_make_path().startswith("/nix/store/"))
        self.assert_unwrapped_make("tc170", "tests/typecheck/should_compile")
        got = self.via_simple(make_cmd("tc170"), "tests/typecheck/should_compile")  # direct: no marker
        self.assertTrue(got and got[0].startswith(WRAP + " " + make_cmd("tc170")), got)
    def test_positive_widened_subset_rules_run_unwrapped(self):
        # T6054: Make `-` ignore-errors prefix; T5252: $(RM) -f lines;
        # T1133: .hs-boot source; T2182: pre-existing f1aa11891 shape.
        self.assert_unwrapped_make("T6054", "tests/polykinds")
        self.assert_unwrapped_make("T5252", "tests/deSugar/should_compile")
        self.assert_unwrapped_make("T1133", "tests/deriving/should_compile")
        self.assert_unwrapped_make("T2182", "tests/driver")
    def test_negative_real_pinned_rules_stay_skipped(self):
        # Pipes to sed/grep; guest execution; `::` + `|| echo`; C source.
        cases = (("InlinePatSyn_NoInlineMatcher", "tests/typecheck/should_compile"),
                 ("test062a", "tests/driver"), ("mod144", "tests/module"),
                 ("T15729", "tests/ghci/linking"))
        for target, rel in cases:
            self.assertEqual(self.via_common(target, [target], rel), [], target)
            got = self.via_simple(make_cmd(target), rel, name=target)
            self.assertTrue(got and got[0].startswith(WRAP + " "), (target, got))
    def test_negative_bypass_channels_and_env(self):
        rel = "tests/typecheck/should_compile"
        self.assertEqual(self.via_common("tc170", [make_cmd("tc170")], rel, func_name="run_command"), [])
        for kw in ({"cmd_wrapper": lambda c: c}, {"target_wrapper": "X"}, {"pre_cmd": "echo hi"},
                   {"extra_run_opts": "+RTS -s"}, {"stdin": "in"}, {"ignore_stdout": True},
                   {"ignore_stderr": True}, {"combined_output": True}, {"exit_code": 1}):
            self.assertEqual(self.via_common("tc170", [], rel, **kw), [], kw)
        for env in ({"GHC_JVM_BACKEND_DRIVER": ""}, {"TEST_HC": "ghc"}, {"TEST_HC": str(self.link)},
                    {"TEST_HC": "/tmp/test'hc"}, {"MAKE": "make;evil"}, {"MAKE": "/nonexistent/gmake"},
                    {"GHC_JVM_EXE": "/tmp/other"}, {"MAKEFLAGS": "--file=/evil"}, {"SHELL": "sh;evil"}):
            with mock.patch.dict(os.environ, env):
                self.assertEqual(self.via_common("tc170", [], rel), [], env)
    def test_negative_diverged_makefile_and_unpinned_roots(self):
        rel = "tests/typecheck/should_compile"; mk = self.srcdirs[rel] / "Makefile"
        try:
            mk.write_bytes(self.pinned_tc + b"# tampered\n")
            self.assertEqual(self.via_common("tc170", [], rel), [])
        finally:
            mk.write_bytes(self.pinned_tc)
        self.assert_unwrapped_make("tc170", rel)
        self.assertEqual(runner.pinned_nix_ghc_src(str(PINNED_SRC)), str(PINNED_SRC))
        for bad in ("", "relative/path", "/tmp/x", str(PINNED_SRC) + "/../x"):
            self.assertEqual(runner.pinned_nix_ghc_src(bad), "", bad)
        self.assertEqual(runner.apply_makefile_compile_gate_to_staged_driver(str(self.top), "/tmp/nope"), 0)
        self.assertEqual(runner.apply_makefile_compile_gate_to_staged_driver(str(self.top), str(PINNED_SRC)), 0)  # already gated
if __name__ == "__main__":
    unittest.main()
