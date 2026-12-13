#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 hpc132 triad: pinned HPC host-tool run_command on wrapped lanes.

Regression: wrapper blanket-skips run_command, strict {hpc} recipes
never ran; harness hit do_test log(test_n) at test_n=0. Positive (+):
grammar runs unwrapped with exact argv for the actual pinned-oracle
hpc derived from the explicit oracle ghc-pkg; guests stay wrapped.
Negative (-): operators/expansions/escaping/non-oracle tools
(user script, symlink, metachar path, sibling shape), makefile_test,
direct simple_run and bypass channels stay wrapped/skipped; anchor
drift leaves the staged driver unchanged. runCmdPerf stubbed.
"""
from __future__ import annotations
import asyncio, copy, importlib.util, shutil, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
PINNED_DRIVER = Path("/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/testsuite/driver")
PINNED_GHC_PKG = ("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
                  "/e4-host-ghc/bin/ghc-pkg")
spec = importlib.util.spec_from_file_location("hpc132_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
WRAP = "TARGETWRAP"


class Hpc132Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (PINNED_DRIVER / "testlib.py").is_file():
            raise unittest.SkipTest("pinned testlib.py absent")
        cls.hpc_path = runner.pinned_oracle_hpc_from_ghc_pkg(PINNED_GHC_PKG)
        if not cls.hpc_path or Path(cls.hpc_path).name != "hpc":
            raise unittest.SkipTest("pinned oracle hpc absent")
        cls.tmp = Path(tempfile.mkdtemp(prefix="hpc132-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.staged = cls.tmp / "staged"; (cls.staged / "driver").mkdir(parents=True)
        for f in PINNED_DRIVER.iterdir():
            if f.is_file(): shutil.copy2(f, cls.staged / "driver" / f.name)
        cls.fake = cls.tmp / "hpc"; cls.fake.write_text("#!/bin/sh\nexit 0\n"); cls.fake.chmod(0o755)
        evil_dir = cls.tmp / "$(touch${IFS}pwned)"; evil_dir.mkdir()
        cls.evil = evil_dir / "hpc"; cls.evil.write_text("#!/bin/sh\nexit 0\n"); cls.evil.chmod(0o755)
        cls.link = cls.tmp / "hpc-link"; cls.link.symlink_to(cls.hpc_path)
        cls.applied = runner.apply_hpc_host_tool_gate_to_staged_driver(str(cls.staged))
        sys.path.insert(0, str(cls.staged / "driver"))
        mspec = importlib.util.spec_from_file_location("hpc132_testlib", cls.staged / "driver/testlib.py")
        cls.m = importlib.util.module_from_spec(mspec); sys.modules["hpc132_testlib"] = cls.m
        mspec.loader.exec_module(cls.m)
        if not cls.m.allTestNames: cls.m.allTestNames.add("hpc132probe")
        cls.m.config.target_wrapper = WRAP; cls.m.config.hpc = cls.hpc_path
        cls.m.config.compile_ways = ["normal"]; cls.m.config.run_ways = ["normal"]
        cls.m.config.cleanup = False; cls.captured = []

        async def fake_run(*a, **k):
            cls.captured.append(a[1]); return 0

        cls.m.runCmdPerf = fake_run; cls.src = cls.tmp / "src"; cls.src.mkdir()

    def _opts(self, **kw):
        o = copy.deepcopy(self.m.default_testopts); o.srcdir = self.src
        o.testdir_raw = Path(tempfile.mkdtemp(dir=str(self.tmp)))
        o.ignore_stdout = True; o.ignore_stderr = True
        for k, v in kw.items(): setattr(o, k, v)
        return o

    def via_common(self, func_name, args, **kw):
        self.captured.clear(); o = self._opts(**kw); self.m.setLocalTestOpts(o)
        asyncio.run(self.m.test_common_work("hpc132probe", o, getattr(self.m, func_name), args))
        return list(self.captured)

    def via_simple(self, prog, extra="", **kw):
        self.captured.clear(); o = self._opts(**kw); self.m.setLocalTestOpts(o)
        asyncio.run(self.m.simple_run("hpc132probe", "", prog, extra))
        return list(self.captured)

    def test_regression_valid_hpc_runs_unwrapped(self):
        self.assertEqual(self.applied, 1)
        cmd = "{hpc} report sample.tix --per-module --decl-list"
        got = self.via_common("run_command", [cmd])
        self.assertEqual([g.split() for g in got], [cmd.split()]); self.assertNotIn(WRAP, got[0])

    def test_positive_grammar_and_guest_still_wrapped(self):
        for cmd in ("{hpc} help", "{hpc} help report", "{hpc} show sample.tix",
                    "{hpc} report sample.tix --hpcdir=.hpc",
                    "{hpc} report sample --include=Geometry --per-module",
                    "{hpc} markup --hpcdir=tixs/.hpc --destdir=out sample.tix",
                    "{hpc} markup --destdir=out sample.tix"):
            got = self.via_common("run_command", [cmd])
            self.assertEqual([g.split() for g in got], [cmd.split()], cmd)
        got = self.via_simple("./probe")
        self.assertTrue(got and got[0].startswith(WRAP + " ./probe"), got)

    def test_negative_unsafe_and_bypass_channels(self):
        bad = ["{hpc} markup sample.tix; cat out.html", "{hpc} report sample.tix --hpcdir=`pwd`/.hpc",
               "{hpc} report ../secret.tix", "{hpc} report /abs/path.tix", "{hpc} report $HOME.tix",
               "{hpc} report sample.tix\\ --per-module", '{hpc} report "sample.tix"',
               "{hpc} combine a.tix b.tix", "{hpc} report sample.tix | cat", "{compiler} --run Main.hs"]
        for cmd in bad:
            self.assertEqual(self.via_common("run_command", [cmd]), [], cmd)
            got = self.via_simple(cmd); self.assertTrue(got and WRAP in got[0], (cmd, got))
        ok = "{hpc} report sample.tix"
        self.assertEqual(self.via_common("run_command", [ok], cmd_wrapper=lambda c: c), [])
        self.assertEqual(self.via_common("run_command", [ok], extra_run_opts="+RTS -s"), [])
        self.assertEqual(self.via_common("run_command", [ok], pre_cmd="echo hi"), [])
        self.assertEqual(self.via_common("makefile_test", []), [])
        got = self.via_simple(ok); self.assertTrue(got and WRAP in got[0], got)
        saved = self.m.config.hpc
        try:
            for tool in ("hpc", str(self.fake), str(self.evil), str(self.link),
                         "/nix/store/" + "a" * 32 + "-ghc-9.14.1/bin/hpc", self.hpc_path + " --evil"):
                self.m.config.hpc = tool
                self.assertEqual(self.via_common("run_command", [ok]), [], tool)
        finally: self.m.config.hpc = saved
        for bad_pkg in ("", "/tmp/x/e4-host-ghc/bin/ghc-pkg",
                        PINNED_GHC_PKG.replace("yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi", "a" * 32),
                        self.hpc_path):
            self.assertEqual(runner.pinned_oracle_hpc_from_ghc_pkg(bad_pkg), "", bad_pkg)

    def test_negative_anchor_drift_fails_closed(self):
        drift = self.tmp / "drift"; (drift / "driver").mkdir(parents=True)
        dst = drift / "driver/testlib.py"
        text = (PINNED_DRIVER / "testlib.py").read_text(encoding="utf-8").replace(
            "config.compile_ways + config.run_ways", "config.run_ways", 1)
        dst.write_text(text, encoding="utf-8")
        self.assertEqual(runner.apply_hpc_host_tool_gate_to_staged_driver(str(drift)), 0)
        self.assertEqual(dst.read_text(encoding="utf-8"), text)
        self.assertEqual(runner.apply_hpc_host_tool_gate_to_staged_driver(str(self.staged)), 0)


if __name__ == "__main__":
    unittest.main()
