#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: shard-summary counters + sharded --threads 6 default.

Regression: "3 unexpected passes" endswith "expected passes" broke the
old merge (non-digit prefix + break) so unexpected counters stayed 0.
Positive: expected/unexpected counters all sum; sharded dry-runs add
--threads 6 (PIXEL_THREADS/THREADS/--threads override, once).
Negative: invalid thread values refuse; garbage summary lines don't count.
"""
from __future__ import annotations
import importlib.util, os, stat, subprocess, sys, tempfile, unittest
from pathlib import Path
from unittest import mock
REPO = Path(__file__).resolve().parents[2]; SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))
import pixel_auto_ingest as ingest  # noqa: E402
spec = importlib.util.spec_from_file_location("orch299", SCRIPTS / "pixel_3mac_orchestrator.py")
orch = importlib.util.module_from_spec(spec); spec.loader.exec_module(orch)
REV = "0123456789abcdef0123456789abcdef01234567"

def summary(ep, ef, up, uf, us):
    return ("SUMMARY for test run started at Wed Dec  9 17:00:00 2026 \n"
            "0:10:00 spent to go through\n"
            "   10 total tests, which gave rise to\n   9 test cases, of which\n"
            "       0 were skipped\n       0 had missing libraries\n\n"
            f"   {ep} expected passes\n       {ef} expected failures\n\n"
            "       0 caused framework failures\n       0 caused framework warnings\n"
            f"       {up} unexpected passes\n       {uf} unexpected failures\n"
            f"       {us} unexpected stat failures\n       1 fragile tests\n")

class SummaryMergeTests(unittest.TestCase):
    def _merge(self, texts, td):
        paths = []
        for i, t in enumerate(texts):
            p = Path(td) / f"s{i}.txt"; p.write_text(t, encoding="utf-8"); paths.append(p)
        out = Path(td) / "merged.txt"
        self.assertTrue(ingest.merge_shard_summaries(paths, out))
        return out.read_text(encoding="utf-8")
    def test_regression_unexpected_counters_sum(self):
        with tempfile.TemporaryDirectory() as td:
            txt = self._merge([summary(4, 1, 3, 2, 5), summary(6, 2, 4, 1, 1)], td)
        for want in ("10 expected passes", "3 expected failures", "7 unexpected passes",
                     "3 unexpected failures", "6 unexpected stat failures"):
            self.assertIn(want, txt)
    def test_positive_zero_and_large_counts(self):
        with tempfile.TemporaryDirectory() as td:
            txt = self._merge([summary(0, 0, 0, 0, 0), summary(1000, 20, 300, 40, 50)], td)
        self.assertIn("1000 expected passes", txt); self.assertIn("300 unexpected passes", txt)
    def test_negative_garbage_prefix_not_counted_as_expected(self):
        bad = summary(4, 1, 3, 2, 5).replace("3 unexpected passes", "x unexpected passes")
        with tempfile.TemporaryDirectory() as td:
            txt = self._merge([bad], td)
        self.assertIn("4 expected passes", txt); self.assertNotIn("unexpected passes\n", txt.replace("0 unexpected passes", ""))

class BootstrapThreadsTests(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="w299-")); self.addCleanup(lambda: subprocess.run(["rm", "-rf", str(self.tmp)]))
        self.repo = self.tmp / "repo"; self.repo.mkdir()
        env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_SYSTEM=os.devnull)
        subprocess.run(["git", "init", "-q", str(self.repo)], check=True, env=env, timeout=60)
        subprocess.run(["git", "-C", str(self.repo), "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "--allow-empty", "-m", "i"], check=True, env=env, timeout=60)
        src = self.tmp / "src"; src.mkdir(); (src / "VERSION").write_text("9.14.1\n")
        bin_ = self.tmp / "bin"; bin_.mkdir()
        ghc_pkg = bin_ / "ghc-pkg"; ghc_pkg.write_text("#!/bin/sh\necho 'Glorious Glasgow Haskell Compilation System, version 9.14.1'\n")
        ghc_pkg.chmod(ghc_pkg.stat().st_mode | stat.S_IXUSR); self.src = src; self.bin = bin_
    def run_bs(self, *argv, extra_env=None):
        env = dict(os.environ); env["PATH"] = f"{self.bin}:{env['PATH']}"; env["GHC_SRC"] = str(self.src)
        for k in ("GHC_PKG", "IN_NIX_SHELL", "JAVA_TOOL_OPTIONS", "PIXEL_THREADS", "THREADS"):
            env.pop(k, None)
        env["GIT_CONFIG_GLOBAL"] = os.devnull; env["GIT_CONFIG_SYSTEM"] = os.devnull
        if extra_env: env.update(extra_env)
        return subprocess.run(["bash", str(SCRIPTS / "pixel_remote_bootstrap.sh"), *argv],
                              cwd=str(self.repo), env=env, capture_output=True, text=True, timeout=120)
    def cmd(self, proc):
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return [l for l in proc.stdout.splitlines() if l.startswith("CMD:")][0]
    def test_regression_sharded_defaults_threads_6(self):
        c = self.cmd(self.run_bs("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3", "--dry-run"))
        self.assertIn("-- --shard 1/3 --threads 6", c)
    def test_positive_env_and_flag_override_once(self):
        c = self.cmd(self.run_bs("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3", "--dry-run", extra_env={"PIXEL_THREADS": "4"}))
        self.assertIn("--threads 4", c); self.assertNotIn("--threads 6", c)
        c = self.cmd(self.run_bs("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3", "--dry-run", extra_env={"THREADS": "3"}))
        self.assertIn("--threads 3", c)
        c = self.cmd(self.run_bs("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3", "--threads", "2", "--dry-run"))
        self.assertEqual(c.count("--threads"), 1); self.assertIn("--threads 2", c)
        c = self.cmd(self.run_bs("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3", "--dry-run", "--", "--threads", "5"))
        self.assertEqual(c.count("--threads"), 1); self.assertIn("--threads 5", c)
    def test_positive_unsharded_no_default_threads(self):
        c = self.cmd(self.run_bs("--variant", "temurin-jar", "--way", "normal", "--dry-run"))
        self.assertNotIn("--threads", c)
    def test_negative_invalid_threads_refuse(self):
        for env in ({"PIXEL_THREADS": "abc"}, {"PIXEL_THREADS": "0"}, {"THREADS": "-2"}):
            p = self.run_bs("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3", "--dry-run", extra_env=env)
            self.assertNotEqual(p.returncode, 0); self.assertIn("threads", p.stderr.lower())
        p = self.run_bs("--variant", "temurin-jar", "--way", "normal", "--shard", "1/3", "--threads", "0", "--dry-run")
        self.assertNotEqual(p.returncode, 0); self.assertIn("threads", p.stderr.lower())

class OrchestratorThreadsTests(unittest.TestCase):
    def test_positive_default_and_env_override(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            c = orch.build_remote_cmd("temurin-jar", "normal", REV, 1, "~/x")
        self.assertIn("--shard 1/3 --threads 6", c)
        with mock.patch.dict(os.environ, {"PIXEL_THREADS": "4"}, clear=True):
            self.assertIn("--threads 4", orch.build_remote_cmd("temurin-jar", "normal", REV, 2, "~/x"))
        self.assertIn("--threads 2", orch.build_remote_cmd("temurin-jar", "normal", REV, 3, "~/x", threads=2))
    def test_negative_invalid_threads_refuse(self):
        for bad in ("abc", "0", "-1"):
            with self.assertRaises(SystemExit):
                orch.build_remote_cmd("temurin-jar", "normal", REV, 1, "~/x", threads=bad)

if __name__ == "__main__":
    unittest.main()
