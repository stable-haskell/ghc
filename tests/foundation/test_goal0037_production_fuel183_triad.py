#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 fuel183 triad: cached terminal rethrows charge scheduler fuel.

Regression: a long finite ExitFailure(throw previous) chain, every
lazy field pre-forced to a cached raise, driven at terminal fuel 1
through the production retained-frame shape yields per re-handling
and still publishes silent 9 (pre-fix: zero yields, whole chain in
one quantum; the self-rethrow cycle never returns to dispatch).
Positive (+): short chains and a direct cached field settle at
fuel 1 with yields. Negative (-): an unbounded self-rethrow cycle
yields repeatedly under a bounded probe without publishing any
exit, and a cached non-exit raise fails closed to reported 1.
Real AdjFuel183Check over AdjWake129Codes/Support, empty cwd.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
CHECKS = [ROOT / "jvm/rts/test/ghcjvm/rts/AdjFuel183Check.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjWake129Codes.java",
          ROOT / "jvm/rts/test/ghcjvm/rts/AdjWake129Support.java"]
SRC = ROOT / "jvm/rts/src"


def find_tool(name):
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", name)] if os.environ.get("JAVA_HOME") else [])
    cands += sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/" + name)) + [shutil.which(name) or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")


def run(cmd, cwd):
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        pol = ("(version 1)(allow default)(deny network*)(deny file-write*)"
               f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
               '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", pol, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=600)


class AdjFuel183Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        for check in CHECKS:
            assert len(check.read_text().splitlines()) <= 150, f"{check.name} must stay <=150 LOC"
        tmp = tempfile.TemporaryDirectory(prefix="adjfuel183-"); cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name); (cls.work / "classes").mkdir(); (cls.work / "empty-cwd").mkdir()
        assert not (cls.work / "empty-cwd" / "jvm").exists()
        p = run([cls.javac, "-d", str(cls.work / "classes"), "-sourcepath", str(SRC),
                 *[str(c) for c in CHECKS]], cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr)[-3000:]
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData",
                        "-XX:ActiveProcessorCount=2", "-Xmx512m", "-Xverify:all",
                        "-cp", str(cls.work / "classes"), "ghcjvm.rts.AdjFuel183Check"],
                       cls.work / "empty-cwd")
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_long_cached_chain_yields_at_fuel1(self):
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.long-finite-cached-chain-fuel1-yields", self.out)
        self.assertNotIn("FAIL ", self.out)
        self.assertIn("adjfuel183 passed=5 failed=0", self.out)

    def test_positive_short_and_direct_cached_settle(self):
        self.assertIn("ok positive.short-cached-chain-fuel1", self.out)
        self.assertIn("ok positive.direct-cached-field-fuel1", self.out)

    def test_negative_cycle_bounded_and_nonexit_fails_closed(self):
        self.assertIn("ok negative.self-rethrow-cycle-bounded-yields", self.out)
        self.assertIn("ok negative.cached-nonexit-fails-closed-fuel1", self.out)


if __name__ == "__main__":
    unittest.main()
