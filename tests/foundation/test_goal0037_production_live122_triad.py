#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (live122) triad: accepted adjustor calls finish after free.

Regression: accepted (caller parked, callback READY on the same
Scheduler) but freed before dispatch, still runs once (data checked,
job root released exactly once) -- independent of any safe-io worker
exhaustion. Positive (+): freed from inside the running callback.
Negative (-): freed-before-submit, stale re-call and double-free refuse
loudly, callback never re-runs. Deterministic predispatch bracket (no
sleeps, no worker count); real AdjFreeQueued122Check, empty cwd.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AdjFreeQueued122Check.java"
SRC = ROOT / "jvm/rts/src"

def find_tool(name):
    cands = ([os.path.join(os.environ["JAVA_HOME"], "bin", name)] if os.environ.get("JAVA_HOME") else [])
    cands += sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}")) + [shutil.which(name) or ""]
    return next((c for c in cands if c and Path(c).is_file()), "")

def run(cmd, cwd):
    if sys.platform == "darwin" and Path(cmd[0]).name == "java":
        pol = ("(version 1)(allow default)(deny network*)(deny file-write*)"
               f'(allow file-write* (subpath "{cwd.resolve()}") (literal "/dev/null"))'
               '(deny file-read* (subpath "/Users"))')
        cmd = ["/usr/bin/sandbox-exec", "-p", pol, *cmd]
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=600)

class AdjFreeQueued122Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        assert len(CHECK.read_text().splitlines()) <= 150, "Java check must stay <=150 LOC"
        tmp = tempfile.TemporaryDirectory(prefix="adjfree122-"); cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name); (cls.work / "classes").mkdir(); (cls.work / "empty-cwd").mkdir()
        assert not (cls.work / "empty-cwd" / "jvm").exists()
        p = run([cls.javac, "-d", str(cls.work / "classes"), "-sourcepath", str(SRC), str(CHECK)], cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr)[-3000:]
        cls.proc = run([cls.java, "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData",
                        "-XX:ActiveProcessorCount=2", "-Xmx512m", "-Xverify:all",
                        "-cp", str(cls.work / "classes"), "ghcjvm.rts.AdjFreeQueued122Check"],
                       cls.work / "empty-cwd")
        cls.out = cls.proc.stdout + cls.proc.stderr
    def test_regression_free_while_queued_completes(self):
        self.assertEqual(self.proc.returncode, 0, self.out[-3000:])
        self.assertIn("\nok regression.free-while-queued-completes", "\n" + self.out)
        self.assertNotIn("FAIL ", self.out)
        self.assertIn("adjfree122 passed=3 failed=0", self.out)
    def test_positive_free_while_running_completes(self):
        self.assertIn("ok positive.free-while-running-completes", self.out)
    def test_negative_freed_before_submit_refused(self):
        self.assertIn("ok negative.freed-before-submit-refused", self.out)

if __name__ == "__main__":
    unittest.main()
