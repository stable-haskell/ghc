#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (own178) triad: non-owner safe-point delivery schedules.

Regression: a bound carrier reaching a safe point while the owner
holds its OwnerActivity must poll only its own fiber's pending work
(pre-fix drained the inbox and faulted "owner activity owned by
another thread", delivery lost), including the initially-unbound
capability where the fiber's bound carrier is still excluded; owner
enqueue vs carrier dequeue on the pending deque is serialized (pre-fix
the pollFirst head advance raced addFirst and stranded the newer
request). The exact removed-barrier java163.out schedule (no
entered/release latches, owner pumps immediately after startChain)
delivers at the timer wake (pre-fix calls=0 plus the owner fault).
Positive (+): dispatch-marker claimed targets are not delivered into
by owner direct or inbox-message throwTo; the sender parks inside the
delivery lock section and the carrier's own safe-point poll delivers
and releases it (never stranded BLOCKED on a delivered request).
Negative (-): masked-uninterruptible and revoked requests refuse
delivery at a non-owner poll, pending retained / dropped undelivered.
Real OwnerPoll178Check (default and -Dghcjvm.fastRuntime=true) +
OwnerMarker178Check + OwnerJava163Check over AdjWake129 support,
empty cwd, latch/RtsLock barriers only (no sleeps, no retries).
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
TEST = ROOT / "jvm/rts/test/ghcjvm/rts"
CHECKS = [TEST / "OwnerPoll178Check.java",
          TEST / "OwnerMarker178Check.java",
          TEST / "OwnerJava163Check.java",
          TEST / "Owner178Support.java",
          TEST / "AdjWake129Codes.java",
          TEST / "AdjWake129Support.java"]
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

class OwnerPoll178Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.java, cls.javac = find_tool("java"), find_tool("javac")
        assert cls.java and cls.javac, "Temurin 25 java/javac not found"
        for check in CHECKS:
            assert len(check.read_text().splitlines()) <= 150, f"{check.name} must stay <=150 LOC"
        tmp = tempfile.TemporaryDirectory(prefix="ownerpoll178-"); cls.addClassCleanup(tmp.cleanup)
        cls.work = Path(tmp.name); (cls.work / "classes").mkdir(); (cls.work / "empty-cwd").mkdir()
        assert not (cls.work / "empty-cwd" / "jvm").exists()
        p = run([cls.javac, "-d", str(cls.work / "classes"), "-sourcepath", str(SRC), *[str(c) for c in CHECKS]], cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr)[-3000:]
        cls.procs, cls.out = {}, ""
        base = [cls.java, "--enable-native-access=ALL-UNNAMED", "-XX:-UsePerfData",
                "-XX:ActiveProcessorCount=2", "-Xmx512m", "-Xverify:all",
                "-cp", str(cls.work / "classes")]
        runs = [("OwnerPoll178Check", base + ["ghcjvm.rts.OwnerPoll178Check"]),
                ("OwnerPoll178CheckFast", base + ["-Dghcjvm.fastRuntime=true",
                                                  "ghcjvm.rts.OwnerPoll178Check", "fast"]),
                ("OwnerMarker178Check", base + ["ghcjvm.rts.OwnerMarker178Check"]),
                ("OwnerJava163Check", base + ["ghcjvm.rts.OwnerJava163Check"])]
        for name, cmd in runs:
            proc = run(cmd, cls.work / "empty-cwd")
            cls.procs[name], cls.out = proc, cls.out + proc.stdout + proc.stderr

    def test_regression_nonowner_safe_point_owner_open_default_and_fast(self):
        self.assertEqual(self.procs["OwnerPoll178Check"].returncode, 0, self.out[-3000:])
        self.assertEqual(self.procs["OwnerPoll178CheckFast"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.nonowner-safe-point-owner-open", self.out)
        self.assertIn("ownerpoll178 passed=2 failed=0", self.out)
        self.assertIn("ownerpoll178fast passed=2 failed=0", self.out)
        self.assertNotIn("FAIL ", self.out)

    def test_regression_unbound_exclusion_and_locked_dequeue_enqueue(self):
        self.assertIn("ok regression.nonowner-unbound-bound-carrier-excluded", self.out)
        self.assertIn("ok regression.pending-dequeue-vs-enqueue-locked", self.out)

    def test_positive_marker_direct_and_message_carrier_delivery(self):
        self.assertEqual(self.procs["OwnerMarker178Check"].returncode, 0, self.out[-3000:])
        self.assertIn("ok positive.marker-direct-park-carrier-deliver", self.out)
        self.assertIn("ok positive.marker-message-defer-carrier-deliver", self.out)
        self.assertIn("ownermarker178 passed=3 failed=0", self.out)

    def test_negative_masked_and_revoked_nonowner_poll(self):
        self.assertIn("ok negative.masked-and-revoked-nonowner-poll", self.out)

    def test_regression_java163_removed_barrier_schedule(self):
        self.assertEqual(self.procs["OwnerJava163Check"].returncode, 0, self.out[-3000:])
        self.assertIn("ok regression.java163-removed-barrier-at-wake", self.out)
        self.assertIn("ownerjava163178 passed=2 failed=0", self.out)

if __name__ == "__main__":
    unittest.main()
