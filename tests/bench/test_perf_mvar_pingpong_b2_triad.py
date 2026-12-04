#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mvar-pingpong-b2 triad: counter-gated hysteresis-trim slice.

The slice moves the {@code maybeUninstallLocked} queue scan behind the
hysteresis counter: the scan used to run on every contended slow-path
hand-off (including hot strict-alternation traffic, where it always found
drained queues), and now runs at most once per 64 slow-path ops. Uninstall
still requires a drained scan under the same lock, so stickiness, FIFO,
cancel/async, trace lines, and bank writes are unchanged (INV-RTS-001..004,
INV-STACK-001..005, INV-RTS-004 JMM ordering). Zero new flags, zero
benchmark/symbol mentions in the slice (INV-QUAL-006).

(+) positive: dispatcher-faithful two-seed alternation twins with exact
finals, FIFO three-taker order, waiter steadiness with no overflow deque,
the B2 boundary behavior, MVarPutResume contract legs, and the retained
MVar/weather checks on both flag modes.

(-) negative: empty tryTake / full tryPutDirect misses with flags and no
park, unknown / double / stale-token cancel behavior, stale wake no-op,
read-on-empty park + cancel + retry, loud resume faults, added-lines
workload-identity hygiene, no new runtime properties, benchmarks/
untouched, and the flag-sprawl registry in sync.

regression: the B2 marker and the new check exist only with the slice;
without it the marker vanishes, the new check is absent, and the
uninstall boundary stays at the 64th drained observation (put 127 in the
64-park scenario) instead of the 64th slow-path op (put 64). History legs
pin the introducing commit's parent as the comparison point and assert
the steady-state allocation budget line stays inside the per-hop
envelope. No timing assertions: wall-clock lines are recorded for
evidence only (shared-host nondeterminism).
"""

import os
import re
import shutil
import subprocess
import sys
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
MVAR = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "MVar.java")
PUT_RESUME = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "MVarPutResume.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "MVarPingpongB2Check.java")

NEW_CHECK_CLASS = "ghcjvm.rts.MVarPingpongB2Check"
B2_MARKER = "B2 hysteresis-trim"
W29F_MARKER = "Note [Contended Episode Threading]"
HYSTERESIS_FIELD = "UNINSTALL_HYSTERESIS"

ALLOC_BUDGET_B_PER_HOP = 512.0

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")


def _java_bin():
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _run(cmd, timeout=600):
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=ROOT, check=False, text=True)
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or "") if isinstance(e.stdout, str) else ""
        if isinstance(e.stdout, bytes):
            out = e.stdout.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _read(path):
    with open(path, "r", encoding="utf-8") as fh:
        return fh.read()


def _show_at(ref, path):
    rel = os.path.relpath(path, ROOT)
    try:
        r = subprocess.run(
            ["git", "show", "%s:%s" % (ref, rel)],
            stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
            cwd=ROOT, check=False, timeout=60)
    except subprocess.TimeoutExpired:
        return None
    if r.returncode != 0:
        return None
    return r.stdout.decode("utf-8", "replace")


def _baseline_ref(marker, path):
    rel = os.path.relpath(path, ROOT)
    r = subprocess.run(
        ["git", "log", "--format=%H", "-3", "-S", marker, "--", rel],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if r.returncode != 0:
        return None
    commits = [c for c in r.stdout.split() if c]
    if not commits:
        return None
    intro = commits[-1]
    p = subprocess.run(
        ["git", "log", "--format=%P", "-1", intro],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    if p.returncode != 0:
        return None
    parents = p.stdout.split()
    if not parents:
        return None
    return parents[0]


def _tally_ok(text, tally):
    return ("FAIL " not in text) and (tally in text)


def _added_lines(diff):
    out = []
    for line in diff.splitlines():
        if line.startswith("+") and not line.startswith("+++"):
            out.append(line[1:])
    return "\n".join(out)


class PerfMVarPingpongB2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "Temurin" not in v or "25" not in v:
            raise unittest.SkipTest(
                "Temurin 25 required, saw: %s" % v.strip().splitlines()[:2])
        if not (os.path.isdir(RTS) and os.path.isdir(RTS_TEST)):
            raise unittest.SkipTest("rts build outputs missing; run make first")

    def _check(self, extra_jvm_flags, cls, label):
        cmd = ([_java_bin(), "-Xmx384m", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", RTS + ":" + RTS_TEST, cls])
        r = _run(cmd, timeout=600)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_marker_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B2 marker, the
        counter-gated uninstall shape, and the new check exist only with
        the slice."""
        mvar = _read(MVAR)
        self.assertIn(B2_MARKER, mvar)
        self.assertIn(HYSTERESIS_FIELD, mvar)
        self.assertIn("++c.emptyHandOffs < UNINSTALL_HYSTERESIS", mvar,
                      "counter must gate the scan")
        self.assertIn(W29F_MARKER, mvar)
        self.assertGreaterEqual(
            mvar.count("See Note [Contended Episode Threading]"),
            4,
            "every threaded site must cite the Note (INV-QUAL-004)")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        body = _read(CHECK)
        self.assertIn("MVarPingpongB2Check", body)
        self.assertIn("boundary-flat", body)
        self.assertIn("steady-alloc", body)
        self.assertIn("resume-put-live", body)

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: twins, FIFO, boundary, resume
        contract, negatives, steadiness, plus retained checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        r"MVarPingpongB2Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "mvar-pingpong-b2-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        for cls, tally in (
                ("ghcjvm.rts.MVarCasOptP0Check",
                 "mvar-cas-opt-p0-cases ok"),
                ("ghcjvm.rts.P2MVarThreadRingCheck",
                 "p2-mvar-thread-ring-cases ok"),
                ("ghcjvm.rts.Slot1MVarSingleLockSub2xCheck",
                 "slot1-mvar-single-lock-sub2x-cases ok"),
                ("ghcjvm.rts.Slot2MVarDispatchTrimCheck",
                 "slot2-mvar-dispatch-trim-cases ok"),
                ("ghcjvm.rts.MVarHandoffEpisodeOptCheck",
                 "mvar-handoff-episode-opt-cases ok"),
                ("ghcjvm.rts.MVarMissEntryCheck",
                 "mvar-miss-entry-cases ok"),
                ("ghcjvm.rts.Wave33JMVarSingleCapAndSyncFastCheck",
                 "wave33j-mvar-single-cap-and-sync-fast-cases ok"),
                ("ghcjvm.rts.Wave40MVarStmFastPathCheck",
                 "wave40-mvar-stm-fast-path-cases ok"),
                ("ghcjvm.rts.Wave42MVarStmFastPathCheck",
                 "wave42-mvar-stm-fastpath-cases ok")):
            r = self._check([], cls, cls)
            self.assertTrue(
                _tally_ok(r.stdout, tally),
                "%s must pass default flags\n%s" % (cls, r.stdout[-4000:]))

    def test_positive_checks_user_ffi_flags(self):
        """Positive legs, second flag mode: user-FFI allowed (sync-fast
        gates armed, tracing off)."""
        flags = ["-Dghcjvm.allowUserFfi=true"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        r"MVarPingpongB2Check allowUserFfi flags")
        self.assertTrue(
            _tally_ok(r.stdout, "mvar-pingpong-b2-cases ok"),
            "new check must pass allowUserFfi flags\n%s" % r.stdout[-4000:])
        for cls, tally in (
                ("ghcjvm.rts.MVarCasOptP0Check",
                 "mvar-cas-opt-p0-cases ok"),
                ("ghcjvm.rts.P2MVarThreadRingCheck",
                 "p2-mvar-thread-ring-cases ok"),
                ("ghcjvm.rts.Slot1MVarSingleLockSub2xCheck",
                 "slot1-mvar-single-lock-sub2x-cases ok"),
                ("ghcjvm.rts.Slot2MVarDispatchTrimCheck",
                 "slot2-mvar-dispatch-trim-cases ok"),
                ("ghcjvm.rts.Wave33JMVarSingleCapAndSyncFastCheck",
                 "wave33j-mvar-single-cap-and-sync-fast-cases ok"),
                ("ghcjvm.rts.Wave40MVarStmFastPathCheck",
                 "wave40-mvar-stm-fast-path-cases ok")):
            r = self._check(flags, cls, cls)
            self.assertTrue(
                _tally_ok(r.stdout, tally),
                "%s must pass allowUserFfi flags\n%s" % (cls, r.stdout[-4000:]))

    def test_steady_budget_and_evidence(self):
        """Steady-state budget: the allocation line parses and stays
        inside the per-hop envelope; the wall line parses (recorded for
        evidence, never asserted)."""
        r = self._check([], NEW_CHECK_CLASS, "steady budget probe")
        wall = None
        alloc = None
        for line in r.stdout.splitlines():
            m = re.search(r"b2-steady-wall ([0-9.]+) ns/hop", line)
            if m:
                wall = float(m.group(1))
            m = re.search(r"b2-steady-alloc ([0-9.]+) B/hop", line)
            if m:
                alloc = float(m.group(1))
        self.assertIsNotNone(wall, "steady wall line must print")
        self.assertIsNotNone(alloc, "steady alloc line must print")
        self.assertGreater(wall, 0.0)
        self.assertLess(alloc, ALLOC_BUDGET_B_PER_HOP,
                        "per-hop alloc must stay in budget")
        self.assertIn("ok b2-alloc-steady", r.stdout)
        self.assertIn("ok b2-no-overflow-deque", r.stdout)
        print("steady-wall-ns-per-hop=%s steady-alloc-B-per-hop=%s"
              % (wall, alloc))

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: no workload-identity tokens in the slice's
        added lines, no new runtime properties, no new benchmark corpora,
        registry in sync."""
        diff = _run(["git", "diff", "--", "jvm/rts/src/ghcjvm/rts/MVar.java",
                         "jvm/rts/src/ghcjvm/rts/MVarPutResume.java"],
                        timeout=60).stdout
        added = _added_lines(diff)
        for token in ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                      "mvar-pingpong", "MVAR_PINGPONG", "THREAD_RING"):
            self.assertNotIn(token, added, "slice added lines: " + token)
        new_props = _read(MVAR).count(
            "System.getProperty")
        ref = _baseline_ref(B2_MARKER, MVAR)
        if ref is None:
            self.skipTest("no .git history available; property compare skipped")
        old_mvar = _show_at(ref, MVAR)
        if old_mvar is None:
            self.skipTest("no baseline bytes available; property compare skipped")
        old_props = old_mvar.count("System.getProperty")
        self.assertEqual(new_props, old_props, "no new runtime flags")
        bench_diff = _run(
            ["git", "diff", "--name-only", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_diff, "",
                         "benchmarks/ must stay untouched\n%s" % bench_diff)
        bench_status = _run(
            ["git", "status", "--porcelain", "--", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(bench_status, "",
                         "benchmarks/ must stay clean\n%s" % bench_status)
        registry = os.path.join(
            ROOT, "docs", "reports", "flag-sprawl-registry.json")
        if not os.path.isfile(registry):
            self.skipTest("flag-sprawl registry absent from sparse checkout; "
                          "property parity above is the gate")
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        self.assertEqual(
            r.returncode, 0,
            "flag-sprawl registry must stay in sync\n%s" % r.stdout[-4000:])

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the boundary regression leg fails there."""
        ref = _baseline_ref(B2_MARKER, MVAR)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old_mvar = _show_at(ref, MVAR)
        if old_mvar is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn(B2_MARKER, old_mvar)
        self.assertNotIn("if (!queuesEmptyIn(c))", old_mvar)


if __name__ == "__main__":
    unittest.main()
