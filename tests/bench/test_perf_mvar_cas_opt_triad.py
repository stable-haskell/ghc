#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mvar-cas-opt triad: contended MVar episode threading + pointer-CAS
monitor closure (+ / - / regression).

The slice under test threads the witnessed Contended episode through the
takeSlow empty arm and the park/link channel (two fewer volatile state
re-reads per parked take, identical wake/queue/trace/bank behavior) and
tightens the Addr pointer-CAS critical section (hoisted segment/token
locals, box-free update word, one dead closed re-check removed under the
already-held monitor). No benchmark, symbol, or workload identity appears
on these paths (INV-QUAL-006): every leg below uses synthetic integers,
strings, and small native cells; no new -Dghcjvm.* flags were added.

(+) positive: pong/ring twins (two seeds, put + sync-fast variants), FIFO
three-taker order, waiter steadiness with no overflow deque, a real-thread
conservation hammer, CAS win/lose witness laws, exchange prior decode with
adjacent-cell preservation, and NAND single-CX witness laws on both lanes.

(-) negative: empty tryTake / full tryPutDirect / sync-fast misses with
flags and no park, unknown / double / stale-token cancel behavior, stale
wake no-op, and every pointer-CAS guard (null, static, wrong profile,
closed owner, out-of-span, misaligned, unregistered, null expected/update).

regression: the Note markers and the new check exist only with the slice;
without it the markers vanish and MVarCasOptP0Check is absent so the runs
below fail. History legs pin the introducing commit's parent as the
comparison point, mirror one workload .hs source for protocol context, and
assert the steady-state allocation budget line stays within the per-hop
envelope (one fresh edge identity per park plus the synthetic box, no
waiter/node/deque/message churn). No timing assertions: wall-clock lines
are recorded for evidence only (shared-host nondeterminism).
"""

import hashlib
import os
import re
import shutil
import subprocess
import sys
import unittest

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__ + "/../")))
ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
MVAR = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "MVar.java")
ADDR_ATOMIC = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "AddrPointerAtomicOps.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "MVarCasOptP0Check.java")
BENCH_HS = os.path.join(
    ROOT, "benchmarks", "suite", "tier3", "mvar-pingpong", "Main.hs")

NEW_CHECK_CLASS = "ghcjvm.rts.MVarCasOptP0Check"
MV_EPISODE_MARKER = "Note [Contended Episode Threading]"
POINTER_MONITOR_MARKER = "Note [Pointer-CAS Monitor Closure]"
LINKING_FIELD = "linkingContended"

EPISODE_SEE_COUNT_MIN = 4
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


class PerfMVarCasOptTriad(unittest.TestCase):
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

    def test_marker_and_overloads_exist(self):
        """Regression leg 1 (fails pre-slice): the two Note markers, the
        stashed-episode field, and the new check exist only with the slice."""
        mvar = _read(MVAR)
        addr = _read(ADDR_ATOMIC)
        self.assertIn(MV_EPISODE_MARKER, mvar)
        self.assertIn(LINKING_FIELD, mvar)
        self.assertIn("linkingContended = known", mvar)
        self.assertGreaterEqual(
            mvar.count("See Note [Contended Episode Threading]"),
            EPISODE_SEE_COUNT_MIN,
            "every threaded site must cite the Note (INV-QUAL-004)")
        self.assertIn(POINTER_MONITOR_MARKER, addr)
        self.assertIn("See Note [Pointer-CAS Monitor Closure]", addr)
        self.assertNotIn("UpdateWord", addr,
                         "the one-shot update box must be gone")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        self.assertIn("MVarCasOptP0Check", _read(CHECK))
        self.assertIn("hammer-final", _read(CHECK))
        self.assertIn("steady-alloc", _read(CHECK))

    # ---------------------------------------------------------- positive (+)

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: pong/ring twins, FIFO, steadiness,
        pointer-CAS laws, NAND laws, and the threaded hammer."""
        r = self._check([], NEW_CHECK_CLASS,
                        r"MVarCasOptP0Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "mvar-cas-opt-p0-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        r = self._check([], "ghcjvm.rts.P2MVarThreadRingCheck",
                        "mvar ring twin")
        self.assertTrue(
            _tally_ok(r.stdout, "p2-mvar-thread-ring-cases ok"),
            "ring twin must pass\n%s" % r.stdout[-4000:])
        r = self._check([], "ghcjvm.rts.MVarHandoffEpisodeOptCheck",
                        "handoff episode opt")
        self.assertTrue(
            _tally_ok(r.stdout, "mvar-handoff-episode-opt-cases ok"),
            "episode opt must pass\n%s" % r.stdout[-4000:])
        r = self._check([], "ghcjvm.rts.Slot5AtomicPrimopsCasSub2xCheck",
                        "atomic primops CAS sub2x")
        self.assertTrue(
            _tally_ok(r.stdout, "sub2x-atomic-primops-cas-cases ok"),
            "slot5 must pass\n%s" % r.stdout[-4000:])
        r = self._check([], "ghcjvm.rts.AddrPointerAtomicCheck",
                        "addr pointer atomic")
        self.assertIn("addrpointeratomic-rts-checks", r.stdout)
        r = self._check([], "ghcjvm.rts.AtomicNandCheck", "atomic nand")
        self.assertIn("atomic-nand-checks", r.stdout)

    def test_positive_checks_interpreted_flags(self):
        """Positive legs, second flag mode: -Xint with user-FFI and
        counters enabled."""
        flags = ["-Xint", "-Dghcjvm.allowUserFfi=true",
                 "-Dghcjvm.rts.counters=true"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        r"MVarCasOptP0Check -Xint flags")
        self.assertTrue(
            _tally_ok(r.stdout, "mvar-cas-opt-p0-cases ok"),
            "new check must pass -Xint flags\n%s" % r.stdout[-4000:])
        for cls, tally in (
                ("ghcjvm.rts.P2MVarThreadRingCheck",
                 "p2-mvar-thread-ring-cases ok"),
                ("ghcjvm.rts.Slot1MVarSingleLockSub2xCheck",
                 "slot1-mvar-single-lock-sub2x-cases ok"),
                ("ghcjvm.rts.Slot2MVarDispatchTrimCheck",
                 "slot2-mvar-dispatch-trim-cases ok"),
                ("ghcjvm.rts.MVarMissEntryCheck",
                 "mvar-miss-entry-cases ok")):
            r = self._check(flags, cls, cls)
            self.assertTrue(
                _tally_ok(r.stdout, tally),
                "%s must pass -Xint flags\n%s" % (cls, r.stdout[-4000:]))

    def test_steady_budget_and_evidence(self):
        """Steady-state budget: the allocation line parses and stays
        inside the per-hop envelope; the wall line parses (recorded for
        evidence, never asserted)."""
        r = self._check([], NEW_CHECK_CLASS, "steady budget probe")
        wall = None
        alloc = None
        for line in r.stdout.splitlines():
            m = re.search(r"p0-steady-wall ([0-9.]+) ns/hop", line)
            if m:
                wall = float(m.group(1))
            m = re.search(r"p0-steady-alloc ([0-9.]+) B/hop", line)
            if m:
                alloc = float(m.group(1))
        self.assertIsNotNone(wall, "steady wall line must print")
        self.assertIsNotNone(alloc, "steady alloc line must print")
        self.assertGreater(wall, 0.0)
        self.assertLess(alloc, ALLOC_BUDGET_B_PER_HOP,
                        "per-hop alloc must stay in budget")
        self.assertIn("ok p0-alloc-steady", r.stdout)
        self.assertIn("ok p0-no-overflow-deque", r.stdout)
        print("steady-wall-ns-per-hop=%s steady-alloc-B-per-hop=%s"
              % (wall, alloc))

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: no workload-identity tokens in the slice, no
        new runtime properties, no new benchmark corpora, registry in
        sync."""
        diff = _run(["git", "diff", "--", "jvm/rts/src/ghcjvm/rts/MVar.java",
                         "jvm/rts/src/ghcjvm/rts/AddrPointerAtomicOps.java"],
                        timeout=60).stdout
        for token in ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                      "mvar-pingpong", "MVAR_PINGPONG", "THREAD_RING"):
            self.assertNotIn(token, diff, "slice diff: " + token)
        new_props = _read(MVAR).count(
            "System.getProperty") + _read(ADDR_ATOMIC).count(
            "System.getProperty")
        ref = _baseline_ref(LINKING_FIELD, MVAR)
        if ref is None:
            self.skipTest("no .git history available; property compare skipped")
        old_mvar = _show_at(ref, MVAR)
        old_addr = _show_at(ref, ADDR_ATOMIC)
        if old_mvar is None or old_addr is None:
            self.skipTest("no baseline bytes available; property compare skipped")
        old_props = old_mvar.count("System.getProperty") + old_addr.count(
            "System.getProperty")
        self.assertEqual(new_props, old_props, "no new runtime flags")
        assert_no_bench = _run(
            ["git", "status", "--porcelain", "benchmarks/"],
            timeout=60).stdout.strip()
        self.assertEqual(assert_no_bench, "",
                         "benchmarks/ must stay untouched\n%s" % assert_no_bench)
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
        slice marker, so the regression leg above fails there."""
        ref = _baseline_ref(LINKING_FIELD, MVAR)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old_mvar = _show_at(ref, MVAR)
        old_addr = _show_at(ref, ADDR_ATOMIC)
        if old_mvar is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn(LINKING_FIELD, old_mvar)
        self.assertNotIn(MV_EPISODE_MARKER + "]: the parking trajectory",
                         old_mvar)
        if old_addr is not None:
            self.assertNotIn(POINTER_MONITOR_MARKER, old_addr)


if __name__ == "__main__":
    unittest.main()
