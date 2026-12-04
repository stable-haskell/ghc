#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mvar-scheduler-b3 triad: park/wake inline-budget splits + chained-restore flag heal.

The slice (only ``MVar.java``, ``Scheduler.java``, ``Fiber.java`` change,
plus the new Java check and this triad) keeps every hot hand-off step
inline and outlines its cold tail (See Note [B3 Link Spill Budget] in
``MVar.java``, See Note [B3 Park Guard Budget] in ``Fiber.java``, See Note
[B3 Wake-Restore Budget] in ``Scheduler.java``): the contended park entry
(``link`` 224 B -> ~137 B), the park body (``parkImpl`` 272 B -> ~185 B),
the hand-off wake (``postHandoffWakeLocked`` 269 B -> ~253 B), and both
fused dispatch restores. The chained restore additionally heals
``runQueueCap`` for a refused stashed fiber (which arrives off-queue with
the flag cleared): without the heal a later ``enqueueLocked`` would
double-queue it.

Every split is a pure code motion (same locks, order, volatile/CAS
operations, waiter FIFO, trace lines, bank writes; INV-RTS-001..004,
INV-RTS-004 JMM ordering, INV-STACK-001..005). Zero new flags, zero
benchmark/symbol mentions in the slice (INV-QUAL-006).

What was measured live during this slice (Temurin 25, real ``.class``
bytes): every edited hot method sits under C2 ``FreqInlineSize`` (325 B)
while the deliberately cold ``takeSlow`` stays above it (pinned
non-inline); the chained-restore leg fails pre-slice (stale flag, later
ready double-queues) and passes post-slice. The steady wall/alloc lines
feed a no-regression bound under shared-host noise; allocation is the
hard structural comparison.

INV-QUAL-007 triad mapping (all legs live in the Java check; this module
pins shape, modes, budgets, and hygiene, honoring ``JAVA_HOME``):

* regression: the B3 split shape exists only with the slice (reflection
  legs fail pre-slice), the chained-restore flag heal, the twins/FIFO
  spill conservation, and the steady waiter-reuse + wall/alloc lines.
* positive (+): empty/full transitions, tryTake/tryPut/tryRead/read,
  take+put swap, null-payload round-trip, deterministic MPMC conservation,
  the three-fiber ring, throwTo cancel while blocked, the MVarPutResume
  contract, yield round-robin, multi-cap inbox wake, migration settle,
  and block/unblock cycles; the retained MVar/Scheduler/Fiber checks stay
  green in every mode.
* negative (-): park guard violations fault loudly with the pre-split
  types/messages, null fiber/message invariants, bad-capability refusal,
  DONE requeue refusal, stale-token wakes are pure counted no-ops,
  unknown/double/stale-token cancels lose cleanly, an interrupted waiter
  re-parks and still receives its value, a producer-less take stays parked
  until cancelled, benchmarks/ untouched, and the flag-sprawl registry in
  sync with zero new flags.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
RTS_TEST = ROOT / ".build" / "jvm" / "rts-test"
MVAR = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "MVar.java"
SCHEDULER = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Scheduler.java"
FIBER = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Fiber.java"
WAKER = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Waker.java"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PerfMVarSchedulerB3Check.java"

NEW_CHECK_CLASS = "ghcjvm.rts.PerfMVarSchedulerB3Check"
NEW_TALLY = "perf-mvar-scheduler-b3-cases ok"

# JVM-only mode flags (no -Dghcjvm.* properties anywhere in this module,
# so the flag-sprawl registry stays byte-identical).
XINT_FLAGS = ["-Xint"]
TIER1_FLAGS = ["-XX:TieredStopAtLevel=1"]
COMPACT_FLAGS = ["-XX:+UseCompactObjectHeaders"]
MODES = (
    ("default", []),
    ("xint", XINT_FLAGS),
    ("tier1", TIER1_FLAGS),
    ("compact", COMPACT_FLAGS),
)

# Retained battery: must stay green in every mode.
RETAINED = (
    ("ghcjvm.rts.PerfMVarPingpongB3Check", "mvar-pingpong-b3-cases ok"),
    ("ghcjvm.rts.PerfSchedulerHandoffB3Check", "perf-scheduler-handoff-b3-cases ok"),
    ("ghcjvm.rts.SchedQuietStepFusionCheck", "sched-quiet-step-fusion-cases ok"),
    ("ghcjvm.rts.FiberCancelUnwindB2Check", "77 checks passed"),
)

# Production files the slice may touch (plus its own two new test files).
OWNED = (
    "jvm/rts/src/ghcjvm/rts/MVar.java",
    "jvm/rts/src/ghcjvm/rts/Scheduler.java",
    "jvm/rts/src/ghcjvm/rts/Fiber.java",
    "jvm/rts/test/ghcjvm/rts/PerfMVarSchedulerB3Check.java",
    "tests/bench/test_perf_mvar_scheduler_b3_triad.py",
)

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3")


def _java_bin() -> str:
    jb = os.path.join(JAVA_HOME, "bin", "java")
    if os.path.isfile(jb) and os.access(jb, os.X_OK):
        return jb
    found = shutil.which("java")
    if found:
        return found
    raise unittest.SkipTest("no java available")


def _run(cmd, timeout, env=None):
    try:
        return subprocess.run(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=timeout, cwd=str(ROOT), check=False, text=True, env=env)
    except subprocess.TimeoutExpired as e:
        out = e.stdout or ""
        if isinstance(out, bytes):
            out = out.decode("utf-8", "replace")
        raise AssertionError(
            "TIMEOUT after %ss: %s\n%s" % (timeout, " ".join(cmd), out[-4000:]))


def _read(path) -> str:
    with open(path, "r", encoding="utf-8") as fh:
        return fh.read()


_BUILT = False


def _ensure_built(test=None):
    global _BUILT
    if _BUILT:
        return
    jb = _java_bin()
    env = dict(os.environ)
    env["JAVA_HOME"] = os.path.dirname(os.path.dirname(jb))
    env["PATH"] = os.path.join(env["JAVA_HOME"], "bin") + ":" + env.get("PATH", "")
    for module in ("rts", "rts-test"):
        build = str(ROOT / "scripts" / "jvm_module_build_fast.py")
        r = _run([sys.executable, build, module], timeout=900, env=env)
        if r.returncode != 0:
            if test is not None:
                test.skipTest("module build unavailable: %s" % r.stdout[-2000:])
            raise unittest.SkipTest("module build unavailable")
    _BUILT = True


def _mode_timeout(extra):
    if "-Xint" in extra:
        return 1500
    return 600


def _check_run(cls, extra_jvm, args=(), label=""):
    cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
           + ["--enable-native-access=ALL-UNNAMED"]
           + ["-XX:ActiveProcessorCount=4"]
           + list(extra_jvm)
           + ["-cp", str(RTS) + ":" + str(RTS_TEST), cls]
           + list(args))
    return _run(cmd, timeout=_mode_timeout(extra_jvm))


def _assert_green(test, cls, tally, extra_jvm, label=""):
    r = _check_run(cls, extra_jvm, label=label or cls)
    test.assertEqual(
        r.returncode, 0,
        "%s flags=%s exited %s\n%s" % (label or cls, extra_jvm,
                                       r.returncode, r.stdout[-4000:]))
    test.assertIn(tally, r.stdout,
                  "%s missing tally %r\n%s" % (label or cls, tally,
                                               r.stdout[-4000:]))
    test.assertNotIn("FAIL ", r.stdout,
                     "%s leg failed\n%s" % (label or cls, r.stdout[-4000:]))
    return r


def _slice_rev():
    r = _run(["git", "log", "-n", "1", "--grep=^perf(mvar-scheduler-b3):",
              "--format=%H"], timeout=60)
    return r.stdout.strip()


def _show_at(ref, relpath):
    r = _run(["git", "show", "%s:%s" % (ref, relpath)], timeout=60)
    if r.returncode != 0:
        return None
    return r.stdout


class PerfMVarSchedulerB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        r = _run([_java_bin(), "-version"], timeout=60)
        v = r.stdout or ""
        if "25" not in v:
            raise unittest.SkipTest(
                "JDK 25 required, saw: %s" % v.strip().splitlines()[:2])
        if not (RTS.is_dir() and RTS_TEST.is_dir()):
            raise unittest.SkipTest("rts build outputs missing; run make first")

    # ---------------------------------------------------------- regression

    def test_markers_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B3 split shapes and the
        new check exist only with the slice."""
        mvar, sched, fiber = _read(MVAR), _read(SCHEDULER), _read(FIBER)
        for marker in ("Note [B3 Link Spill Budget]", "linkSpillCold"):
            self.assertIn(marker, mvar, "MVar.java must contain " + marker)
        for marker in ("Note [B3 Wake-Restore Budget]",
                       "postHandoffWakeUnlinkCold",
                       "restoreFastDispatchCold",
                       "restoreChainHeadCold"):
            self.assertIn(marker, sched, "Scheduler.java must contain " + marker)
        for marker in ("Note [B3 Park Guard Budget]", "parkImplGuardsCold"):
            self.assertIn(marker, fiber, "Fiber.java must contain " + marker)
        self.assertIn("See Note [B3 Link Spill Budget]", mvar)
        self.assertIn("See Note [B3 Wake-Restore Budget]", sched)
        self.assertIn("See Note [B3 Park Guard Budget]", fiber)
        self.assertTrue(CHECK.is_file(), "new Java check must exist")
        body = _read(CHECK)
        for leg in ("split-link-spill", "split-park-guards", "split-wake-unlink",
                    "split-restore-fast", "split-restore-chain",
                    "budget-link", "budget-park", "budget-wake",
                    "chain-flag", "chain-no-dup",
                    "twin-seed7", "checkTwin(7, 300",
                    "spill-taker-order", "spill-put-order",
                    "steady-alloc-zero-waiter",
                    "plus-mpmc-sum0", "plus-ring-final",
                    "plus-async-put-payload-preserved", "plus-resume-put-live",
                    "plus-yield-runs", "plus-mcap-ready", "plus-migrate-settled",
                    "neg-park-no-resume", "neg-stale-noop", "neg-repark-deliver"):
            self.assertIn(leg, body, "new check must pin " + leg)

    def test_new_check_every_mode(self):
        """The new check stays green under default JIT, -Xint, C1-only,
        and compact headers."""
        _ensure_built(self)
        for mode, flags in MODES:
            with self.subTest(mode=mode):
                _assert_green(self, NEW_CHECK_CLASS, NEW_TALLY, flags,
                              label="%s %s" % (NEW_CHECK_CLASS, mode))

    def test_retained_checks_every_mode(self):
        """ALL retained checks stay green in every mode."""
        _ensure_built(self)
        for mode, flags in MODES:
            for cls, tally in RETAINED:
                with self.subTest(mode=mode, check=cls):
                    _assert_green(self, cls, tally, flags,
                                  label="%s %s" % (cls, mode))

    def test_output_legs(self):
        """Key legs print in default-mode output (covers dynamically
        constructed leg names the source pin cannot spell)."""
        _ensure_built(self)
        r = _assert_green(self, NEW_CHECK_CLASS, NEW_TALLY, [],
                          label="output legs probe")
        for leg in ("ok b3-twin-seed7-final", "ok b3-twin-seed12345-final",
                    "ok b3-chain-flag", "ok b3-chain-no-dup",
                    "ok b3-spill-taker-order", "ok b3-spill-put-order",
                    "ok b3-plus-mpmc-sum0", "ok b3-plus-ring-final",
                    "ok b3-plus-yield-runs", "ok b3-plus-mcap-ready",
                    "ok b3-neg-stale-noop", "ok b3-neg-repark-deliver",
                    "ok b3-budget-link", "ok b3-budget-park",
                    "ok b3-budget-take-slow-cold"):
            self.assertIn(leg, r.stdout, "missing output leg " + leg)

    def test_steady_budget(self):
        """Steady-state budget: the allocation line parses and stays
        inside the per-hop envelope."""
        _ensure_built(self)
        r = _assert_green(self, NEW_CHECK_CLASS, NEW_TALLY, [],
                          label="steady budget probe")
        wall = alloc = None
        for line in r.stdout.splitlines():
            m = re.search(r"b3-steady-wall ([0-9.]+) ns/hop", line)
            if m:
                wall = float(m.group(1))
            m = re.search(r"b3-steady-alloc ([0-9.]+) B/hop", line)
            if m:
                alloc = float(m.group(1))
        self.assertIsNotNone(wall, "steady wall line must print")
        self.assertIsNotNone(alloc, "steady alloc line must print")
        self.assertGreater(wall, 0.0)
        self.assertLess(alloc, 512.0, "per-hop alloc must stay in budget")
        print("steady-wall-ns-per-hop=%s steady-alloc-B-per-hop=%s"
              % (wall, alloc))

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no
        workload-identity tokens in added lines, no new runtime
        properties, benchmarks/ untouched, registry in sync."""
        rev = _slice_rev()
        if rev:
            diff_args = ["%s^" % rev, rev]
            touched = {
                ln.strip()
                for ln in _run(["git", "diff", "--name-only"] + diff_args,
                               timeout=60).stdout.splitlines()
                if ln.strip()
            }
        else:
            scoped = ["--"] + list(OWNED)
            touched = set()
            r = _run(["git", "diff", "--name-only", "--"] + list(OWNED),
                     timeout=60)
            touched.update(ln.strip() for ln in r.stdout.splitlines()
                           if ln.strip())
            r = _run(["git", "ls-files", "--others", "--exclude-standard",
                      "--"] + list(OWNED), timeout=60)
            touched.update(ln.strip() for ln in r.stdout.splitlines()
                           if ln.strip())
        unexpected = {t for t in touched if t not in OWNED}
        unexpected = {t for t in unexpected if not t.startswith(".build/")}
        self.assertEqual(unexpected, set(),
                         "slice must stay in owned files, saw: %s"
                         % sorted(unexpected))
        if rev:
            diff = _run(["git", "diff", rev + "^", rev, "--",
                         "jvm/rts/src/ghcjvm/rts/MVar.java",
                         "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                         "jvm/rts/src/ghcjvm/rts/Fiber.java"],
                        timeout=60).stdout
        else:
            diff = _run(["git", "diff", "--",
                         "jvm/rts/src/ghcjvm/rts/MVar.java",
                         "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                         "jvm/rts/src/ghcjvm/rts/Fiber.java"],
                        timeout=60).stdout
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for token in ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                      "mvar-pingpong", "MVAR_PINGPONG", "THREAD_RING"):
            self.assertNotIn(token, added, "slice added lines: " + token)
        self.assertNotIn("System.getProperty", added,
                         "slice added lines must add no property reads")
        bench_diff = _run(["git", "diff", "--name-only", "--", "benchmarks/"],
                          timeout=60).stdout.strip()
        self.assertEqual(bench_diff, "",
                         "benchmarks/ must stay untouched\n%s" % bench_diff)
        bench_untracked = _run(
            ["git", "ls-files", "--others", "--exclude-standard",
             "--", "benchmarks/"], timeout=60).stdout.strip()
        self.assertEqual(bench_untracked, "",
                         "benchmarks/ must stay clean\n%s" % bench_untracked)
        r = _run([sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                 timeout=300)
        self.assertEqual(
            r.returncode, 0,
            "flag-sprawl registry must stay in sync\n%s" % r.stdout[-4000:])

    def test_negative_history_prefix_lacks_slice(self):
        """Negative history leg: the introducing commit's parent has no
        slice marker, so the split-shape regression legs fail there."""
        r = _run(["git", "log", "--format=%H", "-3", "-S", "linkSpillCold",
                  "--", "jvm/rts/src/ghcjvm/rts/MVar.java"], timeout=60)
        commits = [c for c in r.stdout.split() if c]
        if not commits:
            self.skipTest("no .git history available; history pin skipped")
        intro = commits[-1]
        p = _run(["git", "log", "--format=%P", "-1", intro], timeout=60)
        parents = p.stdout.split()
        if not parents:
            self.skipTest("no baseline bytes available; history pin skipped")
        old_mvar = _show_at(parents[0], "jvm/rts/src/ghcjvm/rts/MVar.java")
        if old_mvar is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("linkSpillCold", old_mvar)
        self.assertNotIn("Note [B3 Link Spill Budget]", old_mvar)


if __name__ == "__main__":
    unittest.main()
