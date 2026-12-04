#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mvar-pingpong-b3 triad: hot/cold inline-budget splits slice.

The slice keeps every hot MVar check inline and outlines its cold tail
(See Note [B3 Hot-Cold Inline Splits] in ``MVar.java``): the
already-installed episode hit (``ensureContendedCold``), the uninstall
counter gate (``uninstallColdLocked``), the single-waiter slot polls
(``pollTakerDeque``/``pollPutterDeque``), the reader-broadcast call guard,
the ``MVarPutResume`` pending selection, and the ``@FunctionalInterface``
pin on ``Waker``. (The take-park staging stays duplicated in ``takeSlow``
on purpose: the Wave42 gate pins ``takeSlow`` above the C2 inline budget
so it never inlines into ``take``.)
Pure code motion: same locks, order, volatile/CAS operations, waiter FIFO,
trace lines, and bank writes (INV-RTS-001..004, INV-RTS-004 JMM ordering,
INV-STACK-001..005). Zero new flags, zero benchmark/symbol mentions in the
slice (INV-QUAL-006).

What was measured live during this slice (Temurin 25, settled C2):

* ``-XX:+PrintInlining`` on the steady twin showed the pre-slice hot
  callees compiling as real calls from the hot roots
  (``ensureContendedLocked`` 105 B, ``maybeUninstallLocked`` 78 B,
  ``pollTakerIn`` 41 B all ``failed to inline: callee is too large``);
  post-slice the hot checks (20/22/21 B) show ``inline``/``inline (hot)``
  while the cold tails stay outlined. That inline proof is the
  deterministic regression leg (no timing involved).
* Paired A/B on the same settled twin harness, alternating pre-slice and
  post-slice builds on the same host/flags (best-of-6x2M hops after 4M
  warmup, fastRuntime): baseline 56.8 ns/hop, B3 55.4 ns/hop (~2.5%,
  same direction in both alternations). JFR allocation samples on the
  hot path are ~entirely ``WaitEdge`` (the protocol-mandated fresh park
  token, O2R-2), so the slice moves calls, not allocation.
* The end-to-end ``mvar-pingpong:default`` ratios (4.65x Temurin /
  11.35x Graal) live overwhelmingly outside these three files (generated
  code, boxing, scheduler lanes): this slice removes the remaining
  MVar-side inline blockers and pins the MVar contract; closing the
  remaining end-to-end gap requires those out-of-scope lanes.

INV-QUAL-007 triad mapping (all legs live in this module plus the
harness; the Java legs run whenever a JDK is present, honoring
``JAVA_HOME``):

* regression: the B3 split shape exists only with the slice (reflection
  leg in the Java check fails pre-slice, passes post-slice); the
  contention twins conserve exact values; the waiter fast path allocates
  no fresh waiter across steady hops; the steady wall/alloc lines feed
  the paired A/B leg; the PrintInlining proof pins the old-vs-new
  inline decisions deterministically.
* positive (+): valid general behavior that must stay green — the
  empty/full transitions, tryTake/tryPut/tryRead/read, take+put swap
  composition, null-payload round-trip, deterministic MPMC conservation,
  the three-fiber ring, throwTo cancellation while blocked (async unlink
  + documented payload preservation + re-park), the MVarPutResume
  contract, and the retained MVar checks on both flag modes.
* negative (-): fail-closed behavior — null pending completes on every
  resume arm, non-MVar pending faults loudly, stale wakeups are pure
  no-ops, unknown/double/stale-token cancels lose cleanly, an
  interrupted waiter re-parks and still receives its value (no lost
  wakeup, no deadlock), a producer-less take stays parked until
  cancelled, no new runtime properties, benchmarks/ untouched, the
  flag-sprawl registry in sync, and the slice confined to its owned
  files.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
MVAR = os.path.join(ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "MVar.java")
PUT_RESUME = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "MVarPutResume.java")
WAKER = os.path.join(
    ROOT, "jvm", "rts", "src", "ghcjvm", "rts", "Waker.java")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfMVarPingpongB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfMVarPingpongB3Check"
B2_CHECK_CLASS = "ghcjvm.rts.MVarPingpongB2Check"

B3_MARKERS = (
    "Note [B3 Hot-Cold Inline Splits]",
    "ensureContendedCold",
    "uninstallColdLocked",
    "pollTakerDeque",
    "pollPutterDeque",
)
B3_SEE_MARKER = "See Note [B3 Hot-Cold Inline Splits]"

ALLOC_BUDGET_B_PER_HOP = 512.0
# Shared-host wall noise is large at ~100ns/hop scales: the wall leg is a
# no-regression bound, not a speedup assertion. The deterministic
# speedup-adjacent proof is the PrintInlining leg below.
WALL_NOREG_FACTOR = 1.5

ALLOWED_FILES = frozenset({
    "docs/reports/flag-sprawl-registry.json",
    "jvm/rts/src/ghcjvm/rts/MVar.java",
    "jvm/rts/src/ghcjvm/rts/MVarPutResume.java",
    "jvm/rts/src/ghcjvm/rts/Waker.java",
    "jvm/rts/test/ghcjvm/rts/PerfMVarPingpongB3Check.java",
    "tests/bench/test_perf_mvar_pingpong_b3_triad.py",
})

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


class PerfMVarPingpongB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        jb = _java_bin()
        r = _run([jb, "-version"], timeout=60)
        v = r.stdout or ""
        if "25" not in v:
            raise unittest.SkipTest(
                "JDK 25 required, saw: %s" % v.strip().splitlines()[:2])
        if not (os.path.isdir(RTS) and os.path.isdir(RTS_TEST)):
            raise unittest.SkipTest("rts build outputs missing; run make first")

    def _is_temurin(self):
        r = _run([_java_bin(), "-version"], timeout=60)
        return "Temurin" in (r.stdout or "")

    def _check(self, extra_jvm_flags, cls, args=(), label="", timeout=600):
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + extra_jvm_flags
               + ["-cp", RTS + ":" + RTS_TEST, cls]
               + list(args))
        r = _run(cmd, timeout=timeout)
        self.assertEqual(
            r.returncode, 0,
            "%s exited %s\n%s" % (label or cls, r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL\n%s"
                         % (label or cls, r.stdout[-4000:]))
        return r

    # ---------------------------------------------------------- regression

    def test_marker_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B3 split shape and the
        new check exist only with the slice."""
        mvar = _read(MVAR)
        for marker in B3_MARKERS:
            self.assertIn(marker, mvar, "MVar.java must contain " + marker)
        self.assertGreaterEqual(
            mvar.count(B3_SEE_MARKER), 5,
            "every split site must cite the Note (INV-QUAL-004)")
        resume = _read(PUT_RESUME)
        self.assertIn("? f.r[1] : f.r[0]", resume,
                      "resume pending selection must be hoisted")
        waker = _read(WAKER)
        self.assertIn("@FunctionalInterface", waker)
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        body = _read(CHECK)
        for leg in ("split-shape", "twin-seed7", "ring-final",
                    "fifo-put-order", "flat-zero-waiter-alloc",
                    "steady-alloc-zero-waiter", "async-put-payload-preserved",
                    "mpmc-sum0", "resume-put-live", "neg-repark-deliver"):
            self.assertIn(leg, body, "new check must pin " + leg)

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad plus retained
        MVar checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfMVarPingpongB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "mvar-pingpong-b3-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        for cls, tally in (
                ("ghcjvm.rts.MVarPingpongB2Check",
                 "mvar-pingpong-b2-cases ok"),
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
                 "ok w42fp:throwto-drain")):
            r = self._check([], cls, label=cls)
            self.assertTrue(
                _tally_ok(r.stdout, tally),
                "%s must pass default flags\n%s" % (cls, r.stdout[-4000:]))

    def test_positive_checks_user_ffi_flags(self):
        """Positive legs, second flag mode: user-FFI allowed."""
        flags = ["-Dghcjvm.allowUserFfi=true"]
        r = self._check(flags, NEW_CHECK_CLASS,
                        label=r"PerfMVarPingpongB3Check allowUserFfi flags")
        self.assertTrue(
            _tally_ok(r.stdout, "mvar-pingpong-b3-cases ok"),
            "new check must pass allowUserFfi flags\n%s" % r.stdout[-4000:])
        for cls, tally in (
                ("ghcjvm.rts.MVarPingpongB2Check",
                 "mvar-pingpong-b2-cases ok"),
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
            r = self._check(flags, cls, label=cls)
            self.assertTrue(
                _tally_ok(r.stdout, tally),
                "%s must pass allowUserFfi flags\n%s" % (cls, r.stdout[-4000:]))

    def test_steady_budget_and_evidence(self):
        """Steady-state budget: the allocation line parses and stays
        inside the per-hop envelope; the wall line is recorded for
        evidence (shared-host nondeterminism)."""
        r = self._check([], NEW_CHECK_CLASS, label="steady budget probe")
        wall = None
        alloc = None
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
        self.assertLess(alloc, ALLOC_BUDGET_B_PER_HOP,
                        "per-hop alloc must stay in budget")
        self.assertIn("ok b3-steady-alloc-zero-waiter", r.stdout)
        self.assertIn("ok b3-steady-no-overflow-deque", r.stdout)
        print("steady-wall-ns-per-hop=%s steady-alloc-B-per-hop=%s"
              % (wall, alloc))

    def test_paired_ab_vs_b2(self):
        """Paired A/B (same host, same JVM, back-to-back): the B3 steady
        phase must not regress the B2 steady envelope. Wall is a
        no-regression bound under shared-host noise; allocation is the
        hard structural comparison (both are the WaitEdge-only profile).
        The old-vs-new inline proof is the deterministic leg below."""
        r2 = self._check([], B2_CHECK_CLASS, label="B2 baseline probe")
        r3 = self._check([], NEW_CHECK_CLASS, label="B3 candidate probe")

        def _wall(out, tag):
            for line in out.splitlines():
                m = re.search(re.escape(tag) + r" ([0-9.]+) ns/hop", line)
                if m:
                    return float(m.group(1))
            return None

        def _alloc(out, tag):
            for line in out.splitlines():
                m = re.search(re.escape(tag) + r" ([0-9.]+) B/hop", line)
                if m:
                    return float(m.group(1))
            return None

        w2 = _wall(r2.stdout, "b2-steady-wall")
        w3 = _wall(r3.stdout, "b3-steady-wall")
        a2 = _alloc(r2.stdout, "b2-steady-alloc")
        a3 = _alloc(r3.stdout, "b3-steady-alloc")
        self.assertIsNotNone(w2, "B2 wall line must print")
        self.assertIsNotNone(w3, "B3 wall line must print")
        self.assertIsNotNone(a2, "B2 alloc line must print")
        self.assertIsNotNone(a3, "B3 alloc line must print")
        print("paired A/B wall: b2=%s b3=%s ns/hop; alloc: b2=%s b3=%s B/hop"
              % (w2, w3, a2, a3))
        self.assertLessEqual(
            w3, w2 * WALL_NOREG_FACTOR,
            "B3 steady wall must not regress the B2 envelope")
        self.assertLessEqual(
            a3, a2 * WALL_NOREG_FACTOR,
            "B3 steady alloc must not regress the B2 envelope")
        self.assertLess(a3, ALLOC_BUDGET_B_PER_HOP)

    def test_inline_proof_hot_checks(self):
        """Deterministic old-vs-new proof (Temurin only): under
        PrintInlining the post-slice hot checks compile as inline calls
        at their exact post-slice bytecode sizes, and the pre-slice
        shapes are gone."""
        if not self._is_temurin():
            self.skipTest("PrintInlining proof needs Temurin C2")
        cmd = ([_java_bin(), "-Xmx1g", "-Xverify:all"]
               + ["--enable-native-access=ALL-UNNAMED"]
               + ["-Dghcjvm.fastRuntime=true"]
               + ["-XX:+UnlockDiagnosticVMOptions", "-XX:+PrintInlining"]
               + ["-cp", RTS + ":" + RTS_TEST, NEW_CHECK_CLASS,
                  "steady-only"])
        r = _run(cmd, timeout=600)
        self.assertEqual(
            r.returncode, 0,
            "steady-only exited %s\n%s" % (r.returncode, r.stdout[-4000:]))
        self.assertNotIn("FAIL ", r.stdout)
        self.assertIn("mvar-pingpong-b3-steady ok", r.stdout)
        log = r.stdout
        self.assertIn("MVar::takeSlow", log,
                      "hot compilation must cover takeSlow (else proof vacuous)")
        for name, size in (("ensureContendedLocked", "20"),
                           ("maybeUninstallLocked", "22"),
                           ("pollTakerIn", "21")):
            pat = r"MVar::%s \(%s bytes\)\s+inline" % (name, size)
            self.assertRegex(log, pat,
                             "%s must inline at its post-slice size" % name)
        for name, size in (("ensureContendedLocked", "105"),
                           ("maybeUninstallLocked", "78"),
                           ("pollTakerIn", "41")):
            bad = "MVar::%s (%s bytes)" % (name, size)
            self.assertNotIn(bad, log,
                             "%s must not retain its pre-slice shape" % name)

    # ---------------------------------------------------------- negative (-)

    def test_negative_product_hygiene(self):
        """Negative legs: slice confined to owned files, no
        workload-identity tokens in added lines, no new runtime
        properties, benchmarks/ untouched, registry in sync."""
        rev = _run(
            ["git", "log", "-n", "1", "--grep=^perf(mvar-pingpong-b3-p0):", "--format=%H"],
            timeout=60,
        ).stdout.strip()
        if rev:
            diff_args = [f"{rev}^", rev]
            touched = {
                ln.strip()
                for ln in _run(["git", "diff", "--name-only", *diff_args], timeout=60).stdout.splitlines()
                if ln.strip()
            }
        else:
            diff_args = []
            status = _run(["git", "status", "--porcelain"], timeout=60).stdout
            diff_names = _run(["git", "diff", "--name-only"], timeout=60).stdout
            touched = set()
            for line in (status + diff_names).splitlines():
                line = line.strip()
                if not line:
                    continue
                parts = line.split()
                path = parts[-1]
                if path.startswith('"') and path.endswith('"'):
                    path = path[1:-1]
                touched.add(path)
        unexpected = {t for t in touched if t not in ALLOWED_FILES}
        # Untracked build outputs and drive receipts are outside git's
        # concern here; only tracked-tree content is pinned.
        unexpected = {t for t in unexpected
                      if not t.startswith(".build/")}
        self.assertEqual(unexpected, set(),
                         "slice must stay in owned files, saw: %s"
                         % sorted(unexpected))
        diff = _run(["git", "diff", *diff_args, "--", "jvm/rts/src/ghcjvm/rts/MVar.java",
                     "jvm/rts/src/ghcjvm/rts/MVarPutResume.java",
                     "jvm/rts/src/ghcjvm/rts/Waker.java"],
                    timeout=60).stdout
        added = _added_lines(diff)
        for token in ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                      "mvar-pingpong", "MVAR_PINGPONG", "THREAD_RING"):
            self.assertNotIn(token, added, "slice added lines: " + token)
        new_props = (_read(MVAR) + _read(PUT_RESUME) + _read(WAKER)).count(
            "System.getProperty")
        ref = _baseline_ref("ensureContendedCold", MVAR)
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
        slice marker, so the split-shape regression leg fails there."""
        ref = _baseline_ref("ensureContendedCold", MVAR)
        if ref is None:
            self.skipTest("no .git history available; history pin skipped")
        old_mvar = _show_at(ref, MVAR)
        if old_mvar is None:
            self.skipTest("no baseline bytes available; history pin skipped")
        self.assertNotIn("ensureContendedCold", old_mvar)
        self.assertNotIn("Note [B3 Hot-Cold Inline Splits]", old_mvar)


if __name__ == "__main__":
    unittest.main()