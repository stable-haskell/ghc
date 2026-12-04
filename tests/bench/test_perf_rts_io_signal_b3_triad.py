#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 RTS I/O-device/FD/signal/timer hot-path B3 triad.

The slice (only the fourteen owned FD/device/signal/timer files change,
plus the new Java check) moves cold error formatting, diagnostic throws,
and slow/error arms verbatim out of the hot entries so every owned method
fits C2 ``FreqInlineSize`` (325 B, real ``.class`` bytes) with zero string
concatenation on the hot entries; the fd-1/fd-2 worker write takes the
caller slice without a ``copyOfRange`` temporary, and the NATIVE payload
leg copies with one bulk segment copy instead of a per-byte loop.

Pure code motion plus two buffer cuts: same FD/signal/errno contracts,
same ``poll(2)``/``select(2)`` observation discipline, same
lifecycle-epoch invalidation, same self-pipe lifecycle, same timer
selection/posting split (INV-RTS-001..004, INV-FFI-001/002,
INV-STACK-001..005). Zero new flags, zero benchmark, symbol, or posture
special-casing (INV-QUAL-006).

What was measured live during this slice (Temurin 25, real ``.class``
bytes):

* every owned method is at most 321 B (worst: ``PosixSignalOps``
  ``ensureOpenLocked`` at 321 B); the eleven pre-slice OVER methods
  (``FdWaitOps.run`` at 1042 B, ``FdWaitOps.fdReadySafe`` 456 B,
  ``FdWaitOps.bind`` 405 B, ``FdWaitOps.pollSingle`` 403 B,
  ``FdWaitOps.pollReady`` 391 B, ``FdWaitOps.selectFallback`` 377 B,
  ``PosixSignalOps.bind`` 490 B, ``PosixSignalOps.<clinit>`` 426 B,
  ``PosixSignalOps.ensureOpenLocked`` 386 B, ``PosixSignalOps.install``
  360 B, ``FdWaitOps.waitOn`` 327 B) are all at most 321 B now.
* every hot entry carries zero ``makeConcat`` in its own bytecode; the
  refusal text lives in the cold helpers the size oracle pins.
* the errno get/set fast path allocates nothing steady-state; the worker
  slice write is byte-identical through a real channel.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check; the Java legs run whenever a JDK is present, honoring
``JAVA_HOME``):

* regression: the B3 outline shape exists only with the slice
  (reflective + source-shape legs fail pre-slice, verified against
  ``git show HEAD`` without stashing); every owned method stays under
  C2 ``FreqInlineSize`` (325 B); every hot entry stays concatenation
  free; the errno fast path allocates nothing.
* positive (+): valid general behavior that must stay green - the errno
  constants and round-trip, the fd routing matrix, write-poll parity,
  the isatty contract, the safe-poll split API, live slice
  byte-identity, the fd-table lifecycle mirror, timeout FALLBACK gates,
  timer wheel/cancel/orphan behavior, and the retained I/O/FD/timer/
  signal neighbor checks on all four JVM modes.
* negative (-): fail-closed behavior - closed/negative/huge-fd, null,
  out-of-range and pure-profile refusals on every owned entry, no new
  runtime properties, owned files untouched outside the slice, the
  flag-sprawl registry in sync (no new flags), and the slice confined
  to its owned files.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
RTS = os.path.join(ROOT, ".build", "jvm", "rts")
RTS_TEST = os.path.join(ROOT, ".build", "jvm", "rts-test")
CHECK = os.path.join(
    ROOT, "jvm", "rts", "test", "ghcjvm", "rts", "PerfRtsIoSignalB3Check.java")

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsIoSignalB3Check"

OWNED = (
    "jvm/rts/src/ghcjvm/rts/DeviceErrno.java",
    "jvm/rts/src/ghcjvm/rts/DevicePoll.java",
    "jvm/rts/src/ghcjvm/rts/DeviceTty.java",
    "jvm/rts/src/ghcjvm/rts/DeviceWorker.java",
    "jvm/rts/src/ghcjvm/rts/DeviceWrite.java",
    "jvm/rts/src/ghcjvm/rts/FdReadySafe.java",
    "jvm/rts/src/ghcjvm/rts/FdRouteWait.java",
    "jvm/rts/src/ghcjvm/rts/FdWaitOps.java",
    "jvm/rts/src/ghcjvm/rts/FdWrite.java",
    "jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
    "jvm/rts/src/ghcjvm/rts/PosixFdTable.java",
    "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java",
    "jvm/rts/src/ghcjvm/rts/TimeoutOps.java",
    "jvm/rts/src/ghcjvm/rts/TimerService.java",
)

ALLOWED_FILES = frozenset(set(OWNED) | {
    "jvm/rts/test/ghcjvm/rts/PerfRtsIoSignalB3Check.java",
    "tests/bench/test_perf_rts_io_signal_b3_triad.py",
})

# Default-mode neighbor checks (all carry their own mains; DeviceCheck is
# excluded: 9 pre-existing stderr-warning FAILs identical on the pristine
# tree in this JDK; MainTimerWaitCheck is excluded: one timing leg flakes
# identically on both trees; PosixSignalOpsCheck and the native-signal
# checks need the staged libposixsignal build).
NEIGHBORS_DEFAULT = (
    "ghcjvm.rts.FdRouteWaitCheck",
    "ghcjvm.rts.FdReadyColdCheck",
    "ghcjvm.rts.FdReadySafeCheck",
    "ghcjvm.rts.FdWaitCheck",
    "ghcjvm.rts.PosixFdCheck",
    "ghcjvm.rts.TimerBlockerCheck",
    "ghcjvm.rts.SignalStoreCheck",
    "ghcjvm.rts.SignalInstallOpsCheck",
    "ghcjvm.rts.ErrnoCaptureCheck",
    "ghcjvm.rts.RtsIoFdFfiAuditCheck",
    "ghcjvm.rts.Wave29AZTimeoutTimerServiceAndCasCheck",
    "ghcjvm.rts.Wave29ISchedulerTimerAndRaiseCheck",
    "ghcjvm.rts.LibcStdioCheck",
    "ghcjvm.rts.DefectsRtsIoLinkWaveCheck",
)

# Four JVM modes for the retained-check verification.
MODES = {
    "default": [],
    "xint": ["-Xint", "-Xverify:all"],
    "tier1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}

JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4")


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


def _method_region(src, sig):
    """Slice the method starting at ``sig`` through its closing brace."""
    start = src.find(sig)
    if start < 0:
        return None
    depth = 0
    seen = False
    for i in range(start, len(src)):
        ch = src[i]
        if ch == "{":
            depth += 1
            seen = True
        elif ch == "}":
            depth -= 1
            if seen and depth == 0:
                return src[start:i + 1]
    return None


def _baseline_parent(marker, path):
    """Parent of the commit introducing ``marker``, else HEAD (uncommitted)."""
    rel = os.path.relpath(path, ROOT)
    r = subprocess.run(
        ["git", "log", "--format=%H", "-S", marker, "--", rel],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    commits = [c for c in (r.stdout or "").split() if c] if r.returncode == 0 else []
    if not commits:
        return "HEAD"
    intro = commits[-1]
    p = subprocess.run(
        ["git", "log", "--format=%P", "-1", intro],
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=60)
    parents = (p.stdout or "").split() if p.returncode == 0 else []
    return parents[0] if parents else "HEAD"


def _tally_ok(text, tally):
    return ("FAIL " not in text) and (tally in text)


def _git_scoped(*args, timeout=60):
    r = subprocess.run(
        ["git"] + list(args),
        stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        cwd=ROOT, check=False, text=True, timeout=timeout)
    if r.returncode != 0:
        raise AssertionError("git %s failed" % " ".join(args))
    return r.stdout


class PerfRtsIoSignalB3Triad(unittest.TestCase):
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

    # Owned files the slice actually edits (the other five already fit
    # the budget with zero hot-path concatenation and stay untouched).
    CHANGED = (
        "jvm/rts/src/ghcjvm/rts/DevicePoll.java",
        "jvm/rts/src/ghcjvm/rts/DeviceWorker.java",
        "jvm/rts/src/ghcjvm/rts/DeviceWrite.java",
        "jvm/rts/src/ghcjvm/rts/FdRouteWait.java",
        "jvm/rts/src/ghcjvm/rts/FdWaitOps.java",
        "jvm/rts/src/ghcjvm/rts/FdWrite.java",
        "jvm/rts/src/ghcjvm/rts/PosixFdOps.java",
        "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java",
        "jvm/rts/src/ghcjvm/rts/TimerService.java",
    )

    def test_marker_and_check_exist(self):
        """Regression leg 1 (fails pre-slice): the B3 outline shape and the
        new check exist only with the slice."""
        for rel in self.CHANGED:
            src = _read(os.path.join(ROOT, rel))
            self.assertIn("B3 I/O hot-path", src,
                          rel + " must carry the B3 outline marker")
        wait = _read(os.path.join(ROOT, "jvm/rts/src/ghcjvm/rts/FdWaitOps.java"))
        for marker in ("snapshotLive", "sliceTimeoutFor", "dispatchHits",
                       "drainShutdown", "classifyPoll", "classifySelect",
                       "pollReadyLoop", "tryBindCandidate"):
            self.assertIn(marker, wait, "FdWaitOps.java must contain " + marker)
        sig = _read(os.path.join(ROOT, "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java"))
        for marker in ("recordRestoreFailed", "scanLibc", "resolvePosi",
                       "refuseOsFlag", "posiDescriptors"):
            self.assertIn(marker, sig, "PosixSignalOps.java must contain " + marker)
        devw = _read(os.path.join(ROOT, "jvm/rts/src/ghcjvm/rts/DeviceWrite.java"))
        self.assertIn("MemorySegment.copy(", devw,
                      "NATIVE payload leg must use one bulk segment copy")
        self.assertNotIn("seg.getByte(offset + i)", devw,
                        "per-byte payload loop must be gone")
        worker = _read(os.path.join(ROOT, "jvm/rts/src/ghcjvm/rts/DeviceWorker.java"))
        self.assertIn("ByteBuffer.wrap(bytes, off, len)", worker,
                      "slice write must wrap in place")
        self.assertNotIn("Arrays.copyOfRange", worker,
                        "worker must not keep a copy temporary")
        self.assertTrue(os.path.isfile(CHECK), "new Java check must exist")
        body = _read(CHECK)
        # Leg-name stems the Java check emits (the full names interpolate
        # class and method at runtime; the stems below pin each family).
        for leg in ("budget-all-under-325", "concat-free-",
                    '"poll-loop"', '"run-drain"', '"worker-slice-write"',
                    "zero.errno-zero-alloc", "pos.route-stdout", "pos.worker-slice-bytes",
                    "pos.timer-cancel-once", "neg.route-bad-dup", "neg.slice-errno-untouched",
                    "neg.timer-foreign-token", "neg.sig-install-pure"):
            self.assertIn(leg, body, "new check must pin " + leg)
        # Concat-oracle rows: the exact hot entries the check pins.
        for row in ('{"ghcjvm.rts.DevicePoll", "ready"}',
                    '{"ghcjvm.rts.FdWaitOps", "run"}',
                    '{"ghcjvm.rts.FdWaitOps", "pollReady"}',
                    '{"ghcjvm.rts.PosixSignalOps", "install"}',
                    '{"ghcjvm.rts.PosixSignalOps", "ensureOpenLocked"}',
                    '{"ghcjvm.rts.PosixFdOps", "read"}',
                    '{"ghcjvm.rts.TimerService", "refuseForeignCarrier"}',
                    '{"ghcjvm.rts.DeviceErrno", "carrierCell"}'):
            self.assertIn(row, body, "new check must pin hot entry " + row)

    def test_source_shape_ab_vs_pristine(self):
        """Deterministic before/after: the pristine tree carries the poll
        loop, the classification, and the install arms inline; the slice
        moves each behind a cold helper (no stash used)."""
        fdwait = os.path.join(ROOT, "jvm/rts/src/ghcjvm/rts/FdWaitOps.java")
        ref = _baseline_parent("snapshotLive", fdwait)
        old = _show_at(ref, fdwait)
        if old is None:
            self.skipTest("no baseline bytes available")
        new = _read(fdwait)
        self.assertNotIn("snapshotLive", old, "pristine tree has no snapshot helper")
        old_run = _method_region(old, "static void run()")
        new_run = _method_region(new, "static void run()")
        self.assertIsNotNone(old_run)
        self.assertIsNotNone(new_run)
        self.assertIn("snap = new ArrayList<>(LANE.waiters)", old_run,
                      "pristine run snapshots inline")
        self.assertNotIn("new ArrayList<>(LANE.waiters)", new_run,
                        "new run snapshots behind the helper")
        self.assertIn("snapshotLive()", new_run)
        old_poll = _method_region(old, "public static int pollReady(")
        new_poll = _method_region(new, "public static int pollReady(")
        self.assertIsNotNone(old_poll)
        self.assertIsNotNone(new_poll)
        self.assertIn("for (;;)", old_poll, "pristine pollReady loops inline")
        self.assertNotIn("for (;;)", new_poll, "new pollReady loops behind the helper")
        self.assertIn("return pollReadyLoop(", new_poll)

        sig = os.path.join(ROOT, "jvm/rts/src/ghcjvm/rts/PosixSignalOps.java")
        ref_s = _baseline_parent("recordRestoreFailed", sig)
        old_s = _show_at(ref_s, sig)
        if old_s is None:
            self.skipTest("no baseline bytes available")
        new_s = _read(sig)
        self.assertNotIn("recordRestoreFailed", old_s,
                         "pristine tree has no restore-failed helper")
        self.assertIn("return recordRestoreFailed(sig, spi, state);", new_s)

        devw = os.path.join(ROOT, "jvm/rts/src/ghcjvm/rts/DeviceWrite.java")
        ref_d = _baseline_parent("refuseStaticOverrun", devw)
        old_d = _show_at(ref_d, devw)
        if old_d is None:
            self.skipTest("no baseline bytes available")
        self.assertIn("seg.getByte(offset + i)", old_d,
                      "pristine payload copies per byte")
        self.assertNotIn("seg.getByte(offset + i)", _read(devw))

    def test_positive_checks_default_flags(self):
        """Positive legs, default flags: the full B3 triad plus retained
        I/O/FD/timer/signal checks."""
        r = self._check([], NEW_CHECK_CLASS,
                        label=r"PerfRtsIoSignalB3Check default flags")
        self.assertTrue(
            _tally_ok(r.stdout, "perf-rts-io-signal-b3-cases ok"),
            "new check must pass default flags\n%s" % r.stdout[-4000:])
        for cls in NEIGHBORS_DEFAULT:
            r = self._check([], cls, label=cls)
            self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL" % cls)

    def test_positive_checks_all_modes(self):
        """Positive legs, all four JVM modes: the new check stays green
        under -Xint, TieredStopAtLevel=1, and compact headers."""
        for mode, flags in MODES.items():
            r = self._check(flags, NEW_CHECK_CLASS,
                            label=r"PerfRtsIoSignalB3Check %s" % mode,
                            timeout=900)
            self.assertTrue(
                _tally_ok(r.stdout, "perf-rts-io-signal-b3-cases ok"),
                "new check must pass %s flags\n%s" % (mode, r.stdout[-4000:]))

    def test_neighbors_all_modes(self):
        """Retained I/O/FD/timer/signal checks across default JIT,
        -Xint -Xverify:all, TieredStopAtLevel=1, and compact headers."""
        core = (
            "ghcjvm.rts.FdRouteWaitCheck",
            "ghcjvm.rts.FdReadyColdCheck",
            "ghcjvm.rts.FdReadySafeCheck",
            "ghcjvm.rts.FdWaitCheck",
            "ghcjvm.rts.PosixFdCheck",
            "ghcjvm.rts.TimerBlockerCheck",
            "ghcjvm.rts.SignalStoreCheck",
        )
        for mode, flags in MODES.items():
            for cls in core:
                r = self._check(flags, cls, label="%s %s" % (cls, mode),
                                timeout=900)
                self.assertNotIn("FAIL ", r.stdout, "%s printed FAIL on %s"
                                 % (cls, mode))

    # ---------------------------------------------------------- negative

    def test_no_new_flags(self):
        """Zero new flags: every System property key read by the slice or
        the new check already exists in HEAD (moved lines keep the same
        keys); added lines set no properties and name no new -D keys."""
        key_re = re.compile(r'System\.(?:get|set|clear)Property\s*\(\s*"([^"]+)"')
        head_keys: set[str] = set()
        new_keys: set[str] = set()
        for rel in list(OWNED) + [
                "jvm/rts/test/ghcjvm/rts/PerfRtsIoSignalB3Check.java"]:
            path = os.path.join(ROOT, rel)
            new_src = _read(path) if os.path.isfile(path) else ""
            new_keys |= set(key_re.findall(new_src))
            old_src = _show_at("HEAD", path) or ""
            head_keys |= set(key_re.findall(old_src))
        extra = new_keys - head_keys - {"os.name", "java.home", "java.class.path"}
        self.assertEqual(extra, set(), "new property keys: %s" % sorted(extra))
        diff = _git_scoped("diff", "--unified=0", "--",
                           *list(OWNED),
                           "jvm/rts/test/ghcjvm/rts/PerfRtsIoSignalB3Check.java",
                           "tests/bench/test_perf_rts_io_signal_b3_triad.py")
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        self.assertNotIn("System.setProperty", added,
                         "added lines must not set properties")
        self.assertNotIn("System.clearProperty", added,
                         "added lines must not clear properties")
        added_keys = set(key_re.findall(added))
        added_extra = added_keys - head_keys - {"os.name", "java.home",
                                                "java.class.path"}
        self.assertEqual(added_extra, set(),
                         "added lines read new property keys: %s"
                         % sorted(added_extra))
        for m in re.finditer(r"-Dghcjvm\.[A-Za-z0-9_.]+", added):
            self.assertIn(m.group(0), {"-Dghcjvm.posi.lib"},
                          "added lines name a new -D key: %s" % m.group(0))

    def test_no_workload_special_casing(self):
        """INV-QUAL-006: added lines carry no benchmark, symbol, or posture
        special-casing."""
        diff = _git_scoped("diff", "--unified=0", "--",
                           *list(OWNED),
                           "jvm/rts/test/ghcjvm/rts/PerfRtsIoSignalB3Check.java")
        added = "\n".join(
            line[1:] for line in diff.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        lowered = added.lower()
        for token in ("nofib", "benchmark", "criterion", "sun.misc.unsafe",
                      "workload", "benchmarks/suite"):
            self.assertNotIn(token, lowered,
                             "added lines must not mention " + token)
        # Symbol/shape special-casing: no benchmark-kernel names smuggled in.
        for token in ("tak", "spectral", "fibheaps", "nofib"):
            self.assertNotIn(token, lowered,
                             "added lines must not special-case " + token)

    def test_slice_confinement(self):
        """The slice touches only its owned files plus the two new files;
        no benchmark, Scheduler, or capability files move."""
        # Scoped status (never a bare unscoped `git status`): untracked
        # names under the source trees must be exactly the two new files.
        out = _git_scoped("status", "--short", "--untracked-files=all", "--",
                          "jvm", "tests", "scripts", "docs", "config", "Makefile")
        untracked = sorted(
            line.split()[-1] for line in out.splitlines()
            if line.startswith("??"))
        new_names = [p for p in ALLOWED_FILES
                     if p not in set(_git_scoped(
                         "ls-files", "--", "jvm", "tests").split())]
        self.assertEqual(sorted(untracked), sorted(new_names),
                         "untracked names: %s" % untracked)
        tracked = _git_scoped("diff", "--name-only", "--",
                              "jvm", "tests", "scripts", "docs", "config")
        tracked_names = set(t for t in tracked.split() if t)
        for name in tracked_names:
            self.assertIn(name, ALLOWED_FILES, "out-of-slice move: " + name)
        for banned in ("benchmarks/suite", "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                       "jvm/rts/src/ghcjvm/rts/Capability.java",
                       "jvm/rts/src/ghcjvm/rts/RaiseOps.java",
                       "jvm/rts/src/ghcjvm/rts/KillThreadOps.java",
                       "jvm/rts/src/ghcjvm/rts/BoundTask"):
            self.assertNotIn(banned, tracked, "banned path moved: " + banned)


if __name__ == "__main__":
    unittest.main()
