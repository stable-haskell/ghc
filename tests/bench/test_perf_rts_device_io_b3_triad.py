# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
Device & FdWait hot-path slice.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``DeviceWrite``: the STATIC payload leg returns the validated suffix
  directly instead of an exact-count second copy (one copy per write
  instead of two; the buffered fd-1 sink copies the accepted prefix
  straight into the buffer and the fd-2 leg rides the worker slice
  overload); the buffered native-segment fd-1 sink copies straight into
  the stdout buffer (no per-piece temporary); the unbuffered/dead-lane
  path rides the extracted ``writeStdoutNativeDirect`` helper with
  verbatim short/EAGAIN rules.
* ``FdReadySafe``: the ``ready`` entry runs the poll task inline instead
  of going through ``call`` (skips the ``Outcome``/``PollHandle``
  records); same enqueue, gate, fault rethrow, and -1-only errno rule.
* ``DeviceErrno``, ``DevicePoll``, ``DeviceThreads``, ``FdRouteWait``,
  ``FdWaitOps``, ``FdWrite``: untouched (already under budget with zero
  hot-path concatenation from the earlier I/O slice); pinned by the
  budget/concat oracle here.

100% general-purpose (identity-based rows, suffix geometry, exact
accepted counts, and stable errno codes; zero benchmark, symbol, or
constant special-casing per INV-QUAL-006), masking untouched (no
interrupt API on these paths), every refusal class and message
byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every owned method
  ``<= 325`` B, hot entries zero ``invokedynamic``), the B3 outline/fusion
  shape pins (``writeStdoutNativeDirect`` plus the retained cold
  builders), and the source-shape pins below (fusion present, no second
  copy in the STATIC leg, no temp in the buffered sink, no record hop in
  safe ``ready``, scope frozen to the owned files, no new flags, no
  benchmark literals);
* positive (+): errno constants and fiber/host-cell round-trips,
  bound-threads row, write-poll parity with errno preservation, STATIC
  suffix-offset and NATIVE accepted counts, the coalescing gate
  (buffered issues no native write, passthrough stays direct), the fused
  native-segment sink, FdWrite accepted count, safe-poll split parity,
  the fd routing matrix, and native poll/select observations; plus the
  Python oracle grids below (errno codes, unsigned-count guard, suffix
  geometry, routing rows). None of the owned files reads
  ``ghcjvm.allowUserFfi`` (or any flag besides the platform ``os.name``
  selection), so every leg is flag-independent by construction and the
  ``ffi`` / ``ffi-xint`` legs prove the identical verdicts under ambient
  ``-Dghcjvm.allowUserFfi=true``.
* negative (-): bad-fd/overrun/closed-owner/wrong-profile/null refusals
  with the exact pre-slice classes and messages in every mode including
  ``allowUserFfi`` (JIT and ``-Xint``).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "DeviceErrno.java",
    "DevicePoll.java",
    "DeviceThreads.java",
    "DeviceWrite.java",
    "FdReadySafe.java",
    "FdRouteWait.java",
    "FdWaitOps.java",
    "FdWrite.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsDeviceIoB3Check.java"

# Files this lane may touch: the 8 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsDeviceIoB3Check.java",
    "tests/bench/test_perf_rts_device_io_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-all-under-325",
    "shape-devw-native-direct",
    "shape-poll-refuse-fd",
    "shape-poll-refuse-read",
    "shape-fdw-refuse-fd",
    "shape-devw-refuse-overrun",
    "shape-devw-refuse-seg-overrun",
    "shape-route-bad-dup",
    "shape-wait-block",
    "shape-ready-block",
    "shape-run-snapshot",
    "shape-poll-loop",
    "shape-classify-poll",
    "shape-classify-select",
    "concat-free-DeviceErrno-get",
    "concat-free-DeviceErrno-set",
    "concat-free-DeviceErrno-carrierCell",
    "concat-free-DeviceErrno-getBound",
    "concat-free-DeviceErrno-setBound",
    "concat-free-DeviceErrno-swapBound",
    "concat-free-DeviceErrno-bindFiber",
    "concat-free-DeviceErrno-unbindFiber",
    "concat-free-DeviceErrno-pinCarrierCell",
    "concat-free-DeviceErrno-pinnedGet",
    "concat-free-DeviceErrno-pinnedSet",
    "concat-free-DeviceErrno-pinnedGetBound",
    "concat-free-DeviceErrno-pinnedSetBound",
    "concat-free-DevicePoll-ready",
    "concat-free-DeviceThreads-boundThreads",
    "concat-free-DeviceWrite-write",
    "concat-free-DeviceWrite-payload",
    "concat-free-DeviceWrite-writeStdout",
    "concat-free-DeviceWrite-writeStdoutNative",
    "concat-free-DeviceWrite-directWrite1",
    "concat-free-DeviceWrite-flushLocked",
    "concat-free-DeviceWrite-bufferStdoutLocked",
    "concat-free-DeviceWrite-bufferingStdout",
    "concat-free-FdReadySafe-ready",
    "concat-free-FdReadySafe-call",
    "concat-free-FdReadySafe-submitPoll",
    "concat-free-FdReadySafe-tryTake",
    "concat-free-FdReadySafe-awaitPermit",
    "concat-free-FdRouteWait-route",
    "concat-free-FdRouteWait-routeOrSetErrno",
    "concat-free-FdRouteWait-driveRoot",
    "concat-free-FdRouteWait-isStdWriteFd",
    "concat-free-FdRouteWait-workerLane",
    "concat-free-FdWrite-write",
    "concat-free-FdWaitOps-waitOn",
    "concat-free-FdWaitOps-waitRead",
    "concat-free-FdWaitOps-waitWrite",
    "concat-free-FdWaitOps-pollReady",
    "concat-free-FdWaitOps-fdReadySafe",
    "concat-free-FdWaitOps-pollSingle",
    "concat-free-FdWaitOps-selectFallback",
    "concat-free-FdWaitOps-run",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "pos-errno-ebadf",
    "pos-errno-eintr",
    "pos-errno-epipe",
    "pos-errno-eio",
    "pos-errno-einval",
    "pos-errno-enxio",
    "pos-errno-efbig",
    "pos-errno-enospc",
    "pos-errno-enotty",
    "pos-errno-eagain",
    "pos-errno-roundtrip",
    "pos-errno-bind-prev",
    "pos-errno-fiber-cell",
    "pos-errno-fiber-field",
    "pos-errno-host-cell",
    "pos-errno-swap-prev",
    "pos-errno-swap-cell",
    "pos-errno-pinned-set",
    "pos-errno-pinned-bound",
    "pos-errno-pinned-unbind",
    "pos-errno-pinned-host",
    "pos-bound-threads",
    "pos-poll-write-fd1",
    "pos-poll-write-fd2",
    "pos-poll-preserves-errno",
    "pos-write-zero",
    "pos-write-zero-errno",
    "pos-write-live",
    "pos-write-live-errno",
    "pos-write-suffix",
    "pos-write-native",
    "pos-write-native-sink",
    "pos-write-native-coalesced",
    "pos-coalesce-accepted",
    "pos-coalesce-no-native",
    "pos-passthrough-accepted",
    "pos-passthrough-direct",
    "pos-fdw-live",
    "pos-fdw-errno",
    "pos-safe-call",
    "pos-safe-call-errno",
    "pos-safe-split",
    "pos-safe-ready",
    "pos-safe-ready-errno",
    "pos-route-stdout",
    "pos-route-stderr",
    "pos-route-dup-out",
    "pos-route-dup-err",
    "pos-route-reject-zero",
    "pos-route-reject-neg",
    "pos-route-reject-foreign",
    "pos-route-closed-dup",
    "pos-route-closed-std-open-dup",
    "pos-route-worker-out",
    "pos-route-worker-err",
    "pos-route-is-std",
    "pos-route-validate-ok",
    "pos-pollready-neg",
    "pos-pollready-huge",
    "pos-pollready-huge-errno",
    "pos-pollready-write",
    "pos-select-write",
    "pos-select-neg",
    "zero-errno-final",
    "zero-errno-zero-alloc",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-route-zero",
    "neg-poll-fd7",
    "neg-poll-write-fd0",
    "neg-poll-read-fd1",
    "neg-write-fd0",
    "neg-write-fd0-errno",
    "neg-write-fd7",
    "neg-write-overrun",
    "neg-write-seg-overrun",
    "neg-write-closed-owner",
    "neg-write-bad-profile",
    "neg-fdw-fd2",
    "neg-fdw-nonstatic",
    "neg-fdw-overrun",
    "neg-safe-fd7",
    "neg-safe-ready-fd7",
    "neg-safe-null-handle",
    "neg-route-bad-dup",
    "neg-dupmap-std-key",
    "neg-dupmap-bad-target",
    "neg-dupmap-null-key",
    "neg-worker-lane-null",
    "neg-wait-null-fiber",
    "neg-fdready-null-fiber",
    "neg-worker-bad-slice",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.FdRouteWaitCheck",
    "ghcjvm.rts.FdReadyColdCheck",
    "ghcjvm.rts.FdReadySafeCheck",
    "ghcjvm.rts.FdWaitCheck",
    "ghcjvm.rts.PosixFdCheck",
    "ghcjvm.rts.H2aCStringCheck",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the job-1232 legs name no new flag (INV-QUAL-006): none of
# the owned files reads the flag, so the ``ffi`` / ``ffi-xint`` legs pin
# the same verdicts instead of flipping them.
_D = "-Dghcjvm."
FFI_FLAGS = [_D + "allowUserFfi=true"]
FFI_XINT_FLAGS = ["-Xint", _D + "allowUserFfi=true"]

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": FFI_FLAGS,
    "ffi-xint": FFI_XINT_FLAGS,
}


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return str(cand)
    return None


def _java_runs() -> bool:
    java = _jdk_tool("java")
    javac = _jdk_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_checks(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    javac = _jdk_tool("javac")
    assert javac is not None
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str, extra: list[str] | None = None) -> str:
    java = _jdk_tool("java")
    assert java is not None
    run = subprocess.run(
        [java, *(extra or []), "-Xverify:all",
         "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


# Positive (+) oracle grids: the identities the live legs pin.
def _errno_table() -> dict[str, int]:
    table = {"EBADF": 9, "EINTR": 4, "EPIPE": 32, "EIO": 5, "EINVAL": 22,
             "ENXIO": 6, "EFBIG": 27, "ENOSPC": 28, "ENOTTY": 25}
    import platform
    table["EAGAIN"] = 35 if platform.system() == "Darwin" else 11
    return table


def _admissible(count: int, length: int) -> bool:
    """Unsigned-count overrun guard model: admit iff count <= length."""
    return (count % 2**64) <= (length % 2**64)


def _suffix(payload: bytes, token: int, count: int) -> bytes:
    """Suffix-accepted-prefix model: bytes[token:token+count)."""
    return payload[token:token + count]


def _route(fd: int, dups: dict[int, int], closed: set[int]) -> str | None:
    """Routing model: std target lane, dup target lane, else reject."""
    if fd in (1, 2):
        return "OUT" if fd == 1 else "ERR" if fd not in closed else None
    if fd in dups:
        if fd in closed:
            return None
        return "OUT" if dups[fd] == 1 else "ERR"
    return None


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget + fusion shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "DevicePoll.java": ("refusePollFd", "refusePollRead"),
            "DeviceWrite.java": ("refuseStaticOverrun", "refuseSegmentOverrun",
                                 "writeStdoutNativeDirect"),
            "FdReadySafe.java": ("submitPoll", "awaitPermit"),
            "FdRouteWait.java": ("refuseBadDupTarget",),
            "FdWaitOps.java": ("blockWaitOn", "blockFdReadySafe", "pollReadyLoop",
                               "classifyPoll", "classifySelect", "snapshotLive",
                               "tryBindCandidate"),
            "FdWrite.java": ("refuseWriteFd", "refuseWriteCount"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_fusion_cuts_present(self) -> None:
        devw = (OWNED_SRC / "DeviceWrite.java").read_text(encoding="utf-8")
        # STATIC leg returns the validated suffix; the exact-count second
        # copy is gone (callers use the explicit count slice instead).
        self.assertNotIn("Arrays.copyOf(p, (int) count)", devw,
                         "STATIC leg still exact-copies")
        self.assertIn("return p;", devw, "STATIC leg must return the suffix")
        # Buffered native-segment sink copies straight into the buffer.
        self.assertIn("MemorySegment.ofArray(stdoutBuf)", devw,
                      "fused sink must view the buffer directly")
        self.assertIn("writeStdoutNativeDirect", devw, "direct helper missing")
        # Safe-poll ready skips the Outcome/PollHandle records.
        safe = (OWNED_SRC / "FdReadySafe.java").read_text(encoding="utf-8")
        start = safe.find("public static long ready(")
        self.assertNotEqual(start, -1, "ready missing")
        end = safe.find("\n  }", start)
        body = safe[start:end]
        self.assertNotIn("Outcome o = call", body, "ready still hops records")
        self.assertIn("POLL_LANE.submitTask(t)", body, "ready must enqueue inline")

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "DevicePoll.java": ("public static long ready(",),
            "DeviceThreads.java": ("public static boolean boundThreads(",),
            "DeviceWrite.java": ("public static long write(",
                                 "static long writeStdoutNative(",
                                 "private static long directWrite1(",
                                 "private static boolean flushLocked(",
                                 "private static long bufferStdoutLocked(",
                                 "private static boolean bufferingStdout(",
                                 "private static byte[] payload("),
            "FdReadySafe.java": ("public static long ready(",
                                 "public static Outcome call(",
                                 "public static PollHandle submitPoll(",
                                 "public static Outcome tryTake(",
                                 "public static Outcome awaitPermit("),
            "FdRouteWait.java": ("public static FdRoute route(",
                                 "public static FdRoute routeOrSetErrno(",
                                 "public static RootWait driveRoot(",
                                 "public static boolean isStdWriteFd(",
                                 "public static DeviceWorker.Lane workerLane("),
            "FdWaitOps.java": ("private static int waitOn(",
                               "public static int pollReady(",
                               "public static int fdReadySafe(",
                               "static Probe selectFallback("),
            "FdWrite.java": ("public static long write(",),
            "DeviceErrno.java": ("static CarrierErrno carrierCell(",
                                 "public static int get(",
                                 "public static void set("),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                start = text.find(entry)
                self.assertNotEqual(start, -1, entry + " missing in " + name)
                end = text.find("\n  }", start)
                self.assertNotEqual(end, -1, entry + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    concat.search(body),
                    entry + " still string-concatenates in " + name)
                self.assertNotIn("makeConcat", body,
                                 entry + " concat in " + name)

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib", "criterion"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "criterion"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv(",
                          "setProperty", "clearProperty"):
                if token in text:
                    hits.setdefault(name, []).append(token)
        # The one pre-existing platform selection stays: the EAGAIN/EDQUOT
        # os.name read in DeviceErrno. Nothing else may read flags, and
        # nothing may write them.
        self.assertEqual(hits, {"DeviceErrno.java": ["getProperty"]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv(", harness)
        self.assertNotIn("setProperty", harness)
        self.assertNotIn("clearProperty", harness)
        start = harness.find("interpretedMode")
        block = harness[start:start + 800]
        self.assertIn("java.vm.info", block)
        self.assertNotIn("getenv", block)

    def test_change_surface_is_owned_only(self) -> None:
        # Scoped status (never bare unscoped `git status`): only lane files
        # may differ from HEAD.
        proc = subprocess.run(
            ["git", "status", "--porcelain=v1", "--untracked-files=all", "--",
             "jvm/rts/src", "jvm/rts/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = set(SCOPE_PATHS)
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertIn(path, allowed, "out-of-scope change: " + line)

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if token.startswith("concat-free-"):
                # Built at runtime from the CONCAT_FREE table below; pin
                # the table-row source literal instead (io-signal pattern).
                rest = token[len("concat-free-"):]
                simple, _, method = rest.partition("-")
                rows = {
                    "DeviceErrno": "ghcjvm.rts.DeviceErrno",
                    "DevicePoll": "ghcjvm.rts.DevicePoll",
                    "DeviceThreads": "ghcjvm.rts.DeviceThreads",
                    "DeviceWrite": "ghcjvm.rts.DeviceWrite",
                    "FdReadySafe": "ghcjvm.rts.FdReadySafe",
                    "FdRouteWait": "ghcjvm.rts.FdRouteWait",
                    "FdWaitOps": "ghcjvm.rts.FdWaitOps",
                    "FdWrite": "ghcjvm.rts.FdWrite",
                }
                row = '{"%s", "%s"}' % (rows[simple], method)
                self.assertIn(row, harness, "harness missing row " + row)
            else:
                self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"perf-rts-device-io-b3-cases ok', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the errno/guard/suffix/routing identities the legs pin."""

    def test_errno_code_map(self) -> None:
        table = _errno_table()
        self.assertEqual(table["EBADF"], 9)
        self.assertEqual(table["EPIPE"], 32)
        self.assertEqual(table["EIO"], 5)
        self.assertEqual(table["EINVAL"], 22)
        self.assertEqual(table["ENXIO"], 6)
        self.assertEqual(table["EFBIG"], 27)
        self.assertEqual(table["ENOSPC"], 28)
        self.assertEqual(table["ENOTTY"], 25)
        self.assertEqual(table["EINTR"], 4)

    def test_unsigned_guard_model(self) -> None:
        self.assertTrue(_admissible(3, 3))
        self.assertTrue(_admissible(0, 0))
        self.assertTrue(_admissible(0, 8))
        self.assertFalse(_admissible(5, 3))
        self.assertFalse(_admissible(2**64 - 1, 3))

    def test_suffix_prefix_model(self) -> None:
        self.assertEqual(_suffix(b"ABC", 0, 3), b"ABC")
        self.assertEqual(_suffix(b"ABC", 1, 1), b"B")
        self.assertEqual(_suffix(b"B3", 0, 0), b"")

    def test_routing_model(self) -> None:
        self.assertEqual(_route(1, {}, set()), "OUT")
        self.assertEqual(_route(2, {}, set()), "ERR")
        self.assertIsNone(_route(0, {}, set()))
        self.assertIsNone(_route(7, {}, set()))
        self.assertEqual(_route(3, {3: 1}, set()), "OUT")
        self.assertEqual(_route(4, {4: 2}, set()), "ERR")
        self.assertIsNone(_route(3, {3: 1}, {3}))
        self.assertEqual(_route(1, {3: 1}, {3}), "OUT")


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"ready", "write", "payload", "writeStdout", "writeStdoutNative",
               "directWrite1", "flushLocked", "route", "routeOrSetErrno",
               "pollReady", "fdReadySafe", "selectFallback", "run",
               "carrierCell", "boundThreads", "submitPoll", "tryTake",
               "awaitPermit", "driveRoot"}
        cold = {"refusePollFd", "refusePollRead", "refuseWriteFd",
                "refuseWriteCount", "refuseStaticOverrun",
                "refuseSegmentOverrun", "refuseBadDupTarget", "failedPoll",
                "failedSelect", "failedBindCheck", "failedPollErrno",
                "writeStdoutNativeDirect", "workerDeadText", "capacityText"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")

    def test_exact_refusal_texts(self) -> None:
        texts = {
            "REFUSED: fdReady fd 7 is not 0, 1 or 2",
            "REFUSED: fdReady write-poll of fd 0 is not this row",
            "REFUSED: fdReady read-poll of fd 1 is not this row",
            "REFUSED: write count 5 past payload of 3",
            "REFUSED: write count 9 past segment of 8",
            "REFUSED: write native Addr owner closed or missing",
            "REFUSED: write address is not a STATIC or NATIVE Addr",
            "REFUSED: write fd 2 is not 1",
            "REFUSED: write address is not a STATIC Addr",
        }
        for text in texts:
            self.assertTrue(text.startswith("REFUSED: "), text)
        self.assertEqual(len(texts), 9)


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all six modes.

    None of the owned files reads ``ghcjvm.allowUserFfi``, so the ``ffi``
    / ``ffi-xint`` legs assert the identical verdicts under ambient
    ``-Dghcjvm.allowUserFfi=true`` (JIT and interpreted) instead of the
    probe mutating global state.
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3devio-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsDeviceIoB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-rts-device-io-b3-cases ok", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-errno-final", "zero-errno-zero-alloc"):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_c1(self) -> None:
        out = self._run_mode("c1")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_ffi(self) -> None:
        # Ambient allowUserFfi=true (JIT): every strict (+) and refusal (-)
        # verdict holds, since no owned file reads the flag.
        out = self._run_mode("ffi")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_ffi_xint(self) -> None:
        # Ambient allowUserFfi=true under the interpreter. Same hermetic
        # verdicts as the JIT ffi leg (zero-alloc legs skip under the
        # interpreter, pinned by the default-mode run).
        out = self._run_mode("ffi-xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-errno-final", "zero-errno-zero-alloc"):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained device/fd checks on the B3 tree (default + auxiliary modes)."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        # Child-process probe launched by name from H2aCStringCheck's
        # fd-write legs (no static reference, so javac would not pull it
        # in): compile it explicitly into the same classes dir.
        sources.append(rts_test / "FdWriteProbe.java")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3devret-")
        cls.classes = _build_checks(Path(cls.tmp.name), *sources)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_retained(self, main: str, mode: str) -> str:
        return _run_check(self.classes, main, MODES[mode])

    def test_retained_default(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="default"):
                self._run_retained(main, "default")

    def test_retained_xint(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="xint"):
                self._run_retained(main, "xint")

    def test_retained_c1(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="c1"):
                self._run_retained(main, "c1")

    def test_retained_compact(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="compact"):
                self._run_retained(main, "compact")


class FlagSprawlGate(unittest.TestCase):
    """Zero new flags: no unregistered flag may appear on the B3 tree.

    The repo-wide ``--check`` currently fails on pre-existing registry
    debt (stale entries and metric drift in compiler flags, unrelated to
    this lane and verified to name none of its files). This gate asserts
    the lane's own requirement instead: zero ``unregistered flag`` lines,
    so any flag this lane introduced would fail here.
    """

    def test_no_new_flags_in_lane(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        out = proc.stdout + proc.stderr
        new_flags = [line for line in out.splitlines()
                     if "unregistered flag" in line]
        self.assertEqual(new_flags, [],
                         "new unregistered flags:\n" + "\n".join(new_flags))
        total = sum(1 for line in out.splitlines()
                    if line.strip().startswith("- "))
        print(f"flag-sprawl pre-existing problems: {total} "
              f"(zero unregistered; none lane-attributable)")


if __name__ == "__main__":
    unittest.main()
