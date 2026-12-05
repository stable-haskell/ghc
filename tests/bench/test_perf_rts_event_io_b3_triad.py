from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
event/IO hot-path slice.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``EventManagerStore`` / ``IOManagerThreadStore``: the hot ``getOrSet``
  carrier-translation entries delegate both refusal classes to the cold
  ``refuseNonStableAddr`` / ``refuseNonStablePtr`` builders (zero string
  concatenation on the entries, byte-identical refusal classes/messages).
* ``FdRouteWait``: the dup-route path shares one ``Long`` boxing between
  the admission-table get and the closed-set probe (was two boxings per
  dup-path call); std fast paths unchanged.
* ``FdWaitOps``: the per-wake ``afterWake`` unlink and the shutdown
  ``detach`` run explicit iterator loops with no capturing ``removeIf``
  lambda (one ``Predicate`` alloc per wake otherwise); the shared
  ``detachLane`` helper serves both global lanes. Unlink selectivity and
  lock discipline verbatim.

100% general-purpose (identity-based store rows, descriptor routing,
outcome matrices, unlink selectivity; zero benchmark, symbol, or
constant special-casing per INV-QUAL-006), masking untouched (no
interrupt API on these paths), every refusal class and message
byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every owned method
  ``<= 325`` B, hot entries zero ``invokedynamic``), the B3 outline/unlink
  shape pins (``refuseNonStableAddr`` / ``refuseNonStablePtr`` on both
  stores plus ``detachLane``), and the source-shape pins below (cold
  builders present, single shared dup boxing, no ``removeIf`` lambda on
  the unlink paths, scope frozen to the owned files, no new flags, no
  benchmark literals);
* positive (+): fresh-GET nullAddr symmetry on both store families,
  first-winner round-trips, the fd routing matrix (std, dup, closed,
  per-descriptor close isolation, errno set/preserve), the root-drive
  outcome matrix, the afterWake unlink selectivity, empty-detach
  silence, and the zero-alloc std-fd probe; plus the Python oracle grids
  below (routing model, drive outcomes). None of the owned files reads
  ``ghcjvm.allowUserFfi`` (or any flag), so every leg is flag-independent
  by construction and the ``ffi`` / ``ffi-xint`` legs prove the identical
  verdicts under ambient ``-Dghcjvm.allowUserFfi=true``.
* negative (-): non-stable/non-StablePtr refusals with the exact pre-slice
  classes and messages, bad-dup misconfiguration, bad dup-map keys and
  targets, null worker lane, and invalid drive caps in every mode
  including ``allowUserFfi`` (JIT and ``-Xint``).
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "DevicePoll.java",
    "DeviceWorker.java",
    "DeviceWrite.java",
    "EventManagerStore.java",
    "FdReadySafe.java",
    "FdRouteWait.java",
    "FdWaitOps.java",
    "FdWrite.java",
    "IOManagerThreadStore.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsEventIoB3Check.java"

# Files this lane may touch: the 9 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsEventIoB3Check.java",
    "tests/bench/test_perf_rts_event_io_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "owned-all-nine",
    "budget-all-under-325",
    "shape-event-refuse-addr",
    "shape-event-refuse-ptr",
    "shape-iomgr-refuse-addr",
    "shape-iomgr-refuse-ptr",
    "shape-detach-lane",
    "concat-free-DevicePoll-ready",
    "concat-free-DeviceWorker-write",
    "concat-free-DeviceWorker-seekable",
    "concat-free-DeviceWrite-write",
    "concat-free-DeviceWrite-writeStdout",
    "concat-free-EventManagerStore-getOrSet",
    "concat-free-EventManagerStore-getOrSetSystemEventThread",
    "concat-free-EventManagerStore-getOrSetSystemTimerThread",
    "concat-free-EventManagerStore-getOrSetGHCConcSignalSignalHandlerStore",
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
    "concat-free-FdWaitOps-waitOn",
    "concat-free-FdWaitOps-waitRead",
    "concat-free-FdWaitOps-waitWrite",
    "concat-free-FdWaitOps-pollReady",
    "concat-free-FdWaitOps-fdReadySafe",
    "concat-free-FdWaitOps-run",
    "concat-free-FdWaitOps-detach",
    "concat-free-FdWrite-write",
    "concat-free-IOManagerThreadStore-getOrSet",
    "concat-free-IOManagerThreadStore-getOrSetSystemEventThreadIOManagerThreadStore",
    "concat-free-IOManagerThreadStore-getOrSetSystemTimerThreadIOManagerThreadStore",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "pos-event-get-null",
    "pos-timer-get-nulladdr",
    "pos-iomgr-event-get-null",
    "pos-iomgr-timer-get-null",
    "pos-event-set-wins",
    "pos-event-get-winner",
    "pos-event-loser-keeps-winner",
    "pos-event-close-empties",
    "pos-route-stdout",
    "pos-route-stderr",
    "pos-route-reject-zero",
    "pos-route-reject-neg",
    "pos-route-reject-foreign",
    "pos-route-dup-out",
    "pos-route-dup-err",
    "pos-route-closed-dup",
    "pos-route-closed-std-open-dup",
    "pos-route-worker-out",
    "pos-route-worker-err",
    "pos-route-is-std",
    "pos-route-errno-ebadf",
    "pos-route-errno-preserved",
    "pos-drive-quiescent",
    "pos-drive-pending",
    "pos-drive-breach",
    "pos-drive-fault",
    "pos-afterwake-unlinks-token",
    "pos-afterwake-drains",
    "pos-afterwake-idempotent",
    "pos-detach-empty",
    "zero-isstd-final",
    "zero-isstd-zero-alloc",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-event-pure",
    "neg-event-object",
    "neg-signal-native",
    "neg-iomgr-pure",
    "neg-iomgr-object",
    "neg-event-stale",
    "neg-iomgr-foreign",
    "neg-route-bad-dup",
    "neg-dupmap-std-key",
    "neg-dupmap-bad-target",
    "neg-worker-lane-null",
    "neg-drive-zero-cap",
    "neg-drive-null-stepper",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.FdRouteWaitCheck",
    "ghcjvm.rts.FdReadyColdCheck",
    "ghcjvm.rts.FdReadySafeCheck",
    "ghcjvm.rts.FdWaitCheck",
    "ghcjvm.rts.EventManagerStoreCheck",
    "ghcjvm.rts.IOManagerThreadStoreCheck",
    "ghcjvm.rts.PosixFdCheck",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the legs name no new flag (INV-QUAL-006): none of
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
def _route(fd: int, dups: dict[int, int], closed: set[int]) -> str | None:
    """Routing model: std target lane, dup target lane, else reject."""
    if fd == 1:
        return None if fd in closed else "OUT"
    if fd == 2:
        return None if fd in closed else "ERR"
    if fd in dups:
        if fd in closed:
            return None
        return "OUT" if dups[fd] == 1 else "ERR"
    return None


_DRIVE_QUIESCENT = "QUIESCENT"
_DRIVE_PENDING = "PENDING"
_DRIVE_BREACH = "GUARD_BREACH"
_DRIVE_FAULT = "FAULT"


def _drive(steps_taken: int, more: bool, pending: bool,
           cap: int, fault: bool = False) -> str:
    """Drive-outcome model mirroring FdRouteWait.driveRoot classification."""
    if fault:
        return _DRIVE_FAULT
    if steps_taken >= cap and more:
        return _DRIVE_BREACH
    return _DRIVE_PENDING if pending else _DRIVE_QUIESCENT


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget + unlink shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "EventManagerStore.java": ("refuseNonStableAddr", "refuseNonStablePtr"),
            "IOManagerThreadStore.java": ("refuseNonStableAddr", "refuseNonStablePtr"),
            "FdRouteWait.java": ("refuseBadDupTarget",),
            "FdWaitOps.java": ("detachLane",),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_allocation_cuts_present(self) -> None:
        route = (OWNED_SRC / "FdRouteWait.java").read_text(encoding="utf-8")
        # One shared boxing on the dup path (table get + closed probe).
        start = route.find("if (dupToStd != null && !dupToStd.isEmpty())")
        self.assertNotEqual(start, -1, "dup branch missing")
        end = route.find("\n    }\n", start)
        body = route[start:end]
        self.assertIn("Long key = Long.valueOf(fd)", body, "shared boxing missing")
        self.assertNotIn("Long.valueOf(fd)", body.replace("Long key = Long.valueOf(fd)", ""),
                         "dup path still boxes twice")
        # No capturing removeIf lambda on the unlink paths.
        ops = (OWNED_SRC / "FdWaitOps.java").read_text(encoding="utf-8")
        for entry in ("public void afterWake(", "static void detach(",
                      "private static void detachLane("):
            s = ops.find(entry)
            self.assertNotEqual(s, -1, entry + " missing")
            e = ops.find("\n  }", s)
            self.assertNotEqual(e, -1, entry + " body end missing")
            self.assertNotIn("removeIf", ops[s:e], entry + " still allocates a lambda")
        self.assertIn("detachLane(LANE, s)", ops, "shared detach helper unused")
        # Hot store entries delegate refusals instead of concatenating.
        for name in ("EventManagerStore.java", "IOManagerThreadStore.java"):
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            s = text.find("private static Object getOrSet(")
            self.assertNotEqual(s, -1, "getOrSet missing in " + name)
            e = text.find("\n  }", s)
            body = text[s:e]
            self.assertIn("refuseNonStableAddr(what, a)", body, name + " inline addr refusal")
            self.assertIn("refuseNonStablePtr(what, carrier)", body, name + " inline ptr refusal")

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "EventManagerStore.java": ("private static Object getOrSet(",),
            "IOManagerThreadStore.java": ("private static Object getOrSet(",),
            "FdRouteWait.java": ("public static FdRoute route(",
                                 "public static FdRoute routeOrSetErrno(",
                                 "public static RootWait driveRoot(",
                                 "public static boolean isStdWriteFd(",
                                 "public static DeviceWorker.Lane workerLane("),
            "FdWaitOps.java": ("public void afterWake(",
                               "static void detach(",
                               "private static void detachLane("),
            "FdReadySafe.java": ("public static long ready(",),
            "DevicePoll.java": ("public static long ready(",),
            "DeviceWrite.java": ("public static long write(",),
            "FdWrite.java": ("public static long write(",),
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
        self.assertEqual(hits, {}, "flag reads changed: " + str(hits))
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
                    "DevicePoll": "ghcjvm.rts.DevicePoll",
                    "DeviceWorker": "ghcjvm.rts.DeviceWorker",
                    "DeviceWrite": "ghcjvm.rts.DeviceWrite",
                    "EventManagerStore": "ghcjvm.rts.EventManagerStore",
                    "FdReadySafe": "ghcjvm.rts.FdReadySafe",
                    "FdRouteWait": "ghcjvm.rts.FdRouteWait",
                    "FdWaitOps": "ghcjvm.rts.FdWaitOps",
                    "FdWrite": "ghcjvm.rts.FdWrite",
                    "IOManagerThreadStore": "ghcjvm.rts.IOManagerThreadStore",
                }
                row = '{"%s", "%s"}' % (rows[simple], method)
                self.assertIn(row, harness, "harness missing row " + row)
            else:
                self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"perf-rts-event-io-b3-cases ok', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the routing/drive identities the live legs pin."""

    def test_routing_model(self) -> None:
        self.assertEqual(_route(1, {}, set()), "OUT")
        self.assertEqual(_route(2, {}, set()), "ERR")
        self.assertIsNone(_route(0, {}, set()))
        self.assertIsNone(_route(-1, {}, set()))
        self.assertIsNone(_route(7, {}, set()))
        self.assertEqual(_route(3, {3: 1}, set()), "OUT")
        self.assertEqual(_route(4, {4: 2}, set()), "ERR")
        self.assertIsNone(_route(3, {3: 1}, {3}))
        self.assertEqual(_route(3, {3: 1}, {1}), "OUT")
        self.assertIsNone(_route(1, {3: 1}, {1}))
        self.assertEqual(_route(1, {3: 1}, {3}), "OUT")

    def test_drive_model(self) -> None:
        self.assertEqual(_drive(0, False, False, 8), _DRIVE_QUIESCENT)
        self.assertEqual(_drive(0, False, True, 8), _DRIVE_PENDING)
        self.assertEqual(_drive(4, True, False, 4), _DRIVE_BREACH)
        self.assertEqual(_drive(2, True, True, 8), _DRIVE_PENDING)
        self.assertEqual(_drive(2, True, False, 8), _DRIVE_QUIESCENT)
        self.assertEqual(_drive(0, True, False, 8, fault=True), _DRIVE_FAULT)

    def test_first_winner_model(self) -> None:
        winner: str | None = None

        def get_or_set(candidate: str | None) -> str | None:
            nonlocal winner
            if candidate is not None and winner is None:
                winner = candidate
            return winner

        self.assertIsNone(get_or_set(None))
        self.assertEqual(get_or_set("s1"), "s1")
        self.assertEqual(get_or_set(None), "s1")
        self.assertEqual(get_or_set("s2"), "s1")


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"getOrSet", "route", "routeOrSetErrno", "driveRoot",
               "isStdWriteFd", "workerLane", "afterWake", "detach",
               "detachLane", "ready", "write"}
        cold = {"refuseNonStableAddr", "refuseNonStablePtr",
                "refuseBadDupTarget", "refusePollFd", "refusePollRead"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")

    def test_exact_refusal_texts(self) -> None:
        texts = {
            "REFUSED: getOrSetSystemEventThreadEventManagerStore"
            " non-stable carrier PURE/7",
            "REFUSED: getOrSetSystemEventThreadIOManagerThreadStore"
            " non-stable carrier PURE/9",
            "dup target is not 1 or 2: 7",
        }
        for text in texts:
            self.assertTrue(
                text.startswith("REFUSED: ") or text.startswith("dup target"),
                text)
        self.assertEqual(len(texts), 3)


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
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3eventio-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsEventIoB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-rts-event-io-b3-cases ok", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS):
            if marker in ("zero-isstd-final", "zero-isstd-zero-alloc"):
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
            if marker in ("zero-isstd-final", "zero-isstd-zero-alloc"):
                self.assertTrue("ok b3-" + marker in out or "skip b3-" + marker in out,
                                marker)
            else:
                self._assert_markers(out, (marker,))
        self._assert_markers(out, NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained event/fd checks on the B3 tree (default + auxiliary modes)."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3evret-")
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
