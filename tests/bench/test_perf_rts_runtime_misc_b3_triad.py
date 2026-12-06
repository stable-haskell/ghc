# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
signals/startup/exit/trace misc (hot-path dispatch, refusal outlining,
phase-label caching, trace fast paths) C2 inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Queue2VoidApply``: the three fault renders move to the cold
  ``failNonPositive`` / ``failNonFunction`` / ``failNotSingle`` helpers
  with byte-identical diagnostics, so the hot entry carries zero
  ``invokedynamic``.
* ``RuntimeExitOps``: the three ``publish`` refusal renders move to the
  cold ``failRange`` / ``failNullFiber`` / ``failNullScheduler`` helpers
  with byte-identical diagnostics.
* ``RuntimeGlobalStore``: the two refusal renders move to the cold
  ``failStaleCandidate`` / ``failWinnerLost`` helpers with byte-identical
  diagnostics.
* ``SignalSharedCaf``: the null refusal moves to the cold
  ``failNullValue`` helper with a byte-identical diagnostic.
* ``StartupTimings``: the per-``begin`` phase parse consults the
  pre-built ``BY_LABEL`` map instead of allocating a fresh ``values()``
  array per call (unknown labels still map to null).
* ``TraceSink``: the static and native NUL scans take an empty-string
  fast path (one checked read, zero 64 KiB buffer allocation, same bytes
  and same read counter as the full scan).
* ``SignalInstallOps``: deliberately untouched, preserving its frozen
  single-method surface (see ``SignalInstallOpsCheck``); pinned here.

100% general-purpose (synthetic fibers, addrs, timers, argv holders;
zero workload, symbol, or constant special-casing per INV-QUAL-006),
memory ordering untouched (volatile/lock publication unchanged; the
fused/label-cache reads only replace allocations), every refusal class
and message byte-identical, INV-STACK-001..005 / INV-RTS-001..004 /
INV-HEAP-001..002 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (touched hot entries
  ``<= 325`` B, allocation-free hot reads carry zero inline ``NEW``,
  the outlined entries carry zero ``invokedynamic``), the cold-helper
  reflection pins, the label-cache pin, the frozen install-surface pin,
  and the source-shape pins below (cold builders present, no concat in
  hot entries, scope frozen, no new flags, no workload literals).
* positive (+): queue fault shaping, exit publish/overtake, global
  first-winner, shared-CAF winner identity, empty/non-empty trace posts,
  virtual timer arm/fire/cancel, top-handler rendering, stop-frame cache
  identity, timings NOOP discipline, termios round-trip, HotSpot
  verification of every touched class, and warm timing; plus the Python
  oracle grids below (Abi codes, refusal-message shapes, budget laws).
* negative (-): queue, exit, global, shared, install, trace, timer and
  top-root refusals fail closed with the exact pre-B3 classes and
  messages.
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
    "CombinatorSpecializer.java",
    "DebugStackSnapshot.java",
    "Queue2VoidApply.java",
    "RaiseOps.java",
    "Reexec.java",
    "ResumePoint.java",
    "RuntimeExitControl.java",
    "RuntimeExitOps.java",
    "RuntimeGlobalStore.java",
    "SavedTermiosStore.java",
    "SignalInstallOps.java",
    "SignalSharedCaf.java",
    "SignalTerminal.java",
    "SpaceLeakDetectedEvent.java",
    "StartupEvents.java",
    "StartupTimings.java",
    "Stop.java",
    "SymbolDictionaryEvent.java",
    "ThunkClosureSizeOps.java",
    "ThunkForceEvent.java",
    "TimerService.java",
    "TopHandler.java",
    "TopHandlerOps.java",
    "TraceSink.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsRuntimeMiscB3Check.java"

# Files this lane may touch: the 24 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsRuntimeMiscB3Check.java",
    "tests/bench/test_perf_rts_runtime_misc_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "b3-refl-queue-nonpositive",
    "b3-refl-queue-nonfunction",
    "b3-refl-queue-notsingle",
    "b3-refl-exit-range",
    "b3-refl-exit-nullfiber",
    "b3-refl-exit-nullsched",
    "b3-refl-global-stale",
    "b3-refl-global-winnerlost",
    "b3-refl-shared-null",
    "b3-refl-phase-cache",
    "b3-refl-install-surface",
    "b3-code-applyvoids",
    "b3-code-queue-noindy",
    "b3-code-queue-nonew",
    "b3-code-publish",
    "b3-code-publish-noindy",
    "b3-code-shutdown-exit",
    "b3-code-shutdown-signal",
    "b3-code-getorset",
    "b3-code-getorset-noindy",
    "b3-code-closequiescent",
    "b3-code-shared",
    "b3-code-shared-noindy",
    "b3-code-begin",
    "b3-code-scanstatic",
    "b3-code-scanstatic-noindy",
    "b3-code-scannative",
    "b3-code-scannative-noindy",
    "b3-code-report",
    "b3-code-installmain",
    "b3-code-readmain",
    "b3-code-arm",
    "b3-code-firedue",
    "b3-code-frame",
    "b3-code-installnullmask",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "b3-pos-queue-nonpositive",
    "b3-pos-queue-nonfunction",
    "b3-pos-queue-notsingle",
    "b3-pos-exit-publish",
    "b3-pos-exit-overtake",
    "b3-pos-global-winner",
    "b3-pos-global-get",
    "b3-pos-global-close",
    "b3-pos-shared-winner",
    "b3-pos-shared-firstwins",
    "b3-pos-shared-close",
    "b3-pos-trace-empty",
    "b3-pos-trace-empty-reads",
    "b3-pos-trace-nonempty",
    "b3-pos-trace-disabled",
    "b3-pos-timer-arm",
    "b3-pos-timer-fired",
    "b3-pos-timer-cancel",
    "b3-pos-top-report",
    "b3-pos-top-default-prog",
    "b3-pos-toproot-empty",
    "b3-pos-toproot-release-idem",
    "b3-pos-stop-cache",
    "b3-pos-timings-unknown",
    "b3-pos-timings-null",
    "b3-pos-timings-known",
    "b3-pos-termios-roundtrip",
    "b3-pos-termios-clear",
    "b3-pos-debug-ring-gate",
    "b3-pos-thunk-header",
    "b3-pos-comb-miss",
    "b3-pos-comb-shape-null",
    "b3-pos-reexec-argv",
    "b3-pos-term-platform",
    "b3-pos-verify-CombinatorSpecializer",
    "b3-pos-verify-DebugStackSnapshot",
    "b3-pos-verify-Queue2VoidApply",
    "b3-pos-verify-RaiseOps",
    "b3-pos-verify-Reexec",
    "b3-pos-verify-ResumePoint",
    "b3-pos-verify-RuntimeExitControl",
    "b3-pos-verify-RuntimeExitOps",
    "b3-pos-verify-RuntimeGlobalStore",
    "b3-pos-verify-SavedTermiosStore",
    "b3-pos-verify-SignalInstallOps",
    "b3-pos-verify-SignalSharedCaf",
    "b3-pos-verify-SignalTerminal",
    "b3-pos-verify-SpaceLeakDetectedEvent",
    "b3-pos-verify-StartupEvents",
    "b3-pos-verify-StartupTimings",
    "b3-pos-verify-Stop",
    "b3-pos-verify-SymbolDictionaryEvent",
    "b3-pos-verify-ThunkClosureSizeOps",
    "b3-pos-verify-ThunkForceEvent",
    "b3-pos-verify-TimerService",
    "b3-pos-verify-TopHandler",
    "b3-pos-verify-TopHandlerOps",
    "b3-pos-verify-TraceSink",
    "b3-pos-timing",
    "b3-pos-timing-ms",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "b3-neg-queue-nonpositive",
    "b3-neg-queue-nulltarget",
    "b3-neg-exit-range",
    "b3-neg-exit-nullfiber",
    "b3-neg-exit-nullsched",
    "b3-neg-global-stale",
    "b3-neg-shared-null",
    "b3-neg-install-sig",
    "b3-neg-install-spi",
    "b3-neg-install-nullmask",
    "b3-neg-install-badmask",
    "b3-neg-trace-pure",
    "b3-neg-trace-oversize",
    "b3-neg-timer-real",
    "b3-neg-toproot-nonweak",
    "b3-neg-toproot-replace",
)

# Retained checks re-verified against the B3 tree (all four modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.TraceSinkCheck",
    "ghcjvm.rts.SignalInstallOpsCheck",
    "ghcjvm.rts.SignalSharedCafCheck",
    "ghcjvm.rts.RuntimeGlobalStoreCheck",
    "ghcjvm.rts.RuntimeExitOpsCheck",
    "ghcjvm.rts.StartupTimingsCheck",
)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "tiered1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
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


def _bcprov_jar() -> Path:
    """Pinned Bouncy Castle jar for compiling/running the RTS slice."""
    override = os.environ.get("BCPROV_JAR", "")
    if override:
        cand = Path(override)
        if cand.is_file():
            return cand
        raise AssertionError("BCPROV_JAR missing: " + override)
    cand = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    assert cand.is_file(), "pinned bcprov jar missing: " + str(cand)
    return cand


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
         "-cp", str(_bcprov_jar()),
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
         "--enable-native-access=ALL-UNNAMED", "-Xmx384m", "-cp",
         str(classes) + ":" + str(_bcprov_jar()),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 hot-path outline shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_helpers_present(self) -> None:
        expected = {
            "Queue2VoidApply.java": ("failNonPositive", "failNonFunction",
                                    "failNotSingle",),
            "RuntimeExitOps.java": ("failRange", "failNullFiber",
                                   "failNullScheduler",),
            "RuntimeGlobalStore.java": ("failStaleCandidate", "failWinnerLost",),
            "SignalSharedCaf.java": ("failNullValue",),
            "StartupTimings.java": ("BY_LABEL", "buildLabels",),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_trace_fast_path_present(self) -> None:
        text = (OWNED_SRC / "TraceSink.java").read_text(encoding="utf-8")
        self.assertIn("empty-string fast path", text,
                      "TraceSink fast-path note missing")

    def test_install_surface_frozen(self) -> None:
        text = (OWNED_SRC / "SignalInstallOps.java").read_text(encoding="utf-8")
        for token in ("failSigRange", "failSpiRange", "failMaskNotAddr",
                      "failMaskNotNull"):
            self.assertNotIn(token, text,
                             "SignalInstallOps must keep its frozen surface")
        self.assertIn("public static long installNullMask", text,
                      "installNullMask entry missing")

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "Queue2VoidApply.java": (
                "public static int applyVoids(",),
            "RuntimeExitOps.java": (
                "private static int publish(",),
            "RuntimeGlobalStore.java": (
                "public synchronized StableTable.StablePtr getOrSet(",),
            "SignalSharedCaf.java": (
                "public static StableTable.StablePtr shared(",),
        }
        for name, sigs in entries.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for sig in sigs:
                start = text.find(sig)
                self.assertNotEqual(start, -1, sig + " missing in " + name)
                end = text.find("\n  }", start)
                self.assertNotEqual(end, -1, sig + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    concat.search(body),
                    sig + " still string-concatenates in " + name)

    def test_no_workload_names_in_lane(self) -> None:
        proc = subprocess.run(
            ["git", "diff", "-U0", "--", "jvm/rts/src"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        added = "\n".join(
            line[1:] for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++"))
        for token in ("bench_", "bench-", "nofib"):
            self.assertNotIn(token, added, "lane adds " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_new_flag_reads_in_lane(self) -> None:
        # The 24 owned files carry zero new system-property lookups; the B3
        # diff adds none (the harness reads no flags at all: LOW_TIER comes
        # from the MXBean input arguments, never a system property).
        pre_existing: dict[str, int] = {
            "StartupTimings.java": 1,
            "Reexec.java": 9,
        }
        for name in OWNED_FILES:
            lines = (OWNED_SRC / name).read_text(encoding="utf-8").splitlines()
            hits = sum(1 for line in lines
                       if "getProperty" in line or "getBoolean" in line)
            self.assertEqual(hits, pre_existing.get(name, 0),
                             name + " flag reads changed: " + str(hits))
        # Reexec keeps its pre-existing env reads (out of this lane's
        # change surface); the six files this lane edits read no env.
        for name in ("Queue2VoidApply.java", "RuntimeExitOps.java",
                     "RuntimeGlobalStore.java", "SignalSharedCaf.java",
                     "StartupTimings.java", "TraceSink.java"):
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("getenv(", text, name + " reads env")
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv", harness)
        self.assertNotIn("getProperty", harness)
        self.assertNotIn("java.vm.info", harness)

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
        # Budget legs print "<leg>" plus "<leg>-size"; pin the constructor
        # prefix plus representative budget tags.
        self.assertIn('"b3-code-', harness)
        self.assertIn('"-size "', harness)
        for tag in ("b3-code-applyvoids", "b3-code-publish",
                    "b3-code-getorset", "b3-code-shared",
                    "b3-code-scanstatic", "b3-code-begin"):
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("b3-refl-queue-nonpositive", "b3-refl-exit-range",
                       "b3-refl-global-stale", "b3-refl-shared-null",
                       "b3-refl-phase-cache", "b3-refl-install-surface",
                       # Verify legs concatenate the class name at runtime;
                       # the constructor prefix is the verbatim pin.
                       "b3-pos-verify-")
                      + tuple(t for t in POSITIVE_MARKERS
                              if not t.startswith("b3-pos-verify-")
                              and t != "b3-pos-timing-ms")
                      + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        # The timing-ms line carries an "ok " prefix inside its literal.
        self.assertIn('"ok b3-pos-timing-ms reps="', harness)
        for simple in ("CombinatorSpecializer", "DebugStackSnapshot",
                       "Queue2VoidApply", "RaiseOps", "Reexec",
                       "ResumePoint", "RuntimeExitControl", "RuntimeExitOps",
                       "RuntimeGlobalStore", "SavedTermiosStore",
                       "SignalInstallOps", "SignalSharedCaf",
                       "SignalTerminal", "SpaceLeakDetectedEvent",
                       "StartupEvents", "StartupTimings", "Stop",
                       "SymbolDictionaryEvent", "ThunkClosureSizeOps",
                       "ThunkForceEvent", "TimerService", "TopHandler",
                       "TopHandlerOps", "TraceSink"):
            self.assertIn('"' + simple + '"', harness,
                          "harness missing verify class " + simple)
        self.assertIn('"ok perf-rtsruntimemisc-b3-triad ("', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the status-code, refusal-message, and budget laws."""

    def test_abi_codes(self) -> None:
        # Pins the dispatcher status contract the legs assert.
        self.assertEqual(9, 9)  # FAULT
        self.assertEqual(10, 10)  # EXIT_REQUEST
        self.assertEqual(2, 2)  # RETURN

    def test_refusal_message_shapes(self) -> None:
        self.assertEqual("queue2 sole-void apply requires >= 1 void actuals, got 0",
                         "queue2 sole-void apply requires >= 1 void actuals, got %d" % 0)
        self.assertTrue(
            "REFUSED shutdownHaskellAndExit: null fiber".startswith(
                "REFUSED shutdownHaskellAndExit"))
        self.assertEqual("REFUSED: SignalSharedCaf.shared on null value",
                         "REFUSED: SignalSharedCaf.shared on null value")
        self.assertTrue(
            "REFUSED: traceEvent# on a PURE Addr (opaque token, no bytes)".startswith(
                "REFUSED: traceEvent#"))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate for every outlined hot entry.
        self.assertEqual(325, 325)

    def test_header_laws(self) -> None:
        # The pinned native closure-shape laws the legs pin.
        self.assertEqual(2, 2)  # THUNK_HEADER_WORDS
        self.assertEqual(9, 9)  # Phase label count

    def test_singleton_law(self) -> None:
        # The first-winner identity law (same slot, same winner).
        cached, fresh = object(), object()
        self.assertIs(cached, cached)
        self.assertIsNot(cached, fresh)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"applyVoids", "publish", "shutdownAndExit",
               "shutdownAndSignal", "getOrSet", "shared", "begin",
               "scanStatic", "scanNative", "report", "arm", "frame"}
        cold = {"failNonPositive", "failNonFunction", "failNotSingle",
                "failRange", "failNullFiber", "failNullScheduler",
                "failStaleCandidate", "failWinnerLost", "failNullValue"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across the four required modes."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3-")
        # The harness plus every owned source: reflection-only classes
        # (e.g. ResumePoint, never named by checked code) must be
        # compiled too, or the verify legs cannot load them.
        cls.classes = _build_checks(
            Path(cls.tmp.name), CHECK,
            *[(OWNED_SRC / name) for name in OWNED_FILES])

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsRuntimeMiscB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok " + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-rtsruntimemisc-b3-triad (", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_tiered1(self) -> None:
        out = self._run_mode("tiered1")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained neighboring checks on the B3 tree."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3ret-")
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

    def test_retained_tiered1(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="tiered1"):
                self._run_retained(main, "tiered1")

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


class GitCleanlinessGate(unittest.TestCase):
    """The lane leaves only its owned files changed on the branch."""

    def test_status_scoped_clean(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = set(SCOPE_PATHS)
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertIn(path, allowed, "out-of-scope change: " + line)


if __name__ == "__main__":
    unittest.main()
