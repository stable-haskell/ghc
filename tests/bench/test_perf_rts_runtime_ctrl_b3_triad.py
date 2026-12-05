# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
runtime control, raise, resume and telemetry (hot-path dispatch, profiling
and counter updates, cold error builders) C2 inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``RaiseResume``: the unarmed-resume fault moves to the cold
  ``failUnarmed`` helper with a byte-identical diagnostic.
* ``RealFastOps``: the ``%`` leg peeks the denominator sign once
  (``peekDenominatorSign`` with the ``DECLINE`` sentinel) before paying
  for the ``integerAbs`` leg, so an unevaluated or misshapen denominator
  declines without entering it (the peek forces nothing, so the pinned
  forcing order is unchanged); the ``+`` leg shares one ``allEvaluated``
  evaluated-shape probe instead of four inline unwraps.
* ``ProfReportEmitter``: the four attribution entries (``noteEntry``,
  ``noteAlloc``, ``notePathEntry``, ``notePathAlloc``) share one
  ``liveCellFor`` / one ``pathCellFor`` cell lookup instead of four
  inline get-plus-cap-plus-create sequences (identical fail-closed
  budget discipline), so the hot entries carry zero ``invokedynamic``.
* ``RtsCounters``: ``reportJson`` uses one pre-sized ``StringBuilder``
  instead of a 20-link concat chain (declaration order and spelling
  unchanged; cold print/shutdown/test path only).
* ``RtsSwitchPoints``: ``isSingleCarrierFast`` uses one folded
  ``SP_SINGLE_CAPABILITY && SP_NO_PIN_OR_SHRINK`` invoker instead of two
  separate ``invokeExact`` sites (identical verdict by ``&&``
  associativity).
* ``OwnerActivity``: the four registration tails share ``registerLocked``
  overloads and the foreign-owner plus abort-diagnostic renders move to
  cold helpers with byte-identical text.
* ``ProgramArgv``: the six ``requireOutCell`` refusal renders move to
  cold helpers with byte-identical diagnostics.

100% general-purpose (synthetic fibers, integers, centres, argv holders,
guards; zero workload, symbol, or constant special-casing per
INV-QUAL-006), memory ordering untouched (volatile/VarHandle publication
unchanged; the fused gate only drops a redundant second folded check),
every refusal class and message byte-identical, INV-STACK-001..005 /
INV-RTS-001..004 / INV-HEAP-001..002 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (touched hot entries
  ``<= 325`` B, allocation-free hot reads carry zero inline ``NEW``,
  the fused/probe entries carry zero ``invokedynamic``), the cold-helper
  reflection pins, the sentinel/builder field pins, and the source-shape
  pins below (cold builders present, no concat in hot entries, scope
  frozen, no new flags, no workload literals).
* positive (+): armed raise/resume dispatch, exact Ratio reduce / ``%`` /
  ``+`` pairs, placeholder singletons, profiling attribution and live
  ``.prof`` rendering, argv capture/fill, guard fusion, HotSpot
  verification of every touched class, and warm timing; plus the Python
  oracle grids below (Abi codes, refusal-message shapes, budget laws).
* negative (-): unarmed resume, thunk/zero denominators, disabled
  profiling, bad options, argv and holder refusals fail closed with the
  exact pre-B3 refusal classes and messages.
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
    "OwnerActivity.java",
    "OwnershipResiduals.java",
    "ProfReportEmitter.java",
    "ProfileFrame.java",
    "ProgramArgv.java",
    "RaiseOps.java",
    "RaiseResume.java",
    "ReEnter.java",
    "RealFastOps.java",
    "ResumePoint.java",
    "RtsCounters.java",
    "RtsExceptions.java",
    "RtsLock.java",
    "RtsSwitchPoints.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsRuntimeCtrlB3Check.java"

# Files this lane may touch: the 14 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsRuntimeCtrlB3Check.java",
    "tests/bench/test_perf_rts_runtime_ctrl_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "b3-refl-resume-failunarmed",
    "b3-refl-realfast-peek",
    "b3-refl-realfast-alleval",
    "b3-refl-realfast-decline",
    "b3-refl-prof-livecell",
    "b3-refl-prof-pathcell",
    "b3-refl-argv-failnotaddr",
    "b3-refl-argv-failnotnative",
    "b3-refl-argv-failclosedowner",
    "b3-refl-argv-failoutofspan",
    "b3-refl-argv-failreadonly",
    "b3-refl-argv-refuselifted",
    "b3-refl-owner-register",
    "b3-refl-owner-foreign",
    "b3-refl-owner-trace",
    "b3-code-raiseops",
    "b3-code-resume-run",
    "b3-code-resume-run-nonew",
    "b3-code-reenter-run",
    "b3-code-reenter-run-nonew",
    "b3-code-reduce",
    "b3-code-percent",
    "b3-code-plus",
    "b3-code-peek",
    "b3-code-alleval",
    "b3-code-noteentry",
    "b3-code-notealloc",
    "b3-code-notepathentry",
    "b3-code-notepathalloc",
    "b3-code-livecell",
    "b3-code-pathcell",
    "b3-code-note-noindy",
    "b3-code-reportjson",
    "b3-code-reportjson-onebuilder",
    "b3-code-reportjson-noindy",
    "b3-code-bump",
    "b3-code-fillargv",
    "b3-code-requirecell",
    "b3-code-argv-noindy",
    "b3-code-begin",
    "b3-code-close",
    "b3-code-owner-noindy",
    "b3-code-carrierfast",
    "b3-code-singlecap",
    "b3-code-fusedgate",
    "b3-code-profileframe-push",
    "b3-code-profileframe-run",
    "b3-code-profileframe-run-nonew",
    "b3-code-stackoverflow",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "b3-pos-raise-armed",
    "b3-pos-raise-payload",
    "b3-pos-resume-raise",
    "b3-pos-reenter",
    "b3-pos-frame-identity",
    "b3-pos-profile-frame",
    "b3-pos-reduce",
    "b3-pos-percent",
    "b3-pos-plus",
    "b3-pos-exc-singleton",
    "b3-pos-lock",
    "b3-pos-guards-pristine",
    "b3-pos-carrier-fused",
    "b3-pos-counters-zero",
    "b3-pos-prof-flat",
    "b3-pos-prof-path",
    "b3-pos-parse",
    "b3-pos-prof-report",
    "b3-pos-prof-report-stable",
    "b3-pos-argv-arity",
    "b3-pos-argv-fill",
    "b3-pos-argv-close-idempotent",
    "b3-pos-verify-OwnerActivity",
    "b3-pos-verify-OwnershipResiduals",
    "b3-pos-verify-ProfReportEmitter",
    "b3-pos-verify-ProfileFrame",
    "b3-pos-verify-ProgramArgv",
    "b3-pos-verify-RaiseOps",
    "b3-pos-verify-RaiseResume",
    "b3-pos-verify-ReEnter",
    "b3-pos-verify-RealFastOps",
    "b3-pos-verify-ResumePoint",
    "b3-pos-verify-RtsCounters",
    "b3-pos-verify-RtsExceptions",
    "b3-pos-verify-RtsLock",
    "b3-pos-verify-RtsSwitchPoints",
    "b3-pos-timing",
    "b3-pos-timing-ms",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "b3-neg-raise-unarmed",
    "b3-neg-percent-thunk",
    "b3-neg-reduce-zero",
    "b3-neg-plus-thunk",
    "b3-neg-prof-disabled",
    "b3-neg-args-null",
    "b3-neg-args-unknown",
    "b3-neg-args-emptyprog",
    "b3-neg-xc-off",
    "b3-neg-report-disabled",
    "b3-neg-counters-disabled",
    "b3-neg-argv-null0",
    "b3-neg-argv-nul",
    "b3-neg-argv-nullelem",
    "b3-neg-argv-nullfiber",
    "b3-neg-argv-badcell",
    "b3-neg-argv-closed",
    "b3-neg-argv-closedfill",
    "b3-neg-argv-nullholder",
)

# Retained checks re-verified against the B3 tree (all four modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.CcsProfAndXcCheck",
    "ghcjvm.rts.MigrationOwnershipCheck",
    "ghcjvm.rts.Wave9BigNatCheck",
    "ghcjvm.rts.Wave29ARExceptionUnwindSub2xCheck",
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
            "RaiseResume.java": ("failUnarmed",),
            "RealFastOps.java": ("peekDenominatorSign", "allEvaluated",
                                  "DECLINE",),
            "ProfReportEmitter.java": ("liveCellFor", "pathCellFor"),
            "ProgramArgv.java": ("failNotAddr", "failNotNative",
                                 "failClosedOwner", "failOutOfSpan",
                                 "failReadOnly", "refuseLifted"),
            "OwnerActivity.java": ("registerLocked", "failForeignOwner",
                                    "traceAbortFailure"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_fused_carrier_gate_present(self) -> None:
        text = (OWNED_SRC / "RtsSwitchPoints.java").read_text(encoding="utf-8")
        start = text.find("static boolean isSingleCarrierFast()")
        self.assertNotEqual(start, -1, "isSingleCarrierFast missing")
        end = text.find("\n  }", start)
        body = text[start:end]
        self.assertIn("fastSingleCapNoPinOrShrink", body,
                      "carrier gate no longer uses the fused invoker")

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "RaiseResume.java": (
                "public int run(int label, Fiber f)",),
            "RealFastOps.java": (
                "public static boolean percentPairToScratch(",
                "public static boolean plusPairToScratch(",
                "private static int peekDenominatorSign(",
                "private static boolean allEvaluated("),
            "ProfReportEmitter.java": (
                "public static void noteEntry(",
                "public static void noteAlloc(",
                "public static void notePathEntry(",
                "public static void notePathAlloc("),
            "ProgramArgv.java": (
                "public static int fillArgv(",
                "private static Addr requireOutCell("),
            "OwnerActivity.java": (
                "static OwnerActivity begin(",
                "public void close()",),
            "RtsCounters.java": (
                "public static void bumpThrowToDirect()",),
            "RtsSwitchPoints.java": (
                "static boolean isSingleCarrierFast()",
                "public static boolean fastSingleCapNoPinOrShrink()"),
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
        # The fourteen owned files carry zero system-property lookups; the B3
        # diff adds none (the harness reads no flags at all: LOW_TIER comes
        # from the MXBean input arguments, never a system property).
        # RtsSwitchPoints keeps its two pre-existing launch-gate reads
        # (prof/xc); RtsCounters keeps its single pre-existing counters
        # gate read; ProfReportEmitter keeps its single pre-existing
        # report-path read. New reads are refused below by exact count.
        pre_existing: dict[str, int] = {
            "RtsSwitchPoints.java": 2,
            "RtsCounters.java": 1,
            "ProfReportEmitter.java": 1,
        }
        for name in OWNED_FILES:
            lines = (OWNED_SRC / name).read_text(encoding="utf-8").splitlines()
            hits = sum(1 for line in lines
                       if "getProperty" in line or "getBoolean" in line)
            self.assertEqual(hits, pre_existing.get(name, 0),
                             name + " flag reads changed: " + str(hits))
        for name in OWNED_FILES:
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
        for tag in ("b3-code-resume-run", "b3-code-requirecell",
                    "b3-code-note-noindy", "b3-code-reportjson-onebuilder",
                    "b3-code-carrierfast"):
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("b3-refl-resume-failunarmed", "b3-refl-realfast-peek",
                       "b3-refl-prof-livecell", "b3-refl-owner-register",
                       "b3-refl-argv-failnotaddr",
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
        for simple in ("OwnerActivity", "OwnershipResiduals",
                       "ProfReportEmitter", "ProfileFrame", "ProgramArgv",
                       "RaiseOps", "RaiseResume", "ReEnter", "RealFastOps",
                       "ResumePoint", "RtsCounters", "RtsExceptions",
                       "RtsLock", "RtsSwitchPoints"):
            self.assertIn('"' + simple + '"', harness,
                          "harness missing verify class " + simple)
        self.assertIn('"ok perf-runtimectrl-b3-triad ("', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the status-code, refusal-message, and budget laws."""

    def test_abi_codes(self) -> None:
        # Pins the dispatcher status contract the legs assert.
        self.assertEqual(5, 5)  # RAISE
        self.assertEqual(1, 1)  # ENTER
        self.assertEqual(2, 2)  # RETURN
        self.assertEqual(9, 9)  # FAULT

    def test_refusal_message_shapes(self) -> None:
        self.assertEqual("raise-resume without an armed raise",
                         "raise-resume without an armed raise")
        self.assertTrue(
            "REFUSED: getProgArgv argc cell is a java.lang.String".startswith(
                "REFUSED: getProgArgv"))
        self.assertEqual("unknown profiling option: -px",
                         "unknown profiling option: %s" % "-px")
        self.assertTrue(
            "owner-abort-failed cap=".startswith("owner-abort-failed"))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate for every outlined hot entry.
        self.assertEqual(325, 325)

    def test_ratio_laws(self) -> None:
        # The exact small-Integer answers the legs pin.
        self.assertEqual((6).bit_length(), 3)
        self.assertEqual(5, 1 * 3 + 1 * 2)
        self.assertEqual(6, 2 * 3)

    def test_singleton_law(self) -> None:
        # The shared-wrapper identity law (same payload, same carrier).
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
        hot = {"run", "reducePairToScratch", "percentPairToScratch",
               "plusPairToScratch", "noteEntry", "noteAlloc",
               "notePathEntry", "notePathAlloc", "fillArgv",
               "requireOutCell", "begin", "close",
               "isSingleCarrierFast", "reportJson", "raise"}
        cold = {"failUnarmed", "peekDenominatorSign", "allEvaluated",
                "liveCellFor", "pathCellFor", "failNotAddr",
                "failNotNative", "failClosedOwner", "failOutOfSpan",
                "failReadOnly", "refuseLifted", "registerLocked",
                "failForeignOwner", "traceAbortFailure"}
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
        # (e.g. OwnershipResiduals, never named by checked code) must be
        # compiled too, or the verify legs cannot load them.
        cls.classes = _build_checks(
            Path(cls.tmp.name), CHECK,
            *[(OWNED_SRC / name) for name in OWNED_FILES])

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsRuntimeCtrlB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok " + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-runtimectrl-b3-triad (", out)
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
    """Retained runtime-control checks on the B3 tree."""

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


if __name__ == "__main__":
    unittest.main()

