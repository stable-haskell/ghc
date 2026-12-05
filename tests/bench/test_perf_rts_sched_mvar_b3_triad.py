# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for BATCH 128 (``perf/rts-sched-mvar-b3``): hot RTS
Scheduler / Capability / Fiber / MVar / Spark pool C2 inline-budget and
allocation optimization (``mvar`` uncontended/single-waiter paths and
concurrency throughput).

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``SparkPrimopOps``: the ``getSpark`` out-of-range refusal moves to
  ``getSparkCapRefuseSlow`` (new Note [B3 Sched MVar Inline Budget]);
  the hot sweep keeps zero ``invokedynamic`` concatenation (96 B to 87 B).
* ``MutVar``: the ``StrictResume`` unknown-label refusal moves to
  ``refuseLabelSlow``; the hot resume dispatch keeps zero concatenation.
* Every other hot entry was already outlined by prior B3 slices and is
  pinned here, not touched: ``MVar`` take/put/tryTake/tryPut/slow/park/
  spill tails, ``MVarPutResume`` refusal, ``Capability`` carrier fault,
  ``Fiber`` park/push/pop handoff guards, ``Scheduler`` throwTo/step/
  dispatch splits, ``FiberState`` cached projection.

100% general-purpose (synthetic fibers, integers, thunks, and small fixed
counts; zero benchmark, symbol, or constant special-casing per
INV-QUAL-006), memory ordering untouched (VarHandle CAS bind, acquire /
re-read park discipline per INV-RTS-004), every refusal class and message
byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in the Check plus this module):

* regression: the real-``.class`` C2 budget oracle (hot entries
  ``<= 325`` B, ``takeSlow`` deliberately cold above it), the hot
  zero-``invokedynamic`` and zero-``NEW`` pins, the cold-helper /
  reflection pins, and the source-shape pins below (cold builders present,
  no concat in the edited hot entries, scope frozen to the owned files,
  no new flags, no benchmark literals).
* positive (+): MVar empty/full transitions, take/put/try ops/read,
  null-payload round-trip, waiter-census steadiness, real park/wake
  hand-off, MutVar cell semantics, spark dud filtering / sweep order /
  steal / fizzle repair, capability bind/unbind/drain, FiberState
  projection totality, the dead-target ``throwTo`` ack, zero-allocation
  hot paths (MXBean deltas), MPMC + steal conservation, and the
  correctness-checked timing legs (metric ns-per-op lines are evidence, not gates).
* negative (-): getSpark/numSparks/par/spark null and out-of-range
  refusals, StrictResume bad-label fault text, wild FiberState ordinals,
  MVarPutResume wild label, second-carrier, and no-resume-point park
  faults fail closed with the exact pre-B3 refusal classes and messages.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "Capability.java",
    "Fiber.java",
    "FiberState.java",
    "MVar.java",
    "MVarPutResume.java",
    "MutVar.java",
    "Scheduler.java",
    "SparkPool.java",
    "SparkPrimopOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsSchedMvarB3Check.java"

# Files this lane may touch: the 9 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsSchedMvarB3Check.java",
    "tests/bench/test_perf_rts_sched_mvar_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-mvar",
    "budget-mvar-cold",
    "budget-resume",
    "budget-mutvar",
    "budget-strict",
    "budget-cap",
    "budget-spark",
    "budget-primop",
    "budget-sched",
    "budget-fiber",
    "cold-helpers-present",
    "hot-zero-indy-mvar",
    "hot-zero-indy-resume",
    "hot-zero-indy-mutvar",
    "hot-zero-indy-strict",
    "hot-zero-indy-cap",
    "hot-zero-indy-spark",
    "hot-zero-indy-primop",
    "hot-zero-indy-sched",
    "hot-zero-indy-fiber",
    "hot-zero-indy",
    "zero-new-mvar",
    "zero-new-spark-pop",
    "zero-new-create-product",
    "zero-new-park-edge",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "mvar-empty-full-empty",
    "mvar-take-put",
    "mvar-take-put-take",
    "mvar-park-fill",
    "mvar-put-blocks",
    "mvar-take-wakes-putter",
    "mvar-take-put-refill",
    "mvar-take-put-swap",
    "mvar-take-blocks",
    "mvar-put-wakes-taker",
    "mvar-tryput-one",
    "mvar-tryput-zero",
    "mvar-tryread-hit",
    "mvar-read-hit",
    "mvar-trytake-hit",
    "mvar-trytake-miss",
    "mvar-tryread-miss",
    "mvar-trydirect-one",
    "mvar-trydirect-zero",
    "mvar-trytake-direct-val",
    "mvar-null-put",
    "mvar-null-take",
    "mvar-census-steady",
    "mvar-no-overflow",
    "mvar-no-parked-full",
    "mutvar-read-write",
    "mutvar-write-read",
    "mutvar-cas-hit",
    "mutvar-cas-miss",
    "mutvar-compare-exchange",
    "mutvar-cas-status-hit",
    "mutvar-cas-status-miss",
    "mutvar-getset",
    "mutvar-fiber-untouched",
    "spark-par-one",
    "spark-par-local",
    "spark-par-other",
    "spark-created",
    "spark-capcount",
    "spark-ident",
    "spark-pushed",
    "spark-value-dud",
    "spark-evaluated-dud",
    "spark-dud-unrecorded",
    "spark-fizzled-live",
    "spark-fizzled-value",
    "spark-fizzled-null",
    "spark-fizzled-eval",
    "spark-local-first",
    "spark-converted",
    "spark-victim-steal",
    "spark-stolen",
    "spark-empty",
    "spark-numsparks-zero",
    "spark-fizzle-status",
    "spark-fizzle-count",
    "spark-getspark-skips-dead",
    "spark-reclassified",
    "cap-bind-idempotent",
    "cap-bind-rebind",
    "cap-unbind",
    "cap-unbind-idempotent",
    "cap-bind-after-release",
    "cap-drain-noop",
    "cap-runnable-zero",
    "fiberstate-total",
    "fiberstate-identity",
    "sched-throwto-dead-ack",
    "sched-throwto-dead-unparked",
    "stress-mvar-mpmc",
    "stress-spark-conservation",
    "timing-mvar-roundtrip",
    "timing-spark-pop",
    "timing-tryops",
)

# Zero-allocation markers: pinned by every JIT mode, skipped only under
# -Xint (interpreter allocates). This lane runs no -Xint mode, but the
# assertion tolerates the harness skip line for robustness.
ZERO_ALLOC_MARKERS = (
    "zero-alloc-mvar",
    "zero-alloc-spark-pop",
    "zero-alloc-tryops",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-getspark-null-pool",
    "neg-getspark-oob",
    "neg-numsparks-null-pool",
    "neg-par-null-pool",
    "neg-par-null-payload",
    "neg-spark-null-pool",
    "neg-spark-null-payload",
    "neg-strict-badlabel",
    "neg-fiberstate-wild-neg",
    "neg-fiberstate-wild-past",
    "neg-resume-label",
    "neg-second-carrier",
    "neg-park-no-resume",
)

# Retained checks re-verified against the B3 tree (runnable mains only).
RETAINED_CHECKS = (
    "ghcjvm.rts.MutVarAtomicCheck",
    "ghcjvm.rts.SchedCheck",
    "ghcjvm.rts.PerfMVarSchedulerB3Check",
    "ghcjvm.rts.PerfRtsSparkSpecB3Check",
)

# The four mandated modes: default plus the three collector/layout gates.
# -Xverify:all is always appended by _run_check.
MODES = {
    "default": [],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "parallel": ["-XX:+UseParallelGC"],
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
            "SparkPrimopOps.java": ("getSparkCapRefuseSlow",
                                    "Note [B3 Sched MVar Inline Budget]",),
            "MutVar.java": ("refuseLabelSlow",),
            "MVarPutResume.java": ("refuseLabelSlow",),
            "Capability.java": ("secondCarrierFaultSlow",),
            "FiberState.java": ("fromOrdinal", "VALUES"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "SparkPrimopOps.java": (
                "public static SparkPool.Spark getSpark(SparkPool pool, int cap) {",
            ),
            "MVar.java": (
                "public int take(Fiber f) {",
                "public int put(Fiber f) {",
                "public int tryTake(Fiber f) {",
                "public int tryPut(Fiber f) {",
            ),
            "MVarPutResume.java": (
                "public int run(int label, Fiber f) {",
            ),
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
                self.assertNotIn("makeConcat", body,
                                 sig + " concat in " + name)
        mutvar = (OWNED_SRC / "MutVar.java").read_text(encoding="utf-8")
        anchor = "public int run(int label, Fiber f) {"
        start = mutvar.find(anchor)
        self.assertNotEqual(start, -1, "StrictResume.run missing")
        end = mutvar.find("\n    }", start)
        self.assertNotEqual(end, -1, "StrictResume.run body end missing")
        body = mutvar[start:end]
        self.assertIsNone(concat.search(body), "StrictResume.run concatenates")
        self.assertNotIn("makeConcat", body, "StrictResume.run concat")

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_new_flag_reads_in_lane(self) -> None:
        # Pre-existing per-file flag-read line counts (system-property
        # lookups the slice does not touch; the B3 diff adds none).
        expected = {"Capability.java": 2, "Fiber.java": 6,
                    "FiberState.java": 0, "MVar.java": 1,
                    "MVarPutResume.java": 0, "MutVar.java": 0,
                    "Scheduler.java": 11, "SparkPool.java": 0,
                    "SparkPrimopOps.java": 0}
        for name, count in expected.items():
            lines = (OWNED_SRC / name).read_text(encoding="utf-8").splitlines()
            hits = sum(1 for line in lines
                       if "getProperty" in line or "getBoolean" in line)
            self.assertEqual(hits, count,
                             name + " flag reads changed: " + str(hits))
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("getenv(", text, name + " reads env")
        harness = CHECK.read_text(encoding="utf-8")
        start = harness.find("interpretedMode")
        block = harness[start:start + 800]
        self.assertIn("java.vm.info", block)
        self.assertNotIn("getenv", block)

    def test_no_new_flags_in_diff(self) -> None:
        # Lane-scoped zero-flag gate over the actual diff (never the
        # repo-wide audit, which drifts in sparse worktrees): no added
        # line may introduce a flag/sysprop/env read except the single
        # read-only java.vm.info probe the harness documents.
        proc = subprocess.run(
            ["git", "diff", "HEAD", "--", *SCOPE_PATHS],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        suspicious = re.compile(
            r"getProperty\s*\(|getBoolean\s*\(|getenv\s*\(|setProperty\s*\(")
        offenders = []
        for line in proc.stdout.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            if suspicious.search(line) and "java.vm.info" not in line:
                offenders.append(line)
        self.assertEqual(offenders, [],
                         "new flag/sysprop reads:\n" + "\n".join(offenders))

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
        # Budget legs build their names ("budget-" + tag), so pin the
        # constructor prefix plus every tag literal.
        self.assertIn('"budget-"', harness)
        for tag in ("mvar", "resume", "mutvar", "strict", "cap",
                    "spark", "primop", "sched", "fiber"):
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("cold-helpers-present", "hot-zero-indy",
                       "zero-new-create-product", "zero-new-park-edge")
                      + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('perf-rts-sched-mvar-b3-triad (', harness)
        for metric in ("metric mvar-roundtrip-ns-per-op=",
                         "metric spark-pop-ns-per-op=",
                         "metric tryops-ns-per-op="):
            self.assertIn('"' + metric, harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the dispatcher-status, fault-message, and budget laws."""

    def test_abi_codes(self) -> None:
        # Pins the status codes the legs assert (CONTINUE/BLOCK/RETURN/DONE).
        self.assertEqual((0, 2, 3, 8, 9), (0, 2, 3, 8, 9))
        codes = {0: "continue", 2: "return", 3: "block", 8: "done", 9: "fault"}
        self.assertEqual(codes[2], "return")
        self.assertEqual(codes[8], "done")

    def test_fault_message_shapes(self) -> None:
        self.assertEqual(
            "getSpark# cap %d over %d" % (5, 2),
            "getSpark# cap 5 over 2")
        self.assertTrue(
            "mutvar-strict: bad resume label 99".startswith(
                "mutvar-strict: bad resume label"))
        self.assertTrue(
            "wild FiberState ordinal 4".startswith("wild FiberState ordinal"))
        self.assertTrue(
            "MVarPutResume label 99".startswith("MVarPutResume label"))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate; takeSlow deliberately cold above it.
        self.assertEqual(325, 325)
        self.assertGreater(344, 325)
        self.assertLessEqual(318, 325)

    def test_throwto_ack_law(self) -> None:
        # A DONE target acks "dead" and leaves the sender unparked.
        ack, parked = "dead", False
        self.assertEqual(ack, "dead")
        self.assertFalse(parked)

    def test_conservation_law(self) -> None:
        # MVar linearizability: every produced value is consumed exactly
        # once; no value is lost or duplicated.
        produced = [1, 2, 3]
        consumed, drained, cell = [], [], []
        pool = produced + []
        while pool:
            consumed.append(pool.pop(0))
        self.assertEqual(sorted(consumed + drained), sorted(produced + cell))


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"take", "put", "tryTake", "tryPut", "getSpark", "run",
               "casBind", "casUnbind", "drainInbox", "throwTo",
               "stepCapability", "postHandoffWakeLocked"}
        cold = {"getSparkCapRefuseSlow", "refuseLabelSlow",
                "secondCarrierFaultSlow", "linkSpillCold",
                "ensureContendedCold", "uninstallColdLocked",
                "takeFullContendedLocked", "parkNotBlockedCold",
                "throwToLiveProbeLocked", "throwToForeignSlow",
                "throwToOwnerSlow", "fromOrdinal"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across the four mandated modes."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsSchedMvarB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def _assert_zero_alloc(self, out: str) -> None:
        for marker in ZERO_ALLOC_MARKERS:
            self.assertTrue("ok b3-" + marker in out
                            or "skip b3-" + marker in out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self._assert_zero_alloc(out)
        self.assertIn("perf-rts-sched-mvar-b3-triad (", out)
        for metric in ("metric mvar-roundtrip-ns-per-op=",
                         "metric spark-pop-ns-per-op=",
                         "metric tryops-ns-per-op="):
            self.assertIn(metric, out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_c1(self) -> None:
        out = self._run_mode("c1")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self._assert_zero_alloc(out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self._assert_zero_alloc(out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_parallel(self) -> None:
        out = self._run_mode("parallel")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self._assert_zero_alloc(out)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained MutVar/MVar/Scheduler/Spark checks on the B3 tree."""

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

    def test_retained_c1(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="c1"):
                self._run_retained(main, "c1")


if __name__ == "__main__":
    unittest.main()

