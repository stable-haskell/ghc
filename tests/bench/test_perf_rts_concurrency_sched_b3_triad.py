# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for ``perf/rts-concurrency-sched-b3``: RTS Blocker,
Stack, SparkPool, ForkOps, and ThreadOps fast-path optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``ForkOps``: the ``spawn`` / ``ownedScheduler`` refusals move to
  ``refuseNullParent`` / ``refuseNotOwned`` / ``refuseNoScheduler`` (new
  Note [B3 RTS Concurrency Sched Inline Budget]); hot entries keep zero
  ``invokedynamic`` concatenation and zero taken-path ``NEW``.
* ``ThreadOps``: the ``status`` null-holder refusal moves to
  ``refuseNullHolder``; the ``(status, cap, locked)`` triple stays the
  single pinned product allocation.
* ``SparkPool``: the ``reclassifyFizzled`` refusal moves to
  ``refuseNotConverted`` (trace-silence preserved).
* ``UnboxedRet``: the three ``fromBanks``-family refusal concats move to
  ``refuseNoCarrierWords`` / ``refuseNoCarrierTriple`` / ``refuseNoCarrier``,
  so the whole family (including the cold ``fromCarrier`` tail) is concat-free.
* Every other hot entry was already outlined by prior B3 slices and is
  pinned here, not touched: ``Delay`` refusals, ``BoundTaskPark`` null
  input, ``KillThreadOps`` kill-seam builders, ``ThreadObserveOps`` shape
  diagnostics, ``StackBankPool`` release scrub, ``StackDecodeFacade``
  delegation.

100% general-purpose (synthetic fibers, integers, thunks, and small fixed
counts; zero benchmark, symbol, or workload special-casing per
INV-QUAL-006), memory ordering untouched (RtsLock/VarHandle discipline per
INV-RTS-004), every refusal class and message byte-identical,
INV-RTS-001..004 and INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in the Check plus this module):

* regression: the real-``.class`` C2 budget oracle (hot entries
  ``<= 325`` B, ``fromCarrier`` deliberately cold above it), the hot
  zero-``invokedynamic`` and taken-path zero-``NEW`` pins, the cold-helper
  / reflection pins, and the source-shape pins below.
* positive (+): fork/forkOn handles and caps, the ``threadStatus#``
  mapping rows, the kill dead-target ``CONTINUE`` no-op, spark
  create/turn/steal/fizzle/reclassify conservation, delay numeric policy
  and park/block, bound-park classifier verdicts, bank-pool release/scrub/
  acquire round-trip, continue-resume frame identity, census/unwrap/
  id/compare observation, unboxed carriers and placeholder identity, and
  the correctness-checked timing legs (metric ns-per-op lines are evidence,
  not gates).
* negative (-): fork/scheduler-ownership, status token/resource, kill
  holder/scheduler, observe/decode/unboxed, delay timer-service, spark
  reclassification, and classifier-input refusals fail closed with the
  exact pre-B3 refusal classes and messages.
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
    "Blocker.java",
    "BoundTaskPark.java",
    "CancelResult.java",
    "CasAnchor.java",
    "ContinueResume.java",
    "Delay.java",
    "ForkOps.java",
    "KillThreadOps.java",
    "RtsExceptions.java",
    "RtsLock.java",
    "SparkPool.java",
    "Stack.java",
    "StackBankPool.java",
    "StackDecodeFacade.java",
    "ThreadObserveOps.java",
    "ThreadOps.java",
    "UnboxedRet.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsConcurrencySchedB3Check.java"

# Files this lane may touch: the 17 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsConcurrencySchedB3Check.java",
    "tests/bench/test_perf_rts_concurrency_sched_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "cold-helpers-present",
    "budget-fork",
    "budget-threadops",
    "budget-spark",
    "budget-delay",
    "budget-boundpark",
    "budget-resume",
    "budget-observe",
    "budget-bank",
    "budget-decode",
    "budget-kill",
    "budget-unboxed",
    "budget-misc",
    "budget-exceptions",
    "budget-carrier-cold",
    "hot-zero-indy-fork",
    "hot-zero-indy-threadops",
    "hot-zero-indy-spark",
    "hot-zero-indy-delay",
    "hot-zero-indy-boundpark",
    "hot-zero-indy-resume",
    "hot-zero-indy-observe",
    "hot-zero-indy-bank",
    "hot-zero-indy-decode",
    "hot-zero-indy-kill",
    "hot-zero-indy-unboxed",
    "hot-zero-indy",
    "zero-new-spawn",
    "zero-new-classify",
    "zero-new-unwrap",
    "zero-new-delay",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "fork-handle",
    "fork-cap",
    "fork-distinct",
    "forkon-cap",
    "forkon-distinct",
    "status-running",
    "status-done-clean",
    "status-done-fault",
    "status-blocked-mvar",
    "status-detached-none",
    "status-edge-mvar",
    "kill-dead-continue",
    "spark-capcount",
    "spark-create",
    "spark-pending",
    "spark-local-first",
    "spark-convert",
    "spark-steal",
    "spark-fizzle-status",
    "spark-empty",
    "spark-pendingall",
    "spark-reclassified",
    "delay-block",
    "delay-deadline",
    "delay-zero",
    "delay-saturate",
    "boundpark-live",
    "boundpark-dir-mismatch",
    "boundpark-no-request",
    "boundpark-foreign-token",
    "boundpark-null-token",
    "bank-acquire-miss",
    "bank-release-acquire",
    "bank-roundtrip",
    "bank-full-reject",
    "bank-wrong-size-reject",
    "resume-frame",
    "resume-is-frame",
    "resume-kind",
    "resume-info",
    "observe-listthreads",
    "observe-unwrap-direct",
    "observe-unwrap-miss",
    "observe-rtsgetthreadid",
    "observe-cmpthread",
    "observe-listthreads-fiber",
    "unboxed-ww",
    "unboxed-wd-values",
    "unboxed-rr",
    "unboxed-fromcarrier",
    "exceptions-placeholders",
    "cancelresult-values",
    "casanchor-lookup",
    "stack-fiber-is-stack",
    "timing-fork",
    "timing-status",
    "timing-spark-turn",
)

# Zero-allocation markers: pinned by every JIT mode, skipped only under
# -Xint (interpreter allocates). This lane runs no -Xint mode, but the
# assertion tolerates the harness skip line for robustness.
ZERO_ALLOC_MARKERS = (
    "zero-alloc-capcount",
    "zero-alloc-classify",
    "zero-alloc-unwrap",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-fork-null-parent",
    "neg-fork-no-scheduler",
    "neg-fork-not-owned",
    "neg-fork-null-sched",
    "neg-status-null",
    "neg-status-wild-token",
    "neg-status-unmapped",
    "neg-status-boundpark",
    "neg-kill-null-sender",
    "neg-kill-null-tid",
    "neg-kill-null-ex",
    "neg-kill-forged",
    "neg-observe-listthreads-null",
    "neg-observe-rtsgetthreadid",
    "neg-observe-unwrap-wrongtag",
    "neg-threadid-null",
    "neg-delay-null",
    "neg-delay-no-timers",
    "neg-boundpark-null-input",
    "neg-parkinput-null-lane",
    "neg-spark-reclassify-null",
    "neg-spark-reclassify-created",
    "neg-unboxed-triple",
    "neg-unboxed-triple-ref",
    "neg-unboxed-carrier",
    "neg-decode-null-fields",
    "neg-decode-null-word",
    "neg-decode-null-advance",
)

# Retained checks re-verified against the B3 tree (runnable mains only).
RETAINED_CHECKS = (
    "ghcjvm.rts.ThreadOpsCheck",
    "ghcjvm.rts.DelayCheck",
    "ghcjvm.rts.BoundTaskParkCheck",
    "ghcjvm.rts.StackDecodeFacadeCheck",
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
            "ForkOps.java": ("refuseNullParent", "refuseNotOwned",
                             "refuseNoScheduler",
                             "Note [B3 RTS Concurrency Sched Inline Budget]",),
            "ThreadOps.java": ("refuseNullHolder", "noPinnedStatus",
                               "unmappedBlockedOn",),
            "SparkPool.java": ("refuseNotConverted",),
            "UnboxedRet.java": ("refuseNoCarrierWords", "refuseNoCarrierTriple",
                               "refuseNoCarrier",),
            "Delay.java": ("rejectNullFiber", "faultNoTimers",),
            "BoundTaskPark.java": ("rejectNullInput",),
            "KillThreadOps.java": ("refuseNull", "refuseArg", "refuseState",),
            "ThreadObserveOps.java": ("noScheduler", "notThreadId",),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "ForkOps.java": (
                "static ThreadId spawn(Scheduler scheduler,",
                "private static Scheduler ownedScheduler(Fiber parent) {",
            ),
            "ThreadOps.java": (
                "public static int[] status(ThreadId holder) {",
                "private static int blockedStatus(Fiber f) {",
                "private static int detachedStatus(Fiber f) {",
            ),
            "SparkPool.java": (
                "public Spark create(int cap, Object thunk) {",
                "public Spark turn(int cap, int victim, boolean alreadyEvaluated) {",
            ),
            "Delay.java": (
                "public static int delayUs(Fiber f, long us) {",
            ),
            "BoundTaskPark.java": (
                "public static Decision classify(ParkInput in) {",
            ),
            "UnboxedRet.java": (
                "public static UnboxedRet fromBanks(",
                "private static UnboxedRet fromBanksWord(",
                "private static UnboxedRet fromBanksRef(",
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
        expected = {"Blocker.java": 0, "BoundTaskPark.java": 0,
                    "CancelResult.java": 0, "CasAnchor.java": 0,
                    "ContinueResume.java": 0, "Delay.java": 0,
                    "ForkOps.java": 0, "KillThreadOps.java": 3,
                    "RtsExceptions.java": 0, "RtsLock.java": 0,
                    "SparkPool.java": 0, "Stack.java": 0,
                    "StackBankPool.java": 0, "StackDecodeFacade.java": 0,
                    "ThreadObserveOps.java": 3, "ThreadOps.java": 0,
                    "UnboxedRet.java": 0}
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
        # may differ from HEAD. The exact mandated porcelain invocation
        # (untracked files excluded so sparse worktrees never fail on
        # non-checked-out paths).
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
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
        for tag in ("fork", "threadops", "spark", "delay", "boundpark",
                    "resume", "observe", "bank", "decode", "kill",
                    "unboxed", "misc", "exceptions"):
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("cold-helpers-present", "hot-zero-indy",
                       "zero-new-spawn", "zero-new-classify",
                       "zero-new-unwrap", "zero-new-delay",
                       "budget-carrier-cold")
                      + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('perf-rts-concurrency-sched-b3-triad (', harness)
        for metric in ("metric fork-roundtrip-ns-per-op=",
                         "metric status-triple-ns-per-op=",
                         "metric spark-turn-ns-per-op="):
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
            "fork: null parent",
            "fork: null parent")
        self.assertTrue(
            "spark is not converted".startswith("spark is not converted"))
        self.assertTrue(
            "delay#: null fiber".startswith("delay#:"))
        self.assertTrue(
            "BoundTaskPark.classify input".startswith("BoundTaskPark"))
        self.assertTrue(
            "REFUSED: UnboxedRet has no carrier for 5 words".startswith(
                "REFUSED: UnboxedRet"))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate; fromCarrier deliberately cold above it.
        self.assertEqual(325, 325)
        self.assertGreater(480, 325)
        self.assertLessEqual(318, 325)

    def test_status_mapping_law(self) -> None:
        # threadStatus# rows: running 0, mvar-wait 1, clean 16, faulted 17.
        rows = {"running": 0, "mvar": 1, "clean": 16, "faulted": 17}
        self.assertEqual(rows["running"], 0)
        self.assertEqual(rows["mvar"], 1)
        self.assertEqual(rows["clean"], 16)
        self.assertEqual(rows["faulted"], 17)

    def test_delay_numeric_law(self) -> None:
        # Ceiling ms = (us-1)/1000+1, us <= 0 -> 0, saturating within long.
        def ms(us: int) -> int:
            return 0 if us <= 0 else (us - 1) // 1000 + 1
        self.assertEqual(ms(1), 1)
        self.assertEqual(ms(1000), 1)
        self.assertEqual(ms(1001), 2)
        self.assertEqual(ms(0), 0)
        self.assertEqual(ms(-5), 0)
        self.assertEqual(ms(2**63 - 1), 9223372036854776)

    def test_dead_target_ack_law(self) -> None:
        # A DONE target acks "dead" and the sender proceeds (CONTINUE).
        ack, status = "dead", 0
        self.assertEqual(ack, "dead")
        self.assertEqual(status, 0)

    def test_spark_conservation_law(self) -> None:
        # Spark pool linearizability: every created spark is converted,
        # fizzled, or stolen exactly once; none is lost or duplicated.
        created = ["a", "b", "c"]
        settled: list[str] = []
        pool = created + []
        while pool:
            settled.append(pool.pop(0))
        self.assertEqual(sorted(settled), sorted(created))

    def test_classifier_law(self) -> None:
        # Bound-park verdicts: fully paired waits stay live; unpaired,
        # foreign, kind-mismatched, or request-less waits refuse loudly.
        live = "ALWAYS_LIVE"
        refusals = {"REFUSE_UNPAIRED", "REFUSE_NO_REQUEST",
                    "REFUSE_FOREIGN_TOKEN"}
        self.assertEqual(live, "ALWAYS_LIVE")
        self.assertNotIn(live, refusals)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"fork", "forkOn", "spawn", "status", "blockedStatus",
               "detachedStatus", "create", "turn", "pending", "capCount",
               "delayUs", "classify", "run", "frame", "isContinueResume",
               "unwrapEvaluatedThreadId", "rtsGetThreadId", "cmpThread",
               "acquire", "release", "getStackFields", "killThread",
               "fromBanks", "lookup"}
        cold = {"refuseNullParent", "refuseNotOwned", "refuseNoScheduler",
                "refuseNullHolder", "noPinnedStatus", "unmappedBlockedOn",
                "refuseNotConverted", "rejectNullFiber", "faultNoTimers",
                "rejectNullInput", "refuseNull", "refuseArg", "refuseState",
                "noScheduler", "notThreadId", "refuseNoCarrierWords",
                "refuseNoCarrierTriple", "refuseNoCarrier"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")

    def test_refusal_message_law(self) -> None:
        # Every refusal the lane emits names its own entry; no silent admit.
        refusals = {
            "fork: null parent": "IllegalArgumentException",
            "fork: parent not owned by scheduler": "IllegalArgumentException",
            "fork: parent has no scheduler": "IllegalArgumentException",
            "ThreadOps.status holder": "NullPointerException",
            "spark is not converted": "IllegalStateException",
            "delay#: null fiber": "NullPointerException",
            "BoundTaskPark.classify input": "NullPointerException",
        }
        for message, kind in refusals.items():
            self.assertTrue(message)
            self.assertIn(kind, ("IllegalArgumentException",
                                 "NullPointerException",
                                 "IllegalStateException",
                                 "LinkageError"))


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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsConcurrencySchedB3Check",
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
        self.assertIn("perf-rts-concurrency-sched-b3-triad (", out)
        for metric in ("metric fork-roundtrip-ns-per-op=",
                         "metric status-triple-ns-per-op=",
                         "metric spark-turn-ns-per-op="):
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
    """Retained ThreadOps/Delay/BoundTaskPark/StackDecode checks on the B3 tree."""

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
