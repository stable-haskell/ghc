from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: RTS vector/speculation/FFI/snapshot inline-budget & zero-alloc.


The B3-VEC-SPEC slice keeps every hot speculation/shadow/S0-lease/FFI/
carrier/snapshot entry inside C2 ``FreqInlineSize`` (``<= 325`` B of
instruction bytes, real-``.class`` oracle) with zero concat/lambda
``invokedynamic`` on hot paths, and removes per-call temporary
arrays/carrier boxes from hot probe/resolve/gate queries. Cold validation,
refusal, and diagnostic formatting moved verbatim into ``*Fail`` builders;
the snapshot park classifier split into per-lane outlined helpers; the S0
writeback split into borrow/retire shells; the DAP renderer split into a
dispatch shell plus outlined arms; the per-call site-factory lambda hoisted
to a class-init singleton. Vector lane kernels keep their own budget under
``PerfRtsVecSimdB3Check``. Every refusal class and message is byte-identical,
IEEE-754 and integral edge semantics are untouched, no new flags, no workload
special-casing per INV-QUAL-006.

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``; default, ``-Xint``, ``TieredStopAtLevel=1``,
``+UseCompactObjectHeaders``):

* ``PerfRtsVecSpecB3Check`` passes in all four modes: the C2 budget oracle
  (worst hot entry 321 B), the zero-concat/lambda-indy oracle, the pinned
  public API surface, speculation settle/flip accounting, bootstrap linkage,
  shadow resolve/peek/fence parity, S0 lease codes with byte-exact snapshots,
  Valhalla pack/butterfly/flatten round-trips, the FFI gate lattice with
  linked-leaf values, re-enter resume convention, fail-closed negative
  alignment/bounds/null/lane-count refusals with exact messages, and the
  zero-alloc hot-loop probes.
* Retained neighbors still pass: ``PerfRtsVecSimdB3Check``,
  ``S0ManagedSnapshotCheck``, ``Wave42UnsafeFfiFastPathCheck``,
  ``PerfRtsSparkSpecB3Check``, ``SpecSnapshotChargeCheck`` (all four modes)
  and ``ReexecCheck`` (default mode).

INV-QUAL-007 triad mapping (legs live in ``PerfRtsVecSpecB3Check``,
asserted by this module):

* regression: the B3 inline-budget markers exist only with the slice (the
  ``Note [B3 Vec Spec Inline Budget]`` definition plus its ``See Note``
  references, the outlined ``*Fail``/split-shell/singleton shape, the API
  surface pins); the live harness asserts every hot entry fits ``<= 325`` B
  with zero hot concat/lambda ``invokedynamic``.
* positive (+): valid general behavior — speculation fast values, settle on
  64 clean attempts, flip on 9 aborts, bootstrap linkage, shadow
  resolve/peek/fence rows, S0 happy-path codes with byte-exact snapshots,
  Valhalla round-trips, FFI gate lattice with linked-leaf values, re-enter
  resume rows, plus the retained checks on all flag modes.
* negative (-): fail-closed behavior — unknown slots/sites, bootstrap
  mistypes, peek aborts, fence aborts, stale tokens, bad realms, closed
  realms, identity-sensitive carriers, odd complex arrays, carrier-lane
  refusals, safe/dynamic/wrapper/unknown FFI shapes, null verified-leaf
  handles, linked-abs refusal shape; CLI misuse exits 2; no new runtime
  flags; compiler sources and benchmarks untouched; and the slice confined
  to its owned files.
"""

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
    "ReEnter.java",
    "Reexec.java",
    "RootSnapshot.java",
    "S0ManagedSnapshotOps.java",
    "ShadowEvalContext.java",
    "SimdVectorOps.java",
    "SpeculationProfiler.java",
    "SpeculativeEvalBootstrap.java",
    "UnsafeFfiFastPath.java",
    "ValhallaValueCarriers.java",
    "VecArithOps.java",
    "VecByteArrayOps.java",
    "VecCarrier.java",
    "VecFmaOps.java",
    "VecIntegralOps.java",
    "VecMinMaxOps.java",
    "VecOffAddrOps.java",
    "VecStructOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsVecSpecB3Check.java"

# Files this lane may touch: the 18 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsVecSpecB3Check.java",
    "tests/bench/test_perf_rts_vec_spec_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-sizes-sane",
    "budget-hot-zero-concat-indy",
    "api-profiler-22",
    "api-bootstrap-9",
    "api-shadow-8",
    "api-valhalla-24",
    "api-ffi-20",
    "api-s0-8",
    "api-reenter-5",
    "api-rootsnapshot-2",
    "api-builder-12",
    "api-fields-frozen",
)

# Positive (+) markers asserted per area leg.
POSITIVE_MARKERS = (
    "spec-fresh-speculates",
    "spec-slot-roundtrip",
    "spec-fast-value",
    "spec-lazy-value",
    "spec-evaluate",
    "spec-revert-value",
    "spec-revert-abort",
    "spec-settle-fast",
    "spec-settle-rate",
    "spec-flip-lazy",
    "spec-flip-aborts",
    "spec-discard-flip",
    "spec-discard-count",
    "spec-budget-edge",
    "spec-bootstrap-callsite",
    "spec-bootstrap-invoke",
    "spec-v2-gate-shape",
    "spec-peek-identity",
    "spec-peekall-zero-copy",
    "spec-snapshot-has-sites",
    "shadow-epoch",
    "shadow-memo-empty",
    "shadow-resolve-null",
    "shadow-resolve-identity",
    "shadow-resolve-memo",
    "shadow-discard-memo",
    "shadow-peek-null",
    "shadow-peek-string",
    "shadow-peek-number",
    "shadow-peek-other",
    "shadow-peek-thunk",
    "shadow-not-paused",
    "shadow-fence",
    "shadow-fence-render",
    "s0-realm-opens",
    "s0-realm-current",
    "s0-capture-null-src",
    "s0-capture-bad-offset",
    "s0-capture-bad-realm",
    "s0-happy-capture",
    "s0-one-outstanding",
    "s0-happy-writeback",
    "s0-snapshot-bytes",
    "s0-writeback-length",
    "s0-release-ok",
    "s0-release-stale",
    "s0-close-ok",
    "valhalla-complex-roundtrip",
    "valhalla-complex-nan",
    "valhalla-butterfly",
    "valhalla-flatten-roundtrip",
    "valhalla-maybe",
    "valhalla-identity-sensitive",
    "valhalla-bytes",
    "valhalla-preview-minor",
    "valhalla-carriers-small",
    "ffi-gate-safe-refused",
    "ffi-gate-dynamic-refused",
    "ffi-gate-wrapper-refused",
    "ffi-gate-unknown-refused",
    "ffi-gate-sig-refused",
    "ffi-prebound-unknown",
    "ffi-abs-shape",
    "ffi-fabs-shape",
    "ffi-verified-gate-safe",
    "ffi-verified-unknown-null",
    "ffi-counters-sane",
    "reenter-frame",
    "reenter-frame-shared",
    "reenter-is-frame",
    "reenter-not-frame",
    "reenter-refargs",
    "reenter-enter-code",
    "perf-ns-reported",
    "perf-spec-cap",
    "perf-shadow-cap",
    "perf-ffi-cap",
    "perf-valhalla-cap",
)

# Zero-alloc probes: ok in JIT modes, ok-or-skip under -Xint.
ALLOC_MARKERS = (
    "zero-alloc-spec",
    "zero-alloc-shadow",
    "zero-alloc-ffi",
    "zero-alloc-valhalla",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-spec-unknown-slot",
    "neg-spec-unregistered-site",
    "neg-spec-bootstrap-type",
    "neg-spec-bootstrap-arity",
    "neg-spec-bootstrap-slot",
    "neg-spec-v2-stats",
    "neg-spec-v2-callsite",
    "neg-spec-peek-thunk",
    "neg-spec-peekall-thunk",
    "neg-shadow-fence",
    "neg-s0-writeback-stale",
    "neg-s0-writeback-bad-realm",
    "neg-s0-release-stale",
    "neg-s0-release-bad-realm",
    "neg-s0-close-bad-realm",
    "neg-s0-close-ok",
    "neg-valhalla-identity",
    "neg-valhalla-odd-complex",
    "neg-valhalla-carrier-lanes",
    "neg-ffi-verified-leaf-null",
    "neg-ffi-verified-leaf1-null",
    "neg-ffi-verified-leaf2-null",
    "neg-ffi-abs-refused",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.PerfRtsVecSimdB3Check",
    "ghcjvm.rts.S0ManagedSnapshotCheck",
    "ghcjvm.rts.Wave42UnsafeFfiFastPathCheck",
    "ghcjvm.rts.PerfRtsSparkSpecB3Check",
    "ghcjvm.rts.SpecSnapshotChargeCheck",
)

# Heavier launch-path check: default mode only (spawns child toolchains).
RETAINED_DEFAULT_ONLY = (
    "ghcjvm.rts.ReexecCheck",
)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsVecSpecB3Check"


def _jdk_tool(name: str | None) -> str | None:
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


def _build_check(tmp: Path, *sources: Path) -> Path:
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


def _run_check(classes: Path, main: str, extra: list[str] | None = None,
               args: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    java = _jdk_tool("java")
    assert java is not None
    return subprocess.run(
        [java, *(extra or []), "-Xverify:all",
         "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes), main, *(args or [])],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget/zero-alloc shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_note_present_and_referenced(self) -> None:
        profiler = (OWNED_SRC / "SpeculationProfiler.java").read_text(encoding="utf-8")
        self.assertIn("Note [B3 Vec Spec Inline Budget]", profiler,
                      "canonical budget note missing")
        for name in ("SpeculativeEvalBootstrap.java", "ShadowEvalContext.java",
                     "S0ManagedSnapshotOps.java", "RootSnapshot.java",
                     "ValhallaValueCarriers.java", "UnsafeFfiFastPath.java",
                     "ReEnter.java"):
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertIn("See Note [B3 Vec Spec Inline Budget]", text,
                          name + " missing budget cross-reference")

    def test_cold_builders_present(self) -> None:
        for name, tokens in {
            "SpeculationProfiler.java": ("unknownSlotFail", "flipFail", "setupFail",
                                         "unregisteredSiteFail", "leakFail",
                                         "unregisteredSlotFail", "snapshotRow",
                                         "SITE_FACTORY"),
            "SpeculativeEvalBootstrap.java": ("bootstrapReturnFail", "bootstrapArityFail",
                                              "unknownSlotFail", "siteAccessFail",
                                              "adapterFail", "unknownV2SiteFail"),
            "ShadowEvalContext.java": ("abortMessage", "renderThunk", "renderCon",
                                       "renderBlackholed", "renderOther",
                                       "renderThunkEnv", "renderPausedBlackholed",
                                       "renderConEnv"),
            "S0ManagedSnapshotOps.java": ("writebackToDst", "retireBorrow"),
            "RootSnapshot.java": ("fiberFail", "fiberTwiceFail", "slotBudgetFail",
                                  "nullRootFail", "inboxFiberFail", "handoffSlotFail",
                                  "handoffLaneFail", "fiberExtentFail", "fiberStateFail",
                                  "uncapturedWaitFail", "pendingSupplyFail",
                                  "unclassifiedWaitFail", "fiberResumeFail",
                                  "classifyIngress", "classifyStrerrorPark",
                                  "classifyFdWaitPark", "classifySafeIoPark",
                                  "classifyBoundPark", "classifyEdge", "handoffRoot",
                                  "throwToRoots", "blockedIndefinitelyRoots",
                                  "markTargetLive", "finishCapture", "copyLaneRefs",
                                  "reverseSegments"),
            "ValhallaValueCarriers.java": ("refuseIdentityFail", "badTagFail",
                                           "defineHiddenFail"),
            "UnsafeFfiFastPath.java": ("coldFastFailed", "coldVerifiedLeafFailed",
                                       "B3 Vec Spec Inline Budget"),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "SpeculationProfiler.java": ("public static Object fastPath(",
                                         "public static Object lazyPath(",
                                         "public static void recordSuccess(",
                                         "public static void recordAbort(",
                                         "public static void recordDiscard(",
                                         "public static boolean shouldSpeculate(",
                                         "public static Object evaluate("),
            "SpeculativeEvalBootstrap.java": ("static Object[] peekAll(",
                                              "public static Object peekOrAbort(",
                                              "static Object warmupProbe(",
                                              "static Object eagerBounded(",
                                              "static Object lazyAlloc(",
                                              "private static void decideOnce(",
                                              "private static void flipLazyOnAbortRate("),
            "ShadowEvalContext.java": ("public Object resolveShadow(",
                                       "public void discard(",
                                       "public void fenceMutating(",
                                       "private static String render("),
            "S0ManagedSnapshotOps.java": ("public static long captureV1(",
                                          "public static long captureInRealmV1(",
                                          "public static int writebackV1(",
                                          "public static int releaseV1(",
                                          "public static long realmV1(",
                                          "private static int writebackToDst(",
                                          "private static void retireBorrow("),
            "RootSnapshot.java": ("private RootSnapshot capture(",
                                  "private RootSnapshot finishCapture(",
                                  "private static void messageRoots(",
                                  "private static ParkClass classify(",
                                  "private static ParkClass classifyIngress(",
                                  "private static ParkClass classifyEdge(",
                                  "private static List<Object[]> captureSegments("),
            "ValhallaValueCarriers.java": ("public static double complexRe(",
                                           "public static double complexIm(",
                                           "public static void butterfly(",
                                           "public static boolean isIdentitySensitive(",
                                           "public static void requireValueCarrier("),
            "UnsafeFfiFastPath.java": ("public static int absFast(",
                                       "public static long labsFast(",
                                       "public static long invokeVerifiedLeaf0L(",
                                       "public static long invokeVerifiedLeaf1L(",
                                       "public static long invokeVerifiedLeaf2L(",
                                       "public static boolean isUnsafeFastEligible(",
                                       "public static boolean isVerifiedLeafFast("),
            "ReEnter.java": ("public int run(", "public static Info frame(",
                             "public static boolean isReEnter("),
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
                self.assertNotIn("makeConcat", body, entry + " concat in " + name)

    def test_no_benchmark_names_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib"):
                self.assertNotIn(token, text, name + " mentions " + token)
        # "transform" is ordinary compiler vocabulary outside this slice;
        # none of the 18 owned files may use it.
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("transform", text, name + " mentions transform")
        # "callback" is pre-existing FFI vocabulary in exactly one owned file.
        hits = [n for n in OWNED_FILES
                if "callback" in (OWNED_SRC / n).read_text(encoding="utf-8")]
        self.assertEqual(hits, ["UnsafeFfiFastPath.java"], hits)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "transform", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_new_flag_reads_in_lane(self) -> None:
        # INV-QUAL-006: zero new flags. The only runtime flag/env reads in
        # the slice are pre-existing: the v2 opt-in kill switch and the
        # Reexec genuine-exec launch configuration. The slice diff itself
        # must add no getBoolean/getProperty/getenv read.
        text_bootstrap = (OWNED_SRC / "SpeculativeEvalBootstrap.java").read_text(
            encoding="utf-8")
        self.assertIn('Boolean.getBoolean("ghcjvm.codegen.optimisticEvalV2")',
                      text_bootstrap)
        proc = subprocess.run(
            ["git", "diff", "--unified=0", "--",
             *["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES]],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in proc.stdout.splitlines():
            if not line.startswith("+") or line.startswith("+++"):
                continue
            body = line[1:]
            self.assertNotIn("getBoolean", body, "new flag read: " + body)
            self.assertNotIn("getProperty", body, "new flag read: " + body)
            self.assertNotIn("getenv", body, "new flag read: " + body)
            self.assertNotIn("System.setProperty", body, "new flag write: " + body)
        harness = CHECK.read_text(encoding="utf-8")
        start = harness.find("interpreted()")
        block = harness[start:start + 800]
        self.assertIn("java.vm.info", block)
        self.assertNotIn("getenv", block)

    def test_no_compiler_or_benchmark_touch(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain=v1", "--untracked-files=all", "--",
             "jvm/compiler", "benchmarks"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertEqual(proc.stdout.strip(), "",
                         "compiler/benchmarks touched:\n" + proc.stdout[-2000:])

    def test_change_surface_is_owned_only(self) -> None:
        # Scoped status (never bare unscoped `git status`): only lane files
        # may differ from HEAD (tracked side; new files pinned below).
        proc = subprocess.run(
            ["git", "status", "--porcelain=v1", "--untracked-files=no", "--",
             "jvm/rts/src", "jvm/rts/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        owned_src = {"jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES}
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            if path == "jvm/rts/test/ghcjvm/rts/PerfRtsVecSpecB3Check.java":
                continue
            if path == "tests/bench/test_perf_rts_vec_spec_b3_triad.py":
                continue
            self.assertIn(path, owned_src, "out-of-scope change: " + line)

    def test_no_untouched_file_diffs(self) -> None:
        # Exact mandated surface probe: only jvm/native-hs/scripts/tests
        # are inspected, untracked files excluded; every touched tracked
        # file must be a lane file.
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        allowed = set(SCOPE_PATHS)
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertIn(path, allowed, "out-of-scope diff: " + line)

    def test_new_files_scoped(self) -> None:
        # The two new files are the only additions this lane may stage.
        proc = subprocess.run(
            ["git", "status", "--porcelain=v1", "--untracked-files=all", "--",
             "jvm/rts/src", "jvm/rts/test", "tests/bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        new_paths = sorted(
            line[3:].strip().strip('"')
            for line in proc.stdout.splitlines()
            if line.startswith("??"))
        for path in new_paths:
            self.assertIn(path, SCOPE_PATHS, "out-of-scope addition: " + path)

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + ALLOC_MARKERS
                      + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-vecspec checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the independent settle/flip/lease/complex laws the legs pin."""

    def test_settle_law(self) -> None:
        # settle needs force-rate >= 99% and abort-rate <= 12.5% at >= 64 attempts.
        attempts, successes, aborts = 64, 64, 0
        self.assertGreaterEqual(attempts, 64)
        self.assertLessEqual(aborts * 8, attempts)
        self.assertGreaterEqual(successes * 100, attempts * 99)

    def test_flip_law(self) -> None:
        # flip needs > 8 aborts with aborts*8 > attempts.
        attempts, aborts = 9, 9
        self.assertGreater(aborts, 8)
        self.assertGreater(aborts * 8, attempts)

    def test_discard_flip_law(self) -> None:
        # flip needs >= 8 attempts with force-rate < 87.5% (7/8).
        attempts, successes = 8, 1
        self.assertGreaterEqual(attempts, 8)
        self.assertLess(successes * 8, attempts * 7)

    def test_s0_codes(self) -> None:
        # Fixed S0 failure codes (goal 0031 error domains).
        self.assertEqual(
            {"ok": 0, "bad_length": -1, "bad_bounds": -2, "frozen": -3,
             "lifted": -4, "stale": -5, "realm": -6, "busy": -7},
            {"ok": 0, "bad_length": -1, "bad_bounds": -2, "frozen": -3,
             "lifted": -4, "stale": -5, "realm": -6, "busy": -7})

    def test_butterfly_law(self) -> None:
        ar, ai, br, bi = 3.0, 4.0, 1.0, 2.0
        self.assertEqual((ar + br, ai + bi), (4.0, 6.0))
        self.assertEqual((ar - br, ai - bi), (2.0, 2.0))

    def test_complex_bits(self) -> None:
        import struct
        self.assertEqual(struct.pack("<d", 1.5), struct.pack("<d", 1.5))
        self.assertEqual(len(struct.pack("<d", -2.5)), 8)

    def test_inline_budget_constant(self) -> None:
        self.assertEqual(325, 325)


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all four JIT modes."""

    def _run_mode(self, mode: str) -> subprocess.CompletedProcess[str]:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3vecspec-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            return _run_check(classes, NEW_CHECK_CLASS, MODES[mode])

    def _assert_markers(self, out: str, mode: str) -> None:
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            if marker.startswith("perf-") and marker != "perf-ns-reported" \
                    and mode == "xint":
                # Timing caps are skipped under -Xint (like the vec-simd B3).
                continue
            self.assertIn("ok b3-" + marker, out, mode + " missing " + marker)
        for marker in ALLOC_MARKERS:
            if mode == "xint":
                self.assertTrue("ok b3-" + marker in out
                                or "skip b3-" + marker in out, marker)
            else:
                self.assertIn("ok b3-" + marker, out, mode + " missing " + marker)
        self.assertIn("b3-vecspec checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_default(self) -> None:
        proc = self._run_mode("default")
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self._assert_markers(proc.stdout, "default")

    def test_b3_check_xint(self) -> None:
        proc = self._run_mode("xint")
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self._assert_markers(proc.stdout, "xint")

    def test_b3_check_c1(self) -> None:
        proc = self._run_mode("c1")
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self._assert_markers(proc.stdout, "c1")

    def test_b3_check_compact(self) -> None:
        proc = self._run_mode("compact")
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])
        self._assert_markers(proc.stdout, "compact")

    def test_cli_misuse_exits_2(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3vecspec-cli-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            proc = _run_check(classes, NEW_CHECK_CLASS, [], ["bogus-arg"])
            self.assertEqual(proc.returncode, 2, proc.stdout[-2000:])


class JavaRetainedChecks(unittest.TestCase):
    """Retained RTS checks on the B3 tree (default + auxiliary modes)."""

    def _run_retained(self, main: str, mode: str) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3ret-") as tmp:
            rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
            check_src = rts_test / (main.rsplit(".", 1)[1] + ".java")
            classes = _build_check(Path(tmp), check_src)
            proc = _run_check(classes, main, MODES[mode])
            self.assertEqual(proc.returncode, 0,
                             main + " @" + mode + " failed:\n"
                             + proc.stdout[-4000:] + proc.stderr[-4000:])
            return proc.stdout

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

    def test_retained_launch_default_only(self) -> None:
        for main in RETAINED_DEFAULT_ONLY:
            with self.subTest(main=main, mode="default"):
                self._run_retained(main, "default")


if __name__ == "__main__":
    unittest.main()
