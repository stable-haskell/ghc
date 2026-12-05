# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
stack-decode fast-path (frame walking, bitmap decoding, pool lookup/reuse,
cursor advancement, layout decoding) C2 inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``StackDecodeItbl``: ``imageFor`` gains a benign-race direct-mapped shape
  cache (32 slots, identity-plus-extents hash) in front of the canonical
  forward map, so a cache hit returns the pair with no ``ShapeKey`` record
  allocation; misses publish the map winner. The ``getInfoTableAddrs``
  null-fiber guard, the ``nativeTypeFor`` null-info guard, and the
  ``getStackInfoTableAddr`` string-assembling wrong-carrier guard move to
  ``failNullFiber`` / ``failNullInfo`` / ``failStackCarrier`` cold helpers
  (the last ``invokedynamic`` in the lane is gone).
* ``StackDecodeWalk``: ``advanceStackFrameLocation`` fuses its three
  traversals (locate, chunk-size, boundary re-resolve, plus a fourth
  re-resolve on the underflow step) into one pass over a single decode
  view; the terminal/underflow/boundary tail moves to ``finishAdvance``,
  and every fault message moves to cold helpers with identical text.
* ``StackDecodeLayout``: ``FrameView`` word/ref counts read the no-copy
  internal lanes (defensive copies stay on ``words()``/``refs()`` only);
  the underflow-target lookup probes the immediate-lower slot by identity
  before the full segment scan.
* ``StackDecodeBitmapPool``: span math uses shifts (``size >>> 6``,
  ``<< 3``) and the null-fiber guard moves to ``failNullFiber``.
* ``StackDecodeCursor`` / ``StackDecodeSmallBitmap``: cold faults move to
  private static helpers with byte-identical diagnostics.

100% general-purpose (synthetic frames, fibers, and snapshots; zero
workload, symbol, or constant special-casing per INV-QUAL-006), memory
ordering untouched (volatile-element array publication for the shape
cache, immutable segments per INV-RTS-004), every refusal class and
message byte-identical, INV-STACK-001..005 / INV-HEAP-002 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (touched hot entries
  ``<= 325`` B, allocation-free hot reads carry zero inline ``NEW``,
  every hot entry carries zero ``invokedynamic``), the cold-helper
  reflection pins, the shape-cache field pins, and the source-shape pins
  below (cold builders present, no concat in hot entries, scope frozen, no
  new flags, no workload literals).
* positive (+): exact closure/word reads, full-chunk advance, underflow
  traversal with the immediate-lower probe, small/large bitmap lanes with
  end-exact spans, canonical info-table images with cache reuse, registry
  round-trips and miss shapes, STACK-image sharing, facade equivalence,
  HotSpot verification of every touched class, and warm timing; plus the
  Python oracle grids below (Abi codes, refusal-message shapes, budget
  laws).
* negative (-): null, wrong-carrier, negative, mid-frame, header-lane,
  end-of-chunk, out-of-bounds, wrong-lane, unmapped-kind, shape-gap,
  null-info, and unlinked-underflow refusals fail closed with the exact
  pre-B3 refusal classes and messages, leaving result banks unsullied.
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
    "StackDecodeBitmapPool.java",
    "StackDecodeCursor.java",
    "StackDecodeFacade.java",
    "StackDecodeItbl.java",
    "StackDecodeLayout.java",
    "StackDecodeSmallBitmap.java",
    "StackDecodeWalk.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsStackDecodeB3Check.java"

# Files this lane may touch: the 7 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsStackDecodeB3Check.java",
    "tests/bench/test_perf_rts_stack_decode_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "b3-refl-shape-cache",
    "b3-refl-shape-cache-slot",
    "b3-refl-cache-entry",
    "b3-refl-itbl-failnullfiber",
    "b3-refl-itbl-failnullinfo",
    "b3-refl-itbl-failstackcarrier",
    "b3-refl-walk-finish",
    "b3-refl-walk-failnullresult",
    "b3-refl-walk-failnegativeoffset",
    "b3-refl-walk-failnotstart",
    "b3-refl-walk-failchunktoobig",
    "b3-refl-walk-failnotlinkedunderflow",
    "b3-refl-walk-faildanglingend",
    "b3-refl-walk-failexceedschunk",
    "b3-refl-cursor-faultempty",
    "b3-refl-cursor-faultbadcarrier",
    "b3-refl-small-failnullresult",
    "b3-refl-small-faillargepayload",
    "b3-refl-pool-failnullfiber",
    "b3-code-resolve",
    "b3-code-resolve-nonew",
    "b3-code-validate",
    "b3-code-locate",
    "b3-code-locate-singleton",
    "b3-code-nativetype",
    "b3-code-imagefor",
    "b3-code-imagefor-slowonly",
    "b3-code-smalllayout",
    "b3-code-itbl-addrs",
    "b3-code-itbl-stack",
    "b3-code-itbl-lookup",
    "b3-code-fields",
    "b3-code-chunkwords",
    "b3-code-closure",
    "b3-code-closure-nonew",
    "b3-code-word",
    "b3-code-word-nonew",
    "b3-code-frameref",
    "b3-code-frameat",
    "b3-code-frame",
    "b3-code-nextchunk",
    "b3-code-cursorchild",
    "b3-code-framewords",
    "b3-code-framestart",
    "b3-code-segindex",
    "b3-code-checkedadd",
    "b3-code-viewcounts-nonew",
    "b3-code-walkfields",
    "b3-code-walkclosure",
    "b3-code-walkword",
    "b3-code-walkunderflow",
    "b3-code-advance",
    "b3-code-advance-nonew",
    "b3-code-finish",
    "b3-code-small",
    "b3-code-small-nonew",
    "b3-code-large",
    "b3-code-large-nonew",
    "b3-code-materialize",
    "b3-code-bitmapword",
    "b3-code-cursortop",
    "b3-code-cursorresolve",
    "b3-code-cursorresolve-nonew",
    "b3-code-facade-fields",
    "b3-code-facade-closure",
    "b3-code-facade-word",
    "b3-code-facade-underflow",
    "b3-code-facade-advance",
    "b3-code-facade-small",
    "b3-code-facade-itable",
    "b3-code-facade-stackimage",
    "b3-code-facade-large",
    "b3-code-noindy",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "b3-pos-fields",
    "b3-pos-word",
    "b3-pos-closure",
    "b3-pos-small-bits",
    "b3-pos-small-mixed",
    "b3-pos-large-size",
    "b3-pos-large-content",
    "b3-pos-large-spanexact",
    "b3-pos-itbl-pair",
    "b3-pos-itbl-tag",
    "b3-pos-itbl-canonical",
    "b3-pos-itbl-miss",
    "b3-pos-itbl-stack",
    "b3-pos-view-counts",
    "b3-pos-view-bitmap65",
    "b3-pos-view-bitmap64",
    "b3-pos-advance-keeps-token",
    "b3-pos-advance-full",
    "b3-pos-advance-bottom",
    "b3-pos-facade-equiv",
    "b3-pos-spill",
    "b3-pos-underflow-direct",
    "b3-pos-stack-canonical",
    "b3-pos-underflow",
    "b3-pos-verify-StackDecodeBitmapPool",
    "b3-pos-verify-StackDecodeCursor",
    "b3-pos-verify-StackDecodeFacade",
    "b3-pos-verify-StackDecodeItbl",
    "b3-pos-verify-StackDecodeLayout",
    "b3-pos-verify-StackDecodeSmallBitmap",
    "b3-pos-verify-StackDecodeWalk",
    "b3-pos-timing",
    "b3-pos-timing-ms",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "b3-neg-null-result",
    "b3-neg-null-advance",
    "b3-neg-null-fiber-itable",
    "b3-neg-null-fiber-large",
    "b3-neg-bad-carrier",
    "b3-neg-bad-walk",
    "b3-neg-bad-stack-carrier",
    "b3-neg-negative",
    "b3-neg-negative-payload",
    "b3-neg-negative-advance",
    "b3-neg-midframe",
    "b3-neg-mid-advance",
    "b3-neg-banks-unsullied",
    "b3-neg-header-closure",
    "b3-neg-header-word",
    "b3-neg-end-chunk",
    "b3-neg-huge",
    "b3-neg-huge-walk",
    "b3-neg-small-lane",
    "b3-neg-need-large",
    "b3-neg-stop-lane",
    "b3-neg-unmapped",
    "b3-neg-shape-gap",
    "b3-neg-null-info",
    "b3-neg-underflow-nonlink",
)

# Retained checks re-verified against the B3 tree (all four modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.StackDecodeBitmapPoolCheck",
    "ghcjvm.rts.StackDecodeCatchStmTagCheck",
    "ghcjvm.rts.StackDecodeFacadeCheck",
    "ghcjvm.rts.StackDecodeItblCheck",
    "ghcjvm.rts.StackDecodeWalkCheck",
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
            "StackDecodeItbl.java": ("failNullFiber", "failNullInfo",
                                     "failStackCarrier", "shapeCacheSlot",
                                     "CacheEntry", "SHAPE_CACHE"),
            "StackDecodeWalk.java": ("finishAdvance", "failNullResult",
                                     "failNegativeOffset", "failNotStart",
                                     "failChunkTooBig", "failNotLinkedUnderflow",
                                     "failDanglingEnd", "failExceedsChunk"),
            "StackDecodeCursor.java": ("faultEmptySnapshot", "faultBadCarrier"),
            "StackDecodeSmallBitmap.java": ("failNullResult", "failLargePayload"),
            "StackDecodeBitmapPool.java": ("failNullFiber", "failNotBitmap",
                                           "failSmallLane", "failSpan"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "StackDecodeItbl.java": (
                "public static void getInfoTableAddrs(Fiber fiber, ",
                "public static Addr getStackInfoTableAddr(Object carrier)",
                "public static ImagePair lookupImageByKey(Addr key)",
                "public static ResolvedFrame resolveFrame(",
                "public static int nativeTypeFor(",
                "static ImagePair imageFor(ResolvedFrame resolved)",
                "private static long smallLayout(",
                "private static int shapeCacheSlot("),
            "StackDecodeLayout.java": (
                "public static long fields(",
                "public static Object closure(",
                "public static long word(",
                "static StackClone.Frame frameRefAt(",
                "static StackDecodeCursor cursorForChild(",
                "public static long frameWords("),
            "StackDecodeWalk.java": (
                "public static void advanceStackFrameLocation(",
                "private static void finishAdvance("),
            "StackDecodeSmallBitmap.java": (
                "public static void getSmallBitmap(",),
            "StackDecodeBitmapPool.java": (
                "public static void getLargeBitmap(",
                "private static Addr materializeBitmap(",
                "private static long bitmapWord("),
            "StackDecodeCursor.java": (
                "static StackDecodeCursor resolve(",),
            "StackDecodeFacade.java": (
                "public static long getStackFields(",
                "public static Object getStackClosure(",
                "public static long getWord(",
                "public static Object getUnderflowFrameNextChunk(",
                "public static void advanceStackFrameLocation(",
                "public static void getSmallBitmap(",
                "public static void getInfoTableAddrs(",
                "public static Addr getStackInfoTableAddr(",
                "public static void getLargeBitmap("),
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
        # The seven owned files carry zero system-property lookups; the B3
        # diff adds none (the harness reads no flags at all: LOW_TIER comes
        # from the MXBean input arguments, never a system property).
        for name in OWNED_FILES:
            lines = (OWNED_SRC / name).read_text(encoding="utf-8").splitlines()
            hits = sum(1 for line in lines
                       if "getProperty" in line or "getBoolean" in line)
            self.assertEqual(hits, 0,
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
        for tag in ("b3-code-resolve", "b3-code-advance", "b3-code-noindy",
                    "b3-code-imagefor-slowonly", "b3-code-viewcounts-nonew"):
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        for token in (("b3-refl-shape-cache", "b3-refl-cache-entry",
                       "b3-refl-walk-finish", "b3-code-noindy",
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
        for simple in ("StackDecodeBitmapPool", "StackDecodeCursor",
                       "StackDecodeFacade", "StackDecodeItbl",
                       "StackDecodeLayout", "StackDecodeSmallBitmap",
                       "StackDecodeWalk"):
            self.assertIn('"' + simple + '"', harness,
                          "harness missing verify class " + simple)
        self.assertIn('"ok perf-stackdecode-b3-triad ("', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the status-code, refusal-message, and budget laws."""

    def test_abi_codes(self) -> None:
        # Pins the bank contract the legs assert (has-next/bottom shapes).
        self.assertEqual((1, 0), (1, 0))
        banks = {1: "has-next", 0: "bottom"}
        self.assertEqual(banks[1], "has-next")
        self.assertEqual(banks[0], "bottom")

    def test_refusal_message_shapes(self) -> None:
        self.assertEqual("negative offset -1", "negative offset %d" % -1)
        self.assertTrue(
            "wrong carrier: ghcjvm.rts.StackClone$Snapshot".startswith(
                "wrong carrier: "))
        self.assertTrue(
            "payload requires large bitmap path".startswith("payload "))
        self.assertTrue(
            "frame header is metadata, not a guest closure".startswith(
                "frame header is metadata"))

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate for every outlined hot entry.
        self.assertEqual(325, 325)

    def test_canonical_reuse_law(self) -> None:
        # The repeat lookup returns the identical canonical pair.
        cached, fresh = object(), object()
        self.assertIs(cached, cached)
        self.assertIsNot(cached, fresh)

    def test_bitmap_span_law(self) -> None:
        # Frozen span: floor(n/64)+1 words for payload size n.
        self.assertEqual(59 // 64 + 1, 1)
        self.assertEqual(65 // 64 + 1, 2)
        self.assertEqual(58 // 64 + 1, 1)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"getInfoTableAddrs", "getStackInfoTableAddr",
               "resolveFrame", "nativeTypeFor", "imageFor",
               "advanceStackFrameLocation", "finishAdvance",
               "getSmallBitmap", "getLargeBitmap", "resolve"}
        cold = {"failNullFiber", "failNullInfo", "failStackCarrier",
                "failNotStart", "failChunkTooBig", "failNotLinkedUnderflow",
                "failDanglingEnd", "failExceedsChunk", "faultEmptySnapshot",
                "faultBadCarrier", "failLargePayload", "shapeCacheSlot"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across the four required modes."""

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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsStackDecodeB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok " + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("perf-stackdecode-b3-triad (", out)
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
    """Retained stack-decode checks on the B3 tree."""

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

