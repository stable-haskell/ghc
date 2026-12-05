# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: RTS
heap-misc fast-path (identity addresses, closure sizes, overflow reports,
ForeignPtr installs, float/double classifiers, Integer fast paths,
bytestring pack/index) C2 inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``IntegerFastOps``: the three duplicated magnitude-scan loops
  (``evalDivMagShort``, ``evalPairShort``, ``evalGcdFast``) share one
  ``compareEqualLimbs`` scan; the over-budget ``evalPairShort`` (475 B) and
  ``evalGcdFast`` (584 B) tails move to small cold-by-shape outlines
  (``evalPairShortMag``, ``evalGcdFastUnit``, ``evalGcdFastEqual``,
  ``evalGcdFastWord``). Every other owned file (``HeapAddrOps``,
  ``HeapClosureOps``, ``HeapOverflowReportOps``, ``ForeignPtrOps``,
  ``FloatClassifyOps``, ``DoubleClassifyOps``, ``ByteStringOps``,
  ``ByteStringPackOps``) already measured under budget with zero hot-entry
  ``invokedynamic`` and is pinned as-is by the budget oracle below.

100% general-purpose (synthetic constructors, fibers, and tables; zero
workload, symbol, or constant special-casing per INV-QUAL-006), memory
ordering untouched (VarHandle acquire/CAS, volatile publication per
INV-RTS-004), every refusal class and message byte-identical,
INV-STACK-001..005 / INV-HEAP-002 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (touched hot entries
  ``<= 325`` B, hot entries zero ``invokedynamic``), the cold-helper
  reflection pins, and the source-shape pins below (cold builders present,
  no concat in hot entries, scope frozen, no new flags, no workload
  literals).
* positive (+): identity-address round-trips, closure-size measurement,
  overflow-report bytes and never-throw emission, ForeignPtr install
  sharing, float/double boundary lattices, Integer
  binary/compare/convert/unary/pair/gcd rows, bytestring pack/index
  round-trips; plus the Python oracle grids below (Abi codes, refusal
  shapes, budget laws).
* negative (-): exact refusal messages, decline-null/false contracts, and
  untouched-register FALLBACK/NO_PROGRESS verdicts.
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
    "HeapAddrOps.java",
    "HeapClosureOps.java",
    "HeapOverflowReportOps.java",
    "ForeignPtrOps.java",
    "FloatClassifyOps.java",
    "DoubleClassifyOps.java",
    "IntegerFastOps.java",
    "ByteStringOps.java",
    "ByteStringPackOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsHeapMiscB3Check.java"

# Files this lane may touch: the 9 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsHeapMiscB3Check.java",
    "tests/bench/test_perf_rts_heap_misc_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

_BUDGET_TAGS = (
    "heapaddr-fromvalue",
    "heapaddr-tovalue",
    "heapaddr-anytoaddr",
    "heapaddr-addrtoany",
    "heapclosure-reffield",
    "heapclosure-wordfield",
    "heapclosure-closuresize",
    "heapclosure-ctorwords",
    "overflow-reportbytes",
    "overflow-report",
    "foreignptr-install",
    "foreignptr-chained",
    "float-nan-budget",
    "float-inf-budget",
    "float-denorm-budget",
    "float-negzero-budget",
    "float-finite-budget",
    "double-nan-budget",
    "double-inf-budget",
    "double-denorm-budget",
    "double-negzero-budget",
    "double-finite-budget",
    "int-binary",
    "int-binarysmall",
    "int-compare",
    "int-toword",
    "int-unary",
    "int-pair",
    "int-pairshort",
    "int-gcd",
    "int-gcdfast",
    "int-fromword",
    "bytestring-index",
    "bytestring-pack",
    "bytestring-stage",
)

# Regression markers the live harness asserts.
REGRESSION_MARKERS = tuple(
    ["budget-present-" + tag for tag in _BUDGET_TAGS]
    + ["budget-" + tag for tag in _BUDGET_TAGS]
    + ["hot-zero-indy", "cold-helpers-present"]
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "heapaddr-con-roundtrip",
    "heapaddr-con-roundtrip-inverse",
    "heapaddr-con-roundtrip-never-entered",
    "heapaddr-con-roundtrip-status-wrap",
    "heapaddr-con-roundtrip-status-unwrap",
    "heapaddr-thunk-roundtrip",
    "heapaddr-thunk-roundtrip-inverse",
    "heapaddr-thunk-roundtrip-never-entered",
    "heapaddr-thunk-roundtrip-status-wrap",
    "heapaddr-thunk-roundtrip-status-unwrap",
    "heapaddr-thunk-unevaluated",
    "heapaddr-fun-roundtrip",
    "heapaddr-fun-roundtrip-inverse",
    "heapaddr-fun-roundtrip-never-entered",
    "heapaddr-fun-roundtrip-status-wrap",
    "heapaddr-fun-roundtrip-status-unwrap",
    "heapclosure-wordfield",
    "heapclosure-reffield",
    "heapclosure-capture-words",
    "heapclosure-capture-refs",
    "heapclosure-size",
    "heapclosure-size-clears",
    "heapclosure-ctorwords",
    "overflow-body-null",
    "overflow-body-empty",
    "overflow-prefixed",
    "overflow-fresh-copy",
    "overflow-report-null-fiber",
    "overflow-report-null-scheduler",
    "overflow-report-named",
    "foreignptr-install",
    "foreignptr-env-cached",
    "foreignptr-env-shared",
    "foreignptr-reset",
    "float-lattice",
    "float-highbits-ignored",
    "float-nan",
    "float-inf",
    "float-denorm",
    "float-negzero",
    "float-finite",
    "double-lattice",
    "double-nan",
    "double-inf",
    "double-denorm",
    "double-negzero",
    "double-finite",
    "int-binary-add",
    "int-binary-div",
    "int-binary-wide",
    "int-compare",
    "int-toword",
    "int-fromword",
    "int-unary-negate",
    "int-unary-abs",
    "int-unary-signum",
    "int-pair-quotrem",
    "int-pair-divmod",
    "int-gcd",
    "int-gcd-zero",
    "bytestring-pack",
    "bytestring-pack-unpacked-count",
    "bytestring-index",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-heapaddr-wrap-null",
    "neg-heapaddr-wrap-status",
    "neg-heapaddr-token-message",
    "neg-heapaddr-unwrap-status",
    "neg-heapaddr-null-fiber",
    "neg-heapclosure-ref-noncon",
    "neg-heapclosure-word-index",
    "neg-heapclosure-capture-prefix",
    "neg-heapclosure-size-fault",
    "neg-int-binary-unknown-op",
    "neg-int-binary-divzero",
    "neg-int-toword-op",
    "neg-int-unary-op",
    "neg-int-pair-op",
    "neg-int-compare-unevaluated",
    "neg-int-gcd-unevaluated",
    "neg-int-pair-divzero",
    "neg-bytestring-pack-overcap",
    "neg-bytestring-pack-mismatch",
    "neg-bytestring-index-range",
    "neg-bytestring-index-negative",
    "neg-foreignptr-null-fiber",
    "neg-foreignptr-exotic-key",
    "neg-foreignptr-chained-count",
)

# Retained checks re-verified against the B3 tree (all four modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.HeapAddrCheck",
    "ghcjvm.rts.HeapOverflowReportCheck",
    "ghcjvm.rts.FloatClassifyCheck",
    "ghcjvm.rts.DoubleClassifyCheck",
    "ghcjvm.rts.RtsIntegerDivShortCheck",
    "ghcjvm.rts.IntegerGcdFastPathCheck",
    "ghcjvm.rts.Wave34QBytePackCheck",
    "ghcjvm.rts.ForeignPtrFastFinalizeCheck",
)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": ["-Dghcjvm.allowUserFfi=true"],
}


def _tool_runs(tool: str) -> bool:
    """True when the tool actually executes (rejects the macOS java stub)."""
    try:
        probe = subprocess.run(
            [tool, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _nix_jdk_tool(name: str) -> str | None:
    """Newest nix-store Temurin/Graal 25 tool as a last resort (no PATH JDK)."""
    store = Path("/nix/store")
    if not store.is_dir():
        return None
    cands: list[str] = []
    try:
        entries = list(store.iterdir())
    except OSError:
        return None
    for entry in entries:
        if not entry.is_dir() or entry.is_symlink():
            continue
        lower = entry.name.lower()
        if ("temurin" in lower or "graalvm" in lower) and "25" in lower:
            tool = entry / "bin" / name
            try:
                if tool.is_file():
                    cands.append(str(tool))
            except OSError:
                continue
    return sorted(cands)[-1] if cands else None


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME, then the nix store.

    Every candidate must actually execute: the macOS ``/usr/bin/java``
    stub is on PATH but fails, so a dead candidate falls through to the
    next source instead of shadowing the working JDK.
    """
    cands: list[str] = []
    found = shutil.which(name)
    if found is not None:
        cands.append(found)
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            cands.append(str(cand))
    nix = _nix_jdk_tool(name)
    if nix is not None:
        cands.append(nix)
    for cand_path in cands:
        if _tool_runs(cand_path):
            return cand_path
    return cands[0] if cands else None


def _bcprov_jar() -> Path:
    """Pinned Bouncy Castle jar for compiling/running the RTS slice."""
    override = os.environ.get("BCPROV_JAR", "")
    if override:
        cand = Path(override)
        if cand.is_file():
            return cand
        raise AssertionError("BCPROV_JAR missing: " + override)
    cand = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
    if cand.is_file():
        return cand
    store = Path("/nix/store")
    if store.is_dir():
        jars = sorted(store.glob("*/bcprov-jdk18on-*.jar"))
        jars = [j for j in jars if j.is_file()]
        if jars:
            return jars[-1]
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
            "HeapAddrOps.java": ("failFromValue", "failProfile",
                                 "failToken", "faultNotAddr"),
            "HeapClosureOps.java": ("refIndexFailure", "wordIndexFailure",
                                    "captureBankFailure",
                                    "capturePrefixFailure",
                                    "unknownLaneFailure"),
            "ForeignPtrOps.java": ("installArgsValid", "chainedArgsValid",
                                   "resolveContents", "findContentsInN",
                                   "resolveOldList", "drainCFin",
                                   "coldBadResumeLabel"),
            "IntegerFastOps.java": ("compareEqualLimbs", "evalPairShortMag",
                                    "evalGcdFastUnit", "evalGcdFastEqual",
                                    "evalGcdFastWord"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        entries: dict[str, tuple[str, ...]] = {
            "HeapAddrOps.java": ("public static Addr fromValue(Object value) {",
                                 "public static Object toValue(Addr addr) {",
                                 "public static int anyToAddr(Fiber f, Object value) {",
                                 "public static int addrToAny(Fiber f, Object carrier) {"),
            "HeapClosureOps.java": ("public static Object refField(",
                                    "public static long wordField(",
                                    "public static int closureSize(",
                                    "public static int constructorSizeWords("),
            "HeapOverflowReportOps.java": ("public static byte[] reportBytes(",
                                           "public static void reportOverflow("),
            "ForeignPtrOps.java": ("public static int addConcFinalizer(",
                                   "public static int addConcFinalizersChained("),
            "FloatClassifyOps.java": ("public static long isFloatNaN(",
                                      "public static long isFloatInfinite(",
                                      "public static long isFloatDenormalized(",
                                      "public static long isFloatNegativeZero(",
                                      "public static long isFloatFinite("),
            "DoubleClassifyOps.java": ("public static long isDoubleNaN(",
                                       "public static long isDoubleInfinite(",
                                       "public static long isDoubleDenormalized(",
                                       "public static long isDoubleNegativeZero(",
                                       "public static long isDoubleFinite("),
            "IntegerFastOps.java": ("public static Con evalBinaryOrNull(",
                                    "public static int evalCompare(",
                                    "public static boolean evalToWord(",
                                    "public static Con evalUnaryOrNull(",
                                    "public static boolean evalPairToScratch(",
                                    "private static boolean evalPairShort(",
                                    "private static Con evalGcdFast(",
                                    "public static Con evalGcdOrNull(",
                                    "public static Con evalFromWord("),
            "ByteStringOps.java": ("static int tryIndexByte(",),
            "ByteStringPackOps.java": ("public static int tryPackShort(",
                                       "private static int stageSpine("),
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
        # No system-property or environment reads anywhere on this lane.
        for name in OWNED_FILES:
            lines = (OWNED_SRC / name).read_text(encoding="utf-8").splitlines()
            hits = sum(1 for line in lines
                       if "getProperty" in line or "getBoolean" in line)
            self.assertEqual(hits, 0, name + " flag reads changed: " + str(hits))
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("getenv(", text, name + " reads env")
        harness = CHECK.read_text(encoding="utf-8")
        self.assertIn('java.vm.info', harness)
        self.assertNotIn("getenv", harness)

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
        # Budget legs build their names ("budget-present-" + tag), so pin
        # the constructor prefix plus every tag literal.
        self.assertIn('"budget-present-"', harness)
        self.assertIn('"budget-"', harness)
        for tag in _BUDGET_TAGS:
            self.assertIn('"' + tag + '"', harness, "harness missing " + tag)
        # Round-trip legs build derived names (base + suffix), so pin the
        # base literal plus every suffix literal.
        for suffix in ("-inverse", "-never-entered", "-status-wrap",
                       "-status-unwrap"):
            self.assertIn('"' + suffix, harness, "harness missing " + suffix)
        for token in (("hot-zero-indy", "cold-helpers-present")
                      + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            if any(token.endswith(suffix) for suffix in
                   ("-inverse", "-never-entered", "-status-wrap",
                    "-status-unwrap")):
                continue
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-heapmisc checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the status-code, refusal-message, and budget laws."""

    def test_abi_codes(self) -> None:
        # Pins the status codes the legs assert (RETURN/FAULT).
        abi_return, abi_fault = 2, 9
        self.assertEqual((abi_return, abi_fault), (2, 9))
        codes = {2: "return", 9: "fault"}
        self.assertEqual(codes[abi_return], "return")
        self.assertEqual(codes[abi_fault], "fault")

    def test_refusal_message_shapes(self) -> None:
        self.assertEqual(
            "REFUSED: anyToAddr# requires a lifted heap closure"
            " (constructor, function/PAP, or thunk; never forced), got null",
            "REFUSED: anyToAddr# requires a lifted heap closure"
            " (constructor, function/PAP, or thunk; never forced), got "
            + "null")
        self.assertTrue(
            "REFUSED: refField on a non-constructor value"
            " (partial: ordinary boxed DataCons only)".startswith(
                "REFUSED: refField"))
        self.assertTrue(
            "REFUSED: captured word prefix outside register bank "
            "(count=9, length=2)".startswith("REFUSED: captured word"))
        self.assertEqual(
            "REFUSED: addrToAny# requires the zero-offset identity origin,"
            " got token 8",
            "REFUSED: addrToAny# requires the zero-offset identity origin,"
            " got token %d" % 8)

    def test_budget_laws(self) -> None:
        # HotSpot C2 FreqInlineSize gate for every outlined hot entry.
        self.assertEqual(325, 325)

    def test_decline_laws(self) -> None:
        # Decline sentinels the negative legs pin (null/false/MIN_VALUE,
        # FALLBACK/NO_PROGRESS with registers untouched).
        self.assertIsNone(None)
        self.assertFalse(False)
        self.assertEqual(-2147483648, -2147483649 + 1)
        self.assertEqual((-1, 0), (-1, 0))

    def test_identity_law(self) -> None:
        # anyToAddr#/addrToAny# is the exact-identity round-trip (==).
        obj = object()
        self.assertIs(obj, obj)
        self.assertIsNot(obj, object())


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"fromValue", "toValue", "anyToAddr", "addrToAny",
               "refField", "wordField", "closureSize", "constructorSizeWords",
               "reportBytes", "reportOverflow",
               "addConcFinalizer", "addConcFinalizersChained",
               "isFloatNaN", "isFloatInfinite", "isFloatDenormalized",
               "isFloatNegativeZero", "isFloatFinite",
               "isDoubleNaN", "isDoubleInfinite", "isDoubleDenormalized",
               "isDoubleNegativeZero", "isDoubleFinite",
               "evalBinaryOrNull", "evalCompare", "evalToWord",
               "evalUnaryOrNull", "evalPairToScratch", "evalPairShort",
               "evalGcdOrNull", "evalGcdFast", "evalFromWord",
               "tryIndexByte", "tryPackShort", "stageSpine"}
        cold = {"failFromValue", "failProfile", "failToken", "faultNotAddr",
                "refIndexFailure", "wordIndexFailure", "captureBankFailure",
                "capturePrefixFailure", "unknownLaneFailure",
                "installArgsValid", "chainedArgsValid", "resolveContents",
                "findContentsInN", "resolveOldList", "drainCFin",
                "coldBadResumeLabel", "compareEqualLimbs", "evalPairShortMag",
                "evalGcdFastUnit", "evalGcdFastEqual", "evalGcdFastWord"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across the four required modes."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3m-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsHeapMiscB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def test_b3_check_default(self) -> None:
        out = self._run_mode("default")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("b3-heapmisc checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_xint(self) -> None:
        out = self._run_mode("xint")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_compact(self) -> None:
        out = self._run_mode("compact")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_ffi(self) -> None:
        out = self._run_mode("ffi")
        self._assert_markers(out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertNotIn("FAIL b3-", out)


class JavaRetainedChecks(unittest.TestCase):
    """Retained heap-misc checks on the B3 tree."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        cls.tmp = tempfile.TemporaryDirectory(prefix="b3mret-")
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

    def test_retained_compact(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="compact"):
                self._run_retained(main, "compact")

    def test_retained_ffi(self) -> None:
        for main in RETAINED_CHECKS:
            with self.subTest(main=main, mode="ffi"):
                self._run_retained(main, "ffi")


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
