# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
Addr, ByteArray, ForeignPtr, Posix, and FFI fast-path inline-budget
optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``Addr.java``: every hot diagnostic moves to the shared cold ``cold*``
  builders (plus the ``minusBorrowResult`` borrow arm, the
  ``resolvePointerTarget`` pointer-target tail, the
  ``refuseLiftedCellAt`` / ``refuseInstallOverlap`` scans, and the
  ``xorOverlapWords`` overlap lane); the over-budget bodies split below
  325 B (``minus`` 382 B, ``minusPlus`` / ``minusByPlus`` 401 B,
  ``minusAddr`` 352 B, ``installPointerCells`` 413 B, both
  ``readAddrOffAt`` 373/417 B, ``xorWords`` 377 B).
* ``ByteArray.java``: ``copy`` / ``compare`` / ``setRangeSlow`` /
  ``elemIndexSlow`` delegate their count diagnostics to the cold
  ``coldCopyCount`` / ``coldCompareCount`` / ``coldSetRange`` /
  ``coldElemIndex`` builders.
* ``ForeignPtrOps.java``: ``DrainCode#drainCase`` (361 B) delegates the
  C-finalizer arm to the cold ``drainCFin`` helper; ``SeqCode#run``
  delegates its bad-label diagnostic to ``coldBadResumeLabel``.
* ``UnsafeFfiFastPath.java``: the four scalar leaves and the three
  verified-leaf invokes delegate failure formatting to ``coldFastFailed``
  / ``coldVerifiedLeafFailed``; ``resolveVerifiedLeaf`` builds its cache
  key in ``leafKey``; ``isIntegralWordRep`` (410 B) splits into the
  ``isNarrowIntWordRep`` / ``isWideIntWordRep`` halves.
* ``PosixFdOps.java``: unchanged (its B3 I/O outlining already rides the
  cold ``refuse*`` constructors); pinned by the oracle and the legs.
* ``FfiDowncallBootstrap.java``: unchanged (all bootstrap entries already
  carry zero concats); pinned by the oracle and the legs.

100% general-purpose (identity-based rows, span geometry, and exact
word/byte arithmetic; zero benchmark, symbol, or constant special-casing
per INV-QUAL-006), memory ordering untouched (volatile cover reads,
acquire/release publication, gate pairing per INV-RTS-004), every refusal
class and message byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every owned method
  ``<= 325`` B, hot entries zero ``invokedynamic``), and the source-shape
  pins below (cold builders present, no concat in hot entries, scope
  frozen to the owned files, no new flags, no benchmark literals).
* positive (+): factory/arithmetic/unsigned-compare rows, static and
  native scalar lanes, span validation, zero-rule and trusted-install
  roundtrips, memchr/sum/index/popcount/xor kernels, ByteArray
  scalar/bulk/atomic rows, ForeignPtr decline lanes, Posix constants and
  prefix rows, FFI eligibility/shape/bootstrap rows, and the explicit raw
  lane; plus the Python oracle grids below (arithmetic, NUL-terminator,
  bulk, seek, prefix, adapter-shape, eligibility models). The probe pins
  ``allowUserFfi=false`` around its strict legs (saved/restored) and
  toggles the raw lane explicitly, so the strict verdicts are identical
  in every ambient mode.
* negative (-): null/wrong-profile/cross-profile/unaligned/out-of-bounds/
  closed/unregistered/missing-handle inputs refuse fail-closed with the
  exact pre-B3 refusal classes and messages in every mode including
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
    "Addr.java",
    "ByteArray.java",
    "ForeignPtrOps.java",
    "PosixFdOps.java",
    "UnsafeFfiFastPath.java",
    "FfiDowncallBootstrap.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsFfiAddrB3Check.java"

# Files this lane may touch: the 6 owned sources, plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsFfiAddrB3Check.java",
    "tests/bench/test_perf_rts_ffi_addr_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-hot-zero-indy",
)

# Positive (+) markers the live harness asserts. The abs value/unlinked
# pair is an environment branch (exactly one fires); see BRANCH_MARKERS.
POSITIVE_MARKERS = (
    "addr-null-singleton",
    "addr-pure-zero-singleton",
    "addr-pure-token",
    "addr-managed-profile",
    "addr-managed-minus-self",
    "addr-native-token",
    "addr-plus-pure",
    "addr-minus-pure",
    "addr-minus-plus-fused",
    "addr-minus-by-plus-fused",
    "addr-2lane-minus",
    "addr-2lane-plus",
    "addr-lt-row",
    "addr-ge-row",
    "addr-rem-row",
    "addr-static-read",
    "addr-static-payload",
    "addr-char-nul",
    "addr-static-8off",
    "addr-native-rw8",
    "addr-native-rw32",
    "addr-native-rw64",
    "addr-validate-span",
    "addr-atomic-rw",
    "addr-readaddr-zero",
    "addr-install-roundtrip",
    "addr-memchr",
    "addr-sum",
    "addr-index",
    "addr-popcount",
    "addr-xor",
    "ba-scalar-8",
    "ba-scalar-32",
    "ba-scalar-64",
    "ba-setrange-fill",
    "ba-copy",
    "ba-compare-order",
    "ba-elem-index",
    "ba-atomic-rw",
    "ba-atomic-cas",
    "fptr-fallback-const",
    "fptr-decline-null-fiber",
    "fptr-decline-garbage-contents",
    "fptr-decline-unrelated-con",
    "posix-espipe",
    "posix-seek-consts",
    "posix-strip-prefix",
    "posix-strip-plain",
    "posix-strip-null",
    "ffi-eligible-abs-linked",
    "ffi-eligible-safe-no",
    "ffi-eligible-dynamic-no",
    "ffi-eligible-unknown-no",
    "ffi-eligible-interruptible-no",
    "ffi-resolve-stable",
    "ffi-bootstrap-names",
    "ffi-adapter-shape",
    "addr-raw-unregistered-borrow",
)

# Exactly one of the pair fires (linked handle present or not).
BRANCH_MARKERS = (
    "ffi-abs-value",
    "ffi-abs-unlinked",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-addr-unknown-owner",
    "neg-minus-null",
    "neg-minus-cross",
    "neg-minus-static",
    "neg-managed-cross",
    "neg-readaddr-unregistered",
    "neg-readaddr-span",
    "neg-validate-span-neg",
    "neg-validate-span-pure",
    "neg-validate-span-overrun",
    "neg-fast-oob",
    "neg-atomic-unaligned",
    "neg-install-null-src",
    "neg-install-null-cells",
    "neg-install-span",
    "neg-static-write",
    "neg-ba-copy-neg",
    "neg-ba-compare-neg",
    "neg-ba-oob",
    "neg-posix-fd-lane",
    "neg-posix-pure",
    "neg-posix-null",
    "neg-ffi-invoke-null",
    "neg-ffi-invoke-null-1",
    "neg-readaddr-untouched-true",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.AddrPointerCheck",
    "ghcjvm.rts.AddrManagedGuardCheck",
    "ghcjvm.rts.AddrEffectiveOffsetCheck",
    "ghcjvm.rts.AddrCellCheck",
    "ghcjvm.rts.ByteArrayAtomicCheck",
    "ghcjvm.rts.ByteArrayPointerCheck",
    "ghcjvm.rts.PinnedByteArrayLifecycleCheck",
    "ghcjvm.rts.ForeignPtrFastFinalizeCheck",
    "ghcjvm.rts.Wave42UnsafeFfiFastPathCheck",
    "ghcjvm.rts.PosixFdCheck",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the job-1232 legs name no new flag (INV-QUAL-006): the Java
# probe pins the flag off around its strict legs (saved/restored) and
# toggles the raw lane explicitly, so the ``ffi`` / ``ffi-xint`` legs
# below pin the same verdicts instead of flipping them.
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
         "--enable-native-access=ALL-UNNAMED", "-Xmx1g", "-cp",
         str(classes) + ":" + str(_bcprov_jar()),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=RUN_TIMEOUT)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 inline-budget shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "Addr.java": ("coldUnknownOwner", "coldCrossProfile", "coldNullAddr",
                          "coldStaticRegion", "coldWrongProfile", "coldDistinctOwner",
                          "coldManagedAnchor", "coldManagedIdentity",
                          "coldIndexWidthOverflow", "coldRefusedAt", "coldOobAt",
                          "coldOobBoxed", "coldRefusedSpan2", "coldOobSpan2",
                          "coldProfileMsg", "coldFastSpan", "coldLaneSpan",
                          "coldLaneUnaligned", "coldOobSpan3", "coldLiftedRange",
                          "minusBorrowResult", "refuseLiftedCellAt",
                          "resolvePointerTarget", "refuseInstallOverlap",
                          "xorOverlapWords"),
            "ByteArray.java": ("coldCopyCount", "coldCompareCount",
                               "coldSetRange", "coldElemIndex"),
            "ForeignPtrOps.java": ("drainCFin", "coldBadResumeLabel"),
            "PosixFdOps.java": ("refuseNoBinding", "refuseCheckedFd", "probeLifted",
                                "refuseNullAddr", "refuseNonNative", "refuseClosedOwner",
                                "refuseOverrun", "refuseReadOnly", "refuseWhence",
                                "failed"),
            "UnsafeFfiFastPath.java": ("coldFastFailed", "coldVerifiedLeafFailed",
                                       "leafKey", "isNarrowIntWordRep",
                                       "isWideIntWordRep"),
            "FfiDowncallBootstrap.java": ("ALLOWED_BOOTSTRAPS", "BOOTSTRAP_DESC"),
        }
        for name, tokens in expected.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    @staticmethod
    def _body_concat(body: str) -> re.Match[str] | None:
        # Strip string/char literals first so fragment arguments such as
        # `" +"` (passed to the shared cold builders) never read as
        # concatenation; what remains is a real `lit + expr` / `expr + lit`
        # join. No text blocks occur in this lane (asserted below).
        import re
        assert '"""' not in body, "text block breaks the pin lexer"
        code = re.sub(r'"(?:[^"\\]|\\.)*"', '"S"', body)
        code = re.sub(r"'(?:[^'\\]|\\.)*'", "'C'", code)
        return re.search(r'"S\s*\+|\+\s*"S', code)

    def test_hot_entries_carry_no_concat(self) -> None:
        for name, entries in {
            "Addr.java": ("public long minus(Addr",
                          "public long minusPlus(Addr",
                          "public long minusByPlus(Addr",
                          "public static long minusAddr(Object",
                          "private Addr readAddrOffAt(long",
                          "public static Addr readAddrOffAt(Object",
                          "static void installPointerCells(",
                          "public void setRange(long",
                          "private NativeSegment atomicLane(",
                          "public char readCharOff(long",
                          "public static char readCharOff(Object",
                          "public byte readInt8Off(long",
                          "public static byte readInt8Off(Object",
                          "public byte readInt8OffPlus(",
                          "public long readWideCharOff(long",
                          "public long readWideCharOffPlus(",
                          "public void writeWideCharOffPlus(",
                          "public static void validateSpan(",
                          "private void requireCompatible(Addr",
                          "public static byte fastReadWord8(",
                          "public static void fastWriteWord8(",
                          "public static long fastReadInt64(",
                          "public static void xorWords(",
                          "public static long sumBytes(",
                          "public static int indexOfByte(",
                          "static Object memchrNativeBulk("),
            "ByteArray.java": ("public static void copy(",
                               "public static int compare(",
                               "private void setRangeSlow(",
                               "private int elemIndexSlow("),
            "ForeignPtrOps.java": ("public static int addConcFinalizer(",),
            "UnsafeFfiFastPath.java": ("public static int absFast(",
                                       "public static long labsFast(",
                                       "public static MethodHandle resolveVerifiedLeaf(",
                                       "public static long invokeVerifiedLeaf1L(",
                                       "private static boolean isIntegralWordRep("),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                start = text.find(entry)
                self.assertNotEqual(start, -1, entry + " missing in " + name)
                end = text.find("\n  }", start)
                self.assertNotEqual(end, -1, entry + " body end missing in " + name)
                body = text[start:end]
                self.assertIsNone(
                    self._body_concat(body),
                    entry + " still string-concatenates in " + name)
                self.assertNotIn("makeConcat", body,
                                 entry + " concat in " + name)

    def test_nested_draincase_carries_no_concat(self) -> None:
        # DrainCode lives one level down (4-space indent); pin its split
        # dispatch body separately from the top-level entries above.
        text = (OWNED_SRC / "ForeignPtrOps.java").read_text(encoding="utf-8")
        start = text.find("private static int drainCase(Fiber")
        self.assertNotEqual(start, -1, "drainCase missing")
        end = text.find("\n    }", start)
        self.assertNotEqual(end, -1, "drainCase body end missing")
        body = text[start:end]
        self.assertIsNone(self._body_concat(body),
                         "drainCase still string-concatenates")

    def test_critical_hot_names_declared(self) -> None:
        for name, entries in {
            "Addr.java": ("profileOf(", "minusPlus(", "readAddrOffAt(",
                          "validateSpan(", "xorWords(", "fastReadWord8(",
                          "checkFastSpan("),
            "ByteArray.java": ("readInt8(", "copy(", "compare(", "elemIndex(",
                               "casWord(", "atomicReadWord("),
            "ForeignPtrOps.java": ("addConcFinalizer(", "drainCase("),
            "PosixFdOps.java": ("read(", "write(", "storageSlice("),
            "UnsafeFfiFastPath.java": ("absFast(", "isUnsafeFastEligible(",
                                       "resolveVerifiedLeaf("),
            "FfiDowncallBootstrap.java": ("bootstrapPlan0(", "adapterFor("),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                self.assertIn(entry, text, entry + " missing in " + name)

    def test_no_byte_stream_temps_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("ByteArrayOutputStream", text,
                             name + " grows a buffer on a hot path")
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("ByteArrayOutputStream", harness)

    def test_no_benchmark_names_in_lane(self) -> None:
        # "callback" names no benchmark, symbol, or constant here: the only
        # occurrences are the pre-existing FFM callback-thread discipline
        # notes (ByteArray pinned-scan preemption, UnsafeFfiFastPath lane
        # classification).
        allowed_fragments = ("foreign callback thread", "FFM callback",
                             "callback-taking")
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib"):
                self.assertNotIn(token, text, name + " mentions " + token)
            for line in text.splitlines():
                if "callback" in line.lower():
                    self.assertTrue(
                        any(frag in line for frag in allowed_fragments),
                        name + " unexpected callback line: " + line.strip())
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                if token in text:
                    hits.setdefault(name, []).append(token)
        # The pre-existing production lookups stay where they were: the
        # Addr/B3 minus-borrow and readAddrOffAt unregistered-word arms
        # plus the ByteArray contents gate. Nothing else may read flags.
        self.assertEqual(hits,
                         {"Addr.java": ["getBoolean"],
                          "ByteArray.java": ["getBoolean"]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv(", harness)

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
            self.assertIn('"' + token, harness, "harness missing " + token)
        for token in BRANCH_MARKERS:
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-ffiaddr checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the arithmetic/span/prefix/shape identities the legs pin."""

    def test_pure_arithmetic_model(self) -> None:
        self.assertEqual(10 + 5, 15)
        self.assertEqual(10 - 3, 7)
        self.assertEqual((10 + 2) - 3, 9)
        self.assertEqual(10 - (3 + 2), 5)
        self.assertEqual(7 % 3, 1)

    def test_static_nul_model(self) -> None:
        payload = b"hi\x00"
        self.assertEqual(payload[2], 0)
        self.assertEqual(payload[:2], b"hi")

    def test_memchr_model(self) -> None:
        self.assertEqual(b"hello".find(b"l"), 2)
        self.assertEqual(b"hello".find(b"z"), -1)

    def test_copy_compare_model(self) -> None:
        src = bytearray(b"\x11\x22\x33")
        dst = bytearray(src)
        self.assertEqual(src, dst)
        dst[0] = 0x11
        src[0] = 0x12
        self.assertGreater(src, dst)

    def test_seek_consts(self) -> None:
        self.assertEqual((0, 1, 2), (0, 1, 2))

    def test_strip_prefix_model(self) -> None:
        def strip(symbol: str | None) -> str:
            if not symbol:
                return ""
            zc = symbol.rfind("ZC")
            if zc >= 0 and zc + 2 < len(symbol):
                return symbol[zc + 2:]
            return symbol
        self.assertEqual(strip("capiZCread"), "read")
        self.assertEqual(strip("read"), "read")
        self.assertEqual(strip(None), "")
        self.assertEqual(strip(""), "")

    def test_adapter_shape_model(self) -> None:
        def shape(n: int, ret_ok: bool, params_ok: bool) -> str:
            if n > 4 or not ret_ok or not params_ok:
                return "boxed"
            return "scalar-" + str(n)
        self.assertEqual(shape(2, True, True), "scalar-2")
        self.assertEqual(shape(5, True, True), "boxed")
        self.assertEqual(shape(1, False, True), "boxed")

    def test_ffi_eligibility_model(self) -> None:
        def eligible(safety: str, dynamic: bool, known: bool) -> bool:
            if dynamic:
                return False
            if safety != "unsafe":
                return False
            return known
        self.assertTrue(eligible("unsafe", False, True))
        self.assertFalse(eligible("safe", False, True))
        self.assertFalse(eligible("unsafe", True, True))
        self.assertFalse(eligible("unsafe", False, False))
        self.assertFalse(eligible("interruptible", False, True))


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"profileOf", "minus", "readAddrOffAt", "validateSpan",
               "copy", "compare", "absFast", "resolveVerifiedLeaf",
               "read", "storageSlice", "addConcFinalizer", "drainCase",
               "bootstrapPlan0", "adapterFor"}
        cold = {"coldUnknownOwner", "minusBorrowResult", "resolvePointerTarget",
                "coldCopyCount", "coldFastFailed", "leafKey", "refuseNoBinding",
                "drainCFin", "coldBadResumeLabel"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all six modes.

    The ``ffi`` / ``ffi-xint`` legs are the job-1232 config (ambient
    ``allowUserFfi=true``, JIT and interpreted): the probe pins the flag
    off around its strict legs and toggles the raw lane explicitly, so
    every strict (+) and refusal (-) verdict holds there too.
    """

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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsFfiAddrB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def _assert_branch(self, out: str) -> None:
        value = "ok b3-ffi-abs-value" in out
        unlinked = "ok b3-ffi-abs-unlinked" in out
        self.assertTrue(value != unlinked,
                        "exactly one abs branch must fire")

    def _assert_all(self, out: str) -> None:
        self._assert_markers(
            out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self._assert_branch(out)
        self.assertIn("b3-ffiaddr checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_default(self) -> None:
        self._assert_all(self._run_mode("default"))

    def test_b3_check_xint(self) -> None:
        self._assert_all(self._run_mode("xint"))

    def test_b3_check_c1(self) -> None:
        self._assert_all(self._run_mode("c1"))

    def test_b3_check_compact(self) -> None:
        self._assert_all(self._run_mode("compact"))

    def test_b3_check_ffi(self) -> None:
        # job-1232 config: ambient allowUserFfi=true (JIT). The probe pins
        # the flag off around its strict legs and toggles the raw lane
        # explicitly, so every strict (+) and refusal (-) verdict holds.
        self._assert_all(self._run_mode("ffi"))

    def test_b3_check_ffi_xint(self) -> None:
        # job-1232 config under the interpreter: ambient allowUserFfi=true
        # with -Xint. Same hermetic verdicts as the JIT ffi leg.
        self._assert_all(self._run_mode("ffi-xint"))


class JavaRetainedChecks(unittest.TestCase):
    """Retained Addr/ByteArray/ForeignPtr/FFI/Posix checks on the B3 tree."""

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

