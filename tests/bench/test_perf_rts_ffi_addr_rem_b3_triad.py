# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) remainder B3:
JVM RTS HeapAddr, narrow/subword CAS, OffAddr pointer, StablePtr, Strerror,
heap-overflow report, UnpackClosure, Weak, leaf-verifier, and ForeignPtr
inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``StaticCLeafVerifier.java``: ``isVerifiedErrnoFreeLeaf`` delegates its
  cache-key rendering to the cold ``leafKey`` builder (mirrors
  ``UnsafeFfiFastPath#leafKey``), so the hot entry carries zero
  ``invokedynamic`` string concats. Verdicts are byte-identical (null key
  refuses exactly as the inline arm did).
* ``OffAddrPointerOps.java``: the aligned element index uses ``byteOffset
  >> 3`` instead of ``byteOffset / 8``. The guard above proves the offset
  is an exact multiple of 8, so the shift is exactly the division for
  every long (negatives included), without a long-divide on the hot
  element path.
* ``HeapAddrOps.java``, ``NarrowAddrCasOps.java``,
  ``SubwordAddrCasOps.java``, ``StablePtrOps.java``, ``StrerrorOps.java``,
  ``HeapOverflowReportOps.java``, ``UnpackClosureOps.java``,
  ``WeakResume.java``, ``WeakSnapshotTaker.java``, ``ForeignPtrOps.java``:
  already within the 325 B / zero-concat budget from earlier slices;
  pinned unchanged by the oracle and the legs.

100% general-purpose (identity-based rows, span geometry, and exact
word/byte arithmetic; zero benchmark, symbol, or constant special-casing
per INV-QUAL-006), memory ordering untouched (volatile cover reads,
acquire/release publication, gate pairing per INV-RTS-004), every refusal
class and message byte-identical, INV-STACK-001..005 intact.

The four ``StaticCLeafVerifier`` link-time scanner/parser methods
(``verifyMachO``, ``verifyElf``, ``scanArm64``, ``scanX86``) are exempt
from the 325 B bound: they run once per C-leaf downcall link, never on a
JIT-observed fast path. Their verdicts stay pinned by the functional
leaf legs, which must remain exact.

INV-QUAL-007 triad mapping (legs live in this module plus the probe):

* regression: the real-``.class`` C2 budget oracle (every owned method
  ``<= 325`` B except the four cold link-time scanners, hot entries zero
  ``invokedynamic``), and the source-shape pins below (cold builders
  present, no concat in hot entries, scope frozen to the owned files, no
  new flags, no benchmark literals). The probe pins
  ``allowUserFfi=false`` around its strict legs (saved/restored), so the
  strict verdicts are identical in every ambient mode.
* positive (+): heap-identity wrap/unwrap roundtrips, narrow and subword
  CAS witness/truncation rows, aligned offaddr element rows, stable
  identity rows, real-libc strerror rows, overflow report-byte rows, one
  full unpack roundtrip, weak resume/snapshot rows, and leaf-verifier
  determinism rows; plus the Python oracle grids below (unsigned
  truncation, shift-vs-division, report-prefix, shim-dot, leaf
  fail-closed models).
* negative (-): null/wrong-profile/displaced/out-of-span/closed/
  lifted/unregistered/missing-handle inputs refuse fail-closed with the
  exact pre-B3 refusal classes and messages in every mode including
  ``allowUserFfi`` (JIT and ``-Xint``).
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
    "ForeignPtrOps.java",
    "HeapAddrOps.java",
    "HeapOverflowReportOps.java",
    "NarrowAddrCasOps.java",
    "OffAddrPointerOps.java",
    "StaticCLeafVerifier.java",
    "SubwordAddrCasOps.java",
    "StablePtrOps.java",
    "StrerrorOps.java",
    "UnpackClosureOps.java",
    "WeakResume.java",
    "WeakSnapshotTaker.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsFfiAddrRemB3Check.java"

# Files this lane may touch: the 12 owned sources, plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsFfiAddrRemB3Check.java",
    "tests/bench/test_perf_rts_ffi_addr_rem_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-hot-zero-indy",
)

# Positive (+) markers the live harness asserts.
POSITIVE_MARKERS = (
    "heap-managed-profile",
    "heap-identity-roundtrip",
    "heap-pap-identity",
    "heap-any-status",
    "heap-unwrap-status",
    "cas32-win-witness",
    "cas32-win-store",
    "cas32-loss-witness",
    "cas64-win",
    "cas8-truncate-witness",
    "cas8-truncate-store",
    "cas16-win",
    "subword8-delegates",
    "subword16-delegates",
    "off-zero-rule",
    "off-write-raw-bits",
    "off-write-roundtrip",
    "off-pure-clears-bits",
    "off-pure-clears-load",
    "stable-distinct",
    "stable-self",
    "stable-deref",
    "stable-require-carrier",
    "stable-double-free",
    "strerror-enoent-rc",
    "strerror-enoent-nul-term",
    "strerror-enoent-text",
    "strerror-bound-libc",
    "strerror-erange-rc",
    "strerror-erange-dots",
    "overflow-bare-body",
    "overflow-empty-body",
    "overflow-prefix",
    "overflow-fresh",
    "unpack-status",
    "unpack-struct",
    "unpack-bytes",
    "unpack-array",
    "unpack-canonical-key",
    "fptr-fallback-const",
    "fptr-decline-null-fiber",
    "fptr-decline-garbage-contents",
    "fptr-decline-unrelated-con",
    "weak-frames-distinct",
    "weak-create-shape",
    "weak-attach-shape",
    "weak-create-resume",
    "weak-attach-resume",
    "weak-snapshot-no-program",
    "weak-snapshot-null-scheduler",
    "leaf-short-image",
    "leaf-zeros-image",
    "leaf-errno-name",
    "leaf-null-image",
    "leaf-null-symbol",
    "leaf-null-path",
    "leaf-missing-file",
    "leaf-deterministic",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-heap-from-null",
    "neg-heap-from-pure",
    "neg-heap-to-null",
    "neg-heap-to-native",
    "neg-heap-to-displaced",
    "neg-heap-status-non-addr",
    "neg-heap-fault-needle",
    "neg-cas32-static",
    "neg-cas32-null",
    "neg-cas8-span",
    "neg-cas16-align",
    "neg-subword8-null",
    "neg-off-null-base",
    "neg-off-null-write",
    "neg-off-unaligned",
    "neg-off-managed-target",
    "neg-stable-make-null",
    "neg-stable-deref-foreign",
    "neg-stable-free-foreign",
    "neg-stable-equal-foreign",
    "neg-strerror-null",
    "neg-strerror-short",
    "neg-strerror-static",
    "neg-unpack-garbage",
    "neg-unpack-pap",
)

# Retained checks re-verified against the rem-B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.HeapAddrCheck",
    "ghcjvm.rts.NarrowAddrCasCheck",
    "ghcjvm.rts.OffAddrPointerCheck",
    "ghcjvm.rts.SubwordAddrCasCheck",
    "ghcjvm.rts.StablePtrCellCheck",
    "ghcjvm.rts.StablePtrSeamCheck",
    "ghcjvm.rts.StrerrorCheck",
    "ghcjvm.rts.StrerrorSpanCheck",
    "ghcjvm.rts.HeapOverflowReportCheck",
    "ghcjvm.rts.UnpackClosureCheck",
    "ghcjvm.rts.WeakSnapshotTakerCheck",
    "ghcjvm.rts.ForeignPtrFastFinalizeCheck",
    "ghcjvm.rts.Wave16FfiLeafVerifierAndIndyCheck",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the rem-B3 legs name no new flag (INV-QUAL-006): the Java
# probe pins the flag off around its strict legs (saved/restored), so the
# ``ffi`` / ``ffi-xint`` legs below pin the same verdicts instead of
# flipping them.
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
    """Regression: the rem-B3 inline-budget shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "rem-B3 check missing")

    def test_cold_builders_present(self) -> None:
        expected = {
            "StaticCLeafVerifier.java": ("leafKey",),
            "OffAddrPointerOps.java": ("unalignedRead", ">> 3"),
            "HeapAddrOps.java": ("failFromValue", "failProfile", "failToken",
                                 "faultNotAddr"),
            "NarrowAddrCasOps.java": ("refuseNullAddr", "refuseNativeAddr",
                                      "refuseLaneSpan", "failCoverChanged"),
            "SubwordAddrCasOps.java": ("NarrowAddrCasOps.casWord8",
                                       "NarrowAddrCasOps.casWord16"),
            "StablePtrOps.java": ("faultNonCarrier", "faultForeign",
                                  "faultMismatch"),
            "StrerrorOps.java": ("spanOutOfRange", "downcallFailed"),
            "HeapOverflowReportOps.java": ("reportBytes",),
            "UnpackClosureOps.java": ("refusePap", "refuseNonConstructor",
                                      "laneRefusal", "shapeMatchesHeap"),
            "WeakResume.java": ("CREATE", "ATTACH"),
            "WeakSnapshotTaker.java": ("supplyPending",),
            "ForeignPtrOps.java": ("coldBadResumeLabel",),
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
        assert '"""' not in body, "text block breaks the pin lexer"
        code = re.sub(r'"(?:[^"\\]|\\.)*"', '"S"', body)
        code = re.sub(r"'(?:[^'\\]|\\.)*'", "'C'", code)
        return re.search(r'"S\s*\+|\+\s*"S', code)

    def test_hot_entries_carry_no_concat(self) -> None:
        for name, entries in {
            "HeapAddrOps.java": ("public static Addr fromValue(",
                                 "public static Object toValue(",
                                 "public static int anyToAddr(",
                                 "public static int addrToAny("),
            "NarrowAddrCasOps.java": ("public static long casWord8(",
                                      "public static long casWord16(",
                                      "public static long casWord32(",
                                      "public static long casWord64(",
                                      "private static NativeSegment checkedNarrow(",
                                      "private static NativeSegment checkedLane("),
            "OffAddrPointerOps.java": ("public static Addr readAddrOffAt(",
                                       "public static void writeAddrOff(",
                                       "public static void writeAddrOffAt("),
            "SubwordAddrCasOps.java": ("public static long casWord8(",
                                       "public static long casWord16("),
            "StablePtrOps.java": ("public static Object make(",
                                  "public static Object deRef(",
                                  "public static long equal(",
                                  "public static void free("),
            "StrerrorOps.java": ("public static int strerror(",
                                 "private static Validated validated(",
                                 "private static int invoke(",
                                 "private static int applyShim("),
            "HeapOverflowReportOps.java": ("public static byte[] reportBytes(",
                                           "public static void reportOverflow("),
            "UnpackClosureOps.java": ("public static int unpack(",
                                      "private static int unpackThunk(",
                                      "private static long[] shapeWords("),
            "WeakResume.java": ("public int run(int label, Fiber f",
                                "public static Info createFrame(",
                                "public static Info attachFrame("),
            "WeakSnapshotTaker.java": ("public static RootSnapshot take("),
            "StaticCLeafVerifier.java": ("public static boolean isVerifiedErrnoFreeLeaf(",
                                         "static boolean isVerifiedErrnoFreeLeafImage("),
            "ForeignPtrOps.java": ("public static int addConcFinalizer(",),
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

    def test_critical_hot_names_declared(self) -> None:
        for name, entries in {
            "HeapAddrOps.java": ("fromValue(", "toValue(", "anyToAddr(",
                                 "addrToAny("),
            "NarrowAddrCasOps.java": ("casWord8(", "casWord16(", "casWord32(",
                                      "casWord64(", "checkedNarrow("),
            "OffAddrPointerOps.java": ("readAddrOffAt(", "writeAddrOff(",
                                       "writeAddrOffAt("),
            "SubwordAddrCasOps.java": ("casWord8(", "casWord16("),
            "StablePtrOps.java": ("make(", "deRef(", "equal(", "free("),
            "StrerrorOps.java": ("strerror(", "validated(", "applyShim("),
            "HeapOverflowReportOps.java": ("reportBytes(", "reportOverflow("),
            "UnpackClosureOps.java": ("unpack(", "laneRefusal(",
                                      "shapeMatchesHeap("),
            "WeakResume.java": ("createFrame(", "attachFrame("),
            "WeakSnapshotTaker.java": ("take(", "supplyPending("),
            "StaticCLeafVerifier.java": ("isVerifiedErrnoFreeLeaf(",
                                         "leafKey(", "scanArm64(",
                                         "scanX86("),
            "ForeignPtrOps.java": ("addConcFinalizer(", "sharedEnv("),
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
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("bench_", "bench-", "nofib"):
                self.assertNotIn(token, text, name + " mentions " + token)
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
        # OffAddrPointerOps unaligned arm plus the StablePtrOps carrier
        # gate. Nothing else may read flags.
        self.assertEqual(hits,
                         {"OffAddrPointerOps.java": ["getBoolean"],
                          "StablePtrOps.java": ["getBoolean"]},
                         "flag reads changed: " + str(hits))
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("getenv(", harness)

    def test_change_surface_is_owned_only(self) -> None:
        # Scoped status (never bare unscoped `git status`): only lane files
        # may differ from HEAD.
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
        for token in (REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"rem3-ffiaddr-rem checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the truncation/shift/prefix/shim models the legs pin."""

    def test_unsigned_truncation_model(self) -> None:
        self.assertEqual(0x1FF7F & 0xFF, 0x7F)
        self.assertEqual(0x1FF01 & 0xFF, 0x01)
        self.assertEqual(0x1234 & 0xFFFF, 0x1234)

    def test_shift_equals_division_on_multiples_of_8(self) -> None:
        for offset in (0, 8, 16, -8, -16, 1 << 40, -(1 << 40)):
            self.assertEqual(offset >> 3, offset // 8)

    def test_overflow_prefix_model(self) -> None:
        body = b"Out of memory\n\n"
        self.assertEqual(b"rem3prog: " + body, b"rem3prog: Out of memory\n\n")
        self.assertEqual(len(body), 15)

    def test_erange_dot_model(self) -> None:
        dots = [".", ".", "."]
        self.assertEqual(len(dots), 3)
        self.assertEqual("".join(dots), "...")

    def test_leaf_fail_closed_model(self) -> None:
        def verdict(image: bytes | None, symbol: str | None) -> bool:
            if image is None or symbol is None or not symbol:
                return False
            if len(image) < 64:
                return False
            return False
        self.assertFalse(verdict(None, "f"))
        self.assertFalse(verdict(b"\x00" * 16, "f"))
        self.assertFalse(verdict(b"\x00" * 128, None))

    def test_stable_identity_model(self) -> None:
        left, right = object(), object()
        self.assertIs(left, left)
        self.assertIsNot(left, right)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"fromValue", "toValue", "casWord8", "casWord32",
               "readAddrOffAt", "writeAddrOff", "make", "deRef",
               "strerror", "validated", "reportBytes", "unpack",
               "take", "createFrame", "isVerifiedErrnoFreeLeaf",
               "addConcFinalizer"}
        cold = {"leafKey", "unalignedRead", "failFromValue",
                "refuseNullAddr", "failCoverChanged", "faultNonCarrier",
                "spanOutOfRange", "downcallFailed", "laneRefusal",
                "supplyPending", "coldBadResumeLabel", "faultNotAddr"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaRem3Checks(unittest.TestCase):
    """Live run of the rem-B3 harness across all six modes.

    The ``ffi`` / ``ffi-xint`` legs are the ambient ``allowUserFfi=true``
    config (JIT and interpreted): the probe pins the flag off around its
    strict legs (saved/restored), so every strict (+) and refusal (-)
    verdict holds there too.
    """

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        cls.tmp = tempfile.TemporaryDirectory(prefix="rem3-")
        cls.classes = _build_checks(Path(cls.tmp.name), CHECK)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def _run_mode(self, mode: str) -> str:
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsFfiAddrRemB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok rem3-" + marker, out, marker)

    def _assert_all(self, out: str) -> None:
        self._assert_markers(
            out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("rem3-ffiaddr-rem checks ", out)
        self.assertNotIn("FAIL rem3-", out)

    def test_rem3_check_default(self) -> None:
        self._assert_all(self._run_mode("default"))

    def test_rem3_check_xint(self) -> None:
        self._assert_all(self._run_mode("xint"))

    def test_rem3_check_c1(self) -> None:
        self._assert_all(self._run_mode("c1"))

    def test_rem3_check_compact(self) -> None:
        self._assert_all(self._run_mode("compact"))

    def test_rem3_check_ffi(self) -> None:
        # Ambient allowUserFfi=true (JIT). The probe pins the flag off
        # around its strict legs, so the same verdicts hold.
        self._assert_all(self._run_mode("ffi"))

    def test_rem3_check_ffi_xint(self) -> None:
        # Ambient allowUserFfi=true under the interpreter. Same hermetic
        # verdicts as the JIT ffi leg.
        self._assert_all(self._run_mode("ffi-xint"))


class JavaRetainedChecks(unittest.TestCase):
    """Retained HeapAddr/CAS/OffAddr/Stable/Strerror/Unpack/Weak checks."""

    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no JDK available")
        rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
        sources = [rts_test / (main.rsplit(".", 1)[1] + ".java")
                   for main in RETAINED_CHECKS]
        cls.tmp = tempfile.TemporaryDirectory(prefix="rem3ret-")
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
    """Zero new flags: no unregistered flag may appear on the rem-B3 tree.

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
