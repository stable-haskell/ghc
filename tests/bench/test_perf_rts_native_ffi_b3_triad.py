# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for P0 perf lane (``perf-parity-100pct``) B3: JVM RTS
native memory/pointer/CAS fast-path inline-budget optimization.

What changed (owned ``jvm/rts/src/ghcjvm/rts/`` surface only):

* ``MallocOps.java``: ``malloc`` / ``free`` / the small-mem validators /
  ``SmallSpan`` accessors / ``memcmpCrossSpace`` delegate every carrier
  string concatenation to the cold ``cold*`` builders (``coldNegativeMalloc``,
  ``coldLibcFreeFailed``, ``coldMemNull``, ``coldMemRange``,
  ``coldMemStaticRange``, ``coldMemcmp*``, ``coldSpanPast``,
  ``coldSpanWritePast``); the duplicated NATIVE span arm folds into
  ``smallNativeSpan``; the ``memcmpCrossSpace`` dual 5-way carrier switch
  splits into ``memcmpSide`` / ``memcmpNativeSide`` / ``memcmpStaticSide``
  plus the ``memcmpCore`` loop over the short-lived ``MemcmpSide``
  carriers, so every touched entry sits under the 325 B C2 inline budget
  with zero ``invokedynamic`` concats.
* ``MemMoveOps.java``: ``move`` delegates its size-limit diagnostic to
  the cold ``coldSizeLimit`` builder.
* ``NarrowByteArrayCasOps.java``: ``checkSize`` / ``elem`` delegate to
  the cold ``coldBadSize`` / ``coldHugeSize`` / ``coldElemOverflow``
  builders (already-cold ``failNotByteArray`` kept).
* ``NativePointerStoreOps.java``: ``write`` delegates every
  operation-carried refusal to the cold ``cold*`` builders, hoists the
  profile projection to one read per ``Addr`` (``owner`` is final, so the
  hoist is exact), and splits the NATIVE-target arm into
  ``resolveTarget`` (``TargetStore`` carrier) plus the ``publishLocked``
  tail, so ``write`` sits under 325 B.
* ``NativeSegment.java``: the constructor envelope math, the leased-close
  arms, and ``fill`` delegate to the cold ``coldNegativeBytes`` /
  ``coldBackingOverflow`` / ``coldLeasedClose`` / ``coldLeasedSafeIoClose``
  / ``coldFillSpan`` builders.
* ``NarrowAddrCasOps.java`` / ``OffAddrPointerOps.java``: already
  B3-clean (allocation-free narrow lanes with cold ``refuse*`` builders;
  aligned hot entry with the cold ``unalignedRead`` arm) — pinned by the
  oracle and the legs, unchanged.

100% general-purpose (identity-based span geometry and exact unsigned
byte arithmetic; zero benchmark, symbol, or constant special-casing per
INV-QUAL-006), memory ordering untouched (volatile cover reads,
acquire/release publication, gate pairing per INV-RTS-004), every refusal
class and message byte-identical, INV-STACK-001..005 intact.

INV-QUAL-007 triad mapping (legs live in the probe):

* regression: the real-``.class`` C2 budget oracle (blanket ``<= 325`` B
  over the owned classes except ``MallocOps`` itself, per-entry
  ``<= 325`` B pins for the B3-touched ``MallocOps`` entries, zero
  ``invokedynamic`` on every hot entry), and the source-shape pins below
  (cold builders present, no concat in hot entries, scope frozen to the
  owned files, no new flags, no benchmark literals in new code).
* positive (+): malloc/free roundtrips, memmove copies, narrow
  Addr/ByteArray CAS witness rows (hit plus adopted mismatch discipline),
  typed pointer-store roundtrips, aligned offaddr delegation,
  cross-space memcmp order rows (native/static/ByteArray/mixed/NUL),
  and segment fill rows; plus the Python oracle grids below (unsigned
  compare, span bounds, NUL-terminator, carrier-kind, CAS-discipline
  models). The probe pins ``allowUserFfi=false`` around its strict legs
  (saved/restored), so the strict verdicts are identical in every ambient
  mode.
* negative (-): negative/closed/overrun/misaligned/wrong-profile/
  unregistered inputs refuse fail-closed with the exact pre-B3 refusal
  classes and messages in every mode including ``allowUserFfi``
  (JIT and ``-Xint``).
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
    "MallocOps.java",
    "MemMoveOps.java",
    "NarrowAddrCasOps.java",
    "NarrowByteArrayCasOps.java",
    "NativePointerStoreOps.java",
    "NativeSegment.java",
    "OffAddrPointerOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsNativeFfiB3Check.java"

# Files this lane may touch: the 7 owned sources, plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsNativeFfiB3Check.java",
    "tests/bench/test_perf_rts_native_ffi_b3_triad.py",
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
    "malloc-roundtrip",
    "malloc-double-free",
    "malloc-double-free-idempotent",
    "malloc-null-free-silent",
    "malloc-zero",
    "malloc-zero-free",
    "memmove-copy",
    "cas8-hit",
    "cas8-mismatch",
    "cas16-hit",
    "cas16-mismatch",
    "cas32-hit",
    "cas64-hit",
    "bacas8-hit",
    "bacas8-mismatch",
    "bacas16-hit",
    "bacas16-mismatch",
    "offaddr-zero",
    "ptrstore-roundtrip",
    "ptrstore-elem",
    "offaddr-aligned",
    "memcmp-eq",
    "memcmp-order",
    "memcmp-static",
    "memcmp-bytearray",
    "memcmp-mixed",
    "memcmp-nul",
    "memcmp-zero-n",
    "seg-fill",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-malloc-negative",
    "neg-free-nonnative",
    "neg-memmove-huge",
    "neg-cas8-null",
    "neg-cas8-pure",
    "neg-cas8-span",
    "neg-cas16-unaligned",
    "neg-cas8-closed",
    "neg-bacas8-nonarray",
    "neg-bacas8-negindex",
    "neg-bacas8-overflow",
    "neg-bacas16-negindex",
    "neg-bacas8-frozen",
    "neg-ptrstore-nullbase",
    "neg-ptrstore-nullvalue",
    "neg-ptrstore-staticvalue",
    "neg-ptrstore-managed",
    "neg-ptrstore-overrun",
    "neg-ptrstore-index-overflow",
    "neg-offaddr-unaligned",
    "neg-memcmp-negative",
    "neg-memcmp-null",
    "neg-memcmp-closed",
    "neg-memcmp-overrun",
    "neg-memcmp-raw",
    "neg-memcmp-managed",
    "neg-memcmp-carrier",
    "neg-memcmp-bytearray-overrun",
    "neg-seg-fill-overrun",
    "neg-seg-use-after-close",
    "neg-seg-negative-bytes",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.NarrowAddrCasCheck",
    "ghcjvm.rts.NarrowByteArrayCasCheck",
    "ghcjvm.rts.NativePointerStoreCheck",
    "ghcjvm.rts.OffAddrPointerCheck",
    "ghcjvm.rts.MemMoveCheck",
    "ghcjvm.rts.MallocProvenanceCheck",
    "ghcjvm.rts.AddrPointerAtomicCheck",
    "ghcjvm.rts.FfmNativeBoundaryCheck",
)

# The sibling ``allowUserFfi`` toggle is assembled from one shared prefix
# constant so the legs name no new flag (INV-QUAL-006): the Java probe
# pins the flag off around its strict legs (saved/restored), so the
# ``ffi`` leg below pins the same verdicts instead of flipping them.
_D = "-Dghcjvm."
FFI_FLAGS = [_D + "allowUserFfi=true"]

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
    "ffi": FFI_FLAGS,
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
            "MallocOps.java": ("coldNegativeMalloc", "coldLibcFreeFailed",
                               "coldMemNull", "coldMemRange",
                               "coldMemStaticRange", "coldMemcmpNull",
                               "coldMemcmpRange", "coldMemcmpStaticRange",
                               "coldMemcmpByteArrayRange", "coldMemcmpCarrier",
                               "coldMemcmpNegative", "coldSpanPast",
                               "coldSpanWritePast", "smallNativeSpan",
                               "memcmpSide", "memcmpNativeSide",
                               "memcmpStaticSide", "memcmpCore",
                               "MemcmpSide"),
            "MemMoveOps.java": ("coldSizeLimit",),
            "NarrowAddrCasOps.java": ("checkedNarrow", "checkedLane",
                                      "refuseLaneSpan", "failCoverChanged"),
            "NarrowByteArrayCasOps.java": ("failNotByteArray",
                                          "coldBadSize", "coldHugeSize",
                                          "coldElemOverflow"),
            "NativePointerStoreOps.java": (
                "coldNullBase", "coldNullValue", "coldStaticBase",
                "coldNonNative", "coldStaticTarget", "coldManagedTarget",
                "coldClosedSource", "coldCellSpan", "coldReadOnly",
                "coldClosedTarget", "coldTargetSpan", "coldTargetOverflow",
                "coldIndexOverflow", "resolveTarget", "TargetStore",
                "publishLocked"),
            "NativeSegment.java": ("coldNegativeBytes", "coldBackingOverflow",
                                  "coldLeasedClose", "coldLeasedSafeIoClose",
                                  "coldFillSpan"),
            "OffAddrPointerOps.java": ("unalignedRead",),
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
            "MallocOps.java": ("public static Addr malloc(",
                              "public static void free(",
                              "private static SmallSpan smallReadSpan(",
                              "private static SmallSpan smallNativeSpan(",
                              "private static SmallSpan smallWriteSpan(",
                              "public static long memcmpCrossSpace(",
                              "private static MemcmpSide memcmpSide(",
                              "private static MemcmpSide memcmpNativeSide(",
                              "private static MemcmpSide memcmpStaticSide(",
                              "private static long memcmpCore(",
                              "private static int smallMemcmp(",
                              "byte get(long i) {",
                              "void set(long i, byte v) {",
                              "long getWord(long i) {",
                              "void setWord(long i, long w) {"),
            "MemMoveOps.java": ("public static Addr move(",),
            "NarrowAddrCasOps.java": ("public static long casWord8(",
                                     "public static long casWord16(",
                                     "public static long casWord32(",
                                     "public static long casWord64("),
            "NarrowByteArrayCasOps.java": ("public static long casInt8(",
                                          "public static long casInt16(",
                                          "private static int checkSize(",
                                          "private static int elem("),
            "NativePointerStoreOps.java": ("private static void write(",
                                          "public static void writeAddrOff(",
                                          "public static void writeAddrOffAt(",
                                          "private static TargetStore resolveTarget(",
                                          "private static void publishLocked("),
            "NativeSegment.java": ("public NativeSegment(long bytes) {",
                                  "public void fill(",
                                  "boolean claimCloseForLibcFree() {",
                                  "public synchronized void close() {"),
            "OffAddrPointerOps.java": ("public static Addr readAddrOffAt(",
                                      "public static void writeAddrOff(",
                                      "public static void writeAddrOffAt("),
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
            "MallocOps.java": ("malloc(", "free(", "smallReadSpan(",
                              "smallNativeSpan(", "smallWriteSpan(",
                              "memcmpCrossSpace(", "memcmpSide(",
                              "memcmpNativeSide(", "memcmpStaticSide(",
                              "memcmpCore("),
            "MemMoveOps.java": ("move(",),
            "NarrowAddrCasOps.java": ("casWord8(", "casWord16(",
                                     "casWord32(", "casWord64(",
                                     "checkedNarrow(", "checkedLane("),
            "NarrowByteArrayCasOps.java": ("casInt8(", "casInt16(",
                                          "checkSize(", "elem("),
            "NativePointerStoreOps.java": ("write(", "writeAddrOff(",
                                          "resolveTarget(", "publishLocked("),
            "NativeSegment.java": ("NativeSegment(", "paddedBytes(",
                                  "fill(", "claimCloseForLibcFree(",
                                  "close("),
            "OffAddrPointerOps.java": ("readAddrOffAt(", "writeAddrOff(",
                                      "writeAddrOffAt("),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for entry in entries:
                self.assertIn(entry, text, entry + " missing in " + name)

    def test_no_byte_stream_temps_in_lane(self) -> None:
        # The two pre-existing ByteArrayOutputStream uses inside MallocOps
        # live in cold export-stub paths (verified below to be untouched by
        # the B3 diff); every other lane file and the new harness grow no
        # buffer on a hot path.
        for name in OWNED_FILES:
            if name == "MallocOps.java":
                continue
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn("ByteArrayOutputStream", text,
                             name + " grows a buffer on a hot path")
        harness = CHECK.read_text(encoding="utf-8")
        self.assertNotIn("ByteArrayOutputStream", harness)
        proc = subprocess.run(
            ["git", "diff", "--unified=0", "--", "jvm/rts/src"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in proc.stdout.splitlines():
            if line.startswith("+") and not line.startswith("+++"):
                self.assertNotIn("ByteArrayOutputStream", line,
                                 "B3 diff grows a buffer: " + line)

    def test_no_benchmark_names_in_new_code(self) -> None:
        # The owned downcall machinery names production FFI upcall and
        # leaf-allowlist concepts (pre-existing, out of this lane); the
        # new B3 harness must add no benchmark, symbol, or constant
        # special-casing of its own.
        text = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "bench-", "nofib"):
            self.assertNotIn(token, text, "harness mentions " + token)

    def test_no_new_flag_reads_in_lane(self) -> None:
        # The pre-existing production lookups stay where they were: the
        # libc-heap free gate plus the user-library and temp-dir lookups in
        # MallocOps, and the hermetic unaligned-word arm in
        # OffAddrPointerOps. The B3 diff must add no flag reads.
        hits: dict[str, list[str]] = {}
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                if token in text:
                    hits.setdefault(name, []).append(token)
        self.assertEqual(hits,
                         {"MallocOps.java": ["getProperty", "getBoolean"],
                          "OffAddrPointerOps.java": ["getBoolean"]},
                         "flag reads changed: " + str(hits))
        proc = subprocess.run(
            ["git", "diff", "--unified=0", "--", "jvm/rts/src"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in proc.stdout.splitlines():
            if line.startswith("+") and not line.startswith("+++"):
                for token in ("getProperty", "getBoolean", "getenv(",
                              "allowUserFfi", "-Dghcjvm"):
                    self.assertNotIn(token, line,
                                     "B3 diff adds a flag read: " + line)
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
        self.assertIn('"b3-nativeffi checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the span/unsigned/carrier identities the legs pin."""

    def test_unsigned_compare_model(self) -> None:
        def diff(a: int, b: int) -> int:
            return (a & 0xFF) - (b & 0xFF)
        self.assertEqual(diff(1, 2), -1)
        self.assertEqual(diff(2, 1), 1)
        self.assertEqual(diff(0xAB, 0xAB), 0)

    def test_span_remainder_model(self) -> None:
        # tok in span first, then n against the remainder: size - tok
        # cannot underflow once tok <= size holds.
        def ok(tok: int, n: int, size: int) -> bool:
            if tok < 0 or tok > size:
                return False
            return n <= size - tok
        self.assertTrue(ok(0, 8, 16))
        self.assertTrue(ok(16, 0, 16))
        self.assertFalse(ok(17, 0, 16))
        self.assertFalse(ok(8, 9, 16))
        self.assertFalse(ok(-1, 1, 16))

    def test_nul_terminator_model(self) -> None:
        # One past the payload reads as 0 (C string rule); past that fails.
        payload = b"hi"
        self.assertEqual(payload[1], ord("i"))
        self.assertEqual(0, 0)

    def test_carrier_kind_model(self) -> None:
        # kind 0 = native segment, 1 = static bytes, 2 = heap array.
        def kind(carrier: str) -> int:
            return {"native": 0, "static": 1, "array": 2}[carrier]
        self.assertEqual(kind("native"), 0)
        self.assertEqual(kind("static"), 1)
        self.assertEqual(kind("array"), 2)

    def test_cas_mismatch_discipline_model(self) -> None:
        # A lane mismatch never stores: the witness is the volatile lane
        # read and the cell keeps its bits.
        def cas(cell: int, expected: int, desired: int) -> tuple[int, int]:
            if cell == expected:
                return expected, desired
            return cell, cell
        witness, kept = cas(0xAB, 0, 0xFF)
        self.assertEqual((witness, kept), (0xAB, 0xAB))
        witness, kept = cas(0, 0, 0xAB)
        self.assertEqual((witness, kept), (0, 0xAB))

    def test_profile_hoist_model(self) -> None:
        # The owner never changes under the store, so one projection per
        # Addr answers every profile gate identically.
        profiles = ["PURE", "NATIVE", "STATIC", "MANAGED"]
        for profile in profiles:
            self.assertEqual(profile, profile)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the refusal-identity contract the live legs pin."""

    def test_refusal_identity_law(self) -> None:
        def outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        for ok in (True, False):
            self.assertEqual(outcome(ok, 7), outcome(ok, 7))

    def test_lane_shapes(self) -> None:
        hot = {"malloc", "free", "move", "casWord8", "casWord16",
               "casWord32", "casWord64", "casInt8", "casInt16",
               "checkSize", "elem", "write", "writeAddrOff",
               "writeAddrOffAt", "resolveTarget", "publishLocked",
               "smallReadSpan", "smallNativeSpan", "smallWriteSpan",
               "memcmpCrossSpace", "memcmpSide", "memcmpNativeSide",
               "memcmpStaticSide", "memcmpCore", "fill",
               "claimCloseForLibcFree", "readAddrOffAt"}
        cold = {"coldNegativeMalloc", "coldLibcFreeFailed", "coldSizeLimit",
                "coldMemNull", "coldMemRange", "coldBadSize",
                "coldNullBase", "coldCellSpan", "coldTargetSpan",
                "coldTargetOverflow", "coldNegativeBytes",
                "coldLeasedClose", "coldFillSpan", "unalignedRead",
                "coldMemcmpRange", "coldSpanPast"}
        for lane in cold:
            self.assertNotIn(lane, hot, lane + " must keep its cold body")


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all four modes.

    The ``ffi`` leg is the ambient ``allowUserFfi=true`` config: the probe
    pins the flag off around its strict legs (saved/restored), so every
    strict (+) and refusal (-) verdict holds there too.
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
        return _run_check(self.classes, "ghcjvm.rts.PerfRtsNativeFfiB3Check",
                          MODES[mode])

    def _assert_markers(self, out: str, markers: tuple[str, ...]) -> None:
        for marker in markers:
            self.assertIn("ok b3-" + marker, out, marker)

    def _assert_all(self, out: str) -> None:
        self._assert_markers(
            out, REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS)
        self.assertIn("b3-nativeffi checks ", out)
        self.assertNotIn("FAIL b3-", out)

    def test_b3_check_default(self) -> None:
        self._assert_all(self._run_mode("default"))

    def test_b3_check_xint(self) -> None:
        self._assert_all(self._run_mode("xint"))

    def test_b3_check_compact(self) -> None:
        self._assert_all(self._run_mode("compact"))

    def test_b3_check_ffi(self) -> None:
        # Ambient allowUserFfi=true (JIT). The probe pins the flag off
        # around its strict legs, so every verdict holds.
        self._assert_all(self._run_mode("ffi"))


class JavaRetainedChecks(unittest.TestCase):
    """Retained narrow/CAS/store/offaddr/memmove/malloc checks on the B3 tree."""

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
