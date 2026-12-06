#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: RTS float/double classify + charpred + SIMD Vec*Ops.

The B3-FP-VEC slice keeps every hot float/charpred/vector entry inside C2
``FreqInlineSize`` (``<= 325`` B of real ``.class`` bytes, real-classfile
oracle) with zero ``invokedynamic`` on hot paths, and removes the four
never-read ASCII-family oracle tables from ``CharPredTables`` (``<clinit>``
12691 B to 7051 B, class file 14495 B to 8717 B, public behavior
bit-identical). Every other owned file keeps its landed B3 shape (inlined
classifier masks, magnitude-bit ``rint`` half-point tests, cold ``*Fail``
refusal builders, per-call lambda singletons, zero-copy ``wrap``
producers, split FMA/dispatch shells). Every refusal class and message is
byte-identical, IEEE-754/``rint``/encode/charpred/vector semantics are
untouched, no new flags, no workload special-casing per INV-QUAL-006.

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``; default, ``-Xint``, ``TieredStopAtLevel=1``,
``+UseCompactObjectHeaders``):

* ``PerfRtsFpVecB3Check`` passes in all four modes: the C2 budget oracle
  (worst hot entry under the cap, charpred ``<clinit>`` under its shrunk
  cap), the zero-``invokedynamic`` oracle, the pinned public API surface
  (9/5/5/6/4 + 5/1/2/1/6/6/5/10 entries), classifier parity over the full
  exponent lattice plus seeded sweeps, ``rint`` bit-parity (NaN payload
  preservation), encode spot pins (signed zero, ``INT64_MIN`` wrap,
  tie-rounding, the double-rounding trap), charpred Latin-1 parity against
  ``Character`` category oracles plus Unicode trap rows, bit-exact SIMD
  smoke across all 30 vector kinds, belch format/emit parity, fail-closed
  negative alignment/bounds/null/lane-count refusals with exact messages,
  and the zero-alloc hot-loop probes.
* Retained neighbors still pass: ``DoubleClassifyCheck``,
  ``FloatClassifyCheck``, ``PrimFloatEncodeCheck``,
  ``ErrorBelchOpsCheck``, ``VecCarrierCheck``, ``VecArithCheck``,
  ``VecByteArrayCheck``, ``VecFmaCheck``, ``VecIntegralCheck``,
  ``VecMinMaxCheck``, ``VecOffAddrCheck``, ``VecStructCheck``
  (default + ``-Xint``), plus ``PerfThunkAllocB2Check`` (default mode:
  its charpred sweep covers the edited file).

INV-QUAL-007 triad mapping (legs live in ``PerfRtsFpVecB3Check``,
asserted by this module):

* regression: the B3 shapes are present (five live charpred tables, the
  shrunk ``<clinit>`` cap, inlined classifier masks, magnitude-bit
  ``rint`` tests, cold builders, lane singletons, zero-copy ``wrap``);
  the live harness asserts the budget, the zero-``invokedynamic``
  oracle, the ``of()``-copies contract, fused-proof and MIN/-1 wrap
  rows, and the encode tie/trap rows.
* positive (+): valid general behavior — full-lattice classifier
  parity, ``rint``/encode pins, Latin-1 charpred parity plus Unicode
  traps, bit-exact vector smoke at every shape, belch format parity,
  zero-alloc probes, plus the retained checks.
* negative (-): fail-closed behavior — charpred totality without
  throw, null/non-carrier/wrong-kind/int-divide/unsigned-negate/
  zero-divisor/pack/lane/shuffle/span/overflow/null-base/belch
  refusals with exact pre-slice types and messages; CLI misuse exits
  2; no new runtime flags; compiler sources and benchmarks untouched;
  the flag-sprawl registry in sync; and the slice confined to its
  owned files.
"""

from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
    "CharPredTables.java",
    "DoubleClassifyOps.java",
    "ErrorBelchOps.java",
    "FloatClassifyOps.java",
    "PrimFloatEncodeOps.java",
    "SimdVectorOps.java",
    "VecArithOps.java",
    "VecByteArrayOps.java",
    "VecCarrier.java",
    "VecFmaOps.java",
    "VecIntegralOps.java",
    "VecMinMaxOps.java",
    "VecOffAddrOps.java",
    "VecStructOps.java",
)
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsFpVecB3Check.java"

# Files this lane may touch: the 14 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsFpVecB3Check.java",
    "tests/bench/test_perf_rts_fp_vec_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts (sizes/indy/api budgets).
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-sizes-sane",
    "budget-charpred-clinit-shrunk",
    "budget-hot-zero-indy",
    "api-charpred-9",
    "api-floatclassify-5",
    "api-doubleclassify-5",
    "api-primfloatencode-6",
    "api-errorbelch-4",
    "api-arith-5",
    "api-fma-1",
    "api-integral-2",
    "api-minmax-1",
    "api-bytearray-6",
    "api-offaddr-6",
    "api-struct-5",
    "api-carrier-10",
    "api-carrier-fields-2",
    "api-charpred-fields-5",
    "api-arith-fields-15",
    "api-vector-scalar-default",
)

# Positive (+) parity markers the live harness asserts.
POSITIVE_MARKERS = (
    "classify-double-lattice",
    "classify-float-lattice",
    "classify-double-sweep",
    "classify-float-sweep",
    "classify-negzero",
    "classify-signed-infinities",
    "rint-double",
    "rint-float",
    "rint-nan-payload",
    "encode-double-spots",
    "encode-int64min",
    "encode-tie-round",
    "encode-float-doubleround-trap",
    "charpred-latin1-oracle",
    "charpred-totality",
    "charpred-space-traps",
    "charpred-alpha-traps",
    "charpred-boundary",
    "vecsmoke-arith-all30",
    "vecsmoke-intwrap",
    "vecsmoke-fma",
    "vecsmoke-minmax",
    "vecsmoke-struct",
    "vecsmoke-loadstore",
    "errorbelch-format-prefix",
    "errorbelch-format-nonl",
    "errorbelch-format-lf",
    "errorbelch-format-utf8",
    "errorbelch-noname",
    "errorbelch-static-cstring",
    "errorbelch-static-embedded-nul",
    "errorbelch-native-cstring",
    "errorbelch-fmt-shape",
    "perf-ns-reported",
)

# Zero-alloc probes: ok in JIT modes, ok-or-skip under -Xint.
ALLOC_MARKERS = (
    "zero-alloc-classify",
    "zero-alloc-charpred",
    "zero-alloc-vecadd",
)

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "errorbelch-format-nullmsg",
    "errorbelch-unterminated-refusal",
    "errorbelch-fmt-refusal",
    "errorbelch-nonaddr-refusal",
    "errorbelch-nulladdr-refusal",
    "neg-vec-of-arity",
    "neg-vec-broadcast-null",
    "neg-vec-lane-oob",
    "neg-vec-noncarrier",
    "neg-vec-kind-mismatch",
    "neg-vec-expected-null",
    "neg-vec-div-int",
    "neg-vec-neg-unsigned",
    "neg-vec-integral-zero",
    "neg-vec-integral-float",
    "neg-vec-integral-null-kind",
    "neg-vec-fma-kind",
    "neg-vec-fma-op-null",
    "neg-vec-minmax-null-kind",
    "neg-vec-pack-arity",
    "neg-vec-shuffle-select",
    "neg-vec-struct-kind-mismatch",
    "neg-vec-bytearray-overflow",
    "neg-vec-bytearray-null-kind",
    "neg-vec-bytearray-write-mismatch",
    "neg-vec-offaddr-null-base",
    "neg-vec-offaddr-overflow",
    "neg-vec-offaddr-oob",
    "neg-vec-of-copies-input",
    "neg-charpred-adversarial",
)

# Retained checks re-verified against the B3 tree. The twelve focused
# behavior checks run in default + -Xint; the heavy B2 charpred sweep
# (PerfThunkAllocB2Check) runs in default mode only.
RETAINED_CHECKS = (
    "ghcjvm.rts.DoubleClassifyCheck",
    "ghcjvm.rts.FloatClassifyCheck",
    "ghcjvm.rts.PrimFloatEncodeCheck",
    "ghcjvm.rts.ErrorBelchOpsCheck",
    "ghcjvm.rts.VecCarrierCheck",
    "ghcjvm.rts.VecArithCheck",
    "ghcjvm.rts.VecByteArrayCheck",
    "ghcjvm.rts.VecFmaCheck",
    "ghcjvm.rts.VecIntegralCheck",
    "ghcjvm.rts.VecMinMaxCheck",
    "ghcjvm.rts.VecOffAddrCheck",
    "ghcjvm.rts.VecStructCheck",
)
RETAINED_HEAVY = ("ghcjvm.rts.PerfThunkAllocB2Check",)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsFpVecB3Check"


def _jdk_tool(name: str) -> str | None:
    """Locate a JDK tool via PATH, then JAVA_HOME (fleet + local runs)."""
    found = shutil.which(name)
    if found is not None:
        return found
    java_home = Path(os.environ.get("JAVA_HOME", ""))
    if java_home.name:
        cand = java_home / "bin" / name
        if cand.is_file():
            return cand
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


_CLASSES: Path | None = None
_CLASSES_MARKER: Path | None = None


def _sources_mtime() -> float:
    return max(p.stat().st_mtime for p in _all_check_sources())


def _build_checks(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harnesses against the RTS sources; no gradle involved.

    All harnesses (B3 + retained) compile in ONE invocation so the RTS
    closure builds once; the result is cached under /tmp (never in the
    repo) and rebuilt only when a harness source is newer than the
    last build marker. Every mode then reuses the same classes.
    """
    global _CLASSES, _CLASSES_MARKER
    assert set(map(str, sources)) == set(map(str, _all_check_sources())), \
        "shared-build scope drift"
    jdk = _jdk_tool("javac")
    assert jdk is not None
    if _CLASSES is not None and _CLASSES_MARKER is not None and _CLASSES.is_dir():
        if _CLASSES_MARKER.is_file() and _CLASSES_MARKER.stat().st_mtime >= _sources_mtime():
            return _CLASSES
    base = Path(tempfile.gettempdir()) / "perf-rts-fp-vec-b3-classes"
    base.mkdir(exist_ok=True)
    classes = base / "classes"
    if classes.is_dir():
        shutil.rmtree(classes)
    classes.mkdir()
    marker = base / "build.marker"
    build = subprocess.run(
        [jdk, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path",
         str(ROOT / "jvm/rts/src") + ":" + str(ROOT / "jvm/rts/test"),
         *[str(s) for s in _all_check_sources()]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    marker.write_text("ok\n", encoding="utf-8")
    _CLASSES = classes
    _CLASSES_MARKER = marker
    return classes


def _all_check_sources() -> list[Path]:
    rts_test = ROOT / "jvm/rts/test/ghcjvm/rts"
    srcs = [CHECK]
    for main in RETAINED_CHECKS + RETAINED_HEAVY:
        srcs.append(rts_test / (main.rsplit(".", 1)[1] + ".java"))
    return srcs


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
    """Regression: the B3 fp-vec shape is present, scope frozen."""

    def test_owned_files_present(self) -> None:
        for name in OWNED_FILES:
            self.assertTrue((OWNED_SRC / name).is_file(), name + " missing")
        self.assertTrue(CHECK.is_file(), "B3 check missing")

    def test_five_live_tables_present(self) -> None:
        preds = (OWNED_SRC / "CharPredTables.java").read_text(encoding="utf-8")
        for token in ("IS_SPACE", "IS_UPPER", "IS_LOWER", "IS_ALPHA", "IS_ALPHANUM"):
            self.assertIn("private static final byte[] " + token, preds)
        self.assertIn("all five tables", preds)

    def test_dead_ascii_tables_gone(self) -> None:
        preds = (OWNED_SRC / "CharPredTables.java").read_text(encoding="utf-8")
        for token in ("IS_DIGIT", "IS_OCTDIGIT", "IS_HEXDIGIT", "IS_ASCII"):
            self.assertNotIn("private static final byte[] " + token, preds,
                             token + " still present")

    def test_classifier_masks_present(self) -> None:
        flt = (OWNED_SRC / "FloatClassifyOps.java").read_text(encoding="utf-8")
        self.assertIn("(bits >>> 23) & 0xFF", flt)
        for token in ("private static int low32", "private static int exponent",
                      "private static long fraction"):
            self.assertNotIn(token, flt)
        dbl = (OWNED_SRC / "DoubleClassifyOps.java").read_text(encoding="utf-8")
        self.assertIn("((rawBits >>> 52) & 0x7FFL)", dbl)
        for token in ("private static int exponent", "private static long fraction"):
            self.assertNotIn(token, dbl)

    def test_rint_magnitude_tests_present(self) -> None:
        enc = (OWNED_SRC / "PrimFloatEncodeOps.java").read_text(encoding="utf-8")
        self.assertIn("(bits & 0x7FFFFFFFFFFFFFFFL) == 0x3FE0000000000000L", enc)
        self.assertIn("(bits & 0x7FFFFFFF) == 0x3F000000", enc)
        self.assertNotIn("Math.abs(d) == 0.5", enc)
        self.assertNotIn("Math.abs(f) == 0.5f", enc)

    def test_range_check_shapes_present(self) -> None:
        preds = (OWNED_SRC / "CharPredTables.java").read_text(encoding="utf-8")
        for token in ("Integer.compareUnsigned(cp, 0x80) < 0",
                      "Integer.compareUnsigned(cp - '0', 10) < 0",
                      "Integer.compareUnsigned((cp | 32) - 'a', 6) < 0"):
            self.assertIn(token, preds)

    def test_cold_builders_present(self) -> None:
        for name, tokens in {
            "VecArithOps.java": ("carrierFail", "sameKindFail", "expectKindFail",
                                 "expectNullFail", "divIntFail", "negUnsignedFail"),
            "VecIntegralOps.java": ("notCarrierFail", "kindMismatchFail",
                                    "needIntegralFail", "zeroDivisorFail"),
            "VecMinMaxOps.java": ("needKindFail", "requireFail"),
            "VecByteArrayOps.java": ("kindMismatchFail", "overflowFail",
                                    "negativeFail", "tooLargeFail", "notByteArrayFail"),
            "VecOffAddrOps.java": ("String.valueOf", ".concat("),
            "VecStructOps.java": ("packFail", "shuffleArityFail",
                                  "shuffleSelectFail", "exactKindFail"),
            "SimdVectorOps.java": ("checkBytesFail", "checkWordsFail"),
            "ErrorBelchOps.java": ("nonAddrCarrier", "pureAddr", "staticNoNul",
                                   "nativeOwnerClosed", "nativeSpanNoNul",
                                   "prefixBytes", "badFormat"),
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_fma_split_and_wrap_present(self) -> None:
        fma = (OWNED_SRC / "VecFmaOps.java").read_text(encoding="utf-8")
        self.assertIn("fmaF32(", fma)
        self.assertIn("fmaF64(", fma)
        carrier = (OWNED_SRC / "VecCarrier.java").read_text(encoding="utf-8")
        self.assertIn("static VecCarrier wrap(Kind kind, long[] lanes)", carrier)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "CharPredTables.java": ("public static boolean isSpace",
                                    "public static boolean isHexDigit",
                                    "public static boolean isAlphaNum"),
            "FloatClassifyOps.java": ("public static long isFloatNaN(",
                                      "public static long isFloatFinite("),
            "DoubleClassifyOps.java": ("public static long isDoubleNaN(",
                                       "public static long isDoubleFinite("),
            "PrimFloatEncodeOps.java": ("public static double intEncodeDouble(",
                                        "public static float wordEncodeFloat(",
                                        "public static double rintDouble("),
            "ErrorBelchOps.java": ("public static void errorBelch2(",
                                   "public static byte[] formatMessage(",
                                   "static byte[] readCString("),
            "VecArithOps.java": ("public static VecCarrier add(",
                                 "private static VecCarrier binary("),
            "VecFmaOps.java": ("public static VecCarrier fma(",
                               "private static void fmaF32("),
            "VecIntegralOps.java": ("private static VecCarrier divRem(",
                                    "public static VecCarrier quot("),
            "VecMinMaxOps.java": ("public static VecCarrier minMax(",
                                  "private static int minMaxF32("),
            "VecByteArrayOps.java": ("private static VecCarrier read(",
                                     "private static void write("),
            "VecOffAddrOps.java": ("private static VecCarrier read(",
                                   "private static void write("),
            "VecStructOps.java": ("public static VecCarrier pack(",
                                  "public static VecCarrier shuffle("),
            "SimdVectorOps.java": ("static void xorLongs(",
                                   "static long sumUnsignedBytes(",
                                   "static long popCountLongs(",
                                   "static int indexOfByte(",
                                   "private static void checkWords("),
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
            for token in ("bench_", "bench-", "nofib", "transform", "callback"):
                self.assertNotIn(token, text, name + " mentions " + token)
        harness = CHECK.read_text(encoding="utf-8")
        for token in ("bench_", "nofib", "transform", "callback"):
            self.assertNotIn(token, harness, "harness mentions " + token)

    def test_no_flag_reads_in_lane(self) -> None:
        for name in OWNED_FILES:
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in ("getProperty", "getBoolean", "getenv("):
                self.assertNotIn(token, text, name + " reads flags via " + token)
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

    def test_git_status_cleanliness_argv(self) -> None:
        # The required cleanliness argv: every path it reports (pre-commit:
        # this lane's files; post-commit: none) must be lane-owned.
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
        for token in (REGRESSION_MARKERS + ALLOC_MARKERS + NEGATIVE_MARKERS
                      + POSITIVE_MARKERS):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-fp-vec checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the independent laws the live legs pin."""

    def _wrap(self, w: int, v: int, signed: bool) -> int:
        t = v % (1 << w)
        if signed and t >= (1 << (w - 1)):
            t -= 1 << w
        return t

    def test_wrap_laws(self) -> None:
        self.assertEqual(self._wrap(8, -128 + -1, True), 127)
        self.assertEqual(self._wrap(8, -128 + 127, True), -1)
        self.assertEqual(self._wrap(8, 127 + 1, True), -128)
        self.assertEqual(self._wrap(16, 32767 + 1, True), -32768)
        self.assertEqual(self._wrap(8, 255 + 1, False), 0)
        self.assertEqual(self._wrap(64, (1 << 64) - 1, False), (1 << 64) - 1)

    def test_min_neg1_wrap_law(self) -> None:
        # Narrow MIN/-1 quotient wraps (never traps); remainder is zero.
        for w in (8, 16, 32, 64):
            lo = -(1 << (w - 1))
            self.assertEqual(self._wrap(w, abs(lo), True), lo)
            self.assertEqual(abs(lo) % 1, 0)

    def test_unsigned64_division_law(self) -> None:
        top = (1 << 64) - 1
        self.assertEqual(top // 3, 6148914691236517205)
        self.assertEqual(top % 3, 0)

    def test_fused_proof_law(self) -> None:
        # f64 fused proof, integer-verified (no float hardware needed):
        # big is exactly 2**53-1 and zneg exactly -(2**106-2**54), so the
        # exact sum big*big+zneg is 1 (single rounding gives 1.0), while the
        # unfused product rounds to 2**106-2**54 (one ulp above the lower
        # grid point) and then cancels to +0.0.
        big = 2 ** 53 - 1
        zneg = -(2 ** 106 - 2 ** 54)
        self.assertEqual(big * big + zneg, 1)
        grid = 2 ** 106 - 2 ** 54
        self.assertEqual(grid % 2 ** 53, 0)
        self.assertEqual((big * big) % 2 ** 53, 1)
        self.assertEqual(grid + zneg, 0)

    def test_fused_proof_f32_law(self) -> None:
        # f32 fused proof: big is 2**24-1 and zneg is -(2**48-2**25), so the
        # exact sum is 1 (single rounding gives 1.0f); the unfused product
        # rounds to 2**48-2**25 and cancels to +0.0f.
        big = 2 ** 24 - 1
        zneg = -(2 ** 48 - 2 ** 25)
        self.assertEqual(big * big + zneg, 1)
        grid = 2 ** 48 - 2 ** 25
        self.assertEqual(grid % 2 ** 25, 0)
        self.assertEqual((big * big) % 2 ** 25, 1)
        self.assertEqual(grid + zneg, 0)

    def test_encode_trap_law(self) -> None:
        # The uint64->float exact-bits pass, reimplemented from the pinned
        # algorithm (top 24 bits kept, guard/round/sticky over the low 40,
        # round-half-even): 2**63+2**39+1 keeps 0x800000, rounds up on
        # guard+sticky, and lands on 0x5F000001 (2**63+2**40).
        bits = 2 ** 63 + 2 ** 39 + 1
        kept = (bits >> 40) & 0xFFFFFF
        rest = bits & 0xFFFFFFFFFF
        self.assertEqual(kept, 0x800000)
        guard = (rest >> 39) & 1
        sticky = rest & 0x7FFFFFFFFF
        self.assertEqual(guard, 1)
        self.assertNotEqual(sticky, 0)
        rounded = kept + (1 if guard and (sticky or (kept & 1)) else 0)
        self.assertEqual(rounded, 0x800001)
        biased = 127 + 63
        self.assertEqual((biased << 23) | (rounded & 0x7FFFFF), 0x5F000001)

    def test_signed_zero_minmax_law(self) -> None:
        # The frozen lane rule (independent of host max() zero choice):
        # mixed zeros select -0 for min and +0 for max.
        import math
        self.assertEqual(math.copysign(1.0, -0.0), -1.0)
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", -0.0))[0],
                         0x8000000000000000)
        self.assertEqual(struct.unpack("<I", struct.pack("<f", -0.0))[0],
                         0x80000000)

    def test_unsigned_compare_law(self) -> None:
        # The B3 unsigned range shape answers false for every negative int
        # (wrap to huge magnitudes) with one comparison.
        for cp in (-1, -2, -1024, -(1 << 63)):
            u = cp % (1 << 64)
            self.assertGreaterEqual(u, 0x80)
            self.assertGreaterEqual((u - ord('0')) % (1 << 64), 10)

    def test_rint_half_even_spots(self) -> None:
        # Round-half-to-even over the raw biased exponent contract.
        self.assertEqual(round(0.5), 0)
        self.assertEqual(round(1.5), 2)
        self.assertEqual(round(2.5), 2)
        self.assertEqual(struct.unpack("<Q", struct.pack("<d", 2.0 ** -1074))[0], 0x1)


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all four JIT modes."""

    def _run_mode(self, mode: str) -> subprocess.CompletedProcess[str]:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3fpvec-") as tmp:
            classes = _build_checks(Path(tmp), *_all_check_sources())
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
        self.assertIn("b3-fp-vec checks ", out)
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
        with tempfile.TemporaryDirectory(prefix="b3fpvec-cli-") as tmp:
            classes = _build_checks(Path(tmp), *_all_check_sources())
            proc = _run_check(classes, NEW_CHECK_CLASS, [], ["bogus-arg"])
            self.assertEqual(proc.returncode, 2, proc.stdout[-2000:])


class JavaRetainedChecks(unittest.TestCase):
    """Retained RTS checks on the B3 tree (default + -Xint; heavy once)."""

    def _run_retained(self, main: str, mode: str) -> str:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3ret-") as tmp:
            classes = _build_checks(Path(tmp), *_all_check_sources())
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

    def test_retained_heavy_default(self) -> None:
        for main in RETAINED_HEAVY:
            with self.subTest(main=main, mode="default"):
                out = self._run_retained(main, "default")
                self.assertIn("ok PerfThunkAllocB2Check", out)


class FlagSprawlGate(unittest.TestCase):
    """Zero new flags: the repo flag-sprawl gate passes on the B3 tree."""

    def test_flag_sprawl_check(self) -> None:
        # Sparse worktrees may not check out docs/reports (the registry
        # lives there); skip there, enforce in full checkouts. The
        # no-flag-reads leg in RegressionSourcePins runs everywhere.
        if not (ROOT / "docs/reports/flag-sprawl-registry.json").is_file():
            self.skipTest("flag-sprawl registry not checked out")
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "flag sprawl gate failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
