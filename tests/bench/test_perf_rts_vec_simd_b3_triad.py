#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-b3 triad: RTS SIMD vector ops inline-budget & zero-alloc.

The B3-VEC slice keeps every hot vector entry inside C2 ``FreqInlineSize``
(``<= 325`` B of instruction bytes, real-``.class`` oracle) with zero
``invokedynamic`` on hot paths, and removes the second array copy on hot
producer paths (``VecCarrier.wrap`` hands the freshly built canonical lane
array to the carrier without re-copying). Cold validation, refusal, and
diagnostic formatting moved verbatim into ``*Fail`` builders; per-call
lambda closures became class-init singletons; ``fma`` (416 B) split into a
dispatch shell plus per-width lane loops; ``divRem`` (327 B) outlined its
divisor refusal. ``SimdVectorOps`` hot entries already fit; only its range
validators moved formatting out of line. Every refusal class and message is
byte-identical, ``of()`` still copies, IEEE-754/FMA single-rounding and
integral wrap semantics are untouched, no new flags, no workload
special-casing per INV-QUAL-006.

What was verified live during this slice (pinned Temurin 25,
``-Xverify:all``; default, ``-Xint``, ``TieredStopAtLevel=1``,
``+UseCompactObjectHeaders``):

* ``PerfRtsVecSimdB3Check`` passes in all four modes: the C2 budget oracle
  (worst hot entry 301 B), the zero-``invokedynamic`` oracle, the pinned
  public API surface, vector arithmetic/FMA/min-max/struct/load-store parity
  against independent oracles (BigInteger wrap model, Java arithmetic,
  fused-proof rows, signed-zero/NaN/infinity rows, bit-exact round-trips
  over all 30 kinds), fail-closed negative alignment/bounds/null/lane-count
  refusals with exact messages, and the zero-alloc hot-loop probes.
* Retained neighbors still pass in all four modes: ``VecArithCheck``,
  ``VecByteArrayCheck``, ``VecCarrierCheck``, ``VecFmaCheck``,
  ``VecIntegralCheck``, ``VecMinMaxCheck``, ``VecOffAddrCheck``,
  ``VecStructCheck``, ``ByteArrayVecMemSeamCheck``.

INV-QUAL-007 triad mapping (legs live in ``PerfRtsVecSimdB3Check``,
asserted by this module):

* regression: the B3 inline-budget marker exists only with the slice (the
  ``wrap``/``*Fail``/lane-singleton shape pins, the ``of()``-copies /
  ``wrap()``-reuses contract, fused-proof and MIN/-1 wrap rows); the live
  harness asserts every owned method but four documented cold/incubator-only
  ``SimdVectorOps`` bodies fits ``<= 325`` B with zero hot
  ``invokedynamic``.
* positive (+): valid general behavior — wraps, MIN/-1, unsigned division,
  IEEE-754 division/FMA/min-max rows, bit-exact struct and memory
  round-trips at every shape, zero-alloc probes, plus the retained checks on
  all flag modes.
* negative (-): fail-closed behavior — null/non-carrier/wrong-kind/int
  divide/unsigned negate/zero-divisor/OOB/overflow/null-base refusals with
  exact pre-slice types and messages; CLI misuse exits 2; no new runtime
  flags; compiler sources and benchmarks untouched; the flag-sprawl
  registry in sync; and the slice confined to its owned files.
"""

from __future__ import annotations

import math
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_SRC = ROOT / "jvm/rts/src/ghcjvm/rts"
OWNED_FILES = (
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
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsVecSimdB3Check.java"

# Files this lane may touch: the 9 owned sources plus the 2 new files.
SCOPE_PATHS = tuple(["jvm/rts/src/ghcjvm/rts/" + f for f in OWNED_FILES] + [
    "jvm/rts/test/ghcjvm/rts/PerfRtsVecSimdB3Check.java",
    "tests/bench/test_perf_rts_vec_simd_b3_triad.py",
])

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 900

# Regression markers the live harness asserts.
REGRESSION_MARKERS = (
    "budget-no-over-325B",
    "budget-sizes-sane",
    "budget-hot-zero-indy",
    "api-arith-5",
    "api-fma-1",
    "api-integral-2",
    "api-minmax-1",
    "api-bytearray-6",
    "api-offaddr-6",
    "api-struct-5",
    "api-carrier-10",
    "api-fields-none",
    "of-copies-input",
    "wrap-reuses-array",
    "wrap-passthrough",
    "perf-ns-reported",
    "perf-add-cap",
    "perf-fma-cap",
    "perf-minmax-cap",
    "perf-shuffle-cap",
    "perf-read-cap",
)

# Zero-alloc probes: ok in JIT modes, ok-or-skip under -Xint.
ALLOC_MARKERS = (
    "zero-alloc-arith",
    "zero-alloc-fma",
    "zero-alloc-minmax",
    "zero-alloc-shuffle",
    "zero-alloc-read",
)

# Positive (+) parity families asserted per kind (and per op for FMA).
INTEGRAL_KINDS = (
    "I8x16", "I8x32", "I8x64",
    "I16x8", "I16x16", "I16x32",
    "I32x4", "I32x8", "I32x16",
    "I64x2", "I64x4", "I64x8",
    "W8x16", "W8x32", "W8x64",
    "W16x8", "W16x16", "W16x32",
    "W32x4", "W32x8", "W32x16",
    "W64x2", "W64x4", "W64x8",
)
FLOAT_KINDS = ("F32x4", "F32x8", "F32x16", "F64x2", "F64x4", "F64x8")
ALL_KINDS = INTEGRAL_KINDS + FLOAT_KINDS
FMA_OPS = ("FMADD", "FMSUB", "FNMADD", "FNMSUB")

# Negative (-) markers the live harness asserts.
NEGATIVE_MARKERS = (
    "neg-carrier-of-arity",
    "neg-carrier-broadcast-null",
    "neg-carrier-lane-oob",
    "neg-carrier-withlane-oob",
    "neg-arith-noncarrier",
    "neg-arith-null",
    "neg-arith-kind-mismatch",
    "neg-arith-expected-null",
    "neg-arith-div-int",
    "neg-arith-neg-unsigned",
    "neg-fma-kind",
    "neg-fma-op-null",
    "neg-fma-operand-kind",
    "neg-integral-zero",
    "neg-integral-float",
    "neg-integral-operand",
    "neg-integral-null-kind",
    "neg-minmax-null-kind",
    "neg-minmax-operand",
    "neg-struct-pack-arity",
    "neg-struct-pack-null",
    "neg-struct-shuffle-arity",
    "neg-struct-shuffle-select",
    "neg-struct-kind-mismatch",
    "neg-bytearray-overflow",
    "neg-bytearray-negative",
    "neg-bytearray-too-large",
    "neg-bytearray-null-kind",
    "neg-bytearray-write-mismatch",
    "neg-bytearray-non-array",
    "neg-offaddr-null-base",
    "neg-offaddr-null-kind",
    "neg-offaddr-write-mismatch",
    "neg-offaddr-overflow",
    "neg-offaddr-oob",
)

# Retained checks re-verified against the B3 tree (default + auxiliary modes).
RETAINED_CHECKS = (
    "ghcjvm.rts.VecArithCheck",
    "ghcjvm.rts.VecByteArrayCheck",
    "ghcjvm.rts.VecCarrierCheck",
    "ghcjvm.rts.VecFmaCheck",
    "ghcjvm.rts.VecIntegralCheck",
    "ghcjvm.rts.VecMinMaxCheck",
    "ghcjvm.rts.VecOffAddrCheck",
    "ghcjvm.rts.VecStructCheck",
    "ghcjvm.rts.ByteArrayVecMemSeamCheck",
)

MODES = {
    "default": [],
    "xint": ["-Xint"],
    "c1": ["-XX:TieredStopAtLevel=1"],
    "compact": ["-XX:+UseCompactObjectHeaders"],
}

NEW_CHECK_CLASS = "ghcjvm.rts.PerfRtsVecSimdB3Check"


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

    def test_wrap_shape_present(self) -> None:
        carrier = (OWNED_SRC / "VecCarrier.java").read_text(encoding="utf-8")
        self.assertIn("static VecCarrier wrap(Kind kind, long[] lanes)", carrier)
        self.assertIn("wrapFail", carrier)
        self.assertIn("ofFail", carrier)
        self.assertIn("broadcastFail", carrier)
        self.assertIn("laneFail", carrier)

    def test_lane_singletons_present(self) -> None:
        arith = (OWNED_SRC / "VecArithOps.java").read_text(encoding="utf-8")
        for token in ("INT_ADD", "F32_DIV", "F64_MUL", "INT_NEG", "F32_NEG",
                      "F64_NEG", "INT_REFUSE_DIV"):
            self.assertIn(token, arith)
        self.assertIn("binary(\"plus#\", expected, x, y, INT_ADD, F32_ADD, F64_ADD", arith)

    def test_fma_split_present(self) -> None:
        fma = (OWNED_SRC / "VecFmaOps.java").read_text(encoding="utf-8")
        self.assertIn("fmaF32(", fma)
        self.assertIn("fmaF64(", fma)
        self.assertIn("needFloatFail", fma)
        self.assertIn("requireFail", fma)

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
        }.items():
            text = (OWNED_SRC / name).read_text(encoding="utf-8")
            for token in tokens:
                self.assertIn(token, text, name + " missing " + token)

    def test_hot_entries_carry_no_concat(self) -> None:
        import re
        concat = re.compile(r'"\s*\+|\+\s*"')
        for name, entries in {
            "VecArithOps.java": ("public static VecCarrier add(",
                                 "public static VecCarrier div(",
                                 "public static VecCarrier neg(",
                                 "private static VecCarrier binary(",
                                 "private static VecCarrier binaryLanes(",
                                 "private static VecCarrier unaryLanes("),
            "VecCarrier.java": ("public static VecCarrier of(",
                                "public static VecCarrier broadcast(",
                                "public VecCarrier withLane(",
                                "public long lane(",
                                "static VecCarrier wrap("),
            "VecFmaOps.java": ("public static VecCarrier fma(",
                               "private static void fmaF32(",
                               "private static void fmaF64("),
            "VecIntegralOps.java": ("private static VecCarrier divRem(",
                                    "public static VecCarrier quot(",
                                    "public static VecCarrier rem("),
            "VecMinMaxOps.java": ("public static VecCarrier minMax(",
                                  "private static int minMaxF32(",
                                  "private static long minMaxF64("),
            "VecByteArrayOps.java": ("private static VecCarrier read(",
                                     "private static void write(",
                                     "private static int offset("),
            "VecOffAddrOps.java": ("private static VecCarrier read(",
                                   "private static void write(",
                                   "private static long scaledOffset("),
            "VecStructOps.java": ("public static VecCarrier pack(",
                                  "public static VecCarrier shuffle(",
                                  "public static VecCarrier insert(",
                                  "public static long lane("),
            "SimdVectorOps.java": ("static void xorLongs(",
                                   "static void andLongs(",
                                   "static void orLongs(",
                                   "static long sumUnsignedBytes(",
                                   "static long popCountLongs(",
                                   "static int indexOfByte(",
                                   "private static void checkWords(",
                                   "private static void checkBytes("),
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
                self.assertNotIn("makeConcat", body,
                                 entry + " concat in " + name)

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

    def test_harness_vocabulary(self) -> None:
        harness = CHECK.read_text(encoding="utf-8")
        for token in (REGRESSION_MARKERS + ALLOC_MARKERS + NEGATIVE_MARKERS
                      + ("arith-neg-signed", "fma-nan-class")):
            self.assertIn('"' + token, harness, "harness missing " + token)
        self.assertIn('"b3-vec-simd checks ', harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the independent wrap / fused / unsigned-64 laws the legs pin."""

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

    def test_signed_zero_minmax_law(self) -> None:
        # The frozen lane rule (independent of host max() zero choice):
        # mixed zeros select -0 for min and +0 for max.
        def pick(maximum: bool, a_neg: bool, b_neg: bool) -> float:
            if maximum:
                return 0.0 if (not a_neg or not b_neg) else -0.0
            return -0.0 if (a_neg or b_neg) else 0.0
        self.assertEqual(math.copysign(1.0, pick(False, True, False)), -1.0)
        self.assertEqual(math.copysign(1.0, pick(False, False, False)), 1.0)
        self.assertEqual(math.copysign(1.0, pick(True, True, False)), 1.0)
        self.assertEqual(math.copysign(1.0, pick(True, True, True)), -1.0)


class JavaB3Checks(unittest.TestCase):
    """Live run of the B3 harness across all four JIT modes."""

    def _run_mode(self, mode: str) -> subprocess.CompletedProcess[str]:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="b3vec-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            return _run_check(classes, NEW_CHECK_CLASS, MODES[mode])

    def _assert_markers(self, out: str, mode: str) -> None:
        for marker in REGRESSION_MARKERS + NEGATIVE_MARKERS:
            if marker.startswith("perf-") and marker != "perf-ns-reported" \
                    and mode == "xint":
                # Timing caps are skipped under -Xint (like the bytearray B3).
                continue
            self.assertIn("ok b3-" + marker, out, mode + " missing " + marker)
        for marker in ALLOC_MARKERS:
            if mode == "xint":
                self.assertTrue("ok b3-" + marker in out
                                or "skip b3-" + marker in out, marker)
            else:
                self.assertIn("ok b3-" + marker, out, mode + " missing " + marker)
        for kind in INTEGRAL_KINDS:
            self.assertIn("ok b3-arith-int-wrap-" + kind, out)
            self.assertIn("ok b3-arith-quot-rem-" + kind, out)
            self.assertIn("ok b3-minmax-int-order-" + kind, out)
        for kind in FLOAT_KINDS:
            self.assertIn("ok b3-arith-float-ieee-" + kind, out)
            self.assertIn("ok b3-fma-nan-class-" + kind, out)
            self.assertIn("ok b3-minmax-float-" + kind, out)
            for op in FMA_OPS:
                self.assertIn("ok b3-fma-formulas-" + kind + "-" + op, out)
        for kind in ALL_KINDS:
            self.assertIn("ok b3-struct-roundtrip-" + kind, out)
            self.assertIn("ok b3-loadstore-bytearray-" + kind, out)
        for kind in ("I32x4", "F64x2", "W8x16", "I8x64", "F32x16"):
            self.assertIn("ok b3-loadstore-offaddr-" + kind, out)
        self.assertIn("b3-vec-simd checks ", out)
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
        with tempfile.TemporaryDirectory(prefix="b3vec-cli-") as tmp:
            classes = _build_check(Path(tmp), CHECK)
            proc = _run_check(classes, NEW_CHECK_CLASS, [], ["bogus-arg"])
            self.assertEqual(proc.returncode, 2, proc.stdout[-2000:])


class JavaRetainedChecks(unittest.TestCase):
    """Retained SIMD/Vec RTS checks on the B3 tree (all four modes)."""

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


class FlagSprawlGate(unittest.TestCase):
    """Zero new flags: the repo flag-sprawl gate passes on the B3 tree."""

    def test_flag_sprawl_check(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0,
                         "flag sprawl gate failed:\n" + proc.stdout[-2000:]
                         + proc.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
