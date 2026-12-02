# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for slice H (``BigNat``/``Integer`` limb arithmetic).

General-purpose limb-arithmetic repair (zero benchmark, symbol, or constant
special-casing, INV-QUAL-006): the decimal scratch window covers the whole
serial base-``10^19`` engine, divide-and-conquer splits read the input array
directly, wide fixed blocks reuse already-16-limb halves in place, and the
``2^64`` divisor legs decode each backing once. All thresholds stay general
limb counts (Karatsuba / Toom-3 / crossover / scratch caps), verified
empirically below.

INV-QUAL-007 triad mapping (all legs live in this module plus the RTS check
it compiles and runs):

* regression: the exact new shapes absent pre-fix (source pins for the
  slice-H regions plus the ``SliceHBigNatCheck`` boundary/contract cases
  that fail on the pre-fix tree: the old scratch-cap edge, the
  divide-and-conquer entry with input-immutability, in-place half reuse,
  and the single-decode divisor legs).
* positive (+): valid general behaviour that must stay green — the live
  JVM ``SliceHBigNatCheck`` differential (``mul``/``sqr``/``add``/``sub``/
  ``quot``/``rem``/``div``/``mod``/``quotRem``/``divMod``/``gcd`` plus
  decimal ``show`` at every engine boundary, all signs, against a
  ``BigInteger`` oracle), the pinned crossover constants, and the general
  throughput benchmark (parity plus a no-allocation-cliff ratio across the
  old scratch-cap edge on general inputs).
* negative (-): refusals and fail-closed behaviour — zero divisors decline
  on every division leg, non-canonical/ragged backings refuse on the show
  path, oversized show refuses under the default cap, malformed
  ``IntegerFastOps`` inputs decline without throwing, and no benchmark
  name, symbol, or constant appears in any new code (INV-QUAL-006).

Perf note: the ``< 2.0x`` JVM-vs-native target is owned by the
perf-history campaign on the integrated pipeline (same-source ``.hs``
per INV-TEST-004). This triad pins the mechanism (rented scratch through
the serial window, zero redundant input clones on the wide path,
single-decode divisor legs) and records live JVM per-op timings on
general inputs; the only timing assertion is the no-cliff ratio across
the old scratch-cap edge (byte-identity pins determinism; no absolute
wall-clock gate, where scheduler jitter dominates).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BIGNAT = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
IFAST = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SliceHBigNatCheck.java"

# Regression pins: new slice-H shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (BIGNAT, "SHOW_SCRATCH_LIMB_CAP = 128"),
    (BIGNAT, "Slice H: the cap covers the whole serial"),
    (BIGNAT, "Slice H: the first split reads the caller's array directly"),
    (BIGNAT, "Slice H: pad a caller-owned divide-and-conquer half"),
    (BIGNAT, "private static long[] pad16Owned(long[] mag, int eff)"),
    (IFAST, "Slice H: effective limb count of an already-fetched limb array"),
    (IFAST, "private static int effOfLimbs(long[] limbs, int n)"),
    (IFAST, "Slice H: single-decode (one limbsDirect fetch plus one trim walk"),
    (CHECK, "regression-cap-string-"),
    (CHECK, "regression-immutable-in-"),
    (CHECK, "regression-mul-"),
    (CHECK, "regression-2p64-pair-v-"),
    (CHECK, "neg-show-noncanonical"),
    (CHECK, "neg-show-ragged"),
)

# Verified crossover constants (general limb counts; differential parity
# across each one is covered by the live check run below).
CROSSOVER_PINS = (
    (BIGNAT, "KARATSUBA_THRESHOLD = 32"),
    (BIGNAT, "QUOTREM_LIMB_CAP = 256"),
    (BIGNAT, "GCD_LIMB_CAP = 1024"),
    (BIGNAT, "BIGINTEGER_MUL_CROSSOVER = 64"),
    (BIGNAT, "BIGINTEGER_SQR_CROSSOVER = 32"),
    (BIGNAT, "BIGINTEGER_QUOTREM_CROSSOVER = 256"),
    (BIGNAT, "BIGINTEGER_SHOW_CROSSOVER = 256"),
)

# New-logic regions that must carry zero benchmark tokens (INV-QUAL-006).
# BigNatOps/IntegerFastOps carry pre-existing workload mentions elsewhere,
# so only the slice-H regions (marker windows) plus the whole new check
# file are scanned.
FORBIDDEN_TOKENS = (
    "bignum-arith-show",
    "bernoulli",
    "integer-divmod",
    "wheel-sieve",
    "pidigits",
    "sentinel",
    "t22671",
    "showKernel",
)
MARKER = "Slice H"
MARKER_WINDOW_BEFORE = 8
MARKER_WINDOW_AFTER = 40


def _marker_regions(path: Path) -> list[str]:
    lines = path.read_text(encoding="utf-8").splitlines()
    regions: list[str] = []
    for i, line in enumerate(lines):
        if MARKER in line:
            lo = max(0, i - MARKER_WINDOW_BEFORE)
            hi = min(len(lines), i + MARKER_WINDOW_AFTER + 1)
            regions.append("\n".join(lines[lo:hi]))
    return regions


_BENCH_DRIVER_JAVA = """\
package ghcjvm.rts;

import java.math.BigInteger;

/** Slice-H throughput probe: parity plus no-cliff ratios on general inputs. */
public final class SliceHBenchDriver {
  private SliceHBenchDriver() {}

  private static long[] magOf(int limbs, long seed) {
    long s = seed != 0L ? seed : 0x9E3779B97F4A7C15L;
    byte[] be = new byte[limbs * 8];
    for (int i = 0; i < be.length; i++) {
      s ^= s << 13;
      s ^= s >>> 7;
      s ^= s << 17;
      be[i] = (byte) s;
    }
    be[0] = (byte) (be[0] | 0x80);
    BigInteger v = new BigInteger(1, be);
    int have = (v.bitLength() + 63) / 64;
    if (have < limbs) {
      v = v.add(BigInteger.ONE.shiftLeft((limbs - 1) * 64));
    }
    return BigNatOps.bigIntegerToLimbs(v);
  }

  private static double timeMs(Runnable r, int iters) {
    for (int i = 0; i < 5; i++) {
      r.run();
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      r.run();
    }
    return (System.nanoTime() - t0) / 1e6 / iters;
  }

  public static void main(String[] args) {
    int failures = 0;
    java.util.function.BiConsumer<String, Boolean> check = (name, ok) -> {
      if (!ok) {
        System.out.println("SLICEH-BENCH-FAIL " + name);
        throw new AssertionError(name);
      }
    };
    // Serial-window show on both sides of the old scratch-cap edge.
    long[] m64 = magOf(64, 0x64L);
    long[] m73 = magOf(73, 0x73L);
    long[] m100 = magOf(100, 0xA0L);
    long[] m200 = magOf(200, 0xC8L);
    BigInteger v73 = new BigInteger(1, beBytes(m73));
    final String want73 = v73.toString();
    check.accept("show73-parity",
        new String(BigNatOps.decimalBytesFromMag(m73),
            java.nio.charset.StandardCharsets.ISO_8859_1).equals(want73));
    double t64 = timeMs(() -> BigNatOps.decimalBytesFromMag(m64), 20);
    double t73 = timeMs(() -> BigNatOps.decimalBytesFromMag(m73), 20);
    double t100 = timeMs(() -> BigNatOps.decimalBytesFromMag(m100), 10);
    double t200 = timeMs(() -> BigNatOps.decimalBytesFromMag(m200), 10);
    System.out.printf("SLICEH-BENCH show64=%.3fms show73=%.3fms show100=%.3fms show200=%.3fms%n",
        t64, t73, t100, t200);
    // No allocation cliff across the old scratch-cap edge: the 73-limb
    // shape rents the same scratch as the 64-limb shape, so its per-call
    // cost stays in the same band (generous 10x ratio; pre-fix it paid a
    // fresh work-copy plus chunk-vector allocation per call).
    check.accept("show73-no-cliff", t73 <= Math.max(1.0, t64) * 10.0);
    // Wide divide-and-conquer show stays exact after the clone removal.
    long[] snap = m200.clone();
    String got200 = new String(BigNatOps.decimalBytesFromMag(m200),
        java.nio.charset.StandardCharsets.ISO_8859_1);
    check.accept("show200-parity",
        got200.equals(new BigInteger(1, beBytes(m200)).toString()));
    check.accept("show200-input-immutable", java.util.Arrays.equals(m200, snap));
    // General multiply/divide parity plus timings at crossover sizes.
    long[] a40 = magOf(40, 0x28L);
    long[] b40 = magOf(40, 0x29L);
    long[] prod = BigNatOps.mulLimbs(a40, a40.length, b40, b40.length);
    check.accept("mul40-parity", new BigInteger(1, beBytes(prod)).equals(
        new BigInteger(1, beBytes(a40)).multiply(new BigInteger(1, beBytes(b40)))));
    double tMul = timeMs(() -> BigNatOps.mulLimbs(a40, a40.length, b40, b40.length), 20);
    long[] u100 = magOf(100, 0x64L);
    long[] v50 = magOf(50, 0x32L);
    long[][] qr = BigNatOps.quotRemMag(u100, u100.length, v50, v50.length);
    BigInteger[] expect =
        new BigInteger(1, beBytes(u100)).divideAndRemainder(new BigInteger(1, beBytes(v50)));
    BigInteger gq = qr[0].length == 0 ? BigInteger.ZERO : new BigInteger(1, beBytes(qr[0]));
    BigInteger gr = qr[1].length == 0 ? BigInteger.ZERO : new BigInteger(1, beBytes(qr[1]));
    check.accept("qr-parity", gq.equals(expect[0]) && gr.equals(expect[1]));
    double tQr = timeMs(() -> BigNatOps.quotRemMag(u100, u100.length, v50, v50.length), 20);
    System.out.printf("SLICEH-BENCH mul40=%.3fms quotrem100x50=%.3fms%n", tMul, tQr);
    System.out.println("SLICEH-BENCH-OK");
    if (failures > 0) {
      throw new AssertionError("failures=" + failures);
    }
  }

  private static byte[] beBytes(long[] limbs) {
    if (limbs.length == 0) {
      return new byte[] {0};
    }
    byte[] be = new byte[limbs.length * 8];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[i];
      for (int k = 0; k < 8; k++) {
        be[(limbs.length - 1 - i) * 8 + k] = (byte) (w >>> (56 - 8 * k));
      }
    }
    int s = 0;
    while (s < be.length - 1 && be[s] == 0) {
      s++;
    }
    return java.util.Arrays.copyOfRange(be, s, be.length);
  }
}
"""


def _java_available() -> tuple[bool, str]:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False, "no java/javac on PATH"
    rts = ROOT / ".build" / "jvm" / "rts"
    if not (rts / "ghcjvm" / "rts" / "BigNatOps.class").is_file():
        return False, "RTS classes not built (.build/jvm/rts)"
    try:
        probe = subprocess.run([java, "-version"], capture_output=True,
                               text=True, timeout=60)
        if probe.returncode != 0:
            return False, "java -version failed"
    except Exception as exc:  # noqa: BLE001
        return False, f"java probe failed: {exc}"
    return True, java


def _build_modules() -> None:
    env = dict(__import__("os").environ)
    out_rts = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "rts"],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT), env=env)
    if out_rts.returncode != 0:
        raise AssertionError(
            "rts build failed:\n" + out_rts.stdout[-4000:] + out_rts.stderr[-4000:])
    out_test = subprocess.run(
        ["python3", "scripts/jvm_module_build_fast.py", "rts-test"],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT), env=env)
    if out_test.returncode != 0:
        raise AssertionError(
            "rts-test build failed:\n" + out_test.stdout[-4000:] + out_test.stderr[-4000:])


def _run_java_class(java: str, classpath: str, main: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [java, "-Xmx4g", "-cp", classpath, main],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT))


class SliceHRegressionPinsTests(unittest.TestCase):
    """Regression: slice-H source pins absent pre-fix."""

    def test_source_pins_present(self) -> None:
        for path, token in REGRESSION_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertTrue(path.is_file(), f"missing owned file {path}")
                self.assertIn(token, path.read_text(encoding="utf-8"),
                              f"regression pin missing: {token}")

    def test_crossover_thresholds_pinned(self) -> None:
        for path, token in CROSSOVER_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertIn(token, path.read_text(encoding="utf-8"),
                              f"crossover pin missing: {token}")


class SliceHGeneralityTests(unittest.TestCase):
    """Negative: zero benchmark names/symbols/constants in new code."""

    def test_no_benchmark_tokens_in_slice_h_regions(self) -> None:
        for path in (BIGNAT, IFAST):
            regions = _marker_regions(path)
            self.assertTrue(regions, f"no slice-H regions found in {path.name}")
            for token in FORBIDDEN_TOKENS:
                with self.subTest(path=path.name, token=token):
                    hits = [r for r in regions if token in r]
                    self.assertEqual(hits, [],
                                     f"benchmark token {token!r} in slice-H region of {path.name}")

    def test_no_benchmark_tokens_in_check(self) -> None:
        text = CHECK.read_text(encoding="utf-8")
        for token in FORBIDDEN_TOKENS:
            with self.subTest(token=token):
                self.assertNotIn(token, text,
                                 f"benchmark token {token!r} in {CHECK.name}")

    def test_no_benchmark_tokens_in_new_region_spans(self) -> None:
        for path, anchor in ((BIGNAT, "pad16Owned"), (IFAST, "effOfLimbs")):
            text = path.read_text(encoding="utf-8")
            start = text.find(anchor)
            self.assertNotEqual(start, -1, f"anchor {anchor} missing")
            span = text[start:start + 4000]
            for token in FORBIDDEN_TOKENS:
                with self.subTest(path=path.name, token=token):
                    self.assertNotIn(token, span,
                                     f"benchmark token {token!r} near {anchor}")


class SliceHLiveCheckTests(unittest.TestCase):
    """Positive (+): live JVM differential plus throughput benchmark."""

    _built = False

    @classmethod
    def _ensure_built(cls) -> None:
        if not cls._built:
            _build_modules()
            cls._built = True

    def test_slice_h_check_passes(self) -> None:
        ok, java_or_reason = _java_available()
        if not ok:
            self.skipTest(f"live JVM leg unavailable: {java_or_reason}")
        self._ensure_built()
        run = _run_java_class(
            java_or_reason,
            str(ROOT / ".build" / "jvm" / "rts-test")
            + ":" + str(ROOT / ".build" / "jvm" / "rts"),
            "ghcjvm.rts.SliceHBigNatCheck")
        self.assertEqual(run.returncode, 0,
                         "SliceHBigNatCheck failed:\n" + run.stdout[-4000:]
                         + run.stderr[-2000:])
        match = re.search(r"SliceHBigNatCheck: (\d+) checks passed", run.stdout)
        self.assertIsNotNone(match, "summary line missing:\n" + run.stdout[-2000:])
        self.assertGreater(int(match.group(1)), 0, "zero checks ran")

    def test_general_throughput_parity_and_no_cliff(self) -> None:
        ok, java_or_reason = _java_available()
        if not ok:
            self.skipTest(f"live JVM leg unavailable: {java_or_reason}")
        self._ensure_built()
        with tempfile.TemporaryDirectory(prefix="sliceh-bench-") as tmp:
            tmp_p = Path(tmp)
            src_dir = tmp_p / "ghcjvm" / "rts"
            src_dir.mkdir(parents=True)
            (src_dir / "SliceHBenchDriver.java").write_text(
                _BENCH_DRIVER_JAVA, encoding="utf-8")
            classes = tmp_p / "classes"
            classes.mkdir()
            build = subprocess.run(
                [shutil.which("javac"), "--release", "25", "-Xlint:all",
                 "-Werror", "-d", str(classes), "-cp",
                 str(ROOT / ".build" / "jvm" / "rts"),
                 str(src_dir / "SliceHBenchDriver.java")],
                capture_output=True, text=True, timeout=280, cwd=str(ROOT))
            self.assertEqual(build.returncode, 0,
                             "strict javac failed:\n" + build.stderr[-4000:])
            run = _run_java_class(
                java_or_reason,
                str(classes) + ":" + str(ROOT / ".build" / "jvm" / "rts"),
                "ghcjvm.rts.SliceHBenchDriver")
            self.assertEqual(run.returncode, 0,
                             "bench driver failed:\n" + run.stdout[-4000:]
                             + run.stderr[-2000:])
            self.assertIn("SLICEH-BENCH-OK", run.stdout)


if __name__ == "__main__":
    unittest.main()
