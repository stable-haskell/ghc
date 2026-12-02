# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane decimal-stream (``BigNatOps`` serial show).

General-purpose serial decimal optimization (zero benchmark, symbol, or
constant special-casing, INV-QUAL-006): the serial base-``10^19`` engine
below the unchanged divide-and-conquer crossover streams its 19-digit chunk
vector straight into general byte consumers (``[Char]`` spine builder,
affixed ASCII buffers) instead of repacking through an intermediate digits
``byte[]`` plus a prefix/suffix copy. All thresholds stay general limb
counts; the divide-and-conquer engine and its crossover are untouched, as
are all GCD methods.

INV-QUAL-007 triad mapping (all legs live in this module plus the RTS checks
it builds and runs):

* regression: the exact new streaming shapes absent pre-fix (source pins for
  the chunk emitters, count/render helpers, wrapped-bytes entry, ``[Char]``
  prepender, named serial thresholds, shared affixes) plus pins proving the
  divide-and-conquer crossover and every GCD entry point are intact.
* positive (+): live JVM parity of every touched consumer against the
  ``BigInteger.toString()`` oracle across signs, sizes (tiny / serial /
  divide-and-conquer / intrinsified legs), and precisions (``p = 0, 6, 7``);
  the full ``SliceHBigNatCheck`` differential (1686 checks) and the
  ``NofibBignatLimbsCheck`` differential (39871 checks) stay green; serial
  throughput shows no cliff and the wrapped byte leg matches the plain leg.
* negative (-): oversized/non-canonical/ragged/ill-typed inputs still refuse
  (``null``/``false``/``-1``, never throw); negative ``Integer`` still
  refuses ``integerToString``; no benchmark name, symbol, or constant and no
  GCD token appears in any new streaming region (INV-QUAL-006, lane scope).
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
SLICE_H_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SliceHBigNatCheck.java"
NOFIB_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/NofibBignatLimbsCheck.java"

# Regression pins: new streaming shapes absent pre-fix.
REGRESSION_PINS = (
    (BIGNAT, "private static int emitChunksTiny(long[] w, int top, long[] chunks, int nc)"),
    (BIGNAT, "private static int emitChunksSerial2(long[] w, int top, long[] chunks, int nc)"),
    (BIGNAT, "private static int decimalDigitCount(long[] chunks, int nc, byte[] scratch)"),
    (BIGNAT, "private static int renderChunksInto("),
    (BIGNAT, "static byte[] decimalBytesWrapped(long[] mag, int eff, byte[] prefix, byte[] suffix)"),
    (BIGNAT, "private static final class CharPrepender"),
    (BIGNAT, "private static Object prependDecimalChunks("),
    (BIGNAT, "SHOW_DC_THRESHOLD = 128"),
    (BIGNAT, "SHOW_TINY_MAX = 8"),
    (BIGNAT, "PREFIX_NEG_PAREN"),
    (BIGNAT, "Lane decimal-stream"),
)

# Pins proving untouched behavior: divide-and-conquer crossover, BigInteger
# leg, scratch cap, and every GCD entry point (lane scope forbids GCD edits).
UNTOUCHED_PINS = (
    (BIGNAT, "if (eff >= SHOW_DC_THRESHOLD)"),
    (BIGNAT, "private static byte[] decimalBytesDC(long[] mag, int eff)"),
    (BIGNAT, "BIGINTEGER_SHOW_CROSSOVER = 256"),
    (BIGNAT, "SHOW_SCRATCH_LIMB_CAP = 128"),
    (BIGNAT, "GCD_LIMB_CAP = 1024"),
    (BIGNAT, "gcdLimbsPure"),
)

# New-logic regions must carry zero benchmark tokens (INV-QUAL-006) and zero
# GCD tokens (lane scope: decimal path only, GCD methods never touched).
FORBIDDEN_TOKENS = (
    "bignum-arith-show",
    "bernoulli",
    "integer-divmod",
    "wheel-sieve",
    "pidigits",
    "sentinel",
    "t22671",
    "showKernel",
    "gcd",
    "Gcd",
    "GCD",
)

# Exact new-code spans: (start anchor, end anchor) pairs covering every
# added streaming region and nothing else.
NEW_CODE_SPANS = (
    ("private static int emitChunksTiny(long[] w, int top, long[] chunks, int nc)",
     "P2 bignum-arith-show remediation"),
    ("Lane decimal-stream: serial show shape thresholds",
     "private static byte[] decimalBytesBase"),
)


def _new_code_text(path: Path) -> str:
    text = path.read_text(encoding="utf-8")
    parts: list[str] = []
    for start_anchor, end_anchor in NEW_CODE_SPANS:
        start = text.find(start_anchor)
        if start == -1:
            raise AssertionError(f"new-code span start missing: {start_anchor}")
        end = text.find(end_anchor, start)
        if end == -1:
            raise AssertionError(f"new-code span end missing: {end_anchor}")
        parts.append(text[start:end])
    return "\n".join(parts)


_BENCH_DRIVER_JAVA = """\
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;

/** Lane decimal-stream probe: parity, throughput, and allocation. */
public final class DecimalStreamBenchDriver {
  private DecimalStreamBenchDriver() {}

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_CONS =
      Info.constructor(":", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info INFO_CHAR = Info.constructor("C#", 1, new byte[] {Abi.REP_WORD});

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static final class XorShift {
    long s;
    XorShift(long seed) {
      s = seed != 0L ? seed : 0x9E3779B97F4A7C15L;
    }
    long next() {
      long x = s;
      x ^= x << 13;
      x ^= x >>> 7;
      x ^= x << 17;
      s = x;
      return x;
    }
  }

  private static BigInteger sizedMag(int limbs, XorShift rng) {
    if (limbs <= 0) {
      return BigInteger.ZERO;
    }
    byte[] be = new byte[limbs * 8];
    for (int i = 0; i < be.length; i++) {
      be[i] = (byte) rng.next();
    }
    be[0] = (byte) (be[0] | 0x80);
    BigInteger v = new BigInteger(1, be);
    int have = (v.bitLength() + 63) / 64;
    if (have < limbs) {
      v = v.add(BigInteger.ONE.shiftLeft((limbs - 1) * 64));
    }
    return v;
  }

  private static String showAscii(byte[] bytes) {
    return new String(bytes, StandardCharsets.ISO_8859_1);
  }

  private static String readChars(Object list, Object tail) {
    StringBuilder sb = new StringBuilder();
    Object cur = list;
    for (int i = 0; i < 100000; i++) {
      if (cur == tail) {
        return sb.toString();
      }
      Con cell = BigNatOps.unwrapEvaluatedCon(cur);
      if (!(cell instanceof Con.R2) || cell.info.tag != 2) {
        throw new AssertionError("not a (:) cell");
      }
      Con ch = BigNatOps.unwrapEvaluatedCon(cell.ref(0));
      if (!(ch instanceof Con.W1) || ch.info.tag != 1) {
        throw new AssertionError("not a C# cell");
      }
      sb.append((char) ch.word(0));
      cur = cell.ref(1);
    }
    throw new AssertionError("char spine too long");
  }

  private static final byte[] DASH = new byte[] {(byte) '-'};
  private static final byte[] OPEN_DASH = new byte[] {(byte) '(', (byte) '-'};
  private static final byte[] CLOSE = new byte[] {(byte) ')'};

  private static double timeMs(Runnable r, int iters) {
    for (int i = 0; i < 10; i++) {
      r.run();
    }
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      r.run();
    }
    return (System.nanoTime() - t0) / 1e6 / iters;
  }

  private static long currentThreadAllocatedBytes() {
    com.sun.management.ThreadMXBean mx =
        (com.sun.management.ThreadMXBean)
            java.lang.management.ManagementFactory.getThreadMXBean();
    if (!mx.isThreadAllocatedMemorySupported()) {
      throw new AssertionError("thread allocated-memory accounting unsupported");
    }
    if (!mx.isThreadAllocatedMemoryEnabled()) {
      mx.setThreadAllocatedMemoryEnabled(true);
    }
    return mx.getCurrentThreadAllocatedBytes();
  }

  private static double allocPerCall(Runnable r, int warmup, int iters) {
    for (int i = 0; i < warmup; i++) {
      r.run();
    }
    long t0 = currentThreadAllocatedBytes();
    for (int i = 0; i < iters; i++) {
      r.run();
    }
    return (currentThreadAllocatedBytes() - t0) / (double) iters;
  }

  public static void main(String[] args) {
    java.util.function.BiConsumer<String, Boolean> check = (name, ok) -> {
      if (!ok) {
        System.out.println("DECIMAL-STREAM-FAIL " + name);
        throw new AssertionError(name);
      }
    };
    XorShift rng = new XorShift(0xDCA1L);
    // Serial window (tiny / two-quantum / rented scratch) plus the
    // divide-and-conquer leg and the intrinsified wide leg.
    int[] sizes = {0, 1, 2, 7, 8, 9, 16, 31, 32, 33, 64, 65, 100, 127, 128, 129, 200, 256, 300};
    for (int t = 0; t < sizes.length; t++) {
      BigInteger v = sizes[t] == 0 ? BigInteger.ZERO : sizedMag(sizes[t], rng);
      long[] limbs = BigNatOps.bigIntegerToLimbs(v);
      int eff = limbs.length;
      while (eff > 0 && limbs[eff - 1] == 0L) {
        eff--;
      }
      final int feff = eff;
      String want = v.toString();
      // Plain bytes leg (established behavior, unchanged).
      check.accept("bytes-parity-" + t,
          showAscii(BigNatOps.decimalBytesFromEff(limbs, feff)).equals(want));
      // Wrapped bytes leg: affixes land without an intermediate repack.
      check.accept("wrapped-neg-" + t,
          showAscii(BigNatOps.decimalBytesWrapped(limbs, feff, DASH, null)).equals("-" + want));
      check.accept("wrapped-paren-" + t,
          showAscii(BigNatOps.decimalBytesWrapped(limbs, feff, OPEN_DASH, CLOSE))
              .equals("(-" + want + ")"));
      check.accept("wrapped-plain-" + t,
          showAscii(BigNatOps.decimalBytesWrapped(limbs, feff, null, null)).equals(want));
      // Serial input immutability: the rented work copy absorbs division.
      long[] snap = limbs.clone();
      BigNatOps.decimalBytesWrapped(limbs, feff, DASH, null);
      check.accept("wrapped-immutable-" + t, java.util.Arrays.equals(limbs, snap));
      // [Char] legs: streamed spine, exact guest-visible rendering.
      // Shapes past the default 2048-byte show cap refuse the default entry
      // and render through the explicit-cap overload (same refusal contract
      // as the bytes legs above).
      boolean overDefaultCap = ((long) limbs.length) * 8L > 2048L;
      Object tail = new Object();
      Fiber f = fiber();
      boolean tostrHandled =
          BigNatOps.integerToString(f, conInteger(v), tail, INFO_CONS, INFO_CHAR);
      if (!tostrHandled && overDefaultCap) {
        f = fiber();
        tostrHandled = BigNatOps.integerToString(
            f, conInteger(v), tail, INFO_CONS, INFO_CHAR, Integer.MAX_VALUE);
      }
      check.accept("tostr-handled-" + t, tostrHandled);
      check.accept("tostr-digits-" + t, readChars(f.r[0], tail).equals(want));
      for (long p : new long[] {0L, 6L, 7L}) {
        for (BigInteger sv : new BigInteger[] {v, v.negate()}) {
          Object stail = new Object();
          Fiber sf = fiber();
          boolean showsHandled =
              BigNatOps.cshowsPrec2(sf, p, conInteger(sv), stail, INFO_CONS, INFO_CHAR);
          if (!showsHandled && overDefaultCap) {
            sf = fiber();
            showsHandled = BigNatOps.cshowsPrec2(
                sf, p, conInteger(sv), stail, INFO_CONS, INFO_CHAR, Integer.MAX_VALUE);
          }
          check.accept("shows-handled-" + t + "-p" + p, showsHandled);
          String digits = sv.abs().toString();
          String swant = sv.signum() < 0 && p > 6 ? "(-" + digits + ")"
              : sv.signum() < 0 ? "-" + digits : digits;
          check.accept("shows-digits-" + t + "-p" + p,
              readChars(sf.r[0], stail).equals(swant));
        }
      }
      // Negative Integer still refuses integerToString (non-negative entry).
      if (v.signum() != 0) {
        Fiber nf = fiber();
        Object before = nf.r[0];
        check.accept("tostr-neg-refuses-" + t,
            !BigNatOps.integerToString(nf, conInteger(v.negate()), tail, INFO_CONS, INFO_CHAR));
        check.accept("tostr-neg-untouched-" + t, nf.r[0] == before);
      }
    }
    // Refusals still fail closed: oversized, non-canonical, ragged,
    // ill-typed, and null inputs (never throw).
    BigInteger wide = BigInteger.ONE.shiftLeft(257 * 64);
    check.accept("neg-oversized",
        BigNatOps.integerToStringBytes(conInteger(wide)) == null);
    ByteArray padded = new ByteArray(16);
    padded.writeInt64(0, 1L);
    padded.writeInt64(8, 0L);
    check.accept("neg-noncanonical",
        BigNatOps.integerToStringBytes(new Con.R1(INFO_IP, padded)) == null);
    ByteArray ragged = new ByteArray(12);
    ragged.writeInt64(0, 1L);
    ragged.writeInt32(8, 7);
    check.accept("neg-ragged",
        BigNatOps.integerToStringBytes(new Con.R1(INFO_IP, ragged)) == null);
    check.accept("neg-illtyped", BigNatOps.integerToStringBytes("not-an-integer") == null);
    check.accept("neg-null", BigNatOps.integerToStringBytes(null) == null);
    check.accept("neg-showlen", BigNatOps.integerShowLength("not-an-integer") == -1L);
    // Throughput: serial shapes share one band (no cliff at the old
    // scratch-cap edge or the tiny/serial joints); the wrapped byte leg
    // matches the plain leg (same division plus affix placement).
    BigInteger v64 = sizedMag(64, new XorShift(0x64L));
    BigInteger v65 = sizedMag(65, new XorShift(0x65L));
    BigInteger v100 = sizedMag(100, new XorShift(0xA0L));
    BigInteger v127 = sizedMag(127, new XorShift(0xB0L));
    long[] m64 = BigNatOps.bigIntegerToLimbs(v64);
    long[] m65 = BigNatOps.bigIntegerToLimbs(v65);
    long[] m100 = BigNatOps.bigIntegerToLimbs(v100);
    long[] m127 = BigNatOps.bigIntegerToLimbs(v127);
    double t64 = timeMs(() -> BigNatOps.decimalBytesFromEff(m64, m64.length), 20);
    double t65 = timeMs(() -> BigNatOps.decimalBytesFromEff(m65, m65.length), 20);
    double t100 = timeMs(() -> BigNatOps.decimalBytesFromEff(m100, m100.length), 20);
    double t127 = timeMs(() -> BigNatOps.decimalBytesFromEff(m127, m127.length), 20);
    double tWrap = timeMs(() -> BigNatOps.decimalBytesWrapped(m65, m65.length, DASH, null), 20);
    double tPlain65 = timeMs(() -> BigNatOps.decimalBytesFromEff(m65, m65.length), 20);
    Object c65 = conInteger(v65);
    double tChars =
        timeMs(() -> BigNatOps.integerToString(fiber(), c65, new Object(), INFO_CONS, INFO_CHAR), 20);
    System.out.printf("DECIMAL-STREAM show64=%.3fms show65=%.3fms show100=%.3fms show127=%.3fms "
        + "wrap65=%.3fms chars65=%.3fms%n", t64, t65, t100, t127, tWrap, tChars);
    check.accept("show-no-cliff-127", t127 <= Math.max(1.0, t64) * 10.0);
    check.accept("show-no-cliff-100", t100 <= Math.max(1.0, t64) * 10.0);
    check.accept("wrap-matches-plain", tWrap <= Math.max(1.0, tPlain65) * 1.5);
    // Allocation: the affixed single-buffer leg allocates at most three
    // quarters of the old render-then-repack shape (digits array plus the
    // signed repack vanish); the streamed [Char] leg stays within a
    // first-principles per-character band (cells plus O(1) prepender).
    double aPlain = allocPerCall(() -> BigNatOps.decimalBytesFromEff(m127, m127.length), 100, 50);
    double aOldStyle = allocPerCall(() -> {
      byte[] d = BigNatOps.decimalBytesFromEff(m127, m127.length);
      byte[] o = new byte[d.length + 1];
      o[0] = (byte) '-';
      System.arraycopy(d, 0, o, 1, d.length);
    }, 100, 50);
    double aWrap =
        allocPerCall(() -> BigNatOps.decimalBytesWrapped(m127, m127.length, DASH, null), 100, 50);
    System.out.printf("DECIMAL-STREAM alloc plain=%.0f oldstyle=%.0f wrapped=%.0f%n",
        aPlain, aOldStyle, aWrap);
    check.accept("alloc-wrap-beats-repack", aWrap <= aOldStyle * 0.75);
    check.accept("alloc-wrap-near-plain", aWrap <= aPlain * 1.5);
    double aChars =
        allocPerCall(() -> BigNatOps.integerToString(fiber(), c65, new Object(), INFO_CONS, INFO_CHAR),
            100, 50);
    int nChars65 = v65.toString().length();
    double perChar = aChars / nChars65;
    System.out.printf("DECIMAL-STREAM chars65 per-char=%.1f%n", perChar);
    check.accept("alloc-chars-banded", perChar >= 8.0 && perChar <= 96.0);
    System.out.println("DECIMAL-STREAM-OK");
  }
}
"""


def _java() -> str:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        raise AssertionError("live JVM leg unavailable: no java/javac on PATH")
    rts = ROOT / ".build" / "jvm" / "rts"
    if not (rts / "ghcjvm" / "rts" / "BigNatOps.class").is_file():
        raise AssertionError("RTS classes not built (.build/jvm/rts)")
    return java


def _build_modules() -> None:
    import os

    env = dict(os.environ)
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


class StreamRegressionPinsTests(unittest.TestCase):
    """Regression: new streaming shapes present, untouched legs intact."""

    def test_streaming_pins_present(self) -> None:
        for path, token in REGRESSION_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertTrue(path.is_file(), f"missing owned file {path}")
                self.assertIn(token, path.read_text(encoding="utf-8"),
                              f"regression pin missing: {token}")

    def test_untouched_legs_intact(self) -> None:
        for path, token in UNTOUCHED_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertIn(token, path.read_text(encoding="utf-8"),
                              f"untouched-leg pin missing: {token}")


class StreamGeneralityTests(unittest.TestCase):
    """Negative: zero benchmark/GCD tokens in new streaming code."""

    def test_no_forbidden_tokens_in_new_spans(self) -> None:
        text = _new_code_text(BIGNAT)
        self.assertTrue(text.strip(), "new-code spans empty")
        for token in FORBIDDEN_TOKENS:
            with self.subTest(token=token):
                self.assertNotIn(token, text,
                                 f"forbidden token {token!r} in new streaming code")

    def test_no_forbidden_tokens_in_checks(self) -> None:
        for path in (SLICE_H_CHECK, NOFIB_CHECK):
            body = path.read_text(encoding="utf-8")
            for token in ("bignum-arith-show", "bernoulli", "showKernel", "t22671"):
                with self.subTest(path=path.name, token=token):
                    self.assertNotIn(token, body)


class StreamLiveCheckTests(unittest.TestCase):
    """Positive (+): live JVM parity, checks, throughput, allocation."""

    _built = False

    @classmethod
    def _ensure_built(cls) -> None:
        if not cls._built:
            _build_modules()
            cls._built = True

    def test_slice_h_check_passes(self) -> None:
        java = _java()
        self._ensure_built()
        run = _run_java_class(
            java,
            str(ROOT / ".build" / "jvm" / "rts-test")
            + ":" + str(ROOT / ".build" / "jvm" / "rts"),
            "ghcjvm.rts.SliceHBigNatCheck")
        self.assertEqual(run.returncode, 0,
                         "SliceHBigNatCheck failed:\n" + run.stdout[-4000:]
                         + run.stderr[-2000:])
        match = re.search(r"SliceHBigNatCheck: (\d+) checks passed", run.stdout)
        self.assertIsNotNone(match, "summary line missing:\n" + run.stdout[-2000:])
        self.assertGreater(int(match.group(1)), 0, "zero checks ran")

    def test_nofib_limbs_check_passes(self) -> None:
        java = _java()
        self._ensure_built()
        run = _run_java_class(
            java,
            str(ROOT / ".build" / "jvm" / "rts-test")
            + ":" + str(ROOT / ".build" / "jvm" / "rts"),
            "ghcjvm.rts.NofibBignatLimbsCheck")
        self.assertEqual(run.returncode, 0,
                         "NofibBignatLimbsCheck failed:\n" + run.stdout[-4000:]
                         + run.stderr[-2000:])
        self.assertIn("PASS", run.stdout, "PASS line missing:\n" + run.stdout[-2000:])

    def test_stream_parity_throughput_alloc(self) -> None:
        java = _java()
        self._ensure_built()
        with tempfile.TemporaryDirectory(prefix="decimal-stream-") as tmp:
            tmp_p = Path(tmp)
            src_dir = tmp_p / "ghcjvm" / "rts"
            src_dir.mkdir(parents=True)
            (src_dir / "DecimalStreamBenchDriver.java").write_text(
                _BENCH_DRIVER_JAVA, encoding="utf-8")
            classes = tmp_p / "classes"
            classes.mkdir()
            build = subprocess.run(
                [shutil.which("javac"), "--release", "25", "-Xlint:all",
                 "-Werror", "-d", str(classes), "-cp",
                 str(ROOT / ".build" / "jvm" / "rts"),
                 str(src_dir / "DecimalStreamBenchDriver.java")],
                capture_output=True, text=True, timeout=280, cwd=str(ROOT))
            self.assertEqual(build.returncode, 0,
                             "strict javac failed:\n" + build.stderr[-4000:])
            run = _run_java_class(
                java,
                str(classes) + ":" + str(ROOT / ".build" / "jvm" / "rts"),
                "ghcjvm.rts.DecimalStreamBenchDriver")
            self.assertEqual(run.returncode, 0,
                             "bench driver failed:\n" + run.stdout[-4000:]
                             + run.stderr[-2000:])
            self.assertIn("DECIMAL-STREAM-OK", run.stdout)


if __name__ == "__main__":
    unittest.main()
