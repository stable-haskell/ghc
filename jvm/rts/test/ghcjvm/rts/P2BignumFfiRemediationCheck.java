// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.DataInputStream;
import java.io.InputStream;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P2 Wave remediation check for {@code bignum-arith-show} decimal rendering
 * and the {@code ffi-downcall-upcall} fast lanes (Track {@code
 * jvm-performance}, INV-FFI-001/002, INV-QUAL-007).
 *
 * <p>Covers the three production edits of this slice, all general (zero
 * benchmark/symbol/constant special-casing per INV-QUAL-006):
 *
 * <ul>
 *   <li>{@link BigNatOps} rents the per-thread decimal {@code ShowScratch}
 *       through 72 limbs, so 9..72-limb shows (including the 65-limb
 *       4096-bit-plus-seed {@code showKernel} shape) render with zero work-copy,
 *       chunk-vector, or top-chunk scratch allocation; wider shapes use
 *       exact-size buffers on identical arithmetic.</li>
 *   <li>{@link ForeignPtrOps#addConcFinalizer} resolves the install cell
 *       and the weak key without the per-call two-element carrier array;
 *       the two deterministic walks agree on the same unchanged input.
 *   </li>
 *   <li>{@link UnsafeFfiFastPath} links every pre-bound leaf through one
 *       shared {@code linkLeaf} helper over a single {@code Linker}
 *       instance with identical fail-closed latching.</li>
 * </ul>
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +}: 65-limb rented-path differentials against {@link
 *       BigInteger} (exact {@code showKernel} magnitudes), width-boundary
 *       differentials (rent/alloc/DC/BigInteger legs), unified-linker
 *       handle/type/value agreement with the JDK reference.</li>
 *   <li>{@code -}: null/empty/unknown symbols and signatures, safe,
 *       dynamic, and wrapper shapes, and non-allowlisted benchmark helpers
 *       refuse without throwing; zero-shape magnitudes render
 *       {@code "0"}.</li>
 *   <li>regression: every touched dispatcher stays under C2's {@code
 *       FreqInlineSize} (325B) budget from its own class bytes, and the
 *       rented-window boundary (72 rents, 73 allocates) renders
 *       identically.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every leg prints {@code ok <name>} on
 * success, {@code FAIL <name>: <detail>} on failure; {@link #main} exits
 * nonzero when any leg fails.
 */
public final class P2BignumFfiRemediationCheck {
  private P2BignumFfiRemediationCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    try {
      positiveShowRented64();
    } catch (Throwable t) {
      check("p2rem-show-ran", false, t.toString());
    }
    try {
      positiveShowWidths();
    } catch (Throwable t) {
      check("p2rem-widths-ran", false, t.toString());
    }
    try {
      positiveFfiUnifiedLink();
    } catch (Throwable t) {
      check("p2rem-ffi-ran", false, t.toString());
    }
    try {
      negativeFfiRefusals();
    } catch (Throwable t) {
      check("p2rem-negffi-ran", false, t.toString());
    }
    try {
      negativeShowZeroShapes();
    } catch (Throwable t) {
      check("p2rem-negshow-ran", false, t.toString());
    }
    try {
      regressionBudgets();
    } catch (Throwable t) {
      check("p2rem-budget-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("p2-bignum-ffi-remediation-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- (+) show legs

  /** Little-endian limbs of a non-negative value, high zeros trimmed. */
  private static long[] bigToLimbs(BigInteger v) {
    if (v.signum() == 0) {
      return new long[0];
    }
    byte[] be = v.toByteArray();
    int n = (be.length + 7) >>> 3;
    long[] limbs = new long[n];
    for (int i = 0; i < n; i++) {
      int chunkEnd = be.length - (i << 3);
      int chunkStart = Math.max(chunkEnd - 8, 0);
      long w = 0L;
      for (int k = chunkStart; k < chunkEnd; k++) {
        w = (w << 8) | (be[k] & 0xFFL);
      }
      limbs[i] = w;
    }
    int eff = n;
    while (eff > 0 && limbs[eff - 1] == 0L) {
      eff--;
    }
    if (eff == n) {
      return limbs;
    }
    long[] out = new long[eff];
    System.arraycopy(limbs, 0, out, 0, eff);
    return out;
  }

  /** Deterministic non-zero-topped magnitude of exactly {@code n} limbs. */
  private static long[] detMag(int n, long seed) {
    long[] limbs = new long[n];
    long x = seed;
    for (int i = 0; i < n; i++) {
      x = x * 6364136223846793005L + 1442695040888963407L;
      limbs[i] = x;
    }
    if (n > 0 && limbs[n - 1] == 0L) {
      limbs[n - 1] = 0x9E3779B97F4A7C15L;
    }
    return limbs;
  }

  private static BigInteger limbsToBig(long[] limbs) {
    byte[] be = new byte[limbs.length * 8];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[i];
      for (int b = 0; b < 8; b++) {
        be[be.length - 1 - (i * 8 + b)] = (byte) (w >>> (b * 8));
      }
    }
    return new BigInteger(1, be);
  }

  private static void positiveShowRented64() {
    // Exact showKernel magnitudes: 2^4096 + seed (65 limbs, rented path).
    long[] seeds = {0L, 1L, 104730L};
    for (long seed : seeds) {
      BigInteger v = BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(seed));
      long[] mag = bigToLimbs(v);
      check("p2rem-show-65limb-seed" + seed + "-is-65",
          mag.length == 65, "limbs=" + mag.length);
      check("p2rem-show-65limb-seed" + seed,
          BigNatOps.decimalStringFromMag(mag).equals(v.toString()),
          "rented render mismatch at seed " + seed);
    }
  }

  private static void positiveShowWidths() {
    // Rent/alloc/DC/BigInteger leg boundaries, all against BigInteger.
    // 72 is the last rented width, 73 the first allocated one.
    int[] widths = {1, 8, 9, 32, 33, 64, 65, 72, 73, 128, 129, 300};
    for (int w : widths) {
      long[] mag = detMag(w, 0x123456789ABCDEFL + w);
      String want = limbsToBig(mag).toString();
      String got = BigNatOps.decimalStringFromMag(mag);
      check("p2rem-show-width-" + w, want.equals(got),
          "width " + w + " mismatch len " + got.length());
    }
    // Unsigned 2^63 boundary limb.
    check("p2rem-show-minvalue-limb",
        BigNatOps.decimalStringFromMag(new long[] {Long.MIN_VALUE})
            .equals("9223372036854775808"),
        "2^63 render mismatch");
  }

  // ---------------------------------------------------------- (+) FFI legs

  private static void positiveFfiUnifiedLink() {
    check("p2rem-ffi-prebound-abs",
        UnsafeFfiFastPath.preboundHandle("abs") != null, "abs handle null");
    check("p2rem-ffi-prebound-labs",
        UnsafeFfiFastPath.preboundHandle("labs") != null, "labs handle null");
    check("p2rem-ffi-prebound-llabs",
        UnsafeFfiFastPath.preboundHandle("llabs") != null, "llabs handle null");
    check("p2rem-ffi-prebound-fabs",
        UnsafeFfiFastPath.preboundHandle("fabs") != null, "fabs handle null");
    check("p2rem-ffi-type-abs",
        MethodType.methodType(int.class, int.class)
            .equals(UnsafeFfiFastPath.preboundType("abs")),
        "abs type drift");
    check("p2rem-ffi-type-labs",
        MethodType.methodType(long.class, long.class)
            .equals(UnsafeFfiFastPath.preboundType("labs")),
        "labs type drift");
    check("p2rem-ffi-type-fabs",
        MethodType.methodType(double.class, double.class)
            .equals(UnsafeFfiFastPath.preboundType("fabs")),
        "fabs type drift");
    check("p2rem-ffi-values-agree",
        UnsafeFfiFastPath.absFast(-3) == 3
            && UnsafeFfiFastPath.labsFast(-123456789012345L) == 123456789012345L
            && UnsafeFfiFastPath.llabsFast(42L) == 42L
            && UnsafeFfiFastPath.fabsFast(-2.5) == 2.5,
        "unified-link value mismatch");
  }

  // ---------------------------------------------------------- (-) FFI legs

  private static void negativeFfiRefusals() {
    check("p2rem-ffi-refuse-null",
        !UnsafeFfiFastPath.isUnsafeFastEligible(null, "int32->int32", "unsafe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", null, "unsafe", false, false)
            && UnsafeFfiFastPath.preboundHandle(null) == null
            && UnsafeFfiFastPath.preboundType(null) == null,
        "null shape admitted");
    check("p2rem-ffi-refuse-empty",
        !UnsafeFfiFastPath.isUnsafeFastEligible("", "", "unsafe", false, false)
            && UnsafeFfiFastPath.preboundHandle("") == null,
        "empty shape admitted");
    check("p2rem-ffi-refuse-bench-helper",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
            "bench_transform", "word32->word32", "unsafe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible(
                "bench_call_cb", "addr,word32->word32", "unsafe", false, false)
            && !benchNoopEligible()
            && UnsafeFfiFastPath.preboundHandle("bench_transform") == null,
        "benchmark helper admitted");
    check("p2rem-ffi-refuse-contract",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible(
                "abs", "int32->int32", "unsafe", true, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible(
                "abs", "int32->int32", "unsafe", false, true)
            && !UnsafeFfiFastPath.isUnsafeFastEligible(
                "abs", "addr->int32", "unsafe", false, false),
        "contract-violating shape admitted");
  }

  private static boolean benchNoopEligible() {
    return UnsafeFfiFastPath.isUnsafeFastEligible(
        "bench_noop", "void->void", "unsafe", false, false);
  }

  // ---------------------------------------------------------- (-) show legs

  private static void negativeShowZeroShapes() {
    check("p2rem-show-empty-is-zero",
        "0".equals(BigNatOps.decimalStringFromMag(new long[0])), "empty mismatch");
    check("p2rem-show-zeros-is-zero",
        "0".equals(BigNatOps.decimalStringFromMag(new long[65])), "zero-pad mismatch");
  }

  // ---------------------------------------------------------- regression legs

  private static void regressionBudgets() {
    Map<String, Integer> big;
    Map<String, Integer> fptr;
    Map<String, Integer> ffi;
    try {
      big = codeLengths(BigNatOps.class);
      fptr = codeLengths(ForeignPtrOps.class);
      ffi = codeLengths(UnsafeFfiFastPath.class);
    } catch (Exception e) {
      check("p2rem-budget-load", false, e.toString());
      return;
    }
    budgetLe(big, "decimalBytesBase", 325);
    budgetLe(big, "decimalBytesTiny", 325);
    budgetLe(big, "decimalBytesDC", 325);
    budgetLe(big, "finishDecimalBytes", 325);
    budgetLe(fptr, "addConcFinalizer", 325);
    budgetLe(fptr, "resolveContents", 325);
    budgetLe(fptr, "findContentsInN", 325);
    budgetLe(ffi, "linkLeaf", 325);
    budgetLe(ffi, "linkIntToInt", 325);
    budgetLe(ffi, "isUnsafeFastEligible", 325);
    budgetLe(ffi, "addConcFinalizerFast", 325);
  }

  private static void budgetLe(Map<String, Integer> lens, String method, int max) {
    Integer len = lens.get(method);
    check("p2rem-budget-" + method + "-le" + max, len != null && len <= max,
        method + "=" + len);
  }

  /**
   * Minimal classfile parser: maps each outermost method name to its {@code
   * Code} {@code code_length} (absence means native/abstract).
   */
  private static Map<String, Integer> codeLengths(Class<?> c) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = c.getSimpleName() + ".class";
    try (InputStream raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      DataInputStream in = new DataInputStream(raw);
      if (in.readInt() != 0xCAFEBABE) {
        throw new AssertionError("bad class magic");
      }
      in.readUnsignedShort();
      in.readUnsignedShort();
      int cpCount = in.readUnsignedShort();
      String[] utf8 = new String[cpCount];
      for (int i = 1; i < cpCount; i++) {
        int tag = in.readUnsignedByte();
        switch (tag) {
          case 1 -> {
            int len = in.readUnsignedShort();
            byte[] b = new byte[len];
            in.readFully(b);
            utf8[i] = new String(b, java.nio.charset.StandardCharsets.UTF_8);
          }
          case 7, 8, 16, 19, 20 -> in.skipBytes(2);
          case 15 -> in.skipBytes(3);
          case 3, 4, 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
          case 5, 6 -> {
            in.skipBytes(8);
            i++;
          }
          default -> throw new AssertionError("bad cp tag " + tag);
        }
      }
      in.skipBytes(6);
      int ifaces = in.readUnsignedShort();
      in.skipBytes(ifaces * 2);
      int fields = in.readUnsignedShort();
      for (int fi = 0; fi < fields; fi++) {
        in.skipBytes(6);
        int attrs = in.readUnsignedShort();
        for (int a = 0; a < attrs; a++) {
          in.skipBytes(2);
          int len = in.readInt();
          in.skipBytes(len);
        }
      }
      int methods = in.readUnsignedShort();
      for (int mi = 0; mi < methods; mi++) {
        in.skipBytes(2);
        String name = utf8[in.readUnsignedShort()];
        in.skipBytes(2);
        int attrs = in.readUnsignedShort();
        Integer codeLen = null;
        for (int a = 0; a < attrs; a++) {
          String aname = utf8[in.readUnsignedShort()];
          int len = in.readInt();
          if ("Code".equals(aname)) {
            in.skipBytes(4);
            codeLen = in.readInt();
            in.skipBytes(len - 8);
          } else {
            in.skipBytes(len);
          }
        }
        if (codeLen != null) {
          out.putIfAbsent(name, codeLen);
        }
      }
    }
    return out;
  }
}
