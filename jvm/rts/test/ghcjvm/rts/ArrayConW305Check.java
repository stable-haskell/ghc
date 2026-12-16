// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * W305 triad: HsArray / Con / Info / PrimitiveFillOps audit repairs.
 *
 * <p>Regression: (1) {@code cloneArray#} cloned the full pre-shrink capacity
 * ({@code capacity() > length()} after a shrink, dead tail copied);
 * (2) {@code Info.HeapInfo} accepted negative ptr/nonptr counts, tags below
 * the -1 non-constructor sentinel, negative offsets, and offset arrays
 * shorter than ptr+nonptr words; (3) Valhalla {@code butterfly} wrote
 * {@code out[0]} before discovering {@code out} had no {@code out[1]}.
 * Audit note: {@code Con.make} tolerating loose descriptors (payload shape
 * authoritative over descriptor geometry) is a pinned contract
 * (Wave19 tag-agreement leg), so it is pinned positive, not refused.
 *
 * <p>Positive (+): full Con shape sweep with matching descriptors, both
 * overlap directions, boundary fills incl. -0.0 collapse and NaN payload
 * parity. Negative (-): out-of-range/negative copies (incl. length-0),
 * past-logical CAS, shrink-grow, zero/negative-count fills, mismatched
 * payloads and HeapInfo shapes all refuse with state untouched.
 */
public final class ArrayConW305Check {
  private ArrayConW305Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok) {
    System.out.println((ok ? "ok w305: " : "FAIL w305: ") + name);
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static boolean refused(Runnable r) {
    try {
      r.run();
      return false;
    } catch (Throwable t) {
      return true;
    }
  }

  private static byte[] reps(int refs, int words) {
    byte[] b = new byte[refs + words];
    Arrays.fill(b, 0, refs, Abi.REP_REF);
    Arrays.fill(b, refs, refs + words, Abi.REP_WORD);
    return b;
  }

  public static void main(String[] args) {
    regression();
    positive();
    negative();
    System.out.println(
        "ArrayConW305Check: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void regression() {
    // (1) cloneArray after shrink: capacity must collapse to logical size.
    HsArray shrunk = HsArray.newFilled(4, "x");
    shrunk.write(0, "a");
    shrunk.write(1, "b");
    shrunk.shrink(2);
    HsArray clone = shrunk.cloneArray();
    check("regression-clonearray-after-shrink",
        clone.length() == 2 && clone.capacity() == 2
            && "a".equals(clone.read(0)) && "b".equals(clone.read(1)));
    // (2) HeapInfo shape holes.
    check("regression-heapinfo-negative-counts",
        refused(() -> new Info.HeapInfo(
            Addr.nullAddr(), Addr.nullAddr(), 1, 0, -1, 0, new int[0]))
            && refused(() -> new Info.HeapInfo(
                Addr.nullAddr(), Addr.nullAddr(), 1, 0, 0, -1, new int[0]))
            && refused(() -> new Info.HeapInfo(
                Addr.nullAddr(), Addr.nullAddr(), -1, 0, 0, 0, new int[0]))
            && refused(() -> new Info.HeapInfo(
                Addr.nullAddr(), Addr.nullAddr(), 1, -2, 0, 0, new int[0])));
    // (3) butterfly short output: refuse with out untouched.
    ValhallaValueCarriers.W2[] out = new ValhallaValueCarriers.W2[1];
    check("regression-butterfly-short-out",
        refused(() -> ValhallaValueCarriers.butterfly(
            ValhallaValueCarriers.packComplex(1, 2),
            ValhallaValueCarriers.packComplex(3, 4), out))
            && out[0] == null);
  }

  private static void positive() {
    // Full shape sweep: make with a matching descriptor serves every lane.
    boolean sweep = true;
    for (int w = 0; w <= 6; w++) {
      for (int r = 0; r <= 10; r++) {
        long[] ws = new long[w];
        Object[] rs = new Object[r];
        for (int i = 0; i < w; i++) {
          ws[i] = 100 + i;
        }
        for (int i = 0; i < r; i++) {
          rs[i] = "r" + i;
        }
        Con c = Con.make(Info.constructor("T", 3, reps(r, w)), ws, rs);
        sweep &= c.wordCount() == w && c.refCount() == r && c.tag() == 3;
        for (int i = 0; i < w; i++) {
          sweep &= c.word(i) == 100 + i;
        }
        for (int i = 0; i < r; i++) {
          sweep &= ("r" + i).equals(c.ref(i));
        }
        if (w > 0) {
          sweep &= c.word0() == 100;
        }
        if (r > 0) {
          sweep &= "r0".equals(c.ref0());
        }
        if (r > 1) {
          sweep &= "r1".equals(c.ref1());
        }
      }
    }
    check("positive-con-shape-sweep", sweep);
    // Loose-descriptor tolerance (pinned Wave19 contract): the payload
    // shape is authoritative in Con.make even when descriptor geometry
    // describes fewer lanes than the payload carries.
    Info loose = Info.constructor("W19.A2", 4, new byte[] {Abi.REP_WORD});
    Con looseCon = Con.make(loose, new long[] {1L, 2L}, new Object[0]);
    check("positive-con-loose-info-tolerance",
        looseCon.wordCount() == 2 && looseCon.word(1) == 2L && looseCon.tag() == 4);
    // Valid HeapInfo shapes: constructor (sub-word packing) and thunk sentinel.
    boolean heapOk = true;
    try {
      new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(), 7, 0, 0, 1, new int[] {0, 1});
      new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(), 1, 2, 2, 1, new int[] {0, 8, 16});
      new Info.HeapInfo(Addr.nullAddr(), Addr.nullAddr(), 3, -1, 1, 1, new int[] {0, 8});
    } catch (Throwable t) {
      heapOk = false;
    }
    check("positive-heapinfo-valid-shapes", heapOk);
    // Overlap copies both directions keep memmove semantics.
    HsArray fwd = HsArray.newFilled(6, null);
    HsArray bwd = HsArray.newFilled(6, null);
    for (int i = 0; i < 6; i++) {
      fwd.write(i, i);
      bwd.write(i, i);
    }
    fwd.copyTo(fwd, 0, 2, 4);
    bwd.copyTo(bwd, 2, 0, 4);
    check("positive-overlap-both-directions",
        fwd.read(2).equals(0) && fwd.read(5).equals(3)
            && bwd.read(0).equals(2) && bwd.read(3).equals(5));
    // Length-0 copies at end-exact offsets are lawful no-ops.
    HsArray e = HsArray.newFilled(3, "x");
    e.copyTo(e, 3, 3, 0);
    check("positive-zero-copy-endexact", "x".equals(e.read(0)));
    // Primitive fills: -0.0 collapse, NaN/subnormal payload parity, end-exact 0.
    ByteArray ba = new ByteArray(32);
    PrimitiveFillOps.fillDouble(ba, 0, 1, 0x8000000000000000L);
    boolean dbl = ba.readInt64(0) == 0L;
    PrimitiveFillOps.fillDouble(ba, 0, 1, 0xFFF8000000000001L);
    dbl &= ba.readInt64(0) == 0xFFF8000000000001L;
    PrimitiveFillOps.fillFloat(ba, 0, 1, 0xFFC00001L);
    boolean flt = ba.readInt32(0) == (int) 0xFFC00001L;
    PrimitiveFillOps.fillFloat(ba, 0, 1, 0x80000000L);
    flt &= ba.readInt32(0) == 0;
    PrimitiveFillOps.fillWord8(ba, 32, 0, 0xEE);
    check("positive-fill-nan-and-zero-parity", dbl && flt);
    // Butterfly exact values: (1+3, 2+4) / (1-3, 2-4).
    ValhallaValueCarriers.W2[] out = new ValhallaValueCarriers.W2[2];
    ValhallaValueCarriers.butterfly(
        ValhallaValueCarriers.packComplex(1, 2), ValhallaValueCarriers.packComplex(3, 4), out);
    check("positive-butterfly-values",
        ValhallaValueCarriers.complexRe(out[0]) == 4.0
            && ValhallaValueCarriers.complexIm(out[0]) == 6.0
            && ValhallaValueCarriers.complexRe(out[1]) == -2.0
            && ValhallaValueCarriers.complexIm(out[1]) == -2.0);
  }

  private static void negative() {
    HsArray a = HsArray.newFilled(3, "x");
    HsArray dst = HsArray.newFilled(3, null);
    check("negative-copy-bounds",
        refused(() -> a.copyTo(dst, -1, 0, 0))
            && refused(() -> a.copyTo(dst, 0, -1, 0))
            && refused(() -> a.copyTo(dst, 0, 0, -1))
            && refused(() -> a.copyTo(dst, 4, 0, 0))
            && refused(() -> a.copyTo(dst, 0, 4, 0))
            && refused(() -> a.copyTo(dst, 0, 0, 4))
            && refused(() -> a.copyTo(null, 0, 0, 0))
            && dst.read(0) == null);
    check("negative-shrink-grow", refused(() -> a.shrink(4)) && refused(() -> a.shrink(-1)));
    check("negative-cas-past-logical",
        refused(() -> a.compareAndExchange(3, "x", "y"))
            && refused(() -> a.compareAndExchange(-1, "x", "y")));
    check("negative-cloneslice-bounds",
        refused(() -> a.cloneSlice(2, 2)) && refused(() -> a.cloneSlice(-1, 0)));
    ByteArray ba = new ByteArray(16);
    check("negative-fill-counts",
        refused(() -> PrimitiveFillOps.fillWord8(ba, 0, -1, 0))
            && refused(() -> PrimitiveFillOps.fillDouble(ba, 0, -1, 0))
            && refused(() -> PrimitiveFillOps.fillWord8(ba, -1, 0, 0))
            && refused(() -> PrimitiveFillOps.fillWord8(ba, 17, 0, 0))
            && refused(() -> PrimitiveFillOps.fillWord8(ba, 15, 2, 0)));
    check("negative-heapinfo-shape",
        refused(() -> new Info.HeapInfo(
            Addr.nullAddr(), Addr.nullAddr(), 1, 0, 2, 1, new int[] {0}))
            && refused(() -> new Info.HeapInfo(
                Addr.nullAddr(), Addr.nullAddr(), 1, 0, 1, 0, new int[] {-8})));
    check("negative-butterfly-null-out",
        refused(() -> ValhallaValueCarriers.butterfly(
            ValhallaValueCarriers.packComplex(1, 2),
            ValhallaValueCarriers.packComplex(3, 4), null)));
    check("negative-info-null-reps",
        refused(() -> Info.constructor("N", 1, null)));
  }
}
