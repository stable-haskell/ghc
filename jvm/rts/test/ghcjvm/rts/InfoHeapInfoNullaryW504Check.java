// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W504 triad for the W305 {@code Info.HeapInfo} shape gate regression on
 * ordinary nullary constructors.
 *
 * <p>Regression (exact observed failure, {@code UnpackClosureCheck.heapGoldens}
 * line 431 via {@code linkExact}): {@code IllegalArgumentException: HeapInfo
 * shape ptrCount=0 nonptrCount=1 nativeType=3 constrTag=0 fieldOffsets=0}.
 * The Linker derives nonptr words from the pinned size rule, which floors
 * the payload at one word, while {@code fieldOffsets} carries one entry per
 * field (none, for a nullary). That padding word is genuine metadata, so
 * the gate must admit exactly {@code nativeType=3, ptrs=0, nonptrs=1,
 * empty offsets, zero-based tag >= 0} — and nothing else it refused before.
 *
 * <p>Positive (+): the exact nullary shape (also at a non-zero tag, and
 * with a redundant offset) plus the W305-valid shapes unchanged.
 * Negative (-): every neighbouring malformed shape — wrong native type,
 * non-constructor sentinel tag, larger counts, any other offset shortfall,
 * negative offsets/tags — still refuses.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.InfoHeapInfoNullaryW504Check}.
 */
public final class InfoHeapInfoNullaryW504Check {
  private InfoHeapInfoNullaryW504Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok) {
    System.out.println((ok ? "ok w504: " : "FAIL w504: ") + name);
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

  private static Info.HeapInfo heap(int nativeType, int tag, int ptrs, int nonptrs, int[] offsets) {
    return new Info.HeapInfo(
        Addr.nullAddr(), Addr.nullAddr(), nativeType, tag, ptrs, nonptrs, offsets);
  }

  public static void main(String[] args) {
    regression();
    positive();
    negative();
    System.out.println(
        "InfoHeapInfoNullaryW504Check: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void regression() {
    // Exact failing-first shape from the observed log (golden-nul).
    boolean ok = true;
    try {
      Info.HeapInfo h = heap(3, 0, 0, 1, new int[0]);
      ok = h.nativeType() == 3 && h.constrTag() == 0 && h.ptrCount() == 0
          && h.nonptrCount() == 1 && h.fieldOffsets().length == 0
          && Info.constrNativeType(0, 1) == 3;
    } catch (Throwable t) {
      ok = false;
    }
    check("regression-nullary-constr-0-1-empty-offsets", ok);
  }

  private static void positive() {
    boolean ok = true;
    try {
      // Same derived nullary shape at a non-zero zero-based tag.
      Info.HeapInfo tagged = heap(3, 5, 0, 1, new int[0]);
      ok &= tagged.constrTag() == 5 && tagged.fieldOffsets().length == 0;
      // A redundant offset for the padding word was already valid pre-fix.
      ok &= heap(3, 0, 0, 1, new int[] {0}).fieldOffsets()[0] == 0;
      // W305-valid shapes unchanged (sub-word packing, mixed, thunk sentinel).
      heap(7, 0, 0, 1, new int[] {0, 1});
      heap(1, 2, 2, 1, new int[] {0, 8, 16});
      heap(3, -1, 1, 1, new int[] {0, 8});
      // Defensive copy still holds on the admitted shapes.
      int[] src = new int[] {0, 8};
      Info.HeapInfo copied = heap(1, 0, 1, 1, src);
      src[0] = 99;
      copied.fieldOffsets()[1] = 99;
      ok &= copied.fieldOffsets()[0] == 0 && copied.fieldOffsets()[1] == 8;
    } catch (Throwable t) {
      ok = false;
    }
    check("positive-w305-valid-and-nullary-variants", ok);
  }

  private static void negative() {
    check("negative-nullary-wrong-native-type",
        refused(() -> heap(7, 0, 0, 1, new int[0]))
            && refused(() -> heap(1, 0, 0, 1, new int[0]))
            && refused(() -> heap(0, 0, 0, 1, new int[0])));
    check("negative-nullary-sentinel-or-bad-tag",
        refused(() -> heap(3, -1, 0, 1, new int[0]))
            && refused(() -> heap(3, -2, 0, 1, new int[0])));
    check("negative-nullary-larger-counts-empty",
        refused(() -> heap(3, 0, 0, 2, new int[0]))
            && refused(() -> heap(3, 0, 1, 1, new int[0]))
            && refused(() -> heap(3, 0, 1, 0, new int[0]))
            && refused(() -> heap(3, 0, 0, 1, new int[] {-8})));
    check("negative-other-offset-shortfalls",
        refused(() -> heap(3, 0, 0, 2, new int[] {0}))
            && refused(() -> heap(1, 0, 2, 1, new int[] {0}))
            && refused(() -> heap(1, 0, 0, 1, new int[0])));
    check("negative-w305-shape-holes-unchanged",
        refused(() -> heap(1, 0, -1, 0, new int[0]))
            && refused(() -> heap(1, 0, 0, -1, new int[0]))
            && refused(() -> heap(-1, 0, 0, 0, new int[0]))
            && refused(() -> heap(1, -2, 0, 0, new int[0]))
            && refused(() -> heap(1, 0, 1, 0, new int[] {-8})));
  }
}
