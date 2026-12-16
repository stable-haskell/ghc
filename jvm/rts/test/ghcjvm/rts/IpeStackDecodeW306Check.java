// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.Map;

/**
 * Wave-306 regression check for {@link IpeOps} hit-path buffer validation and
 * stack-decode fail-closed lanes.
 *
 * <p>Defects pinned here (both reachable with committed APIs only):
 *
 * <ul>
 *   <li>A read-only hit out buffer escaped {@link IpeOps#lookup} as a raw FFM
 *       {@code IllegalArgumentException} ("Attempt to write a read-only
 *       segment") from the first word store — a type the production caller
 *       ({@code WhereFromOps.lookupAndFill}) does not catch, despite its
 *       "never an uncaught throw" contract. The hit path now refuses
 *       read-only owners loudly with {@code IllegalStateException} before any
 *       write; the miss path still returns {@code false} without validating.
 *   <li>A hit record overlapping a lifted StablePtr cell refused only at
 *       {@code installPointerCells} time — AFTER the seven word writes had
 *       already clobbered the lifted bytes (partial publication). The hit
 *       path now pre-rejects full-range overlaps before any write, so the
 *       out buffer stays byte-identical and the lifted carrier stays
 *       loadable. Disjoint and end-adjacent lifted cells still hit.
 * </ul>
 *
 * <p>Stack-decode legs pin the neighboring facade/walk lanes over a real
 * forced-spill {@link StackClone} capture (upstream {@code decodeMyStack} /
 * {@code stack_underflow} shape): in-chunk advance, underflow crossing to a
 * lower cursor, bottom null/0/0, exact 58 small-bitmap and 59 large-bitmap
 * words, and mid-frame faults with unsullied result banks.
 */
public final class IpeStackDecodeW306Check {
  private IpeStackDecodeW306Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  /** Builds one single-frame snapshot and returns its {struct, key} pair. */
  private static Addr[] keyPair(Info frameInfo) throws Throwable {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    if (!f.reserve(frameInfo.wordSlots, frameInfo.refSlots + 1)) {
      throw new AssertionError("reserve failed for " + frameInfo.name);
    }
    for (int i = 0; i < frameInfo.wordSlots; i++) {
      f.pushW(0x1000L + i);
    }
    for (int i = 0; i < frameInfo.refSlots; i++) {
      f.pushR(new Object());
    }
    f.pushInfo(frameInfo);
    StackClone.Snapshot snap = StackClone.snapshot(f);
    Fiber rf = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    rf.pushInfo(Stop.frame(0, 1));
    StackDecodeItbl.getInfoTableAddrs(rf, snap.segment(0), 0);
    return new Addr[] {(Addr) rf.r[0], (Addr) rf.r[1]};
  }

  private static byte[] snapBytes(NativeSegment seg) {
    byte[] out = new byte[(int) seg.byteSize()];
    for (int i = 0; i < out.length; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  private static Addr key;
  private static Addr unpublished;

  private static void acquireKeys() throws Throwable {
    key = keyPair(Stop.frame(0, 1))[1];
    unpublished = keyPair(Stop.frame(1, 1))[1];
    IpeRegistry.publish(key, "w306-table", "Ty", "w306-label", "u", "M", "F.hs", "1:1", 42);
    check("setup-key-resolves", StackDecodeItbl.lookupImageByKey(key) != null);
  }

  private static void readOnlyLegs() {
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[IpeOps.ENT_BYTES]);
    // Miss leg never validates the out buffer, even when read-only.
    check("neg-readonly-miss-false", !IpeOps.lookup(unpublished, ro.addr(0)));
    // Hit leg refuses with the documented refusal type before any write.
    expect(
        "neg-readonly-hit-refuses",
        IllegalStateException.class,
        () -> IpeOps.lookup(key, ro.addr(0)));
    try {
      IpeOps.lookup(key, ro.addr(0));
      check("neg-readonly-names-cause", false);
    } catch (IllegalStateException refused) {
      check(
          "neg-readonly-names-cause",
          refused.getMessage() != null && refused.getMessage().contains("read-only"));
    } catch (RuntimeException wrongType) {
      throw new AssertionError("neg-readonly-names-cause: wrong type " + wrongType, wrongType);
    }
  }

  private static void liftedLegs() {
    // Exact overlap: lifted cell at record+8 (the table_name cell).
    liftedOverlapRefuses("neg-lifted-exact", 8L);
    // Partial overlap straddling the record start edge.
    liftedOverlapRefuses("neg-lifted-partial-head", 4L);
    // Partial overlap straddling the record end edge (cell 68..76 over size 72).
    liftedOverlapRefuses("neg-lifted-partial-tail", 68L);
  }

  private static void liftedOverlapRefuses(String tag, long cellOff) {
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES + 8)) {
      StablePtrCells.installStablePtrCells(out, Map.of(cellOff, (Object) carrier));
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      byte[] before = snapBytes(out);
      expect(tag + "-refuses", IllegalStateException.class, () -> IpeOps.lookup(key, out.addr(0)));
      check(tag + "-buffer-identical", Arrays.equals(before, snapBytes(out)));
      check(
          tag + "-lifted-intact",
          StablePtrCells.readStablePtrOffAddr(out.addr(cellOff), 0) == carrier);
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }
  }

  private static void disjointLiftedHits() {
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
    try (NativeSegment out = new NativeSegment(2 * IpeOps.ENT_BYTES)) {
      // End-adjacent lifted cell at record end (offset 72): disjoint range.
      StablePtrCells.installStablePtrCells(
          out, Map.of((long) IpeOps.ENT_BYTES, (Object) carrier));
      check("pos-lifted-adjacent-hit", IpeOps.lookup(key, out.addr(0)));
      Addr label = out.addr(0).readAddrOff(IpeOps.OFF_LABEL / 8);
      check(
          "pos-lifted-adjacent-label",
          label.readInt8Off(0) == 'w' && label.readInt8Off(10) == 0);
      check(
          "pos-lifted-adjacent-intact",
          StablePtrCells.readStablePtrOffAddr(
                  out.addr(IpeOps.ENT_BYTES), 0)
              == carrier);
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }
  }

  private static void normalHit() {
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr buf = out.addr(0);
      check("pos-hit", IpeOps.lookup(key, buf));
      check(
          "pos-hit-desc",
          buf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC) == 42
              && buf.readInt32OffAt(IpeOps.OFF_CLOSURE_DESC + 4) == 0);
    }
  }

  private static Code nopCode() {
    return new Code() {
      @Override
      public int run(int label, Fiber f) {
        return Abi.RETURN;
      }

      @Override
      public Info info(int label) {
        throw new UnsupportedOperationException();
      }
    };
  }

  private static void push(Fiber f, Info info, long[] words, Object[] refs) {
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("reserve " + info.name);
    }
    for (long w : words) {
      f.pushW(w);
    }
    for (Object r : refs) {
      f.pushR(r);
    }
    f.pushInfo(info);
  }

  private static void stackDecodeLegs() throws Throwable {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    long[] w58 = new long[58];
    long[] w59 = new long[59];
    for (int i = 0; i < 59; i++) {
      w59[i] = 0x1000L + i;
      if (i < 58) {
        w58[i] = 0x1000L + i;
      }
    }
    push(fiber, Info.block(nopCode(), 0, Abi.RETURN_POINT, "g58", 0, 0, 58, 0), w58, new Object[0]);
    push(fiber, Info.block(nopCode(), 0, Abi.RETURN_POINT, "g59", 0, 0, 59, 0), w59, new Object[0]);
    Object[] many = new Object[600];
    Arrays.fill(many, new Object());
    push(fiber, Info.block(nopCode(), 0, Abi.RETURN_POINT, "spill-base", 0, 0, 0, 600), new long[0], many);
    push(fiber, Info.block(nopCode(), 0, Abi.RETURN_POINT, "spill-top", 0, 0, 0, 600), new long[0], many);
    StackClone.Snapshot snap = StackClone.snapshot(fiber);
    check("pos-decode-two-chunks", snap.segmentCount() == 2);

    // Top chunk (top-first): spill@0 size 601, underflow@601 size 2.
    Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
    StackDecodeFacade.advanceStackFrameLocation(result, snap, 0);
    check(
        "pos-decode-advance-in-chunk",
        result.r[0] == snap && result.w[0] == 601 && result.w[1] == 1);
    StackDecodeFacade.advanceStackFrameLocation(result, snap, 601);
    check(
        "pos-decode-advance-underflow",
        result.r[0] instanceof StackDecodeCursor next
            && next.segmentIndex() == 0
            && result.w[0] == 0
            && result.w[1] == 1);
    Object lower = result.r[0];
    // Lower chunk (top-first): spill-base@0 size 601, g59@601 size 60,
    // g58@661 size 59, stop@720 size 1.
    Fiber small = new Fiber(Abi.DEFAULT_FUEL, 32, true);
    StackDecodeFacade.getSmallBitmap(small, lower, 661);
    check(
        "pos-decode-small58",
        small.w[0] == ((1L << 58) - 1) && small.w[1] == 58);
    Fiber large = new Fiber(Abi.DEFAULT_FUEL, 32, true);
    StackDecodeFacade.getLargeBitmap(large, lower, 601);
    Addr wordsAddr = (Addr) large.r[0];
    check(
        "pos-decode-large59",
        large.w[0] == 59 && wordsAddr.readInt64OffAt(0) == 0x07FF_FFFF_FFFF_FFFFL);
    check("pos-decode-word59-last", StackDecodeFacade.getWord(lower, 660) == 0x1000L + 58);
    StackDecodeFacade.advanceStackFrameLocation(result, lower, 720);
    check(
        "pos-decode-advance-bottom",
        result.r[0] == null && result.w[0] == 0 && result.w[1] == 0);

    // Negative: mid-frame advance faults and leaves every bank unsullied.
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 32, true);
    probe.r[0] = "sentinel";
    probe.w[0] = 0x1234L;
    probe.w[1] = 0x5678L;
    expect(
        "neg-decode-mid-frame-advance",
        StackClone.CloneFailedException.class,
        () -> StackDecodeFacade.advanceStackFrameLocation(probe, lower, 1));
    check(
        "neg-decode-fault-banks-unsullied",
        "sentinel".equals(probe.r[0]) && probe.w[0] == 0x1234L && probe.w[1] == 0x5678L);
    expect(
        "neg-decode-negative-offset",
        StackClone.CloneFailedException.class,
        () -> StackDecodeFacade.getWord(lower, -1));
  }

  public static void main(String[] args) throws Throwable {
    acquireKeys();
    normalHit();
    readOnlyLegs();
    liftedLegs();
    disjointLiftedHits();
    stackDecodeLegs();
    System.out.println("IpeStackDecodeW306Check: " + checks + " checks passed");
  }
}
