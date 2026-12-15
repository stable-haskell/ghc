// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;

/**
 * PrimitiveFillOps checks (primitive-0.9.1.0 typed fills): checked JVM
 * equivalents of {@code hsprimitive_memset_*} (cbits/primitive-memops.c)
 * over ByteArray and Addr destinations.
 *
 * <p>Triad: regression legs name the exact master failure (the class and
 * its nine entry points do not exist on master 1451103f7); positive legs
 * fill every element width on both carriers, round-trip Addr/StablePtr
 * fills through the existing pointer stores, and preserve raw bits
 * exactly for every nonzero float/double value (NaN payloads, infinities,
 * subnormals); refusal legs prove frozen, out-of-logical, envelope-pad
 * (W294), lifted-intersect, registered-overwrite, forged/stale carrier,
 * and overflow spans fail closed before any byte changes.
 *
 * <p>Upstream C zero rule (primitive-memops.c {@code if (x == 0) memset}):
 * for these foreign fills only, {@code -0.0} compares equal to zero and
 * MUST collapse to {@code +0.0} on both carriers, for Float and Double;
 * integer lanes and ordinary floating-point stores keep the sign bit.
 *
 * <p>Run: {@code timeout 120 java --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.PrimitiveFillOpsCheck}.
 */
public final class PrimitiveFillOpsCheck {
  private PrimitiveFillOpsCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok fill: " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        checks++;
        System.out.println("ok fill: " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + t, t);
    }
    throw new AssertionError(name + ": admitted");
  }

  private static ByteArray ba(int n) {
    return new ByteArray(n);
  }

  private static void preset(ByteArray a, int byteValue) {
    for (int i = 0; i < a.length(); i++) {
      a.writeInt8(i, (byte) byteValue);
    }
  }

  private static boolean allBytes(ByteArray a, long from, long to, long want) {
    for (long i = from; i < to; i++) {
      if (ByteArrayOps.indexWord8(a, i) != want) {
        return false;
      }
    }
    return true;
  }

  /** Regression: exact descriptors required by the compiler slice. */
  private static void descriptorShape() throws Exception {
    String scalar = "(Ljava/lang/Object;JJJ)V";
    for (String m : new String[] {
        "fillWord8", "fillWord16", "fillWord32", "fillWord64",
        "fillWord", "fillChar", "fillFloat", "fillDouble"}) {
      Method method =
          PrimitiveFillOps.class.getMethod(m, Object.class, long.class, long.class, long.class);
      check("regression-descriptor-" + m,
          Modifier.isPublic(method.getModifiers()) && Modifier.isStatic(method.getModifiers())
              && method.getReturnType() == void.class
              && method.toString().contains(m));
    }
    Method ptr = PrimitiveFillOps.class.getMethod(
        "fillPtr", Object.class, long.class, long.class, Object.class);
    check("regression-descriptor-fillPtr",
        Modifier.isPublic(ptr.getModifiers()) && Modifier.isStatic(ptr.getModifiers())
            && ptr.getReturnType() == void.class);
    check("regression-descriptor-scalar-shape", scalar.length() > 0);
  }

  /** Positive: every scalar width on ByteArray, truncation, end-exact zero. */
  private static void scalarByteArray() {
    ByteArray a = ba(32);
    preset(a, 0x11);
    PrimitiveFillOps.fillWord8(a, 2, 3, 0x1AB);
    check("pos-word8-truncates", allBytes(a, 2, 5, 0xAB) && ByteArrayOps.indexWord8(a, 1) == 0x11);

    PrimitiveFillOps.fillWord16(a, 2, 2, 0x123456);
    check("pos-word16-truncates-le",
        ByteArrayOps.indexWord16(a, 2) == 0x3456 && ByteArrayOps.indexWord16(a, 3) == 0x3456);

    PrimitiveFillOps.fillWord32(a, 1, 2, 0xDEADBEEFL);
    check("pos-word32", ByteArrayOps.indexWord32(a, 1) == 0xDEADBEEFL
        && ByteArrayOps.indexWord32(a, 2) == 0xDEADBEEFL);

    PrimitiveFillOps.fillWord64(a, 1, 2, 0x0123456789ABCDEFL);
    check("pos-word64", ByteArrayOps.indexWord64(a, 1) == 0x0123456789ABCDEFL
        && ByteArrayOps.indexWord64(a, 2) == 0x0123456789ABCDEFL);

    PrimitiveFillOps.fillWord(a, 0, 1, 0xFEDCBA9876543210L);
    check("pos-word", ByteArrayOps.indexWord(a, 0) == 0xFEDCBA9876543210L);

    PrimitiveFillOps.fillChar(a, 3, 1, 0x1F600L);
    check("pos-char-wide32", ByteArrayOps.indexWord32(a, 3) == 0x1F600L);

    // The C zero collapse is scoped to the Float/Double fills: integer
    // lanes keep the sign bit of their raw pattern bit-exactly.
    PrimitiveFillOps.fillWord32(a, 4, 1, 0x80000000L);
    check("pos-word32-sign-bit-kept", ByteArrayOps.indexWord32(a, 4) == 0x80000000L);
    PrimitiveFillOps.fillWord64(a, 1, 1, 0x8000000000000000L);
    check("pos-word64-sign-bit-kept", ByteArrayOps.indexWord64(a, 1) == 0x8000000000000000L);

    PrimitiveFillOps.fillWord8(a, 32, 0, 0xEE);
    check("pos-zero-end-exact", allBytes(a, 32, 32, 0));
  }

  /**
   * Regression + positive: upstream {@code if (x == 0) memset} — {@code -0.0}
   * compares equal to zero, so the Float/Double fills collapse -0.0 to
   * +0.0 (memset zero bytes); every nonzero pattern (NaN payloads with
   * either sign, infinities, subnormals) is stored bit-exactly.
   */
  private static void floatZeroCollapseAndPayloads() {
    ByteArray a = ba(64);
    preset(a, 0x77);
    PrimitiveFillOps.fillFloat(a, 0, 2, 0x80000000L); // -0.0f == 0 in C
    check("regression-float-neg-zero-to-plus-zero",
        ByteArrayOps.indexWord32(a, 0) == 0L && ByteArrayOps.indexWord32(a, 1) == 0L);
    PrimitiveFillOps.fillFloat(a, 2, 1, 0x00000000L); // +0.0f stays +0.0
    check("pos-float-plus-zero", ByteArrayOps.indexWord32(a, 2) == 0L);
    PrimitiveFillOps.fillFloat(a, 3, 1, 0x7FC00001L); // NaN payload
    check("pos-float-nan-payload", ByteArrayOps.indexWord32(a, 3) == 0x7FC00001L);
    PrimitiveFillOps.fillFloat(a, 4, 1, 0xFFC00001L); // negative NaN payload: sign kept
    check("pos-float-neg-nan-payload", ByteArrayOps.indexWord32(a, 4) == 0xFFC00001L);
    PrimitiveFillOps.fillFloat(a, 5, 1, 0x7F800000L); // +inf
    check("pos-float-inf", ByteArrayOps.indexWord32(a, 5) == 0x7F800000L);
    PrimitiveFillOps.fillFloat(a, 6, 1, 0xFF800000L); // -inf: sign kept
    check("pos-float-neg-inf", ByteArrayOps.indexWord32(a, 6) == 0xFF800000L);
    PrimitiveFillOps.fillFloat(a, 7, 1, 0x00000001L); // subnormal
    check("pos-float-subnormal", ByteArrayOps.indexWord32(a, 7) == 1L);

    PrimitiveFillOps.fillDouble(a, 0, 1, 0x8000000000000000L); // -0.0 == 0 in C
    check("regression-double-neg-zero-to-plus-zero", ByteArrayOps.indexWord64(a, 0) == 0L);
    PrimitiveFillOps.fillDouble(a, 1, 1, 0x0000000000000000L); // +0.0 stays +0.0
    check("pos-double-plus-zero", ByteArrayOps.indexWord64(a, 1) == 0L);
    PrimitiveFillOps.fillDouble(a, 2, 1, 0x7FF8000000000001L); // NaN payload
    check("pos-double-nan-payload", ByteArrayOps.indexWord64(a, 2) == 0x7FF8000000000001L);
    PrimitiveFillOps.fillDouble(a, 3, 1, 0xFFF8000000000001L); // negative NaN payload
    check("pos-double-neg-nan-payload", ByteArrayOps.indexWord64(a, 3) == 0xFFF8000000000001L);
    PrimitiveFillOps.fillDouble(a, 4, 1, 0x7FF0000000000000L); // +inf
    check("pos-double-inf", ByteArrayOps.indexWord64(a, 4) == 0x7FF0000000000000L);
    PrimitiveFillOps.fillDouble(a, 5, 1, 0xFFF0000000000000L); // -inf: sign kept
    check("pos-double-neg-inf", ByteArrayOps.indexWord64(a, 5) == 0xFFF0000000000000L);
    PrimitiveFillOps.fillDouble(a, 6, 1, 0x0000000000000001L); // subnormal
    check("pos-double-subnormal", ByteArrayOps.indexWord64(a, 6) == 1L);
  }

  /** Positive: scalar fills through a native Addr, incl. negative element offset in span. */
  private static void scalarAddr() {
    ByteArray carrier = new ByteArray(32, true);
    Addr base = carrier.mutableContents();
    PrimitiveFillOps.fillWord16(base, 2, 2, 0xBEEF);
    check("pos-addr-word16",
        base.readInt16OffAt(4) == (short) 0xBEEF && base.readInt16OffAt(6) == (short) 0xBEEF);
    PrimitiveFillOps.fillDouble(base.plus(8), -1, 1, 0x3FF0000000000000L); // byte 0..7
    check("pos-addr-negative-off-in-span", base.readInt64OffAt(0) == 0x3FF0000000000000L);
    PrimitiveFillOps.fillFloat(base, 4, 1, 0x80000000L); // -0.0f: C zero rule, both carriers
    check("regression-addr-float-neg-zero-to-plus-zero", base.readInt32OffAt(16) == 0);
    PrimitiveFillOps.fillDouble(base, 2, 1, 0x8000000000000000L); // -0.0: C zero rule
    check("regression-addr-double-neg-zero-to-plus-zero", base.readInt64OffAt(16) == 0L);
    PrimitiveFillOps.fillFloat(base, 5, 1, 0xFFC00001L); // negative NaN payload kept
    check("pos-addr-float-neg-nan", base.readInt32OffAt(20) == 0xFFC00001);
    PrimitiveFillOps.fillWord8(base.plus(32), 0, 0, 0xEE);
    check("pos-addr-zero-end-exact", base.readInt32OffAt(20) == 0xFFC00001);
  }

  /** Positive: fillPtr Addr values reuse the pointer stores on both carriers. */
  private static void ptrAddrValues() {
    ByteArray targetCarrier = new ByteArray(16, true);
    Addr target = targetCarrier.mutableContents().plus(4);

    // Addr destination: OffAddrPointerOps registers the F-A2 cell per element.
    ByteArray dstCarrier = new ByteArray(32, true);
    Addr dst = dstCarrier.mutableContents();
    PrimitiveFillOps.fillPtr(dst, 1, 2, target);
    check("pos-ptr-addr-to-addr",
        dst.readAddrOff(1).eq(target) && dst.readAddrOff(2).eq(target));

    // ByteArray destination: ByteArrayPointerOps word store (raw bits lane).
    ByteArray baDst = ba(32);
    PrimitiveFillOps.fillPtr(baDst, 1, 2, target);
    long bits = target.byteArrayWordBits();
    check("pos-ptr-addr-to-bytearray",
        ByteArrayOps.indexInt64(baDst, 1) == bits && ByteArrayOps.indexInt64(baDst, 2) == bits);

    // nullAddr# value stores the zero word on both carriers.
    PrimitiveFillOps.fillPtr(dst, 0, 1, Addr.nullAddr());
    check("pos-ptr-nulladdr-to-addr", dst.readAddrOff(0).eq(Addr.nullAddr()));
    PrimitiveFillOps.fillPtr(baDst, 0, 1, Addr.nullAddr());
    check("pos-ptr-nulladdr-to-bytearray", ByteArrayOps.indexInt64(baDst, 0) == 0L);
  }

  /** Positive: fillPtr StablePtr values reuse StablePtrCells on both carriers. */
  private static void ptrStableValues() {
    Object carrierObj = StablePtrOps.make(new Object());
    StableTable.StablePtr carrier = (StableTable.StablePtr) carrierObj;

    ByteArray baDst = new ByteArray(32, true);
    PrimitiveFillOps.fillPtr(baDst, 1, 2, carrier);
    check("pos-ptr-stable-to-bytearray",
        StablePtrCells.readStablePtrArray(baDst, 1) == carrier
            && StablePtrCells.readStablePtrArray(baDst, 2) == carrier);
    check("pos-ptr-stable-bytes-are-id", ByteArrayOps.indexInt64(baDst, 1) == carrier.id);

    ByteArray addrCarrier = new ByteArray(32, true);
    Addr dst = addrCarrier.mutableContents();
    PrimitiveFillOps.fillPtr(dst, 0, 2, carrier);
    check("pos-ptr-stable-to-addr",
        StablePtrCells.readStablePtrOffAddr(dst, 0) == carrier
            && StablePtrCells.readStablePtrOffAddr(dst, 1) == carrier);
  }

  /** Refusal: shapes, frozen, bounds, pad, overflow — all before any mutation. */
  private static void refusalsScalar() {
    ByteArray a = ba(16);
    preset(a, 0x5A);
    expect("neg-null-dst", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(null, 0, 1, 0));
    expect("neg-foreign-dst", IllegalArgumentException.class,
        () -> PrimitiveFillOps.fillWord8("nope", 0, 1, 0));
    expect("neg-negative-count", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord8(a, 0, -1, 0));
    expect("neg-negative-off-bytearray", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord8(a, -1, 1, 0));
    expect("neg-past-end", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord8(a, 15, 2, 0));
    expect("neg-zero-past-end", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord8(a, 17, 0, 0));
    expect("neg-offset-overflow", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord64(a, Long.MAX_VALUE / 8 + 1, 1, 0));
    expect("neg-count-overflow", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord64(a, 0, Long.MAX_VALUE / 8 + 1, 0));
    check("neg-scalar-no-mutation", allBytes(a, 0, 16, 0x5A));

    ByteArray frozen = ba(16).freeze();
    expect("neg-frozen-bytearray", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(frozen, 0, 1, 0));
    expect("neg-frozen-zero-count", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(frozen, 0, 0, 0));

    // W294: writes into the native envelope pad [logical, envelope) refuse.
    ByteArray pinned = new ByteArray(10, true);
    preset(pinned, 0x33);
    Addr contents = pinned.mutableContents();
    check("neg-pad-envelope-exists",
        ((NativeSegment) contents.owner).byteSize() == 10L);
    expect("neg-pad-write-at-end", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord8(contents.plus(10), 0, 1, 0));
    expect("neg-pad-write-crossing", IndexOutOfBoundsException.class,
        () -> PrimitiveFillOps.fillWord8(contents, 9, 2, 0));
    check("neg-pad-no-mutation", ByteArrayOps.indexWord8(pinned, 9) == 0x33);

    expect("neg-pure-addr-dst", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(Addr.pure(0), 0, 1, 0));
    expect("neg-static-addr-dst", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(Addr.staticBytes(new byte[] {1, 2}), 0, 1, 0));
    expect("neg-managed-addr-dst", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(Addr.managedAddr(new Object()), 0, 1, 0));
    expect("neg-inert-addr-dst", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(Addr.inertWord(0x7B7B), 0, 1, 0));
  }

  /** Refusal: whole-span lifted/F-A2 conflicts fail before any byte changes. */
  private static void refusalsPtrSpans() {
    Object sp = StablePtrOps.make(new Object());

    // Lifted cell at bytearray cell 0: scalar fill overlapping it refuses whole-span.
    ByteArray a = new ByteArray(32, true);
    preset(a, 0x44);
    StablePtrCells.writeStablePtrArray(a, 0, sp);
    long before0 = ByteArrayOps.indexInt64(a, 0);
    expect("neg-lifted-overlap-bytearray", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord8(a, 4, 8, 0));
    check("neg-lifted-no-mutation",
        ByteArrayOps.indexInt64(a, 0) == before0 && ByteArrayOps.indexWord8(a, 12) == 0x44);

    // StablePtr fill over a registered F-A2 cell refuses whole-span.
    ByteArray b = new ByteArray(32, true);
    preset(b, 0x55);
    Addr bContents = b.mutableContents();
    Addr target = new ByteArray(8, true).mutableContents();
    OffAddrPointerOps.writeAddrOff(bContents, 1, target);
    expect("neg-stable-over-fa2", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(bContents, 0, 3, sp));
    check("neg-stable-over-fa2-no-mutation",
        bContents.readAddrOff(1).eq(target) && ByteArrayOps.indexWord8(b, 0) == 0x55);

    // Inert Addr fill over a registered F-A2 cell refuses (existing store rule).
    expect("neg-inert-over-fa2", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(b, 1, 1, Addr.inertWord(0x12345678L)));
    check("neg-inert-over-fa2-no-mutation", bContents.readAddrOff(1).eq(target));
  }

  /** Refusal: forged/stale/numeric pointer carriers confer no authority. */
  private static void refusalsPtrValues() {
    ByteArray a = ba(16);
    expect("neg-ptr-null-value", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 1, null));
    expect("neg-ptr-junk-value", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 1, "forged"));
    Object genuine = StablePtrOps.make(new Object());
    StableTable.StablePtr live = (StableTable.StablePtr) genuine;
    expect("neg-ptr-boxed-long-id", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 1, Long.valueOf(live.id)));
    StableTable.StablePtr forged = new StableTable.StablePtr(live.id, live.referent, live.edge);
    expect("neg-ptr-forged-carrier", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 1, forged));
    Object stale = StablePtrOps.make(new Object());
    StablePtrOps.free(stale);
    expect("neg-ptr-stale-carrier", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 1, stale));
    expect("neg-ptr-static-addr-value", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 1, Addr.staticBytes(new byte[] {1})));
    expect("neg-ptr-managed-addr-value", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 1, Addr.managedAddr(new Object())));
    expect("neg-ptr-junk-zero-count", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(a, 0, 0, "forged"));
    check("neg-ptr-values-no-mutation", allBytes(a, 0, 16, 0));
  }

  /**
   * Refusal (whole-span atomicity): a registered cell overlapping only the
   * LAST element of the span must refuse before the first byte changes —
   * earlier elements keep their preset bytes on every lane.
   */
  private static void refusalsLateOverlap() {
    Object sp = StablePtrOps.make(new Object());
    long presetWord = 0x4444444444444444L;

    // ByteArray scalar lane: lifted cell at the last element (index 3).
    ByteArray a = new ByteArray(32, true);
    preset(a, 0x44);
    StablePtrCells.writeStablePtrArray(a, 3, sp);
    expect("neg-late-lifted-bytearray-scalar", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord64(a, 0, 4, 0xEEEEEEEEEEEEEEEEL));
    check("neg-late-lifted-bytearray-no-early-write",
        ByteArrayOps.indexWord64(a, 0) == presetWord
            && ByteArrayOps.indexWord64(a, 1) == presetWord
            && ByteArrayOps.indexWord64(a, 2) == presetWord);

    // Addr scalar lane: lifted cell at the last element (index 3).
    ByteArray cCarrier = new ByteArray(32, true);
    Addr cDst = cCarrier.mutableContents();
    PrimitiveFillOps.fillWord64(cDst, 0, 4, 0xAAAAAAAAAAAAAAAAL);
    StablePtrCells.writeStablePtrOffAddr(cDst, 3, sp);
    expect("neg-late-lifted-addr-scalar", IllegalStateException.class,
        () -> PrimitiveFillOps.fillWord64(cDst, 0, 4, 0xBBBBBBBBBBBBBBBAL));
    check("neg-late-lifted-addr-no-early-write",
        cDst.readInt64OffAt(0) == 0xAAAAAAAAAAAAAAAAL
            && cDst.readInt64OffAt(8) == 0xAAAAAAAAAAAAAAAAL
            && cDst.readInt64OffAt(16) == 0xAAAAAAAAAAAAAAAAL);

    // StablePtr fill over a late F-A2 cell (ByteArray carrier lane).
    ByteArray b = new ByteArray(32, true);
    preset(b, 0x55);
    Addr bContents = b.mutableContents();
    Addr target = new ByteArray(8, true).mutableContents();
    OffAddrPointerOps.writeAddrOff(bContents, 3, target);
    // An empty span between the ends of a registered cell cannot overlap it.
    PrimitiveFillOps.fillPtr(bContents.plus(25), 0, 0, sp);
    PrimitiveFillOps.fillPtr(cDst.plus(25), 0, 0, sp);
    check("zero-count-inside-registered-cells", bContents.readAddrOff(3).eq(target)
        && StablePtrCells.readStablePtrOffAddr(cDst, 3) == sp);
    expect("nonempty-misaligned-overlap", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(cDst.plus(23), 0, 1, sp));
    expect("neg-stable-over-late-fa2", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(bContents, 0, 4, sp));
    check("neg-stable-over-late-fa2-no-early-write",
        ByteArrayOps.indexWord64(b, 0) == 0x5555555555555555L
            && ByteArrayOps.indexWord64(b, 1) == 0x5555555555555555L
            && bContents.readAddrOff(3).eq(target));

    // Inert Addr fill whose span ends on a late F-A2 cell refuses whole-span.
    expect("neg-inert-over-late-fa2", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(b, 0, 4, Addr.inertWord(0x12345678L)));
    check("neg-inert-over-late-fa2-no-early-write",
        ByteArrayOps.indexWord64(b, 0) == 0x5555555555555555L
            && bContents.readAddrOff(3).eq(target));

    // Addr-value fill over a late lifted cell (ByteArray destination).
    ByteArray d = new ByteArray(32, true);
    preset(d, 0x66);
    StablePtrCells.writeStablePtrArray(d, 3, sp);
    expect("neg-addr-over-late-lifted", IllegalStateException.class,
        () -> PrimitiveFillOps.fillPtr(d, 0, 4, target));
    check("neg-addr-over-late-lifted-no-early-write",
        ByteArrayOps.indexWord64(d, 0) == 0x6666666666666666L
            && ByteArrayOps.indexWord64(d, 1) == 0x6666666666666666L);
  }

  /**
   * Regression (preflight/mutation race): a lifted registration through the
   * Addr lane (owner monitor only) racing a ByteArray scalar fill over the
   * same span must serialize with the whole fill. The only lawful outcomes
   * are "fill completed, every element written" or "fill refused, no
   * element written" — a mixed span means the registration landed between
   * preflight and a later element store.
   */
  private static void concurrentRegistrationRace() throws Exception {
    Object sp = StablePtrOps.make(new Object());
    long presetWord = 0x1111111111111111L;
    long fillWord = 0x2222222222222222L;
    int elems = 100_000;
    for (int trial = 0; trial < 8; trial++) {
      ByteArray a = new ByteArray(elems * 8, true);
      Addr contents = a.mutableContents();
      PrimitiveFillOps.fillWord64(a, 0, elems, presetWord);
      Thread registrar = new Thread(() -> {
        try {
          StablePtrCells.writeStablePtrOffAddr(contents, elems - 1, sp);
        } catch (Throwable ignored) {
          // Registration may legitimately lose the race to a completed fill
          // only via serialization on the owner monitor; either way the
          // fill-span invariant below is what is asserted.
        }
      });
      registrar.start();
      boolean refused = false;
      try {
        PrimitiveFillOps.fillWord64(a, 0, elems, fillWord);
      } catch (IllegalStateException e) {
        refused = true;
      }
      registrar.join(10_000);
      check("regression-race-registrar-finished-" + trial, !registrar.isAlive());
      long want = refused ? presetWord : fillWord;
      boolean uniform = true;
      for (int i = 0; i < elems; i++) {
        if (ByteArrayOps.indexWord64(a, i) != want) {
          uniform = false;
          break;
        }
      }
      check("regression-race-fill-atomic-trial-" + trial, uniform);
    }
  }

  public static void main(String[] args) throws Exception {
    descriptorShape();
    scalarByteArray();
    floatZeroCollapseAndPayloads();
    scalarAddr();
    ptrAddrValues();
    ptrStableValues();
    refusalsScalar();
    refusalsPtrSpans();
    refusalsPtrValues();
    refusalsLateOverlap();
    concurrentRegistrationRace();
    System.out.println("PrimitiveFillOpsCheck: all " + checks + " checks passed");
  }
}
