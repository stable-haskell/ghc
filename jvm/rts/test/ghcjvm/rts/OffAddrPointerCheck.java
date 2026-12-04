// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.Map;

/**
 * Focused Q2 offaddr-pointer lane checks (Goal 0024 full campaign): the
 * frozen F-A2 trusted-cell contract exercised through {@link
 * OffAddrPointerOps} and the reused {@link Addr#readAddrOff(long)} load.
 *
 * <p>This check acts as the trusted in-package producer: it writes raw
 * pointer words and publishes cell tables through the package-private
 * install API, exactly as the real IPE producer will. It pins
 * span/overflow/negative-index behavior on both the element (x8) and
 * Word8As (byte) views, registered roundtrips, unregistered/stale/closed
 * refusals with exact messages, the Word8As scale (aligned offsets address
 * bytes, not elements; unaligned offsets refuse loudly), and the
 * write-then-read honesty rule (guest writes store raw words; only
 * trusted-registered cells load).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.OffAddrPointerCheck}.
 */
public final class OffAddrPointerCheck {
  private OffAddrPointerCheck() {}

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
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  /** Like {@link #expect}, additionally asserting the refusal message names the cause. */
  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && failure.getMessage() != null
          && failure.getMessage().contains(cause)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got " + failure,
          failure);
    }
    throw new AssertionError(
        name + ": expected " + type.getSimpleName() + " caused by '" + cause + "'");
  }

  private static void descriptorShape() throws Exception {
    Method readAt = OffAddrPointerOps.class.getMethod("readAddrOffAt", Addr.class, long.class);
    check("helper-readAt-public-static",
        Modifier.isPublic(readAt.getModifiers()) && Modifier.isStatic(readAt.getModifiers())
            && readAt.getReturnType() == Addr.class);
    Method writeElem = OffAddrPointerOps.class.getMethod("writeAddrOff",
        Addr.class, long.class, Addr.class);
    check("helper-writeElem-public-static-void",
        Modifier.isPublic(writeElem.getModifiers()) && Modifier.isStatic(writeElem.getModifiers())
            && writeElem.getReturnType() == void.class);
    Method writeAt = OffAddrPointerOps.class.getMethod("writeAddrOffAt",
        Addr.class, long.class, Addr.class);
    check("helper-writeAt-public-static-void",
        Modifier.isPublic(writeAt.getModifiers()) && Modifier.isStatic(writeAt.getModifiers())
            && writeAt.getReturnType() == void.class);
    int publicCount = 0;
    for (Method m : OffAddrPointerOps.class.getDeclaredMethods()) {
      if (Modifier.isPublic(m.getModifiers())) {
        publicCount++;
      }
    }
    check("helper-three-public-only", publicCount == 3);
    // B3 (perf-rts-thread-ops-b3): the unaligned arm lives in one private
    // cold helper so the hot entry carries zero invokedynamic concats; the
    // public F-A2 surface is unchanged (still exactly three entries).
    check("helper-one-private-cold-helper",
        OffAddrPointerOps.class.getDeclaredMethods().length == 4);
    // No new storage: the helper holds no table, no registry, no fields at all.
    check("helper-no-fields", OffAddrPointerOps.class.getDeclaredFields().length == 0);
    check("helper-no-nested", OffAddrPointerOps.class.getDeclaredClasses().length == 0);
    Constructor<?> ctor = OffAddrPointerOps.class.getDeclaredConstructor();
    check("helper-private-ctor", Modifier.isPrivate(ctor.getModifiers()));
  }

  private static void helperNullRefusals() {
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      expectMsg("readAt-null-base", IllegalStateException.class, "null Addr",
          () -> OffAddrPointerOps.readAddrOffAt(null, 0));
      expectMsg("writeElem-null-base", IllegalStateException.class, "null base Addr",
          () -> OffAddrPointerOps.writeAddrOff(null, 0, base));
      expectMsg("writeElem-null-value", IllegalStateException.class, "null value Addr",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, null));
      expectMsg("writeAt-null-base", IllegalStateException.class, "null base Addr",
          () -> OffAddrPointerOps.writeAddrOffAt(null, 0, base));
      expectMsg("writeAt-null-value", IllegalStateException.class, "null value Addr",
          () -> OffAddrPointerOps.writeAddrOffAt(base, 0, null));
    }
  }

  /** Guest writes store raw machine words; the bytes are exactly observable. */
  private static void elementWriteBytes() {
    try (NativeSegment seg = new NativeSegment(32);
        NativeSegment target = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      // Native value: absolute address bits at index 1 -> bytes 8..15.
      OffAddrPointerOps.writeAddrOff(base, 1, target.addr(4));
      check("writeElem-native-bits", seg.getLong(8) == target.baseAddress() + 4);
      check("writeElem-native-neighbors", seg.getLong(0) == 0 && seg.getLong(16) == 0);
      // Pure value: identity token bits verbatim.
      OffAddrPointerOps.writeAddrOff(base, 0, Addr.pure(0x1234L));
      check("writeElem-pure-bits", seg.getLong(0) == 0x1234L);
      OffAddrPointerOps.writeAddrOff(base, 2, Addr.pure(-1L));
      check("writeElem-pure-negative-bits", seg.getLong(16) == -1L);
      // Null value: zero word.
      OffAddrPointerOps.writeAddrOff(base, 3, Addr.nullAddr());
      check("writeElem-null-zero", seg.getLong(24) == 0L);
      // Byte-offset twin: offset 8 aliases element index 1.
      for (long i = 0; i < 32; i++) {
        seg.setByte(i, (byte) 0);
      }
      OffAddrPointerOps.writeAddrOffAt(base, 8, target.addr(0));
      check("writeAt-native-bits", seg.getLong(8) == target.baseAddress());
      OffAddrPointerOps.writeAddrOffAt(base, 0, Addr.pure(0x77L));
      check("writeAt-pure-bits", seg.getLong(0) == 0x77L);
      OffAddrPointerOps.writeAddrOffAt(base, 16, Addr.nullAddr());
      check("writeAt-null-zero", seg.getLong(16) == 0L);
      // Byte offset 1 touches bytes 1..8: no x8 scaling on the At view.
      OffAddrPointerOps.writeAddrOffAt(base, 1, Addr.pure(0x0102030405060708L));
      check("writeAt-scale-bytes1to8", seg.getByte(1) == (byte) 0x08
          && seg.getByte(8) == (byte) 0x01 && seg.getByte(0) == (byte) 0x77);
    }
  }

  /**
   * Typed NATIVE stores register their cell (Goal 0024 amendment
   * 0bd916c6): the stored owner/offset loads back. Raw nonzero words
   * without a registration still refuse, as do PURE words, while a
   * stored zero still maps to null.
   */
  private static void writeThenReadHonesty() {
    try (NativeSegment seg = new NativeSegment(32);
        NativeSegment target = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      // Typed NATIVE store with no prior table: registers cell 0.
      OffAddrPointerOps.writeAddrOff(base, 0, target.addr(0));
      Addr gotElem = base.readAddrOff(0);
      check("elem-written-registered",
          gotElem.profile() == Addr.Profile.NATIVE && gotElem.owner == target
              && gotElem.token == 0);
      OffAddrPointerOps.writeAddrOffAt(base, 8, target.addr(4));
      Addr gotAt = OffAddrPointerOps.readAddrOffAt(base, 8);
      check("at-written-registered",
          gotAt.profile() == Addr.Profile.NATIVE && gotAt.owner == target && gotAt.token == 4);
      OffAddrPointerOps.writeAddrOff(base, 2, Addr.pure(0x1234L));
      expectMsg("pure-written-unregistered", IllegalStateException.class,
          "unregistered pointer cell", () -> base.readAddrOff(2));
      // Stored zero (via null write) loads as null on both views.
      OffAddrPointerOps.writeAddrOff(base, 3, Addr.nullAddr());
      check("elem-null-roundtrip", base.readAddrOff(3).eq(Addr.nullAddr()));
      OffAddrPointerOps.writeAddrOffAt(base, 0, Addr.nullAddr());
      check("at-null-roundtrip-zero",
          OffAddrPointerOps.readAddrOffAt(base, 0).eq(Addr.nullAddr()));
    }
  }

  /** Trusted-registered cells load identically through both views. */
  private static void registeredRoundtrips() {
    try (NativeSegment seg = new NativeSegment(32);
        NativeSegment target = new NativeSegment(16)) {
      target.setLong(4, 0x0A0B0C0D0E0F1011L);
      long bits = target.baseAddress() + 4;
      seg.setLong(8, bits);
      seg.setLong(16, 0L);
      Addr.installPointerCells(seg, Map.of(8L, new Addr.PointerTarget(target, 4)));
      Addr base = seg.addr(0);
      Addr viaElem = base.readAddrOff(1);
      check("registered-elem-profile",
          viaElem.profile() == Addr.Profile.NATIVE && viaElem.token == 4 && viaElem.owner == target);
      check("registered-elem-bytes", viaElem.readInt64OffAt(0) == 0x0A0B0C0D0E0F1011L);
      Addr viaAt = OffAddrPointerOps.readAddrOffAt(base, 8);
      check("registered-at-matches-elem",
          viaAt.profile() == Addr.Profile.NATIVE && viaAt.token == 4 && viaAt.owner == target);
      // Zero cell with a live table still maps to null.
      check("registered-zero-null", base.readAddrOff(2).eq(Addr.nullAddr()));
      check("registered-at-zero-null",
          OffAddrPointerOps.readAddrOffAt(base, 16).eq(Addr.nullAddr()));
      // Negative aligned offsets stay in span: token 16 + off -16 -> cell 0.
      seg.setLong(0, target.baseAddress());
      Addr.installPointerCells(seg, Map.of(8L, new Addr.PointerTarget(target, 4),
          0L, new Addr.PointerTarget(target, 0)));
      check("negative-aligned-at",
          OffAddrPointerOps.readAddrOffAt(seg.addr(16), -16).token == 0);
      check("negative-aligned-elem", seg.addr(16).readAddrOff(-2).token == 0);
    }
  }

  /** End-exact targets transport through the helper; byte dereference faults. */
  private static void endExactTransport() {
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment target = new NativeSegment(8)) {
      seg.setLong(0, target.baseAddress() + 8);
      Addr.installPointerCells(seg, Map.of(0L, new Addr.PointerTarget(target, 8)));
      Addr end = OffAddrPointerOps.readAddrOffAt(seg.addr(0), 0);
      check("end-exact-token", end.token == 8);
      expect("end-exact-deref", IndexOutOfBoundsException.class, () -> end.readInt8Off(0));
      check("end-exact-prev", end.plus(-1).readInt8Off(0) == target.getByte(7));
    }
  }

  /**
   * A RAW word overwrite of a registered cell makes later loads
   * stale-refuse; a TYPED overwrite retargets the record instead (Goal
   * 0024 amendment 0bd916c6), so the load follows the new owner.
   */
  private static void staleRefusals() {
    try (NativeSegment seg = new NativeSegment(24);
        NativeSegment target = new NativeSegment(16);
        NativeSegment other = new NativeSegment(16)) {
      long exact = target.baseAddress() + 4;
      seg.setLong(0, exact);
      seg.setLong(8, exact);
      Addr.installPointerCells(seg, Map.of(0L, new Addr.PointerTarget(target, 4),
          8L, new Addr.PointerTarget(target, 4)));
      Addr base = seg.addr(0);
      check("stale-setup", base.readAddrOff(0).token == 4);
      // Typed overwrite with a different target's word: the record is
      // replaced (retarget), so the load succeeds on the new owner.
      OffAddrPointerOps.writeAddrOff(base, 0, other.addr(0));
      Addr retargetElem = base.readAddrOff(0);
      check("stale-word-elem-retarget",
          retargetElem.owner == other && retargetElem.token == 0);
      OffAddrPointerOps.writeAddrOffAt(base, 8, other.addr(0));
      Addr retargetAt = OffAddrPointerOps.readAddrOffAt(base, 8);
      check("stale-word-at-retarget",
          retargetAt.owner == other && retargetAt.token == 0);
      // Raw overwrite of a registered cell keeps the stale-word message:
      // registered cell, mismatched bits, not the unknown-cell one.
      seg.setLong(0, target.baseAddress() + 12);
      expectMsg("stale-word-elem-raw", IllegalStateException.class,
          "stale or unregistered pointer word", () -> base.readAddrOff(0));
      // Unregistered cell (no entry at all) keeps its own message.
      seg.setLong(16, other.baseAddress());
      expectMsg("unknown-cell-elem", IllegalStateException.class,
          "unregistered pointer cell", () -> base.readAddrOff(2));
      expectMsg("unknown-cell-at", IllegalStateException.class,
          "unregistered pointer cell", () -> OffAddrPointerOps.readAddrOffAt(base, 16));
    }
  }

  /**
   * Word8As scale probes: aligned offsets address bytes (offset 8 == cell
   * 8, where the element view would read cell 64); unaligned offsets
   * refuse loudly even for zero words.
   */
  private static void word8Scale() {
    try (NativeSegment seg = new NativeSegment(72);
        NativeSegment target = new NativeSegment(8)) {
      seg.setLong(8, target.baseAddress());
      Addr.installPointerCells(seg, Map.of(8L, new Addr.PointerTarget(target, 0)));
      Addr base = seg.addr(0);
      // Offset 8 names cell 8 (bytes 8..15); element index 8 would name
      // cell 64. The registered cell is visible at offset 8 only.
      check("scale-at8-cell8", OffAddrPointerOps.readAddrOffAt(base, 8).owner == target);
      check("scale-elem1-cell8", base.readAddrOff(1).owner == target);
      // Element index 8 names cell 64 (bytes 64..71), a different cell:
      // a nonzero word there without its own entry refuses.
      seg.setLong(64, target.baseAddress());
      expectMsg("scale-elem8-cell64-distinct", IllegalStateException.class,
          "unregistered pointer cell", () -> base.readAddrOff(8));
      // Every unaligned offset in the first two cells refuses, including
      // over all-zero words (shape checks precede the zero rule).
      for (long off = 1; off < 8; off++) {
        final long at = off;
        expectMsg("scale-unaligned-" + at, IllegalStateException.class,
            "unaligned byte offset", () -> OffAddrPointerOps.readAddrOffAt(base, at));
      }
      final long fifteen = 15;
      expectMsg("scale-unaligned-15", IllegalStateException.class,
          "unaligned byte offset", () -> OffAddrPointerOps.readAddrOffAt(base, fifteen));
      // A zero unaligned word still refuses (not null).
      seg.setLong(24, 0L);
      expectMsg("scale-unaligned-zero-word", IllegalStateException.class,
          "unaligned byte offset", () -> OffAddrPointerOps.readAddrOffAt(base, 25));
    }
  }

  private static void spansOverflow() {
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      // Partial cell: 16-byte owner, cell at 9 needs bytes 9..16.
      expect("span-partial-elem", IndexOutOfBoundsException.class,
          () -> base.plus(9).readAddrOff(0));
      expect("span-partial-at", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.readAddrOffAt(base.plus(1), 8));
      // Negative out-of-span on both views.
      expect("span-negative-elem", IndexOutOfBoundsException.class,
          () -> base.readAddrOff(-1));
      expect("span-negative-at", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.readAddrOffAt(base, -8));
      // Element scale overflow/underflow.
      expect("span-mul-max", IndexOutOfBoundsException.class,
          () -> base.readAddrOff(Long.MAX_VALUE));
      expect("span-mul-min", IndexOutOfBoundsException.class,
          () -> base.readAddrOff(Long.MIN_VALUE));
      // Word8As: Long.MAX_VALUE is unaligned (refusal), Long.MAX_VALUE - 7
      // is aligned (span fault); Long.MIN_VALUE is aligned (span fault).
      expectMsg("span-max-unaligned", IllegalStateException.class,
          "unaligned byte offset",
          () -> OffAddrPointerOps.readAddrOffAt(base, Long.MAX_VALUE));
      expect("span-max7-span", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.readAddrOffAt(base, Long.MAX_VALUE - 7));
      expect("span-min-span", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.readAddrOffAt(base, Long.MIN_VALUE));
      // Add overflow: token near MAX + aligned offset 8.
      Addr nearMax = base.plus(Long.MAX_VALUE);
      expect("span-add-overflow-at", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.readAddrOffAt(nearMax, 8));
      // Write-side spans and overflow (null value: zero bits, valid).
      expect("span-write-elem-past-end", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.writeAddrOff(base, 2, Addr.nullAddr()));
      expect("span-write-at-past-end", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.writeAddrOffAt(base, 16, Addr.nullAddr()));
      expect("span-write-elem-negative", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.writeAddrOff(base, -1, Addr.nullAddr()));
      expect("span-write-at-negative", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.writeAddrOffAt(base, -1, Addr.nullAddr()));
      expect("span-write-elem-mulmax", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.writeAddrOff(base, Long.MAX_VALUE, Addr.nullAddr()));
      expect("span-write-at-addmax", IndexOutOfBoundsException.class,
          () -> OffAddrPointerOps.writeAddrOffAt(nearMax, 8, Addr.nullAddr()));
    }
  }

  /** Refused writes leave memory unchanged (bytewise). */
  private static void refusedWritesUnchanged() {
    try (NativeSegment seg = new NativeSegment(16)) {
      for (long i = 0; i < 16; i++) {
        seg.setByte(i, (byte) 0x5a);
      }
      Addr base = seg.addr(0);
      try {
        OffAddrPointerOps.writeAddrOff(base, 2, Addr.nullAddr());
      } catch (IndexOutOfBoundsException expected) {
        // counted by the bytewise check below
      }
      try {
        OffAddrPointerOps.writeAddrOffAt(base, 9, Addr.nullAddr());
      } catch (IndexOutOfBoundsException expected) {
        // counted by the bytewise check below
      }
      boolean clean = true;
      for (long i = 0; i < 16; i++) {
        clean &= seg.getByte(i) == (byte) 0x5a;
      }
      check("refused-writes-unchanged", clean);
    }
  }

  private static void profilesClosed() {
    // Pure and static bases refuse on every helper path.
    expectMsg("pure-readAt", IllegalStateException.class, "wrong-profile",
        () -> OffAddrPointerOps.readAddrOffAt(Addr.pure(0), 0));
    expectMsg("pure-writeElem", IllegalStateException.class, "requires a NATIVE destination",
        () -> OffAddrPointerOps.writeAddrOff(Addr.pure(7), 0, Addr.nullAddr()));
    expectMsg("pure-writeAt", IllegalStateException.class, "requires a NATIVE destination",
        () -> OffAddrPointerOps.writeAddrOffAt(Addr.pure(7), 0, Addr.nullAddr()));
    Addr st = Addr.staticBytes(new byte[16]);
    expectMsg("static-readAt", IllegalStateException.class, "static Addr",
        () -> OffAddrPointerOps.readAddrOffAt(st, 0));
    expectMsg("static-writeElem", IllegalStateException.class, "static Addr",
        () -> OffAddrPointerOps.writeAddrOff(st, 0, Addr.nullAddr()));
    expectMsg("static-writeAt", IllegalStateException.class, "static Addr",
        () -> OffAddrPointerOps.writeAddrOffAt(st, 0, Addr.nullAddr()));
    // Closed base refuses on every helper path.
    NativeSegment cs = new NativeSegment(16);
    Addr closed = cs.addr(0);
    cs.close();
    expectMsg("closed-readAt", IllegalStateException.class, "closed or missing",
        () -> OffAddrPointerOps.readAddrOffAt(closed, 0));
    expectMsg("closed-writeElem", IllegalStateException.class, "on a closed source owner",
        () -> OffAddrPointerOps.writeAddrOff(closed, 0, Addr.nullAddr()));
    expectMsg("closed-writeAt", IllegalStateException.class, "on a closed source owner",
        () -> OffAddrPointerOps.writeAddrOffAt(closed, 0, Addr.nullAddr()));
  }

  /** Static-literal and closed-owner values refuse; the base is untouched. */
  private static void valueRefusals() {
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr base = seg.addr(0);
      Addr staticValue = Addr.staticBytes(new byte[] {1, 2, 3});
      expectMsg("static-value-elem", IllegalStateException.class, "STATIC target Addr",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, staticValue));
      expectMsg("static-value-at", IllegalStateException.class, "STATIC target Addr",
          () -> OffAddrPointerOps.writeAddrOffAt(base, 0, staticValue));
      NativeSegment vt = new NativeSegment(8);
      Addr closedValue = vt.addr(0);
      vt.close();
      expectMsg("closed-value-elem", IllegalStateException.class, "closed or missing",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, closedValue));
      expectMsg("closed-value-at", IllegalStateException.class, "closed or missing",
          () -> OffAddrPointerOps.writeAddrOffAt(base, 0, closedValue));
      check("value-refusal-bytes-zero", seg.getLong(0) == 0L);
    }
  }

  private static void closedTarget() {
    NativeSegment seg = new NativeSegment(16);
    NativeSegment target = new NativeSegment(8);
    seg.setLong(0, target.baseAddress());
    seg.setLong(8, target.baseAddress());
    Addr.installPointerCells(seg, Map.of(0L, new Addr.PointerTarget(target, 0),
        8L, new Addr.PointerTarget(target, 0)));
    check("closed-target-before-elem", seg.addr(0).readAddrOff(0).owner == target);
    check("closed-target-before-at",
        OffAddrPointerOps.readAddrOffAt(seg.addr(0), 8).owner == target);
    target.close();
    expectMsg("closed-target-elem", IllegalStateException.class, "target closed",
        () -> seg.addr(0).readAddrOff(0));
    expectMsg("closed-target-at", IllegalStateException.class, "target closed",
        () -> OffAddrPointerOps.readAddrOffAt(seg.addr(0), 8));
    seg.close();
  }

  private static void run() throws Throwable {
    descriptorShape();
    helperNullRefusals();
    elementWriteBytes();
    writeThenReadHonesty();
    registeredRoundtrips();
    endExactTransport();
    staleRefusals();
    word8Scale();
    spansOverflow();
    refusedWritesUnchanged();
    profilesClosed();
    valueRefusals();
    closedTarget();
    System.out.println("offaddrpointer-checks " + checks);
  }

  public static void main(String[] args) throws Throwable {
    run();
  }
}
