// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;
import java.util.Arrays;
import java.util.Map;

/**
 * Focused witness, carrier-identity, lane, absolute-alignment, and refusal
 * checks for the pointer-cell-aware atomic pointer CAS and exchange ({@code
 * atomicCasAddrAddr#}, {@code atomicExchangeAddrAddr#}).
 *
 * <p>Registered-cell roundtrips live here (same package as the
 * package-private F-A2/L-StablePtr install APIs); the compiler-side
 * {@code ghcjvm.compiler.AddrPointerAtomicCheck} pins the emitters and
 * covers everything reachable without registration.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -Xverify:all -cp <rts-classes>:<this> ghcjvm.rts.AddrPointerAtomicCheck}.
 */
public final class AddrPointerAtomicCheck {
  private static int checks;

  private AddrPointerAtomicCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void refuses(String name, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
      throw new AssertionError(name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError(name, failure);
      }
      checks++;
    }
  }

  /** Write the raw word first, then release-publish the single-cell table (F-A2 order). */
  private static void install(NativeSegment src, long cell, NativeSegment target, long targetOff) {
    src.setLong(cell, target.baseAddress() + targetOff);
    Addr.installPointerCells(src, Map.of(cell, new Addr.PointerTarget(target, targetOff)));
  }

  private static void descriptorShape() throws Exception {
    var cas = AddrPointerAtomicOps.class.getMethod(
        "casAddr", Addr.class, Addr.class, Addr.class);
    check("descriptor-cas-public-addr",
        java.lang.reflect.Modifier.isPublic(cas.getModifiers())
            && java.lang.reflect.Modifier.isStatic(cas.getModifiers())
            && cas.getReturnType() == Addr.class);
    var xchg = AddrPointerAtomicOps.class.getMethod("exchangeAddr", Addr.class, Addr.class);
    check("descriptor-xchg-public-addr",
        java.lang.reflect.Modifier.isPublic(xchg.getModifiers())
            && java.lang.reflect.Modifier.isStatic(xchg.getModifiers())
            && xchg.getReturnType() == Addr.class);
  }

  private static void exchangeRegistered() {
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      src.setLong(8, t2.baseAddress());
      Addr.installPointerCells(src, Map.of(
          0L, new Addr.PointerTarget(t0, 0),
          8L, new Addr.PointerTarget(t2, 0)));
      Addr base = src.addr(0);
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
      check("xchg-prior-profile",
          prior.profile() == Addr.Profile.NATIVE && prior.token == 0 && prior.owner == t0);
      check("xchg-cell-now-update", src.getLong(0) == t1.baseAddress());
      // Adjacent registered cell untouched: still reconstructs exactly.
      Addr adj = base.readAddrOff(1);
      check("xchg-adjacent-untouched",
          adj.profile() == Addr.Profile.NATIVE && adj.token == 0 && adj.owner == t2);
    }
  }

  private static void exchangeZero() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = src.addr(0);
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
      check("xchg-zero-prior-null",
          prior.profile() == Addr.Profile.PURE && prior.token == 0);
      check("xchg-zero-cell-now-update", src.getLong(0) == t1.baseAddress());
    }
  }

  private static void casWin() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t1.addr(0));
      check("cas-win-witness",
          witness.profile() == Addr.Profile.NATIVE && witness.token == 0 && witness.owner == t0);
      check("cas-win-cell-now-update", src.getLong(0) == t1.baseAddress());
    }
    // Null-to-target on an unregistered zero cell: raw 0 matches, witness is null.
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, Addr.nullAddr(), t1.addr(0));
      check("cas-null-win-witness-null",
          witness.profile() == Addr.Profile.PURE && witness.token == 0);
      check("cas-null-win-cell-now-update", src.getLong(0) == t1.baseAddress());
    }
  }

  private static void casLoss() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t9 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      long before = src.getLong(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t9.addr(0), t9.addr(0));
      check("cas-loss-witness-prior",
          witness.profile() == Addr.Profile.NATIVE && witness.token == 0 && witness.owner == t0);
      check("cas-loss-no-store", src.getLong(0) == before);
      // Operand-order mutant kill: (expect=current-as-update, update=current)
      // with a wrong expect loses and stores nothing.
      Addr order = AddrPointerAtomicOps.casAddr(base, t9.addr(0), t0.addr(0));
      check("cas-order-loses",
          order.owner == t0 && src.getLong(0) == before);
      // And the correctly ordered CAS wins.
      Addr win = AddrPointerAtomicOps.casAddr(base, t0.addr(0), t9.addr(0));
      check("cas-order-wins",
          win.owner == t0 && src.getLong(0) == t9.baseAddress());
    }
  }

  private static void unregisteredRefusal() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      src.setLong(0, 0x0102030405060708L);
      Addr base = src.addr(0);
      refuses("xchg-unregistered", () -> AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0)),
          IllegalStateException.class);
      // Decode refusal is post-store for exchange: the update word committed.
      check("xchg-unregistered-post-store", src.getLong(0) == t1.baseAddress());
    }
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      src.setLong(0, 0x0102030405060708L);
      Addr base = src.addr(0);
      // Raw loss (expect 0 != garbage): no store, witness decode refuses.
      refuses("cas-unregistered-loss", () -> AddrPointerAtomicOps.casAddr(
          base, Addr.nullAddr(), t1.addr(0)), IllegalStateException.class);
      check("cas-unregistered-loss-no-store", src.getLong(0) == 0x0102030405060708L);
    }
  }

  private static void staleRefusal() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      // Unsynchronized raw-native mutation versus the table (UNQUALIFIED
      // writer); the pointer-typed load of the witness must fail loud.
      src.setLong(0, 0x1111111111111111L);
      Addr base = src.addr(0);
      refuses("xchg-stale", () -> AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0)),
          IllegalStateException.class);
    }
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      src.setLong(0, 0x1111111111111111L);
      Addr base = src.addr(0);
      // Raw match (expect carries the stale word's token shape is
      // impossible for pure, so CAS with a wrong native expect loses)...
      refuses("cas-stale-loss", () -> AddrPointerAtomicOps.casAddr(
          base, t1.addr(0), t1.addr(0)), IllegalStateException.class);
      check("cas-stale-loss-no-store", src.getLong(0) == 0x1111111111111111L);
    }
  }

  private static void removedEntry() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      check("removed-entry-baseline",
          base.readAddrOff(0).owner == t0);
      // A replacing install without this cell removes the entry; the raw
      // word is unchanged but the witness no longer decodes.
      Addr.installPointerCells(src, Map.of());
      refuses("removed-entry-xchg", () -> AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0)),
          IllegalStateException.class);
      // Repair note: the exchange above now publishes {0:t1} (typed-cell
      // publication), so re-remove the entry to keep testing CAS refusal
      // against a removed entry. The raw word is W1, the expectation W0:
      // the CAS loses without storing and the W1 witness refuses.
      Addr.installPointerCells(src, Map.of());
      refuses("removed-entry-cas", () -> AddrPointerAtomicOps.casAddr(
          base, t0.addr(0), t1.addr(0)), IllegalStateException.class);
    }
  }

  private static void closedTarget() {
    NativeSegment t0 = new NativeSegment(8);
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      t0.close();
      Addr base = src.addr(0);
      refuses("closed-target-xchg", () -> AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0)),
          IllegalStateException.class);
      // Post-store commit still happened; the decode refused.
      check("closed-target-xchg-post-store", src.getLong(0) == t1.baseAddress());
    } finally {
      // Already closed; close is CAS-idempotent (second close is a no-op).
      t0.close();
    }
  }

  private static void liftedIntersect() {
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t1 = new NativeSegment(8)) {
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(src, Map.of(0L, (Object) carrier));
        Addr base = src.addr(0);
        long before = src.getLong(0);
        refuses("lifted-exact-xchg",
            () -> AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0)),
            IllegalStateException.class);
        refuses("lifted-exact-cas",
            () -> AddrPointerAtomicOps.casAddr(base, Addr.nullAddr(), t1.addr(0)),
            IllegalStateException.class);
        // Guard refusals are pre-store: the cell is untouched.
        check("lifted-exact-no-store", src.getLong(0) == before);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    // Partial overlap (lifted cell at token+4 over an 8-byte lane) refuses too.
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t1 = new NativeSegment(8)) {
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(src, Map.of(4L, (Object) carrier));
        Addr base = src.addr(0);
        refuses("lifted-partial-xchg",
            () -> AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0)),
            IllegalStateException.class);
        refuses("lifted-partial-cas",
            () -> AddrPointerAtomicOps.casAddr(base, Addr.nullAddr(), t1.addr(0)),
            IllegalStateException.class);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void liftedAdjacentDisjoint() {
    // Adjacent lifted cell (token+8, disjoint range): the op proceeds and
    // the carrier is preserved identically (no silent overwrite).
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t0 = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        install(src, 0, t0, 0);
        StablePtrCells.installStablePtrCells(src, Map.of(8L, (Object) carrier));
        Addr base = src.addr(0);
        Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
        check("lifted-adjacent-prior", prior.owner == t0);
        check("lifted-adjacent-carrier-identical",
            StablePtrCells.readStablePtrOffAddr(base, 1) == carrier);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    // Disjoint below (base token 8, lifted cell at 0): proceeds.
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t1 = new NativeSegment(8)) {
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(src, Map.of(0L, (Object) carrier));
        Addr base = src.addr(8);
        Addr prior = AddrPointerAtomicOps.exchangeAddr(base, t1.addr(0));
        check("lifted-disjoint-zero-prior-null",
            prior.profile() == Addr.Profile.PURE && prior.token == 0);
        check("lifted-disjoint-carrier-identical",
            StablePtrCells.readStablePtrOffAddr(src.addr(0), 0) == carrier);
      } finally {
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void laneRefusals() {
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr good = t1.addr(0);
      refuses("lane-null-base-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(null, good), IllegalStateException.class);
      refuses("lane-null-base-cas",
          () -> AddrPointerAtomicOps.casAddr(null, Addr.nullAddr(), good),
          IllegalStateException.class);
      refuses("lane-pure-base-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(Addr.pure(0), good),
          IllegalStateException.class);
      refuses("lane-pure-base-cas",
          () -> AddrPointerAtomicOps.casAddr(Addr.pure(0), Addr.nullAddr(), good),
          IllegalStateException.class);
      Addr staticBase = Addr.staticBytes(new byte[16]);
      refuses("lane-static-base-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(staticBase, good),
          IllegalStateException.class);
      refuses("lane-static-base-cas",
          () -> AddrPointerAtomicOps.casAddr(staticBase, Addr.nullAddr(), good),
          IllegalStateException.class);
      // Absolute-alignment lane: the old token-relative token-4 probe is
      // corrected to a deterministically absolute-misaligned token (a
      // sliced/borrowed base can align token 4 absolutely, and can
      // misalign token 0; both shapes are covered below).
      long alignedToken = (8 - (src.baseAddress() & 7)) & 7;
      long unalignedToken = (alignedToken + 4) & 7;
      check("lane-unaligned-token-in-span", unalignedToken >= 0 && unalignedToken + 8 <= 16);
      check("lane-unaligned-token-absolute-misaligned",
          ((src.baseAddress() + unalignedToken) & 7) != 0);
      final long misTok = unalignedToken;
      refuses("lane-unaligned-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(src.addr(misTok), good),
          IndexOutOfBoundsException.class);
      refuses("lane-unaligned-cas",
          () -> AddrPointerAtomicOps.casAddr(src.addr(misTok), Addr.nullAddr(), good),
          IndexOutOfBoundsException.class);
      refuses("lane-out-of-span-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(src.addr(16), good),
          IndexOutOfBoundsException.class);
      refuses("lane-out-of-span-cas",
          () -> AddrPointerAtomicOps.casAddr(src.addr(16), Addr.nullAddr(), good),
          IndexOutOfBoundsException.class);
      refuses("lane-negative-token-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(src.addr(-8), good),
          IndexOutOfBoundsException.class);
      refuses("lane-null-update-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(src.addr(0), null),
          IllegalStateException.class);
      refuses("lane-null-update-cas",
          () -> AddrPointerAtomicOps.casAddr(src.addr(0), Addr.nullAddr(), null),
          IllegalStateException.class);
      refuses("lane-null-expected-cas",
          () -> AddrPointerAtomicOps.casAddr(src.addr(0), null, good),
          IllegalStateException.class);
      refuses("lane-static-value-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(src.addr(0), staticBase),
          IllegalStateException.class);
    }
    // Closed base owner refuses (no cross-profile escape).
    NativeSegment doomed = new NativeSegment(8);
    Addr doomedAddr = doomed.addr(0);
    doomed.close();
    try (NativeSegment t1 = new NativeSegment(8)) {
      Addr good = t1.addr(0);
      refuses("lane-closed-base-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(doomedAddr, good),
          IllegalStateException.class);
      refuses("lane-closed-base-cas",
          () -> AddrPointerAtomicOps.casAddr(doomedAddr, Addr.nullAddr(), good),
          IllegalStateException.class);
      // Closed-owner value refuses inside wordBits (pre-store).
      try (NativeSegment src = new NativeSegment(8)) {
        refuses("lane-closed-value-xchg",
            () -> AddrPointerAtomicOps.exchangeAddr(src.addr(0), doomedAddr),
            IllegalStateException.class);
      }
    }
    // Read-only storage refuses explicitly (no frozen-segment store).
    NativeSegment frozen = NativeSegment.readOnlyCString(new byte[16]);
    try (NativeSegment t1 = new NativeSegment(8)) {
      refuses("lane-readonly-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(frozen.addr(0), t1.addr(0)),
          IllegalStateException.class);
      refuses("lane-readonly-cas",
          () -> AddrPointerAtomicOps.casAddr(frozen.addr(0), Addr.nullAddr(), t1.addr(0)),
          IllegalStateException.class);
    }
  }

  /**
   * Absolute-alignment fixtures: a borrowed owner whose base is
   * misaligned, built by slicing ONE direct buffer at offsets 1..8 (eight
   * consecutive bases cover every residue mod 8, so a misaligned base is
   * guaranteed; no allocator-alignment assumption). The indexed ({@code
   * slice(int,int)}) and positioned ({@code position}+{@code slice()})
   * spellings exercise both slice APIs; both owners are borrowed
   * (arena-less) segments, never closed.
   */
  private static NativeSegment misalignedSliceIndexed(ByteBuffer raw) {
    int cap = raw.capacity();
    for (int off = 1; off <= 8; off++) {
      NativeSegment seg = NativeSegment.borrowPinnedBuffer(raw.slice(off, cap - off));
      if ((seg.baseAddress() & 7) != 0) {
        return seg;
      }
    }
    throw new AssertionError("no misaligned indexed-slice base in offsets 1..8");
  }

  private static NativeSegment misalignedSlicePositioned(ByteBuffer raw) {
    for (int off = 1; off <= 8; off++) {
      raw.position(off);
      NativeSegment seg = NativeSegment.borrowPinnedBuffer(raw.slice());
      if ((seg.baseAddress() & 7) != 0) {
        return seg;
      }
    }
    throw new AssertionError("no misaligned positioned-slice base in offsets 1..8");
  }

  private static byte[] snapshot(NativeSegment seg) {
    long size = seg.byteSize();
    byte[] out = new byte[(int) size];
    for (int i = 0; i < out.length; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  /** Every byte outside {@code [at, at+len)} is identical; lane bytes unrestricted. */
  private static boolean outsideUnchanged(byte[] before, byte[] after, long at, int len) {
    if (before.length != after.length) {
      return false;
    }
    for (int i = 0; i < before.length; i++) {
      boolean inLane = i >= at && (long) i < at + len;
      if (!inLane && before[i] != after[i]) {
        return false;
      }
    }
    return true;
  }

  /** Two-lane form: every byte outside both lanes is identical; lane bytes unrestricted. */
  private static boolean outsideUnchanged2(
      byte[] before, byte[] after, long atA, long atB, int len) {
    if (before.length != after.length) {
      return false;
    }
    for (int i = 0; i < before.length; i++) {
      boolean inLane = (i >= atA && (long) i < atA + len) || (i >= atB && (long) i < atB + len);
      if (!inLane && before[i] != after[i]) {
        return false;
      }
    }
    return true;
  }

  private static void fillPattern(NativeSegment seg) {
    long size = seg.byteSize();
    for (long i = 0; i < size; i++) {
      seg.setByte(i, (byte) (i * 31 + 7));
    }
  }

  private static void absoluteAlignedSlicedAccepted() {
    ByteBuffer raw = ByteBuffer.allocateDirect(64);
    NativeSegment seg = misalignedSliceIndexed(raw);
    absoluteAlignedAcceptedCore(seg, "sliced");
  }

  private static void absoluteAlignedBorrowedAccepted() {
    ByteBuffer raw = ByteBuffer.allocateDirect(64);
    NativeSegment seg = misalignedSlicePositioned(raw);
    absoluteAlignedAcceptedCore(seg, "borrowed");
  }

  /**
   * Aligned absolute address with a nonaligned relative token is
   * accepted: the old token&7 guard wrongly refused exactly this shape.
   * Zero-cell exchange plus null-CAS roundtrips on two lanes; only the
   * lane words change, every neighbor byte identical.
   */
  private static void absoluteAlignedAcceptedCore(NativeSegment seg, String tag) {
    long laneA = (8 - (seg.baseAddress() & 7)) & 7;
    long laneB = laneA + 8;
    check(tag + "-token-nonaligned-relative", (laneA & 7) != 0 && (laneB & 7) != 0);
    check(tag + "-token-absolute-aligned",
        ((seg.baseAddress() + laneA) & 7) == 0 && ((seg.baseAddress() + laneB) & 7) == 0);
    check(tag + "-token-cells-in-span", laneA >= 0 && laneB + 8 <= seg.byteSize());
    try (NativeSegment t1 = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8)) {
      byte[] before = snapshot(seg);
      Addr baseA = seg.addr(laneA);
      Addr prior = AddrPointerAtomicOps.exchangeAddr(baseA, t1.addr(0));
      check(tag + "-xchg-prior-null",
          prior.profile() == Addr.Profile.PURE && prior.token == 0);
      check(tag + "-xchg-cell-now-update", seg.getLong(laneA) == t1.baseAddress());
      check(tag + "-xchg-only-lane-changed",
          outsideUnchanged(before, snapshot(seg), laneA, 8));
      Addr baseB = seg.addr(laneB);
      Addr witness = AddrPointerAtomicOps.casAddr(baseB, Addr.nullAddr(), t2.addr(0));
      check(tag + "-cas-null-win-witness-null",
          witness.profile() == Addr.Profile.PURE && witness.token == 0);
      check(tag + "-cas-null-win-cell-now-update", seg.getLong(laneB) == t2.baseAddress());
      byte[] after = snapshot(seg);
      check(tag + "-lanes-hold-updates",
          seg.getLong(laneA) == t1.baseAddress() && seg.getLong(laneB) == t2.baseAddress());
      check(tag + "-only-lanes-changed",
          outsideUnchanged2(before, after, laneA, laneB, 8));
    }
  }

  /**
   * Absolute-misaligned lane with an aligned relative token refuses
   * before any mutation: the old token&7 guard wrongly admitted exactly
   * this shape. Token 8 on a misaligned base, both shapes; the whole
   * segment (lane plus neighbors) is byte-identical after each refusal.
   */
  private static void absoluteMisalignedRefused() {
    ByteBuffer raw = ByteBuffer.allocateDirect(64);
    NativeSegment seg = misalignedSliceIndexed(raw);
    check("misaligned-base-precondition", (seg.baseAddress() & 7) != 0);
    long token = 8;
    check("misaligned-token-relative-aligned", (token & 7) == 0);
    check("misaligned-token-absolute-misaligned",
        ((seg.baseAddress() + token) & 7) != 0);
    check("misaligned-token-cell-in-span", token + 8 <= seg.byteSize());
    fillPattern(seg);
    byte[] before = snapshot(seg);
    try (NativeSegment t1 = new NativeSegment(8)) {
      Addr good = t1.addr(0);
      Addr base = seg.addr(token);
      refuses("misaligned-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(base, good),
          IndexOutOfBoundsException.class);
      check("misaligned-xchg-neighbors-identical", Arrays.equals(before, snapshot(seg)));
      refuses("misaligned-cas",
          () -> AddrPointerAtomicOps.casAddr(base, Addr.nullAddr(), good),
          IndexOutOfBoundsException.class);
      check("misaligned-cas-neighbors-identical", Arrays.equals(before, snapshot(seg)));
    }
  }

  /**
   * Token 0 on a misaligned base refuses before any mutation (the old
   * token&7 guard admitted every token-0 lane); both shapes; the whole
   * segment is byte-identical after each refusal.
   */
  private static void tokenZeroMisalignedBaseRefused() {
    ByteBuffer raw = ByteBuffer.allocateDirect(64);
    NativeSegment seg = misalignedSlicePositioned(raw);
    check("token0-base-misaligned", (seg.baseAddress() & 7) != 0);
    fillPattern(seg);
    byte[] before = snapshot(seg);
    try (NativeSegment t1 = new NativeSegment(8)) {
      Addr good = t1.addr(0);
      Addr base = seg.addr(0);
      refuses("token0-xchg",
          () -> AddrPointerAtomicOps.exchangeAddr(base, good),
          IndexOutOfBoundsException.class);
      check("token0-xchg-neighbors-identical", Arrays.equals(before, snapshot(seg)));
      refuses("token0-cas",
          () -> AddrPointerAtomicOps.casAddr(base, Addr.nullAddr(), good),
          IndexOutOfBoundsException.class);
      check("token0-cas-neighbors-identical", Arrays.equals(before, snapshot(seg)));
    }
  }

  private static void nullTransitions() {
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr witness = AddrPointerAtomicOps.casAddr(base, t0.addr(0), Addr.nullAddr());
      check("null-cas-witness-prior", witness.owner == t0);
      check("null-cas-cell-zero", src.getLong(0) == 0L);
      check("null-cas-load-null", base.readAddrOff(0).eq(Addr.nullAddr()));
    }
    try (NativeSegment src = new NativeSegment(8);
        NativeSegment t0 = new NativeSegment(8)) {
      install(src, 0, t0, 0);
      Addr base = src.addr(0);
      Addr prior = AddrPointerAtomicOps.exchangeAddr(base, Addr.nullAddr());
      check("null-xchg-prior", prior.owner == t0);
      check("null-xchg-cell-zero", src.getLong(0) == 0L);
    }
  }

  public static void main(String[] args) throws Exception {
    descriptorShape();
    exchangeRegistered();
    exchangeZero();
    casWin();
    casLoss();
    unregisteredRefusal();
    staleRefusal();
    removedEntry();
    closedTarget();
    liftedIntersect();
    liftedAdjacentDisjoint();
    laneRefusals();
    absoluteAlignedSlicedAccepted();
    absoluteAlignedBorrowedAccepted();
    absoluteMisalignedRefused();
    tokenZeroMisalignedBaseRefused();
    nullTransitions();
    System.out.println("addrpointeratomic-rts-checks " + checks);
  }
}
