// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;

/**
 * Focused Q2 bytearray-pointer lane checks (Goal 0024 full campaign): the
 * frozen F-A2-BA trusted-cell contract exercised through {@link
 * ByteArrayPointerOps}, the validated pinned-contents path, and the reused
 * {@link Addr#readAddrOff(long)} load.
 *
 * <p>This check acts as the trusted in-package producer: it writes raw
 * pointer words and publishes cell tables through the package-private
 * install API onto the carrier's pinned segment owner (the {@code owner} of
 * the validated contents address), exactly as the real producer will. It
 * pins carrier resolution shape refusals (mutable index, frozen
 * read/write), span/overflow behavior on both the element (x8) and
 * Word8As (byte) views, registered roundtrips, inert reinterpretation
 * of unregistered/unpinned words (exact bits, no dereference authority;
 * zero is the canonical null), stale/closed/overlap refusals with exact
 * messages, the Word8As scale (aligned offsets address bytes, not
 * elements; unaligned offsets overlapping a registered cell refuse),
 * pin-migration table loss, and the write-then-read honesty rule
 * (guest writes store raw words; registered cells load exactly).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.ByteArrayPointerCheck}.
 */
public final class ByteArrayPointerCheck {
  private ByteArrayPointerCheck() {}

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

  /**
   * Inert Addr# word: nonzero bits ride the inert sentinel (never the
   * pure token sharing them) and dereference refuses; zero is the
   * canonical nullAddr#.
   */
  private static void checkAddrInert(String name, Addr v, long bits) {
    boolean ok = bits == 0L
        ? v.eq(Addr.nullAddr()) && !v.isInertWord()
        : v.isInertWord() && v.token == bits && !v.eq(Addr.pure(bits))
            && !v.eq(Addr.nullAddr());
    check(name, ok);
    if (bits != 0L) {
      expectMsg(name + "-deref", IllegalStateException.class, "wrong-profile",
          () -> v.readInt8Off(0));
    }
  }

  /** Either refusal subtype counts (shape-before-span ordering is internal). */
  private static void expectRefusal(String name, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (failure instanceof IllegalStateException
          || failure instanceof IndexOutOfBoundsException) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected refusal got " + failure, failure);
    }
    throw new AssertionError(name + ": expected refusal");
  }

  private static void descriptorShape() throws Exception {
    Set<String> want = Set.of(
        "indexAddrArray", "readAddrArray", "writeAddrArray",
        "indexWord8ArrayAsAddr", "readWord8ArrayAsAddr", "writeWord8ArrayAsAddr");
    Method indexAddr = ByteArrayPointerOps.class.getMethod("indexAddrArray", Object.class, long.class);
    check("helper-indexAddr-public-static",
        Modifier.isPublic(indexAddr.getModifiers()) && Modifier.isStatic(indexAddr.getModifiers())
            && indexAddr.getReturnType() == Addr.class);
    Method readAddr = ByteArrayPointerOps.class.getMethod("readAddrArray", Object.class, long.class);
    check("helper-readAddr-public-static",
        Modifier.isPublic(readAddr.getModifiers()) && Modifier.isStatic(readAddr.getModifiers())
            && readAddr.getReturnType() == Addr.class);
    Method writeAddr = ByteArrayPointerOps.class.getMethod("writeAddrArray",
        Object.class, long.class, Addr.class);
    check("helper-writeAddr-public-static-void",
        Modifier.isPublic(writeAddr.getModifiers()) && Modifier.isStatic(writeAddr.getModifiers())
            && writeAddr.getReturnType() == void.class);
    Method indexAt = ByteArrayPointerOps.class.getMethod("indexWord8ArrayAsAddr",
        Object.class, long.class);
    check("helper-indexAt-public-static",
        Modifier.isPublic(indexAt.getModifiers()) && Modifier.isStatic(indexAt.getModifiers())
            && indexAt.getReturnType() == Addr.class);
    Method readAt = ByteArrayPointerOps.class.getMethod("readWord8ArrayAsAddr",
        Object.class, long.class);
    check("helper-readAt-public-static",
        Modifier.isPublic(readAt.getModifiers()) && Modifier.isStatic(readAt.getModifiers())
            && readAt.getReturnType() == Addr.class);
    Method writeAt = ByteArrayPointerOps.class.getMethod("writeWord8ArrayAsAddr",
        Object.class, long.class, Addr.class);
    check("helper-writeAt-public-static-void",
        Modifier.isPublic(writeAt.getModifiers()) && Modifier.isStatic(writeAt.getModifiers())
            && writeAt.getReturnType() == void.class);
    // Exactly the 6 public entrypoints; every helper is static; private
    // remainder is carrier resolution plus the alignment pre-check only.
    Set<String> pub = new HashSet<>();
    boolean allStatic = true;
    boolean restPrivate = true;
    for (Method m : ByteArrayPointerOps.class.getDeclaredMethods()) {
      allStatic &= Modifier.isStatic(m.getModifiers());
      if (Modifier.isPublic(m.getModifiers())) {
        pub.add(m.getName());
      } else {
        restPrivate &= Modifier.isPrivate(m.getModifiers());
      }
    }
    check("helper-six-public-only", pub.equals(want));
    check("helper-all-static", allStatic);
    check("helper-rest-private", restPrivate);
    // No new storage: the helper holds no table, no registry, no fields at all.
    check("helper-no-fields", ByteArrayPointerOps.class.getDeclaredFields().length == 0);
    check("helper-no-nested", ByteArrayPointerOps.class.getDeclaredClasses().length == 0);
    Constructor<?> ctor = ByteArrayPointerOps.class.getDeclaredConstructor();
    check("helper-private-ctor", Modifier.isPrivate(ctor.getModifiers()));
  }

  private static void helperNullRefusals() {
    ByteArray carrier = new ByteArray(16, true);
    Addr value = Addr.nullAddr();
    expectMsg("index-null-carrier", IllegalStateException.class, "null carrier",
        () -> ByteArrayPointerOps.indexAddrArray(null, 0));
    expectMsg("read-null-carrier", IllegalStateException.class, "null carrier",
        () -> ByteArrayPointerOps.readAddrArray(null, 0));
    expectMsg("write-null-carrier", IllegalStateException.class, "null carrier",
        () -> ByteArrayPointerOps.writeAddrArray(null, 0, value));
    expectMsg("indexAt-null-carrier", IllegalStateException.class, "null carrier",
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(null, 0));
    expectMsg("readAt-null-carrier", IllegalStateException.class, "null carrier",
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(null, 0));
    expectMsg("writeAt-null-carrier", IllegalStateException.class, "null carrier",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(null, 0, value));
    expectMsg("write-null-value", IllegalStateException.class, "null value Addr",
        () -> ByteArrayPointerOps.writeAddrArray(carrier, 0, null));
    expectMsg("writeAt-null-value", IllegalStateException.class, "null value Addr",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, null));
    // Non-ByteArray carriers refuse as not-a-carrier (the ByteArrayOps shape).
    expectMsg("index-foreign-carrier", IllegalArgumentException.class, "not a ByteArray",
        () -> ByteArrayPointerOps.indexAddrArray("nope", 0));
    expectMsg("read-foreign-carrier", IllegalArgumentException.class, "not a ByteArray",
        () -> ByteArrayPointerOps.readAddrArray("nope", 0));
    expectMsg("write-foreign-carrier", IllegalArgumentException.class, "not a ByteArray",
        () -> ByteArrayPointerOps.writeAddrArray("nope", 0, value));
    expectMsg("indexAt-foreign-carrier", IllegalArgumentException.class, "not a ByteArray",
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr("nope", 0));
    expectMsg("readAt-foreign-carrier", IllegalArgumentException.class, "not a ByteArray",
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr("nope", 0));
    expectMsg("writeAt-foreign-carrier", IllegalArgumentException.class, "not a ByteArray",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr("nope", 0, value));
  }

  /**
   * Carrier resolution: the index pair takes frozen carriers and the
   * read/write pairs mutable carriers (pinned or unpinned — unpinned
   * words load inertly and store without pinning); only the frozen-kind
   * shape refusals remain.
   */
  private static void carrierRefusals() {
    ByteArray mutablePinned = new ByteArray(32, true);
    ByteArray frozenPinned = new ByteArray(32, true).freeze();
    ByteArray heapMutable = new ByteArray(32);
    ByteArray heapFrozen = new ByteArray(32).freeze();
    Addr value = Addr.nullAddr();
    // Mutable carriers refuse on the index (frozen) pair.
    expectMsg("index-mutable-carrier", IllegalStateException.class, "on mutable",
        () -> ByteArrayPointerOps.indexAddrArray(mutablePinned, 0));
    expectMsg("indexAt-mutable-carrier", IllegalStateException.class, "on mutable",
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(mutablePinned, 0));
    // Frozen carriers refuse on the read/write (mutable) triple.
    expectMsg("read-frozen-carrier", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.readAddrArray(frozenPinned, 0));
    expectMsg("write-frozen-carrier", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.writeAddrArray(frozenPinned, 0, value));
    expectMsg("readAt-frozen-carrier", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(frozenPinned, 0));
    expectMsg("writeAt-frozen-carrier", IllegalStateException.class, "frozen",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(frozenPinned, 0, value));
    // Heap (unpinned) carriers reinterpret inertly in-shape: zero words
    // load as the canonical null, writes store zero without pinning.
    checkAddrInert("index-heap-inert-null",
        ByteArrayPointerOps.indexAddrArray(heapFrozen, 0), 0L);
    checkAddrInert("indexAt-heap-inert-null",
        ByteArrayPointerOps.indexWord8ArrayAsAddr(heapFrozen, 0), 0L);
    checkAddrInert("read-heap-inert-null",
        ByteArrayPointerOps.readAddrArray(heapMutable, 0), 0L);
    checkAddrInert("readAt-heap-inert-null",
        ByteArrayPointerOps.readWord8ArrayAsAddr(heapMutable, 0), 0L);
    ByteArrayPointerOps.writeAddrArray(heapMutable, 0, value);
    ByteArrayPointerOps.writeWord8ArrayAsAddr(heapMutable, 8, value);
    check("write-heap-inert-bytes", heapMutable.readInt64(0) == 0L
        && heapMutable.readInt64(8) == 0L && !heapMutable.isPinned());
    // No refused resolution materialized or mutated anything observable.
    check("carrier-refusal-bytes-zero", heapMutable.readInt64(0) == 0L
        && frozenPinned.length() == 32 && heapFrozen.length() == 32);
  }

  /** Guest writes store raw machine words; the bytes are exactly observable. */
  private static void elementWriteBytes() {
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      // Native value: absolute address bits at index 1 -> bytes 8..15.
      ByteArrayPointerOps.writeAddrArray(carrier, 1, target.addr(4));
      check("writeElem-native-bits", carrier.readInt64(8) == target.baseAddress() + 4);
      check("writeElem-native-neighbors", carrier.readInt64(0) == 0 && carrier.readInt64(16) == 0);
      // Pure value: identity token bits verbatim.
      ByteArrayPointerOps.writeAddrArray(carrier, 0, Addr.pure(0x1234L));
      check("writeElem-pure-bits", carrier.readInt64(0) == 0x1234L);
      ByteArrayPointerOps.writeAddrArray(carrier, 2, Addr.pure(-1L));
      check("writeElem-pure-negative-bits", carrier.readInt64(16) == -1L);
      // Null value: zero word.
      ByteArrayPointerOps.writeAddrArray(carrier, 3, Addr.nullAddr());
      check("writeElem-null-zero", carrier.readInt64(24) == 0L);
      // Byte-offset twin: offset 8 aliases element index 1.
      carrier.setRange(0, 32, (byte) 0);
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 8, target.addr(0));
      check("writeAt-native-bits", carrier.readInt64(8) == target.baseAddress());
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, Addr.pure(0x77L));
      check("writeAt-pure-bits", carrier.readInt64(0) == 0x77L);
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 16, Addr.nullAddr());
      check("writeAt-null-zero", carrier.readInt64(16) == 0L);
      // Byte offset 1 touches bytes 1..8: no x8 scaling on the At view.
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 1, Addr.pure(0x0102030405060708L));
      check("writeAt-scale-bytes1to8", carrier.readInt8(1) == (byte) 0x08
          && carrier.readInt8(8) == (byte) 0x01 && carrier.readInt8(0) == (byte) 0x77);
    }
  }

  /**
   * Guest-written words are not trusted: nonzero words without a
   * registration load inertly (exact bits, no authority), while a
   * stored zero still maps to the canonical null.
   */
  private static void writeThenReadHonesty() {
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      // No table installed anywhere on this carrier.
      ByteArrayPointerOps.writeAddrArray(carrier, 0, target.addr(0));
      checkAddrInert("elem-written-unregistered-inert",
          ByteArrayPointerOps.readAddrArray(carrier, 0), target.baseAddress());
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 8, target.addr(4));
      checkAddrInert("at-written-unregistered-inert",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8), target.baseAddress() + 4);
      ByteArrayPointerOps.writeAddrArray(carrier, 2, Addr.pure(0x1234L));
      checkAddrInert("pure-written-unregistered-inert",
          ByteArrayPointerOps.readAddrArray(carrier, 2), 0x1234L);
      // Stored zero (via null write) loads as null on both views.
      ByteArrayPointerOps.writeAddrArray(carrier, 3, Addr.nullAddr());
      check("elem-null-roundtrip",
          ByteArrayPointerOps.readAddrArray(carrier, 3).eq(Addr.nullAddr()));
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, Addr.nullAddr());
      check("at-null-roundtrip-zero",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 0).eq(Addr.nullAddr()));
      // The frozen index pair is honest the same way (words written while
      // mutable, then frozen; still no table).
      ByteArray frozen = new ByteArray(32, true);
      frozen.writeInt64(0, target.baseAddress());
      ByteArray fr = frozen.freeze();
      checkAddrInert("index-written-unregistered-inert",
          ByteArrayPointerOps.indexAddrArray(fr, 0), target.baseAddress());
      checkAddrInert("indexAt-written-unregistered-inert",
          ByteArrayPointerOps.indexWord8ArrayAsAddr(fr, 0), target.baseAddress());
      check("index-null-roundtrip",
          ByteArrayPointerOps.indexAddrArray(fr, 1).eq(Addr.nullAddr()));
    }
  }

  /** Trusted-registered cells load identically through both views. */
  private static void registeredRoundtrips() {
    try (NativeSegment target = new NativeSegment(16)) {
      // Mutable carrier: element + byte views over one table.
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      target.setLong(4, 0x0A0B0C0D0E0F1011L);
      long bits = target.baseAddress() + 4;
      src.setLong(8, bits);
      src.setLong(16, 0L);
      Addr.installPointerCells(src, Map.of(8L, new Addr.PointerTarget(target, 4)));
      Addr viaElem = ByteArrayPointerOps.readAddrArray(carrier, 1);
      check("registered-elem-profile",
          viaElem.profile() == Addr.Profile.NATIVE && viaElem.token == 4 && viaElem.owner == target);
      check("registered-elem-bytes", viaElem.readInt64OffAt(0) == 0x0A0B0C0D0E0F1011L);
      Addr viaAt = ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8);
      check("registered-at-matches-elem",
          viaAt.profile() == Addr.Profile.NATIVE && viaAt.token == 4 && viaAt.owner == target);
      // Zero cell with a live table still maps to null.
      check("registered-zero-null",
          ByteArrayPointerOps.readAddrArray(carrier, 2).eq(Addr.nullAddr()));
      check("registered-at-zero-null",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 16).eq(Addr.nullAddr()));
      // Frozen carrier: the index pair over its own table.
      ByteArray frozen = new ByteArray(32, true).freeze();
      NativeSegment fsrc = (NativeSegment) frozen.immutableContents().owner;
      fsrc.setLong(0, target.baseAddress());
      Addr.installPointerCells(fsrc, Map.of(0L, new Addr.PointerTarget(target, 0)));
      Addr viaIndex = ByteArrayPointerOps.indexAddrArray(frozen, 0);
      check("registered-index-profile", viaIndex.profile() == Addr.Profile.NATIVE
          && viaIndex.token == 0 && viaIndex.owner == target);
      Addr viaIndexAt = ByteArrayPointerOps.indexWord8ArrayAsAddr(frozen, 0);
      check("registered-indexAt-matches", viaIndexAt.profile() == Addr.Profile.NATIVE
          && viaIndexAt.token == 0 && viaIndexAt.owner == target);
      check("registered-index-zero-null",
          ByteArrayPointerOps.indexAddrArray(frozen, 1).eq(Addr.nullAddr()));
    }
  }

  /** End-exact targets transport through the helper; byte dereference faults. */
  private static void endExactTransport() {
    try (NativeSegment target = new NativeSegment(8)) {
      ByteArray carrier = new ByteArray(8, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      src.setLong(0, target.baseAddress() + 8);
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 8)));
      Addr end = ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 0);
      check("end-exact-token", end.token == 8);
      expect("end-exact-deref", IndexOutOfBoundsException.class, () -> end.readInt8Off(0));
      check("end-exact-prev", end.plus(-1).readInt8Off(0) == target.getByte(7));
      Addr endElem = ByteArrayPointerOps.readAddrArray(carrier, 0);
      check("end-exact-elem-token", endElem.token == 8);
    }
  }

  /** A guest write over a registered cell makes later loads stale-refuse. */
  private static void staleRefusals() {
    try (NativeSegment target = new NativeSegment(16);
        NativeSegment other = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(24, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      long exact = target.baseAddress() + 4;
      src.setLong(0, exact);
      src.setLong(8, exact);
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 4),
          8L, new Addr.PointerTarget(target, 4)));
      check("stale-setup", ByteArrayPointerOps.readAddrArray(carrier, 0).token == 4);
      // Overwrite cell 0 with a different target's word: registered cell,
      // mismatched bits -> the stale-word message, not the unknown-cell one.
      ByteArrayPointerOps.writeAddrArray(carrier, 0, other.addr(0));
      expectMsg("stale-word-elem", IllegalStateException.class,
          "stale or unregistered pointer word",
          () -> ByteArrayPointerOps.readAddrArray(carrier, 0));
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 8, other.addr(0));
      expectMsg("stale-word-at", IllegalStateException.class,
          "stale or unregistered pointer word",
          () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8));
      // Disjoint cell with no entry at all loads inertly (exact bits);
      // only registered-but-mismatched cells stale-refuse above.
      src.setLong(16, other.baseAddress());
      checkAddrInert("unknown-cell-elem-inert",
          ByteArrayPointerOps.readAddrArray(carrier, 2), other.baseAddress());
      checkAddrInert("unknown-cell-at-inert",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 16), other.baseAddress());
    }
  }

  /**
   * Word8As scale probes: aligned offsets address bytes (offset 8 == cell
   * 8, where the element view would read cell 64); unaligned offsets
   * overlapping a registered cell refuse loudly, disjoint ones inert.
   */
  private static void word8Scale() {
    try (NativeSegment target = new NativeSegment(8)) {
      ByteArray carrier = new ByteArray(72, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      src.setLong(8, target.baseAddress());
      Addr.installPointerCells(src, Map.of(8L, new Addr.PointerTarget(target, 0)));
      // Offset 8 names cell 8 (bytes 8..15); element index 8 would name
      // cell 64. The registered cell is visible at offset 8 only.
      check("scale-at8-cell8",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8).owner == target);
      check("scale-elem1-cell8",
          ByteArrayPointerOps.readAddrArray(carrier, 1).owner == target);
      // Element index 8 names cell 64 (bytes 64..71), a different cell:
      // a nonzero word there without its own entry loads inertly.
      src.setLong(64, target.baseAddress());
      checkAddrInert("scale-elem8-cell64-inert",
          ByteArrayPointerOps.readAddrArray(carrier, 8), target.baseAddress());
      // Every unaligned offset overlapping the registered cell at 8
      // refuses (partial overlap stays guarded).
      for (long off = 1; off < 8; off++) {
        final long at = off;
        expectMsg("scale-unaligned-" + at, IllegalStateException.class,
            "unaligned byte offset",
            () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, at));
      }
      final long fifteen = 15;
      expectMsg("scale-unaligned-15", IllegalStateException.class,
          "unaligned byte offset",
          () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, fifteen));
      // A disjoint zero unaligned word loads as the canonical null.
      src.setLong(24, 0L);
      checkAddrInert("scale-unaligned-zero-inert-null",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 25), 0L);
      src.setLong(24, 0x1122334455667788L);
      checkAddrInert("scale-unaligned-disjoint-inert",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 25), 0x1122334455667788L >>> 8);
      // The frozen index view refuses unaligned offsets the same way.
      ByteArray frozen = new ByteArray(72, true).freeze();
      NativeSegment fsrc = (NativeSegment) frozen.immutableContents().owner;
      fsrc.setLong(8, target.baseAddress());
      Addr.installPointerCells(fsrc, Map.of(8L, new Addr.PointerTarget(target, 0)));
      check("scale-indexAt8-cell8",
          ByteArrayPointerOps.indexWord8ArrayAsAddr(frozen, 8).owner == target);
      expectMsg("scale-indexAt-unaligned", IllegalStateException.class,
          "unaligned byte offset",
          () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(frozen, 9));
    }
  }

  private static void spansOverflow() {
    ByteArray carrier = new ByteArray(16, true);
    ByteArray frozen = new ByteArray(16, true).freeze();
    ByteArray narrow = new ByteArray(12, true);
    // Past-end: element index 2 -> byte 16; byte offset 16.
    expect("span-past-end-elem", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(carrier, 2));
    expect("span-past-end-at", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 16));
    expect("span-past-end-index", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.indexAddrArray(frozen, 2));
    expect("span-past-end-indexAt", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(frozen, 16));
    // Partial cell: 12-byte carrier, cell at 8 needs bytes 8..15.
    expect("span-partial-elem", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(narrow, 1));
    expect("span-partial-at", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(narrow, 8));
    // Negative out-of-span on both views (contents bases sit at token 0,
    // so every negative cell is out of span).
    expect("span-negative-elem", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(carrier, -1));
    expect("span-negative-at", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, -8));
    expect("span-negative-index", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.indexAddrArray(frozen, -1));
    // Element scale overflow/underflow.
    expect("span-mul-max", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(carrier, Long.MAX_VALUE));
    expect("span-mul-min", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readAddrArray(carrier, Long.MIN_VALUE));
    // Word8As extremes refuse (unaligned-shape or span fault, either
    // ordering): Long.MAX_VALUE - 7 is aligned (span fault);
    // Long.MIN_VALUE is aligned (span fault).
    expectRefusal("span-max-unaligned",
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, Long.MAX_VALUE));
    expect("span-max7-span", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, Long.MAX_VALUE - 7));
    expect("span-min-span", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, Long.MIN_VALUE));
    expectRefusal("span-index-max-unaligned",
        () -> ByteArrayPointerOps.indexWord8ArrayAsAddr(frozen, Long.MAX_VALUE));
    // Write-side spans and overflow (null value: zero bits, valid).
    expect("span-write-elem-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.writeAddrArray(carrier, 2, Addr.nullAddr()));
    expect("span-write-at-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 16, Addr.nullAddr()));
    expect("span-write-elem-negative", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.writeAddrArray(carrier, -1, Addr.nullAddr()));
    expect("span-write-at-negative", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, -1, Addr.nullAddr()));
    expect("span-write-elem-mulmax", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.writeAddrArray(carrier, Long.MAX_VALUE, Addr.nullAddr()));
    expect("span-write-at-max", IndexOutOfBoundsException.class,
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, Long.MAX_VALUE, Addr.nullAddr()));
  }

  /** Refused writes leave memory unchanged (bytewise). */
  private static void refusedWritesUnchanged() {
    ByteArray carrier = new ByteArray(16, true);
    carrier.setRange(0, 16, (byte) 0x5a);
    try {
      ByteArrayPointerOps.writeAddrArray(carrier, 2, Addr.nullAddr());
    } catch (IndexOutOfBoundsException expected) {
      // counted by the bytewise check below
    }
    try {
      ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 9, Addr.nullAddr());
    } catch (IndexOutOfBoundsException expected) {
      // counted by the bytewise check below
    }
    boolean clean = true;
    for (int i = 0; i < 16; i++) {
      clean &= carrier.readInt8(i) == (byte) 0x5a;
    }
    check("refused-writes-unchanged", clean);
  }

  /** Static-literal and closed-owner values refuse; the carrier is untouched. */
  private static void valueRefusals() {
    ByteArray carrier = new ByteArray(16, true);
    Addr staticValue = Addr.staticBytes(new byte[] {1, 2, 3});
    expectMsg("static-value-elem", IllegalStateException.class, "static Addr",
        () -> ByteArrayPointerOps.writeAddrArray(carrier, 0, staticValue));
    expectMsg("static-value-at", IllegalStateException.class, "static Addr",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, staticValue));
    NativeSegment vt = new NativeSegment(8);
    Addr closedValue = vt.addr(0);
    vt.close();
    expectMsg("closed-value-elem", IllegalStateException.class, "closed or missing",
        () -> ByteArrayPointerOps.writeAddrArray(carrier, 0, closedValue));
    expectMsg("closed-value-at", IllegalStateException.class, "closed or missing",
        () -> ByteArrayPointerOps.writeWord8ArrayAsAddr(carrier, 0, closedValue));
    check("value-refusal-bytes-zero", carrier.readInt64(0) == 0L);
  }

  private static void closedTarget() {
    ByteArray carrier = new ByteArray(16, true);
    NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
    NativeSegment target = new NativeSegment(8);
    src.setLong(0, target.baseAddress());
    src.setLong(8, target.baseAddress());
    Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0),
        8L, new Addr.PointerTarget(target, 0)));
    check("closed-target-before-elem",
        ByteArrayPointerOps.readAddrArray(carrier, 0).owner == target);
    check("closed-target-before-at",
        ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8).owner == target);
    target.close();
    expectMsg("closed-target-elem", IllegalStateException.class, "target closed",
        () -> ByteArrayPointerOps.readAddrArray(carrier, 0));
    expectMsg("closed-target-at", IllegalStateException.class, "target closed",
        () -> ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8));
    // The frozen index pair refuses a closed target the same way.
    ByteArray frozen = new ByteArray(16, true).freeze();
    NativeSegment fsrc = (NativeSegment) frozen.immutableContents().owner;
    NativeSegment target2 = new NativeSegment(8);
    fsrc.setLong(0, target2.baseAddress());
    Addr.installPointerCells(fsrc, Map.of(0L, new Addr.PointerTarget(target2, 0)));
    check("closed-target-before-index",
        ByteArrayPointerOps.indexAddrArray(frozen, 0).owner == target2);
    target2.close();
    expectMsg("closed-target-index", IllegalStateException.class, "target closed",
        () -> ByteArrayPointerOps.indexAddrArray(frozen, 0));
  }

  /**
   * Pin migration drops the table with the old owner: after {@code unpin}
   * the carrier loads inertly; after {@code pin} the copied-back raw
   * words survive but the new owner carries no table, so loads are inert
   * until the producer registers the new owner.
   */
  private static void pinMigration() {
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
      long bits = target.baseAddress() + 4;
      src.setLong(8, bits);
      Addr.installPointerCells(src, Map.of(8L, new Addr.PointerTarget(target, 4)));
      check("migrate-before", ByteArrayPointerOps.readAddrArray(carrier, 1).token == 4);
      carrier.unpin();
      checkAddrInert("migrate-unpinned-inert",
          ByteArrayPointerOps.readAddrArray(carrier, 1), bits);
      carrier.pin();
      // Raw words survived the round trip through the heap…
      check("migrate-words-survive", carrier.readInt64(8) == bits);
      // …but the new owner has no table, so the load is inert (exact bits).
      NativeSegment again = (NativeSegment) carrier.mutableContents().owner;
      check("migrate-new-owner", again != src);
      checkAddrInert("migrate-unregistered-inert",
          ByteArrayPointerOps.readAddrArray(carrier, 1), bits);
      checkAddrInert("migrate-at-unregistered-inert",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8), bits);
      // Re-registering the new owner restores the load.
      Addr.installPointerCells(again, Map.of(8L, new Addr.PointerTarget(target, 4)));
      check("migrate-reregistered",
          ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 8).token == 4);
    }
  }

  private static void run() throws Throwable {
    descriptorShape();
    helperNullRefusals();
    carrierRefusals();
    elementWriteBytes();
    writeThenReadHonesty();
    registeredRoundtrips();
    endExactTransport();
    staleRefusals();
    word8Scale();
    spansOverflow();
    refusedWritesUnchanged();
    valueRefusals();
    closedTarget();
    pinMigration();
    System.out.println("bytearraypointer-checks " + checks);
  }

  public static void main(String[] args) throws Throwable {
    run();
  }
}
