// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;

/**
 * Focused F-STAB lifted-cell checks (Goal 0024 L-StablePtr): the 12
 * StablePtr-target pointer ops exercised through {@link StablePtrCells},
 * the frozen seam (owner-scoped volatile lifted table, {@link
 * StableTable#contains}, {@link StablePtrOps#requireCarrier}, the {@code
 * readAddrOff} cross-kind guard, the F-A2 install overlap guard, and the
 * ByteArray restructure/write guards), and the validated pinned-contents
 * path.
 *
 * <p>This check acts as the trusted in-package producer: it publishes
 * lifted tables through the package-private bulk installer onto native
 * owners (including ByteArray pinned owners via the contents address),
 * exactly as the real producer will. It pins entry descriptors, carrier
 * and base profiles, bytes-untouched bulk installs plus genuine
 * ByteArray writes exposing the exact little-endian ptr.id token, registered
 * roundtrips on all 12 ops (element + Word8As including unaligned offsets,
 * nonzero bases, negative in-span indices, last-full cells), carrier
 * identity plus {@code eqStablePtr#} distinction, cross-kind refusals in
 * both directions (lifted loads range-refuse over F-A2 cells), install
 * overlap refusals in both directions plus lifted self-overlap,
 * read-only/closed/unpinned/PURE/STATIC
 * negatives, scale/add overflow and partial-8-byte spans, array logical-span
 * enforcement past shrink, serialized same-owner merge publication,
 * frozen-array write refusals, null-carrier refusals with cause,
 * stale-after-free loads, freeze/thaw sharing, the ByteArray
 * intersect/disjoint guard battery, pin migration, and GC retention
 * (table retention, cycle collection, replacement).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.StablePtrCellCheck}.
 */
public final class StablePtrCellCheck {
  private StablePtrCellCheck() {}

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

  /** Stale loads refuse with op + StablePtr id + cell offset context. */
  private static void expectStale(String name, String op, long id, long at, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      String msg = failure.getMessage();
      if (failure instanceof IllegalStateException
          && msg != null
          && msg.contains(op)
          && msg.contains("stale StablePtr")
          && msg.contains(String.valueOf(id))
          && msg.contains(String.valueOf(at))) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected stale refusal with context, got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected stale refusal with context");
  }

  /** Exactly the 8 little-endian bytes of {@code id} at {@code at}. */
  private static boolean tokenLe(ByteArray ba, long at, long id) {
    for (int i = 0; i < 8; i++) {
      if (ba.readInt8((int) (at + i)) != (byte) (id >>> (8 * i))) {
        return false;
      }
    }
    return true;
  }

  /** Every byte outside {@code [lo, hi)} equals {@code want}. */
  private static boolean bytesOutside(ByteArray ba, long lo, long hi, byte want) {
    for (int i = 0; i < ba.length(); i++) {
      if ((i < lo || i >= hi) && ba.readInt8(i) != want) {
        return false;
      }
    }
    return true;
  }

  private static StableTable.StablePtr mkCarrier(Object payload) {
    return StableTable.RUNTIME.mkPtr(payload);
  }

  private static void freeCarrier(StableTable.StablePtr carrier) {
    StableTable.RUNTIME.free(carrier.id);
  }

  /**
   * Inert StablePtr# word: a private opaque object (never a carrier,
   * never an Addr) whose bits survive a re-store onto a fresh plain
   * array byte-for-byte, while deRef/free refuse it.
   */
  private static void checkStableInert(String name, Object word, long bits) {
    ByteArray fresh = new ByteArray(8);
    StablePtrCells.writeStablePtrArray(fresh, 0, word);
    check(name, word != null && !(word instanceof StableTable.StablePtr)
        && !(word instanceof Addr) && fresh.readInt64(0) == bits);
    expectMsg(name + "-deref", IllegalStateException.class, "non-StablePtr carrier",
        () -> StablePtrOps.deRef(word));
    expectMsg(name + "-free", IllegalStateException.class, "non-StablePtr carrier",
        () -> StablePtrOps.free(word));
  }

  private static void descriptorShape() throws Exception {
    Set<String> want = Set.of(
        "indexStablePtrArray", "readStablePtrArray", "writeStablePtrArray",
        "indexWord8ArrayAsStablePtr", "readWord8ArrayAsStablePtr",
        "writeWord8ArrayAsStablePtr",
        "indexStablePtrOffAddr", "readStablePtrOffAddr", "writeStablePtrOffAddr",
        "indexWord8OffAddrAsStablePtr", "readWord8OffAddrAsStablePtr",
        "writeWord8OffAddrAsStablePtr");
    String[] baReads = {"indexStablePtrArray", "readStablePtrArray",
        "indexWord8ArrayAsStablePtr", "readWord8ArrayAsStablePtr"};
    for (String name : baReads) {
      Method m = StablePtrCells.class.getMethod(name, Object.class, long.class);
      check("shape-" + name,
          Modifier.isPublic(m.getModifiers()) && Modifier.isStatic(m.getModifiers())
              && m.getReturnType() == Object.class);
    }
    String[] baWrites = {"writeStablePtrArray", "writeWord8ArrayAsStablePtr"};
    for (String name : baWrites) {
      Method m = StablePtrCells.class.getMethod(name, Object.class, long.class, Object.class);
      check("shape-" + name,
          Modifier.isPublic(m.getModifiers()) && Modifier.isStatic(m.getModifiers())
              && m.getReturnType() == void.class);
    }
    String[] offReads = {"indexStablePtrOffAddr", "readStablePtrOffAddr",
        "indexWord8OffAddrAsStablePtr", "readWord8OffAddrAsStablePtr"};
    for (String name : offReads) {
      Method m = StablePtrCells.class.getMethod(name, Addr.class, long.class);
      check("shape-" + name,
          Modifier.isPublic(m.getModifiers()) && Modifier.isStatic(m.getModifiers())
              && m.getReturnType() == Object.class);
    }
    String[] offWrites = {"writeStablePtrOffAddr", "writeWord8OffAddrAsStablePtr"};
    for (String name : offWrites) {
      Method m = StablePtrCells.class.getMethod(name, Addr.class, long.class, Object.class);
      check("shape-" + name,
          Modifier.isPublic(m.getModifiers()) && Modifier.isStatic(m.getModifiers())
              && m.getReturnType() == void.class);
    }
    // The trusted bulk installer is package-visible (not public): same
    // visibility as Addr.installPointerCells.
    Method install = StablePtrCells.class.getDeclaredMethod(
        "installStablePtrCells", NativeSegment.class, Map.class);
    int mods = install.getModifiers();
    check("shape-installer-package-visible",
        Modifier.isStatic(install.getModifiers()) && install.getReturnType() == void.class
            && !Modifier.isPublic(mods) && !Modifier.isPrivate(mods)
            && !Modifier.isProtected(mods));
    // Exactly the 12 public entrypoints; every method is static; the
    // non-public remainder is private except the bulk installer.
    Set<String> pub = new HashSet<>();
    boolean allStatic = true;
    boolean restSealed = true;
    for (Method m : StablePtrCells.class.getDeclaredMethods()) {
      allStatic &= Modifier.isStatic(m.getModifiers());
      if (Modifier.isPublic(m.getModifiers())) {
        pub.add(m.getName());
      } else if (m.getName().equals("installStablePtrCells")) {
        restSealed &= !Modifier.isPrivate(m.getModifiers());
      } else {
        restSealed &= Modifier.isPrivate(m.getModifiers());
      }
    }
    check("shape-twelve-public-only", pub.equals(want));
    check("shape-all-static", allStatic);
    check("shape-rest-sealed", restSealed);
    // No new storage: the helper holds no table, no registry, no fields.
    check("shape-no-fields", StablePtrCells.class.getDeclaredFields().length == 0);
    Class<?>[] nested = StablePtrCells.class.getDeclaredClasses();
    check("shape-inert-nested-only", nested.length == 1
        && nested[0].getSimpleName().equals("InertStablePtrWord")
        && Modifier.isPrivate(nested[0].getModifiers())
        && Modifier.isStatic(nested[0].getModifiers())
        && Modifier.isFinal(nested[0].getModifiers()));
    Constructor<?> ctor = StablePtrCells.class.getDeclaredConstructor();
    check("shape-private-ctor", Modifier.isPrivate(ctor.getModifiers()));
  }

  private static void nullRefusals() {
    ByteArray carrier = new ByteArray(16, true);
    StableTable.StablePtr value = mkCarrier(new Object());
    try {
      expectMsg("null-ba-index", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.indexStablePtrArray(null, 0));
      expectMsg("null-ba-read", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.readStablePtrArray(null, 0));
      expectMsg("null-ba-write", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.writeStablePtrArray(null, 0, value));
      expectMsg("null-ba-indexAt", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.indexWord8ArrayAsStablePtr(null, 0));
      expectMsg("null-ba-readAt", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.readWord8ArrayAsStablePtr(null, 0));
      expectMsg("null-ba-writeAt", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(null, 0, value));
      expectMsg("null-value-elem", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.writeStablePtrArray(carrier, 0, null));
      expectMsg("null-value-at", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 0, null));
      expectMsg("null-off-index", IllegalStateException.class, "null base Addr",
          () -> StablePtrCells.indexStablePtrOffAddr(null, 0));
      expectMsg("null-off-read", IllegalStateException.class, "null base Addr",
          () -> StablePtrCells.readStablePtrOffAddr(null, 0));
      expectMsg("null-off-write", IllegalStateException.class, "null base Addr",
          () -> StablePtrCells.writeStablePtrOffAddr(null, 0, value));
      expectMsg("null-off-indexAt", IllegalStateException.class, "null base Addr",
          () -> StablePtrCells.indexWord8OffAddrAsStablePtr(null, 0));
      expectMsg("null-off-readAt", IllegalStateException.class, "null base Addr",
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(null, 0));
      expectMsg("null-off-writeAt", IllegalStateException.class, "null base Addr",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(null, 0, value));
      // Non-ByteArray carriers refuse as not-a-carrier (the ByteArrayOps shape).
      expectMsg("null-foreign-index", IllegalArgumentException.class, "not a ByteArray",
          () -> StablePtrCells.indexStablePtrArray("nope", 0));
      expectMsg("null-foreign-read", IllegalArgumentException.class, "not a ByteArray",
          () -> StablePtrCells.readStablePtrArray("nope", 0));
      expectMsg("null-foreign-write", IllegalArgumentException.class, "not a ByteArray",
          () -> StablePtrCells.writeStablePtrArray("nope", 0, value));
      expectMsg("null-foreign-indexAt", IllegalArgumentException.class, "not a ByteArray",
          () -> StablePtrCells.indexWord8ArrayAsStablePtr("nope", 0));
      expectMsg("null-foreign-readAt", IllegalArgumentException.class, "not a ByteArray",
          () -> StablePtrCells.readWord8ArrayAsStablePtr("nope", 0));
      expectMsg("null-foreign-writeAt", IllegalArgumentException.class, "not a ByteArray",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr("nope", 0, value));
      // Non-carrier values refuse inside the RTS validator (no checkcast on
      // the emitter path): String, Addr, boxed longs, and plain Objects.
      Object[] impostors = {"sp", Addr.nullAddr(), 42L, new Object()};
      for (Object impostor : impostors) {
        final Object bad = impostor;
        String tag = bad.getClass().getSimpleName();
        expectMsg("null-impostor-elem-" + tag, IllegalStateException.class,
            "non-StablePtr carrier",
            () -> StablePtrCells.writeStablePtrArray(carrier, 0, bad));
        expectMsg("null-impostor-at-" + tag, IllegalStateException.class,
            "non-StablePtr carrier",
            () -> StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 0, bad));
      }
      try (NativeSegment seg = new NativeSegment(16)) {
        Addr base = seg.addr(0);
        for (Object impostor : impostors) {
          final Object bad = impostor;
          String tag = bad.getClass().getSimpleName();
          expectMsg("null-impostor-off-elem-" + tag, IllegalStateException.class,
              "non-StablePtr carrier",
              () -> StablePtrCells.writeStablePtrOffAddr(base, 0, bad));
          expectMsg("null-impostor-off-at-" + tag, IllegalStateException.class,
              "non-StablePtr carrier",
              () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 0, bad));
        }
        // The bulk installer refuses null and impostor carriers with cause.
        // (Map.of forbids nulls, so the null arm needs a modifiable map.)
        java.util.Map<Long, Object> nullCell = new java.util.LinkedHashMap<>();
        nullCell.put(0L, null);
        expectMsg("null-install-null", IllegalStateException.class, "null carrier",
            () -> StablePtrCells.installStablePtrCells(seg, nullCell));
        expectMsg("null-install-impostor", IllegalStateException.class,
            "non-StablePtr carrier",
            () -> StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) "sp")));
        expectMsg("null-install-nullmap", IllegalStateException.class, "null cells",
            () -> StablePtrCells.installStablePtrCells(seg, null));
        expectMsg("null-install-nullsrc", IllegalStateException.class, "closed or missing",
            () -> StablePtrCells.installStablePtrCells(null, Map.of()));
        check("null-install-refused-publishes-nothing", seg.liftedCells() == null);
      }
    } finally {
      freeCarrier(value);
    }
  }

  /**
   * Carrier resolution: the index pair takes frozen carriers and the
   * read/write quads mutable carriers (pinned or unpinned — unpinned
   * loads are inert and genuine-carrier writes register); only the
   * frozen-kind shape refusals remain.
   */
  private static void carrierMatrix() {
    ByteArray mutablePinned = new ByteArray(32, true);
    ByteArray frozenPinned = new ByteArray(32, true).freeze();
    ByteArray heapMutable = new ByteArray(32);
    ByteArray heapFrozen = new ByteArray(32).freeze();
    StableTable.StablePtr value = mkCarrier(new Object());
    try {
      expectMsg("carrier-mutable-index", IllegalStateException.class, "on mutable",
          () -> StablePtrCells.indexStablePtrArray(mutablePinned, 0));
      expectMsg("carrier-mutable-indexAt", IllegalStateException.class, "on mutable",
          () -> StablePtrCells.indexWord8ArrayAsStablePtr(mutablePinned, 0));
      expectMsg("carrier-frozen-read", IllegalStateException.class, "frozen",
          () -> StablePtrCells.readStablePtrArray(frozenPinned, 0));
      expectMsg("carrier-frozen-write", IllegalStateException.class, "frozen",
          () -> StablePtrCells.writeStablePtrArray(frozenPinned, 0, value));
      expectMsg("carrier-frozen-readAt", IllegalStateException.class, "frozen",
          () -> StablePtrCells.readWord8ArrayAsStablePtr(frozenPinned, 0));
      expectMsg("carrier-frozen-writeAt", IllegalStateException.class, "frozen",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(frozenPinned, 0, value));
      checkStableInert("carrier-heap-index-inert",
          StablePtrCells.indexStablePtrArray(heapFrozen, 0), 0L);
      checkStableInert("carrier-heap-indexAt-inert",
          StablePtrCells.indexWord8ArrayAsStablePtr(heapFrozen, 0), 0L);
      checkStableInert("carrier-heap-read-inert",
          StablePtrCells.readStablePtrArray(heapMutable, 0), 0L);
      checkStableInert("carrier-heap-readAt-inert",
          StablePtrCells.readWord8ArrayAsStablePtr(heapMutable, 0), 0L);
      StablePtrCells.writeStablePtrArray(heapMutable, 0, value);
      check("carrier-heap-write-registers",
          StablePtrCells.readStablePtrArray(heapMutable, 0) == value);
      StablePtrCells.writeWord8ArrayAsStablePtr(heapMutable, 8, value);
      check("carrier-heap-writeAt-registers",
          StablePtrCells.readWord8ArrayAsStablePtr(heapMutable, 8) == value);
      // Even on the pure (unpinned) profile a genuine write exposes
      // exactly the ptr.id token; every neighbor byte stays zero.
      check("carrier-refusal-bytes-zero", tokenLe(heapMutable, 0, value.id)
          && tokenLe(heapMutable, 8, value.id)
          && bytesOutside(heapMutable, 0, 16, (byte) 0)
          && frozenPinned.length() == 32 && heapFrozen.length() == 32);
    } finally {
      freeCarrier(value);
    }
  }

  /** PURE/STATIC/closed bases refuse on all 6 offaddr entries. */
  private static void baseProfiles() {
    StableTable.StablePtr value = mkCarrier(new Object());
    try {
      Addr pure = Addr.pure(8L);
      Addr staticBase = Addr.staticBytes(new byte[32]);
      expectMsg("base-pure-index", IllegalStateException.class, "wrong-profile",
          () -> StablePtrCells.indexStablePtrOffAddr(pure, 0));
      expectMsg("base-pure-read", IllegalStateException.class, "wrong-profile",
          () -> StablePtrCells.readStablePtrOffAddr(pure, 0));
      expectMsg("base-pure-write", IllegalStateException.class, "wrong-profile",
          () -> StablePtrCells.writeStablePtrOffAddr(pure, 0, value));
      expectMsg("base-pure-indexAt", IllegalStateException.class, "wrong-profile",
          () -> StablePtrCells.indexWord8OffAddrAsStablePtr(pure, 0));
      expectMsg("base-pure-readAt", IllegalStateException.class, "wrong-profile",
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(pure, 0));
      expectMsg("base-pure-writeAt", IllegalStateException.class, "wrong-profile",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(pure, 0, value));
      expectMsg("base-static-index", IllegalStateException.class, "static Addr",
          () -> StablePtrCells.indexStablePtrOffAddr(staticBase, 0));
      expectMsg("base-static-read", IllegalStateException.class, "static Addr",
          () -> StablePtrCells.readStablePtrOffAddr(staticBase, 0));
      expectMsg("base-static-write", IllegalStateException.class, "static Addr",
          () -> StablePtrCells.writeStablePtrOffAddr(staticBase, 0, value));
      expectMsg("base-static-indexAt", IllegalStateException.class, "static Addr",
          () -> StablePtrCells.indexWord8OffAddrAsStablePtr(staticBase, 0));
      expectMsg("base-static-readAt", IllegalStateException.class, "static Addr",
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(staticBase, 0));
      expectMsg("base-static-writeAt", IllegalStateException.class, "static Addr",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(staticBase, 0, value));
      NativeSegment seg = new NativeSegment(32);
      Addr doomed = seg.addr(8);
      seg.close();
      expectMsg("base-closed-index", IllegalStateException.class, "closed or missing",
          () -> StablePtrCells.indexStablePtrOffAddr(doomed, 0));
      expectMsg("base-closed-read", IllegalStateException.class, "closed or missing",
          () -> StablePtrCells.readStablePtrOffAddr(doomed, 0));
      expectMsg("base-closed-write", IllegalStateException.class, "closed or missing",
          () -> StablePtrCells.writeStablePtrOffAddr(doomed, 0, value));
      expectMsg("base-closed-indexAt", IllegalStateException.class, "closed or missing",
          () -> StablePtrCells.indexWord8OffAddrAsStablePtr(doomed, 0));
      expectMsg("base-closed-readAt", IllegalStateException.class, "closed or missing",
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(doomed, 0));
      expectMsg("base-closed-writeAt", IllegalStateException.class, "closed or missing",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(doomed, 0, value));
      expectMsg("base-closed-install", IllegalStateException.class, "closed or missing",
          () -> StablePtrCells.installStablePtrCells(seg, Map.of()));
    } finally {
      freeCarrier(value);
    }
  }

  /**
   * Bulk installs store no payload bytes; genuine ByteArray guest writes
   * (aligned or unaligned) expose exactly the 8 little-endian ptr.id
   * bytes in the cell while preserving registered identity and every
   * neighbor byte. OffAddr guest writes stay raw (no token exposure).
   * Zero bytes under a bulk-registered cell still load (bytes are
   * non-authoritative there); zero bytes without a cell load inert
   * (no zero rule — there is no StablePtr null word).
   */
  private static void bytesUntouched() {
    ByteArray carrier = new ByteArray(32, true);
    carrier.setRange(0, 32, (byte) 0x5a);
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr a = mkCarrier("a");
    StableTable.StablePtr b = mkCarrier("b");
    StableTable.StablePtr c = mkCarrier("c");
    StableTable.StablePtr d = mkCarrier("d");
    StableTable.StablePtr e = mkCarrier("e");
    try {
      // Zero bytes with no registration load inert (never null).
      owner.fill(0, 32, (byte) 0);
      checkStableInert("untouched-zero-inert",
          StablePtrCells.readStablePtrArray(carrier, 0), 0L);
      carrier.setRange(0, 32, (byte) 0x5a);
      // Bulk install stores no bytes; adjacent cells are disjoint.
      StablePtrCells.installStablePtrCells(owner, Map.of(0L, (Object) a, 8L, (Object) c));
      boolean clean = true;
      for (int i = 0; i < 32; i++) {
        clean &= carrier.readInt8(i) == (byte) 0x5a;
      }
      check("untouched-install-clean", clean);
      // Genuine ByteArray writes expose exactly the ptr.id token in
      // their cells; every neighbor byte (incl. the bulk cells) stays 0x5a.
      StablePtrCells.writeStablePtrArray(carrier, 2, d);
      StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 24, e);
      check("untouched-writes-clean", tokenLe(carrier, 16, d.id)
          && tokenLe(carrier, 24, e.id)
          && bytesOutside(carrier, 16, 32, (byte) 0x5a));
      // …yet every registered cell loads its identical carrier.
      check("untouched-load-0", StablePtrCells.readStablePtrArray(carrier, 0) == a);
      check("untouched-load-8", StablePtrCells.readStablePtrArray(carrier, 1) == c);
      check("untouched-load-16", StablePtrCells.readStablePtrArray(carrier, 2) == d);
      check("untouched-load-24", StablePtrCells.readWord8ArrayAsStablePtr(carrier, 24) == e);
      // Zeroing the bytes under registered cells changes nothing.
      owner.fill(0, 32, (byte) 0);
      check("untouched-zero-still-loads",
          StablePtrCells.readStablePtrArray(carrier, 0) == a
              && StablePtrCells.readStablePtrArray(carrier, 1) == c);
      // Preserve an unaligned cell and an abutting following cell without
      // introducing overlapping lifted registrations.
      ByteArray unaligned = new ByteArray(32, true);
      unaligned.setRange(0, 32, (byte) 0x5a);
      NativeSegment unalignedOwner = (NativeSegment) unaligned.mutableContents().owner;
      StablePtrCells.installStablePtrCells(unalignedOwner, Map.of(1L, (Object) b));
      StablePtrCells.writeWord8ArrayAsStablePtr(unaligned, 9, e);
      check("untouched-unaligned-adjacent-clean", tokenLe(unaligned, 9, e.id)
          && bytesOutside(unaligned, 9, 17, (byte) 0x5a));
      check("untouched-unaligned-adjacent-loads",
          StablePtrCells.readWord8ArrayAsStablePtr(unaligned, 1) == b
              && StablePtrCells.readWord8ArrayAsStablePtr(unaligned, 9) == e);
    } finally {
      freeCarrier(a);
      freeCarrier(b);
      freeCarrier(c);
      freeCarrier(d);
      freeCarrier(e);
    }
  }

  /** Registered roundtrips on all 6 bytearray entries, incl. F-P1 pairs. */
  private static void roundtripsByteArray() {
    ByteArray carrier = new ByteArray(40, true);
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr a = mkCarrier(41);
    StableTable.StablePtr w = mkCarrier(7);
    StableTable.StablePtr g = mkCarrier(9);
    StableTable.StablePtr h = mkCarrier(11);
    try {
      // Installer setup, then identical-carrier loads on both views.
      StablePtrCells.installStablePtrCells(owner, Map.of(8L, (Object) a, 24L, (Object) w));
      check("ba-elem-identical", StablePtrCells.readStablePtrArray(carrier, 1) == a);
      check("ba-at-identical", StablePtrCells.readWord8ArrayAsStablePtr(carrier, 8) == a);
      check("ba-at24-identical", StablePtrCells.readWord8ArrayAsStablePtr(carrier, 24) == w);
      check("ba-elem3-identical", StablePtrCells.readStablePtrArray(carrier, 3) == w);
      // Guest write-then-read roundtrips (element + aligned + unaligned).
      StablePtrCells.writeStablePtrArray(carrier, 0, g);
      check("ba-write-elem-roundtrip", StablePtrCells.readStablePtrArray(carrier, 0) == g);
      StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 16, h);
      check("ba-write-at-roundtrip", StablePtrCells.readWord8ArrayAsStablePtr(carrier, 16) == h);
      check("ba-write-at-alias-elem", StablePtrCells.readStablePtrArray(carrier, 2) == h);
      ByteArray unaligned = new ByteArray(40, true);
      StablePtrCells.writeWord8ArrayAsStablePtr(unaligned, 31, g);
      check("ba-write-unaligned-roundtrip",
          StablePtrCells.readWord8ArrayAsStablePtr(unaligned, 31) == g);
      // eqStablePtr# semantics over the loaded carriers: same pointer
      // compares 1, distinct pointers compare 0.
      Object loaded = StablePtrCells.readStablePtrArray(carrier, 1);
      check("ba-eq-same", StablePtrOps.equal(loaded, a) == 1L);
      check("ba-eq-distinct", StablePtrOps.equal(loaded, w) == 0L);
      check("ba-eq-write-distinct",
          StablePtrOps.equal(StablePtrCells.readStablePtrArray(carrier, 0), a) == 0L);
      // deRef observes the payload through the loaded carrier.
      check("ba-deref",
          StablePtrOps.deRef(StablePtrCells.readStablePtrArray(carrier, 1)).equals(41));
      // Disjoint unregistered offsets load inertly with their exact raw
      // bits on every read entry (partial overlap below still refuses).
      long bits32 = carrier.readInt64(32);
      checkStableInert("ba-unregistered-elem-inert",
          StablePtrCells.readStablePtrArray(carrier, 4), bits32);
      checkStableInert("ba-unregistered-at-inert",
          StablePtrCells.readWord8ArrayAsStablePtr(carrier, 32), bits32);
      // Frozen index pair over its own installed table (F-P1 agreement
      // with the read pair is pinned in fp1Agreement; here the index
      // entries load identical carriers).
      ByteArray frozen = new ByteArray(40, true).freeze();
      NativeSegment fsrc = (NativeSegment) frozen.immutableContents().owner;
      StablePtrCells.installStablePtrCells(fsrc, Map.of(0L, (Object) a));
      check("ba-index-identical", StablePtrCells.indexStablePtrArray(frozen, 0) == a);
      ByteArray frozenUnaligned = new ByteArray(40, true).freeze();
      NativeSegment fusrc = (NativeSegment) frozenUnaligned.immutableContents().owner;
      StablePtrCells.installStablePtrCells(fusrc, Map.of(3L, (Object) w));
      check("ba-indexAt-unaligned",
          StablePtrCells.indexWord8ArrayAsStablePtr(frozenUnaligned, 3) == w);
      checkStableInert("ba-index-unregistered-inert",
          StablePtrCells.indexStablePtrArray(frozen, 1), frozen.readInt64(8));
      // Offset 4 partially overlaps the registered cell at 0: guarded.
      expectMsg("ba-indexAt-unregistered", IllegalStateException.class,
          "unregistered lifted cell",
          () -> StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 4));
      // Last-full-cell and partial-8-byte edges on a 16-byte carrier.
      ByteArray small = new ByteArray(16, true);
      NativeSegment sowner = (NativeSegment) small.mutableContents().owner;
      StablePtrCells.installStablePtrCells(sowner, Map.of(8L, (Object) a));
      check("ba-last-cell", StablePtrCells.readStablePtrArray(small, 1) == a);
      check("ba-last-cell-at", StablePtrCells.readWord8ArrayAsStablePtr(small, 8) == a);
      expect("ba-partial-elem", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readStablePtrArray(small, 2));
      expect("ba-partial-at", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readWord8ArrayAsStablePtr(small, 9));
      expect("ba-partial-write", IndexOutOfBoundsException.class,
          () -> StablePtrCells.writeStablePtrArray(small, 2, a));
      expect("ba-partial-install", IndexOutOfBoundsException.class,
          () -> StablePtrCells.installStablePtrCells(sowner, Map.of(9L, (Object) a)));
      // A 12-byte carrier: offset 4 is the last full cell, offset 5 partial.
      ByteArray narrow = new ByteArray(12, true);
      NativeSegment nowner = (NativeSegment) narrow.mutableContents().owner;
      StablePtrCells.installStablePtrCells(nowner, Map.of(4L, (Object) w));
      check("ba-narrow-last", StablePtrCells.readWord8ArrayAsStablePtr(narrow, 4) == w);
      expect("ba-narrow-partial", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readWord8ArrayAsStablePtr(narrow, 5));
      expect("ba-narrow-partial-elem", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readStablePtrArray(narrow, 1));
    } finally {
      freeCarrier(a);
      freeCarrier(w);
      freeCarrier(g);
      freeCarrier(h);
    }
  }

  /**
   * Registered roundtrips on all 6 offaddr entries: nonzero bases,
   * negative in-span indices, unaligned Word8As, last-full cells.
   */
  private static void roundtripsOffAddr() {
    try (NativeSegment seg = new NativeSegment(48)) {
      StableTable.StablePtr a = mkCarrier(41);
      StableTable.StablePtr b = mkCarrier(7);
      StableTable.StablePtr c = mkCarrier(9);
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(0L, (Object) a, 8L, (Object) b));
        Addr z = seg.addr(0);
        check("off-elem0", StablePtrCells.readStablePtrOffAddr(z, 0) == a);
        check("off-index0", StablePtrCells.indexStablePtrOffAddr(z, 0) == a);
        check("off-elem1", StablePtrCells.readStablePtrOffAddr(z, 1) == b);
        check("off-at8", StablePtrCells.readWord8OffAddrAsStablePtr(z, 8) == b);
        // Nonzero base: token 16 + index 0 names cell 16; install there
        // through a guest write and read it through both views.
        Addr mid = seg.addr(16);
        StablePtrCells.writeStablePtrOffAddr(mid, 0, c);
        check("off-nonzero-elem", StablePtrCells.readStablePtrOffAddr(mid, 0) == c);
        check("off-nonzero-at", StablePtrCells.readWord8OffAddrAsStablePtr(mid, 0) == c);
        check("off-nonzero-alias", StablePtrCells.readStablePtrOffAddr(z, 2) == c);
        // Negative in-span index: token 16 + index -1 names cell 8.
        check("off-negative-inspan", StablePtrCells.readStablePtrOffAddr(mid, -1) == b);
        check("off-negative-inspan-at",
            StablePtrCells.readWord8OffAddrAsStablePtr(mid, -8) == b);
        check("off-negative-inspan-index",
            StablePtrCells.indexStablePtrOffAddr(mid, -2) == a);
        expect("off-negative-oob", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readStablePtrOffAddr(mid, -3));
        // Guest write-then-read roundtrips, incl. unaligned byte offsets.
        StablePtrCells.writeWord8OffAddrAsStablePtr(z, 25, a);
        check("off-writeAt-unaligned",
            StablePtrCells.readWord8OffAddrAsStablePtr(z, 25) == a);
        StablePtrCells.writeStablePtrOffAddr(z, 5, b);
        check("off-write-elem", StablePtrCells.readStablePtrOffAddr(z, 5) == b);
        check("off-write-elem-index", StablePtrCells.indexStablePtrOffAddr(z, 5) == b);
        // The unaligned cell at 9 stays a real positive on a separate owner.
        try (NativeSegment unaligned = new NativeSegment(32)) {
          StablePtrCells.installStablePtrCells(unaligned, Map.of(9L, (Object) c));
          Addr unalignedBase = unaligned.addr(0);
          check("off-at9-unaligned",
              StablePtrCells.readWord8OffAddrAsStablePtr(unalignedBase, 9) == c);
          check("off-indexAt9", StablePtrCells.indexWord8OffAddrAsStablePtr(unalignedBase, 9) == c);
        }
        // eqStablePtr# distinction over offaddr-loaded carriers.
        check("off-eq",
            StablePtrOps.equal(StablePtrCells.readStablePtrOffAddr(z, 0),
                StablePtrCells.readWord8OffAddrAsStablePtr(z, 0)) == 1L
                && StablePtrOps.equal(StablePtrCells.readStablePtrOffAddr(z, 0),
                    StablePtrCells.readStablePtrOffAddr(z, 1)) == 0L);
        // Last-full-cell edge on a 16-byte owner.
        try (NativeSegment small = new NativeSegment(16)) {
          StablePtrCells.installStablePtrCells(small, Map.of(8L, (Object) a));
          Addr base = small.addr(0);
          check("off-last-cell", StablePtrCells.readStablePtrOffAddr(base, 1) == a);
          check("off-last-cell-at",
              StablePtrCells.readWord8OffAddrAsStablePtr(base, 8) == a);
          expect("off-partial-at", IndexOutOfBoundsException.class,
              () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, 9));
          expect("off-partial-elem", IndexOutOfBoundsException.class,
              () -> StablePtrCells.readStablePtrOffAddr(base, 2));
        }
      } finally {
        freeCarrier(a);
        freeCarrier(b);
        freeCarrier(c);
      }
    }
  }

  /** F-P1: index and read issue the same lifted load modulo sequencing. */
  private static void fp1Agreement() {
    ByteArray carrier = new ByteArray(32, true);
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr a = mkCarrier(1);
    StableTable.StablePtr b = mkCarrier(2);
    try {
      StablePtrCells.installStablePtrCells(owner, Map.of(0L, (Object) a));
      // Same carriers through index-via-frozen-view and read-via-mutable:
      // freeze shares the segment, so both forms observe one table.
      ByteArray frozen = carrier.freeze();
      check("fp1-ba-elem",
          StablePtrCells.indexStablePtrArray(frozen, 0)
              == StablePtrCells.readStablePtrArray(carrier, 0));
      ByteArray unalignedCarrier = new ByteArray(32, true);
      NativeSegment unalignedOwner = (NativeSegment) unalignedCarrier.mutableContents().owner;
      StablePtrCells.installStablePtrCells(unalignedOwner, Map.of(7L, (Object) b));
      ByteArray unalignedFrozen = unalignedCarrier.freeze();
      check("fp1-ba-at",
          StablePtrCells.indexWord8ArrayAsStablePtr(unalignedFrozen, 7)
              == StablePtrCells.readWord8ArrayAsStablePtr(unalignedCarrier, 7));
      // Same inert loads on the ByteArray lane (OffAddr below refuses).
      long bits8 = carrier.readInt64(8);
      checkStableInert("fp1-ba-index-inert",
          StablePtrCells.indexStablePtrArray(frozen, 1), bits8);
      checkStableInert("fp1-ba-read-inert",
          StablePtrCells.readStablePtrArray(carrier, 1), bits8);
      try (NativeSegment seg = new NativeSegment(32)) {
        StableTable.StablePtr c = mkCarrier(3);
        try {
          StablePtrCells.installStablePtrCells(seg, Map.of(16L, (Object) c));
          Addr base = seg.addr(0);
          check("fp1-off-elem",
              StablePtrCells.indexStablePtrOffAddr(base, 2)
                  == StablePtrCells.readStablePtrOffAddr(base, 2));
          check("fp1-off-at",
              StablePtrCells.indexWord8OffAddrAsStablePtr(base, 16)
                  == StablePtrCells.readWord8OffAddrAsStablePtr(base, 16));
          expectMsg("fp1-off-index-unreg", IllegalStateException.class,
              "unregistered lifted cell",
              () -> StablePtrCells.indexStablePtrOffAddr(base, 0));
          expectMsg("fp1-off-read-unreg", IllegalStateException.class,
              "unregistered lifted cell",
              () -> StablePtrCells.readStablePtrOffAddr(base, 0));
        } finally {
          freeCarrier(c);
        }
      }
    } finally {
      freeCarrier(a);
      freeCarrier(b);
    }
  }

  /**
   * Cross-kind refusals in both directions: Addr loads over a lifted cell
   * refuse (seam guard, incl. zero bytes); lifted loads over an F-A2-only
   * cell refuse as unregistered. Disjoint cells of both kinds coexist.
   */
  private static void crossKind() {
    try (NativeSegment target = new NativeSegment(8)) {
      try (NativeSegment src = new NativeSegment(32)) {
        StableTable.StablePtr sp = mkCarrier(new Object());
        try {
          // Lifted-only cell: zero bytes refuse as Addr (never null),
          // nonzero bytes refuse the same way; lifted loads still work.
          StablePtrCells.installStablePtrCells(src, Map.of(8L, (Object) sp));
          src.setLong(8, 0L);
          Addr base = src.addr(0);
          expectMsg("cross-addr-over-lifted-zero", IllegalStateException.class,
              "lifted StablePtr cell", () -> base.readAddrOff(1));
          src.setLong(8, 0x1122334455667788L);
          expectMsg("cross-addr-over-lifted-nonzero", IllegalStateException.class,
              "lifted StablePtr cell", () -> base.readAddrOff(1));
          check("cross-lifted-ignores-bytes",
              StablePtrCells.readStablePtrOffAddr(base, 1) == sp);
          // F-A2-only cell on a second owner: lifted loads range-refuse
          // cross-kind (exact-miss alone is not enough).
          try (NativeSegment fsrc = new NativeSegment(32)) {
            fsrc.setLong(8, target.baseAddress());
            Addr.installPointerCells(fsrc, Map.of(8L, new Addr.PointerTarget(target, 0)));
            Addr fbase = fsrc.addr(0);
            expectMsg("cross-lifted-over-fa2-elem", IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.readStablePtrOffAddr(fbase, 1));
            expectMsg("cross-lifted-over-fa2-at", IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.readWord8OffAddrAsStablePtr(fbase, 8));
            expectMsg("cross-lifted-over-fa2-index", IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.indexStablePtrOffAddr(fbase, 1));
            // Partial range overlaps refuse cross-kind too; disjoint
            // ranges without a lifted cell refuse as unregistered.
            expectMsg("cross-lifted-over-fa2-partial4", IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.readWord8OffAddrAsStablePtr(fbase, 4));
            expectMsg("cross-lifted-over-fa2-partial12", IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.readWord8OffAddrAsStablePtr(fbase, 12));
            expectMsg("cross-lifted-disjoint-unreg0", IllegalStateException.class,
                "unregistered lifted cell",
                () -> StablePtrCells.readWord8OffAddrAsStablePtr(fbase, 0));
            expectMsg("cross-lifted-disjoint-unreg16", IllegalStateException.class,
                "unregistered lifted cell",
                () -> StablePtrCells.readWord8OffAddrAsStablePtr(fbase, 16));
            // A race-built dual registration (lifted [4,12) overlapping
            // F-A2 [8,16)) fails loud in both directions. Main's full-range
            // Addr guard also refuses the overlapping F-A2 load.
            fsrc.setLiftedCells(new NativeSegment.StablePtrCellTable(
                Map.of(4L, new NativeSegment.StablePtrCell(sp))));
            expectMsg("cross-lifted-dual-fails-loud", IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.readWord8OffAddrAsStablePtr(fbase, 4));
            expect("cross-fa2-dual-fails-loud", IllegalStateException.class,
                () -> fbase.readAddrOff(1));
            // Disjoint coexistence: lifted cell at 16 beside F-A2 at 8.
            StablePtrCells.installStablePtrCells(fsrc, Map.of(16L, (Object) sp));
            check("cross-disjoint-fa2", fbase.readAddrOff(1).owner == target);
            check("cross-disjoint-lifted",
                StablePtrCells.readStablePtrOffAddr(fbase, 2) == sp);
            expectMsg("cross-disjoint-fa2-over-lifted", IllegalStateException.class,
                "lifted StablePtr cell", () -> fbase.readAddrOff(2));
            expectMsg("cross-disjoint-lifted-over-fa2", IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.readStablePtrOffAddr(fbase, 1));
          }
          // ByteArray lane over an F-A2-only owner cell refuses too.
          ByteArray carrier = new ByteArray(32, true);
          NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
          owner.setLong(0, target.baseAddress());
          Addr.installPointerCells(owner, Map.of(0L, new Addr.PointerTarget(target, 0)));
          expectMsg("cross-ba-lifted-over-fa2", IllegalStateException.class,
              "overlaps an F-A2 pointer cell",
              () -> StablePtrCells.readStablePtrArray(carrier, 0));
          expectMsg("cross-ba-lifted-over-fa2-partial", IllegalStateException.class,
              "overlaps an F-A2 pointer cell",
              () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, 4));
        } finally {
          freeCarrier(sp);
        }
      }
    }
  }

  /**
   * Install overlap refusals in both directions, plus lifted self-overlap:
   * lifted installs over F-A2 cells refuse (exact + partial), F-A2
   * installs over lifted cells refuse (exact + partial), disjoint installs
   * succeed. Lifted-vs-lifted partial overlaps refuse while exact-offset
   * replacement and abutting/disjoint cells remain supported. Bulk installs
   * replace; guest writes merge.
   */
  private static void installOverlap() {
    try (NativeSegment target = new NativeSegment(8)) {
      StableTable.StablePtr a = mkCarrier("a");
      StableTable.StablePtr b = mkCarrier("b");
      StableTable.StablePtr c = mkCarrier("c");
      try {
        try (NativeSegment src = new NativeSegment(32)) {
          src.setLong(8, target.baseAddress());
          Addr.installPointerCells(src, Map.of(8L, new Addr.PointerTarget(target, 0)));
          // Lifted over F-A2: exact hit and every partial overlap refuse;
          // abutting cells (0..7, 16..23) succeed.
          expectMsg("overlap-lifted-exact", IllegalStateException.class,
              "overlaps an F-A2 pointer cell",
              () -> StablePtrCells.installStablePtrCells(src, Map.of(8L, (Object) a)));
          for (long off : new long[] {1, 4, 7, 9, 12, 15}) {
            final long at = off;
            expectMsg("overlap-lifted-partial-" + at, IllegalStateException.class,
                "overlaps an F-A2 pointer cell",
                () -> StablePtrCells.installStablePtrCells(src, Map.of(at, (Object) a)));
          }
          StablePtrCells.installStablePtrCells(src, Map.of(0L, (Object) a, 16L, (Object) b));
          Addr base = src.addr(0);
          check("overlap-disjoint-ok",
              StablePtrCells.readStablePtrOffAddr(base, 0) == a
                  && StablePtrCells.readStablePtrOffAddr(base, 2) == b
                  && base.readAddrOff(1).owner == target);
          // Guest single-cell writes overlap-refuse the same way.
          expectMsg("overlap-write-exact", IllegalStateException.class,
              "overlaps an F-A2 pointer cell",
              () -> StablePtrCells.writeStablePtrOffAddr(base, 1, c));
          expectMsg("overlap-write-partial", IllegalStateException.class,
              "overlaps an F-A2 pointer cell",
              () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 12, c));
          // A refused write publishes nothing: the table still holds
          // exactly the two disjoint cells (no key 12).
          check("overlap-write-publishes-nothing", src.liftedCells() != null
              && src.liftedCells().cells().size() == 2
              && !src.liftedCells().cells().containsKey(12L));
        }
        // F-A2 over lifted (seam direction, re-verified through the new
        // installer): exact + partial refuse, disjoint succeeds.
        try (NativeSegment src = new NativeSegment(32)) {
          StablePtrCells.installStablePtrCells(src, Map.of(8L, (Object) a));
          expectMsg("overlap-fa2-exact", IllegalStateException.class,
              "overlaps a lifted StablePtr cell",
              () -> Addr.installPointerCells(
                  src, Map.of(8L, new Addr.PointerTarget(target, 0))));
          expectMsg("overlap-fa2-partial", IllegalStateException.class,
              "overlaps a lifted StablePtr cell",
              () -> Addr.installPointerCells(
                  src, Map.of(4L, new Addr.PointerTarget(target, 0))));
          src.setLong(16, target.baseAddress());
          Addr.installPointerCells(src, Map.of(16L, new Addr.PointerTarget(target, 0)));
          check("overlap-fa2-disjoint-ok", src.addr(0).readAddrOff(2).owner == target);
        }
        // Bulk maps and guest writes reject partial lifted-cell overlap;
        // exact-offset replacement and disjoint merge remain supported.
        try (NativeSegment src = new NativeSegment(32)) {
          expectMsg("overlap-self-bulk-partial", IllegalStateException.class,
              "partially overlaps a lifted StablePtr cell",
              () -> StablePtrCells.installStablePtrCells(src,
                  Map.of(0L, (Object) a, 4L, (Object) b)));
          expectMsg("overlap-self-bulk-partial-above", IllegalStateException.class,
              "partially overlaps a lifted StablePtr cell",
              () -> StablePtrCells.installStablePtrCells(src,
                  Map.of(8L, (Object) a, 12L, (Object) b)));
          check("overlap-self-bulk-publishes-nothing", src.liftedCells() == null);
          StablePtrCells.installStablePtrCells(src, Map.of(0L, (Object) a));
          Addr base = src.addr(0);
          expectMsg("overlap-self-write-partial", IllegalStateException.class,
              "partially overlaps a lifted StablePtr cell",
              () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 4, b));
          expectMsg("overlap-self-write-partial-high", IllegalStateException.class,
              "partially overlaps a lifted StablePtr cell",
              () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 7, b));
          check("overlap-self-write-refused-keeps-original",
              src.liftedCells().cells().size() == 1
                  && StablePtrCells.readWord8OffAddrAsStablePtr(base, 0) == a);
          StablePtrCells.writeWord8OffAddrAsStablePtr(base, 0, c);
          check("overlap-self-exact-replacement",
              StablePtrCells.readWord8OffAddrAsStablePtr(base, 0) == c);
          StablePtrCells.writeWord8OffAddrAsStablePtr(base, 8, b);
          check("overlap-self-abutting-write",
              StablePtrCells.readWord8OffAddrAsStablePtr(base, 0) == c
                  && StablePtrCells.readWord8OffAddrAsStablePtr(base, 8) == b);
          // Bulk install replaces the whole table: cell 0 is gone.
          StablePtrCells.installStablePtrCells(src, Map.of(16L, (Object) c));
          expectMsg("overlap-replace-drops", IllegalStateException.class,
              "unregistered lifted cell",
              () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, 0));
          check("overlap-replace-loads",
              StablePtrCells.readWord8OffAddrAsStablePtr(base, 16) == c);
          // Guest writes merge: other cells stay registered.
          StablePtrCells.writeWord8OffAddrAsStablePtr(base, 24, a);
          check("overlap-merge-keeps",
              StablePtrCells.readWord8OffAddrAsStablePtr(base, 16) == c
                  && StablePtrCells.readWord8OffAddrAsStablePtr(base, 24) == a);
          // Replacement never retargets an already-returned carrier.
          Object before = StablePtrCells.readWord8OffAddrAsStablePtr(base, 16);
          StablePtrCells.writeWord8OffAddrAsStablePtr(base, 16, b);
          check("overlap-nonretarget",
              before == c
                  && StablePtrCells.readWord8OffAddrAsStablePtr(base, 16) == b
                  && StablePtrOps.equal(before, c) == 1L);
        }
      } finally {
        freeCarrier(a);
        freeCarrier(b);
        freeCarrier(c);
      }
    }
  }

  /**
   * Read-only sources refuse installs and writes explicitly (bytes-untouched
   * paths get no FFM store protection); loads over a read-only owner refuse
   * as unregistered (no table can exist there). Source-level checks run
   * before span checks. (The ByteArray lane cannot be read-only: the
   * validated contents path always materializes writable storage.)
   */
  private static void readOnly() {
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[32]);
    StableTable.StablePtr sp = mkCarrier(new Object());
    try {
      Addr base = ro.addr(0);
      expectMsg("readonly-install", IllegalStateException.class, "read-only",
          () -> StablePtrCells.installStablePtrCells(ro, Map.of(0L, (Object) sp)));
      expectMsg("readonly-write-elem", IllegalStateException.class, "read-only",
          () -> StablePtrCells.writeStablePtrOffAddr(base, 0, sp));
      expectMsg("readonly-write-at", IllegalStateException.class, "read-only",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 8, sp));
      expectMsg("readonly-load-elem", IllegalStateException.class,
          "unregistered lifted cell", () -> StablePtrCells.readStablePtrOffAddr(base, 0));
      expectMsg("readonly-load-at", IllegalStateException.class,
          "unregistered lifted cell",
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, 0));
      // Read-only wins over span faults (source checks first), on both the
      // bulk installer and the single-cell write paths.
      expectMsg("readonly-beats-span-install", IllegalStateException.class, "read-only",
          () -> StablePtrCells.installStablePtrCells(ro, Map.of(99L, (Object) sp)));
      expectMsg("readonly-beats-span-write", IllegalStateException.class, "read-only",
          () -> StablePtrCells.writeStablePtrOffAddr(base, 99, sp));
      check("readonly-publishes-nothing", ro.liftedCells() == null);
    } finally {
      freeCarrier(sp);
    }
  }

  /** Scale/add overflow plus partial-8-byte spans on all 12 entries. */
  private static void spansOverflow() {
    ByteArray carrier = new ByteArray(16, true);
    ByteArray frozen = new ByteArray(16, true).freeze();
    ByteArray narrow = new ByteArray(12, true);
    StableTable.StablePtr value = mkCarrier(new Object());
    try {
      // Past-end: element index 2 -> byte 16; byte offset 16.
      expect("span-ba-read-past-end", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readStablePtrArray(carrier, 2));
      expect("span-ba-index-past-end", IndexOutOfBoundsException.class,
          () -> StablePtrCells.indexStablePtrArray(frozen, 2));
      expect("span-ba-readAt-past-end", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, 16));
      expect("span-ba-indexAt-past-end", IndexOutOfBoundsException.class,
          () -> StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 16));
      expect("span-ba-write-past-end", IndexOutOfBoundsException.class,
          () -> StablePtrCells.writeStablePtrArray(carrier, 2, value));
      expect("span-ba-writeAt-past-end", IndexOutOfBoundsException.class,
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 16, value));
      // Partial cell: 12-byte carrier, cell at 8 needs bytes 8..15.
      expect("span-ba-read-partial", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readStablePtrArray(narrow, 1));
      expect("span-ba-readAt-partial", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readWord8ArrayAsStablePtr(narrow, 8));
      expect("span-ba-writeAt-partial", IndexOutOfBoundsException.class,
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(narrow, 8, value));
      // Negative out-of-span (contents bases sit at token 0).
      expect("span-ba-read-negative", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readStablePtrArray(carrier, -1));
      expect("span-ba-index-negative", IndexOutOfBoundsException.class,
          () -> StablePtrCells.indexStablePtrArray(frozen, -1));
      expect("span-ba-readAt-negative", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, -8));
      expect("span-ba-write-negative", IndexOutOfBoundsException.class,
          () -> StablePtrCells.writeStablePtrArray(carrier, -1, value));
      // Element scale overflow/underflow (checked index*8).
      expectMsg("span-ba-read-mulmax", IndexOutOfBoundsException.class,
          "index*width overflow",
          () -> StablePtrCells.readStablePtrArray(carrier, Long.MAX_VALUE));
      expectMsg("span-ba-index-mulmin", IndexOutOfBoundsException.class,
          "index*width overflow",
          () -> StablePtrCells.indexStablePtrArray(frozen, Long.MIN_VALUE));
      expectMsg("span-ba-write-mulmin", IndexOutOfBoundsException.class,
          "index*width overflow",
          () -> StablePtrCells.writeStablePtrArray(carrier, Long.MIN_VALUE, value));
      // Word8As extremes are span faults (never alignment refusals:
      // unaligned-tolerant). MAX/MIN both fail the span check.
      expect("span-ba-readAt-max", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, Long.MAX_VALUE));
      expect("span-ba-readAt-min", IndexOutOfBoundsException.class,
          () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, Long.MIN_VALUE));
      expect("span-ba-indexAt-max", IndexOutOfBoundsException.class,
          () -> StablePtrCells.indexWord8ArrayAsStablePtr(frozen, Long.MAX_VALUE));
      expect("span-ba-writeAt-max", IndexOutOfBoundsException.class,
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(carrier, Long.MAX_VALUE, value));
      try (NativeSegment seg = new NativeSegment(16)) {
        Addr base = seg.addr(0);
        expect("span-off-read-past-end", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readStablePtrOffAddr(base, 2));
        expect("span-off-index-past-end", IndexOutOfBoundsException.class,
            () -> StablePtrCells.indexStablePtrOffAddr(base, 2));
        expect("span-off-readAt-past-end", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, 16));
        expect("span-off-write-past-end", IndexOutOfBoundsException.class,
            () -> StablePtrCells.writeStablePtrOffAddr(base, 2, value));
        expect("span-off-writeAt-past-end", IndexOutOfBoundsException.class,
            () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 16, value));
        expect("span-off-partial-at", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, 9));
        expect("span-off-negative", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readStablePtrOffAddr(base, -1));
        expect("span-off-readAt-negative", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, -1));
        expectMsg("span-off-mulmax", IndexOutOfBoundsException.class,
            "index*width overflow",
            () -> StablePtrCells.readStablePtrOffAddr(base, Long.MAX_VALUE));
        expect("span-off-at-max", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, Long.MAX_VALUE));
        expect("span-off-at-min", IndexOutOfBoundsException.class,
            () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, Long.MIN_VALUE));
        // Token add overflow: base near MAX + index/offset (checked add).
        Addr high = seg.addr(Long.MAX_VALUE - 4);
        expectMsg("span-off-add-overflow", IndexOutOfBoundsException.class,
            "addr+offset overflow",
            () -> StablePtrCells.readStablePtrOffAddr(high, 1));
        expectMsg("span-off-add-overflow-at", IndexOutOfBoundsException.class,
            "addr+offset overflow",
            () -> StablePtrCells.readWord8OffAddrAsStablePtr(seg.addr(8), Long.MAX_VALUE));
        // Refused writes publish nothing: the table stays absent and later
        // loads refuse as unregistered.
        expect("span-off-write-oob", IndexOutOfBoundsException.class,
            () -> StablePtrCells.writeStablePtrOffAddr(base, 99, value));
        check("span-off-failed-write-no-table", seg.liftedCells() == null);
        expectMsg("span-off-failed-write-unreg", IllegalStateException.class,
            "unregistered lifted cell", () -> StablePtrCells.readStablePtrOffAddr(base, 0));
      }
    } finally {
      freeCarrier(value);
    }
  }

  /**
   * Stale-after-free at load: a registered carrier that leaves the runtime
   * table refuses with op + id + offset context on every read entry (both
   * views, both lanes). Replacing the table drops entries (unregistered,
   * not stale).
   */
  private static void staleAfterFree() {
    ByteArray carrier = new ByteArray(32, true);
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr a = mkCarrier("stale-a");
    StableTable.StablePtr b = mkCarrier("stale-b");
    check("stale-setup-live", StableTable.RUNTIME.contains(a) && StableTable.RUNTIME.contains(b));
    StablePtrCells.installStablePtrCells(owner, Map.of(0L, (Object) a, 8L, (Object) b));
    check("stale-setup-loads", StablePtrCells.readStablePtrArray(carrier, 0) == a
        && StablePtrCells.readWord8ArrayAsStablePtr(carrier, 8) == b);
    ByteArray frozen = carrier.freeze();
    freeCarrier(a);
    check("stale-setup-absent", !StableTable.RUNTIME.contains(a));
    expectStale("stale-ba-read", "readStablePtrArray#", a.id, 0,
        () -> StablePtrCells.readStablePtrArray(carrier, 0));
    expectStale("stale-ba-readAt", "readWord8ArrayAsStablePtr#", a.id, 0,
        () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, 0));
    expectStale("stale-ba-index", "indexStablePtrArray#", a.id, 0,
        () -> StablePtrCells.indexStablePtrArray(frozen, 0));
    expectStale("stale-ba-indexAt", "indexWord8ArrayAsStablePtr#", a.id, 0,
        () -> StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 0));
    // The live sibling still loads identically through every entry.
    check("stale-sibling-loads", StablePtrCells.readStablePtrArray(carrier, 1) == b
        && StablePtrCells.readWord8ArrayAsStablePtr(carrier, 8) == b
        && StablePtrCells.indexStablePtrArray(frozen, 1) == b
        && StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 8) == b);
    try (NativeSegment seg = new NativeSegment(32)) {
      StableTable.StablePtr c = mkCarrier("stale-c");
      StablePtrCells.writeStablePtrOffAddr(seg.addr(0), 1, c);
      check("stale-off-setup", StablePtrCells.readStablePtrOffAddr(seg.addr(0), 1) == c);
      freeCarrier(c);
      expectStale("stale-off-read", "readStablePtrOffAddr#", c.id, 8,
          () -> StablePtrCells.readStablePtrOffAddr(seg.addr(0), 1));
      expectStale("stale-off-index", "indexStablePtrOffAddr#", c.id, 8,
          () -> StablePtrCells.indexStablePtrOffAddr(seg.addr(0), 1));
      expectStale("stale-off-readAt", "readWord8OffAddrAsStablePtr#", c.id, 8,
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(seg.addr(0), 8));
      expectStale("stale-off-indexAt", "indexWord8OffAddrAsStablePtr#", c.id, 8,
          () -> StablePtrCells.indexWord8OffAddrAsStablePtr(seg.addr(0), 8));
      // Bulk replacement drops the stale entry: unregistered, not stale.
      StableTable.StablePtr d = mkCarrier("fresh-d");
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(16L, (Object) d));
        expectMsg("stale-replaced-unregistered", IllegalStateException.class,
            "unregistered lifted cell",
            () -> StablePtrCells.readStablePtrOffAddr(seg.addr(0), 1));
        check("stale-replaced-loads",
            StablePtrCells.readStablePtrOffAddr(seg.addr(0), 2) == d);
      } finally {
        freeCarrier(d);
      }
    }
    freeCarrier(b);
  }

  /**
   * Freeze/thaw share: the lifted table lives on the pinned segment, not
   * the wrapper, so frozen and thawed views observe one table with no
   * propagation. Frozen writes still refuse with cells present.
   */
  private static void freezeThawShare() {
    ByteArray carrier = new ByteArray(32, true);
    StableTable.StablePtr a = mkCarrier(1);
    StableTable.StablePtr b = mkCarrier(2);
    try {
      StablePtrCells.writeStablePtrArray(carrier, 0, a);
      ByteArray frozen = carrier.freeze();
      check("share-index-sees-write", StablePtrCells.indexStablePtrArray(frozen, 0) == a);
      check("share-indexAt-sees-write",
          StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 0) == a);
      ByteArray thawed = frozen.thaw();
      check("share-thaw-reads", StablePtrCells.readStablePtrArray(thawed, 0) == a);
      // Writes through either mutable view land in the shared table.
      StablePtrCells.writeWord8ArrayAsStablePtr(thawed, 8, b);
      check("share-thaw-write-visible",
          StablePtrCells.readWord8ArrayAsStablePtr(carrier, 8) == b
              && StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 8) == b);
      StablePtrCells.writeStablePtrArray(carrier, 2, b);
      check("share-orig-write-visible",
          StablePtrCells.indexStablePtrArray(frozen, 2) == b);
      // Frozen writes refuse even with a live table underneath.
      expectMsg("share-frozen-write", IllegalStateException.class, "frozen",
          () -> StablePtrCells.writeStablePtrArray(frozen, 0, a));
      expectMsg("share-frozen-writeAt", IllegalStateException.class, "frozen",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(frozen, 0, a));
    } finally {
      freeCarrier(a);
      freeCarrier(b);
    }
  }

  /**
   * ByteArray guard battery (frozen seam, both sides): restructuring with
   * any lifted cells refuses; byte writes intersecting a registered cell
   * refuse; disjoint and empty ranges pass. Plain reads over a cell stay
   * UNQUALIFIED (never a refusal).
   */
  private static void arrayGuards() {
    ByteArray pinned = new ByteArray(32, true);
    pinned.pin();
    NativeSegment owner = (NativeSegment) pinned.mutableContents().owner;
    StableTable.StablePtr sp = mkCarrier(new Object());
    try {
      StablePtrCells.installStablePtrCells(owner, Map.of(8L, (Object) sp));
      // Restructuring refuses with any cells present (even empty copies).
      expectMsg("guard-resize", IllegalStateException.class, "registered lifted cells",
          () -> pinned.resize(16));
      expectMsg("guard-shrink", IllegalStateException.class, "registered lifted cells",
          () -> pinned.shrink(16));
      ByteArray other = new ByteArray(32, true);
      expectMsg("guard-copy-src", IllegalStateException.class, "registered lifted cells",
          () -> ByteArray.copy(pinned, 0, other, 0, 4));
      expectMsg("guard-copy-dst", IllegalStateException.class, "registered lifted cells",
          () -> ByteArray.copy(other, 0, pinned, 0, 4));
      expectMsg("guard-copy-empty", IllegalStateException.class, "registered lifted cells",
          () -> ByteArray.copy(pinned, 0, other, 0, 0));
      expectMsg("guard-freeze-copy", IllegalStateException.class, "registered lifted cells",
          () -> pinned.freezeCopy());
      // setRange: intersecting refuses (exact, straddling, edge-touching),
      // disjoint and empty ranges pass.
      expectMsg("guard-set-exact", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.setRange(8, 8, (byte) 0));
      expectMsg("guard-set-straddle", IllegalStateException.class,
          "intersects a registered lifted", () -> pinned.setRange(4, 8, (byte) 0));
      expectMsg("guard-set-tail", IllegalStateException.class,
          "intersects a registered lifted", () -> pinned.setRange(15, 1, (byte) 0));
      pinned.setRange(0, 8, (byte) 3);
      check("guard-set-disjoint-lo", pinned.readInt8(0) == (byte) 3);
      pinned.setRange(16, 16, (byte) 4);
      check("guard-set-disjoint-hi", pinned.readInt8(31) == (byte) 4);
      pinned.setRange(0, 0, (byte) 0);
      check("guard-set-empty-ok", true);
      // All 8 plain writes refuse intersecting ranges.
      expectMsg("guard-w8", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeInt8(10, (byte) 1));
      expectMsg("guard-w16", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeInt16(9, (short) 1));
      expectMsg("guard-w32", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeInt32(12, 1));
      expectMsg("guard-w64", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeInt64(8, 1L));
      expectMsg("guard-wfloat", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeFloat(12, 1.0f));
      expectMsg("guard-wdouble", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeDouble(8, 1.0));
      expectMsg("guard-w32ord", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeInt32(8, 1, java.nio.ByteOrder.BIG_ENDIAN));
      expectMsg("guard-w64ord", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.writeInt64(8, 1L, java.nio.ByteOrder.BIG_ENDIAN));
      // Disjoint plain writes pass, each read back immediately (later
      // writes reuse the same disjoint lane, so only the read-back pins
      // the write). All lanes sit below the cell at 8..15, plus one byte
      // above it.
      pinned.writeInt8(0, (byte) 7);
      check("guard-plain-w8", pinned.readInt8(0) == (byte) 7);
      pinned.writeInt16(0, (short) 0x102);
      check("guard-plain-w16", pinned.readInt16(0) == (short) 0x102);
      pinned.writeInt32(0, 0x11223344);
      check("guard-plain-w32", pinned.readInt32(0) == 0x11223344);
      pinned.writeInt64(0, 0x1122334455667788L);
      check("guard-plain-w64", pinned.readInt64(0) == 0x1122334455667788L);
      pinned.writeFloat(0, 1.5f);
      check("guard-plain-wfloat", pinned.readFloat(0) == 1.5f);
      pinned.writeDouble(0, 2.5);
      check("guard-plain-wdouble", pinned.readDouble(0) == 2.5);
      pinned.writeInt32(0, 9, java.nio.ByteOrder.BIG_ENDIAN);
      check("guard-plain-w32ord",
          pinned.readInt32(0, java.nio.ByteOrder.BIG_ENDIAN) == 9);
      pinned.writeInt64(0, 10L, java.nio.ByteOrder.BIG_ENDIAN);
      check("guard-plain-w64ord",
          pinned.readInt64(0, java.nio.ByteOrder.BIG_ENDIAN) == 10L);
      pinned.writeInt8(31, (byte) 5);
      check("guard-plain-hi", pinned.readInt8(31) == (byte) 5);
      // All 9 atomic writes refuse intersecting lanes.
      expectMsg("guard-awrite", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.atomicWriteWord(8, 1L));
      expectMsg("guard-casw", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.casWord(8, 0L, 1L));
      expectMsg("guard-cas32", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.casInt32(8, 0, 1));
      expectMsg("guard-cas64", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.casInt64(8, 0L, 1L));
      expectMsg("guard-add", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.fetchAddWord(8, 1L));
      expectMsg("guard-sub", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.fetchSubWord(8, 1L));
      expectMsg("guard-and", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.fetchAndWord(8, 1L));
      expectMsg("guard-or", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.fetchOrWord(8, 1L));
      expectMsg("guard-xor", IllegalStateException.class, "intersects a registered lifted",
          () -> pinned.fetchXorWord(8, 1L));
      // Disjoint atomic lanes pass (aligned, both sides of the cell).
      pinned.atomicWriteWord(0, 0xAAL);
      check("guard-atomic-disjoint-write", pinned.atomicReadWord(0) == 0xAAL);
      pinned.writeInt64(16, 0L);
      check("guard-atomic-disjoint-casw", pinned.casWord(16, 0L, 1L) == 0L);
      check("guard-atomic-disjoint-cas32", pinned.casInt32(0, 0xAA, 0xBB) == 0xAA);
      pinned.writeInt64(24, 100L);
      check("guard-atomic-disjoint-add", pinned.fetchAddWord(24, 2L) == 100L);
      // Plain and atomic READS over a registered cell are UNQUALIFIED:
      // they observe bytes (still zero: every intersecting write above
      // refused before storing) and never refuse.
      check("guard-reads-unqualified",
          pinned.readInt64(8) == 0L && pinned.atomicReadWord(8) == 0L);
      // Heap-only arrays carry no table: writes pass trivially.
      ByteArray heap = new ByteArray(32, false);
      heap.writeInt64(8, 0x1122334455667788L);
      check("guard-heap-write-ok", heap.readInt64(8) == 0x1122334455667788L);
      // The guards disturbed nothing: the cell still loads identically.
      check("guard-cell-intact", StablePtrCells.readStablePtrArray(pinned, 1) == sp);
    } finally {
      freeCarrier(sp);
    }
  }

  /**
   * Pin migration carries F-A2-BA detached-owner semantics (no guard on
   * unpin itself): after {@code unpin} the carrier loads inertly; after
   * {@code pin} the new owner carries no table, so loads are inert until
   * the producer registers the new owner. {@code migrateFromPin} keeps
   * the owner, so the table survives.
   */
  private static void pinMigration() {
    ByteArray carrier = new ByteArray(32, true);
    NativeSegment src = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr sp = mkCarrier(new Object());
    try {
      carrier.writeInt64(0, 0x0A0B0C0D0E0F1011L);
      StablePtrCells.installStablePtrCells(src, Map.of(8L, (Object) sp));
      check("migrate-before", StablePtrCells.readStablePtrArray(carrier, 1) == sp);
      // migrateFromPin keeps the owner: the table (and the load) survives.
      carrier.migrateFromPin();
      check("migrate-copyback-survives",
          StablePtrCells.readStablePtrArray(carrier, 1) == sp
              && (NativeSegment) carrier.mutableContents().owner == src);
      carrier.unpin();
      checkStableInert("migrate-unpinned-inert",
          StablePtrCells.readStablePtrArray(carrier, 1), carrier.readInt64(8));
      carrier.pin();
      // Raw words survived the round trip through the heap…
      check("migrate-words-survive", carrier.readInt64(0) == 0x0A0B0C0D0E0F1011L);
      // …but the new owner has no table, so the load is inert (exact bits).
      NativeSegment again = (NativeSegment) carrier.mutableContents().owner;
      check("migrate-new-owner", again != src);
      checkStableInert("migrate-unregistered-inert",
          StablePtrCells.readStablePtrArray(carrier, 1), carrier.readInt64(8));
      checkStableInert("migrate-at-unregistered-inert",
          StablePtrCells.readWord8ArrayAsStablePtr(carrier, 8), carrier.readInt64(8));
      // Re-registering the new owner restores the load.
      StablePtrCells.installStablePtrCells(again, Map.of(8L, (Object) sp));
      check("migrate-reregistered",
          StablePtrCells.readWord8ArrayAsStablePtr(carrier, 8) == sp);
    } finally {
      freeCarrier(sp);
    }
  }

  private static void gcPressure() {
    for (int i = 0; i < 20; i++) {
      byte[] junk = new byte[1 << 16];
      if (junk.length == 0) {
        throw new AssertionError("unreachable");
      }
    }
    System.gc();
  }

  private static void awaitClear(String name, WeakReference<?> ref) {
    boolean cleared = ref.get() == null;
    for (int i = 0; i < 60 && !cleared; i++) {
      gcPressure();
      try {
        Thread.sleep(25);
      } catch (InterruptedException interrupted) {
        Thread.currentThread().interrupt();
        throw new AssertionError(name + ": interrupted", interrupted);
      }
      cleared = ref.get() == null;
    }
    check(name, cleared);
  }

  private record Retained(NativeSegment owner, WeakReference<StableTable.StablePtr> ref) {}

  private static Retained gcRetainSetup() {
    ByteArray carrier = new ByteArray(32, true);
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr sp = mkCarrier(new Object());
    StablePtrCells.installStablePtrCells(owner, Map.of(0L, (Object) sp));
    StableTable.RUNTIME.free(sp.id);
    return new Retained(owner, new WeakReference<>(sp));
  }

  /**
   * The lifted table retains its carriers (SEMANTIC-ROOT): after the
   * runtime table frees the id, the carrier object survives while the
   * owner lives, and collects once the table releases it. Retention
   * without liveness: loads refuse stale throughout.
   */
  private static void gcTableRetains() {
    Retained kept = gcRetainSetup();
    gcPressure();
    StableTable.StablePtr held = kept.ref.get();
    check("gc-table-retains-after-free", held != null);
    held = null;
    final NativeSegment owner = kept.owner;
    expectMsg("gc-stale-after-free", IllegalStateException.class, "stale StablePtr",
        () -> StablePtrCells.readStablePtrOffAddr(owner.addr(0), 0));
    // Replacing the table with an empty one releases the carrier.
    StablePtrCells.installStablePtrCells(owner, Map.of());
    check("gc-empty-install", owner.liftedCells() != null && owner.liftedCells().cells().isEmpty());
    awaitClear("gc-table-release-collects", kept.ref);
  }

  private record CycleRefs(WeakReference<NativeSegment> owner,
      WeakReference<StableTable.StablePtr> sp) {}

  private static CycleRefs gcCycleSetup() {
    NativeSegment src = new NativeSegment(32);
    Object[] referent = new Object[] {src};
    StableTable.StablePtr sp = mkCarrier(referent);
    StablePtrCells.installStablePtrCells(src, Map.of(8L, (Object) sp));
    StableTable.RUNTIME.free(sp.id);
    return new CycleRefs(new WeakReference<>(src), new WeakReference<>(sp));
  }

  /**
   * Owner -&gt; table -&gt; carrier -&gt; referent -&gt; owner cycles are
   * ordinary unrooted object graphs: with no static registry, the whole
   * cycle collects once the last external reference is dropped.
   */
  private static void gcCycle() {
    CycleRefs refs = gcCycleSetup();
    awaitClear("gc-cycle-owner", refs.owner);
    awaitClear("gc-cycle-carrier", refs.sp);
  }

  private record Replaced(NativeSegment owner, WeakReference<StableTable.StablePtr> oldW,
      WeakReference<StableTable.StablePtr> newW, long newId) {}

  private static Replaced gcReplaceSetup() {
    ByteArray carrier = new ByteArray(32, true);
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr oldSp = mkCarrier("old");
    StableTable.StablePtr newSp = mkCarrier("new");
    StablePtrCells.installStablePtrCells(owner, Map.of(0L, (Object) oldSp));
    if (StablePtrCells.readStablePtrArray(carrier, 0) != oldSp) {
      throw new AssertionError("replace setup");
    }
    StablePtrCells.writeStablePtrArray(carrier, 0, newSp);
    if (StablePtrCells.readStablePtrArray(carrier, 0) != newSp) {
      throw new AssertionError("replace setup");
    }
    StableTable.RUNTIME.free(oldSp.id);
    return new Replaced(owner, new WeakReference<>(oldSp),
        new WeakReference<>(newSp), newSp.id);
  }

  /**
   * Replacement: the freed, replaced carrier collects while the live
   * replacement stays retained by the table (and the runtime table).
   */
  private static void gcReplacement() {
    Replaced kept = gcReplaceSetup();
    awaitClear("gc-replaced-old-collects", kept.oldW);
    gcPressure();
    check("gc-replacement-new-retained", kept.newW.get() != null);
    StableTable.RUNTIME.free(kept.newId);
  }

  /**
   * Array-side entries enforce the LOGICAL length, not just the owner
   * allocation span: after a shrink the contents span still covers the old
   * cells, but loads and writes past logical refuse. The owner-level bulk
   * installer has no logical length, so it still accepts owner-span cells;
   * the offaddr lane likewise governs by owner span only.
   */
  private static void logicalSpan() {
    ByteArray carrier = new ByteArray(32, true);
    carrier.pin();
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    check("logical-owner-span", owner.byteSize() == 32);
    carrier.shrink(16);
    check("logical-shrunk", carrier.length() == 16 && owner.byteSize() == 32);
    StableTable.StablePtr a = mkCarrier(1);
    StableTable.StablePtr b = mkCarrier(2);
    try {
      StablePtrCells.installStablePtrCells(owner, Map.of(8L, (Object) a, 24L, (Object) b));
      check("logical-inspan-loads", StablePtrCells.readStablePtrArray(carrier, 1) == a);
      expectMsg("logical-read-past", IndexOutOfBoundsException.class, "logical span",
          () -> StablePtrCells.readStablePtrArray(carrier, 3));
      expectMsg("logical-readAt-past", IndexOutOfBoundsException.class, "logical span",
          () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, 24));
      expectMsg("logical-write-past", IndexOutOfBoundsException.class, "logical span",
          () -> StablePtrCells.writeStablePtrArray(carrier, 3, a));
      expectMsg("logical-writeAt-past", IndexOutOfBoundsException.class, "logical span",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 24, a));
      ByteArray frozen = carrier.freeze();
      expectMsg("logical-index-past", IndexOutOfBoundsException.class, "logical span",
          () -> StablePtrCells.indexStablePtrArray(frozen, 3));
      expectMsg("logical-indexAt-past", IndexOutOfBoundsException.class, "logical span",
          () -> StablePtrCells.indexWord8ArrayAsStablePtr(frozen, 24));
      // Boundary: offset 8 is the last full in-logical cell (bytes 8..15).
      check("logical-last", StablePtrCells.readWord8ArrayAsStablePtr(carrier, 8) == a);
      expectMsg("logical-edge-partial", IndexOutOfBoundsException.class, "logical span",
          () -> StablePtrCells.readWord8ArrayAsStablePtr(carrier, 9));
      // The offaddr lane has no logical length: owner span still governs.
      Addr base = owner.addr(0);
      check("logical-offaddr-owner-span",
          StablePtrCells.readStablePtrOffAddr(base, 3) == b);
    } finally {
      freeCarrier(a);
      freeCarrier(b);
    }
  }

  /**
   * Same-owner copy/merge/publish serializes on the owner monitor: racing
   * single-cell writes to distinct offsets lose no update. Join-based and
   * deterministic (no timing dependence).
   */
  private static void concurrentMerge() throws Throwable {
    try (NativeSegment seg = new NativeSegment(256)) {
      int threads = 4;
      int perThread = 8;
      StableTable.StablePtr[] values = new StableTable.StablePtr[threads * perThread];
      for (int i = 0; i < values.length; i++) {
        values[i] = mkCarrier(i);
      }
      try {
        Thread[] workers = new Thread[threads];
        Throwable[] failures = new Throwable[threads];
        for (int t = 0; t < threads; t++) {
          final int slot = t;
          workers[t] = new Thread(() -> {
            try {
              for (int k = 0; k < perThread; k++) {
                long at = (long) (slot * perThread + k) * 8L;
                StablePtrCells.writeWord8OffAddrAsStablePtr(
                    seg.addr(0), at, values[slot * perThread + k]);
              }
            } catch (Throwable failure) {
              failures[slot] = failure;
            }
          });
          workers[t].start();
        }
        for (Thread w : workers) {
          w.join(30000);
        }
        for (int t = 0; t < threads; t++) {
          if (workers[t].isAlive()) {
            throw new AssertionError("merge worker stuck");
          }
          if (failures[t] != null) {
            throw new AssertionError("merge worker failed", failures[t]);
          }
        }
        boolean all = true;
        for (int i = 0; i < values.length; i++) {
          all &= StablePtrCells.readWord8OffAddrAsStablePtr(seg.addr(0), (long) i * 8L)
              == values[i];
        }
        check("merge-no-lost-update", all);
        check("merge-table-size", seg.liftedCells() != null
            && seg.liftedCells().cells().size() == values.length);
      } finally {
        for (StableTable.StablePtr v : values) {
          freeCarrier(v);
        }
      }
    }
  }

  private static void run() throws Throwable {
    descriptorShape();
    nullRefusals();
    carrierMatrix();
    baseProfiles();
    bytesUntouched();
    roundtripsByteArray();
    roundtripsOffAddr();
    fp1Agreement();
    crossKind();
    installOverlap();
    readOnly();
    spansOverflow();
    staleAfterFree();
    freezeThawShare();
    logicalSpan();
    concurrentMerge();
    arrayGuards();
    pinMigration();
    gcTableRetains();
    gcCycle();
    gcReplacement();
    System.out.println("stableptrcell-checks " + checks);
  }

  public static void main(String[] args) throws Throwable {
    run();
  }
}
