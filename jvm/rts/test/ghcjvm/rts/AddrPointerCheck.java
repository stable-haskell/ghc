// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.Map;

/**
 * Focused F-A2 {@code readAddrOffAddr#} bridge checks: the seven-cell
 * trusted layout, zero/negative/interior/offset cells, runtime
 * negatives and boundaries, lifetime/retention, release/acquire
 * publication, and install-time malformed-registration refusal.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.AddrPointerCheck}. This check acts as the trusted
 * in-package producer: it writes raw pointer words and publishes cell
 * tables through the package-private install API, exactly as the real
 * IPE producer will. Concurrent unsynchronized raw-native mutation
 * versus the table, close races, and ByteArray Pin/atomics interactions
 * stay UNQUALIFIED (ADR 0022 D5) and are not exercised here.
 */
public final class AddrPointerCheck {
  private AddrPointerCheck() {}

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

  /** Read a NUL-terminated CString suffix through a native Addr (truncates at NUL). */
  private static byte[] cBytes(Addr addr, int max) {
    java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
    for (int i = 0; i < max; i++) {
      byte b = addr.readInt8Off(i);
      if (b == 0) {
        break;
      }
      out.write(b);
    }
    return out.toByteArray();
  }

  private static String cString(Addr addr, int max) {
    return new String(cBytes(addr, max), StandardCharsets.UTF_8);
  }

  private static byte[] nulTerminated(String text) {
    byte[] raw = text.getBytes(StandardCharsets.UTF_8);
    byte[] out = new byte[raw.length + 1];
    System.arraycopy(raw, 0, out, 0, raw.length);
    return out;
  }

  private static void descriptorShape() throws Exception {
    var read = Addr.class.getMethod("readAddrOff", long.class);
    check("descriptor-public-addr-long",
        java.lang.reflect.Modifier.isPublic(read.getModifiers())
            && read.getReturnType() == Addr.class);
    var install = Addr.class.getDeclaredMethod("installPointerCells",
        NativeSegment.class, Map.class);
    check("install-package-private",
        !java.lang.reflect.Modifier.isPublic(install.getModifiers())
            && !java.lang.reflect.Modifier.isProtected(install.getModifiers())
            && !java.lang.reflect.Modifier.isPrivate(install.getModifiers()));
  }

  /** Seven distinct CString fields at the real InfoProvEnt cell offsets. */
  private static void sevenCellLayout() {
    String[] fields = {"alpha", "bravo-2", "", "héllo-🌍", "with\0embedded", "sixth", "seventh!"};
    long[] cells = {8, 24, 32, 40, 48, 56, 64};
    try (NativeSegment src = new NativeSegment(72)) {
      Map<Long, Addr.PointerTarget> table = new LinkedHashMap<>();
      NativeSegment[] targets = new NativeSegment[fields.length];
      for (int i = 0; i < fields.length; i++) {
        targets[i] = NativeSegment.readOnlyCString(nulTerminated(fields[i]));
        long bits = targets[i].baseAddress();
        src.setLong(cells[i], bits);
        table.put(cells[i], new Addr.PointerTarget(targets[i], 0));
      }
      // Field 0 (table pointer) stays zero: unregistered zero yields null.
      Addr base = src.addr(0);
      check("seven-cell-zero-field0-null", base.readAddrOff(0).eq(Addr.nullAddr()));
      Addr.installPointerCells(src, table);
      String[] want = {"alpha", "bravo-2", "", "héllo-🌍", "with", "sixth", "seventh!"};
      for (int i = 0; i < fields.length; i++) {
        Addr got = base.readAddrOff(cells[i] / 8);
        check("seven-cell-" + i + "-profile",
            got.profile() == Addr.Profile.NATIVE && got.token == 0);
        check("seven-cell-" + i + "-bytes", cString(got, 64).equals(want[i]));
      }
      // In-span nonzero word with no registration refuses (no range search).
      src.setLong(16, targets[0].baseAddress());
      expect("seven-cell-unregistered-index2", IllegalStateException.class,
          () -> base.readAddrOff(2));
    }
  }

  private static void zeroNegativeInteriorCells() {
    try (NativeSegment src = new NativeSegment(32)) {
      try (NativeSegment target = new NativeSegment(16)) {
        target.setLong(0, 0x0102030405060708L);
        src.setLong(0, target.baseAddress() + 3);
        src.setLong(8, 0L);
        Addr.installPointerCells(src,
            Map.of(0L, new Addr.PointerTarget(target, 3)));
        // Interior offset with low bits set succeeds when exactly registered.
        Addr interior = src.addr(0).readAddrOff(0);
        check("interior-token3", interior.token == 3);
        check("interior-byte", interior.readInt8Off(0) == (byte) 0x05);
        // Zero word maps to nullAddr after the span checks.
        Addr zero = src.addr(0).readAddrOff(1);
        check("zero-is-null", zero.eq(Addr.nullAddr())
            && zero.profile() == Addr.Profile.PURE && zero.token == 0);
        // Negative in-span index: token 16 + index -2 -> cell 0.
        Addr neg = src.addr(16).readAddrOff(-2);
        check("negative-in-span", neg.token == 3 && neg.readInt8Off(0) == (byte) 0x05);
        // Nonzero base token: token 8 + index 0 -> zero cell 8.
        check("base-token8-zero",
            src.addr(8).readAddrOff(0).eq(Addr.nullAddr()));
      }
    }
    // Last full cell of a minimal owner: size 8, cell 0..8 exact.
    try (NativeSegment src = new NativeSegment(8)) {
      try (NativeSegment target = new NativeSegment(8)) {
        src.setLong(0, target.baseAddress());
        Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0)));
        check("last-cell-minimal", src.addr(0).readAddrOff(0).token == 0);
      }
    }
  }

  private static void staleAndCopyRefusals() {
    try (NativeSegment src = new NativeSegment(24)) {
      try (NativeSegment target = new NativeSegment(16)) {
        long exact = target.baseAddress() + 4;
        src.setLong(0, exact);
        Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 4)));
        Addr base = src.addr(0);
        check("offset4-roundtrip", base.readAddrOff(0).token == 4);
        // Mutated word (still nonzero): stale words refuse.
        src.setLong(0, exact + 8);
        expect("stale-word", IllegalStateException.class, () -> base.readAddrOff(0));
        // Restore: the table itself is intact.
        src.setLong(0, exact);
        check("restore-roundtrip", base.readAddrOff(0).token == 4);
        // Mutated to zero: the zero rule applies, not the table.
        src.setLong(0, 0L);
        check("mutated-to-zero-null", base.readAddrOff(0).eq(Addr.nullAddr()));
        src.setLong(0, exact);
        // Wrong registered offset: memory holds addr+0, table says +4.
        // Cell 8 is registered at +4 so the refusal exercises the
        // stale-word path; the asserted message distinguishes it from
        // the unregistered-cell path.
        src.setLong(8, target.baseAddress());
        Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 4),
            8L, new Addr.PointerTarget(target, 4)));
        expectMsg("wrong-registered-offset", IllegalStateException.class,
            "stale or unregistered pointer word", () -> base.readAddrOff(1));
        // Unregistered copy: identical raw words, no trusted table.
        try (NativeSegment copy = new NativeSegment(24)) {
          copy.setLong(0, exact);
          expect("unregistered-copy", IllegalStateException.class,
              () -> copy.addr(0).readAddrOff(0));
        }
        // Unknown nonzero bits with no table at all.
        src.setLong(16, 0x1234567890abcdefL);
        expect("unknown-bits", IllegalStateException.class, () -> base.readAddrOff(2));
      }
    }
  }

  private static void profilesSpansOverflow() {
    expect("pure-source", IllegalStateException.class, () -> Addr.pure(0).readAddrOff(0));
    expect("pure-source-nonzero", IllegalStateException.class, () -> Addr.pure(7).readAddrOff(1));
    expect("static-source", IllegalStateException.class,
        () -> Addr.staticBytes(new byte[16]).readAddrOff(0));
    expect("null-carrier", IllegalStateException.class, () -> Addr.nativeAddr(null, 0));
    try (NativeSegment src = new NativeSegment(16)) {
      Addr base = src.addr(0);
      try (NativeSegment twelve = new NativeSegment(12)) {
        expect("partial-cell-12", IndexOutOfBoundsException.class,
            () -> twelve.addr(0).readAddrOff(1));
      }
      expect("partial-cell-token9", IndexOutOfBoundsException.class,
          () -> base.plus(9).readAddrOff(0));
      // Span checks precede the zero rule: a zero partial cell still refuses.
      try (NativeSegment partial = new NativeSegment(12)) {
        partial.setLong(4, 0L);
        expect("zero-partial-refuses", IndexOutOfBoundsException.class,
            () -> partial.addr(0).readAddrOff(1));
      }
      expect("negative-out-of-span", IndexOutOfBoundsException.class,
          () -> base.readAddrOff(-1));
      expect("scale-overflow-max", IndexOutOfBoundsException.class,
          () -> base.readAddrOff(Long.MAX_VALUE));
      expect("scale-overflow-min", IndexOutOfBoundsException.class,
          () -> base.readAddrOff(Long.MIN_VALUE));
      expect("add-overflow", IndexOutOfBoundsException.class,
          () -> Addr.nativeAddr(src, Long.MAX_VALUE).readAddrOff(1));
    }
    NativeSegment closedSrc = new NativeSegment(16);
    Addr closedAddr = closedSrc.addr(0);
    closedSrc.close();
    expect("closed-source", IllegalStateException.class, () -> closedAddr.readAddrOff(0));
  }

  private static void endExactTransport() {
    NativeSegment target = NativeSegment.readOnlyCString(nulTerminated("end-exact"));
    try (NativeSegment src = new NativeSegment(8)) {
      long bits = target.baseAddress() + target.byteSize();
      src.setLong(0, bits);
      Addr.installPointerCells(src,
          Map.of(0L, new Addr.PointerTarget(target, target.byteSize())));
      Addr end = src.addr(0).readAddrOff(0);
      check("end-exact-token", end.token == target.byteSize());
      // Byte dereference of the end-exact address faults; the byte before reads.
      expect("end-exact-deref", IndexOutOfBoundsException.class, () -> end.readInt8Off(0));
      check("end-exact-prev", end.plus(-1).readInt8Off(0) == 0);
    }
  }

  private static void readOnlyStoreRefusal() {
    NativeSegment ro = NativeSegment.readOnlyCString(nulTerminated("frozen"));
    check("readonly-bytes", cString(ro.addr(0), 16).equals("frozen"));
    Addr addr = ro.addr(0);
    // In-span 8B lane on its own 8-byte read-only owner: the store is
    // fully within span, so the refusal is the read-only guard rather
    // than a bounds fault; assert the readonly cause.
    NativeSegment ro8 = NativeSegment.readOnlyCString(nulTerminated("frozen8"));
    expectMsg("readonly-setlong", RuntimeException.class, "read-only",
        () -> ro8.addr(0).writeInt64OffAt(0, 1));
    expect("readonly-setbyte", RuntimeException.class, () -> addr.writeInt8Off(0, (byte) 1));
    expect("readonly-setrange", RuntimeException.class, () -> addr.setRange(1, 0));
    expect("readonly-direct", RuntimeException.class, () -> ro.setByte(0, (byte) 1));
    check("readonly-unchanged", cString(ro.addr(0), 16).equals("frozen"));
    expect("readonly-close", IllegalStateException.class, ro::close);
    expect("readonly-null", IllegalArgumentException.class,
        () -> NativeSegment.readOnlyCString(null));
    // The factory copies: later caller-array mutation is not observed.
    byte[] mutable = nulTerminated("snap");
    NativeSegment snap = NativeSegment.readOnlyCString(mutable);
    mutable[0] = (byte) 'X';
    check("readonly-copy", cString(snap.addr(0), 8).equals("snap"));
    // Empty input: zero-length owner; every dereference faults.
    NativeSegment empty = NativeSegment.readOnlyCString(new byte[0]);
    check("readonly-empty-size", empty.byteSize() == 0);
    expect("readonly-empty-deref", IndexOutOfBoundsException.class,
        () -> empty.addr(0).readInt8Off(0));
  }

  private static void closedTarget() {
    NativeSegment src = new NativeSegment(8);
    NativeSegment target = new NativeSegment(8);
    target.setLong(0, 0x1122334455667788L);
    src.setLong(0, target.baseAddress());
    Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0)));
    Addr loaded = src.addr(0).readAddrOff(0);
    check("closed-target-before", loaded.readInt64OffAt(0) == 0x1122334455667788L);
    target.close();
    expect("closed-target-load", IllegalStateException.class, () -> src.addr(0).readAddrOff(0));
    expect("closed-target-deref", IllegalStateException.class, () -> loaded.readInt8Off(0));
    src.close();
  }

  private static void tableReplacementKeepsReturned() {
    try (NativeSegment src = new NativeSegment(8)) {
      NativeSegment first = NativeSegment.readOnlyCString(nulTerminated("first"));
      NativeSegment second = NativeSegment.readOnlyCString(nulTerminated("second"));
      src.setLong(0, first.baseAddress());
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(first, 0)));
      Addr before = src.addr(0).readAddrOff(0);
      src.setLong(0, second.baseAddress());
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(second, 0)));
      Addr after = src.addr(0).readAddrOff(0);
      check("replace-new", cString(after, 8).equals("second"));
      check("replace-old-kept", cString(before, 8).equals("first"));
    }
  }

  private static void installRefusals() {
    try (NativeSegment src = new NativeSegment(16)) {
      try (NativeSegment target = new NativeSegment(8)) {
        target.setLong(0, 1L);
        expect("install-null-source", IllegalStateException.class,
            () -> Addr.installPointerCells(null, Map.of()));
        expect("install-null-cells", IllegalStateException.class,
            () -> Addr.installPointerCells(src, null));
        Map<Long, Addr.PointerTarget> nullValue = new LinkedHashMap<>();
        nullValue.put(0L, null);
        expect("install-null-target", IllegalStateException.class,
            () -> Addr.installPointerCells(src, nullValue));
        Map<Long, Addr.PointerTarget> nullKey = new LinkedHashMap<>();
        nullKey.put(null, new Addr.PointerTarget(target, 0));
        expect("install-null-cell", IndexOutOfBoundsException.class,
            () -> Addr.installPointerCells(src, nullKey));
        expect("install-null-owner", IllegalStateException.class,
            () -> Addr.installPointerCells(src,
                Map.of(0L, new Addr.PointerTarget(null, 0))));
        expect("install-negative-target-off", IndexOutOfBoundsException.class,
            () -> Addr.installPointerCells(src,
                Map.of(0L, new Addr.PointerTarget(target, -1))));
        expect("install-past-end-target-off", IndexOutOfBoundsException.class,
            () -> Addr.installPointerCells(src,
                Map.of(0L, new Addr.PointerTarget(target, 9))));
        expect("install-negative-cell", IndexOutOfBoundsException.class,
            () -> Addr.installPointerCells(src,
                Map.of(-8L, new Addr.PointerTarget(target, 0))));
        expect("install-partial-cell", IndexOutOfBoundsException.class,
            () -> Addr.installPointerCells(src,
                Map.of(9L, new Addr.PointerTarget(target, 0))));
        NativeSegment closedTarget = new NativeSegment(8);
        closedTarget.close();
        expect("install-closed-target", IllegalStateException.class,
            () -> Addr.installPointerCells(src,
                Map.of(0L, new Addr.PointerTarget(closedTarget, 0))));
      }
    }
    NativeSegment closedSrc = new NativeSegment(16);
    closedSrc.close();
    expect("install-closed-source", IllegalStateException.class,
        () -> Addr.installPointerCells(closedSrc, Map.of()));
  }

  /** Build a registered source, then drop every reference except the source itself. */
  private static NativeSegment buildSourceOnly() {
    NativeSegment src = new NativeSegment(8);
    NativeSegment target = NativeSegment.readOnlyCString(nulTerminated("retained"));
    src.setLong(0, target.baseAddress());
    Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0)));
    return src;
  }

  /**
   * Build, load, close the explicit shared source arena, then drop
   * everything except the returned Addr. The detached Addr retains only
   * the automatic-lifetime target, so closing the source preserves the
   * retention claim while leaving no abandoned explicit arena behind.
   */
  private static Addr buildAddrOnly() {
    NativeSegment src = new NativeSegment(8);
    NativeSegment target = NativeSegment.readOnlyCString(nulTerminated("detached"));
    src.setLong(0, target.baseAddress());
    Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0)));
    Addr detached = src.addr(0).readAddrOff(0);
    src.close();
    return detached;
  }

  private static void gcLoop() throws InterruptedException {
    for (int i = 0; i < 10; i++) {
      System.gc();
      Thread.sleep(10);
    }
  }

  private static void retention() throws InterruptedException {
    // The source/table alone retains the target before any load.
    NativeSegment src = buildSourceOnly();
    gcLoop();
    check("source-retains-target", cString(src.addr(0).readAddrOff(0), 16).equals("retained"));
    src.close();
    // The returned Addr retains the target after the source is gone.
    Addr detached = buildAddrOnly();
    gcLoop();
    check("addr-retains-target", cString(detached, 16).equals("detached"));
  }

  private static void publication() throws InterruptedException {
    final NativeSegment[] box = new NativeSegment[1];
    Thread producer = new Thread(() -> {
      NativeSegment src = new NativeSegment(8);
      NativeSegment target = NativeSegment.readOnlyCString(nulTerminated("published"));
      src.setLong(0, target.baseAddress());
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0)));
      box[0] = src;
    });
    producer.start();
    producer.join();
    check("publish-join-sees-table", cString(box[0].addr(0).readAddrOff(0), 16).equals("published"));
    box[0].close();
  }

  /**
   * Eventual-handoff smoke (NOT a wrong-order discriminator): the consumer
   * tolerates null until success, and the target bytes predate
   * {@code Thread.start}, so a pass only shows the published table is
   * eventually observed. It does not prove a wrong-order plant (table
   * published before the words are written) would fail. Kept for its
   * smoke value only; no proof-strength ordering claim is made here.
   */
  private static void eventualHandoffSmoke() throws InterruptedException {
    final NativeSegment src = new NativeSegment(8);
    final NativeSegment target = NativeSegment.readOnlyCString(nulTerminated("ordered"));
    final Addr[] seen = new Addr[1];
    Thread consumer = new Thread(() -> {
      long deadline = System.nanoTime() + 10_000_000_000L;
      for (;;) {
        Addr got;
        try {
          got = src.addr(0).readAddrOff(0);
        } catch (IllegalStateException transitional) {
          // Publication window: the word is written before the table is
          // published, so a concurrent load in between must refuse
          // fail-closed. Only that transitional refusal keeps spinning.
          if (transitional.getMessage() == null
              || !transitional.getMessage().contains("unregistered pointer cell")) {
            throw transitional;
          }
          if (System.nanoTime() > deadline) {
            return;
          }
          Thread.onSpinWait();
          continue;
        }
        if (!got.eq(Addr.nullAddr())) {
          seen[0] = got;
          return;
        }
        if (System.nanoTime() > deadline) {
          return;
        }
        Thread.onSpinWait();
      }
    });
    consumer.start();
    // Let the consumer observe the pre-publication zero word first.
    Thread.sleep(50);
    src.setLong(0, target.baseAddress());
    Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 0)));
    consumer.join(15_000);
    check("eventual-handoff-smoke-seen", seen[0] != null);
    check("eventual-handoff-smoke-bytes", seen[0] != null && cString(seen[0], 16).equals("ordered"));
    src.close();
  }

  /**
   * Ownership shape: no static registry may root pointer tables, and the
   * table must live on the source owner as a volatile instance field. (A
   * static weak-key map with strong values retains self-pointer and A-B
   * cycles forever; per-owner storage leaves them unrooted.)
   */
  private static void noStaticRoots() {
    for (Field field : Addr.class.getDeclaredFields()) {
      if (java.lang.reflect.Modifier.isStatic(field.getModifiers())) {
        check("no-static-map-in-addr:" + field.getName(),
            !Map.class.isAssignableFrom(field.getType()));
      }
    }
    for (String gone : new String[] {"POINTER_CELLS", "POINTER_CELLS_LOCK"}) {
      boolean absent;
      try {
        Addr.class.getDeclaredField(gone);
        absent = false;
      } catch (NoSuchFieldException e) {
        absent = true;
      }
      check("no-addr-field-" + gone, absent);
    }
    for (Field field : NativeSegment.class.getDeclaredFields()) {
      if (java.lang.reflect.Modifier.isStatic(field.getModifiers())) {
        check("no-static-map-in-segment:" + field.getName(),
            !Map.class.isAssignableFrom(field.getType()));
      }
    }
    boolean volatileTable = false;
    for (Field field : NativeSegment.class.getDeclaredFields()) {
      int mods = field.getModifiers();
      if (!java.lang.reflect.Modifier.isStatic(mods)
          && java.lang.reflect.Modifier.isVolatile(mods)
          && field.getType().getName().contains("PointerCellTable")) {
        volatileTable = true;
      }
    }
    check("table-volatile-on-owner", volatileTable);
  }

  /**
   * Install a self-pointer cell, round-trip it, close the explicit shared
   * arena, and expose only a weak ref. Native memory is released by the
   * explicit close; the weak ref proves only Java-level unrootedness (no
   * static registry roots the cycle), never native release.
   */
  private static java.lang.ref.WeakReference<NativeSegment> buildSelfPointer() {
    NativeSegment src = new NativeSegment(8);
    src.setLong(0, src.baseAddress());
    Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(src, 0)));
    Addr got = src.addr(0).readAddrOff(0);
    check("self-pointer-roundtrip", got.token == 0 && got.owner == src);
    src.close();
    return new java.lang.ref.WeakReference<>(src);
  }

  /** A self-pointer cycle is Java-unrooted: dropping the closed owner collects it. */
  private static void selfPointerCycle() throws InterruptedException {
    java.lang.ref.WeakReference<NativeSegment> ref = buildSelfPointer();
    boolean collected = false;
    for (int i = 0; i < 30; i++) {
      System.gc();
      Thread.sleep(10);
      if (ref.get() == null) {
        collected = true;
        break;
      }
    }
    check("self-pointer-collected", collected);
  }

  /**
   * Install an A-B cycle, round-trip both directions, close both explicit
   * shared arenas, and keep only weak refs. Native memory is released by
   * the explicit closes; the weak refs prove only Java-level unrootedness
   * (no static registry roots the cycle), never native release.
   */
  private static java.lang.ref.WeakReference<?>[] buildMutualCycle() {
    NativeSegment a = new NativeSegment(8);
    NativeSegment b = new NativeSegment(8);
    a.setLong(0, b.baseAddress());
    b.setLong(0, a.baseAddress());
    Addr.installPointerCells(a, Map.of(0L, new Addr.PointerTarget(b, 0)));
    Addr.installPointerCells(b, Map.of(0L, new Addr.PointerTarget(a, 0)));
    Addr toB = a.addr(0).readAddrOff(0);
    Addr toA = b.addr(0).readAddrOff(0);
    check("mutual-roundtrip", toB.owner == b && toA.owner == a);
    a.close();
    b.close();
    return new java.lang.ref.WeakReference<?>[] {
      new java.lang.ref.WeakReference<>(a), new java.lang.ref.WeakReference<>(b)};
  }

  /** An A-B cycle is Java-unrooted: dropping both closed owners collects both. */
  private static void mutualCycle() throws InterruptedException {
    java.lang.ref.WeakReference<?>[] refs = buildMutualCycle();
    boolean collected = false;
    for (int i = 0; i < 30; i++) {
      System.gc();
      Thread.sleep(10);
      if (refs[0].get() == null && refs[1].get() == null) {
        collected = true;
        break;
      }
    }
    check("mutual-cycle-collected", collected);
  }

  /** Same cell offset on two sources resolves per owner; replace is local. */
  private static void perOwnerIsolation() {
    NativeSegment first = NativeSegment.readOnlyCString(nulTerminated("owner-A"));
    NativeSegment second = NativeSegment.readOnlyCString(nulTerminated("owner-B"));
    NativeSegment third = NativeSegment.readOnlyCString(nulTerminated("owner-C"));
    try (NativeSegment srcA = new NativeSegment(8);
        NativeSegment srcB = new NativeSegment(8)) {
      srcA.setLong(0, first.baseAddress());
      srcB.setLong(0, second.baseAddress());
      Addr.installPointerCells(srcA, Map.of(0L, new Addr.PointerTarget(first, 0)));
      Addr.installPointerCells(srcB, Map.of(0L, new Addr.PointerTarget(second, 0)));
      check("per-owner-a", cString(srcA.addr(0).readAddrOff(0), 16).equals("owner-A"));
      check("per-owner-b", cString(srcB.addr(0).readAddrOff(0), 16).equals("owner-B"));
      // Replacing A's table leaves B's table untouched: storage is per owner.
      srcA.setLong(0, third.baseAddress());
      Addr.installPointerCells(srcA, Map.of(0L, new Addr.PointerTarget(third, 0)));
      check("per-owner-replace-a",
          cString(srcA.addr(0).readAddrOff(0), 16).equals("owner-C"));
      check("per-owner-replace-b-kept",
          cString(srcB.addr(0).readAddrOff(0), 16).equals("owner-B"));
    }
  }

  private static void run() throws Throwable {
    descriptorShape();
    sevenCellLayout();
    zeroNegativeInteriorCells();
    staleAndCopyRefusals();
    profilesSpansOverflow();
    endExactTransport();
    readOnlyStoreRefusal();
    closedTarget();
    tableReplacementKeepsReturned();
    installRefusals();
    retention();
    publication();
    eventualHandoffSmoke();
    noStaticRoots();
    selfPointerCycle();
    mutualCycle();
    perOwnerIsolation();
    System.out.println("addrpointer-checks " + checks);
  }

  public static void main(String[] args) throws Throwable {
    run();
  }
}
