// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.Arrays;
import java.util.Map;

/**
 * Focused checks for the six generic OffAddr vector legs in {@link
 * VecOffAddrOps} ({@code indexOffAddr#}, {@code readOffAddr#}, {@code
 * writeOffAddr#}, {@code indexOffAddrAs#}, {@code readOffAddrAs#}, {@code
 * writeOffAddrAs#}).
 *
 * <p>Pins the helper descriptors, LE lane transfers across all 30 {@link
 * VecCarrier.Kind} shapes on both the ordinary (full-width scale) and the
 * {@code As} (scalar-element scale) views, F-P1 index/read agreement,
 * exact-end and one-byte-short spans, overflow/underflow geometry,
 * negative in-span indices, NATIVE-only profiles, closed/read-only
 * owners, lifted-cell intersect guards, kind-mismatch-before-mutation,
 * and bit-exact float patterns (NaN payloads, signed zeros, infinities).
 * Span/profile/ordering behavior itself stays owned by the frozen {@code
 * Addr.readNativeBytes/writeNativeBytes} primitives (MEM-NATIVE-SPAN-001,
 * pinned by {@code NativeSpanCheck}); this check pins the vector layer
 * above them.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.VecOffAddrCheck}.
 */
public final class VecOffAddrCheck {
  private VecOffAddrCheck() {}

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
    Class<?> ops = VecOffAddrOps.class;
    Class<?> kind = VecCarrier.Kind.class;
    for (String read : new String[] {
        "indexOffAddr", "readOffAddr", "indexOffAddrAs", "readOffAddrAs"}) {
      Method m = ops.getMethod(read, Addr.class, long.class, kind);
      check("helper-" + read + "-public-static",
          Modifier.isPublic(m.getModifiers()) && Modifier.isStatic(m.getModifiers())
              && m.getReturnType() == VecCarrier.class);
    }
    for (String write : new String[] {"writeOffAddr", "writeOffAddrAs"}) {
      Method m = ops.getMethod(write, Addr.class, long.class, VecCarrier.class, kind);
      check("helper-" + write + "-public-static-void",
          Modifier.isPublic(m.getModifiers()) && Modifier.isStatic(m.getModifiers())
              && m.getReturnType() == void.class);
    }
    long publicCount = Arrays.stream(ops.getDeclaredMethods())
        .filter(m -> Modifier.isPublic(m.getModifiers())).count();
    check("helper-six-public", publicCount == 6);
    check("helper-eleven-declared", ops.getDeclaredMethods().length == 11);
    // No new storage: the helper holds no table, no registry, no fields at all.
    check("helper-no-fields", ops.getDeclaredFields().length == 0);
    check("helper-no-nested", ops.getDeclaredClasses().length == 0);
    Constructor<?> ctor = ops.getDeclaredConstructor();
    check("helper-private-ctor", Modifier.isPrivate(ctor.getModifiers()));
  }

  private static void helperNullRefusals() {
    VecCarrier.Kind kind = VecCarrier.Kind.I32x4;
    VecCarrier value = VecCarrier.of(kind, new long[] {1, 2, 3, 4});
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      expectMsg("index-null-base", IllegalStateException.class, "null base Addr",
          () -> VecOffAddrOps.indexOffAddr(null, 0, kind));
      expectMsg("read-null-base", IllegalStateException.class, "null base Addr",
          () -> VecOffAddrOps.readOffAddr(null, 0, kind));
      expectMsg("indexAs-null-base", IllegalStateException.class, "null base Addr",
          () -> VecOffAddrOps.indexOffAddrAs(null, 0, kind));
      expectMsg("readAs-null-base", IllegalStateException.class, "null base Addr",
          () -> VecOffAddrOps.readOffAddrAs(null, 0, kind));
      expectMsg("write-null-base", IllegalStateException.class, "null base Addr",
          () -> VecOffAddrOps.writeOffAddr(null, 0, value, kind));
      expectMsg("writeAs-null-base", IllegalStateException.class, "null base Addr",
          () -> VecOffAddrOps.writeOffAddrAs(null, 0, value, kind));
      expectMsg("read-null-kind", IllegalArgumentException.class, "null vector kind",
          () -> VecOffAddrOps.readOffAddr(base, 0, null));
      expectMsg("indexAs-null-kind", IllegalArgumentException.class, "null vector kind",
          () -> VecOffAddrOps.indexOffAddrAs(base, 0, null));
      expectMsg("write-null-kind", IllegalArgumentException.class, "null vector kind",
          () -> VecOffAddrOps.writeOffAddr(base, 0, value, null));
      expectMsg("writeAs-null-kind", IllegalArgumentException.class, "null vector kind",
          () -> VecOffAddrOps.writeOffAddrAs(base, 0, value, null));
      expectMsg("write-null-carrier", IllegalArgumentException.class, "kind does not match",
          () -> VecOffAddrOps.writeOffAddr(base, 0, null, kind));
      expectMsg("writeAs-null-carrier", IllegalArgumentException.class, "kind does not match",
          () -> VecOffAddrOps.writeOffAddrAs(base, 0, null, kind));
      expectMsg("write-kind-mismatch", IllegalArgumentException.class, "kind does not match",
          () -> VecOffAddrOps.writeOffAddr(base, 0, value, VecCarrier.Kind.W32x4));
      expectMsg("writeAs-kind-mismatch", IllegalArgumentException.class, "kind does not match",
          () -> VecOffAddrOps.writeOffAddrAs(base, 0, value, VecCarrier.Kind.F32x4));
    }
  }

  private static int width(VecCarrier.Kind kind) {
    return kind.lanes * (kind.elemBits / 8);
  }

  private static long raw(VecCarrier.Kind kind, int lane, int seed) {
    long v = 0x9e3779b97f4a7c15L * (seed + 1L) + 0xd1b54a32d192ed03L * (lane + 3L);
    if (lane >= 4) {
      return v;
    }
    if (kind.isFloat && kind.elemBits == 32) {
      return switch (lane % 4) {
        case 0 -> 0x7f800001L | (seed & 0x003ffffeL);
        case 1 -> 0x80000000L;
        case 2 -> 0x00000000L;
        default -> 0x7f800000L;
      };
    }
    if (kind.isFloat) {
      return switch (lane % 4) {
        case 0 -> 0x7ff0000000000001L | (seed & 0x0007fffffffffffEL);
        case 1 -> 0x8000000000000000L;
        case 2 -> 0L;
        default -> 0x7ff0000000000000L;
      };
    }
    return switch (lane % 4) {
      case 0 -> 0L;
      case 1 -> -1L;
      case 2 -> 1L << (kind.elemBits - 1);
      default -> kind.elemBits == 64 ? Long.MAX_VALUE : (1L << (kind.elemBits - 1)) - 1;
    };
  }

  private static long[] lanes(VecCarrier.Kind kind, int seed) {
    long[] out = new long[kind.lanes];
    for (int i = 0; i < out.length; i++) {
      out[i] = VecCarrier.canonical(kind, raw(kind, i, seed));
    }
    return out;
  }

  private static byte[] encode(VecCarrier.Kind kind, long[] values) {
    int laneBytes = kind.elemBits / 8;
    byte[] out = new byte[width(kind)];
    for (int lane = 0; lane < kind.lanes; lane++) {
      long v = values[lane];
      for (int b = 0; b < laneBytes; b++) {
        out[lane * laneBytes + b] = (byte) (v >>> (b * 8));
      }
    }
    return out;
  }

  private static long[] decode(VecCarrier.Kind kind, byte[] bytes) {
    int laneBytes = kind.elemBits / 8;
    long[] out = new long[kind.lanes];
    for (int lane = 0; lane < kind.lanes; lane++) {
      long v = 0;
      for (int b = 0; b < laneBytes; b++) {
        v |= (bytes[lane * laneBytes + b] & 0xffL) << (b * 8);
      }
      out[lane] = VecCarrier.canonical(kind, v);
    }
    return out;
  }

  private static void putBytes(NativeSegment seg, long offset, byte[] bytes) {
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(offset + i, bytes[i]);
    }
  }

  private static byte[] getBytes(NativeSegment seg, long offset, int length) {
    byte[] out = new byte[length];
    for (int i = 0; i < length; i++) {
      out[i] = seg.getByte(offset + i);
    }
    return out;
  }

  private static void checkCarrier(
      String name, VecCarrier got, VecCarrier.Kind kind, long[] expected) {
    check(name + "-kind", got.kind() == kind);
    check(name + "-lanes", Arrays.equals(got.lanes(), expected));
  }

  private static void everyKind() {
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      int bytes = width(kind);
      int laneBytes = kind.elemBits / 8;
      long[] expected = lanes(kind, kind.ordinal() + 1);
      byte[] encoded = encode(kind, expected);
      String name = kind.toString();

      // Ordinary view: index 1 names bytes [width, 2*width).
      try (NativeSegment seg = new NativeSegment(bytes * 2 + laneBytes)) {
        byte[] seed = new byte[bytes * 2 + laneBytes];
        for (int i = 0; i < seed.length; i++) {
          seed[i] = (byte) (i * 73 + kind.ordinal() * 19 + 0x35);
        }
        putBytes(seg, 0, seed);
        putBytes(seg, bytes, encoded);
        Addr base = seg.addr(0);
        long[] ordinaryExpected = decode(kind, Arrays.copyOfRange(
            seedWith(seed, bytes, encoded), bytes, bytes + bytes));
        checkCarrier(name + "-index-ordinary",
            VecOffAddrOps.indexOffAddr(base, 1, kind), kind, ordinaryExpected);
        checkCarrier(name + "-read-ordinary",
            VecOffAddrOps.readOffAddr(base, 1, kind), kind, ordinaryExpected);
        VecOffAddrOps.writeOffAddr(seg.addr(bytes), 0, VecCarrier.of(kind, expected), kind);
        check(name + "-ordinary-write-bytes",
            Arrays.equals(getBytes(seg, bytes, bytes), encoded));
        checkCarrier(name + "-ordinary-write-readback",
            VecOffAddrOps.readOffAddr(base, 1, kind), kind, expected);
      }

      // As view: index 1 names bytes [laneBytes, laneBytes+width).
      try (NativeSegment seg = new NativeSegment(bytes * 2 + laneBytes)) {
        putBytes(seg, laneBytes, encoded);
        Addr base = seg.addr(0);
        checkCarrier(name + "-index-as",
            VecOffAddrOps.indexOffAddrAs(base, 1, kind), kind, expected);
        checkCarrier(name + "-read-as",
            VecOffAddrOps.readOffAddrAs(base, 1, kind), kind, expected);
        for (int i = 0; i < bytes; i++) {
          seg.setByte(laneBytes + i, (byte) 0);
        }
        VecOffAddrOps.writeOffAddrAs(base, 1, VecCarrier.of(kind, expected), kind);
        check(name + "-as-write-bytes",
            Arrays.equals(getBytes(seg, laneBytes, bytes), encoded));
        checkCarrier(name + "-as-write-readback",
            VecOffAddrOps.readOffAddrAs(base, 1, kind), kind, expected);
      }

      // Exact-end spans succeed on both views.
      try (NativeSegment exact = new NativeSegment(bytes)) {
        VecOffAddrOps.writeOffAddr(exact.addr(0), 0, VecCarrier.of(kind, expected), kind);
        check(name + "-ordinary-exact-end",
            Arrays.equals(getBytes(exact, 0, bytes), encoded));
      }
      try (NativeSegment exactAs = new NativeSegment(bytes + laneBytes)) {
        VecOffAddrOps.writeOffAddrAs(exactAs.addr(0), 1, VecCarrier.of(kind, expected), kind);
        check(name + "-as-exact-end",
            Arrays.equals(getBytes(exactAs, laneBytes, bytes), encoded));
      }

      // One-byte-short spans refuse before any byte changes, on both views.
      try (NativeSegment shortSpan = new NativeSegment(bytes)) {
        shortSpan.fill(0, bytes, (byte) 0x5a);
        final VecCarrier v = VecCarrier.of(kind, expected);
        expect(name + "-ordinary-short-span", IndexOutOfBoundsException.class,
            () -> VecOffAddrOps.writeOffAddr(shortSpan.addr(1), 0, v, kind));
        boolean clean = true;
        for (int i = 0; i < bytes; i++) {
          clean &= shortSpan.getByte(i) == (byte) 0x5a;
        }
        check(name + "-ordinary-short-unchanged", clean);
        expect(name + "-ordinary-short-read", IndexOutOfBoundsException.class,
            () -> VecOffAddrOps.readOffAddr(shortSpan.addr(1), 0, kind));
      }
      try (NativeSegment shortAs = new NativeSegment(bytes + laneBytes)) {
        shortAs.fill(0, bytes + laneBytes, (byte) 0x5a);
        final VecCarrier v = VecCarrier.of(kind, expected);
        expect(name + "-as-short-span", IndexOutOfBoundsException.class,
            () -> VecOffAddrOps.writeOffAddrAs(shortAs.addr(1), 1, v, kind));
        boolean clean = true;
        for (int i = 0; i < bytes + laneBytes; i++) {
          clean &= shortAs.getByte(i) == (byte) 0x5a;
        }
        check(name + "-as-short-unchanged", clean);
      }
    }
  }

  private static byte[] seedWith(byte[] seed, int offset, byte[] value) {
    byte[] result = seed.clone();
    System.arraycopy(value, 0, result, offset, value.length);
    return result;
  }

  /**
   * Scale probes: ordinary indices step by the full vector width, {@code
   * As} indices step by the scalar element width, and index 0 aliases
   * across both views (byte offset 0 either way).
   */
  private static void scaleProbes() {
    VecCarrier.Kind kind = VecCarrier.Kind.F64x2;
    int bytes = width(kind);
    int laneBytes = kind.elemBits / 8;
    check("scale-f64x2-width", bytes == 16 && laneBytes == 8);
    try (NativeSegment seg = new NativeSegment(48)) {
      seg.fill(0, 48, (byte) 0);
      Addr base = seg.addr(0);
      VecCarrier v = VecCarrier.of(kind, new long[] {0x0102030405060708L, 0x1112131415161718L});
      // Ordinary index 1 touches bytes 16..31 only (x16 scaling).
      VecOffAddrOps.writeOffAddr(base, 1, v, kind);
      check("scale-ordinary-index1",
          seg.getByte(0) == 0 && seg.getByte(15) == 0 && seg.getByte(32) == 0
              && seg.getLong(16) == 0x0102030405060708L
              && seg.getLong(24) == 0x1112131415161718L);
      // As index 2 touches bytes 16..31 too (x8 scaling): the alias cell.
      seg.fill(0, 48, (byte) 0);
      VecOffAddrOps.writeOffAddrAs(base, 2, v, kind);
      check("scale-as-index2-alias",
          seg.getByte(15) == 0 && seg.getByte(32) == 0
              && seg.getLong(16) == 0x0102030405060708L);
      // As index 1 touches bytes 8..23: no x16 scaling on the As view.
      seg.fill(0, 48, (byte) 0);
      VecOffAddrOps.writeOffAddrAs(base, 1, v, kind);
      check("scale-as-index1-distinct",
          seg.getByte(7) == 0 && seg.getByte(8) == (byte) 0x08
              && seg.getByte(23) == (byte) 0x11 && seg.getByte(24) == 0);
      // Reads agree on the alias cell: ordinary 1 == As 2.
      seg.fill(0, 48, (byte) 0);
      VecOffAddrOps.writeOffAddr(base, 1, v, kind);
      check("scale-read-alias",
          VecOffAddrOps.readOffAddrAs(base, 2, kind).equals(
              VecOffAddrOps.readOffAddr(base, 1, kind)));
      // Index 0 aliases across views at byte offset 0.
      check("scale-index0-alias",
          VecOffAddrOps.readOffAddrAs(base, 0, kind).equals(
              VecOffAddrOps.readOffAddr(base, 0, kind)));
    }
  }

  private static void spansOverflow() {
    VecCarrier.Kind kind = VecCarrier.Kind.I32x4;
    int bytes = width(kind);
    VecCarrier v = VecCarrier.broadcast(kind, 0x77);
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      // Negative out-of-span on both views.
      expect("span-negative-ordinary", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddr(base, -1, kind));
      expect("span-negative-as", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddrAs(base, -1, kind));
      // Element scale overflow/underflow on both views.
      expect("span-mul-max", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddr(base, Long.MAX_VALUE, kind));
      expect("span-mul-min", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddr(base, Long.MIN_VALUE, kind));
      expect("span-mul-max-as", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddrAs(base, Long.MAX_VALUE, kind));
      expect("span-mul-min-as", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddrAs(base, Long.MIN_VALUE, kind));
      // Partial vector past the end: 32-byte owner, width-16 vector at 17
      // needs bytes 17..33.
      expect("span-partial-ordinary", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddr(base.plus(17), 0, kind));
      expect("span-partial-as", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddrAs(base.plus(29), 0, kind));
      // Add overflow: token near MAX plus a scaled offset.
      Addr nearMax = base.plus(Long.MAX_VALUE);
      expect("span-add-overflow", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddr(nearMax, 1, kind));
      expect("span-add-overflow-as", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.readOffAddrAs(nearMax, 1, kind));
      // Write-side spans and overflow.
      expect("span-write-past-end", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.writeOffAddr(base, 2, v, kind));
      expect("span-write-past-end-as", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.writeOffAddrAs(base, 8, v, kind));
      expect("span-write-negative", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.writeOffAddr(base, -1, v, kind));
      expect("span-write-negative-as", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.writeOffAddrAs(base, -1, v, kind));
      expect("span-write-mulmax", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.writeOffAddr(base, Long.MAX_VALUE, v, kind));
      expect("span-write-addmax", IndexOutOfBoundsException.class,
          () -> VecOffAddrOps.writeOffAddr(nearMax, 1, v, kind));
      check("span-width-i32x4", bytes == 16);
    }
  }

  /** Refused writes leave memory unchanged (bytewise). */
  private static void refusedWritesUnchanged() {
    VecCarrier.Kind kind = VecCarrier.Kind.I8x16;
    VecCarrier v = VecCarrier.broadcast(kind, 0x33);
    try (NativeSegment seg = new NativeSegment(32)) {
      seg.fill(0, 32, (byte) 0x5a);
      Addr base = seg.addr(0);
      try {
        VecOffAddrOps.writeOffAddr(base, 2, v, kind);
      } catch (IndexOutOfBoundsException expected) {
        // counted by the bytewise check below
      }
      try {
        VecOffAddrOps.writeOffAddrAs(base, 17, v, kind);
      } catch (IndexOutOfBoundsException expected) {
        // counted by the bytewise check below
      }
      boolean clean = true;
      for (long i = 0; i < 32; i++) {
        clean &= seg.getByte(i) == (byte) 0x5a;
      }
      check("refused-writes-unchanged", clean);
    }
  }

  /** Negative indices stay legal exactly when the full span is in-span. */
  private static void negativeInSpan() {
    VecCarrier.Kind kind = VecCarrier.Kind.W32x4;
    VecCarrier v = VecCarrier.of(kind, new long[] {10, 20, 30, 40});
    try (NativeSegment seg = new NativeSegment(32)) {
      seg.fill(0, 32, (byte) 0);
      VecOffAddrOps.writeOffAddr(seg.addr(0), 0, v, kind);
      // Token 16 + ordinary index -1 -> bytes 0..16.
      checkCarrier("negative-ordinary",
          VecOffAddrOps.readOffAddr(seg.addr(16), -1, kind), kind, v.lanes());
      // Token 16 + As index -4 -> bytes 0..16.
      checkCarrier("negative-as",
          VecOffAddrOps.readOffAddrAs(seg.addr(16), -4, kind), kind, v.lanes());
      VecOffAddrOps.writeOffAddr(seg.addr(32), -1, v, kind);
      check("negative-write",
          VecOffAddrOps.readOffAddr(seg.addr(0), 1, kind).equals(v));
    }
  }

  private static void profilesClosedReadonly() {
    VecCarrier.Kind kind = VecCarrier.Kind.I64x2;
    VecCarrier v = VecCarrier.broadcast(kind, 5);
    // Pure and static bases refuse on every helper path.
    expectMsg("pure-index", IllegalStateException.class, "wrong-profile",
        () -> VecOffAddrOps.indexOffAddr(Addr.pure(0), 0, kind));
    expectMsg("pure-read", IllegalStateException.class, "wrong-profile",
        () -> VecOffAddrOps.readOffAddr(Addr.pure(7), 0, kind));
    expectMsg("pure-indexAs", IllegalStateException.class, "wrong-profile",
        () -> VecOffAddrOps.indexOffAddrAs(Addr.pure(0), 0, kind));
    expectMsg("pure-readAs", IllegalStateException.class, "wrong-profile",
        () -> VecOffAddrOps.readOffAddrAs(Addr.pure(7), 0, kind));
    expectMsg("pure-write", IllegalStateException.class, "wrong-profile",
        () -> VecOffAddrOps.writeOffAddr(Addr.pure(7), 0, v, kind));
    expectMsg("pure-writeAs", IllegalStateException.class, "wrong-profile",
        () -> VecOffAddrOps.writeOffAddrAs(Addr.pure(7), 0, v, kind));
    expectMsg("nulladdr-read", IllegalStateException.class, "wrong-profile",
        () -> VecOffAddrOps.readOffAddr(Addr.nullAddr(), 0, kind));
    Addr st = Addr.staticBytes(new byte[32]);
    expectMsg("static-index", IllegalStateException.class, "static Addr",
        () -> VecOffAddrOps.indexOffAddr(st, 0, kind));
    expectMsg("static-read", IllegalStateException.class, "static Addr",
        () -> VecOffAddrOps.readOffAddr(st, 0, kind));
    expectMsg("static-readAs", IllegalStateException.class, "static Addr",
        () -> VecOffAddrOps.readOffAddrAs(st, 0, kind));
    expectMsg("static-write", IllegalStateException.class, "static Addr",
        () -> VecOffAddrOps.writeOffAddr(st, 0, v, kind));
    expectMsg("static-writeAs", IllegalStateException.class, "static Addr",
        () -> VecOffAddrOps.writeOffAddrAs(st, 0, v, kind));
    // Closed base refuses on every helper path.
    NativeSegment cs = new NativeSegment(32);
    Addr closed = cs.addr(0);
    cs.close();
    expectMsg("closed-index", IllegalStateException.class, "closed or missing",
        () -> VecOffAddrOps.indexOffAddr(closed, 0, kind));
    expectMsg("closed-read", IllegalStateException.class, "closed or missing",
        () -> VecOffAddrOps.readOffAddr(closed, 0, kind));
    expectMsg("closed-readAs", IllegalStateException.class, "closed or missing",
        () -> VecOffAddrOps.readOffAddrAs(closed, 0, kind));
    expectMsg("closed-write", IllegalStateException.class, "closed or missing",
        () -> VecOffAddrOps.writeOffAddr(closed, 0, v, kind));
    expectMsg("closed-writeAs", IllegalStateException.class, "closed or missing",
        () -> VecOffAddrOps.writeOffAddrAs(closed, 0, v, kind));
    // Read-only native owner: reads succeed, writes refuse before mutation.
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[32]);
    Addr ra = ro.addr(0);
    checkCarrier("readonly-read",
        VecOffAddrOps.readOffAddr(ra, 0, kind), kind, new long[] {0, 0});
    checkCarrier("readonly-readAs",
        VecOffAddrOps.readOffAddrAs(ra, 0, kind), kind, new long[] {0, 0});
    expectMsg("readonly-write", IllegalStateException.class, "read-only",
        () -> VecOffAddrOps.writeOffAddr(ra, 0, v, kind));
    expectMsg("readonly-writeAs", IllegalStateException.class, "read-only",
        () -> VecOffAddrOps.writeOffAddrAs(ra, 0, v, kind));
    checkCarrier("readonly-bytes-intact",
        VecOffAddrOps.readOffAddr(ra, 1, kind), kind, new long[] {0, 0});
  }

  /** A write intersecting a lifted cell refuses; disjoint writes succeed. */
  private static void liftedIntersect() {
    VecCarrier.Kind kind = VecCarrier.Kind.I8x16;
    VecCarrier update = VecCarrier.broadcast(kind, 0xa5);
    try (NativeSegment seg = new NativeSegment(64)) {
      byte[] base = new byte[64];
      for (int i = 0; i < 64; i++) {
        base[i] = (byte) i;
      }
      putBytes(seg, 0, base);
      Addr a = seg.addr(0);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        seg.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(8L, new NativeSegment.StablePtrCell(carrier))));
        expectMsg("lifted-intersect-ordinary", IllegalStateException.class, "lifted",
            () -> VecOffAddrOps.writeOffAddr(a, 0, update, kind));
        expectMsg("lifted-intersect-as", IllegalStateException.class, "lifted",
            () -> VecOffAddrOps.writeOffAddrAs(a, 8, update, kind));
        check("lifted-bytes-intact", Arrays.equals(getBytes(seg, 0, 64), base));
        VecOffAddrOps.writeOffAddr(a, 2, update, kind);
        check("lifted-disjoint-ok",
            Arrays.equals(getBytes(seg, 32, 16), encode(kind, update.lanes())));
        check("lifted-cell-bytes-intact",
            Arrays.equals(getBytes(seg, 8, 8), Arrays.copyOfRange(base, 8, 16)));
      } finally {
        seg.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  /** Kind/carrier validation happens before any byte changes. */
  private static void kindMismatchBeforeMutation() {
    VecCarrier.Kind kind = VecCarrier.Kind.I32x4;
    VecCarrier value = VecCarrier.of(kind, new long[] {1, 2, 3, 4});
    try (NativeSegment seg = new NativeSegment(64)) {
      byte[] before = new byte[64];
      for (int i = 0; i < before.length; i++) {
        before[i] = (byte) (i * 41 + 7);
      }
      putBytes(seg, 0, before);
      Addr base = seg.addr(0);
      expect("mismatch-before-mutation", IllegalArgumentException.class,
          () -> VecOffAddrOps.writeOffAddr(base, 0, value, VecCarrier.Kind.W32x4));
      expect("mismatch-as-before-mutation", IllegalArgumentException.class,
          () -> VecOffAddrOps.writeOffAddrAs(base, 0, value, VecCarrier.Kind.W32x4));
      expect("null-carrier-before-mutation", IllegalArgumentException.class,
          () -> VecOffAddrOps.writeOffAddr(base, 0, null, kind));
      expect("null-kind-before-mutation", IllegalArgumentException.class,
          () -> VecOffAddrOps.writeOffAddrAs(base, 0, value, null));
      check("kind-failures-before-mutation",
          Arrays.equals(getBytes(seg, 0, 64), before));
    }
  }

  private static void floatingSweep() {
    long[] f32 = {
      0x00000000L, 0x80000000L,
      0x7f800000L, 0xff800000L,
      0x7fc12345L, 0xffc54321L,
      0x7f812345L, 0xff812345L,
      0x7fc54321L, 0xffc12345L
    };
    long[] f64 = {
      0x0000000000000000L, 0x8000000000000000L,
      0x7ff0000000000000L, 0xfff0000000000000L,
      0x7ff8123456789abcL, 0xfff8fedcba987654L,
      0x7ff0123456789abcL, 0xfff0123456789abcL,
      0x7ff8fedcba987654L, 0xfff8123456789abcL
    };
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      if (!kind.isFloat) {
        continue;
      }
      long[] patterns = kind.elemBits == 32 ? f32 : f64;
      int rounds = (patterns.length + kind.lanes - 1) / kind.lanes;
      for (int round = 0; round < rounds; round++) {
        long[] raw = new long[kind.lanes];
        for (int lane = 0; lane < raw.length; lane++) {
          raw[lane] = patterns[(round * kind.lanes + lane) % patterns.length];
        }
        try (NativeSegment seg = new NativeSegment(width(kind))) {
          VecCarrier value = VecCarrier.of(kind, raw);
          VecOffAddrOps.writeOffAddr(seg.addr(0), 0, value, kind);
          byte[] expectedBytes = encode(kind, raw);
          check(kind + "-float-raw-bytes-" + round,
              Arrays.equals(getBytes(seg, 0, width(kind)), expectedBytes));
          checkCarrier(kind + "-float-raw-result-" + round,
              VecOffAddrOps.readOffAddr(seg.addr(0), 0, kind), kind,
              decode(kind, expectedBytes));
        }
        try (NativeSegment seg = new NativeSegment(width(kind) + kind.elemBits / 8)) {
          VecCarrier value = VecCarrier.of(kind, raw);
          VecOffAddrOps.writeOffAddrAs(seg.addr(0), 1, value, kind);
          byte[] expectedBytes = encode(kind, raw);
          check(kind + "-float-as-bytes-" + round,
              Arrays.equals(getBytes(seg, kind.elemBits / 8, width(kind)), expectedBytes));
          checkCarrier(kind + "-float-as-result-" + round,
              VecOffAddrOps.readOffAddrAs(seg.addr(0), 1, kind), kind,
              decode(kind, expectedBytes));
        }
      }
    }
  }

  /** Reads return fresh carriers; no mutable lane array escapes. */
  private static void freshCarrier() {
    VecCarrier.Kind kind = VecCarrier.Kind.I16x8;
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      VecCarrier first = VecOffAddrOps.readOffAddr(base, 0, kind);
      VecCarrier second = VecOffAddrOps.readOffAddr(base, 0, kind);
      check("fresh-not-aliased", first != second && first.equals(second));
      long[] lanes = first.lanes();
      Arrays.fill(lanes, 0x7f7f7f7fL);
      checkCarrier("fresh-memory-observed",
          VecOffAddrOps.readOffAddr(base, 0, kind), kind, new long[kind.lanes]);
    }
  }

  private static void run() throws Throwable {
    descriptorShape();
    helperNullRefusals();
    everyKind();
    scaleProbes();
    spansOverflow();
    refusedWritesUnchanged();
    negativeInSpan();
    profilesClosedReadonly();
    liftedIntersect();
    kindMismatchBeforeMutation();
    floatingSweep();
    freshCarrier();
    System.out.println("vecoffaddr-checks " + checks);
  }

  public static void main(String[] args) throws Throwable {
    run();
  }
}
