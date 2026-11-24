// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.reflect.Field;
import java.util.List;

/**
 * Wave 34AV gate: ForeignPtr C-finalizer lifecycle plus off-heap
 * {@code Addr#} {@code Double}/{@code Int64}/{@code Int32}/{@code Word8}
 * lane parity.
 *
 * <p>Finalizer half: exact C-finalizer invocation counts through the
 * {@link Weak} + libc {@code &free} seam (no user library needed), LIFO
 * newest-first registration order, idempotent explicit finalization with
 * prompt registry unlinking, use-after-free refusal after the close, and
 * the throwing-finalizer containment contract. Covers the {@link
 * MallocOps#invokeCFinalizer} no-alloc address conversion directly
 * (real {@code &free} call, plus the null/zero no-op legs).
 *
 * <p>Lane half: bit-exact {@code index/read/write*OffAddr#} values through
 * every 64-bit and 32-bit lane (instance, fused {@code plusAddr#}, static
 * 2-lane, byte-offset), aligned and unaligned, including NaN payloads,
 * signed zeros, infinities and subnormals for {@code Double}; sign
 * extension for {@code Int32}; unsigned rule for {@code Word8}. Refusal
 * parity: negative/overrun/overflowing indices, closed-segment
 * use-after-free, PURE tokens and STATIC carriers refuse exactly as
 * before. Heap {@link ByteArray} value parity both directions.
 *
 * <p>Size half: the touched hot lanes plus the finalizer converter stay
 * under 325B of bytecode each (measured straight from the class bytes),
 * keeping the C2-inlineable budget the single-capability fast paths were
 * written for.
 */
@SuppressWarnings("restricted")
public final class Wave34AVForeignPtrAndOffAddrDoubleCheck {
  private Wave34AVForeignPtrAndOffAddrDoubleCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void expectRefused(
      String label, ThrowingRunnable r, Class<? extends RuntimeException> kind) {
    try {
      r.run();
    } catch (RuntimeException e) {
      check(label, kind.isInstance(e), "wrong refusal: " + e);
      return;
    } catch (Exception e) {
      throw new AssertionError("FAIL " + label + ": checked exception " + e);
    }
    check(label, false, "no refusal");
  }

  /** {@code Code} attribute {@code code_length} of a named method+descriptor. */
  private static int codeLengthOf(Class<?> cls, String method, String descriptor) throws Exception {
    String res = "/" + cls.getName().replace('.', '/') + ".class";
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + cls);
      }
      bytes = in.readAllBytes();
    }
    java.io.DataInputStream d =
        new java.io.DataInputStream(new java.io.ByteArrayInputStream(bytes));
    if (d.readInt() != 0xCAFEBABE) {
      throw new IllegalStateException("bad class magic");
    }
    d.readUnsignedShort();
    d.readUnsignedShort();
    int cpCount = d.readUnsignedShort();
    String[] utf8 = new String[cpCount];
    int i = 1;
    while (i < cpCount) {
      int tag = d.readUnsignedByte();
      switch (tag) {
        case 1 -> {
          utf8[i] = d.readUTF();
          i++;
        }
        case 3, 4 -> {
          d.readInt();
          i++;
        }
        case 5, 6 -> {
          d.readLong();
          i += 2;
        }
        case 7, 8, 16, 19, 20 -> {
          d.readUnsignedShort();
          i++;
        }
        case 9, 10, 11, 12, 17, 18 -> {
          d.readInt();
          i++;
        }
        case 15 -> {
          d.readByte();
          d.readUnsignedShort();
          i++;
        }
        default -> throw new IllegalStateException("bad cp tag " + tag);
      }
    }
    d.readUnsignedShort();
    d.readUnsignedShort();
    d.readUnsignedShort();
    int ifaces = d.readUnsignedShort();
    d.skipBytes(ifaces * 2);
    int fields = d.readUnsignedShort();
    for (int f = 0; f < fields; f++) {
      d.skipBytes(6);
      int attrs = d.readUnsignedShort();
      for (int a = 0; a < attrs; a++) {
        d.skipBytes(2);
        int len = d.readInt();
        d.skipBytes(len);
      }
    }
    int methods = d.readUnsignedShort();
    for (int m = 0; m < methods; m++) {
      d.skipBytes(2);
      String name = utf8[d.readUnsignedShort()];
      String desc = utf8[d.readUnsignedShort()];
      int attrs = d.readUnsignedShort();
      for (int a = 0; a < attrs; a++) {
        String aname = utf8[d.readUnsignedShort()];
        int len = d.readInt();
        if (method.equals(name) && descriptor.equals(desc) && "Code".equals(aname)) {
          d.skipBytes(4); // max_stack + max_locals
          return d.readInt(); // code_length
        }
        d.skipBytes(len);
      }
    }
    throw new IllegalStateException("no method " + method + descriptor);
  }

  private static final Info BOX_INFO =
      Info.constructor("Wave34AV.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static long libcFreeAddr() throws Exception {
    Field fld = MallocOps.class.getDeclaredField("LIBC_FREE_ADDR");
    fld.setAccessible(true);
    return fld.getLong(null);
  }

  private static Addr libcMalloc(long bytes) {
    Object res = MallocOps.invokeForeign("malloc", "word64->addr", new Object[] {bytes});
    if (!(res instanceof Addr addr)) {
      throw new AssertionError("libc malloc answered " + res);
    }
    return addr;
  }

  private static void finalizerLifecycle() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Weak.resetForTest();
      int baseSize = Weak.registrySize();
      long lfa = libcFreeAddr();
      if (lfa == 0L) {
        check("w34av:finalizer-skipped", true, "no libc free address on this platform");
        return;
      }
      Addr freeFp = NativeSegment.borrowExternal(
          MemorySegment.ofAddress(lfa).reinterpret(Long.MAX_VALUE)).addr(0);
      Addr releaseFp = LibdwDisabled.poolReleaseAddress();
      Addr backtraceFp = LibdwDisabled.backtraceFreeAddress();

      // Direct invokeCFinalizer: real &free call frees exactly once.
      Addr dp = libcMalloc(8);
      MallocOps.invokeCFinalizer(freeFp, dp, 0L, Addr.nullAddr());
      check("w34av:direct-free",
          dp.owner instanceof NativeSegment dpSeg && dpSeg.isClosed(), "direct &free did not close");
      // Null and PURE-zero function pointers are silent no-ops.
      Addr dp2 = libcMalloc(8);
      MallocOps.invokeCFinalizer(null, dp2, 0L, Addr.nullAddr());
      MallocOps.invokeCFinalizer(Addr.nullAddr(), dp2, 0L, Addr.nullAddr());
      check("w34av:direct-noop",
          dp2.owner instanceof NativeSegment dp2Seg && !dp2Seg.isClosed(), "no-op leg freed");
      MallocOps.free(dp2);

      // Exact invocation count 1: mkNoFinalizer + one C finalizer + explicit
      // finalize (the foreignptr-finalize shape).
      Fiber f = fresh();
      check("w34av:mk", Weak.mkNoFinalizer(f, box("k1"), box("v1")) == Abi.RETURN, "mk");
      Weak w1 = (Weak) f.r[0];
      Addr p1 = libcMalloc(16);
      check("w34av:add1",
          Weak.addC(f, freeFp, p1, 0L, Addr.nullAddr(), w1) == Abi.RETURN && f.w[0] == 1L,
          "add1");
      check("w34av:count1", w1.cFinalizerCount() == 1, "count");
      check("w34av:fin1",
          Weak.finalizeExplicit(f, w1) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
          "fin1");
      check("w34av:ran1",
          p1.owner instanceof NativeSegment p1Seg && p1Seg.isClosed(),
          "C finalizer did not run exactly once");
      check("w34av:unlinked1", Weak.registrySize() == baseSize, "registry leak");
      // Idempotent explicit finalize: winner already claimed, loser no-op.
      check("w34av:idem",
          Weak.finalizeExplicit(f, w1) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY
              && Weak.registrySize() == baseSize,
          "second finalize not a clean no-op");

      // LIFO registration order (newest-first) with mixed finalizers, then
      // every real finalizer still runs and the registry drains.
      check("w34av:mk3", Weak.mkNoFinalizer(f, box("k3"), box("v3")) == Abi.RETURN, "mk3");
      Weak w3 = (Weak) f.r[0];
      Addr pA = libcMalloc(16);
      Addr pC = libcMalloc(16);
      Weak.addC(f, freeFp, pA, 0L, Addr.nullAddr(), w3);
      Weak.addC(f, releaseFp, Addr.nullAddr(), 0L, Addr.nullAddr(), w3);
      Weak.addC(f, backtraceFp, Addr.nullAddr(), 0L, Addr.nullAddr(), w3);
      Weak.addC(f, freeFp, pC, 0L, Addr.nullAddr(), w3);
      List<Weak.CFinalizer> peeked = Weak.peekCFinalizers(w3);
      check("w34av:lifo",
          peeked.size() == 4 && peeked.get(0).fp == freeFp && peeked.get(1).fp == backtraceFp
              && peeked.get(2).fp == releaseFp && peeked.get(3).fp == freeFp,
          "size=" + peeked.size());
      check("w34av:fin3", Weak.finalizeExplicit(f, w3) == Abi.RETURN, "fin3");
      check("w34av:ran3",
          pA.owner instanceof NativeSegment pASeg && pASeg.isClosed()
              && pC.owner instanceof NativeSegment pCSeg && pCSeg.isClosed(),
          "not every C finalizer ran");
      check("w34av:unlinked3", Weak.registrySize() == baseSize, "registry leak");

      // Throwing (closed-function) finalizer is contained; the older valid
      // finalizer on the same weak still runs through the toNativeAddress
      // refusal path (use-after-close inside the converter, never a crash).
      check("w34av:mkT", Weak.mkNoFinalizer(f, box("kT"), box("vT")) == Abi.RETURN, "mkT");
      Weak wT = (Weak) f.r[0];
      NativeSegment deadFn = new NativeSegment(16);
      Addr deadFp = deadFn.addr(0);
      deadFn.close();
      Addr pT = libcMalloc(16);
      Weak.addC(f, freeFp, pT, 0L, Addr.nullAddr(), wT);
      Weak.addC(f, deadFp, Addr.nullAddr(), 0L, Addr.nullAddr(), wT);
      check("w34av:finT", Weak.finalizeExplicit(f, wT) == Abi.RETURN, "thrower escaped");
      check("w34av:ranT",
          pT.owner instanceof NativeSegment pTSeg && pTSeg.isClosed(),
          "older finalizer dropped after thrower");
      check("w34av:unlinkedT", Weak.registrySize() == baseSize, "registry leak");

      // Use-after-free refusal: the freed segment refuses scalar access and
      // double-free stays a silent no-op (target-defined leniency).
      expectRefused("w34av:use-after-free", () -> p1.readInt64Off(0L), IllegalStateException.class);
      MallocOps.free(p1);
      check("w34av:double-free-noop", true, "returned");
    } finally {
      Weak.resetForTest();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  private static final long[] WORD_PAT = {
    0x0000000000000000L, 0xFFFFFFFFFFFFFFFFL, 0x0102030405060708L,
    0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000001L,
    0x7FF8000000000000L, 0x0000000000000001L, 0x8000000000000000L,
    0x3FF0000000000000L, 0xBFF0000000000000L, 0x0000000000000001L,
    0x7FEFFFFFFFFFFFFFL, 0x0010000000000000L, 0xDEADBEEFCAFEBABEL,
    0x8000000000000001L, 0x7FFFFFFFFFFFFFFFL, 0x00000000DEADBEEFL,
    0x123456789ABCDEF0L, 0x0F0F0F0F0F0F0F0FL, 0xF0F0F0F0F0F0F0F0L,
    0xAAAAAAAAAAAAAAAAL, 0x5555555555555555L, 0x0000000100000000L,
    0xFFFFFFFF00000000L, 0x00000000FFFFFFFFL, 0x400921FB54442D18L,
    0xC00921FB54442D18L, 0x3FF5555555555555L, 0xBFF5555555555555L,
    0x7FF4000000000000L, 0xFFF4000000000000L,
  };

  private static void offAddrDoubleAndInt() {
    NativeSegment seg = new NativeSegment(256);
    Addr a = seg.addr(0);
    for (int i = 0; i < 32; i++) {
      a.writeInt64Off(i, WORD_PAT[i]);
    }
    // Instance element lanes (the Double# bit-carrier shape).
    for (int i = 0; i < 32; i++) {
      long got = a.readInt64Off(i);
      check("w34av:elem64[" + i + "]", got == WORD_PAT[i],
          "got=" + Long.toHexString(got));
    }
    // Fused plusAddr# lanes at delta 0, 16 and a nonzero token base.
    Addr pb = seg.addr(16);
    for (int i = 0; i < 30; i++) {
      long want = WORD_PAT[i + 2];
      check("w34av:plus64[" + i + "]", pb.readInt64OffPlus(-16L, i + 2) == want, "plus");
      check("w34av:plusAt64[" + i + "]",
          pb.readInt64OffAtPlus(-16L, (i + 2) * 8L) == want, "plusAt");
    }
    // Static 2-lane and byte-offset lanes over the same owner.
    Object owner = a.owner;
    long token = a.token;
    for (int i = 0; i < 32; i++) {
      long want = WORD_PAT[i];
      check("w34av:static64[" + i + "]", Addr.readInt64Off(owner, token, i) == want, "static");
      check("w34av:staticAt64[" + i + "]",
          Addr.readInt64OffAt(owner, token, i * 8L) == want, "staticAt");
      check("w34av:at64[" + i + "]", a.readInt64OffAt(i * 8L) == want, "at");
    }
    // Write lanes round-trip: each write lane, read back via the baseline.
    NativeSegment wseg = new NativeSegment(256);
    Addr w = wseg.addr(0);
    Object wowner = w.owner;
    for (int i = 0; i < 32; i++) {
      w.writeInt64OffPlus(0L, i, WORD_PAT[i]);
      check("w34av:wplus64[" + i + "]", w.readInt64Off(i) == WORD_PAT[i], "wplus");
    }
    for (int i = 0; i < 32; i++) {
      w.writeInt64OffAtPlus(0L, i * 8L, ~WORD_PAT[i]);
      check("w34av:wplusAt64[" + i + "]", w.readInt64Off(i) == ~WORD_PAT[i], "wplusAt");
    }
    for (int i = 0; i < 32; i++) {
      w.writeInt64OffAt(i * 8L, WORD_PAT[i]);
      check("w34av:wat64[" + i + "]", w.readInt64Off(i) == WORD_PAT[i], "wat");
    }
    for (int i = 0; i < 32; i++) {
      Addr.writeInt64Off(wowner, 0L, i, ~WORD_PAT[i]);
      check("w34av:wstatic64[" + i + "]", w.readInt64Off(i) == ~WORD_PAT[i], "wstatic");
    }
    for (int i = 0; i < 32; i++) {
      Addr.writeInt64OffAt(wowner, 0L, i * 8L, WORD_PAT[i]);
      check("w34av:wstaticAt64[" + i + "]", w.readInt64Off(i) == WORD_PAT[i], "wstaticAt");
    }
    // Unaligned token: Double words at odd addresses stay bit-exact.
    NativeSegment useg = new NativeSegment(259);
    Addr u = useg.addr(1);
    for (int i = 0; i < 32; i++) {
      u.writeInt64OffAt(i * 8L, WORD_PAT[i]);
    }
    for (int i = 0; i < 32; i++) {
      check("w34av:unal64[" + i + "]", u.readInt64OffAt(i * 8L) == WORD_PAT[i], "unaligned");
      check("w34av:unalPlus64[" + i + "]",
          useg.addr(0).readInt64OffAtPlus(1L, i * 8L) == WORD_PAT[i], "unaligned-plus");
    }
    // Double view: NaN payloads, signed zeros and infinities survive the
    // bit-carrier round trip.
    for (int i = 0; i < 32; i++) {
      double d = Double.longBitsToDouble(WORD_PAT[i]);
      double back = Double.longBitsToDouble(a.readInt64Off(i));
      boolean same = (Double.isNaN(d) && Double.isNaN(back)
          && Double.doubleToRawLongBits(back) == WORD_PAT[i])
          || (!Double.isNaN(d) && Double.doubleToRawLongBits(back) == WORD_PAT[i]);
      check("w34av:double[" + i + "]", same, "d=" + d + " back=" + back);
    }
  }

  private static final long[] WORD32_PAT = {
    0x00000000L, 0x00000001L, 0xFFFFFFFFL, 0x7FFFFFFFL,
    0x80000000L, 0xDEADBEEFL, 0xCAFEBABEL, 0x01020304L,
  };

  private static void int32AndWord8() {
    NativeSegment seg = new NativeSegment(64);
    Addr a = seg.addr(0);
    Object owner = a.owner;
    // 32-bit lanes: instance, fused plus, static, byte-offset.
    for (int i = 0; i < 8; i++) {
      a.writeInt32OffAt(i * 4L, WORD32_PAT[i]);
    }
    for (int i = 0; i < 8; i++) {
      long want = (int) WORD32_PAT[i]; // sign-extended
      check("w34av:i32at[" + i + "]", a.readInt32OffAt(i * 4L) == want, "at");
      check("w34av:i32plusAt[" + i + "]",
          seg.addr(0).readInt32OffAtPlus(0L, i * 4L) == want, "plusAt");
      check("w34av:i32static[" + i + "]",
          Addr.readInt32Off(owner, 0L, i * 4L) == want, "static");
      check("w34av:i32staticAt[" + i + "]",
          Addr.readInt32OffAt(owner, 0L, i * 4L) == want, "staticAt");
    }
    for (int i = 0; i < 8; i++) {
      long v = ~WORD32_PAT[i] & 0xFFFFFFFFL;
      a.writeInt32OffAtPlus(0L, i * 4L, v);
      check("w34av:wi32plusAt[" + i + "]",
          a.readInt32OffAt(i * 4L) == (int) v, "wplusAt");
    }
    for (int i = 0; i < 8; i++) {
      long v = WORD32_PAT[(i + 3) & 7];
      Addr.writeInt32Off(owner, 0L, i * 4L, v);
      check("w34av:wi32static[" + i + "]",
          a.readInt32OffAt(i * 4L) == (int) v, "wstatic");
    }
    for (int i = 0; i < 8; i++) {
      long v = ~WORD32_PAT[(i + 5) & 7] & 0xFFFFFFFFL;
      Addr.writeInt32OffAt(owner, 0L, i * 4L, v);
      check("w34av:wi32staticAt[" + i + "]",
          a.readInt32OffAt(i * 4L) == (int) v, "wstaticAt");
    }
    // Word8: signed byte lane plus the unsigned 2-lane form.
    byte[] w8 = {(byte) 0x00, (byte) 0x01, (byte) 0x7F, (byte) 0x80, (byte) 0xFF};
    long[] w8u = {0L, 1L, 127L, 128L, 255L};
    for (int i = 0; i < 5; i++) {
      a.writeInt8Off(i, w8[i]);
    }
    for (int i = 0; i < 5; i++) {
      check("w34av:w8s[" + i + "]", a.readInt8Off(i) == w8[i], "signed");
      check("w34av:w8u[" + i + "]", Addr.readWord8Off(owner, 0L, i) == w8u[i], "unsigned");
    }
  }

  private static void refusals() {
    NativeSegment seg = new NativeSegment(64);
    Addr a = seg.addr(0);
    Object owner = a.owner;
    // Negative and overrunning indices refuse via the span check.
    expectRefused("w34av:neg-elem", () -> a.readInt64Off(-1L), IndexOutOfBoundsException.class);
    expectRefused("w34av:overrun-elem", () -> a.readInt64Off(8L), IndexOutOfBoundsException.class);
    expectRefused("w34av:overrun-at",
        () -> a.readInt64OffAt(60L), IndexOutOfBoundsException.class);
    expectRefused("w34av:neg-at", () -> a.readInt64OffAt(-8L), IndexOutOfBoundsException.class);
    expectRefused("w34av:overflow-elem",
        () -> a.readInt64Off(Long.MAX_VALUE), IndexOutOfBoundsException.class);
    expectRefused("w34av:plus-overflow",
        () -> seg.addr(8).readInt64OffAtPlus(Long.MAX_VALUE, 0L), IndexOutOfBoundsException.class);
    expectRefused("w34av:static-neg",
        () -> Addr.readInt64Off(owner, 0L, -1L), IndexOutOfBoundsException.class);
    expectRefused("w34av:wstatic-overrun",
        () -> Addr.writeInt64OffAt(owner, 0L, 64L, 1L), IndexOutOfBoundsException.class);
    expectRefused("w34av:wplus-neg",
        () -> a.writeInt64OffPlus(0L, -1L, 1L), IndexOutOfBoundsException.class);
    expectRefused("w34av:i32-overrun",
        () -> a.readInt32OffAt(64L), IndexOutOfBoundsException.class);
    // Closed-segment use-after-free refuses on every touched lane.
    seg.close();
    expectRefused("w34av:closed-elem", () -> a.readInt64Off(0L), IllegalStateException.class);
    expectRefused("w34av:closed-plus", () -> a.readInt64OffPlus(0L, 0L), IllegalStateException.class);
    expectRefused("w34av:closed-at", () -> a.readInt64OffAt(0L), IllegalStateException.class);
    expectRefused("w34av:closed-plusAt",
        () -> a.readInt64OffAtPlus(0L, 0L), IllegalStateException.class);
    expectRefused("w34av:closed-static",
        () -> Addr.readInt64Off(owner, 0L, 0L), IllegalStateException.class);
    expectRefused("w34av:closed-welem",
        () -> a.writeInt64Off(0L, 1L), IllegalStateException.class);
    expectRefused("w34av:closed-wplus",
        () -> a.writeInt64OffPlus(0L, 0L, 1L), IllegalStateException.class);
    expectRefused("w34av:closed-wstatic",
        () -> Addr.writeInt64Off(owner, 0L, 0L, 1L), IllegalStateException.class);
    // PURE tokens and STATIC carriers refuse the native 64-bit lanes.
    Addr pure = Addr.pure(8L);
    expectRefused("w34av:pure-elem", () -> pure.readInt64Off(0L), IllegalStateException.class);
    expectRefused("w34av:pure-plus", () -> pure.readInt64OffPlus(0L, 0L), IllegalStateException.class);
    expectRefused("w34av:pure-static",
        () -> Addr.readInt64Off(null, 8L, 0L), IllegalStateException.class);
    byte[] lit = new byte[] {1, 2, 3, 4, 5, 6, 7, 8};
    Addr staticA = Addr.box(lit, 0L);
    expectRefused("w34av:static64",
        () -> staticA.readInt64Off(0L), IllegalStateException.class);
    expectRefused("w34av:static64w",
        () -> staticA.writeInt64OffAt(0L, 1L), IllegalStateException.class);
  }

  private static void byteArrayParity() {
    ByteArray ba = new ByteArray(256, false);
    NativeSegment seg = new NativeSegment(256);
    Addr a = seg.addr(0);
    for (int i = 0; i < 32; i++) {
      double d = Double.longBitsToDouble(WORD_PAT[i]);
      ba.writeDouble(i * 8, d);
      a.writeInt64OffAt(i * 8L, WORD_PAT[i]);
    }
    for (int i = 0; i < 32; i++) {
      long fromBa = Double.doubleToRawLongBits(ba.readDouble(i * 8));
      long fromAddr = a.readInt64OffAt(i * 8L);
      check("w34av:parity[" + i + "]",
          fromBa == WORD_PAT[i] && fromAddr == WORD_PAT[i],
          "ba=" + Long.toHexString(fromBa) + " addr=" + Long.toHexString(fromAddr));
    }
    // Reverse direction: Addr-written bytes read back through ByteArray.
    for (int i = 0; i < 32; i++) {
      a.writeInt64Off(i, ~WORD_PAT[i]);
      ByteArray ba2 = new ByteArray(256, false);
      for (int b = 0; b < 256; b++) {
        ba2.writeInt8(b, (byte) (a.readInt8Off(b) & 0xFF));
      }
      check("w34av:parity-rev[" + i + "]",
          Double.doubleToRawLongBits(ba2.readDouble(i * 8)) == ~WORD_PAT[i], "reverse");
    }
  }

  private static void codeSizes() throws Exception {
    String[][] lanes = {
      {"readInt64OffPlus", "(JJ)J"},
      {"writeInt64OffPlus", "(JJJ)V"},
      {"readInt64OffAtPlus", "(JJ)J"},
      {"writeInt64OffAtPlus", "(JJJ)V"},
      {"writeInt64OffAt", "(JJ)V"},
      {"writeInt32OffAt", "(JJ)V"},
      {"readInt32OffAtPlus", "(JJ)J"},
      {"writeInt32OffAtPlus", "(JJJ)V"},
      {"writeInt64Off", "(Ljava/lang/Object;JJJ)V"},
      {"writeInt64OffAt", "(Ljava/lang/Object;JJJ)V"},
      {"writeInt32Off", "(Ljava/lang/Object;JJJ)V"},
    };
    for (String[] lane : lanes) {
      int len = codeLengthOf(Addr.class, lane[0], lane[1]);
      check("w34av:size-addr-" + lane[0], len < 325, "code_length=" + len);
    }
    int conv = codeLengthOf(
        MallocOps.class, "toNativeAddress", "(Ljava/lang/Object;)Ljava/lang/foreign/MemorySegment;");
    check("w34av:size-conv", conv < 325, "code_length=" + conv);
    int fin = codeLengthOf(MallocOps.class, "invokeCFinalizer",
        "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)V");
    check("w34av:size-fin", fin < 325, "code_length=" + fin);
    int h1 = codeLengthOf(MallocOps.class, "cfinalizerHandle1",
        "(Ljava/lang/foreign/MemorySegment;J)Ljava/lang/invoke/MethodHandle;");
    check("w34av:size-h1", h1 < 325, "code_length=" + h1);
    int h2 = codeLengthOf(MallocOps.class, "cfinalizerHandle2",
        "(Ljava/lang/foreign/MemorySegment;J)Ljava/lang/invoke/MethodHandle;");
    check("w34av:size-h2", h2 < 325, "code_length=" + h2);
    int lf = codeLengthOf(MallocOps.class, "cfinalizerLibcFree",
        "(Ljava/lang/foreign/MemorySegment;Lghcjvm/rts/Addr;)Z");
    check("w34av:size-libcfree", lf < 325, "code_length=" + lf);
  }

  public static int run() throws Exception {
    finalizerLifecycle();
    offAddrDoubleAndInt();
    int32AndWord8();
    refusals();
    byteArrayParity();
    codeSizes();
    System.out.println("wave34av-checks " + passed);
    return 0;
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.exit(1);
    }
  }
}
