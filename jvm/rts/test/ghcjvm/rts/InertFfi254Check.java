// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.IdentityHashMap;

/**
 * Goal0037 auth254 triad: inert Addr# words (pure ByteArray loads, sentinel
 * owner, PURE profile, arbitrary token bits) must never be promoted to a
 * native address by {@link MallocOps} FFI ingress.
 *
 * <p>Regression: an inert copy of a live registered wrapper stub's raw
 * address invoked the real callback through {@code <dynamic>} (and a raw
 * {@code freeHaskellFunctionPtr} downcall freed the real registration) by
 * bit coincidence; 2-lane zero reboxing ({@code box(owner, 0)}) must keep
 * the inert sentinel exactly as {@code plus(-token)} does, so restoring
 * the bits by {@code plus} never re-mints a pure address. Positive: pure null, pure raw tokens, native and
 * static carriers keep their established conversions, and the real stub
 * still invokes and frees legitimately. Negative: both
 * {@code toNativeAddress} overloads, raw-word/plan lanes, memchr/memcpy
 * spans, C-finalizer invocation, CString reads, wrapper classification
 * and Weak finalizer attach all refuse inert words deterministically,
 * without any native call, leaving live targets untouched.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.InertFfi254Check}.
 */
public final class InertFfi254Check {
  private InertFfi254Check() {}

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

  /** An inert word carrying {@code bits} verbatim, loaded from a pure carrier. */
  private static Addr inertOfBits(long bits) {
    ByteArray carrier = new ByteArray(8);
    carrier.writeInt64(0, bits);
    return ByteArrayPointerOps.readAddrArray(carrier, 0);
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(65536L, 1024, true);
    check("fiber-reserve", f.reserve(4, 2));
    return f;
  }

  private static Addr wrapper42() {
    Info answerInfo =
        Info.constructor("ghcjvm-rts:InertFfi254Check.answer", 0, new byte[0], new String[0]);
    Object carrier = StablePtrOps.make(new Con.W1(answerInfo, 42L));
    return MallocOps.createAdjustor(
        carrier, null, Addr.staticBytes("l\0".getBytes(StandardCharsets.UTF_8)));
  }

  private static void regression() {
    Addr stub = wrapper42();
    try {
      long stubBits = MallocOps.toNativeAddress(stub).address();
      check("regression-stub-bits-nonzero", stubBits != 0L);
      Addr inert = inertOfBits(stubBits);
      check("regression-inert-shape",
          inert.isInertWord() && inert.profile() == Addr.Profile.PURE
              && inert.owner != null && inert.token == stubBits);
      Addr reboxed = Addr.box(inert.owner, inert.token);
      check("regression-rebox-stays-inert", reboxed.isInertWord() && reboxed.token == stubBits);
      // Bit coincidence with the live registration must invoke nothing.
      expectMsg("regression-dynamic-inert-refused", IllegalStateException.class, "inert",
          () -> MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {reboxed}));
      expectMsg("regression-freefn-inert-refused", IllegalStateException.class, "inert",
          () -> MallocOps.invokeForeign("freeHaskellFunctionPtr", "addr->void",
              new Object[] {inert}));
      expectMsg("regression-free-inert-refused", IllegalStateException.class, "inert",
          () -> MallocOps.freeHaskellFunPtr(reboxed));
      Fiber f = fiber();
      int rc = MallocOps.requestAdjustor(f, reboxed, "int->int", new Object[] {42L});
      check("regression-requestadjustor-inert-fault",
          rc == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains("inert"));
      // Zero reboxing: the shape/eq checks run first, so pre-fix this
      // fails here (ownerless null) before any conversion or invocation.
      long zeroLane = Addr.plusAddr(inert.owner, inert.token, -stubBits);
      Addr boxedZero = Addr.box(inert.owner, zeroLane);
      check("regression-zero-rebox-shape",
          zeroLane == 0L && boxedZero.isInertWord() && boxedZero.token == 0L
              && boxedZero.owner == inert.owner);
      check("regression-zero-rebox-eq-plus",
          boxedZero.eq(inert.plus(-stubBits))
              && Addr.eqAddr(boxedZero.owner, boxedZero.token, inert.owner, inert.plus(-stubBits).token)
              && !boxedZero.eq(Addr.nullAddr())
              && !Addr.eqAddr(boxedZero.owner, 0L, null, 0L));
      Addr restored = boxedZero.plus(stubBits);
      Addr laneRestored = Addr.box(inert.owner,
          Addr.plusAddr(inert.owner, zeroLane, stubBits));
      Addr carrierRestored = (Addr) Addr.plusCarrier(boxedZero, stubBits);
      check("regression-zero-rebox-restored-shape",
          restored.isInertWord() && restored.token == stubBits && restored.eq(inert)
              && laneRestored.eq(inert) && carrierRestored.eq(inert)
              && restored.eq(inert.plus(-stubBits).plus(stubBits)));
      ByteArray wordOut = new ByteArray(8);
      ByteArrayPointerOps.writeAddrArray(wordOut, 0, restored);
      check("regression-zero-restored-bits", wordOut.readInt64(0) == stubBits);
      expectMsg("regression-zero-boxed-tonative-refused", IllegalStateException.class, "inert",
          () -> MallocOps.toNativeAddress(boxedZero));
      expectMsg("regression-zero-restored-tonative-refused", IllegalStateException.class, "inert",
          () -> MallocOps.toNativeAddress(restored));
      expectMsg("regression-zero-restored-dynamic-refused", IllegalStateException.class, "inert",
          () -> MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {restored}));
      // The real registration survived every inert attempt above.
      Object res = MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {stub});
      check("regression-stub-still-live",
          res instanceof Number n && n.longValue() == 42L);
    } finally {
      try {
        MallocOps.freeHaskellFunPtr(stub);
      } catch (RuntimeException ignored) {
      }
    }
    expectMsg("regression-double-free-refused", IllegalStateException.class, "REFUSED",
        () -> MallocOps.freeHaskellFunPtr(stub));
  }

  private static Addr cStringCell(String text) {
    Addr cell = MallocOps.malloc(text.length() + 1L);
    for (int i = 0; i < text.length(); i++) {
      cell.writeInt8Off(i, (byte) text.charAt(i));
    }
    cell.writeInt8Off(text.length(), (byte) 0);
    return cell;
  }

  private static void positive() {
    // Canonical raw zero load stays the ordinary null (inertWord(0));
    // only reboxing an existing inert lane preserves the sentinel.
    Addr rawZero = inertOfBits(0L);
    check("positive-raw-zero-load-null",
        rawZero == Addr.nullAddr() && !rawZero.isInertWord() && rawZero.owner == null
            && rawZero.token == 0L && rawZero.eq(Addr.nullAddr()));
    check("positive-ordinary-zero-box-null",
        Addr.box(null, 0L) == Addr.nullAddr() && Addr.pure(0L) == Addr.nullAddr());
    Addr plainInert = inertOfBits(0x1122334455667788L);
    Addr plainRestored = Addr.box(plainInert.owner,
        Addr.plusAddr(plainInert.owner, plainInert.token, -plainInert.token)).plus(plainInert.token);
    check("positive-noncolliding-zero-rebox-restores",
        plainRestored.isInertWord() && plainRestored.token == 0x1122334455667788L
            && plainRestored.eq(plainInert));
    check("positive-java-null-segment",
        MallocOps.toNativeAddress(null).equals(java.lang.foreign.MemorySegment.NULL));
    check("positive-pure-null-segment",
        MallocOps.toNativeAddress(Addr.nullAddr()).address() == 0L);
    Addr cell = cStringCell("hello");
    try {
      long bits = MallocOps.toNativeAddress(cell).address();
      check("positive-native-conversion", bits != 0L
          && MallocOps.toNativeAddress(cell).address() == bits);
      check("positive-pure-token-conversion",
          MallocOps.toNativeAddress(Addr.pure(bits)).address() == bits);
      Addr stat = Addr.staticBytes("hi\0".getBytes(StandardCharsets.UTF_8));
      check("positive-static-conversion",
          MallocOps.toNativeAddress(stat).get(java.lang.foreign.ValueLayout.JAVA_BYTE, 0L)
              == (byte) 'h');
      Object plan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
      check("positive-strlen-native",
          ((Number) MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64",
              new Object[] {cell})).longValue() == 5L);
      check("positive-strlen-pure",
          ((Number) MallocOps.invokeForeignPlan(plan, "strlen", "addr->word64",
              new Object[] {Addr.pure(bits)})).longValue() == 5L);
      check("positive-memchr-pure",
          MallocOps.memchrOffset(Addr.pure(bits), 0L, 'l', 5L) == 2L);
      check("positive-critical-pure",
          MallocOps.criticalNativeArg(Addr.pure(bits), 5L).address() == bits
              && MallocOps.criticalNativeArg(Addr.nullAddr(), 0L).address() == 0L);
      MallocOps.invokeCFinalizer(Addr.nullAddr(), Addr.nullAddr(), 0L, Addr.nullAddr());
      check("positive-cfinalizer-null-noop", true);
    } finally {
      MallocOps.free(cell);
    }
    Addr grow = MallocOps.malloc(8);
    grow.writeInt8Off(0, (byte) 0x41);
    Addr grown = MallocOps.realloc(grow, 16L);
    check("positive-realloc-legit", grown.readInt8Off(0) == 0x41);
    MallocOps.free(grown);
    MallocOps.free(Addr.nullAddr());
    check("positive-free-nullline", MallocOps.realloc(Addr.nullAddr(), 0L).eq(Addr.nullAddr()));
  }

  private static void negative() throws Exception {
    Addr cell = cStringCell("hello");
    Addr dst = cStringCell("ZZZZZ");
    try {
      long bits = MallocOps.toNativeAddress(cell).address();
      Addr inert = inertOfBits(bits);
      expectMsg("negative-tonative1-inert", IllegalStateException.class, "inert",
          () -> MallocOps.toNativeAddress(inert));
      Method three = MallocOps.class.getDeclaredMethod("toNativeAddress", Object.class,
          java.util.List.class, IdentityHashMap.class);
      three.setAccessible(true);
      boolean refused3 = false;
      try {
        three.invoke(null, inert, new ArrayList<>(), new IdentityHashMap<>());
      } catch (InvocationTargetException e) {
        refused3 = e.getCause() instanceof IllegalStateException
            && e.getCause().getMessage().contains("inert");
      }
      check("negative-tonative3-inert", refused3);
      Addr inertZero = inert.plus(-bits);
      check("negative-inert-zero-shape", inertZero.isInertWord() && inertZero.token == 0L);
      expectMsg("negative-tonative-zero-inert", IllegalStateException.class, "inert",
          () -> MallocOps.toNativeAddress(inertZero));
      // Zero via the 2-lane (same shape check first, so a regression
      // fails here and never reaches conversion/memchr below).
      Addr boxedZero = Addr.box(inert.owner, Addr.plusAddr(inert.owner, inert.token, -inert.token));
      Addr restored = boxedZero.plus(inert.token);
      check("negative-zero-rebox-restored-inert",
          boxedZero.isInertWord() && boxedZero.token == 0L && boxedZero.eq(inertZero)
              && restored.isInertWord() && restored.token == inert.token && restored.eq(inert));
      expectMsg("negative-zero-rebox-tonative-refused", IllegalStateException.class, "inert",
          () -> MallocOps.toNativeAddress(restored));
      expectMsg("negative-zero-rebox-memchr-refused", IllegalStateException.class, "inert",
          () -> MallocOps.memchrOffset(restored, 0L, 'l', 5L));
      expectMsg("negative-free-inert", IllegalStateException.class, "inert",
          () -> MallocOps.free(inert));
      expectMsg("negative-realloc-inert", IllegalStateException.class, "inert",
          () -> MallocOps.realloc(inert, 8L));
      expectMsg("negative-strlen-inert", IllegalStateException.class, "inert",
          () -> MallocOps.invokeForeign("strlen", "addr->word64", new Object[] {inert}));
      Object strlenPlan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
      expectMsg("negative-plan-strlen-inert", IllegalStateException.class, "inert",
          () -> MallocOps.invokeForeignPlan(strlenPlan, "strlen", "addr->word64",
              new Object[] {inert}));
      Object memcpyPlan = MallocOps.resolveDowncallPlan("memcpy", "addr,addr,word64->void");
      Addr inertDst = inertOfBits(MallocOps.toNativeAddress(dst).address());
      expectMsg("negative-memcpy-inert", IllegalStateException.class, "inert",
          () -> MallocOps.invokeForeignPlan(memcpyPlan, "memcpy", "addr,addr,word64->void",
              new Object[] {inertDst, cell, 5L}));
      check("negative-memcpy-dst-untouched", dst.readInt8Off(0) == (byte) 'Z');
      expectMsg("negative-memchr-inert", IllegalStateException.class, "inert",
          () -> MallocOps.memchrOffset(inert, 0L, 'l', 5L));
      check("negative-critical-inert-miss", MallocOps.criticalNativeArg(inert, 5L) == null);
      expectMsg("negative-createadjustor-inert-typestr", IllegalStateException.class, "inert",
          () -> MallocOps.createAdjustor(StablePtrOps.make(new MVar()), null, inert));
      long freeBits = MallocOps.toNativeAddress(MallocOps.finalizerFreeAddress()).address();
      check("negative-free-bits-nonzero", freeBits != 0L);
      Addr inertFree = inertOfBits(freeBits);
      check("negative-pinnedfree-inert-false", !MallocOps.isPinnedFreeAddress(inertFree));
      check("negative-wrappercfinalizer-inert-null",
          MallocOps.wrapperCFinalizer(inertFree, 0L) == null);
      expectMsg("negative-cfinalizer-inert-fp", IllegalStateException.class, "inert",
          () -> MallocOps.invokeCFinalizer(inertFree, Addr.nullAddr(), 0L, Addr.nullAddr()));
      Fiber wf = fiber();
      check("negative-weak-mk", Weak.mkNoFinalizer(wf, new MVar(), new MVar()) == Abi.RETURN);
      Object weak = wf.r[0];
      int arc = Weak.addC(wf, inertFree, Addr.nullAddr(), 0L, Addr.nullAddr(), weak);
      check("negative-weak-attach-inert-faults", arc == Abi.FAULT);
      check("negative-target-untouched", cell.readInt8Off(4) == (byte) 'o');
    } finally {
      MallocOps.free(cell);
      MallocOps.free(dst);
    }
  }

  private static void run() throws Exception {
    regression();
    positive();
    negative();
    System.out.println("inertffi254-checks " + checks);
  }

  public static void main(String[] args) throws Exception {
    run();
  }
}
