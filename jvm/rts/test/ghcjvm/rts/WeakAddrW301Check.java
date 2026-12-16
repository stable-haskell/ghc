// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * W301 triad check over the owned Weak/AddrCopy lanes (heap_weak/fptr02 and
 * encoding004/unicode001 shapes).
 *
 * <p>Regression: byte-lane AddrCopyOps spans (fps count/extremes, sbs
 * elem index) refused the STATIC virtual NUL terminator and the NATIVE
 * envelope pad tail (-1 / {@code Long.MIN_VALUE}) although the copy lane
 * admits both readable spans and the scalar pad doctrine reads them as
 * zero. The UTF-8 lane keeps its pinned logical-only bound. Weak
 * trigger/pass/family lanes are pinned here as the
 * heap_weak/fptr02 regression surface.
 *
 * <p>Run: {@code timeout 120 java --enable-native-access=ALL-UNNAMED
 * -cp <rts-classes>:<this> ghcjvm.rts.WeakAddrW301Check}.
 */
public final class WeakAddrW301Check {
  private static int checks;

  private WeakAddrW301Check() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok w301: " + name);
  }

  private static final class Noop extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber parked() {
    Fiber p = fiber();
    p.next = ReEnter.frame();
    if (new MVar().take(p) != Abi.BLOCK) {
      throw new AssertionError("park");
    }
    return p;
  }

  private static Object papAction() {
    return Pap.ofFunction(
        Info.blockWithFormal(new Noop(), 0, Abi.FUNCTION, "w301-act", 0, 0, 1, 0, 0));
  }

  private static void terminatorSpans() {
    Addr ab = Addr.staticBytes(new byte[] {'a', 'b'});
    check("regression-fpscount-terminator", AddrCopyOps.fpsCountAddr(ab, 3, 0) == 1);
    check("regression-sbs-terminator", AddrCopyOps.sbsElemIndexAddr(ab, 3, 0) == 2);
    check("regression-fpsmin-terminator", AddrCopyOps.fpsMinimumAddr(ab, 3) == 0);
    check("regression-fpsmax-terminator", AddrCopyOps.fpsMaximumAddr(ab, 3) == 0x62);
    Addr abc = Addr.staticBytes(new byte[] {'a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'});
    check("regression-fpscount-swar-boundary", AddrCopyOps.fpsCountAddr(abc, 9, 0) == 1);
    check("regression-sbs-swar-boundary", AddrCopyOps.sbsElemIndexAddr(abc, 9, 0) == 8);
    // The UTF-8 lane keeps its pinned logical-only bound (the
    // Utf8Primitives49Check contract): terminator-inclusive and
    // over-long C lengths refuse (-1 / throw), never a guessed verdict.
    check("negative-utf8-terminator-pinned", AddrCopyOps.isValidUtf8Addr(ab, 3) == -1);
    boolean threw = false;
    try {
      Utf8Primitives.isValidUtf8(ab, 3);
    } catch (IllegalArgumentException e) {
      threw = true;
    }
    check("negative-utf8primitives-terminator-pinned", threw);
  }

  private static void padSpans() {
    try (NativeSegment seg = new NativeSegment(10)) {
      seg.setByte(8, (byte) 'x');
      seg.setByte(9, (byte) 'y');
      Addr at8 = seg.addr(8);
      check("negative-utf8-pad-pinned", AddrCopyOps.isValidUtf8Addr(at8, 4) == -1);
      check("regression-fpscount-pad", AddrCopyOps.fpsCountAddr(at8, 4, 0) == 2);
      check("regression-sbs-pad", AddrCopyOps.sbsElemIndexAddr(at8, 4, 0) == 2);
      check("positive-strlen-native-logical", AddrCopyOps.strlenAddr(seg.addr(0)) == 0);
    }
  }

  private static void positiveSpans() {
    Addr ab = Addr.staticBytes(new byte[] {'a', 'b'});
    check("positive-utf8-exact", AddrCopyOps.isValidUtf8Addr(ab, 2) == 1);
    check("positive-strlen-static", AddrCopyOps.strlenAddr(ab) == 2);
    check("positive-fpscount-exact", AddrCopyOps.fpsCountAddr(ab, 2, 'a') == 1);
    Addr good = Addr.staticBytes("héllo→𝄞".getBytes(java.nio.charset.StandardCharsets.UTF_8));
    check("positive-utf8-multibyte", AddrCopyOps.isValidUtf8Addr(good, 13) == 1);
    try (NativeSegment src = new NativeSegment(4);
        NativeSegment dst = new NativeSegment(4)) {
      src.setByte(0, (byte) 'q');
      AddrCopyOps.copy(src.addr(0), dst.addr(0), 4);
      check("positive-copy-exact", dst.getByte(0) == 'q');
      Info unit = Info.constructor("W301.Unit", 1, new byte[0]);
      Weak.resetForTest();
      Fiber f = fiber();
      Object key = new MutVar(new Con.C0(unit));
      check("positive-weak-mk", Weak.mkNoFinalizer(f, key, key) == Abi.RETURN);
    }
  }

  private static void negativeSpans() {
    Addr ab = Addr.staticBytes(new byte[] {'a', 'b'});
    check("negative-utf8-past-terminator", AddrCopyOps.isValidUtf8Addr(ab, 4) == -1);
    check("negative-fpscount-past-terminator", AddrCopyOps.fpsCountAddr(ab, 4, 0) == -1);
    check("negative-sbs-past-terminator",
        AddrCopyOps.sbsElemIndexAddr(ab, 4, 0) == Long.MIN_VALUE);
    check("negative-utf8-negative-len", AddrCopyOps.isValidUtf8Addr(ab, -1) == -1);
    check("negative-fpscount-bad-needle", AddrCopyOps.fpsCountAddr(ab, 3, 256) == -1);
    check("negative-sbs-bad-needle", AddrCopyOps.sbsElemIndexAddr(ab, 3, -1) == Long.MIN_VALUE);
    check("negative-utf8-null", AddrCopyOps.isValidUtf8Addr(null, 1) == -1);
    check("negative-utf8-pure", AddrCopyOps.isValidUtf8Addr(Addr.pure(0), 1) == -1);
    try (NativeSegment seg = new NativeSegment(10)) {
      check("negative-utf8-past-envelope", AddrCopyOps.isValidUtf8Addr(seg.addr(8), 5) == -1);
      check("negative-fpscount-past-envelope", AddrCopyOps.fpsCountAddr(seg.addr(8), 5, 0) == -1);
    }
  }

  private static void weakLanes() throws Exception {
    Object unit = new Con.C0(Info.constructor("W301.Unit", 1, new byte[0]));
    // heap_weak pressure shape: 300 creations cross the trigger and bounce
    // YIELD (never FAULT) on a plain-next fiber carrying a return frame.
    Weak.resetForTest();
    MutVar key = new MutVar(unit);
    Fiber f = fiber();
    int last = -1;
    for (int i = 0; i < 300; i++) {
      last = Weak.mkNoFinalizer(f, key, key);
    }
    check("regression-weak-trigger-yield-not-fault", last != Abi.FAULT && Weak.isPendingPass());
    check("positive-weak-registry-size", Weak.registrySize() == 300);
    // Pass: of three weakly-keyed cells, the statically rooted key lives.
    Weak.resetForTest();
    MutVar k1 = new MutVar(unit);
    MutVar k2 = new MutVar(unit);
    MutVar k3 = new MutVar(unit);
    Fiber f2 = fiber();
    Weak.mk(f2, k1, key, papAction());
    Weak.mk(f2, k2, key, papAction());
    Weak.mk(f2, k3, key, papAction());
    Fiber pk = parked();
    var b = new RootSnapshot.Builder().addFiber(pk);
    b.statics(List.of(k1));
    WeakTrace.PassResult r = WeakTrace.runPass(pk, b.build());
    check("positive-weak-pass-deaths", !r.aborted && r.deaths == 2);
    check("positive-weak-pass-actions-frozen",
        r.deathRecords.stream().allMatch(d -> d.action instanceof Closure));
    // ForeignPtr shape: mkNoFinalizer + explicit finalize reports no action.
    Weak.resetForTest();
    Fiber f3 = fiber();
    Weak.mkNoFinalizer(f3, k1, key);
    Weak w = (Weak) f3.r[0];
    Weak.finalizeExplicit(f3, w);
    check("positive-weak-explicit-noaction",
        f3.w[0] == 0 && f3.r[0] == Weak.DUMMY && Weak.registrySize() == 0);
    // WeakFamily drain poll: BLOCKED head is skipped, DONE forgotten.
    WeakFamily fam = new WeakFamily();
    Fiber blocked = fiber();
    blocked.state = FiberState.BLOCKED;
    Fiber ready = fiber();
    ready.state = FiberState.READY;
    fam.register(blocked);
    fam.register(ready);
    check("positive-family-skips-blocked", fam.pollRunnable() == ready);
    ready.state = FiberState.DONE;
    check("positive-family-forgets-done", fam.pollRunnable() == null && fam.pendingCount() == 1);
    // Unaligned pointer-atomic lane stays pinned-refused (existing check).
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr at = seg.addr(1);
      boolean refused = false;
      try {
        AddrPointerAtomicOps.exchangeAddr(at, Addr.nullAddr());
      } catch (RuntimeException e) {
        refused = true;
      }
      check("negative-atomic-unaligned-pinned", refused);
      check("positive-atomic-aligned-null",
          AddrPointerAtomicOps.exchangeAddr(seg.addr(0), Addr.nullAddr()).token == 0);
    }
  }

  public static void main(String[] args) throws Exception {
    terminatorSpans();
    padSpans();
    positiveSpans();
    negativeSpans();
    weakLanes();
    System.out.println("W301_PROBE_PASS checks=" + checks);
  }
}
