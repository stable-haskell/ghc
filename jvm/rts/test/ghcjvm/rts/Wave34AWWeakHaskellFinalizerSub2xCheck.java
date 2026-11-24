// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.reflect.Field;
import java.util.List;

/**
 * Wave 34AW gate: the Haskell-finalizer Weak lifecycle (the {@code
 * Foreign.Concurrent.newForeignPtr} + {@code finalizeForeignPtr} shape from
 * {@code ffi-downcall-upcall:foreignptr-finalize}).
 *
 * <p>Unlike Wave 34AV (C finalizers via {@code addCFinalizerToWeak#}), this
 * round carries a Haskell finalizer action through {@code mkWeak#} and claims
 * it once via {@code finalizeWeak#}: no C finalizer is attached at all.
 *
 * <p>Claim half: exact {@code finalizeWeak#} return-tuple contract — first
 * explicit finalize on a live Haskell-finalizer weak reports {@code w[0]=1}
 * plus the frozen action in {@code r[0]}; the second and third calls report
 * {@code w[0]=0} plus the canonical {@link Weak#DUMMY} (idempotent once-only
 * claim, prompt registry unlink, no resurrection). The action-free shape
 * ({@code mkWeakNoFinalizer#}) reports {@code w[0]=0} plus {@link Weak#DUMMY}
 * on its first and only claim. Refusal parity: null fiber throws, non-Weak
 * finalize faults, malformed lanes fault before insertion.
 *
 * <p>Pass half (INV-HEAP-002..003): a live weak survives a {@link
 * WeakTrace#runPass} with zero deaths while its key is rooted; with the key
 * unrooted the pass claims exactly one death whose record carries the frozen
 * Haskell action for coordinator scheduling, {@code deRefWeak#} turns dead,
 * and the registry sweeps to empty (administrative retention is
 * NON-semantic).
 *
 * <p>Cold-path half: the W34AW-extracted general C-finalizer staging and
 * contained runner keep exact LIFO order, per-finalizer containment, and the
 * D-099 pre-claim refusal (a weak whose finalizer admission lapses stays
 * LIVE with its action intact).
 *
 * <p>Size half: the hot Haskell-finalizer entries stay under 250B of bytecode
 * each (measured straight from the class bytes), keeping the C2-inlineable
 * budget the single-capability fast paths are written for.
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED}: one leg frees real
 * libc memory through the contained C-finalizer runner.
 */
@SuppressWarnings("restricted")
public final class Wave34AWWeakHaskellFinalizerSub2xCheck {
  private Wave34AWWeakHaskellFinalizerSub2xCheck() {}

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
      Info.constructor("Wave34AW.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class NopCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final Info ACT_FUN =
      Info.blockWithFormal(new NopCode(), 0, Abi.FUNCTION, "wave34aw-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real park path. */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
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

  /**
   * The benchmark shape: a Haskell finalizer through {@code mkWeak#},
   * claimed exactly once by {@code finalizeWeak#}.
   */
  private static void haskellFinalizerClaim() {
    Weak.resetForTest();
    int baseSize = Weak.registrySize();
    Fiber f = fresh();

    // First explicit finalize: (1#, frozen action), registry promptly unlinked.
    check("w34aw:mk", Weak.mk(f, box("k"), box("v"), act()) == Abi.RETURN, "mk");
    Weak w = (Weak) f.r[0];
    Object action = w.action();
    check("w34aw:fin1",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 1L && f.r[0] == action,
        "w0=" + f.w[0]);
    check("w34aw:unlinked1", Weak.registrySize() == baseSize, "registry leak");

    // Idempotent losers: (0#, DUMMY), no resurrection, no registry motion.
    check("w34aw:fin2",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "second finalize not a clean no-op");
    check("w34aw:fin3",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY
            && Weak.registrySize() == baseSize,
        "third finalize moved state");

    // Action-free shape: mkNoFinalizer + finalize reports (0#, DUMMY) once.
    check("w34aw:mkNofin", Weak.mkNoFinalizer(f, box("kN"), box("vN")) == Abi.RETURN, "mkNofin");
    Weak wN = (Weak) f.r[0];
    check("w34aw:finN",
        Weak.finalizeExplicit(f, wN) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "w0=" + f.w[0]);
    check("w34aw:finN2",
        Weak.finalizeExplicit(f, wN) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY
            && Weak.registrySize() == baseSize,
        "second no-action finalize moved state");

    // deRef parity on both shapes.
    check("w34aw:deref-live",
        Weak.deRef(f, wN) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY, "dead deref");
    check("w34aw:mkLive", Weak.mk(f, box("kL"), box("vL"), act()) == Abi.RETURN, "mkLive");
    Weak wL = (Weak) f.r[0];
    Object vL = wL.value();
    check("w34aw:deref-live2",
        Weak.deRef(f, wL) == Abi.RETURN && f.w[0] == 1L && f.r[0] == vL, "live deref");
    Weak.resetForTest();
    check("w34aw:reset", Weak.registrySize() == baseSize, "reset leak");

    // Refusal parity: null fiber throws; non-Weak finalize faults; bad lanes fault.
    expectRefused("w34aw:null-fiber-mk", () -> Weak.mk(null, box("k"), box("v"), act()),
        NullPointerException.class);
    expectRefused("w34aw:null-fiber-fin", () -> Weak.finalizeExplicit(null, w),
        NullPointerException.class);
    Fiber g = fresh();
    check("w34aw:nonweak-fin",
        Weak.finalizeExplicit(g, box("not-a-weak")) == Abi.FAULT, "no fault");
    check("w34aw:null-key", Weak.mk(g, null, box("v"), act()) == Abi.FAULT, "accepted null key");
    check("w34aw:null-action",
        Weak.mk(g, box("k"), box("v"), null) == Abi.FAULT, "accepted null action");
    check("w34aw:bad-key",
        Weak.mk(g, "raw-jdk-string", box("v"), act()) == Abi.FAULT, "accepted JDK key");
    check("w34aw:bad-action",
        Weak.mk(g, box("k"), box("v"), box("data")) == Abi.FAULT, "accepted Con action");
    check("w34aw:mk-clean", Weak.registrySize() == baseSize, "fault inserted");
  }

  /**
   * GC-driven death parity through the real semantic pass: a rooted key
   * survives with zero deaths; an unrooted key dies exactly once with its
   * Haskell action frozen into the death record for scheduling.
   */
  private static void gcDeathParity() throws Exception {
    Weak.resetForTest();
    int baseSize = Weak.registrySize();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    Object k = box("k");
    Object v = box("v");
    Object fin = act();
    check("w34aw:pass-mk", Weak.mk(mut, k, v, fin) == Abi.RETURN, "mk");
    Weak w = (Weak) mut.r[0];

    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("w34aw:pass-live", !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    check("w34aw:pass-live-deref",
        Weak.deRef(mut, w) == Abi.RETURN && mut.w[0] == 1L && mut.r[0] == v, "live deref");

    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("w34aw:pass-dead", !dead.aborted && dead.deaths == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    check("w34aw:pass-death-record", dead.deathRecords.size() == 1
        && dead.deathRecords.get(0).weak == w
        && dead.deathRecords.get(0).action == fin,
        "death record=" + dead.deathRecords);
    check("w34aw:pass-dead-deref",
        Weak.deRef(mut, w) == Abi.RETURN && mut.w[0] == 0L && mut.r[0] == Weak.DUMMY,
        "dead deref");
    check("w34aw:pass-swept", Weak.registrySize() == baseSize,
        "size=" + Weak.registrySize());

    // GC death then explicit finalize: the pass already won the claim, so the
    // explicit call is a clean (0#, DUMMY) loser — no double scheduling.
    check("w34aw:pass-then-explicit",
        Weak.finalizeExplicit(mut, w) == Abi.RETURN && mut.w[0] == 0L
            && mut.r[0] == Weak.DUMMY,
        "double claim");
    Weak.resetForTest();
  }

  /**
   * Cold general-path parity: LIFO order, per-finalizer containment, and the
   * D-099 pre-claim refusal through the W34AW-extracted staging/running.
   */
  private static void coldGeneralParity() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Weak.resetForTest();
      int baseSize = Weak.registrySize();
      Fiber f = fresh();

      // Two admitted no-libdw finalizers: newest-first LIFO through the
      // extracted general path, Haskell action still published first.
      check("w34aw:mkC", Weak.mk(f, box("kC"), box("vC"), act()) == Abi.RETURN, "mkC");
      Weak wC = (Weak) f.r[0];
      Object actionC = wC.action();
      Addr release = LibdwDisabled.poolReleaseAddress();
      Addr backtrace = LibdwDisabled.backtraceFreeAddress();
      check("w34aw:addC1",
          Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), wC) == Abi.RETURN
              && f.w[0] == 1L,
          "addC1");
      check("w34aw:addC2",
          Weak.addC(f, backtrace, Addr.nullAddr(), 0L, Addr.nullAddr(), wC) == Abi.RETURN
              && f.w[0] == 1L,
          "addC2");
      List<Weak.CFinalizer> peeked = Weak.peekCFinalizers(wC);
      check("w34aw:lifo", peeked.size() == 2 && peeked.get(0).fp == backtrace
          && peeked.get(1).fp == release, "size=" + peeked.size());
      check("w34aw:finC",
          Weak.finalizeExplicit(f, wC) == Abi.RETURN && f.w[0] == 1L && f.r[0] == actionC,
          "w0=" + f.w[0]);
      check("w34aw:unlinkedC", Weak.registrySize() == baseSize, "registry leak");

      // Single admitted C finalizer + action: narrow path still reports the action.
      check("w34aw:mkS", Weak.mk(f, box("kS"), box("vS"), act()) == Abi.RETURN, "mkS");
      Weak wS = (Weak) f.r[0];
      Object actionS = wS.action();
      Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), wS);
      check("w34aw:finS",
          Weak.finalizeExplicit(f, wS) == Abi.RETURN && f.w[0] == 1L && f.r[0] == actionS,
          "w0=" + f.w[0]);

      // Throwing finalizer is contained: the older real free still runs.
      long lfa = libcFreeAddr();
      if (lfa != 0L) {
        check("w34aw:mkT", Weak.mk(f, box("kT"), box("vT"), act()) == Abi.RETURN, "mkT");
        Weak wT = (Weak) f.r[0];
        NativeSegment deadFn = new NativeSegment(16);
        Addr deadFp = deadFn.addr(0);
        deadFn.close();
        Addr pT = libcMalloc(16);
        Weak.addC(f, NativeSegment.borrowExternal(
            MemorySegment.ofAddress(lfa).reinterpret(Long.MAX_VALUE)).addr(0),
            pT, 0L, Addr.nullAddr(), wT);
        Weak.addC(f, deadFp, Addr.nullAddr(), 0L, Addr.nullAddr(), wT);
        check("w34aw:finT", Weak.finalizeExplicit(f, wT) == Abi.RETURN, "thrower escaped");
        check("w34aw:ranT",
            pT.owner instanceof NativeSegment pTSeg && pTSeg.isClosed(),
            "older finalizer dropped after thrower");
        check("w34aw:unlinkedT", Weak.registrySize() == baseSize, "registry leak");
      }

      // D-099 through the extracted staging: attach admitted under user FFI,
      // then lapse the admission before the claim — the throw leaves the weak
      // LIVE with its action intact instead of dropping it post-claim.
      check("w34aw:mkD", Weak.mk(f, box("kD"), box("vD"), act()) == Abi.RETURN, "mkD");
      Weak wD = (Weak) f.r[0];
      Object actionD = wD.action();
      NativeSegment fnSeg = new NativeSegment(16);
      Addr nativeFp = fnSeg.addr(0);
      check("w34aw:addD",
          Weak.addC(f, nativeFp, Addr.nullAddr(), 0L, Addr.nullAddr(), wD) == Abi.RETURN,
          "addD");
      System.setProperty("ghcjvm.allowUserFfi", "false");
      boolean threw = false;
      try {
        Weak.finalizeExplicit(f, wD);
      } catch (RuntimeException expected) {
        threw = true;
      }
      check("w34aw:refused-preclaim", threw, "no pre-claim refusal");
      check("w34aw:still-live",
          Weak.deRef(f, wD) == Abi.RETURN && f.w[0] == 1L && wD.action() == actionD,
          "claim dropped the action");
      // Close the function segment before readmitting: the readmitted claim
      // must take the contained Wave34AV-finT route (converter refusal inside
      // the runner) rather than calling into the segment as code.
      fnSeg.close();
      System.setProperty("ghcjvm.allowUserFfi", "true");
      check("w34aw:finD",
          Weak.finalizeExplicit(f, wD) == Abi.RETURN && f.w[0] == 1L && f.r[0] == actionD,
          "readmitted finalize failed");
      check("w34aw:unlinkedD", Weak.registrySize() == baseSize, "registry leak");
    } finally {
      Weak.resetForTest();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  private static void codeSizes() throws Exception {
    int mk = codeLengthOf(Weak.class, "mk",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I");
    check("w34aw:size-mk", mk < 250, "code_length=" + mk);
    int mkNo = codeLengthOf(Weak.class, "mkNoFinalizer",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I");
    check("w34aw:size-mkNoFinalizer", mkNo < 250, "code_length=" + mkNo);
    int fin = codeLengthOf(Weak.class, "finalizeExplicit",
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I");
    check("w34aw:size-finalizeExplicit", fin < 250, "code_length=" + fin);
  }

  public static int run() throws Exception {
    haskellFinalizerClaim();
    gcDeathParity();
    coldGeneralParity();
    codeSizes();
    System.out.println("wave34aw-checks " + passed);
    return 0;
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.exit(1);
    }
  }
}
