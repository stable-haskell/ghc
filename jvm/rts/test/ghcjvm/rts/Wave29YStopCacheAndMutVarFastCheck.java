// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.DataInputStream;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 29Y fast checks: {@link Stop} 4x4 flyweight {@link Info} cache and
 * {@link MutVar} flat-thunk / continuation / guarded-scrub fast paths.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.Wave29YStopCacheAndMutVarFastCheck}
 * in both default and {@code -Dghcjvm.fastRuntime=true} modes.
 */
public final class Wave29YStopCacheAndMutVarFastCheck {
  private Wave29YStopCacheAndMutVarFastCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    stopIdentity();
    stopDistinct();
    stopFallbackFresh();
    stopNegativeParity();
    stopUnwindKind();
    stopRun();
    stopUnwind();
    modify2FlatShape();
    modifyFlatShape();
    modify2EvaluatesBothModes();
    modifyEvaluatesBothModes();
    selectorAllRecordShapes();
    selectorLazyFieldZero();
    secondModify2IgnoresOld();
    contendedModify2();
    staleRefScrub();
    weakTraceFlatCaptures();
    bytecodeBudgets();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave29y-stop-cache-mutvar-cases " + passed);
  }

  // ---------------------------------------------------------- Stop cache

  private static void stopIdentity() {
    boolean all = true;
    for (int w = 0; w < 4; w++) {
      for (int r = 0; r < 4; r++) {
        if (Stop.frame(w, r) != Stop.frame(w, r)) {
          all = false;
        }
      }
    }
    check("stop-cache-identity", all, "some cached arity not identical");
    Info a = Stop.frame(0, 0);
    check("stop-cache-00-fields",
        a.kind == Abi.STOP && a.wordArgs == 0 && a.refArgs == 0 && "<stop>".equals(a.name),
        "kind=" + a.kind + " w=" + a.wordArgs + " r=" + a.refArgs + " name=" + a.name);
  }

  private static void stopDistinct() {
    List<Info> seen = new ArrayList<>();
    boolean dup = false;
    for (int w = 0; w < 4; w++) {
      for (int r = 0; r < 4; r++) {
        Info f = Stop.frame(w, r);
        if (seen.contains(f)) {
          dup = true;
        }
        seen.add(f);
      }
    }
    check("stop-cache-distinct", !dup && seen.size() == 16, "size=" + seen.size());
    Info probe = Stop.frame(2, 1);
    check("stop-cache-arity-fields",
        probe.wordArgs == 2 && probe.refArgs == 1 && probe.formalArity == 3,
        "w=" + probe.wordArgs + " r=" + probe.refArgs + " arity=" + probe.formalArity);
  }

  private static void stopFallbackFresh() {
    Info a = Stop.frame(4, 0);
    Info b = Stop.frame(4, 0);
    check("stop-fallback-fresh-4-0", a != b, "arity >= 4 must not be cached");
    Info c = Stop.frame(0, 4);
    Info d = Stop.frame(0, 4);
    check("stop-fallback-fresh-0-4", c != d, "arity >= 4 must not be cached");
    Info e = Stop.frame(5, 7);
    check("stop-fallback-fields",
        e != Stop.frame(3, 3) && e.kind == Abi.STOP && e.wordArgs == 5 && e.refArgs == 7
            && "<stop>".equals(e.name) && e.unwindKind == Info.UNWIND_SPECIAL,
        "fresh descriptor fields wrong: " + e.name + " " + e.wordArgs + " " + e.refArgs);
  }

  private static void stopNegativeParity() {
    Code dummy = new NopCode();
    String directOutcome;
    try {
      Info.block(dummy, 0, Abi.STOP, "<stop>", -1, 0, 0, 0);
      directOutcome = "ok";
    } catch (Throwable t) {
      directOutcome = t.getClass().getName();
    }
    String frameOutcome;
    Info neg = null;
    try {
      neg = Stop.frame(-1, 0);
      frameOutcome = "ok";
    } catch (Throwable t) {
      frameOutcome = t.getClass().getName();
    }
    check("stop-negative-parity", directOutcome.equals(frameOutcome),
        "direct=" + directOutcome + " frame=" + frameOutcome);
    if (neg != null) {
      check("stop-negative-fields",
          neg.kind == Abi.STOP && neg.wordArgs == -1 && neg.refArgs == 0,
          "w=" + neg.wordArgs + " r=" + neg.refArgs);
    }
  }

  private static void stopUnwindKind() {
    boolean ok = Stop.frame(0, 0).unwindKind == Info.UNWIND_SPECIAL
        && Stop.frame(3, 3).unwindKind == Info.UNWIND_SPECIAL
        && Stop.frame(9, 0).unwindKind == Info.UNWIND_SPECIAL
        && Stop.frame(0, 9).unwindKind == Info.UNWIND_SPECIAL;
    check("stop-unwind-special", ok, "STOP descriptors must be UNWIND_SPECIAL");
  }

  private static void stopRun() {
    Con val = new Con.W1(IHASH, 42);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = new ReturnCon(val).entry();
    int st = Dispatcher.run(f);
    check("stop-run", st == Abi.DONE && f.r[0] == val,
        "st=" + st + " r0=" + f.r[0] + " fault=" + f.faultMessage());
  }

  private static void stopUnwind() {
    CountingRaiser body = new CountingRaiser();
    Thunk raise = new Thunk(body.entry());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 0));
    f.next = new EnterThunk(raise).entry();
    int st = Dispatcher.run(f);
    check("stop-unwind",
        st == Abi.FAULT && body.count == 1 && f.faultMessage() != null
            && f.faultMessage().contains("uncaught"),
        "st=" + st + " count=" + body.count + " fault=" + f.faultMessage());
  }

  // ---------------------------------------------------------- MutVar shapes

  private static final Info IHASH = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  private static final Info PAIR = Info.constructor("(,)", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info SOLO = Info.constructor("Solo", 1, new byte[] {Abi.REP_REF});

  private static Con iHash(long v) {
    return new Con.W1(IHASH, v);
  }

  private static Fiber bareFiber(boolean checking) {
    return new Fiber(Abi.DEFAULT_FUEL, 64, checking);
  }

  private static void modify2FlatShape() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new PairFn().entry());
    Object[] res = MutVar.modify2(mv, fn);
    check("modify2-old-identity", res[0] == ten, "old=" + res[0]);
    boolean zShape = res[1] instanceof Thunk.R2 z
        && z.info == MutVar.AtomicApply.APP_INFO
        && z.info.kind == Abi.THUNK
        && z.info.refArgs == 2
        && z.refs().length == 2
        && z.refs()[0] == fn
        && z.refs()[1] == ten
        && z.stateAcquire() == Thunk.UNEVALUATED;
    check("modify2-z-flat-r2", zShape, "z=" + res[1]);
    Object installed = mv.read();
    boolean yShape = installed instanceof Thunk.R1 y
        && y.info == MutVar.AtomicSelectEnter.SEL_INFO
        && y.info.kind == Abi.THUNK
        && y.info.refArgs == 1
        && y.refs().length == 1
        && y.refs()[0] == res[1]
        && y.stateAcquire() == Thunk.UNEVALUATED;
    check("modify2-y-flat-r1", yShape, "installed=" + installed);
    check("modify2-same-z", ((Thunk) installed).refs()[0] == res[1], "selector arg not shared z");
  }

  private static void modifyFlatShape() {
    Con ten = iHash(10);
    MutVar mv = new MutVar(ten);
    Pap fn = Pap.ofFunction(new IncFn().entry());
    Object[] res = MutVar.modify(mv, fn);
    check("modify-old-identity", res[0] == ten, "old=" + res[0]);
    boolean zShape = res[1] instanceof Thunk.R2 z
        && z.info == MutVar.AtomicApply.APP_INFO
        && z.refs().length == 2
        && z.refs()[0] == fn
        && z.refs()[1] == ten
        && mv.read() == res[1];
    check("modify-z-flat-r2-installed", zShape, "installed=" + mv.read());
  }

  private static Fiber forceTarget(Object target, boolean checking) {
    Fiber f = bareFiber(checking);
    f.pushInfo(Stop.frame(0, 1));
    f.next = new EnterThunk((Thunk) target).entry();
    int st = Dispatcher.run(f);
    if (st != Abi.DONE) {
      check("force-target-dispatch", false,
          "checking=" + checking + " st=" + st + " fault=" + f.faultMessage());
      return null;
    }
    return f;
  }

  private static void modify2EvaluatesBothModes() {
    for (boolean checking : new boolean[] {false, true}) {
      Con ten = iHash(10);
      MutVar mv = new MutVar(ten);
      Pap fn = Pap.ofFunction(new PairFn().entry());
      Object[] res = MutVar.modify2(mv, fn);
      Fiber f = forceTarget(mv.read(), checking);
      if (f == null) {
        return;
      }
      boolean fieldOk = f.r[0] instanceof Con.W1 w && w.w0 == 11;
      check("modify2-eval-field-checking=" + checking, fieldOk, "r0=" + f.r[0]);
      Thunk z = (Thunk) res[1];
      boolean shareOk = z.stateAcquire() == Thunk.INDIRECTION
          && z.payload() instanceof Con.R2 p && p.r0 == f.r[0];
      check("modify2-eval-shared-z-checking=" + checking, shareOk,
          "zstate=" + z.stateAcquire());
    }
  }

  private static void modifyEvaluatesBothModes() {
    for (boolean checking : new boolean[] {false, true}) {
      Con ten = iHash(10);
      MutVar mv = new MutVar(ten);
      Pap fn = Pap.ofFunction(new IncFn().entry());
      Object[] res = MutVar.modify(mv, fn);
      Fiber f = forceTarget(res[1], checking);
      if (f == null) {
        return;
      }
      boolean valOk = f.r[0] instanceof Con.W1 w && w.w0 == 11;
      check("modify-eval-checking=" + checking, valOk, "r0=" + f.r[0]);
    }
  }

  // ---------------------------------------------------------- record shapes

  private static final class ConstRecFn extends Code {
    private final Info self;
    private final Con record;

    ConstRecFn(String name, Con record) {
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 1, 0, 0);
      this.record = record;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = record;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info conInfo(String name, int words, int refs) {
    byte[] reps = new byte[words + refs];
    for (int i = 0; i < words; i++) {
      reps[i] = Abi.REP_INT;
    }
    for (int i = words; i < reps.length; i++) {
      reps[i] = Abi.REP_REF;
    }
    return Info.constructor(name, 1, reps);
  }

  private static void selectorAllRecordShapes() {
    Con field = iHash(11);
    Con m1 = iHash(21);
    Con m2 = iHash(22);
    Con m3 = iHash(23);
    Con m4 = iHash(24);
    Con m5 = iHash(25);
    Con m6 = iHash(26);
    Con m7 = iHash(27);
    Object[][] shapes = {
        {"r1", new Con.R1(conInfo("W29Y.R1", 0, 1), field)},
        {"r2", new Con.R2(conInfo("W29Y.R2", 0, 2), field, m1)},
        {"r3", new Con.R3(conInfo("W29Y.R3", 0, 3), field, m1, m2)},
        {"r4", new Con.R4(conInfo("W29Y.R4", 0, 4), field, m1, m2, m3)},
        {"r5", new Con.R5(conInfo("W29Y.R5", 0, 5), field, m1, m2, m3, m4)},
        {"r6", new Con.R6(conInfo("W29Y.R6", 0, 6), field, m1, m2, m3, m4, m5)},
        {"r7", new Con.R7(conInfo("W29Y.R7", 0, 7), field, m1, m2, m3, m4, m5, m6)},
        {"r8", new Con.R8(conInfo("W29Y.R8", 0, 8), field, m1, m2, m3, m4, m5, m6, m7)},
        {"w1r1", new Con.W1R1(conInfo("W29Y.W1R1", 1, 1), 5L, field)},
        {"w2r1", new Con.W2R1(conInfo("W29Y.W2R1", 2, 1), 5L, 6L, field)},
        {"w3r1", new Con.W3R1(conInfo("W29Y.W3R1", 3, 1), 5L, 6L, 7L, field)},
        {"conn", new Con.ConN(conInfo("W29Y.ConN", 1, 2), new long[] {5L},
            new Object[] {field, m1})},
    };
    for (boolean checking : new boolean[] {false, true}) {
      for (Object[] shape : shapes) {
        String tag = (String) shape[0];
        Con record = (Con) shape[1];
        MutVar mv = new MutVar(iHash(10));
        MutVar.modify2(mv, Pap.ofFunction(new ConstRecFn("w29y-" + tag, record).entry()));
        Fiber f = forceTarget(mv.read(), checking);
        if (f == null) {
          return;
        }
        check("selector-" + tag + "-checking=" + checking, f.r[0] == field,
            "r0=" + f.r[0]);
      }
    }
  }

  private static final class CountingThunk extends Code {
    private final Info self = Info.thunk(this, 0, "w29y-counting-field");
    int count;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      f.r[0] = iHash(77);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void selectorLazyFieldZero() {
    for (boolean checking : new boolean[] {false, true}) {
      CountingThunk lazy = new CountingThunk();
      Thunk lazyThunk = new Thunk(lazy.entry());
      Con record = new Con.R2(PAIR, lazyThunk, iHash(99));
      MutVar mv = new MutVar(iHash(10));
      MutVar.modify2(mv, Pap.ofFunction(new ConstRecFn("w29y-lazy", record).entry()));
      Fiber f = forceTarget(mv.read(), checking);
      if (f == null) {
        return;
      }
      boolean ok = f.r[0] instanceof Con.W1 w && w.w0 == 77 && lazy.count == 1;
      check("selector-lazy-field0-checking=" + checking, ok,
          "r0=" + f.r[0] + " count=" + lazy.count);
    }
  }

  private static void secondModify2IgnoresOld() {
    MutVar mv = new MutVar(iHash(10));
    MutVar.modify2(mv, Pap.ofFunction(new PairFn().entry()));
    Object y1 = mv.read();
    Object[] res2 = MutVar.modify2(mv, Pap.ofFunction(new PairFn().entry()));
    check("second-modify2-old-raw-selector", res2[0] == y1, "old=" + res2[0]);
    check("second-modify2-z-captures-old",
        res2[1] instanceof Thunk.R2 z2 && z2.refs()[1] == y1, "z2=" + res2[1]);
  }

  private static void contendedModify2() throws Exception {
    final int threads = 8;
    final int iters = 25;
    final MutVar mv = new MutVar(iHash(0));
    final CountDownLatch start = new CountDownLatch(1);
    final CountDownLatch done = new CountDownLatch(threads);
    final AtomicInteger calls = new AtomicInteger();
    final AtomicReference<Throwable> error = new AtomicReference<>();
    for (int t = 0; t < threads; t++) {
      final int id = t;
      Thread th = new Thread(() -> {
        try {
          start.await();
          for (int i = 0; i < iters; i++) {
            Object[] res = MutVar.modify2(mv,
                Pap.ofFunction(new ConstRecFn("w29y-contended-" + id + "-" + i,
                    new Con.R2(PAIR, iHash(1000 + id), iHash(id))).entry()));
            if (res[0] == null || res[1] == null) {
              throw new AssertionError("null modify2 result");
            }
            calls.incrementAndGet();
          }
        } catch (Throwable th2) {
          error.compareAndSet(null, th2);
        } finally {
          done.countDown();
        }
      });
      th.start();
    }
    start.countDown();
    done.await();
    check("contended-no-error", error.get() == null,
        String.valueOf(error.get()));
    check("contended-call-count", calls.get() == threads * iters, "calls=" + calls.get());
    Fiber f = forceTarget(mv.read(), true);
    if (f == null) {
      return;
    }
    boolean winnerOk = f.r[0] instanceof Con.W1 w && w.w0 >= 1000 && w.w0 < 1008;
    check("contended-winner-field", winnerOk, "r0=" + f.r[0]);
  }

  // ---------------------------------------------------------- scrub + weak

  private static void staleRefScrub() {
    MutVar mv = new MutVar(iHash(10));
    MutVar.modify2(mv, Pap.ofFunction(new PairFn().entry()));
    Thunk y = (Thunk) mv.read();
    // Default (non-checking) fiber: checking fibers prove live extent at
    // entry and reject pre-dirtied ambient registers by construction.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false, 512);
    f.pushInfo(Stop.frame(0, 1));
    Object d1 = new Object();
    Object d2 = new Object();
    Object d3 = new Object();
    f.r[7] = d1;
    f.r[100] = d2;
    f.r[f.r.length - 1] = d3;
    f.next = new EnterThunk(y).entry();
    int st = Dispatcher.run(f);
    if (st != Abi.DONE) {
      check("scrub-dispatch", false, "st=" + st + " fault=" + f.faultMessage());
      return;
    }
    boolean fieldOk = f.r[0] instanceof Con.W1 w && w.w0 == 11;
    check("scrub-field", fieldOk, "r0=" + f.r[0]);
    boolean clean = true;
    for (int i = 1; i < f.r.length; i++) {
      if (f.r[i] != null) {
        clean = false;
        break;
      }
    }
    check("scrub-refs-clean", clean, "stale refs retained in f.r[1..]");
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during w29y weak-trace check");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "w29y-fail", 0, 0, 0, 0);
    }
  }

  private static final Info ACT_FUN =
      Info.blockWithFormal(new FailCode(), 0, Abi.FUNCTION, "w29y-weak-act", 0, 0, 1, 0, 0);

  private static Fiber freshParked() {
    MVar gate = new MVar();
    Fiber parked = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    parked.pushInfo(Stop.frame(0, 1));
    parked.next = ReEnter.frame();
    int st = gate.take(parked);
    if (st != Abi.BLOCK || parked.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + parked.state);
    }
    return parked;
  }

  private static void weakTraceFlatCaptures() throws Exception {
    Weak.resetForTest();
    Fiber mut = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    mut.pushInfo(Stop.frame(0, 1));
    Fiber parked = freshParked();
    Con key = new Con.R1(SOLO, "k-w29y");
    Con val = new Con.R1(SOLO, "v-w29y");
    int mkSt = Weak.mk(mut, key, val, Pap.ofFunction(ACT_FUN));
    Weak w = (Weak) mut.r[0];
    if (mkSt != Abi.RETURN || w == null) {
      check("weak-mk", false, "status=" + mkSt);
      return;
    }
    // The real modify2 shapes are the only roots holding the key.
    MutVar mv = new MutVar(key);
    MutVar.modify2(mv, Pap.ofFunction(new PairFn().entry()));
    Thunk y = (Thunk) mv.read();
    Thunk z = (Thunk) y.refs()[0];
    check("weak-flat-shapes", y instanceof Thunk.R1 && z instanceof Thunk.R2,
        "y=" + y.getClass().getSimpleName() + " z=" + z.getClass().getSimpleName());
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(z, y)).build();
    WeakTrace.PassResult live = WeakTrace.runRuntimePass(parked, liveSnap, null);
    check("weak-flat-live",
        !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths + " reason=" + live.abortReason);
    // Publish both thunks (as evaluation would): the key must die exactly once.
    z.publish(iHash(1));
    y.publish(iHash(2));
    RootSnapshot deadSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(z, y)).build();
    WeakTrace.PassResult dead = WeakTrace.runRuntimePass(parked, deadSnap, null);
    check("weak-flat-dead",
        !dead.aborted && dead.deaths == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths + " reason=" + dead.abortReason);
    Weak.resetForTest();
  }

  // ---------------------------------------------------------- bytecode

  private static void bytecodeBudgets() throws Exception {
    Map<String, Integer> stopLens = codeLengths(Stop.class);
    Map<String, Integer> contLens = codeLengths(MutVar.AtomicSelectCont.class);
    Integer frame = stopLens.get("frame");
    Integer run = contLens.get("run");
    Integer scrub = contLens.get("clearRefsFrom1");
    check("bytecode-stop-frame-present", frame != null, "lens=" + stopLens);
    check("bytecode-cont-run-present", run != null, "lens=" + contLens);
    check("bytecode-scrub-present", scrub != null, "lens=" + contLens);
    check("bytecode-stop-frame-budget", frame != null && frame <= 50, "frame=" + frame);
    check("bytecode-cont-run-budget", run != null && run <= 260, "run=" + run);
    check("bytecode-scrub-budget", scrub != null && scrub <= 160, "scrub=" + scrub);
    System.out.println(
        "w29y-bytecode Stop.frame=" + frame + " AtomicSelectCont.run=" + run
            + " clearRefsFrom1=" + scrub + " clearChunk8=" + contLens.get("clearChunk8"));
  }

  private static Map<String, Integer> codeLengths(Class<?> c) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = "/" + c.getName().replace('.', '/') + ".class";
    try (InputStream raw = Wave29YStopCacheAndMutVarFastCheck.class.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      DataInputStream in = new DataInputStream(raw);
      if (in.readInt() != 0xCAFEBABE) {
        throw new AssertionError("bad class magic");
      }
      in.readUnsignedShort();
      in.readUnsignedShort();
      int cpCount = in.readUnsignedShort();
      String[] utf8 = new String[cpCount];
      for (int i = 1; i < cpCount; i++) {
        int tag = in.readUnsignedByte();
        switch (tag) {
          case 1 -> {
            int len = in.readUnsignedShort();
            byte[] b = new byte[len];
            in.readFully(b);
            utf8[i] = new String(b, StandardCharsets.UTF_8);
          }
          case 3, 4 -> in.skipBytes(4);
          case 5, 6 -> {
            in.skipBytes(8);
            i++;
          }
          case 7, 8, 16, 19, 20 -> in.skipBytes(2);
          case 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
          case 15 -> in.skipBytes(3);
          default -> throw new AssertionError("bad cp tag " + tag);
        }
      }
      in.skipBytes(6);
      int ifaces = in.readUnsignedShort();
      in.skipBytes(2 * ifaces);
      int fields = in.readUnsignedShort();
      for (int k = 0; k < fields; k++) {
        in.skipBytes(6);
        int attrs = in.readUnsignedShort();
        for (int a = 0; a < attrs; a++) {
          in.skipBytes(2);
          skipFully(in, in.readInt());
        }
      }
      int methods = in.readUnsignedShort();
      for (int k = 0; k < methods; k++) {
        in.skipBytes(2);
        int nameIdx = in.readUnsignedShort();
        in.skipBytes(2);
        int attrs = in.readUnsignedShort();
        String name = utf8[nameIdx];
        Integer codeLen = null;
        for (int a = 0; a < attrs; a++) {
          int attrName = in.readUnsignedShort();
          int len = in.readInt();
          if ("Code".equals(utf8[attrName])) {
            in.skipBytes(4);
            codeLen = in.readInt();
            skipFully(in, len - 8);
          } else {
            skipFully(in, len);
          }
        }
        if (codeLen != null) {
          out.putIfAbsent(name, codeLen);
        }
      }
    }
    return out;
  }

  private static void skipFully(DataInputStream in, int n) throws Exception {
    int left = n;
    while (left > 0) {
      int skipped = in.skipBytes(left);
      if (skipped <= 0) {
        int step = Math.min(left, 4096);
        byte[] buf = new byte[step];
        in.readFully(buf);
        left -= step;
      } else {
        left -= skipped;
      }
    }
  }

  // ---------------------------------------------------------- harness bodies

  private static final class NopCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("nop");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "w29y-nop", 0, 0, 0, 0);
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ReturnCon extends Code {
    private final Con value;
    private final Info self;

    ReturnCon(Con value) {
      this.value = value;
      this.self = Info.block(this, 0, Abi.FUNCTION, "return-con", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class CountingRaiser extends Code {
    private final Info self = Info.thunk(this, 0, "counting-raiser");
    int count;
    Object firstPayload;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      Object payload = new Object();
      if (firstPayload == null) {
        firstPayload = payload;
      }
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private abstract static class Fn1 extends Code {
    private final Info self;

    Fn1(String name) {
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 1, 0, 0);
    }

    Info entry() {
      return self;
    }

    abstract Object apply(long old);

    @Override
    public int run(int label, Fiber f) {
      if (!(f.r[0] instanceof Con.W1 w)) {
        return f.fault("atomic-check function expects I# old, got " + f.r[0]);
      }
      f.r[0] = apply(w.w0);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class PairFn extends Fn1 {
    PairFn() {
      super("pair-fn");
    }

    @Override
    Object apply(long old) {
      return new Con.R2(PAIR, new Con.W1(IHASH, old + 1), new Con.W1(IHASH, 99));
    }
  }

  private static final class IncFn extends Fn1 {
    IncFn() {
      super("inc-fn");
    }

    @Override
    Object apply(long old) {
      return new Con.W1(IHASH, old + 1);
    }
  }
}
