// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Slot 5 {@code ffi:foreignptr-finalize} sub-2x slice: single-finalizer drain
 * fast path ({@code DrainCode} label 2) plus the verified-leaf downcall floor
 * it shares the benchmark with (Track #7 {@code jvm-performance},
 * INV-FFI-001/002, INV-QUAL-007).
 *
 * <p>Complete {@code +} / {@code -} / regression triad over {@link
 * ForeignPtrOps} install/drain:
 *
 * <ul>
 *   <li>{@code +}: a single-cons list whose tail is the canonical nil drains
 *       by entering the head once, publishing the canonical unit, and leaving
 *       the explicit stack exactly as found; multi-element, wide-constructor,
 *       thunk-spine, thunk-head, empty-list, and malloc shapes keep the shared
 *       sequence path with LIFO order, drain-once idempotence, and unit
 *       publish.</li>
 *   <li>{@code -}: non-constructor cells, unknown finalizer shapes, empty
 *       finalizer records, non-{@code MutVar} cells, and resumed drains with
 *       a lost environment all fault closed ({@link Abi#FAULT}) with the
 *       drain diagnostic, never a silent unit.</li>
 *   <li>regression: the label-2 resume descriptor exists and {@code
 *       DrainCode.info(2)} answers it (a pre-fast-path tree answers the drain
 *       entry, so this leg fails before the slice and passes after); the
 *       multi-element order that the fast path must preserve is pinned.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero.
 */
public final class FfiSub2xFinalizeDrainCheck {
  private FfiSub2xFinalizeDrainCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionSingleResume();
    } catch (Throwable t) {
      check("sub2x-reg-ran", false, t.toString());
    }
    try {
      positiveSingleDrain();
    } catch (Throwable t) {
      check("sub2x-pos-single-ran", false, t.toString());
    }
    try {
      positiveSequenceShapes();
    } catch (Throwable t) {
      check("sub2x-pos-seq-ran", false, t.toString());
    }
    try {
      positiveIdempotentAndMalloc();
    } catch (Throwable t) {
      check("sub2x-pos-idem-ran", false, t.toString());
    }
    try {
      negativeFaults();
    } catch (Throwable t) {
      check("sub2x-neg-ran", false, t.toString());
    }
    try {
      checkDowncallFloorPinned();
    } catch (Throwable t) {
      check("sub2x-downcall-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("sub2x-finalize-drain-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- fixtures

  private static final Info PLAIN_INFO =
      Info.constructor("<test-PlainForeignPtr>", 3, new byte[] {Abi.REP_REF});
  private static final Info MALLOC_INFO =
      Info.constructor("<test-MallocPtr>", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info HASK_INFO =
      Info.constructor("<test-HaskellFinalizers>", 5, new byte[] {Abi.REP_REF});
  private static final Info NOFIN_INFO = Info.constructor("<test-NoFinalizers>", 6, new byte[0]);
  private static final Info CFIN_INFO =
      Info.constructor("<test-CFinalizers>", 7, new byte[] {Abi.REP_REF});
  private static final Info CONS_INFO =
      Info.constructor("<test-:>", 8, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info FP_INFO =
      Info.constructor("<test-ForeignPtr>", 9, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info IHASH_INFO = Info.constructor("<test-I#>", 10, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<test-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<test-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  private static final byte[] REPS_RR = new byte[] {Abi.REP_REF, Abi.REP_REF};

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static final class LogAction extends Code {
    final List<Integer> log;
    final int id;
    int runs;
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-log-action>", 0, 0, 1, 0, 0);

    LogAction(List<Integer> log, int id) {
      this.log = log;
      this.id = id;
    }

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      log.add(id);
      f.r[0] = UNIT;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  /**
   * A suspended finalizer: entering the thunk answers the action value, and
   * the apply machinery enters it (the real suspended-IO shape).
   */
  private static final class SuspendedHead extends Code {
    final Pap action;
    final Info entry;

    SuspendedHead(Pap action) {
      this.action = action;
      this.entry = Info.thunk(this, 0, "<test-suspended-head>");
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = action;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? entry : null;
    }
  }

  private static int installSingle(Fiber f, Object contents, Object fin) {
    return ForeignPtrOps.addConcFinalizer(
        f, contents, fin, FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO,
        CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN);
  }

  private static ForeignPtrOps.DrainEnv testEnv() {
    return new ForeignPtrOps.DrainEnv(HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN);
  }

  private static Pap drainPap(ForeignPtrOps.DrainEnv env, MutVar mv) {
    return Pap.ofR2(
        ForeignPtrOps.DRAIN_PAP_DESC, ForeignPtrOps.DRAIN_FUN, env, mv, REPS_RR, 1);
  }

  /**
   * Enter a weak action and pump to a terminal status. Drains end at {@link
   * Abi#DONE}; faults end at {@link Abi#FAULT}.
   */
  private static int pump(Fiber f, Object action) {
    int st = Apply.applyVoid(f, action);
    if (st == Abi.ENTER || st == Abi.CONTINUE) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  // ---------------------------------------------------------- regression

  private static void regressionSingleResume() {
    check("sub2x-reg-single-resume-info",
        ForeignPtrOps.DrainCode.CODE.info(2) == ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME,
        "info(2)=" + ForeignPtrOps.DrainCode.CODE.info(2));
    check("sub2x-reg-single-resume-distinct",
        ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME != ForeignPtrOps.DrainCode.DRAIN_RESUME
            && ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME != ForeignPtrOps.DRAIN_FUN,
        "resume aliases an older descriptor");
    check("sub2x-reg-old-labels-stable",
        ForeignPtrOps.DrainCode.CODE.info(0) == ForeignPtrOps.DrainCode.DRAIN
            && ForeignPtrOps.DrainCode.CODE.info(1) == ForeignPtrOps.DrainCode.DRAIN_RESUME,
        "label 0/1 moved");
  }

  // ---------------------------------------------------------- (+) single drain

  private static void positiveSingleDrain() {
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a1 = new LogAction(log, 1);
    check("sub2x-pos-single-install", installSingle(f, contents, a1.pap()) == Abi.RETURN,
        "status");
    Object weak = f.r[0];
    Fiber f2 = freshFiber();
    int st2 = Weak.finalizeExplicit(f2, weak);
    check("sub2x-pos-single-finalize",
        st2 == Abi.RETURN && f2.w[0] == 1L && f2.r[0] instanceof Pap, "status=" + st2);
    Object action = f2.r[0];
    Fiber f3 = freshFiber();
    int depthBefore = f3.stackDepthRefs();
    int st3 = pump(f3, action);
    check("sub2x-pos-single-unit",
        st3 == Abi.DONE && f3.r[0] == UNIT, "status=" + st3);
    check("sub2x-pos-single-once", log.equals(List.of(1)) && a1.runs == 1, "log=" + log);
    // The terminal DONE consumes the harness Stop frame; the drain itself
    // pushes and pops symmetrically, so exactly that one frame is gone.
    check("sub2x-pos-single-neutral", f3.stackDepthRefs() == depthBefore - 1,
        "depth=" + f3.stackDepthRefs() + " before=" + depthBefore);
    check("sub2x-pos-single-swaps", mv.read() == NOFIN, "cell=" + mv.read());
  }

  // ---------------------------------------------------------- (+) sequence shapes

  private static void positiveSequenceShapes() {
    // Two-element list keeps LIFO through the shared loop.
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a1 = new LogAction(log, 1);
    LogAction a2 = new LogAction(log, 2);
    check("sub2x-pos-multi-install-1", installSingle(f, contents, a1.pap()) == Abi.RETURN,
        "status");
    check("sub2x-pos-multi-install-2", installSingle(f, contents, a2.pap()) == Abi.RETURN,
        "status");
    Fiber fin = freshFiber();
    check("sub2x-pos-multi-finalize",
        Weak.finalizeExplicit(fin, f.r[0]) == Abi.RETURN, "status");
    Fiber d = freshFiber();
    int st = pump(d, fin.r[0]);
    check("sub2x-pos-multi-lifo",
        st == Abi.DONE && log.equals(List.of(2, 1)) && d.r[0] == UNIT,
        "status=" + st + " log=" + log);

    // Thunk-wrapped head is forced exactly once through the fast path: a
    // suspended computation whose entry enters the action.
    List<Integer> tlog = new ArrayList<>();
    Fiber tf = freshFiber();
    MutVar tmv = new MutVar(NOFIN);
    Con tcontents = new Con.R1(PLAIN_INFO, tmv);
    LogAction ta = new LogAction(tlog, 7);
    SuspendedHead suspended = new SuspendedHead(ta.pap());
    Thunk lazyHead = new Thunk(suspended.entry);
    check("sub2x-pos-thunk-install",
        installSingle(tf, tcontents, lazyHead) == Abi.RETURN, "status");
    Fiber tfin = freshFiber();
    check("sub2x-pos-thunk-finalize",
        Weak.finalizeExplicit(tfin, tf.r[0]) == Abi.RETURN, "status");
    Fiber td = freshFiber();
    int tst = pump(td, tfin.r[0]);
    check("sub2x-pos-thunk-head",
        tst == Abi.DONE && tlog.equals(List.of(7)) && ta.runs == 1 && td.r[0] == UNIT,
        "status=" + tst + " log=" + tlog + " fault=" + td.faultMessage());

    // Wide-constructor cons cell keeps the shared loop (reference check only).
    List<Integer> wlog = new ArrayList<>();
    Fiber wf = freshFiber();
    MutVar wmv = new MutVar(NOFIN);
    LogAction wa1 = new LogAction(wlog, 1);
    LogAction wa2 = new LogAction(wlog, 2);
    Con wideTail = new Con.R2(CONS_INFO, wa1.pap(), NIL);
    // A two-field wide cell holding the same spine shape drains in order.
    Con wideCell = new Con.R2(CONS_INFO, wa2.pap(), wideTail);
    wmv.write(new Con.R1(HASK_INFO, wideCell));
    ForeignPtrOps.DrainEnv env = testEnv();
    Fiber wd = freshFiber();
    int wst = pump(wd, drainPap(env, wmv));
    check("sub2x-pos-wide-lifo",
        wst == Abi.DONE && wlog.equals(List.of(2, 1)) && wd.r[0] == UNIT,
        "status=" + wst + " log=" + wlog);

    // Empty Haskell-finalizer list drains to unit with no head run.
    Fiber ef = freshFiber();
    MutVar emv = new MutVar(new Con.R1(HASK_INFO, NIL));
    Fiber ed = freshFiber();
    int est = pump(ed, drainPap(testEnv(), emv));
    check("sub2x-pos-empty-list", est == Abi.DONE && ed.r[0] == UNIT, "status=" + est);
  }

  // ---------------------------------------------------------- (+) idempotence + malloc

  private static void positiveIdempotentAndMalloc() {
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    LogAction a1 = new LogAction(log, 1);
    check("sub2x-pos-idem-install", installSingle(f, new Con.R1(PLAIN_INFO, mv), a1.pap())
        == Abi.RETURN, "status");
    Fiber fin = freshFiber();
    Weak.finalizeExplicit(fin, f.r[0]);
    Fiber d1 = freshFiber();
    check("sub2x-pos-idem-first", pump(d1, fin.r[0]) == Abi.DONE && log.equals(List.of(1)),
        "log=" + log);
    // Whoever wins runs the list once; every loser is a clean no-op.
    Fiber d2 = freshFiber();
    check("sub2x-pos-idem-second",
        pump(d2, drainPap(testEnv(), mv)) == Abi.DONE
            && log.equals(List.of(1)) && d2.r[0] == UNIT,
        "status log=" + log);

    // MallocPtr contents install and drain through the same fast counter.
    List<Integer> mlog = new ArrayList<>();
    Fiber mf = freshFiber();
    MutVar mmv = new MutVar(NOFIN);
    Con mallocContents = new Con.R2(MALLOC_INFO, new Con.W1(IHASH_INFO, 0x1234L), mmv);
    LogAction ma = new LogAction(mlog, 9);
    check("sub2x-pos-malloc-install",
        installSingle(mf, mallocContents, ma.pap()) == Abi.RETURN, "status");
    Fiber mfin = freshFiber();
    check("sub2x-pos-malloc-finalize",
        Weak.finalizeExplicit(mfin, mf.r[0]) == Abi.RETURN, "status");
    Fiber md = freshFiber();
    check("sub2x-pos-malloc-drain",
        pump(md, mfin.r[0]) == Abi.DONE && mlog.equals(List.of(9)) && md.r[0] == UNIT,
        "log=" + mlog);
  }

  // ---------------------------------------------------------- (-) fail closed

  private static void negativeFaults() {
    // Non-constructor cell.
    Fiber f1 = freshFiber();
    MutVar mv1 = new MutVar(new Con.W1(IHASH_INFO, 5L));
    check("sub2x-neg-noncon", pump(f1, drainPap(testEnv(), mv1)) == Abi.FAULT,
        "answered cleanly");
    // Unknown finalizer shape.
    Fiber f2 = freshFiber();
    MutVar mv2 = new MutVar(new Con.C0(IHASH_INFO));
    check("sub2x-neg-unknown", pump(f2, drainPap(testEnv(), mv2)) == Abi.FAULT,
        "answered cleanly");
    // Haskell-finalizer record with no list cell.
    Fiber f3 = freshFiber();
    MutVar mv3 = new MutVar(new Con.C0(HASK_INFO));
    check("sub2x-neg-nolist", pump(f3, drainPap(testEnv(), mv3)) == Abi.FAULT,
        "answered cleanly");
    // Cell is not a MutVar.
    Fiber f4 = freshFiber();
    Pap badCell = Pap.ofR2(
        ForeignPtrOps.DRAIN_PAP_DESC, ForeignPtrOps.DRAIN_FUN, testEnv(), UNIT, REPS_RR, 1);
    check("sub2x-neg-nonmutvar", pump(f4, badCell) == Abi.FAULT, "answered cleanly");
    // Resumed single drain with a lost environment.
    Fiber f5 = freshFiber();
    f5.pushR(UNIT);
    f5.pushContinuation(ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME);
    int st5 = ForeignPtrOps.DrainCode.CODE.run(2, f5);
    check("sub2x-neg-lostenv", st5 == Abi.FAULT, "status=" + st5);
    // Mixing refusal still declines to the worker body.
    Fiber f6 = freshFiber();
    MutVar cfinCell = new MutVar(new Con.R1(CFIN_INFO, UNIT));
    check("sub2x-neg-cfinalizers",
        installSingle(f6, new Con.R1(PLAIN_INFO, cfinCell),
            new Con.W1(IHASH_INFO, 1)) == ForeignPtrOps.FALLBACK,
        "answered");
  }

  // ---------------------------------------------------------- downcall floor pin

  /**
   * The shared-benchmark mechanism this slice measured live (Temurin 25, real
   * verifier, real helper dylib): a straight-line user leaf verifies, so the
   * warm unsafe path is the direct capture-free handle with no per-call RTS
   * protocol left to trim in-lane. These legs pin the runtime shape (not the
   * user symbol): the scalar adapter classification the bootstrap binds, and
   * the quiet-fiber post-call gate.
   */
  private static void checkDowncallFloorPinned() {
    check("sub2x-downcall-adapter-shape",
        "scalar-1".equals(FfiDowncallBootstrap.adapterShapeForTest(
            java.lang.invoke.MethodType.methodType(long.class, long.class)))
            && "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(
                java.lang.invoke.MethodType.methodType(long.class,
                    java.lang.foreign.MemorySegment.class, long.class))),
        "adapter classification moved");
    Fiber quiet = freshFiber();
    check("sub2x-downcall-postcall-quiet", MallocOps.checkPostCall(quiet) == 0,
        "quiet fiber did not clear");
    Fiber masked = freshFiber();
    masked.mask = Abi.MASKED_UNINTERRUPTIBLE;
    check("sub2x-downcall-postcall-mask",
        MallocOps.checkPostCall(masked) == 0
            && masked.mask == Abi.MASKED_UNINTERRUPTIBLE,
        "mask=" + masked.mask);
  }
}
