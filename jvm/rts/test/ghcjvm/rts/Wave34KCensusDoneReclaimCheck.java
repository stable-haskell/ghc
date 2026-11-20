// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Wave 34K: demand-driven ADR-0019 semantic {@code ThreadId} census reclamation
 * for {@code listThreads} workloads, plus the {@code elem} INDIRECTION-head fix.
 *
 * <p>Census legs (all through the real semantic pass — never a registry-only
 * listing, never host {@code System.gc}): (1) finishing fewer than {@link
 * Scheduler#DONE_CENSUS_THRESHOLD} fibers never arms {@link Weak#isPendingPass}
 * even after {@code listThreads}; (2) finishing at least threshold fibers
 * without any {@code listThreads} read never arms (zero overhead on
 * non-{@code listThreads} workloads); (3) a multi-cap scheduler never arms;
 * (4) {@code listThreads} after a silent DONE backlog arms exactly one pass,
 * and servicing it at a BLOCK boundary drops unreachable DONE fibers while
 * keeping live fibers and a DONE fiber whose {@code ThreadId} is still rooted
 * in live state; (5) the backlog resets to 0 on publish even when every DONE
 * fiber stays retained, so no re-trigger loop follows.
 *
 * <p>Elem legs: a {@code Thunk.INDIRECTION} head matches on the fast loop with
 * exact fuel parity against the direct spine, and {@code UNEVALUATED} /
 * {@code BLACKHOLE} heads refuse with {@code NO_PROGRESS} without forcing.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.Wave34KCensusDoneReclaimCheck}.
 */
public final class Wave34KCensusDoneReclaimCheck {
  private Wave34KCensusDoneReclaimCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  // ---------------------------------------------------------- census fixtures

  private static Linker programLinker() {
    try {
      return new Linker(Map.of());
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
  }

  /** A scheduler ready for real collections: program attached, weak registry reset. */
  private static Scheduler collectingScheduler(int ncaps) {
    Scheduler s = new Scheduler(ncaps);
    s.attachProgram(programLinker());
    Weak.resetForTest();
    return s;
  }

  /** Pass-gate fiber: BLOCKED with a resume descriptor (the runPass RC-2 gate). */
  private static Fiber gateFiber() {
    Fiber gate = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gate.pushInfo(Stop.frame(0, 1));
    gate.state = FiberState.BLOCKED;
    gate.next = ReEnter.frame();
    return gate;
  }

  /** Spawn n fibers and drive every one to DONE through production dispatch. */
  private static Fiber[] finishFibers(Scheduler s, int n) {
    Fiber[] ws = new Fiber[n];
    for (int i = 0; i < n; i++) {
      ws[i] = s.newFiber(0);
    }
    for (int i = 0; i < n + 8; i++) {
      s.step();
    }
    for (int i = 0; i < n; i++) {
      check("finish-done-" + n + "-" + i, ws[i].state == FiberState.DONE);
    }
    return ws;
  }

  private static boolean containsHolder(HsArray got, ThreadId holder) {
    for (int i = 0; i < got.length(); i++) {
      if (got.read(i) == holder) {
        return true;
      }
    }
    return false;
  }

  // ---------------------------------------------------------- census legs

  /** Fewer than threshold DONEs: listThreads never arms a pass. */
  private static void belowThresholdNoArm() {
    int small = Scheduler.DONE_CENSUS_THRESHOLD - 22;
    Scheduler s = collectingScheduler(1);
    finishFibers(s, small);
    // Exactly-once accounting: one unclassified DONE per finished fiber.
    check("below-count", s.unclassifiedDoneSinceCensusForTest() == small);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("below-length", got.length() == small);
    check("below-no-pass", !Weak.isPendingPass());
    check("below-count-stable", s.unclassifiedDoneSinceCensusForTest() == small);
  }

  /** Threshold DONEs with no listThreads read: zero overhead, no pass armed. */
  private static void unobservedNoArm() {
    int n = Scheduler.DONE_CENSUS_THRESHOLD + 8;
    Scheduler s = collectingScheduler(1);
    finishFibers(s, n);
    check("unobserved-count", s.unclassifiedDoneSinceCensusForTest() == n);
    check("unobserved-no-pass", !Weak.isPendingPass());
  }

  /** Multi-cap schedulers never arm (boundaries never service there). */
  private static void multiCapNoArm() {
    int n = Scheduler.DONE_CENSUS_THRESHOLD + 8;
    Scheduler s = collectingScheduler(2);
    finishFibers(s, n);
    HsArray got = ThreadObserveOps.listThreads(s);
    check("multicap-length", got.length() == n);
    check("multicap-no-pass", !Weak.isPendingPass());
  }

  /**
   * listThreads after a silent DONE backlog arms one pass; servicing it at a
   * BLOCK boundary drops unreachable DONEs, keeps the live root and the
   * rooted DONE holder, resets the backlog, and never re-triggers.
   */
  private static void observedReclaimAndReset() {
    int n = Scheduler.DONE_CENSUS_THRESHOLD + 8;
    Scheduler s = collectingScheduler(1);
    Fiber[] ws = finishFibers(s, n);
    check("reclaim-count", s.unclassifiedDoneSinceCensusForTest() == n);
    check("reclaim-quiet", !Weak.isPendingPass());
    Fiber main = s.newFiber(0);
    ThreadId holder0 = ThreadId.forFiber(ws[0]);
    main.next = ReEnter.frame();
    main.r[0] = holder0;
    HsArray before = ThreadObserveOps.listThreads(s);
    check("reclaim-before-length", before.length() == n + 1);
    check("reclaim-armed", Weak.isPendingPass());
    ThreadCensus.CollectResult res = s.serviceBlockBoundaryPass(gateFiber());
    check("reclaim-published",
        res != null && res.published() && res.pass != null && !res.pass.aborted);
    check("reclaim-consumed", !Weak.isPendingPass());
    check("reclaim-reset", s.unclassifiedDoneSinceCensusForTest() == 0);
    HsArray after = ThreadObserveOps.listThreads(s);
    check("reclaim-after-length", after.length() == 2);
    check("reclaim-rooted-kept", containsHolder(after, holder0));
    check("reclaim-rooted-canonical", ThreadId.forFiber(ws[0]) == holder0);
    check("reclaim-main-listed", containsHolder(after, ThreadId.forFiber(main)));
    check("reclaim-unrooted-dropped", !containsHolder(after, ThreadId.forFiber(ws[1])));
    HsArray again = ThreadObserveOps.listThreads(s);
    check("reclaim-no-retrigger-pass", !Weak.isPendingPass());
    check("reclaim-no-retrigger-length", again.length() == 2);
  }

  /**
   * The backlog resets on publish even when every DONE fiber stays retained
   * (rooted array keeps all holders): no infinite re-trigger loop.
   */
  private static void retainedAllResetNoLoop() {
    int n = Scheduler.DONE_CENSUS_THRESHOLD + 8;
    Scheduler s = collectingScheduler(1);
    finishFibers(s, n);
    Fiber main = s.newFiber(0);
    HsArray arr = ThreadObserveOps.listThreads(s);
    check("retained-armed", Weak.isPendingPass());
    // Root ONLY the returned array in live state; every DONE holder stays reachable.
    main.next = ReEnter.frame();
    main.r[0] = arr;
    ThreadCensus.CollectResult res = s.serviceBlockBoundaryPass(gateFiber());
    check("retained-published",
        res != null && res.published() && res.pass != null && !res.pass.aborted);
    check("retained-reset", s.unclassifiedDoneSinceCensusForTest() == 0);
    HsArray after = ThreadObserveOps.listThreads(s);
    check("retained-all-kept", after.length() == n + 1);
    check("retained-no-retrigger-pass", !Weak.isPendingPass());
    HsArray again = ThreadObserveOps.listThreads(s);
    check("retained-no-retrigger-length", again.length() == n + 1);
    check("retained-no-retrigger-pass-2", !Weak.isPendingPass());
  }

  // ---------------------------------------------------------- elem fixtures

  private static final String CONC_MODULE = "GHC.Internal.Conc.Sync";
  private static final String TYPES_MODULE = "GHC.Internal.Types";
  private static final String CLASSES_MODULE = "GHC.Internal.Classes";

  private static Info conInfo(String module, String name, int tag, byte[] reps, String[] sem) {
    return Info.constructor(module + "." + name, tag, reps, sem);
  }

  private static Info threadIdInfo() {
    return conInfo(CONC_MODULE, "ThreadId", 1, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  }

  private static Info consInfo() {
    return conInfo(TYPES_MODULE, ":", 2,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  }

  private static Info nilInfo() {
    return conInfo(TYPES_MODULE, "[]", 1, new byte[0], new String[0]);
  }

  private static Info falseInfo() {
    return conInfo(TYPES_MODULE, "False", 1, new byte[0], new String[0]);
  }

  private static Info trueInfo() {
    return conInfo(TYPES_MODULE, "True", 2, new byte[0], new String[0]);
  }

  private static Info eqDictInfo() {
    return conInfo(CLASSES_MODULE, "C:Eq", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w34k-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk() {
    return new Thunk(new ConstBody("w34k-thunk").self);
  }

  private static Thunk publishedThunk(Object value) {
    Thunk t = freshThunk();
    t.publish(value);
    return t;
  }

  private static Info eqMethodInfo(String name) {
    return Info.blockWithFormal(new ConstBody("w34k-eqfun"), 0, Abi.FUNCTION, name, 0, 2, 2, 0, 0);
  }

  private static Object canonicalDict() {
    return new Con.R2(eqDictInfo(),
        Pap.ofFunction(eqMethodInfo(ListOps.EQ_THREAD_ID_METHOD)),
        Pap.ofFunction(eqMethodInfo(CONC_MODULE + ".$fEqThreadId_$c/=")));
  }

  private static Object box(Info tidInfo, ThreadId tid) {
    return new Con.R1(tidInfo, tid);
  }

  /** Evaluated spine of boxed holders over {@code nil}, right-to-left. */
  private static Object spine(Info cons, Info tid, Object nil, ThreadId... tids) {
    Object acc = nil;
    for (int i = tids.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.R1(tid, tids[i]), acc);
    }
    return acc;
  }

  // ---------------------------------------------------------- elem legs

  /** An INDIRECTION head hits the fast loop with exact fuel parity. */
  private static void elemIndirectionHeadParity() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = new Scheduler(1);
    Fiber[] fs = new Fiber[4];
    for (int i = 0; i < fs.length; i++) {
      fs[i] = s.newFiber(0);
    }
    ThreadId[] ts = new ThreadId[fs.length];
    for (int i = 0; i < fs.length; i++) {
      ts[i] = ThreadId.forFiber(fs[i]);
    }
    Object dict = canonicalDict();
    Object list = spine(cons, tid, nil, ts);
    Object indList = publishedThunk(list);
    Object indIndList = publishedThunk(publishedThunk(list));
    ThreadId ghost = ThreadId.forFiber(s.newFiber(0));
    Fiber f = s.newFiber(0);

    // First match through the indirection: no debit, same as the direct spine.
    f.fuel = 100;
    f.r[0] = "sentinel";
    int direct = ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), list,
        cons, nilI, nil, falseCon, trueCon);
    long directFuel = f.fuel;
    Object directR0 = f.r[0];
    f.fuel = 100;
    f.r[0] = "sentinel";
    int ind = ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), indList,
        cons, nilI, nil, falseCon, trueCon);
    check("ind-head-first",
        ind == ListOps.DONE && ind == direct && f.r[0] == trueCon && f.r[0] == directR0
            && f.fuel == directFuel && f.fuel == 100);
    // Double indirection resolves through the hop loop with the same parity.
    f.fuel = 100;
    int indInd = ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), indIndList,
        cons, nilI, nil, falseCon, trueCon);
    check("ind-ind-head-first",
        indInd == ListOps.DONE && f.r[0] == trueCon && f.fuel == 100);
    // Middle match: one skipped head debits one unit on both shapes.
    f.fuel = 100;
    int directMid = ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[2]), list,
        cons, nilI, nil, falseCon, trueCon);
    long directMidFuel = f.fuel;
    f.fuel = 100;
    int indMid = ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[2]), indList,
        cons, nilI, nil, falseCon, trueCon);
    check("ind-head-middle",
        indMid == ListOps.DONE && indMid == directMid && f.r[0] == trueCon
            && f.fuel == directMidFuel && f.fuel == 98);
    // Absent element: same walk to [], same debit.
    f.fuel = 100;
    int directAbsent = ThreadObserveOps.elemThreadId(f, dict, box(tid, ghost), list,
        cons, nilI, nil, falseCon, trueCon);
    long directAbsentFuel = f.fuel;
    f.fuel = 100;
    int indAbsent = ThreadObserveOps.elemThreadId(f, dict, box(tid, ghost), indList,
        cons, nilI, nil, falseCon, trueCon);
    check("ind-head-absent",
        indAbsent == ListOps.DONE && indAbsent == directAbsent && f.r[0] == falseCon
            && f.fuel == directAbsentFuel && f.fuel == 96);
    // Nil behind the indirection: isNil still completes with False, no debit.
    f.fuel = 100;
    f.r[0] = "sentinel";
    int indNil = ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), publishedThunk(nil),
        cons, nilI, nil, falseCon, trueCon);
    check("ind-head-nil",
        indNil == ListOps.DONE && f.r[0] == falseCon && f.fuel == 100);
  }

  /** Unevaluated/black-holed heads refuse without forcing. */
  private static void elemUnevaluatedBlackholeHead() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = new Scheduler(1);
    Fiber probe = s.newFiber(0);
    ThreadId want = ThreadId.forFiber(s.newFiber(0));
    Fiber f = s.newFiber(0);

    Thunk unevaluated = freshThunk();
    f.fuel = 100;
    f.r[0] = "sentinel";
    int stuck = ThreadObserveOps.elemThreadId(f, canonicalDict(), box(tid, want), unevaluated,
        cons, nilI, nil, falseCon, trueCon);
    check("ind-head-unevaluated",
        stuck == ListOps.NO_PROGRESS && f.r[0] == "sentinel" && f.fuel == 100
            && unevaluated.stateAcquire() == Thunk.UNEVALUATED);

    Thunk blackholed = freshThunk();
    check("ind-head-claim", blackholed.tryClaimForTest());
    check("ind-head-claim-state", blackholed.stateAcquire() == Thunk.BLACKHOLE);
    f.fuel = 100;
    f.r[0] = "sentinel";
    int holed = ThreadObserveOps.elemThreadId(f, canonicalDict(), box(tid, want), blackholed,
        cons, nilI, nil, falseCon, trueCon);
    check("ind-head-blackhole",
        holed == ListOps.NO_PROGRESS && f.r[0] == "sentinel" && f.fuel == 100
            && blackholed.stateAcquire() == Thunk.BLACKHOLE);
    check("ind-head-probe-unused", probe.state == FiberState.RUNNING);
  }

  private static void run() {
    belowThresholdNoArm();
    unobservedNoArm();
    multiCapNoArm();
    observedReclaimAndReset();
    retainedAllResetNoLoop();
    elemIndirectionHeadParity();
    elemUnevaluatedBlackholeHead();
    System.out.println("wave34k-census-done-reclaim-checks " + checks);
  }

  public static void main(String[] args) {
    run();
  }
}
