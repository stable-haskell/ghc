// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Tier-1 RTS performance/defect regression probes (worker 1 slice):
 * register-bank sizing, evaluated-thunk environment release
 * ({@code INV-HEAP-002}), the allocation-free MVar reachability read
 * ({@code D-104}), and the flush foreign-wait step-cap breach ({@code D-114}).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.RtsTier1PerfCheck}. Also driven by {@link SelfCheck}.
 *
 * <p>Sections: register capacity, thunk env release, Pap sharing, MVar
 * reachability without try-read, flush breach, fiber initial capacity.
 */
public final class RtsTier1PerfCheck {
  private RtsTier1PerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      abiRegisterCapacity();
    } catch (Throwable t) {
      check("tier1-abi-ran", false, t.toString());
    }
    try {
      thunkReleasesEnv();
    } catch (Throwable t) {
      check("tier1-thunk-ran", false, t.toString());
    }
    try {
      papSharesUnchangedCaptures();
    } catch (Throwable t) {
      check("tier1-pap-ran", false, t.toString());
    }
    try {
      weakTraceMvarSkipsTryRead();
    } catch (Throwable t) {
      check("tier1-mvar-ran", false, t.toString());
    }
    try {
      flushForeignWaitBreach();
    } catch (Throwable t) {
      check("tier1-flush-ran", false, t.toString());
    }
    try {
      fiberInitialCapacity();
    } catch (Throwable t) {
      check("tier1-initcap-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void abiRegisterCapacity() {
    check("tier1-register-capacity-256", Abi.REGISTER_CAPACITY == 256,
        "REGISTER_CAPACITY=" + Abi.REGISTER_CAPACITY);
  }

  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "tier1-done", 0, 0, 0, 0);
    }
  }

  private static void thunkReleasesEnv() {
    Info info = Info.thunk(new Done(), 0, "tier1-thunk");
    Object envRef = new Object();
    Thunk t = new Thunk(info, new long[] {1L, 2L}, new Object[] {envRef});
    check("tier1-thunk-env-present-before-publish",
        t.words().length == 2 && t.refs().length == 1 && t.refs()[0] == envRef,
        "env words=" + t.words().length + " refs=" + t.refs().length);
    Object value = new Object();
    t.publish(value);
    check("tier1-thunk-releases-refs-on-publish",
        t.stateAcquire() == Thunk.INDIRECTION
            && t.payload() == value
            && t.words().length == 0
            && t.refs().length == 0,
        "state=" + t.stateAcquire() + " words=" + t.words().length
            + " refs=" + t.refs().length);

    Thunk r = new Thunk(info, new long[] {3L}, new Object[] {new Object()});
    r.publishRaise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
    check("tier1-thunk-releases-refs-on-publish-raise",
        r.stateAcquire() == Thunk.INDIRECTION
            && r.payload() instanceof Thunk.RaiseClosure
            && r.words().length == 0
            && r.refs().length == 0,
        "state=" + r.stateAcquire() + " words=" + r.words().length
            + " refs=" + r.refs().length);
  }

  private static void papSharesUnchangedCaptures() {
    Info fun = Info.blockWithFormal(new Done(), 0, Abi.FUNCTION, "tier1-pap-fun", 0, 0, 2, 0, 0);
    Pap base = Pap.ofFunction(fun);
    Pap afterWord = (Pap) base.applyWord(7L);
    check("tier1-pap-apply-word-shares-refs", afterWord.arrayRefsOrNull() == base.arrayRefsOrNull(),
        "refs shared=" + (afterWord.arrayRefsOrNull() == base.arrayRefsOrNull()));
    Object arg = new Object();
    Pap afterRef = (Pap) base.applyRef(arg);
    check("tier1-pap-apply-ref-shares-words", afterRef.arrayWordsOrNull() == base.arrayWordsOrNull(),
        "words shared=" + (afterRef.arrayWordsOrNull() == base.arrayWordsOrNull()));
    Pap afterVoid = (Pap) base.applyVoid();
    check("tier1-pap-apply-void-shares-all",
        afterVoid.arrayWordsOrNull() == base.arrayWordsOrNull()
            && afterVoid.arrayRefsOrNull() == base.arrayRefsOrNull()
            && afterVoid.argReps() == base.argReps(),
        "all shared=" + (afterVoid.arrayWordsOrNull() == base.arrayWordsOrNull()
            && afterVoid.arrayRefsOrNull() == base.arrayRefsOrNull()
            && afterVoid.argReps() == base.argReps()));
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

  private static final Info BOX_INFO =
      Info.constructor("RtsTier1PerfCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static void weakTraceMvarSkipsTryRead() throws Exception {
    List<String> trace = new ArrayList<>();
    MVar full = new MVar(trace);
    Con value = new Con.R1(BOX_INFO, "tier1-mvar-value");
    Fiber mut = fresh();
    mut.r[1] = value;
    int st = full.put(mut);
    check("tier1-mvar-setup-full", st == Abi.CONTINUE && full.isFull(),
        "status=" + st + " full=" + full.isFull());
    check("tier1-mvar-setup-traced-put", trace.contains("mvar-put"),
        "trace=" + trace);

    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(full)).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("tier1-mvar-pass-clean", !pass.aborted && pass.deaths == 0,
        "aborted=" + pass.aborted + " reason=" + pass.abortReason
            + " deaths=" + pass.deaths);
    check("tier1-mvar-no-try-read", trace.stream().noneMatch(e -> e.contains("try-read")),
        "trace=" + trace);
  }

  /**
   * OPT-11 floor: fresh fibers start at 64 slots per lane (1024 bytes
   * total), the explicit size clamps to the stack limit, and deeper
   * stacks grow on demand through {@link Fiber#reserve} with exact
   * accounting.
   */
  private static void fiberInitialCapacity() {
    Fiber fresh = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    check("tier1-initcap-fresh-64-slots", fresh.allocatedStackBytes() == 2L * 64 * 8L,
        "bytes=" + fresh.allocatedStackBytes());
    Fiber clamped = new Fiber(Abi.DEFAULT_FUEL, 16, false);
    check("tier1-initcap-clamped-to-limit", clamped.allocatedStackBytes() == 2L * 16 * 8L,
        "bytes=" + clamped.allocatedStackBytes());
    Fiber explicit = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false, 512);
    check("tier1-initcap-explicit-size", explicit.allocatedStackBytes() == 2L * 512 * 8L,
        "bytes=" + explicit.allocatedStackBytes());
    Fiber floored = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false, 8);
    check("tier1-initcap-floor-64", floored.allocatedStackBytes() == 2L * 64 * 8L,
        "bytes=" + floored.allocatedStackBytes());
    Fiber grower = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    long before = grower.allocatedStackBytes();
    boolean ok = grower.reserve(65, 0);
    check("tier1-initcap-grow-on-demand",
        ok && grower.allocatedStackBytes() == before + (128L - 64L) * 8L,
        "ok=" + ok + " bytes=" + grower.allocatedStackBytes());
    Fiber spill = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      if (!spill.reserve(1, 0)) {
        check("tier1-initcap-spill-setup", false, spill.faultMessage());
        return;
      }
      spill.pushW(i);
    }
    check("tier1-initcap-spill-setup", true, "");
    long full = spill.allocatedStackBytes();
    check("tier1-initcap-spill-quantum",
        spill.reserve(1, 0) && spill.segmentCount() == 2
            && spill.allocatedStackBytes() == full + 2L * Abi.INITIAL_STACK * 8L,
        "segments=" + spill.segmentCount() + " bytes=" + spill.allocatedStackBytes());
  }

  private static void flushForeignWaitBreach() {
    Scheduler s = new Scheduler(1);
    Fiber root = s.newFiber(0);
    Main.DriveState d = new Main.DriveState();
    Main.DriveState fd = new Main.DriveState();

    // D-114: the cap is crossed inside the foreign wait (fd.more), while
    // the outer drive's last step was idle (d.more false). The breach must
    // still fire.
    d.more = false;
    fd.more = true;
    check("tier1-flush-breach-sees-foreign-more",
        Main.flushBreach(true, d, fd, root, false, s),
        "d.more=" + d.more + " fd.more=" + fd.more);

    // Control: outer-drive flag alone still fires.
    d.more = true;
    fd.more = false;
    check("tier1-flush-breach-outer-more-control",
        Main.flushBreach(true, d, fd, root, false, s),
        "d.more=" + d.more + " fd.more=" + fd.more);

    // Control: no progress anywhere means no breach.
    d.more = false;
    fd.more = false;
    check("tier1-flush-no-breach-without-progress",
        !Main.flushBreach(true, d, fd, root, false, s),
        "d.more=" + d.more + " fd.more=" + fd.more);

    // Control: below the cap means no breach even with progress.
    d.more = true;
    check("tier1-flush-no-breach-below-cap",
        !Main.flushBreach(false, d, fd, root, false, s),
        "capped=false still breached");

    // Control: an idle run queue means no breach even with progress.
    Scheduler idle = new Scheduler(1);
    Fiber idleRoot = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("tier1-flush-no-breach-when-idle",
        !Main.flushBreach(true, d, fd, idleRoot, false, idle),
        "empty run queue still breached");
  }
}
