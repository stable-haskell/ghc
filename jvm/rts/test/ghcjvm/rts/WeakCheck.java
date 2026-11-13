// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused weak-state checks (Goal 0024, Lane B + B-fix): the five {@link Weak}
 * primop entries (create, {@code deRef}, explicit finalize, C attach with
 * dead-vs-live reporting), the key-conditioned fixed-point activation over a
 * frozen {@link RootSnapshot} (chained weaks in reverse insertion order,
 * finalizer activation, key/value cycles, joint wait/weak firing, and
 * {@code INDIRECTION} follow-without-enter both shapes), safe-point holder
 * clearing with live-reader preservation, immutable {@link WeakTrace.Death}
 * delivery roots, inbox target/sender plus handoff plus ThreadId roots, the
 * {@link Weak#DUMMY} sentinel leaf, and the fail-closed aborts (unsupported
 * values and parks, entry gate, caps) with zero deaths. The bounds-fix slice
 * adds the fail-closed pending-async supply guard, exact T-return/T+1-yield
 * trigger and hard-cap boundaries with coalescing and failure arming,
 * observed-not-refused fixed-point rounds, and pre-transition
 * edge/queue/object/wall budget breaches. The contracts slice (r2b) adds
 * exact leaf shape/field validation with snapshot-use documentation
 * (H6-field), ResumePoint-preserving trigger bounce with stale-ref clearing
 * (M1), creation kind gates with real callable actions (M2), and explicit
 * nullable/malformed edge handling with pre-staged claims (M3). The r3
 * residuals add ledger-guarded canonical key walks with budgeted death
 * selection/claims (R1), {@code Con} rejection for finalizer actions aligned
 * with {@code Apply.applyVoid} (R2), and exact known generated-module table
 * classification with separately rooted statics (R3). The r4 fix makes the
 * claim phase atomic (reserve all claim cost plus the wall deadline before
 * the first CAS; two-weak boundary) and ledger-guards the offer()-bypassing
 * scan loops (null-filled HsArray scans, Code-field reflection, Object[]
 * loops) so unbounded scans abort instead of walking unbilled.
 *
 * <p>Failing-first: on the parent base this class cannot compile
 * ({@code Weak}, {@code RootSnapshot}, and {@code WeakTrace} do not exist
 * there), so the suite is red until the helpers land. JVM-only; no native
 * builds, no GC timing, no {@code java.lang.ref} mechanism.
 */
public final class WeakCheck {
  private WeakCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final Info BOX_INFO =
      Info.constructor("WeakCheck.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("WeakCheck.Unit", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Con unit() {
    return new Con.C0(UNIT_INFO);
  }

  /** R3-R2: shared never-entered body for stock callable finalizer actions. */
  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-act", 0, 0, 1, 0, 0);

  /**
   * R3-R2: a fresh stock finalizer action. A bare function value (callable
   * {@code Pap} with no captures): admitted by the creation gate, traced as a
   * trivial leaf when its weak is live, never entered.
   */
  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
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

  private static final class FailCode extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return f.fault("entered during weak-state check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  /** H6-field probe: a recognized {@code Code} with a new unclassified field. */
  private static final class CapturingCode extends Code {
    Object captured;

    CapturingCode(Object c) {
      this.captured = c;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-state check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  /** H6-field probe: a wholly unknown kind (no typed edges). */
  private static final class UnknownWidget {
    final Object payload;

    UnknownWidget(Object p) {
      this.payload = p;
    }
  }

  /**
   * R3 probe: the exact generated-module field quartet the backend emits for
   * every module class (private final {@code infos}/{@code imports}/{@code
   * statics}/{@code cons}, instantiated through {@code (Info[], Object[],
   * Info[])}). One resume block; never entered.
   */
  private static final class GeneratedModule extends Code {
    private final Info[] infos;
    private final Info[] imports;
    private final Object[] statics;
    private final Info[] cons;

    GeneratedModule(Info[] imports, Object[] statics, Info[] cons) {
      this.imports = imports;
      this.statics = statics;
      this.cons = cons;
      this.infos =
          new Info[] {Info.block(this, 0, Abi.FUNCTION, "Gen.resume", 0, 1, 0, 0)};
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-state check");
    }

    @Override
    public Info info(int label) {
      return infos[label];
    }
  }

  /**
   * Wave 10-4 R3 probe: generated module carrying the mandatory quartet plus
   * hoisted {@code papDescriptors} and {@code papRepTemplates} metadata tables.
   */
  private static final class GeneratedPapModule extends Code {
    private final Info[] infos;
    private final Info[] imports;
    private final Object[] statics;
    private final Info[] cons;
    private final Info[] papDescriptors;
    private final byte[][] papRepTemplates;

    GeneratedPapModule(Info[] papDescriptors, byte[][] papRepTemplates) {
      this.imports = new Info[0];
      this.statics = new Object[0];
      this.cons = new Info[0];
      this.papDescriptors = papDescriptors;
      this.papRepTemplates = papRepTemplates;
      this.infos =
          new Info[] {Info.block(this, 0, Abi.FUNCTION, "GenPap.resume", 0, 1, 0, 0)};
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-state check");
    }

    @Override
    public Info info(int label) {
      return infos[label];
    }
  }

  /**
   * Wave 10-4 negative R3 probe: non-generated {@code Code} (missing the
   * mandatory quartet) carrying {@code papDescriptors} must stay fail-closed.
   */
  private static final class NonGeneratedPapCode extends Code {
    private final Info[] papDescriptors;
    private final Info self;

    NonGeneratedPapCode(Info[] papDescriptors) {
      this.papDescriptors = papDescriptors;
      this.self = Info.block(this, 0, Abi.FUNCTION, "NonGenPap.resume", 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-state check");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** R4 probe: many safe-leaf slots behind one Code field (scan bound). */
  private static final class ScanProbeCode extends Code {
    Object[] payload;

    ScanProbeCode(Object[] p) {
      this.payload = p;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-state check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  /** R3 probe: the generated quartet plus one unknown capture (must abort). */
  private static final class GeneratedPlusCapture extends Code {
    private final Info[] infos;
    private final Info[] imports;
    private final Object[] statics;
    private final Info[] cons;
    private final Object extra;

    GeneratedPlusCapture(Object[] statics, Object extra) {
      this.imports = new Info[0];
      this.statics = statics;
      this.cons = new Info[0];
      this.extra = extra;
      this.infos =
          new Info[] {Info.block(this, 0, Abi.FUNCTION, "GenPlus.resume", 0, 1, 0, 0)};
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-state check");
    }

    @Override
    public Info info(int label) {
      return infos[label];
    }
  }

  public static void main(String[] args) throws Exception {
    basicCreateDeRef();
    noFinalizerAndExplicit();
    neverEntered();
    addC();
    fixpoint();
    jointWaitWeak();
    indirection();
    aborts();
    registryTriggerAndSweep();
    registryFailureAndHardCap();
    pendingGuard();
    passRoundsObserved();
    passBudgetBounds();
    adminAndLeaves();
    stableNameLeaf();
    safeClear();
    deliveryRoots();
    inboxRoots();
    dummyLeaf();
    h6FieldLeaves();
    m1ResumeAndStale();
    m2CreationKinds();
    m3NullableAndPrestage();
    r1BudgetGates();
    r2ActionGate();
    r3GeneratedCode();
    r4CommitAtomicity();
    r4ScanBounds();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("weak-check-cases " + passed);
  }

  private static void basicCreateDeRef() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");
    Object act = act();
    int st = Weak.mk(f, key, val, act);
    check("mk.return", st == Abi.RETURN, "status=" + st);
    boolean isWeak = f.r[0] instanceof Weak;
    check("mk.wrapper", isWeak, String.valueOf(f.r[0]));
    check("mk.registry", Weak.registrySize() == 1, "size=" + Weak.registrySize());
    int d = Weak.deRef(f, f.r[0]);
    check("deref.live", d == Abi.RETURN && f.w[0] == 1 && f.r[0] == val,
        "status=" + d + " w0=" + f.w[0]);

    Fiber g = fresh();
    check("mk.null-key", Weak.mk(g, null, val, act) == Abi.FAULT, "accepted null key");
    check("mk.null-value", Weak.mk(g, key, null, act) == Abi.FAULT, "accepted null value");
    check("mk.null-action", Weak.mk(g, key, val, null) == Abi.FAULT, "accepted null action");
    check("mkNoFin.null-key", Weak.mkNoFinalizer(g, null, val) == Abi.FAULT, "accepted null key");
    check("mkNoFin.null-value", Weak.mkNoFinalizer(g, key, null) == Abi.FAULT,
        "accepted null value");
    check("deref.non-weak", Weak.deRef(g, new Object()) == Abi.FAULT, "accepted non-Weak");
    check("deref.null", Weak.deRef(g, null) == Abi.FAULT, "accepted null");
    check("finalize.non-weak", Weak.finalizeExplicit(g, "w") == Abi.FAULT, "accepted non-Weak");
    check("fault.no-insert", Weak.registrySize() == 1, "size=" + Weak.registrySize());
  }

  private static void noFinalizerAndExplicit() {
    Weak.resetForTest();
    Fiber f = fresh();
    Object key = box("k");
    Object val = box("v");
    int st = Weak.mkNoFinalizer(f, key, val);
    check("mkNoFin.return", st == Abi.RETURN && f.r[0] instanceof Weak, "status=" + st);
    Object w = f.r[0];
    int d = Weak.deRef(f, w);
    check("mkNoFin.deref", d == Abi.RETURN && f.w[0] == 1 && f.r[0] == val, "w0=" + f.w[0]);
    int fin = Weak.finalizeExplicit(f, w);
    check("finalize.no-action",
        fin == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY,
        "status=" + fin + " w0=" + f.w[0]);
    int again = Weak.finalizeExplicit(f, w);
    check("finalize.loser",
        again == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "w0=" + f.w[0]);
    int dead = Weak.deRef(f, w);
    check("deref.dead",
        dead == Abi.RETURN && f.w[0] == 0 && f.r[0] == Weak.DUMMY, "w0=" + f.w[0]);
    check("finalize.swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    Object act = act();
    Weak.mk(f, key, val, act);
    Object wa = f.r[0];
    int finA = Weak.finalizeExplicit(f, wa);
    check("finalize.action",
        finA == Abi.RETURN && f.w[0] == 1 && f.r[0] == act, "w0=" + f.w[0]);
    check("dummy.canonical", Weak.DUMMY != null && Weak.DUMMY == Weak.DUMMY, "null dummy");
  }

  private static void neverEntered() {
    Weak.resetForTest();
    Fiber f = fresh();
    FailCode c1 = new FailCode();
    FailCode c2 = new FailCode();
    FailCode c3 = new FailCode();
    Thunk k = new Thunk(Info.thunk(c1, 0, "never-k"));
    Thunk v = new Thunk(Info.thunk(c2, 0, "never-v"));
    Thunk a = new Thunk(Info.thunk(c3, 0, "never-a"));
    int st = Weak.mk(f, k, v, a);
    check("mk.stores", st == Abi.RETURN && f.r[0] instanceof Weak, "status=" + st);
    check("mk.no-enter",
        c1.calls == 0 && c2.calls == 0 && c3.calls == 0
            && k.stateAcquire() == Thunk.UNEVALUATED
            && v.stateAcquire() == Thunk.UNEVALUATED
            && a.stateAcquire() == Thunk.UNEVALUATED,
        "calls=" + c1.calls + "," + c2.calls + "," + c3.calls);
  }

  private static void addC() {
    Weak.resetForTest();
    Fiber f = fresh();
    Weak.mkNoFinalizer(f, box("k"), box("v"));
    Weak w = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    int a1 = Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("addC.live", a1 == Abi.RETURN && f.w[0] == 1, "status=" + a1 + " w0=" + f.w[0]);
    int a2 = Weak.addC(f, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("addC.second", a2 == Abi.RETURN && f.w[0] == 1, "w0=" + f.w[0]);
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(w);
    check("addC.newest-first",
        peek.size() == 2 && peek.get(0).fp == free && peek.get(1).fp == release,
        "size=" + peek.size());

    Weak.finalizeExplicit(f, w);
    int dead = Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("addC.dead", dead == Abi.RETURN && f.w[0] == 0, "w0=" + f.w[0]);
    check("addC.dead-no-prepend", Weak.peekCFinalizers(w).isEmpty(), "prepended onto death");

    Weak.mkNoFinalizer(f, box("k2"), box("v2"));
    Weak w2 = (Weak) f.r[0];
    NativeSegment seg = new NativeSegment(16);
    try {
      check("addC.unknown-token",
          Weak.addC(f, Addr.pure(0xDEADL), Addr.nullAddr(), 0L, Addr.nullAddr(), w2)
              == Abi.FAULT,
          "accepted a forged token");
      check("addC.data-fn",
          Weak.addC(f, seg.addr(0), Addr.nullAddr(), 0L, Addr.nullAddr(), w2) == Abi.FAULT,
          "accepted a data address");
      check("addC.static-fn",
          Weak.addC(f, Addr.staticBytes(new byte[] {'x'}), Addr.nullAddr(), 0L, Addr.nullAddr(), w2)
              == Abi.FAULT,
          "accepted static bytes");
      check("addC.non-addr-fn",
          Weak.addC(f, "release", Addr.nullAddr(), 0L, Addr.nullAddr(), w2) == Abi.FAULT,
          "accepted a non-Addr function");
      check("addC.non-addr-ptr",
          Weak.addC(f, release, "ptr", 0L, Addr.nullAddr(), w2) == Abi.FAULT,
          "accepted a non-Addr pointer");
      check("addC.non-addr-env",
          Weak.addC(f, release, Addr.nullAddr(), 0L, Long.valueOf(3), w2) == Abi.FAULT,
          "accepted a non-Addr env");
      check("addC.nonzero-flag",
          Weak.addC(f, release, Addr.nullAddr(), 1L, Addr.nullAddr(), w2) == Abi.FAULT,
          "accepted a two-pointer call");
      check("addC.non-weak",
          Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), new Object())
              == Abi.FAULT,
          "accepted a non-Weak target");
      check("addC.refused-no-prepend", Weak.peekCFinalizers(w2).isEmpty(), "prepended refused");
    } finally {
      seg.close();
    }

    NativeSegment mem = new NativeSegment(64);
    try {
      for (int i = 0; i < 64; i++) {
        mem.setByte(i, (byte) (i * 31 + 11));
      }
      Fiber g = fresh();
      Object act = act();
      Weak.mk(g, box("kc"), box("vc"), act);
      Weak wc = (Weak) g.r[0];
      Weak.addC(g, release, mem.addr(8), 0L, Addr.nullAddr(), wc);
      Weak.addC(g, free, mem.addr(40), 0L, Addr.nullAddr(), wc);
      DeviceErrno.set(DeviceErrno.EIO);
      int fdBefore = FdWrite.errno();
      int fin = Weak.finalizeExplicit(g, wc);
      boolean kept = true;
      for (int i = 0; i < 64; i++) {
        kept &= mem.getByte(i) == (byte) (i * 31 + 11);
      }
      check("finalize.c-noop",
          fin == Abi.RETURN && g.w[0] == 1 && g.r[0] == act && kept,
          "status=" + fin + " kept=" + kept);
      check("finalize.c-errno",
          DeviceErrno.get() == DeviceErrno.EIO && FdWrite.errno() == fdBefore,
          "an errno channel moved");
      DeviceErrno.set(0);
    } finally {
      mem.close();
    }
  }

  private static void fixpoint() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    Object k = box("k");
    Object v = box("v");
    Weak.mk(mut, k, v, act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("fix.live-key", !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    int d = Weak.deRef(mut, w);
    check("fix.live-deref", d == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == v,
        "w0=" + mut.w[0]);

    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("fix.dead-key", !dead.aborted && dead.deaths == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    int dd = Weak.deRef(mut, w);
    check("fix.dead-deref",
        dd == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY, "w0=" + mut.w[0]);
    check("fix.swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    Weak.resetForTest();
    Object k1 = box("k1");
    Object k2 = box("k2");
    Object v2 = box("v2");
    Object v3 = box("v3");
    Weak.mk(mut, v2, v3, act());
    Weak w3 = (Weak) mut.r[0];
    Weak.mk(mut, k2, v2, act());
    Weak w2 = (Weak) mut.r[0];
    Weak.mk(mut, k1, k2, act());
    check("fix.chain-built", Weak.registrySize() == 3, "size=" + Weak.registrySize());
    RootSnapshot chainSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k1)).build();
    WeakTrace.PassResult chain = WeakTrace.runPass(parked, chainSnap);
    check("fix.chain-rounds", !chain.aborted && chain.rounds == 4,
        "aborted=" + chain.aborted + " rounds=" + chain.rounds);
    check("fix.chain-live", chain.deaths == 0, "deaths=" + chain.deaths);
    Fiber probe = fresh();
    check("fix.chain-w2", Weak.deRef(probe, w2) == Abi.RETURN && probe.w[0] == 1, "missed v2");
    check("fix.chain-w3", Weak.deRef(probe, w3) == Abi.RETURN && probe.w[0] == 1, "missed v3");

    Weak.resetForTest();
    MutVar ka = new MutVar(null);
    MutVar va = new MutVar(null);
    ka.write(va);
    va.write(ka);
    Weak.mk(mut, ka, va, act());
    Weak wc = (Weak) mut.r[0];
    RootSnapshot cycSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult cyc = WeakTrace.runPass(parked, cycSnap);
    check("fix.cycle-dies", !cyc.aborted && cyc.deaths == 1, "deaths=" + cyc.deaths);
    check("fix.cycle-deref",
        Weak.deRef(probe, wc) == Abi.RETURN && probe.w[0] == 0, "w0=" + probe.w[0]);

    Weak.resetForTest();
    Object fk = box("fk");
    Object fv = box("fv");
    Object fin = act();
    Object fv2 = box("fv2");
    Weak.mk(mut, fk, fv, fin);
    Weak.mk(mut, fin, fv2, act());
    Weak wOnFin = (Weak) mut.r[0];
    RootSnapshot finSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(fk)).build();
    WeakTrace.PassResult finPass = WeakTrace.runPass(parked, finSnap);
    check("fix.finalizer-activated", !finPass.aborted && finPass.deaths == 0,
        "aborted=" + finPass.aborted + " deaths=" + finPass.deaths);
    check("fix.finalizer-weak-live",
        Weak.deRef(probe, wOnFin) == Abi.RETURN && probe.w[0] == 1, "finalizer unmarked");
  }

  private static void jointWaitWeak() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar m = new MVar();
    Fiber q = parkOn(m);
    Object k = box("k");
    if (!q.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    q.pushR(k);
    Object v = box("v");
    Weak.mk(mut, k, v, act());
    Weak w = (Weak) mut.r[0];

    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(q).statics(List.of(m)).build();
    check("wait.park-class",
        liveSnap.fibers().get(0).park == RootSnapshot.ParkClass.CONDITIONAL,
        String.valueOf(liveSnap.fibers().get(0).park));
    WeakTrace.PassResult live = WeakTrace.runPass(q, liveSnap);
    check("wait.fires", !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    Fiber probe = fresh();
    check("wait.key-live",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1, "w0=" + probe.w[0]);

    RootSnapshot coldSnap = new RootSnapshot.Builder().addFiber(q).build();
    WeakTrace.PassResult cold = WeakTrace.runPass(q, coldSnap);
    check("wait.cold-dies", !cold.aborted && cold.deaths == 1, "deaths=" + cold.deaths);
    check("wait.cold-deref",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 0, "w0=" + probe.w[0]);
  }

  private static void indirection() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    FailCode body = new FailCode();
    Thunk t = new Thunk(Info.thunk(body, 0, "indir"));
    Object p = box("p");
    t.publish(p);
    Object v = box("v");
    Weak.mk(mut, p, v, act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(t)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    Fiber probe = fresh();
    check("indir.followed",
        !live.aborted && live.deaths == 0 && body.calls == 0
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + live.aborted + " calls=" + body.calls);
    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("indir.unrooted-dies", !dead.aborted && dead.deaths == 1,
        "deaths=" + dead.deaths);

    // Reverse shape (canonical key): the KEY is the settled thunk while only
    // its PAYLOAD is rooted. Same Haskell value, so the weak must NOT die.
    Weak.resetForTest();
    FailCode rbody = new FailCode();
    Thunk rt = new Thunk(Info.thunk(rbody, 0, "indir-rev"));
    Object rp = box("rp");
    rt.publish(rp);
    Object rv = box("rv");
    Object ra = act();
    Weak.mk(mut, rt, rv, ra);
    Weak rw = (Weak) mut.r[0];
    RootSnapshot revSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(rp)).build();
    WeakTrace.PassResult rev = WeakTrace.runPass(parked, revSnap);
    check("indir.reverse-kept",
        !rev.aborted && rev.deaths == 0 && rbody.calls == 0
            && Weak.deRef(probe, rw) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + rev.aborted + " deaths=" + rev.deaths + " calls=" + rbody.calls);
    // Chained settle: key -> mid -> payload, only payload rooted, still live.
    Weak.resetForTest();
    Thunk mid = new Thunk(Info.thunk(new FailCode(), 0, "indir-mid"));
    mid.publish(rp);
    Thunk top = new Thunk(Info.thunk(new FailCode(), 0, "indir-top"));
    top.publish(mid);
    Weak.mk(mut, top, rv, ra);
    Weak cw = (Weak) mut.r[0];
    RootSnapshot chainSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(rp)).build();
    WeakTrace.PassResult chain = WeakTrace.runPass(parked, chainSnap);
    check("indir.chain-kept",
        !chain.aborted && chain.deaths == 0
            && Weak.deRef(probe, cw) == Abi.RETURN && probe.w[0] == 1,
        "deaths=" + chain.deaths);
  }

  private static void aborts() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();

    Object dk = box("dk");
    Weak.mk(mut, dk, box("dv"), act());
    Weak w = (Weak) mut.r[0];
    FailCode body = new FailCode();
    MutVar holdsThunk = new MutVar(new Thunk(Info.thunk(body, 0, "u")));
    RootSnapshot thunkSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(holdsThunk)).build();
    WeakTrace.PassResult thunkPass = WeakTrace.runPass(parked, thunkSnap);
    check("abort.thunk", thunkPass.aborted && thunkPass.deaths == 0,
        "aborted=" + thunkPass.aborted + " deaths=" + thunkPass.deaths);
    check("abort.thunk-zero-death",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1 && body.calls == 0,
        "w0=" + probe.w[0] + " calls=" + body.calls);
    check("abort.arms-cap", Weak.lastPassFailed(), "pass failure not recorded");

    RootSnapshot apSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(new ApStack(List.of()))).build();
    WeakTrace.PassResult apPass = WeakTrace.runPass(parked, apSnap);
    check("abort.apstack", apPass.aborted && apPass.deaths == 0, "deaths=" + apPass.deaths);

    RootSnapshot arrSnap =
        new RootSnapshot.Builder()
            .addFiber(parked)
            .statics(List.of(new MutVar(new Object[] {box("x")})))
            .build();
    WeakTrace.PassResult arrPass = WeakTrace.runPass(parked, arrSnap);
    check("abort.array", arrPass.aborted && arrPass.deaths == 0, "deaths=" + arrPass.deaths);

    Fiber txnFiber = fresh();
    txnFiber.currentTxn = new StmTxn(new ArrayList<>());
    RootSnapshot txnSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(txnFiber).build();
    WeakTrace.PassResult txnPass = WeakTrace.runPass(parked, txnSnap);
    check("abort.txn", txnPass.aborted && txnPass.deaths == 0, "deaths=" + txnPass.deaths);

    Fiber badPark = fresh();
    badPark.state = FiberState.BLOCKED;
    boolean blocked = false;
    try {
      new RootSnapshot.Builder().addFiber(badPark).build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      blocked = true;
    }
    check("abort.unclassified-park", blocked, "snapshot built over an unclassified park");

    Weak.resetForTest();
    Object gk = box("gk");
    Weak.mk(mut, gk, box("gv"), act());
    Weak wg = (Weak) mut.r[0];
    Fiber done = fresh();
    if (!done.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    done.pushR(gk);
    done.state = FiberState.DONE;
    RootSnapshot doneSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(done).build();
    WeakTrace.PassResult donePass = WeakTrace.runPass(parked, doneSnap);
    check("abort.done-skipped", !donePass.aborted && donePass.deaths == 1,
        "aborted=" + donePass.aborted + " deaths=" + donePass.deaths);
    check("abort.done-deref",
        Weak.deRef(probe, wg) == Abi.RETURN && probe.w[0] == 0, "w0=" + probe.w[0]);

    RootSnapshot emptySnap = new RootSnapshot.Builder().addFiber(parked).build();
    boolean refusedRunning = false;
    try {
      WeakTrace.runPass(fresh(), emptySnap);
    } catch (IllegalStateException e) {
      refusedRunning = e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    check("abort.entry-running", refusedRunning, "pass entered off BLOCK");
    Fiber badNext = fresh();
    badNext.state = FiberState.BLOCKED;
    badNext.next = Info.block(new FailCode(), 0, Abi.FUNCTION, "not-resume", 0, 0, 0, 0);
    boolean refusedNext = false;
    try {
      WeakTrace.runPass(badNext, emptySnap);
    } catch (IllegalStateException e) {
      refusedNext = e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    check("abort.entry-resume", refusedNext, "pass entered without a ResumePoint");
  }

  private static void registryTriggerAndSweep() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    mut.next = ReEnter.frame();
    boolean preOk = true;
    for (int i = 1; i <= 255; i++) {
      int st = Weak.mk(mut, box("k" + i), box("v" + i), act());
      preOk &= st == Abi.RETURN;
    }
    check("reg.pre-threshold",
        preOk && Weak.registrySize() == 255 && !Weak.isPendingPass(),
        "size=" + Weak.registrySize() + " pending=" + Weak.isPendingPass());
    int atT = Weak.mk(mut, box("kT"), box("vT"), act());
    check("reg.boundary-return",
        atT == Abi.RETURN && Weak.registrySize() == 256 && !Weak.isPendingPass(),
        "status=" + atT + " size=" + Weak.registrySize());
    int pastT = Weak.mk(mut, box("kT1"), box("vT1"), act());
    check("reg.boundary-yield",
        pastT == Abi.YIELD && mut.next != null && mut.r[0] instanceof Weak
            && Weak.registrySize() == 257 && Weak.isPendingPass(),
        "status=" + pastT + " size=" + Weak.registrySize());
    boolean coOk = true;
    for (int i = 258; i <= 300; i++) {
      int st = Weak.mk(mut, box("k" + i), box("v" + i), act());
      coOk &= st == Abi.YIELD && mut.r[0] instanceof Weak;
    }
    check("reg.coalesced",
        coOk && Weak.isPendingPass() && Weak.registrySize() == 300,
        "size=" + Weak.registrySize() + " pending=" + Weak.isPendingPass());
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("reg.mass-death", !pass.aborted && pass.deaths == 300 && Weak.registrySize() == 0,
        "aborted=" + pass.aborted + " deaths=" + pass.deaths + " size=" + Weak.registrySize());
    check("reg.pending-cleared", !Weak.isPendingPass() && !Weak.lastPassFailed(),
        "pass bookkeeping stuck");
    int after = Weak.mk(mut, box("kN"), box("vN"), act());
    check("reg.post-pass-return", after == Abi.RETURN && Weak.registrySize() == 1,
        "status=" + after + " size=" + Weak.registrySize());
  }

  private static void registryFailureAndHardCap() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    Object dk = box("dk");
    Weak.mk(mut, dk, box("dv"), act());
    Weak w = (Weak) mut.r[0];
    FailCode body = new FailCode();
    MutVar holdsThunk = new MutVar(new Thunk(Info.thunk(body, 0, "u")));
    RootSnapshot badSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(holdsThunk)).build();
    WeakTrace.PassResult bad = WeakTrace.runPass(parked, badSnap);
    check("cap.failure-arms",
        bad.aborted && bad.deaths == 0 && Weak.lastPassFailed()
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + bad.aborted + " deaths=" + bad.deaths);
    while (Weak.registrySize() < Weak.HARD_CAP) {
      int n = Weak.registrySize();
      Weak.mk(mut, box("fk" + n), box("fv" + n), act());
    }
    check("cap.filled", Weak.registrySize() == Weak.HARD_CAP,
        "size=" + Weak.registrySize());
    Object before = mut.r[0];
    int refused = Weak.mk(mut, box("over"), box("over"), act());
    check("cap.refuses-after-failure",
        refused == Abi.FAULT && Weak.registrySize() == Weak.HARD_CAP && mut.r[0] == before,
        "status=" + refused + " size=" + Weak.registrySize());
    check("cap.stays-armed", Weak.lastPassFailed(), "refusal disarmed the cap");

    Weak.resetForTest();
    Fiber big = fresh();
    big.next = ReEnter.frame();
    ArrayList<Object> keys = new ArrayList<>();
    for (int i = 0; i < 9000; i++) {
      Object k = box("hk" + i);
      keys.add(k);
      Weak.mk(big, k, box("hv" + i), act());
    }
    Fiber parked2 = parkOn(new MVar());
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked2).statics(keys).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked2, liveSnap);
    check("cap.live-baseline",
        !live.aborted && live.deaths == 0 && Weak.registrySize() == 9000,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    boolean capOk = true;
    while (Weak.registrySize() < Weak.HARD_CAP) {
      int st = Weak.mk(big, box("ck"), box("cv"), act());
      capOk &= st == Abi.RETURN;
    }
    check("cap.boundary-return",
        capOk && Weak.registrySize() == Weak.HARD_CAP,
        "size=" + Weak.registrySize());
    int pastCap = Weak.mk(big, box("ckX"), box("cvX"), act());
    check("cap.boundary-yield",
        pastCap == Abi.YIELD && Weak.registrySize() == Weak.HARD_CAP + 1
            && Weak.isPendingPass(),
        "status=" + pastCap + " size=" + Weak.registrySize());
  }

  private static void pendingGuard() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    Object k = box("hk");
    HsException ex = new HsException(HsException.USER, k);
    Fiber async = fresh();
    async.enqueueAsync(new AsyncReq(7L, ex, "weak-h5-probe"));
    check("pending.queued", async.pendingAsyncCount() == 1,
        "count=" + async.pendingAsyncCount());
    boolean failed = false;
    try {
      new RootSnapshot.Builder().addFiber(parked).addFiber(async).build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      failed = e.getMessage() != null && e.getMessage().contains("pending-async");
    }
    check("pending.absent-fails", failed,
        "snapshot built over an under-supplied pending queue");
    Weak.mk(mut, k, box("hv"), act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot snap = new RootSnapshot.Builder()
        .addFiber(parked).addFiber(async).pendingExceptions(async, List.of(ex)).build();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    check("pending.complete-keeps",
        !pr.aborted && pr.deaths == 0
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + pr.aborted + " deaths=" + pr.deaths);
  }

  private static void passRoundsObserved() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    int n = 1100;
    Object[] node = new Object[n + 1];
    node[0] = box("node0");
    for (int i = 1; i <= n; i++) {
      node[i] = box("node" + i);
    }
    // Reverse insertion order: each round activates exactly one weak, so the
    // fixed point needs n + 1 observed rounds (past the old 1024 refusal).
    Weak firstW = null;
    Weak lastW = null;
    for (int i = n; i >= 1; i--) {
      Weak.mk(mut, node[i - 1], node[i], act());
      Weak w = (Weak) mut.r[0];
      if (i == 1) {
        firstW = w;
      }
      if (i == n) {
        lastW = w;
      }
    }
    check("rounds.built", Weak.registrySize() == n, "size=" + Weak.registrySize());
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(node[0])).build();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    check("rounds.observed", !pr.aborted && pr.rounds == n + 1 && pr.deaths == 0,
        "aborted=" + pr.aborted + " rounds=" + pr.rounds + " deaths=" + pr.deaths);
    check("rounds.chain-live",
        Weak.deRef(probe, firstW) == Abi.RETURN && probe.w[0] == 1
            && Weak.deRef(probe, lastW) == Abi.RETURN && probe.w[0] == 1,
        "chain ends unmarked");
  }

  private static void passBudgetBounds() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    Object k = box("k");
    Weak.mk(mut, k, box("v"), act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    long future = System.nanoTime() + 60_000_000_000L;
    WeakTrace.PassResult noObj =
        WeakTrace.runPass(parked, snap, new WeakTrace.Budget(0, 1_000_000L, 1_000_000, future));
    check("bound.object-aborts", noObj.aborted && noObj.deaths == 0,
        "aborted=" + noObj.aborted + " deaths=" + noObj.deaths);
    WeakTrace.PassResult noEdge =
        WeakTrace.runPass(parked, snap, new WeakTrace.Budget(1_000_000L, 0, 1_000_000, future));
    check("bound.edge-aborts", noEdge.aborted && noEdge.deaths == 0,
        "aborted=" + noEdge.aborted + " deaths=" + noEdge.deaths);
    WeakTrace.PassResult noQueue =
        WeakTrace.runPass(parked, snap, new WeakTrace.Budget(1_000_000L, 1_000_000L, 0, future));
    check("bound.queue-aborts", noQueue.aborted && noQueue.deaths == 0,
        "aborted=" + noQueue.aborted + " deaths=" + noQueue.deaths);
    WeakTrace.PassResult noWall = WeakTrace.runPass(
        parked, snap, new WeakTrace.Budget(1_000_000L, 1_000_000L, 1_000_000,
            System.nanoTime() - 1));
    check("bound.wall-aborts", noWall.aborted && noWall.deaths == 0,
        "aborted=" + noWall.aborted + " deaths=" + noWall.deaths);
    check("bound.zero-death",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1, "w0=" + probe.w[0]);
    check("bound.arms-cap", Weak.lastPassFailed(), "breach did not record failure");
  }

  private static void adminAndLeaves() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();

    boolean noRef = true;
    for (var field : Weak.class.getDeclaredFields()) {
      if (field.getType() == java.lang.ref.WeakReference.class) {
        noRef = false;
      }
    }
    check("admin.no-weakref", noRef, "semantic WeakReference in Weak");

    Object sk = box("sk");
    Weak.mk(mut, sk, box("sv"), act());
    Weak wSpark = (Weak) mut.r[0];
    RootSnapshot sparkSnap =
        new RootSnapshot.Builder().addFiber(parked).sparks(List.of(sk)).build();
    WeakTrace.PassResult sparkPass = WeakTrace.runPass(parked, sparkSnap);
    check("admin.sparks-weak", !sparkPass.aborted && sparkPass.deaths == 1,
        "deaths=" + sparkPass.deaths);
    check("admin.sparks-deref",
        Weak.deRef(probe, wSpark) == Abi.RETURN && probe.w[0] == 0, "w0=" + probe.w[0]);

    Weak.resetForTest();
    Object pk = box("pk");
    StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(pk);
    try {
      Weak.mk(mut, pk, box("pv"), act());
      Weak wStable = (Weak) mut.r[0];
      RootSnapshot stableSnap =
          new RootSnapshot.Builder().addFiber(parked).stablePtrs(List.of(sp)).build();
      WeakTrace.PassResult stablePass = WeakTrace.runPass(parked, stableSnap);
      check("admin.stableptr-root", !stablePass.aborted && stablePass.deaths == 0,
          "deaths=" + stablePass.deaths);
      check("admin.stableptr-deref",
          Weak.deRef(probe, wStable) == Abi.RETURN && probe.w[0] == 1, "w0=" + probe.w[0]);
    } finally {
      StableTable.RUNTIME.free(sp.id);
    }

    Weak.resetForTest();
    Object ck = box("ck");
    Weak.mk(mut, ck, box("cv"), act());
    RootSnapshot cafSnap =
        new RootSnapshot.Builder().addFiber(parked).cafs(List.of(ck)).build();
    check("admin.caf-root",
        WeakTrace.runPass(parked, cafSnap).deaths == 0, "caf referent unmarked");
    RootSnapshot rtsSnap =
        new RootSnapshot.Builder().addFiber(parked).rtsRoots(List.of(ck)).build();
    check("admin.rts-root",
        WeakTrace.runPass(parked, rtsSnap).deaths == 0, "rts referent unmarked");
    RootSnapshot natSnap =
        new RootSnapshot.Builder().addFiber(parked).nativeFrames(List.of(ck)).build();
    check("admin.native-root",
        WeakTrace.runPass(parked, natSnap).deaths == 0, "native referent unmarked");

    Weak.resetForTest();
    Object pp = box("pp");
    HsException throwEx = new HsException(HsException.USER, pp);
    Weak.mk(mut, pp, box("pv"), act());
    Fiber throwTarget = fresh();
    Fiber throwSender = fresh();
    MessageThrowTo throwMsg = new MessageThrowTo(throwTarget, throwSender, throwEx, true);
    RootSnapshot inboxSnap = new RootSnapshot.Builder()
        .addFiber(parked)
        .addFiber(throwTarget)
        .addFiber(throwSender)
        .inbox(List.of(throwMsg))
        .build();
    check("admin.inbox-payload",
        WeakTrace.runPass(parked, inboxSnap).deaths == 0, "inbox payload unmarked");

    Weak.resetForTest();
    Object mv = box("mv");
    MVar full = new MVar();
    Fiber producer = fresh();
    producer.r[1] = mv;
    full.tryPut(producer);
    Weak.mk(mut, mv, box("v"), act());
    RootSnapshot mvarSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(full)).build();
    check("leaf.mvar-full",
        WeakTrace.runPass(parked, mvarSnap).deaths == 0, "full MVar value unmarked");

    Weak.resetForTest();
    Object tv = box("tv");
    TVar tvar = new TVar(tv, new ArrayList<>());
    Weak.mk(mut, tv, box("v"), act());
    RootSnapshot tvarSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(tvar)).build();
    check("leaf.tvar",
        WeakTrace.runPass(parked, tvarSnap).deaths == 0, "TVar value unmarked");

    Weak.resetForTest();
    Object hv = box("hv");
    HsArray arr = HsArray.newFilled(2, hv);
    Weak.mk(mut, hv, box("v"), act());
    RootSnapshot arrSnapL =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(arr)).build();
    check("leaf.hsarray",
        WeakTrace.runPass(parked, arrSnapL).deaths == 0, "array element unmarked");

    Weak.resetForTest();
    Object pv = box("pv");
    FailCode fnBody = new FailCode();
    Info funInfo = Info.blockWithFormal(fnBody, 0, Abi.FUNCTION, "papfn", 0, 1, 2, 0, 0);
    Pap base = Pap.ofFunction(funInfo);
    Object pap = base.applyRef(pv);
    Weak.mk(mut, pv, box("v"), act());
    RootSnapshot papSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(pap)).build();
    check("leaf.pap",
        WeakTrace.runPass(parked, papSnap).deaths == 0 && fnBody.calls == 0,
        "pap ref unmarked or entered");

    Weak.resetForTest();
    Object n1 = box("n1");
    Object n2 = box("n2");
    Info nInfo = Info.constructor(
        "WeakCheck.N", 1, new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_INT});
    Con conn = Con.make(nInfo, new long[] {7L}, new Object[] {n1, n2});
    Weak.mk(mut, n1, box("v"), act());
    Weak.mk(mut, n2, box("v"), act());
    RootSnapshot connSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(conn)).build();
    check("leaf.conn",
        WeakTrace.runPass(parked, connSnap).deaths == 0, "ConN refs unmarked");

    Weak.resetForTest();
    Object sv = box("sv");
    ApStack.FrameSnap fsnap =
        new ApStack.FrameSnap(Stop.frame(0, 1), new long[0], new Object[] {sv});
    Weak.mk(mut, sv, box("v"), act());
    RootSnapshot fsnapSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(fsnap)).build();
    check("leaf.framesnap",
        WeakTrace.runPass(parked, fsnapSnap).deaths == 0, "FrameSnap ref unmarked");

    Weak.resetForTest();
    Object rp = box("rp");
    Thunk raiser = new Thunk(Info.thunk(new FailCode(), 0, "rz"));
    raiser.publishRaise(new HsException(HsException.USER, rp));
    Weak.mk(mut, rp, box("v"), act());
    RootSnapshot raiseSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(raiser)).build();
    check("leaf.raise-closure",
        WeakTrace.runPass(parked, raiseSnap).deaths == 0, "raise payload unmarked");

    Weak.resetForTest();
    Object pend = box("pend");
    Fiber asyncFiber = fresh();
    HsException pendEx = new HsException(HsException.USER, pend);
    asyncFiber.deferredAsync = new AsyncReq(1L, pendEx, "test");
    Weak.mk(mut, pend, box("v"), act());
    RootSnapshot asyncSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(asyncFiber).build();
    check("leaf.deferred-async",
        WeakTrace.runPass(parked, asyncSnap).deaths == 0, "deferred payload unmarked");

    Weak.resetForTest();
    Object rv = box("rv");
    Fiber raisedFiber = fresh();
    raisedFiber.raise(new HsException(HsException.USER, rv));
    Weak.mk(mut, rv, box("v"), act());
    RootSnapshot raisedSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(raisedFiber).build();
    check("leaf.raised",
        WeakTrace.runPass(parked, raisedSnap).deaths == 0, "raised payload unmarked");

    Weak.resetForTest();
    Object exh = box("exh");
    Fiber pendFiber = fresh();
    HsException pendEx2 = new HsException(HsException.USER, exh);
    Weak.mk(mut, exh, box("v"), act());
    RootSnapshot pendSnap =
        new RootSnapshot.Builder()
            .addFiber(parked)
            .addFiber(pendFiber)
            .pendingExceptions(pendFiber, List.of(pendEx2))
            .build();
    check("leaf.pending-supply",
        WeakTrace.runPass(parked, pendSnap).deaths == 0, "supplied pending unmarked");

    RootSnapshot bareSnap =
        new RootSnapshot.Builder()
            .addFiber(parked)
            .statics(List.of(
                new ByteArray(8),
                Addr.nullAddr(),
                Addr.pure(9L),
                Addr.staticBytes(new byte[] {'q'}),
                unit(),
                "leaf",
                Long.valueOf(11)))
            .build();
    check("leaf.bare",
        !WeakTrace.runPass(parked, bareSnap).aborted, "bare leaves aborted the pass");
    NativeSegment leafSeg = new NativeSegment(16);
    try {
      RootSnapshot natAddrSnap =
          new RootSnapshot.Builder().addFiber(parked).statics(List.of(leafSeg.addr(0))).build();
      check("leaf.native-addr",
          !WeakTrace.runPass(parked, natAddrSnap).aborted, "native addr aborted the pass");
    } finally {
      leafSeg.close();
    }
  }

  /**
   * D-049: a directly rooted {@code StableName} carrier is a semantic
   * leaf, never an abort. The name must not retain its referent (only
   * {@code StablePtr} roots retain), so a weak keyed on the referent
   * still dies exactly once while the pass completes cleanly. The
   * table entry itself is not freed here: names have no free path in
   * this tree (death cleanup is deferred), and the entry is keyed by
   * the dead referent, so it cannot poison later passes.
   */
  private static void stableNameLeaf() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object target = box("sn-target");
    StableTable.StableName sn = StableTable.RUNTIME.mkName(target);
    Weak.mk(mut, target, box("sn-val"), act());
    RootSnapshot snap = new RootSnapshot.Builder()
        .addFiber(parked)
        .rtsRoots(List.of((Object) sn))
        .build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("stablename.leaf-no-abort", !pass.aborted, "reason=" + pass.abortReason);
    check("stablename.leaf-no-edge", pass.deaths == 1, "deaths=" + pass.deaths);
  }

  private static Object readField(Object o, String name) throws Exception {
    var f = Weak.class.getDeclaredField(name);
    f.setAccessible(true);
    return f.get(o);
  }

  private static void safeClear() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    Object k = box("k");
    Object v = box("v");
    Object a = act();
    Weak.mk(mut, k, v, a);
    Weak w = (Weak) mut.r[0];
    RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    check("clear.pass-death", !pr.aborted && pr.deaths == 1, "deaths=" + pr.deaths);
    // Haskell retains the wrapper here on purpose: the holder must not pin it.
    check("clear.key-nulled", readField(w, "key") == null, "key retained");
    check("clear.value-nulled", readField(w, "value") == null, "value retained");
    check("clear.action-nulled", readField(w, "action") == null, "action retained");
    int d = Weak.deRef(probe, w);
    check("clear.dead-deref",
        d == Abi.RETURN && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY,
        "w0=" + probe.w[0]);

    Weak.resetForTest();
    Object lk = box("lk");
    Object lv = box("lv");
    Object la = act();
    Weak.mk(mut, lk, lv, la);
    Weak lw = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(lk)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    int dl = Weak.deRef(probe, lw);
    check("clear.live-kept",
        !live.aborted && live.deaths == 0 && dl == Abi.RETURN && probe.w[0] == 1
            && probe.r[0] == lv && readField(lw, "key") == lk
            && readField(lw, "value") == lv && readField(lw, "action") == la,
        "live triple disturbed");

    Weak.resetForTest();
    Weak.mk(mut, box("ek"), box("ev"), act());
    Weak ew = (Weak) mut.r[0];
    Fiber ef = fresh();
    int fin = Weak.finalizeExplicit(ef, ew);
    check("clear.explicit-clears",
        fin == Abi.RETURN && ef.w[0] == 1 && readField(ew, "key") == null
            && readField(ew, "value") == null && readField(ew, "action") == null,
        "explicit winner retained");
  }

  private static void deliveryRoots() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object k = box("k");
    Object v = box("v");
    Object a = act();
    Weak.mk(mut, k, v, a);
    Weak w = (Weak) mut.r[0];
    Addr rel = LibdwDisabled.poolReleaseAddress();
    Weak.addC(mut, rel, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    check("death.count", !pr.aborted && pr.deaths == 1, "deaths=" + pr.deaths);
    check("death.records", pr.deathRecords.size() == 1, "size=" + pr.deathRecords.size());
    WeakTrace.Death rec = pr.deathRecords.get(0);
    check("death.triple",
        rec.weak == w && rec.key == k && rec.value == v && rec.action == a,
        "frozen triple mismatch");
    check("death.c-backing",
        rec.cFinalizers.size() == 1 && rec.cFinalizers.get(0).fp == rel,
        "size=" + rec.cFinalizers.size());
    boolean immutable;
    try {
      pr.deathRecords.add(rec);
      immutable = false;
    } catch (UnsupportedOperationException e) {
      immutable = true;
    }
    check("death.immutable", immutable, "delivery list mutable");
    boolean cImmutable;
    try {
      rec.cFinalizers.clear();
      cImmutable = false;
    } catch (UnsupportedOperationException e) {
      cImmutable = true;
    }
    check("death.c-immutable", cImmutable, "C list mutable");
    check("death.swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());

    RootSnapshot emptySnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult empty = WeakTrace.runPass(parked, emptySnap);
    check("death.empty", !empty.aborted && empty.deaths == 0
        && empty.deathRecords.isEmpty(), "deaths=" + empty.deaths);
  }

  private static void inboxRoots() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar m = new MVar();
    Fiber q = parkOn(m);
    Object k = box("k");
    if (!q.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    q.pushR(k);
    Weak.mk(mut, k, box("v"), act());
    Weak w = (Weak) mut.r[0];
    Message wake = new MessageWakeup(q, q.waitToken);
    RootSnapshot wakeSnap =
        new RootSnapshot.Builder().addFiber(q).inbox(List.of(wake)).build();
    WeakTrace.PassResult woken = WeakTrace.runPass(q, wakeSnap);
    check("inbox.wakeup-target",
        !woken.aborted && woken.deaths == 0
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "deaths=" + woken.deaths);

    Weak.resetForTest();
    Fiber sender = fresh();
    Fiber target = parkOn(new MVar());
    Object sk = box("sk");
    if (!sender.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    sender.pushR(sk);
    Weak.mk(mut, sk, box("sv"), act());
    Weak sw = (Weak) mut.r[0];
    HsException tex = new HsException(HsException.USER, box("tx"));
    Message th = new MessageThrowTo(target, sender, tex, true);
    RootSnapshot thSnap = new RootSnapshot.Builder()
        .addFiber(target).addFiber(sender).inbox(List.of(th)).build();
    WeakTrace.PassResult thrown = WeakTrace.runPass(target, thSnap);
    check("inbox.throwto-sender",
        !thrown.aborted && thrown.deaths == 0
            && Weak.deRef(probe, sw) == Abi.RETURN && probe.w[0] == 1,
        "deaths=" + thrown.deaths);

    Weak.resetForTest();
    MVar hm = new MVar();
    Fiber hq = parkOn(hm);
    Object hk = box("hk");
    hq.r[0] = hk;
    Weak.mk(mut, hk, box("hv"), act());
    Weak hw = (Weak) mut.r[0];
    Message ho = new MessageHandOffComplete(hq, hq.waitToken, Integer.valueOf(0));
    RootSnapshot hoSnap =
        new RootSnapshot.Builder().addFiber(hq).inbox(List.of(ho)).build();
    WeakTrace.PassResult handed = WeakTrace.runPass(hq, hoSnap);
    check("inbox.handoff",
        !handed.aborted && handed.deaths == 0
            && Weak.deRef(probe, hw) == Abi.RETURN && probe.w[0] == 1,
        "deaths=" + handed.deaths);

    Weak.resetForTest();
    MVar tm = new MVar();
    Fiber tq = parkOn(tm);
    Object tk = box("tk");
    if (!tq.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    tq.pushR(tk);
    Weak.mk(mut, tk, box("tv"), act());
    Weak tw = (Weak) mut.r[0];
    RootSnapshot tidSnap = new RootSnapshot.Builder()
        .addFiber(tq).threadIdKeeps(List.of(tq)).build();
    WeakTrace.PassResult kept = WeakTrace.runPass(tq, tidSnap);
    check("inbox.threadid",
        !kept.aborted && kept.deaths == 0
            && Weak.deRef(probe, tw) == Abi.RETURN && probe.w[0] == 1,
        "deaths=" + kept.deaths);

    boolean uncaptured = false;
    try {
      new RootSnapshot.Builder()
          .addFiber(parkOn(new MVar()))
          .inbox(List.of(new MessageWakeup(fresh(), new Object())))
          .build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      uncaptured = true;
    }
    check("inbox.uncaptured-blocks", uncaptured, "uncaptured target admitted");

    boolean badSlot = false;
    try {
      Fiber bq = parkOn(new MVar());
      new RootSnapshot.Builder()
          .addFiber(bq)
          .inbox(List.of(new MessageHandOffComplete(bq, new Object(), "slot")))
          .build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      badSlot = true;
    }
    check("inbox.bad-slot-blocks", badSlot, "unclassified slot admitted");

    Weak.resetForTest();
    Object dk = box("dk");
    Weak.mk(mut, dk, box("dv"), act());
    Weak dw = (Weak) mut.r[0];
    Fiber done = fresh();
    if (!done.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    done.pushR(dk);
    done.state = FiberState.DONE;
    Fiber gate2 = parkOn(new MVar());
    Message doneWake = new MessageWakeup(done, new Object());
    RootSnapshot doneSnap = new RootSnapshot.Builder()
        .addFiber(gate2).addFiber(done).inbox(List.of(doneWake)).build();
    WeakTrace.PassResult donePass = WeakTrace.runPass(gate2, doneSnap);
    check("inbox.done-skipped",
        !donePass.aborted && donePass.deaths == 1
            && Weak.deRef(probe, dw) == Abi.RETURN && probe.w[0] == 0,
        "deaths=" + donePass.deaths);
  }

  private static void dummyLeaf() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    RootSnapshot bare = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(Weak.DUMMY)).build();
    check("dummy.static",
        !WeakTrace.runPass(parked, bare).aborted, "DUMMY static aborted");

    Object k = box("k");
    Weak.mk(mut, k, box("v"), act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot killSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult kill = WeakTrace.runPass(parked, killSnap);
    check("dummy.kill", !kill.aborted && kill.deaths == 1, "deaths=" + kill.deaths);
    int d = Weak.deRef(mut, w);
    check("dummy.deref",
        d == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY,
        "w0=" + mut.w[0]);
    mut.next = ReEnter.frame();
    RootSnapshot after = new RootSnapshot.Builder()
        .addFiber(parked).addFiber(mut).build();
    WeakTrace.PassResult again = WeakTrace.runPass(parked, after);
    check("dummy.dead-deref-pass", !again.aborted,
        "reason=" + again.abortReason);
  }

  private static void h6FieldLeaves() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();

    Object k = box("hk6");
    Weak.mk(mut, k, box("hv6"), act());
    Weak w = (Weak) mut.r[0];
    RootSnapshot unknownSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(new Object())).build();
    WeakTrace.PassResult unknown = WeakTrace.runPass(parked, unknownSnap);
    check("h6.unknown-kind",
        unknown.aborted && unknown.deaths == 0
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + unknown.aborted + " deaths=" + unknown.deaths);

    RootSnapshot widgetSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(new UnknownWidget(k))).build();
    WeakTrace.PassResult widget = WeakTrace.runPass(parked, widgetSnap);
    check("h6.unknown-holder",
        widget.aborted && widget.deaths == 0
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + widget.aborted + " deaths=" + widget.deaths);

    CapturingCode capture = new CapturingCode(k);
    RootSnapshot captureSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(capture)).build();
    WeakTrace.PassResult captured = WeakTrace.runPass(parked, captureSnap);
    check("h6.capturing-code",
        captured.aborted && captured.deaths == 0
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + captured.aborted + " deaths=" + captured.deaths);

    Info captureInfo =
        Info.block(capture, 0, Abi.FUNCTION, "capture-holder", 0, 0, 0, 0);
    RootSnapshot infoSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(captureInfo)).build();
    WeakTrace.PassResult infoed = WeakTrace.runPass(parked, infoSnap);
    check("h6.capturing-info",
        infoed.aborted && infoed.deaths == 0
            && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + infoed.aborted + " deaths=" + infoed.deaths);

    CapturingCode emptyCapture = new CapturingCode(null);
    RootSnapshot nullSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(emptyCapture)).build();
    WeakTrace.PassResult nulled = WeakTrace.runPass(parked, nullSnap);
    check("h6.null-capture-leaf",
        !nulled.aborted && nulled.deaths == 1, "aborted=" + nulled.aborted);

    RootSnapshot adminSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(fresh())).build();
    WeakTrace.PassResult admin = WeakTrace.runPass(parked, adminSnap);
    check("h6.admin-capture",
        admin.aborted && admin.deaths == 0, "aborted=" + admin.aborted);

    Weak.resetForTest();
    Fiber mut2 = fresh();
    Object rk = box("rk");
    mut2.next = ReEnter.frame();
    mut2.r[0] = rk;
    if (!mut2.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    Object sk = box("sk");
    mut2.pushR(sk);
    RootSnapshot snap = new RootSnapshot.Builder()
        .addFiber(parked).addFiber(mut2).build();
    Object[] frozenR = snap.fibers().get(1).rRegs;
    List<Object[]> frozenSegs = snap.fibers().get(1).refSegments;
    mut2.r[0] = box("other");
    mut2.popR();
    check("h6.rregs-copied", frozenR[0] == rk, "snapshot aliases live registers");
    boolean segStillHas = false;
    for (Object[] seg : frozenSegs) {
      for (Object slot : seg) {
        segStillHas |= slot == sk;
      }
    }
    check("h6.stack-copied", segStillHas, "snapshot aliases live stack");
    boolean fibersImmutable;
    try {
      snap.fibers().add(snap.fibers().get(0));
      fibersImmutable = false;
    } catch (UnsupportedOperationException e) {
      fibersImmutable = true;
    }
    check("h6.lists-immutable", fibersImmutable, "snapshot list mutable");
  }

  private static boolean allNullR(Fiber f) {
    for (Object o : f.r) {
      if (o != null) {
        return false;
      }
    }
    return true;
  }

  private static void m1ResumeAndStale() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Info reenter = ReEnter.frame();
    mut.next = reenter;
    for (int i = 1; i <= 256; i++) {
      Weak.mk(mut, box("pk" + i), box("pv" + i), act());
    }
    int trig = Weak.mk(mut, box("pkT"), box("pvT"), act());
    check("m1.preserved",
        trig == Abi.YIELD && mut.next == reenter && mut.r[0] instanceof Weak
            && Weak.isPendingPass(),
        "status=" + trig + " next=" + mut.next);
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    check("m1.preserved-serviced", !pr.aborted && pr.deaths == 257,
        "deaths=" + pr.deaths);

    Weak.resetForTest();
    Fiber bad = fresh();
    Info fn = Info.block(new FailCode(), 0, Abi.FUNCTION, "not-resume", 0, 0, 0, 0);
    bad.next = fn;
    for (int i = 1; i <= 256; i++) {
      Weak.mk(bad, box("bk" + i), box("bv" + i), act());
    }
    int badTrig = Weak.mk(bad, box("bkT"), box("bvT"), act());
    check("m1.non-resume-faults",
        badTrig == Abi.FAULT && bad.next == fn && Weak.isPendingPass()
            && bad.faultMessage() != null && bad.faultMessage().contains("ResumePoint"),
        "status=" + badTrig + " fault=" + bad.faultMessage());

    Weak.resetForTest();
    Fiber empty = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    empty.next = ReEnter.frame();
    for (int i = 1; i <= 256; i++) {
      Weak.mk(empty, box("ek" + i), box("ev" + i), act());
    }
    int emptyTrig = Weak.mk(empty, box("ekT"), box("evT"), act());
    check("m1.empty-yields",
        emptyTrig == Abi.YIELD && empty.next == ReEnter.frame()
            && Weak.isPendingPass(),
        "status=" + emptyTrig);

    Weak.resetForTest();
    Fiber emptyBad = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    for (int i = 1; i <= 256; i++) {
      Weak.mk(emptyBad, box("fk" + i), box("fv" + i), act());
    }
    int emptyFault = Weak.mk(emptyBad, box("fkT"), box("fvT"), act());
    check("m1.empty-no-silent-return",
        emptyFault == Abi.FAULT && Weak.isPendingPass()
            && emptyBad.faultMessage() != null
            && emptyBad.faultMessage().contains("empty stack"),
        "status=" + emptyFault + " fault=" + emptyBad.faultMessage());

    Weak.resetForTest();
    Fiber c = fresh();
    Weak.mkNoFinalizer(c, box("ck"), box("cv"));
    Weak w = (Weak) c.r[0];
    c.r[1] = box("stale1");
    c.r[2] = box("stale2");
    Addr release = LibdwDisabled.poolReleaseAddress();
    int a1 = Weak.addC(c, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("m1.addc-clears",
        a1 == Abi.RETURN && c.w[0] == 1 && allNullR(c)
            && Weak.peekCFinalizers(w).size() == 1,
        "w0=" + c.w[0] + " r0=" + c.r[0]);
    Weak.finalizeExplicit(c, w);
    c.r[1] = box("stale3");
    int dead = Weak.addC(c, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("m1.addc-dead-clears",
        dead == Abi.RETURN && c.w[0] == 0 && allNullR(c)
            && Weak.peekCFinalizers(w).isEmpty(),
        "w0=" + c.w[0]);
  }

  private static void m2CreationKinds() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();

    FailCode body = new FailCode();
    Thunk thunkAct = new Thunk(Info.thunk(body, 0, "m2-act"));
    Object tk = box("tk");
    Object tv = box("tv");
    int tst = Weak.mk(mut, tk, tv, thunkAct);
    check("m2.thunk-action",
        tst == Abi.RETURN && mut.r[0] instanceof Weak && body.calls == 0
            && thunkAct.stateAcquire() == Thunk.UNEVALUATED,
        "status=" + tst + " calls=" + body.calls);
    Weak tw = (Weak) mut.r[0];
    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("m2.thunk-dead",
        !dead.aborted && dead.deaths == 1 && body.calls == 0
            && dead.deathRecords.get(0).action == thunkAct,
        "deaths=" + dead.deaths);

    Weak.resetForTest();
    FailCode liveBody = new FailCode();
    Thunk liveAct = new Thunk(Info.thunk(liveBody, 0, "m2-live"));
    Object lk = box("lk");
    Weak.mk(mut, lk, box("lv"), liveAct);
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(lk)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("m2.thunk-live-aborts",
        live.aborted && live.deaths == 0 && liveBody.calls == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);

    Weak.resetForTest();
    FailCode fnBody = new FailCode();
    Info funInfo = Info.blockWithFormal(fnBody, 0, Abi.FUNCTION, "papfn", 0, 1, 2, 0, 0);
    Pap base = Pap.ofFunction(funInfo);
    Object pv = box("pv");
    Object papAct = base.applyRef(pv);
    Object pk = box("pk");
    int pst = Weak.mk(mut, pk, box("pvv"), papAct);
    check("m2.pap-action",
        pst == Abi.RETURN && mut.r[0] instanceof Weak && fnBody.calls == 0,
        "status=" + pst);
    RootSnapshot papSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(pk)).build();
    WeakTrace.PassResult papPass = WeakTrace.runPass(parked, papSnap);
    check("m2.pap-live",
        !papPass.aborted && papPass.deaths == 0 && fnBody.calls == 0,
        "aborted=" + papPass.aborted);

    Weak.resetForTest();
    ApStack apAct = new ApStack(List.of());
    int ast = Weak.mk(mut, box("ak"), box("av"), apAct);
    check("m2.apstack-action", ast == Abi.RETURN && mut.r[0] instanceof Weak,
        "status=" + ast);

    Weak.resetForTest();
    int cst = Weak.mk(mut, box("ck"), box("cv"), box("ca"));
    check("m2.con-action",
        cst == Abi.FAULT && mut.faultMessage() != null
            && mut.faultMessage().startsWith("REFUSED")
            && Weak.registrySize() == 0,
        "status=" + cst + " fault=" + mut.faultMessage());
    int before = Weak.registrySize();
    check("m2.key-string",
        Weak.mk(mut, "k", box("v"), act()) == Abi.FAULT, "accepted String key");
    check("m2.key-long",
        Weak.mk(mut, Long.valueOf(1), box("v"), act()) == Abi.FAULT,
        "accepted boxed key");
    check("m2.key-object",
        Weak.mk(mut, new Object(), box("v"), act()) == Abi.FAULT,
        "accepted plain key");
    check("m2.key-info",
        Weak.mk(mut, Stop.frame(0, 1), box("v"), act()) == Abi.FAULT,
        "accepted Info key");
    check("m2.key-fiber",
        Weak.mk(mut, fresh(), box("v"), act()) == Abi.FAULT, "accepted Fiber key");
    check("m2.value-string",
        Weak.mk(mut, box("k"), "v", act()) == Abi.FAULT, "accepted String value");
    check("m2.action-string",
        Weak.mk(mut, box("k"), box("v"), "a") == Abi.FAULT, "accepted String action");
    check("m2.action-mutvar",
        Weak.mk(mut, box("k"), box("v"), new MutVar(box("x"))) == Abi.FAULT,
        "accepted data action");
    check("m2.action-addr",
        Weak.mk(mut, box("k"), box("v"), Addr.nullAddr()) == Abi.FAULT,
        "accepted Addr action");
    check("m2.nofin-key",
        Weak.mkNoFinalizer(mut, "k", box("v")) == Abi.FAULT, "accepted String key");
    check("m2.fault-no-insert", Weak.registrySize() == before,
        "size=" + Weak.registrySize());
    check("m2.fault-refused",
        mut.faultMessage() != null && mut.faultMessage().startsWith("REFUSED"),
        String.valueOf(mut.faultMessage()));
    int mst = Weak.mk(mut, new MutVar(box("mk")), box("mv"), act());
    check("m2.mutvar-key", mst == Abi.RETURN && mut.r[0] instanceof Weak,
        "status=" + mst);
  }

  private static void m3NullableAndPrestage() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    HsException retry = new HsException(HsException.STM_RETRY, null);
    Weak.mk(mut, box("rk"), box("rv"), act());
    RootSnapshot retrySnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(retry)).build();
    WeakTrace.PassResult retried = WeakTrace.runPass(parked, retrySnap);
    check("m3.retry-null",
        !retried.aborted && retried.deaths == 1, "aborted=" + retried.aborted);

    Weak.resetForTest();
    Weak.mk(mut, box("mk"), box("mv"), act());
    RootSnapshot mutSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(new MutVar(null))).build();
    check("m3.mutvar-null",
        !WeakTrace.runPass(parked, mutSnap).aborted, "null cell aborted");

    HsArray sparse = new HsArray(2);
    RootSnapshot arrSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(sparse)).build();
    check("m3.hsarray-null",
        !WeakTrace.runPass(parked, arrSnap).aborted, "null elements aborted");

    TVar nullTvar = new TVar(null, new ArrayList<>());
    RootSnapshot tvarSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(nullTvar)).build();
    check("m3.tvar-null",
        !WeakTrace.runPass(parked, tvarSnap).aborted, "null TVar aborted");

    Object fk = box("fk");
    ApStack.FrameSnap fsnap = new ApStack.FrameSnap(
        Stop.frame(0, 1), new long[0], new Object[] {null, fk});
    Weak.resetForTest();
    Weak.mk(mut, fk, box("fv"), act());
    RootSnapshot fsnapSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(fsnap)).build();
    check("m3.framesnap-null",
        WeakTrace.runPass(parked, fsnapSnap).deaths == 0, "null slot aborted");

    MVar nullMvar = new MVar();
    Fiber producer = fresh();
    producer.r[1] = null;
    nullMvar.tryPut(producer);
    Weak.resetForTest();
    Weak.mk(mut, box("nk"), box("nv"), act());
    RootSnapshot mvarSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(nullMvar)).build();
    check("m3.mvar-null",
        !WeakTrace.runPass(parked, mvarSnap).aborted, "null MVar aborted");

    Weak.resetForTest();
    Fiber probe = fresh();
    Object dk = box("dk");
    Weak.mk(mut, dk, box("dv"), act());
    Weak dw = (Weak) mut.r[0];
    Con.R1 badR1 = new Con.R1(BOX_INFO, null);
    RootSnapshot r1Snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(badR1)).build();
    WeakTrace.PassResult r1 = WeakTrace.runPass(parked, r1Snap);
    check("m3.con-null",
        r1.aborted && r1.deaths == 0
            && Weak.deRef(probe, dw) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + r1.aborted + " deaths=" + r1.deaths);

    FailCode pbody = new FailCode();
    Info pfun = Info.blockWithFormal(pbody, 0, Abi.FUNCTION, "pf", 0, 1, 1, 0, 0);
    Pap badPap = new Pap(
        Pap.descriptor("bad"), pfun, new long[0], new Object[] {null},
        new byte[] {Abi.REP_REF}, 1);
    RootSnapshot papSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(badPap)).build();
    WeakTrace.PassResult paped = WeakTrace.runPass(parked, papSnap);
    check("m3.pap-null", paped.aborted && paped.deaths == 0,
        "aborted=" + paped.aborted);

    Thunk nullThunk = new Thunk(Info.thunk(new FailCode(), 0, "nullpay"));
    nullThunk.publish(null);
    RootSnapshot thunkSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(nullThunk)).build();
    WeakTrace.PassResult thunked = WeakTrace.runPass(parked, thunkSnap);
    check("m3.thunk-null", thunked.aborted && thunked.deaths == 0,
        "aborted=" + thunked.aborted);

    HsException badUser = new HsException(HsException.USER, null);
    RootSnapshot userSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(badUser)).build();
    WeakTrace.PassResult userred = WeakTrace.runPass(parked, userSnap);
    check("m3.user-null", userred.aborted && userred.deaths == 0,
        "aborted=" + userred.aborted);

    StableTable.StablePtr nullSp = StableTable.RUNTIME.mkPtr(null);
    try {
      RootSnapshot spSnap =
          new RootSnapshot.Builder().addFiber(parked).stablePtrs(List.of(nullSp)).build();
      WeakTrace.PassResult sped = WeakTrace.runPass(parked, spSnap);
      check("m3.stable-null", sped.aborted && sped.deaths == 0,
          "aborted=" + sped.aborted);
    } finally {
      StableTable.RUNTIME.free(nullSp.id);
    }

    Info nInfo = Info.constructor(
        "WeakCheck.N3", 1, new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_REF});
    Con badN = Con.make(nInfo, new long[0], new Object[] {box("a"), null, box("c")});
    RootSnapshot nSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(badN)).build();
    WeakTrace.PassResult ned = WeakTrace.runPass(parked, nSnap);
    check("m3.conn-null", ned.aborted && ned.deaths == 0,
        "aborted=" + ned.aborted + " deaths=" + ned.deaths);

    Weak.resetForTest();
    Weak.mk(mut, box("ck"), box("cv"), act());
    Weak cw = (Weak) mut.r[0];
    Addr rel = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    for (int i = 0; i < 100; i++) {
      Addr fn = (i % 2 == 0) ? rel : free;
      Weak.addC(mut, fn, Addr.nullAddr(), 0L, Addr.nullAddr(), cw);
    }
    check("m3.c-hundred", Weak.peekCFinalizers(cw).size() == 100,
        "size=" + Weak.peekCFinalizers(cw).size());
    RootSnapshot cSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult cPass = WeakTrace.runPass(parked, cSnap);
    check("m3.c-death",
        !cPass.aborted && cPass.deaths == 1
            && cPass.deathRecords.get(0).cFinalizers.size() == 100
            && cPass.deathRecords.get(0).cFinalizers.get(0).fp == free,
        "deaths=" + cPass.deaths);

    Weak.resetForTest();
    Weak.mk(mut, box("ek"), box("ev"), act());
    Weak ew = (Weak) mut.r[0];
    Weak.finalizeExplicit(mut, ew);
    check("m3.claim-loser", Weak.claimPassDeath(ew) == null, "lost claim won");
    Weak.resetForTest();
    Object qk = box("qk");
    Object qv = box("qv");
    Object qa = act();
    Weak.mk(mut, qk, qv, qa);
    Weak qw = (Weak) mut.r[0];
    WeakTrace.Death qd = Weak.claimPassDeath(qw);
    check("m3.claim-winner",
        qd != null && qd.weak == qw && qd.key == qk && qd.value == qv && qd.action == qa
            && Weak.deRef(probe, qw) == Abi.RETURN && probe.w[0] == 0,
        "claim=" + qd);
    Weak.resetForTest();
  }

  /**
   * R3-R1: canonical key walks and the death selection/claim phase honor the
   * pass {@link WeakTrace.Budget}. Each probe runs over an empty snapshot
   * (trace consumes nothing), so the only ledger charges are the key-walk
   * hops, the per-candidate selection gate, and the per-death claim gate. A
   * breach aborts before any claim or clear: zero deaths, the holder triple
   * intact, the registry unchanged.
   */
  private static void r1BudgetGates() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    long future = System.nanoTime() + 60_000_000_000L;

    Object rp = box("rp1");
    Thunk mid = new Thunk(Info.thunk(new FailCode(), 0, "r1-mid"));
    mid.publish(rp);
    Thunk top = new Thunk(Info.thunk(new FailCode(), 0, "r1-top"));
    top.publish(mid);
    Weak.mk(mut, top, box("rv1"), act());
    Weak cw = (Weak) mut.r[0];
    RootSnapshot emptySnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult walked = WeakTrace.runPass(
        parked, emptySnap, new WeakTrace.Budget(1_000_000L, 0, 1_000_000, future));
    check("r1.keywalk-aborts",
        walked.aborted && walked.deaths == 0
            && walked.abortReason != null && walked.abortReason.contains("key-walk"),
        "aborted=" + walked.aborted + " reason=" + walked.abortReason);
    check("r1.keywalk-zero",
        Weak.deRef(probe, cw) == Abi.RETURN && probe.w[0] == 1
            && Weak.registrySize() == 1 && readField(cw, "key") == top,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());

    Weak.resetForTest();
    Object ck = box("ck1");
    Weak.mk(mut, ck, box("cv1"), act());
    Weak sw = (Weak) mut.r[0];
    WeakTrace.PassResult selected = WeakTrace.runPass(
        parked, emptySnap, new WeakTrace.Budget(1_000_000L, 0, 1_000_000, future));
    check("r1.selection-aborts",
        selected.aborted && selected.deaths == 0
            && selected.abortReason != null && selected.abortReason.contains("selection"),
        "aborted=" + selected.aborted + " reason=" + selected.abortReason);
    check("r1.selection-zero",
        Weak.deRef(probe, sw) == Abi.RETURN && probe.w[0] == 1
            && Weak.registrySize() == 1 && readField(sw, "key") == ck
            && readField(sw, "value") != null && readField(sw, "action") != null,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());

    Weak.resetForTest();
    Object qk = box("qk1");
    Weak.mk(mut, qk, box("qv1"), act());
    Weak qw = (Weak) mut.r[0];
    WeakTrace.PassResult claimed = WeakTrace.runPass(
        parked, emptySnap, new WeakTrace.Budget(1_000_000L, 1, 1_000_000, future));
    check("r1.claim-aborts",
        claimed.aborted && claimed.deaths == 0
            && claimed.abortReason != null && claimed.abortReason.contains("claim"),
        "aborted=" + claimed.aborted + " reason=" + claimed.abortReason);
    check("r1.claim-zero",
        Weak.deRef(probe, qw) == Abi.RETURN && probe.w[0] == 1
            && Weak.registrySize() == 1 && readField(qw, "key") == qk,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());

    Weak.resetForTest();
    Weak.mk(mut, box("nk1"), box("nv1"), act());
    Weak nw = (Weak) mut.r[0];
    WeakTrace.PassResult control = WeakTrace.runPass(
        parked, emptySnap, new WeakTrace.Budget(1_000_000L, 100, 1_000_000, future));
    check("r1.budgeted-control",
        !control.aborted && control.deaths == 1
            && Weak.deRef(probe, nw) == Abi.RETURN && probe.w[0] == 0,
        "aborted=" + control.aborted + " deaths=" + control.deaths);
    Weak.resetForTest();
  }

  /**
   * R3-R2: {@code Con} finalizer actions fault at creation (aligned with
   * {@link Apply#applyVoid}, which refuses non-function values). No silent
   * accept: the registry and the reference lanes are untouched.
   */
  private static void r2ActionGate() {
    Weak.resetForTest();
    Fiber mut = fresh();
    Object before = mut.r[0];
    int sizeBefore = Weak.registrySize();
    int st = Weak.mk(mut, box("rk2"), box("rv2"), box("ra2"));
    check("r2.con-faults",
        st == Abi.FAULT && mut.faultMessage() != null
            && mut.faultMessage().startsWith("REFUSED"),
        "status=" + st + " fault=" + mut.faultMessage());
    check("r2.con-no-silent-accept",
        Weak.registrySize() == sizeBefore && mut.r[0] == before,
        "size=" + Weak.registrySize());
    int ok = Weak.mk(mut, box("ok2"), box("ov2"), act());
    check("r2.pap-control",
        ok == Abi.RETURN && mut.r[0] instanceof Weak && Weak.registrySize() == 1,
        "status=" + ok);
    Weak.resetForTest();
  }

  /**
   * R3-R3: the exact known generated-module tables are administration. A real
   * generated resume {@code Info} on a live stack no longer aborts the pass;
   * an unknown capture (even beside the quartet) still aborts pre-death; and
   * the module statics table confers no liveness by itself — real statics are
   * rooted separately through the snapshot statics list.
   */
  private static void r3GeneratedCode() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();

    Object k = box("rk3");
    Weak.mk(mut, k, box("rv3"), act());
    Weak w = (Weak) mut.r[0];
    GeneratedModule gen = new GeneratedModule(new Info[0], new Object[0], new Info[0]);
    Fiber prog = fresh();
    if (!prog.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    prog.pushInfo(gen.info(0));
    RootSnapshot snap = new RootSnapshot.Builder()
        .addFiber(parked).addFiber(prog).statics(List.of(k)).build();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    check("r3.resume-info-passes",
        !pr.aborted && pr.deaths == 0, "aborted=" + pr.aborted + " reason=" + pr.abortReason);
    check("r3.resume-keeps",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 1, "w0=" + probe.w[0]);

    Weak.resetForTest();
    Object uk = box("uk3");
    Weak.mk(mut, uk, box("uv3"), act());
    Weak uw = (Weak) mut.r[0];
    GeneratedPlusCapture plus =
        new GeneratedPlusCapture(new Object[0], box("smuggled"));
    Fiber prog2 = fresh();
    if (!prog2.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    prog2.pushInfo(plus.info(0));
    RootSnapshot unknownSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(prog2).build();
    WeakTrace.PassResult unknown = WeakTrace.runPass(parked, unknownSnap);
    check("r3.unknown-still-aborts",
        unknown.aborted && unknown.deaths == 0,
        "aborted=" + unknown.aborted + " deaths=" + unknown.deaths);
    check("r3.unknown-zero",
        Weak.deRef(probe, uw) == Abi.RETURN && probe.w[0] == 1
            && Weak.registrySize() == 1,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());

    Weak.resetForTest();
    Object sk = box("sk3");
    Weak.mk(mut, sk, box("sv3"), act());
    Weak sw = (Weak) mut.r[0];
    GeneratedModule genS =
        new GeneratedModule(new Info[0], new Object[] {sk}, new Info[0]);
    Fiber prog3 = fresh();
    if (!prog3.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    prog3.pushInfo(genS.info(0));
    RootSnapshot staticsSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(prog3).build();
    WeakTrace.PassResult staticsPass = WeakTrace.runPass(parked, staticsSnap);
    check("r3.statics-not-rooted",
        !staticsPass.aborted && staticsPass.deaths == 1,
        "aborted=" + staticsPass.aborted + " deaths=" + staticsPass.deaths);
    check("r3.statics-deref",
        Weak.deRef(probe, sw) == Abi.RETURN && probe.w[0] == 0, "w0=" + probe.w[0]);

    Weak.resetForTest();
    Object tk = box("tk3");
    Weak.mk(mut, tk, box("tv3"), act());
    Weak tw = (Weak) mut.r[0];
    GeneratedModule genT =
        new GeneratedModule(new Info[0], new Object[] {tk}, new Info[0]);
    Fiber prog4 = fresh();
    if (!prog4.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    prog4.pushInfo(genT.info(0));
    RootSnapshot rootedSnap = new RootSnapshot.Builder()
        .addFiber(parked).addFiber(prog4).statics(List.of(tk)).build();
    WeakTrace.PassResult rooted = WeakTrace.runPass(parked, rootedSnap);
    check("r3.statics-rooted-separately",
        !rooted.aborted && rooted.deaths == 0
            && Weak.deRef(probe, tw) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + rooted.aborted + " deaths=" + rooted.deaths);

    Weak.resetForTest();
    Object pk = box("pk3");
    Weak.mk(mut, pk, box("pv3"), act());
    Weak pw = (Weak) mut.r[0];
    GeneratedPapModule genPap = new GeneratedPapModule(
        new Info[] {Pap.descriptor("GenPap.site0"), Pap.descriptor("GenPap.site1")},
        new byte[][] {new byte[] {Abi.REP_INT, Abi.REP_REF}, new byte[] {Abi.REP_WORD}});
    Fiber prog5 = fresh();
    if (!prog5.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    prog5.pushInfo(genPap.info(0));
    RootSnapshot papSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(prog5).build();
    WeakTrace.PassResult papPass = WeakTrace.runPass(parked, papSnap);
    check("r3.pap-metadata-passes",
        !papPass.aborted && papPass.deaths == 1
            && Weak.deRef(probe, pw) == Abi.RETURN && probe.w[0] == 0,
        "aborted=" + papPass.aborted + " deaths=" + papPass.deaths
            + " reason=" + papPass.abortReason);

    Weak.resetForTest();
    Object npk = box("npk3");
    Weak.mk(mut, npk, box("npv3"), act());
    Weak npw = (Weak) mut.r[0];
    NonGeneratedPapCode nonGenPap =
        new NonGeneratedPapCode(new Info[] {Pap.descriptor("NonGenPap.site0")});
    Fiber prog6 = fresh();
    if (!prog6.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    prog6.pushInfo(nonGenPap.info(0));
    RootSnapshot nonGenPapSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(prog6).build();
    WeakTrace.PassResult nonGenPapPass = WeakTrace.runPass(parked, nonGenPapSnap);
    check("r3.non-generated-pap-aborts",
        nonGenPapPass.aborted && nonGenPapPass.deaths == 0
            && Weak.deRef(probe, npw) == Abi.RETURN && probe.w[0] == 1,
        "aborted=" + nonGenPapPass.aborted + " deaths=" + nonGenPapPass.deaths);

    Weak.resetForTest();
    Object cpk = box("cpk3");
    Object cpv = box("cpv3");
    Object cpa = act();
    Weak.mk(mut, cpk, cpv, cpa);
    Weak cpw = (Weak) mut.r[0];
    Info smuggledDesc =
        Info.block(new CapturingCode(cpk), 0, Abi.FUNCTION, "GenPap.smuggled", 0, 1, 0, 0);
    GeneratedPapModule genSmuggled = new GeneratedPapModule(
        new Info[] {Pap.descriptor("GenPap.site0"), smuggledDesc},
        new byte[][] {new byte[] {Abi.REP_INT}});
    Fiber prog7 = fresh();
    if (!prog7.reserve(0, 1)) {
      throw new AssertionError("stack setup");
    }
    prog7.pushInfo(genSmuggled.info(0));
    RootSnapshot smuggledSnap =
        new RootSnapshot.Builder().addFiber(parked).addFiber(prog7).build();
    WeakTrace.PassResult smuggledPass = WeakTrace.runPass(parked, smuggledSnap);
    check("r3.pap-capturing-descriptor-aborts",
        smuggledPass.aborted && smuggledPass.deaths == 0 && smuggledPass.deathRecords.isEmpty(),
        "aborted=" + smuggledPass.aborted + " deaths=" + smuggledPass.deaths
            + " reason=" + smuggledPass.abortReason);
    check("r3.pap-capturing-descriptor-zero",
        Weak.deRef(probe, cpw) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == cpv
            && Weak.registrySize() == 1 && readField(cpw, "key") == cpk
            && readField(cpw, "value") == cpv && readField(cpw, "action") == cpa,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());
    Weak.resetForTest();
  }

  /**
   * R4 commit atomicity: the claim phase reserves ALL claim cost plus the wall
   * deadline before the first CAS; after that checkpoint the commit loop
   * performs no structured budget-abort. Two ordinary dead weaks over an empty
   * snapshot (trace consumes nothing): selection spends 2, claims need 2. With
   * maxEdges=3 the pass must abort before the first CAS (both stay LIVE); with
   * maxEdges=4 both die exactly once. The pre-r4 loop charged per claim inside
   * the committing loop, so maxEdges=3 won the first CAS then aborted with a
   * false zero-death report while the first weak was DEAD and its action lost.
   */
  private static void r4CommitAtomicity() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    long future = System.nanoTime() + 60_000_000_000L;
    RootSnapshot emptySnap = new RootSnapshot.Builder().addFiber(parked).build();

    Object k1 = box("k1r4");
    Object v1 = box("v1r4");
    Object a1 = act();
    Weak.mk(mut, k1, v1, a1);
    Weak w1 = (Weak) mut.r[0];
    Object k2 = box("k2r4");
    Object v2 = box("v2r4");
    Object a2 = act();
    Weak.mk(mut, k2, v2, a2);
    Weak w2 = (Weak) mut.r[0];
    WeakTrace.PassResult aborted = WeakTrace.runPass(
        parked, emptySnap, new WeakTrace.Budget(1_000_000L, 3, 1_000_000, future));
    check("r4.two-aborts",
        aborted.aborted && aborted.deaths == 0 && aborted.deathRecords.isEmpty()
            && aborted.abortReason != null && aborted.abortReason.contains("claim"),
        "aborted=" + aborted.aborted + " deaths=" + aborted.deaths
            + " reason=" + aborted.abortReason);
    boolean w1live =
        Weak.deRef(probe, w1) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == v1;
    boolean w2live =
        Weak.deRef(probe, w2) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == v2;
    check("r4.two-zero",
        w1live && w2live && Weak.registrySize() == 2
            && readField(w1, "key") == k1 && readField(w1, "value") == v1
            && readField(w1, "action") == a1 && readField(w2, "key") == k2
            && readField(w2, "value") == v2 && readField(w2, "action") == a2,
        "w1live=" + w1live + " w2live=" + w2live + " size=" + Weak.registrySize());
    WeakTrace.PassResult both = WeakTrace.runPass(
        parked, emptySnap, new WeakTrace.Budget(1_000_000L, 4, 1_000_000, future));
    boolean w1dead =
        Weak.deRef(probe, w1) == Abi.RETURN && probe.w[0] == 0;
    boolean w2dead =
        Weak.deRef(probe, w2) == Abi.RETURN && probe.w[0] == 0;
    check("r4.two-control",
        !both.aborted && both.deaths == 2 && both.deathRecords.size() == 2
            && w1dead && w2dead && Weak.registrySize() == 0,
        "aborted=" + both.aborted + " deaths=" + both.deaths
            + " size=" + Weak.registrySize());
    Weak.resetForTest();
  }

  /**
   * R4 scan bounds: offer()-bypassing loops ledger-charge per scan unit, so an
   * unbounded scan aborts instead of walking unbilled. Each probe roots a
   * 64-slot all-null/all-safe scan under a 10-edge allowance (the pre-r4 walk
   * costs nothing, so the pass would complete with one death); the fixed pass
   * aborts with zero deaths and the holder triple plus registry unchanged. A
   * 1000-edge control proves the shape itself is valid and the weak still dies.
   */
  private static void r4ScanBounds() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Fiber probe = fresh();
    long future = System.nanoTime() + 60_000_000_000L;

    Object hk = box("hkr4");
    Object hv = box("hvr4");
    Object ha = act();
    Weak.mk(mut, hk, hv, ha);
    Weak hw = (Weak) mut.r[0];
    HsArray sparse = new HsArray(64);
    RootSnapshot hsSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(sparse)).build();
    WeakTrace.PassResult hs = WeakTrace.runPass(
        parked, hsSnap, new WeakTrace.Budget(1_000_000L, 10, 1_000_000, future));
    check("r4.hsarray-scan-aborts",
        hs.aborted && hs.deaths == 0 && hs.deathRecords.isEmpty(),
        "aborted=" + hs.aborted + " deaths=" + hs.deaths + " reason=" + hs.abortReason);
    check("r4.hsarray-scan-zero",
        Weak.deRef(probe, hw) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == hv
            && Weak.registrySize() == 1 && readField(hw, "key") == hk
            && readField(hw, "value") == hv && readField(hw, "action") == ha,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());
    Weak.resetForTest();
    Weak.mk(mut, box("hkr4c"), box("hvr4c"), act());
    WeakTrace.PassResult hsCtl = WeakTrace.runPass(
        parked, hsSnap, new WeakTrace.Budget(1_000_000L, 1000, 1_000_000, future));
    check("r4.hsarray-scan-control",
        !hsCtl.aborted && hsCtl.deaths == 1,
        "aborted=" + hsCtl.aborted + " deaths=" + hsCtl.deaths);

    Weak.resetForTest();
    Object ck = box("ckr4");
    Object cv = box("cvr4");
    Object ca = act();
    Weak.mk(mut, ck, cv, ca);
    Weak cw = (Weak) mut.r[0];
    Object[] payload = new Object[64];
    for (int i = 0; i < payload.length; i++) {
      payload[i] = "leaf" + i;
    }
    ScanProbeCode code = new ScanProbeCode(payload);
    RootSnapshot codeSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(code)).build();
    WeakTrace.PassResult coded = WeakTrace.runPass(
        parked, codeSnap, new WeakTrace.Budget(1_000_000L, 10, 1_000_000, future));
    check("r4.code-scan-aborts",
        coded.aborted && coded.deaths == 0 && coded.deathRecords.isEmpty(),
        "aborted=" + coded.aborted + " deaths=" + coded.deaths
            + " reason=" + coded.abortReason);
    check("r4.code-scan-zero",
        Weak.deRef(probe, cw) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == cv
            && Weak.registrySize() == 1 && readField(cw, "key") == ck
            && readField(cw, "value") == cv && readField(cw, "action") == ca,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());
    Weak.resetForTest();
    Weak.mk(mut, box("ckr4c"), box("cvr4c"), act());
    WeakTrace.PassResult codeCtl = WeakTrace.runPass(
        parked, codeSnap, new WeakTrace.Budget(1_000_000L, 1000, 1_000_000, future));
    check("r4.code-scan-control",
        !codeCtl.aborted && codeCtl.deaths == 1,
        "aborted=" + codeCtl.aborted + " deaths=" + codeCtl.deaths);

    Weak.resetForTest();
    Object fk = box("fkr4");
    Object fv = box("fvr4");
    Object fa = act();
    Weak.mk(mut, fk, fv, fa);
    Weak fw = (Weak) mut.r[0];
    ApStack.FrameSnap fsnap =
        new ApStack.FrameSnap(Stop.frame(0, 1), new long[0], new Object[64]);
    RootSnapshot fsSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(fsnap)).build();
    WeakTrace.PassResult fsed = WeakTrace.runPass(
        parked, fsSnap, new WeakTrace.Budget(1_000_000L, 10, 1_000_000, future));
    check("r4.framesnap-scan-aborts",
        fsed.aborted && fsed.deaths == 0 && fsed.deathRecords.isEmpty(),
        "aborted=" + fsed.aborted + " deaths=" + fsed.deaths
            + " reason=" + fsed.abortReason);
    check("r4.framesnap-scan-zero",
        Weak.deRef(probe, fw) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == fv
            && Weak.registrySize() == 1 && readField(fw, "key") == fk
            && readField(fw, "value") == fv && readField(fw, "action") == fa,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());
    Weak.resetForTest();
    Weak.mk(mut, box("fkr4c"), box("fvr4c"), act());
    WeakTrace.PassResult fsCtl = WeakTrace.runPass(
        parked, fsSnap, new WeakTrace.Budget(1_000_000L, 1000, 1_000_000, future));
    check("r4.framesnap-scan-control",
        !fsCtl.aborted && fsCtl.deaths == 1,
        "aborted=" + fsCtl.aborted + " deaths=" + fsCtl.deaths);

    Weak.resetForTest();
    Weak.mk(mut, box("pdkr4e"), box("pdvr4e"), act());
    GeneratedPapModule emptyPapMod =
        new GeneratedPapModule(new Info[0], new byte[][] {new byte[] {Abi.REP_INT}});
    RootSnapshot pdEmptySnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(emptyPapMod.info(0))).build();
    WeakTrace.PassResult pdEmptyCtl = WeakTrace.runPass(
        parked, pdEmptySnap, new WeakTrace.Budget(1_000_000L, 50, 1_000_000, future));
    check("r4.pap-descriptors-empty-budget50-control",
        !pdEmptyCtl.aborted && pdEmptyCtl.deaths == 1,
        "aborted=" + pdEmptyCtl.aborted + " deaths=" + pdEmptyCtl.deaths
            + " reason=" + pdEmptyCtl.abortReason);

    Weak.resetForTest();
    Object pdk = box("pdkr4");
    Object pdv = box("pdvr4");
    Object pda = act();
    Weak.mk(mut, pdk, pdv, pda);
    Weak pdw = (Weak) mut.r[0];
    Info[] manyPapDescs = new Info[64];
    for (int i = 0; i < manyPapDescs.length; i++) {
      manyPapDescs[i] = Pap.descriptor("GenPap.scan" + i);
    }
    GeneratedPapModule manyPapMod =
        new GeneratedPapModule(manyPapDescs, new byte[][] {new byte[] {Abi.REP_INT}});
    RootSnapshot pdSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(manyPapMod.info(0))).build();
    WeakTrace.PassResult pded = WeakTrace.runPass(
        parked, pdSnap, new WeakTrace.Budget(1_000_000L, 50, 1_000_000, future));
    check("r4.pap-descriptors-scan-aborts",
        pded.aborted && pded.deaths == 0 && pded.deathRecords.isEmpty(),
        "aborted=" + pded.aborted + " deaths=" + pded.deaths
            + " reason=" + pded.abortReason);
    check("r4.pap-descriptors-scan-zero",
        Weak.deRef(probe, pdw) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == pdv
            && Weak.registrySize() == 1 && readField(pdw, "key") == pdk
            && readField(pdw, "value") == pdv && readField(pdw, "action") == pda,
        "w0=" + probe.w[0] + " size=" + Weak.registrySize());
    Weak.resetForTest();
    Weak.mk(mut, box("pdkr4c"), box("pdvr4c"), act());
    WeakTrace.PassResult pdCtl = WeakTrace.runPass(
        parked, pdSnap, new WeakTrace.Budget(1_000_000L, 1000, 1_000_000, future));
    check("r4.pap-descriptors-scan-control",
        !pdCtl.aborted && pdCtl.deaths == 1,
        "aborted=" + pdCtl.aborted + " deaths=" + pdCtl.deaths);
    Weak.resetForTest();
  }
}
