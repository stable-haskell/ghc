// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 9-2 checks: guarded {@code ThreadId} list-membership and evaluated-spine
 * {@code $wlenAcc} loops ({@code ListOps} behind the allowlisted {@code
 * ThreadObserveOps} entries).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.Wave9ListOpsCheck}.
 */
public final class Wave9ListOpsCheck {
  private Wave9ListOpsCheck() {}

  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ---------------------------------------------------------- fixtures

  private static final String CONC_MODULE = "GHC.Internal.Conc.Sync";
  private static final String TYPES_MODULE = "GHC.Internal.Types";
  private static final String CLASSES_MODULE = "GHC.Internal.Classes";

  private static Info conInfo(
      String module, String name, int tag, byte[] reps, String[] sem) {
    return Info.constructor(module + "." + name, tag, reps, sem);
  }

  private static Info threadIdInfo() {
    return conInfo(
        CONC_MODULE, "ThreadId", 1, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
  }

  private static Info consInfo() {
    return conInfo(
        TYPES_MODULE, ":", 2,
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
    return conInfo(
        CLASSES_MODULE, "C:Eq", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  }

  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w9-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk() {
    return new Thunk(new ConstBody("w9-thunk").self);
  }

  private static Thunk publishedThunk(Object value) {
    Thunk t = freshThunk();
    t.publish(value);
    return t;
  }

  private static Info eqMethodInfo(String name) {
    return Info.blockWithFormal(
        new ConstBody("w9-eqfun"), 0, Abi.FUNCTION, name, 0, 2, 2, 0, 0);
  }

  private static Pap eqMethodPap() {
    return Pap.ofFunction(eqMethodInfo(ListOps.EQ_THREAD_ID_METHOD));
  }

  private static Pap neMethodPap() {
    return Pap.ofFunction(eqMethodInfo(CONC_MODULE + ".$fEqThreadId_$c/="));
  }

  private static Object canonicalDict() {
    return new Con.R2(eqDictInfo(), eqMethodPap(), neMethodPap());
  }

  private static Scheduler scheduler() {
    return new Scheduler(1);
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

  private static Fiber[] fibers(Scheduler s, int n) {
    Fiber[] out = new Fiber[n];
    for (int i = 0; i < n; i++) {
      out[i] = s.newFiber(0);
    }
    return out;
  }

  private static ThreadId[] holders(Fiber[] fs) {
    ThreadId[] out = new ThreadId[fs.length];
    for (int i = 0; i < fs.length; i++) {
      out[i] = ThreadId.forFiber(fs[i]);
    }
    return out;
  }

  // ---------------------------------------------------------- elem hits

  static void elemHits() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 4);
    ThreadId[] ts = holders(fs);
    Object dict = canonicalDict();
    Object list = spine(cons, tid, nil, ts);
    Fiber f = s.newFiber(0);

    // First match: no fuel debit for the matching cell itself.
    f.fuel = 100;
    f.r[0] = "sentinel";
    check("elem-first",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == trueCon && f.fuel == 100,
        "r0=" + f.r[0] + " fuel=" + f.fuel);
    // Middle match: one skipped head debits one fuel unit.
    f.fuel = 100;
    f.r[0] = "sentinel";
    check("elem-middle",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[2]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == trueCon && f.fuel == 98,
        "r0=" + f.r[0] + " fuel=" + f.fuel);
    // Last match.
    f.fuel = 100;
    check("elem-last",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[3]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == trueCon && f.fuel == 97,
        "fuel=" + f.fuel);
    // Absent element: walks to [], writes False, debits one per skipped cell.
    Fiber g = s.newFiber(0);
    ThreadId ghost = ThreadId.forFiber(g);
    f.fuel = 100;
    check("elem-absent",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, ghost), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == falseCon && f.fuel == 96,
        "fuel=" + f.fuel);
    // Empty list: False with no debit.
    f.fuel = 100;
    f.r[0] = "sentinel";
    check("elem-empty",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), nil,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == falseCon && f.fuel == 100,
        "fuel=" + f.fuel);
    // Duplicates: short-circuits at the first match (one debit, not two).
    Object dup = spine(cons, tid, nil, ts[1], ts[1], ts[2]);
    f.fuel = 100;
    check("elem-duplicate",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[1]), dup,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == trueCon && f.fuel == 100,
        "fuel=" + f.fuel);
  }

  static void elemIndirections() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 3);
    ThreadId[] ts = holders(fs);
    Fiber f = s.newFiber(0);

    // Evaluated indirections on dict, needle, head, and spine all still hit.
    Object list = spine(cons, tid, nil, ts);
    Con.R2 head = (Con.R2) list;
    Object indHead = new Con.R2(cons, publishedThunk(head.r0), publishedThunk(head.r1));
    Object indSpine = publishedThunk(publishedThunk(indHead));
    Object indDict = publishedThunk(publishedThunk(canonicalDict()));
    Object indNeedle = publishedThunk(box(tid, ts[1]));
    f.fuel = 1000;
    check("elem-indirections",
        ThreadObserveOps.elemThreadId(f, indDict, indNeedle, indSpine,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == trueCon,
        "r0=" + f.r[0]);
  }

  static void elemBottomShortCircuit() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 2);
    ThreadId[] ts = holders(fs);
    Fiber f = s.newFiber(0);

    // elem x (x : bottom): True without touching the unevaluated tail.
    Thunk bottom = freshThunk();
    Object list = new Con.R2(cons, box(tid, ts[0]), bottom);
    f.fuel = 100;
    check("elem-bottom",
        ThreadObserveOps.elemThreadId(f, canonicalDict(), box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == trueCon
            && bottom.stateAcquire() == Thunk.UNEVALUATED,
        "bottom=" + bottom.stateAcquire());
    // A match behind one evaluated head still short-circuits before bottom.
    Thunk bottom2 = freshThunk();
    Object list2 = new Con.R2(cons, box(tid, ts[1]),
        new Con.R2(cons, box(tid, ts[0]), bottom2));
    f.fuel = 100;
    check("elem-bottom-skip-one",
        ThreadObserveOps.elemThreadId(f, canonicalDict(), box(tid, ts[0]), list2,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == trueCon && f.fuel == 99
            && bottom2.stateAcquire() == Thunk.UNEVALUATED,
        "fuel=" + f.fuel);
  }

  // ---------------------------------------------------------- elem stops

  static void elemFuelAdvance() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 5);
    ThreadId[] ts = holders(fs);
    Object dict = canonicalDict();
    Fiber ghost = s.newFiber(0);
    ThreadId absent = ThreadId.forFiber(ghost);
    Object list = spine(cons, tid, nil, ts);
    Con.R2 second = (Con.R2) ((Con.R2) list).r1;
    Fiber f = s.newFiber(0);

    // Fuel 1 over a 5-cell miss: one cell skipped, then ADVANCED at the suffix.
    f.fuel = 1;
    f.r[0] = "sentinel";
    check("elem-fuel-advance",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == second && f.fuel == 0,
        "r0-suffix=" + (f.r[0] == second));
    // Resuming from the published suffix with fresh fuel completes.
    f.fuel = 100;
    Object resume = f.r[0];
    check("elem-fuel-resume",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), resume,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == falseCon && f.fuel == 96,
        "fuel=" + f.fuel);
    // Zero fuel at entry with no progress: untouched NO_PROGRESS.
    f.fuel = 0;
    f.r[0] = "sentinel";
    check("elem-fuel-zero",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel",
        "r0=" + f.r[0]);
  }

  static void elemLongListTerminates() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    // 2000 evaluated non-matching cells with fuel 3: must stop, never run away.
    Object acc = nil;
    ThreadId[] many = holders(fibers(s, 2000));
    acc = spine(cons, tid, nil, many);
    Fiber ghost = s.newFiber(0);
    ThreadId absent = ThreadId.forFiber(ghost);
    Fiber f = s.newFiber(0);
    f.fuel = 3;
    Object r = acc;
    int rounds = 0;
    int status;
    do {
      f.fuel = 3;
      status = ThreadObserveOps.elemThreadId(f, canonicalDict(), box(tid, absent), r,
          cons, nilI, nil, falseCon, trueCon);
      r = f.r[0];
      rounds++;
    } while (status == ListOps.ADVANCED && rounds < 2000);
    check("elem-long-terminates",
        status == ListOps.DONE && f.r[0] == falseCon && rounds == 667,
        "rounds=" + rounds + " status=" + status);
  }

  static void elemSelfCycleStops() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 2);
    ThreadId[] ts = holders(fs);
    Fiber f = s.newFiber(0);
    // A cyclic indirection resolves to null (bounded hops): treated as an
    // opaque stop, never a hang.
    Thunk cycle = freshThunk();
    cycle.publish(cycle);
    Object list = new Con.R2(cons, box(tid, ts[0]), cycle);
    Fiber ghost = s.newFiber(0);
    ThreadId absent = ThreadId.forFiber(ghost);
    f.fuel = 100;
    f.r[0] = "sentinel";
    check("elem-self-cycle",
        ThreadObserveOps.elemThreadId(f, canonicalDict(), box(tid, absent), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == cycle,
        "r0-is-cycle=" + (f.r[0] == cycle));
  }

  static void elemUnevaluatedStops() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 3);
    ThreadId[] ts = holders(fs);
    Object dict = canonicalDict();
    Fiber ghost = s.newFiber(0);
    ThreadId absent = ThreadId.forFiber(ghost);
    Fiber f = s.newFiber(0);

    // Unevaluated head on the first cell: no progress, STG forces it.
    Thunk head0 = freshThunk();
    Object stuck0 = new Con.R2(cons, head0, spine(cons, tid, nil, ts[0]));
    f.fuel = 100;
    f.r[0] = "sentinel";
    check("elem-head-stuck-first",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), stuck0,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel"
            && head0.stateAcquire() == Thunk.UNEVALUATED,
        "head=" + head0.stateAcquire());
    // Unevaluated head behind one proven head: ADVANCED at that cons cell.
    Thunk head1 = freshThunk();
    Object stuck1 = new Con.R2(cons, box(tid, ts[0]),
        new Con.R2(cons, head1, spine(cons, tid, nil, ts[1])));
    Con.R2 wantCell = (Con.R2) ((Con.R2) stuck1).r1;
    f.fuel = 100;
    f.r[0] = "sentinel";
    check("elem-head-stuck-second",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), stuck1,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == wantCell
            && head1.stateAcquire() == Thunk.UNEVALUATED,
        "advanced=" + (f.r[0] == wantCell));
    // Foreign (non-ThreadId) evaluated head stops the same way, never coerces.
    Thunk foreign = publishedThunk("not-a-thread-id");
    Object stuck2 = new Con.R2(cons, box(tid, ts[0]), new Con.R2(cons, foreign, nil));
    Con.R2 wantCell2 = (Con.R2) ((Con.R2) stuck2).r1;
    f.fuel = 100;
    check("elem-head-foreign",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), stuck2,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == wantCell2,
        "advanced=" + (f.r[0] == wantCell2));
    // Raising head (published RaiseClosure): opaque stop, never forced.
    Thunk raisingHead = freshThunk();
    raisingHead.publishRaise(new HsException(
        HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow()));
    Object stuck3 = new Con.R2(cons, box(tid, ts[0]),
        new Con.R2(cons, raisingHead, nil));
    Con.R2 wantCell3 = (Con.R2) ((Con.R2) stuck3).r1;
    f.fuel = 100;
    check("elem-head-raising",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), stuck3,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == wantCell3,
        "advanced=" + (f.r[0] == wantCell3));
    // Unevaluated spine tail (a lazy filter-like thunk): ADVANCED with the tail.
    Thunk tail = freshThunk();
    Object stuck4 = new Con.R2(cons, box(tid, ts[0]), tail);
    f.fuel = 100;
    check("elem-tail-thunk",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), stuck4,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == tail && tail.stateAcquire() == Thunk.UNEVALUATED,
        "tail=" + tail.stateAcquire());
    // Raising spine tail: same opaque stop.
    Thunk raisingTail = freshThunk();
    raisingTail.publishRaise(new HsException(
        HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow()));
    Object stuck5 = new Con.R2(cons, box(tid, ts[0]), raisingTail);
    f.fuel = 100;
    check("elem-tail-raising",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), stuck5,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == raisingTail,
        "advanced=" + (f.r[0] == raisingTail));
  }

  // ---------------------------------------------------------- elem refusals

  static void elemDictRefusals() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 2);
    ThreadId[] ts = holders(fs);
    Object list = spine(cons, tid, nil, ts);
    Fiber f = s.newFiber(0);

    // User-defined Eq dictionary (different method name): never the fast path.
    Pap userEq = Pap.ofFunction(eqMethodInfo("GHC.Internal.Classes.$fEqChar_$c=="));
    Pap userNe = Pap.ofFunction(eqMethodInfo("GHC.Internal.Classes.$fEqChar_$c/="));
    Object userDict = new Con.R2(eqDictInfo(), userEq, userNe);
    f.r[0] = "sentinel";
    f.fuel = 100;
    check("elem-user-dict",
        ThreadObserveOps.elemThreadId(f, userDict, box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel" && f.fuel == 100,
        "r0=" + f.r[0]);
    // A section of the canonical method (one arg captured) is not the method.
    Pap section = (Pap) eqMethodPap().applyRef(box(tid, ts[0]));
    Object sectionDict = new Con.R2(eqDictInfo(), section, neMethodPap());
    f.r[0] = "sentinel";
    check("elem-section-dict",
        ThreadObserveOps.elemThreadId(f, sectionDict, box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel",
        "r0=" + f.r[0]);
    // Non-Pap method field.
    Object conMethodDict =
        new Con.R2(eqDictInfo(), new Con.C0(falseInfo()), neMethodPap());
    f.r[0] = "sentinel";
    check("elem-con-method-dict",
        ThreadObserveOps.elemThreadId(f, conMethodDict, box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel",
        "r0=" + f.r[0]);
    // Non-constructor dictionary.
    f.r[0] = "sentinel";
    check("elem-pap-dict",
        ThreadObserveOps.elemThreadId(f, eqMethodPap(), box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel",
        "r0=" + f.r[0]);
    // Unevaluated dictionary thunk: never forced.
    Thunk dictThunk = freshThunk();
    f.r[0] = "sentinel";
    check("elem-thunk-dict",
        ThreadObserveOps.elemThreadId(f, dictThunk, box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel"
            && dictThunk.stateAcquire() == Thunk.UNEVALUATED,
        "dict=" + dictThunk.stateAcquire());
    // Unevaluated method field inside an evaluated dictionary.
    Thunk methodThunk = freshThunk();
    Object lazyMethodDict = new Con.R2(eqDictInfo(), methodThunk, neMethodPap());
    f.r[0] = "sentinel";
    check("elem-thunk-method",
        ThreadObserveOps.elemThreadId(f, lazyMethodDict, box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel"
            && methodThunk.stateAcquire() == Thunk.UNEVALUATED,
        "method=" + methodThunk.stateAcquire());
  }

  static void elemNeedleAndShapeRefusals() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 2);
    ThreadId[] ts = holders(fs);
    Object dict = canonicalDict();
    Object list = spine(cons, tid, nil, ts);
    Fiber f = s.newFiber(0);

    // Unevaluated needle: never forced.
    Thunk needle = freshThunk();
    f.r[0] = "sentinel";
    check("elem-thunk-needle",
        ThreadObserveOps.elemThreadId(f, dict, needle, list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel"
            && needle.stateAcquire() == Thunk.UNEVALUATED,
        "needle=" + needle.stateAcquire());
    // Non-ThreadId needle.
    Object badNeedle = new Con.R1(tid, fs[0]);
    f.r[0] = "sentinel";
    check("elem-foreign-needle",
        ThreadObserveOps.elemThreadId(f, dict, badNeedle, list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel",
        "r0=" + f.r[0]);
    // Foreign constructor mid-spine stops by identity, never by tag.
    Info tupleInfo = conInfo("GHC.Internal.Tuple", "(,)", 1,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
    Object foreignCell = new Con.R2(tupleInfo, box(tid, ts[0]), nil);
    Object mixed = new Con.R2(cons, box(tid, ts[1]), foreignCell);
    Fiber ghost = s.newFiber(0);
    ThreadId absent = ThreadId.forFiber(ghost);
    f.fuel = 100;
    check("elem-foreign-cons",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), mixed,
            cons, nilI, nil, falseCon, trueCon) == ListOps.ADVANCED
            && f.r[0] == foreignCell,
        "advanced=" + (f.r[0] == foreignCell));
    // Foreign nullary (right tag, wrong identity) is not [].
    Info otherNilInfo = conInfo("Other.Module", "[]", 1, new byte[0], new String[0]);
    Object otherNil = new Con.C0(otherNilInfo);
    f.r[0] = "sentinel";
    f.fuel = 100;
    check("elem-foreign-nil",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), otherNil,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel",
        "r0=" + f.r[0]);
    // A fresh canonical [] (same info, different object) still terminates.
    Object freshNil = new Con.C0(nilI);
    f.fuel = 100;
    check("elem-fresh-nil",
        ThreadObserveOps.elemThreadId(f, dict, box(tid, absent), freshNil,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && f.r[0] == falseCon,
        "r0=" + f.r[0]);
    // Null arguments refuse without touching registers.
    f.r[0] = "sentinel";
    f.w[0] = -1L;
    check("elem-nulls",
        ThreadObserveOps.elemThreadId(null, dict, box(tid, ts[0]), list,
                cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && ThreadObserveOps.elemThreadId(f, null, box(tid, ts[0]), list,
                cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && ThreadObserveOps.elemThreadId(f, dict, null, list,
                cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), null,
                cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), list,
                null, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), list,
                cons, nilI, nil, null, trueCon) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel" && f.w[0] == -1L,
        "r0=" + f.r[0]);
  }

  // ---------------------------------------------------------- elem guards

  static void elemGuards() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Object falseCon = new Con.C0(falseInfo());
    Object trueCon = new Con.C0(trueInfo());
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 3);
    ThreadId[] ts = holders(fs);
    Object dict = canonicalDict();
    Object list = spine(cons, tid, nil, ts);

    // Each guard trips to NO_PROGRESS with registers untouched, even though
    // the spine is fully evaluated and matching. (Checking mode needs a
    // dedicated fiber; see below.)
    String[] names = {"skipAsync", "delivering", "pending", "deferred", "inbox"};
    for (int i = 0; i < names.length; i++) {
      Fiber f = s.newFiber(0);
      switch (i) {
        case 0 -> f.skipAsyncPoll = true;
        case 1 -> f.deliveringAsync = true;
        case 2 -> f.enqueueAsync(new AsyncReq(1L,
            new HsException(HsException.STACK_OVERFLOW,
                RtsExceptions.stackOverflow()),
            "w9-test"));
        case 3 -> f.deferredAsync = new AsyncReq(2L,
            new HsException(HsException.STACK_OVERFLOW,
                RtsExceptions.stackOverflow()),
            "w9-test");
        default -> s.caps.get(f.capId).inboxPending = true;
      }
      f.r[0] = "sentinel";
      f.fuel = 100;
      int status = ThreadObserveOps.elemThreadId(f, dict, box(tid, ts[0]), list,
          cons, nilI, nil, falseCon, trueCon);
      s.caps.get(f.capId).inboxPending = false;
      check("elem-guard-" + names[i],
          status == ListOps.NO_PROGRESS && f.r[0] == "sentinel" && f.fuel == 100,
          "status=" + status);
    }
    // Checking mode: same refusal on its own fiber.
    Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 64, true);
    checking.scheduler = s;
    checking.capId = 0;
    checking.r[0] = "sentinel";
    check("elem-guard-checking",
        ThreadObserveOps.elemThreadId(checking, dict, box(tid, ts[0]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.NO_PROGRESS
            && checking.r[0] == "sentinel",
        "r0=" + checking.r[0]);
    // Allocation-limit mode still fires: the loop allocates nothing.
    Fiber limited = s.newFiber(0);
    limited.allocLimitEnabled = true;
    limited.fuel = 100;
    check("elem-alloc-limit-fires",
        ThreadObserveOps.elemThreadId(limited, dict, box(tid, ts[1]), list,
            cons, nilI, nil, falseCon, trueCon) == ListOps.DONE
            && limited.r[0] == trueCon,
        "r0=" + limited.r[0]);
  }

  // ---------------------------------------------------------- wlenAcc

  static void wlenAccHits() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 5);
    ThreadId[] ts = holders(fs);
    Object list = spine(cons, tid, nil, ts);
    Fiber f = s.newFiber(0);

    f.fuel = 100;
    f.w[0] = -1L;
    check("wlen-five",
        ThreadObserveOps.wlenAcc(f, list, 10L, cons, nilI, nil) == ListOps.DONE
            && f.w[0] == 15L && f.fuel == 95,
        "w0=" + f.w[0] + " fuel=" + f.fuel);
    f.fuel = 100;
    check("wlen-empty",
        ThreadObserveOps.wlenAcc(f, nil, 7L, cons, nilI, nil) == ListOps.DONE
            && f.w[0] == 7L && f.fuel == 100,
        "w0=" + f.w[0]);
    // Evaluated indirections on the spine still hit.
    Con.R2 head = (Con.R2) list;
    Object indSpine = publishedThunk(publishedThunk(
        new Con.R2(cons, publishedThunk(head.r0), publishedThunk(head.r1))));
    f.fuel = 100;
    check("wlen-indirections",
        ThreadObserveOps.wlenAcc(f, indSpine, 0L, cons, nilI, nil) == ListOps.DONE
            && f.w[0] == 5L,
        "w0=" + f.w[0]);
  }

  static void wlenAccStops() {
    Info tid = threadIdInfo();
    Info cons = consInfo();
    Info nilI = nilInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = scheduler();
    Fiber[] fs = fibers(s, 4);
    ThreadId[] ts = holders(fs);
    Object list = spine(cons, tid, nil, ts);
    Fiber f = s.newFiber(0);

    // Filter-like thunked tail: ADVANCED with the tail and the partial count.
    Thunk tail = freshThunk();
    Object partial = new Con.R2(cons, box(tid, ts[0]),
        new Con.R2(cons, box(tid, ts[1]), tail));
    f.fuel = 100;
    f.r[0] = "sentinel";
    check("wlen-thunk-tail",
        ThreadObserveOps.wlenAcc(f, partial, 3L, cons, nilI, nil) == ListOps.ADVANCED
            && f.r[0] == tail && f.w[0] == 5L
            && tail.stateAcquire() == Thunk.UNEVALUATED,
        "w0=" + f.w[0]);
    // Fuel 2 over 4 cells: stops at the third cell with acc advanced by 2.
    Con.R2 third =
        (Con.R2) ((Con.R2) ((Con.R2) list).r1).r1;
    f.fuel = 2;
    check("wlen-fuel",
        ThreadObserveOps.wlenAcc(f, list, 0L, cons, nilI, nil) == ListOps.ADVANCED
            && f.r[0] == third && f.w[0] == 2L && f.fuel == 0,
        "advanced=" + (f.r[0] == third) + " w0=" + f.w[0]);
    // Resuming from the published suffix completes.
    f.fuel = 100;
    check("wlen-resume",
        ThreadObserveOps.wlenAcc(f, f.r[0], f.w[0], cons, nilI, nil) == ListOps.DONE
            && f.w[0] == 4L,
        "w0=" + f.w[0]);
    // Zero fuel at entry: untouched NO_PROGRESS.
    f.fuel = 0;
    f.r[0] = "sentinel";
    f.w[0] = -1L;
    check("wlen-fuel-zero",
        ThreadObserveOps.wlenAcc(f, list, 0L, cons, nilI, nil) == ListOps.NO_PROGRESS
            && f.r[0] == "sentinel" && f.w[0] == -1L,
        "w0=" + f.w[0]);
    // Guards trip with registers untouched.
    Fiber guarded = s.newFiber(0);
    guarded.skipAsyncPoll = true;
    guarded.r[0] = "sentinel";
    guarded.w[0] = -1L;
    check("wlen-guard-skip",
        ThreadObserveOps.wlenAcc(guarded, list, 0L, cons, nilI, nil)
                == ListOps.NO_PROGRESS
            && guarded.r[0] == "sentinel" && guarded.w[0] == -1L,
        "w0=" + guarded.w[0]);
    Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 64, true);
    checking.scheduler = s;
    checking.capId = 0;
    checking.r[0] = "sentinel";
    check("wlen-guard-checking",
        ThreadObserveOps.wlenAcc(checking, list, 0L, cons, nilI, nil)
                == ListOps.NO_PROGRESS
            && checking.r[0] == "sentinel",
        "r0=" + checking.r[0]);
    s.caps.get(guarded.capId).inboxPending = true;
    guarded.skipAsyncPoll = false;
    guarded.r[0] = "sentinel";
    int inboxStatus =
        ThreadObserveOps.wlenAcc(guarded, list, 0L, cons, nilI, nil);
    s.caps.get(guarded.capId).inboxPending = false;
    check("wlen-guard-inbox", inboxStatus == ListOps.NO_PROGRESS
        && guarded.r[0] == "sentinel", "status=" + inboxStatus);
    // Allocation-limit mode still fires: no allocation on any path.
    Fiber limited = s.newFiber(0);
    limited.allocLimitEnabled = true;
    limited.fuel = 100;
    check("wlen-alloc-limit-fires",
        ThreadObserveOps.wlenAcc(limited, list, 1L, cons, nilI, nil) == ListOps.DONE
            && limited.w[0] == 5L,
        "w0=" + limited.w[0]);
    // Nulls refuse.
    Fiber n = s.newFiber(0);
    n.r[0] = "sentinel";
    n.w[0] = -1L;
    check("wlen-nulls",
        ThreadObserveOps.wlenAcc(null, list, 0L, cons, nilI, nil) == ListOps.NO_PROGRESS
            && ThreadObserveOps.wlenAcc(n, null, 0L, cons, nilI, nil)
                == ListOps.NO_PROGRESS
            && ThreadObserveOps.wlenAcc(n, list, 0L, null, nilI, nil)
                == ListOps.NO_PROGRESS
            && n.r[0] == "sentinel" && n.w[0] == -1L,
        "touched");
    // Fresh canonical [] (same info) terminates; foreign nullary refuses.
    Object freshNil = new Con.C0(nilI);
    n.fuel = 100;
    check("wlen-fresh-nil",
        ThreadObserveOps.wlenAcc(n, freshNil, 2L, cons, nilI, nil) == ListOps.DONE
            && n.w[0] == 2L,
        "w0=" + n.w[0]);
    Info otherNilInfo = conInfo("Other.Module", "[]", 1, new byte[0], new String[0]);
    n.r[0] = "sentinel";
    check("wlen-foreign-nil",
        ThreadObserveOps.wlenAcc(n, new Con.C0(otherNilInfo), 2L, cons, nilI, nil)
                == ListOps.NO_PROGRESS
            && n.r[0] == "sentinel",
        "r0=" + n.r[0]);
  }

  // ---------------------------------------------------------- main

  public static int run() {
    FAILURES.clear();
    checks = 0;
    elemHits();
    elemIndirections();
    elemBottomShortCircuit();
    elemFuelAdvance();
    elemLongListTerminates();
    elemSelfCycleStops();
    elemUnevaluatedStops();
    elemDictRefusals();
    elemNeedleAndShapeRefusals();
    elemGuards();
    wlenAccHits();
    wlenAccStops();
    System.out.println("wave9listopscheck-checks " + checks);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int failures;
    try {
      failures = run();
    } catch (Exception e) {
      System.out.println("FAIL wave9-harness: " + e);
      e.printStackTrace(System.out);
      System.exit(1);
      return;
    }
    if (failures != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
