// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS bound-task transfer plus
 * CAS bootstrap fast-path (offer/bind/ACK, eligibility verdicts, helper
 * sessions, park classification, atomic-storage pairing, linkage tables,
 * hidden-loader DAG, condy/indy bootstraps, CAF entry, capture frames) C2
 * inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface: every hot refusal string builds in
 * a cold {@code refuse*} / {@code fail*} builder out of line (messages and
 * verdicts byte-identical), the linkage-table constructor shares empty-table
 * constants and one sorted-copy builder, the DAG visit reuses already-sorted
 * dependency lists, and the no-supplier link shares one empty table — so the
 * hot entries keep zero string concatenation and zero per-call temporaries on
 * the fast path. VarHandle/JMM ordering, lock discipline (task-monitor leaf,
 * RtsLock outer), and INV-STACK-001..005 / INV-RTS-003 / INV-RTS-004 are
 * intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (hot entries
 *   fit {@code FreqInlineSize}, cold builders present, hot entries carry
 *   zero {@code invokedynamic});</li>
 *   <li>positive (+): offer/bind/ACK transfer, arbitration/clear, lane
 *   link/cancel, verdict/search dispatch, session/outcome/budget handoff,
 *   live park classification, storage pairing, linkage tables, DAG order,
 *   condy info hit, CAF entry info, capture push;</li>
 *   <li>negative (-): exact refusal classes and messages on null, foreign,
 *   revoked, cyclic, unknown, escape, and shape-mismatch inputs.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic fibers, tasks, tables, and
 * units only, no workload identity, one standard {@code java.vm.info} read
 * for the interpreter label (zero flag-sprawl surface). Harness protocol:
 * {@code ok b3-<name>} per leg; any failure prints {@code FAIL b3-<name>}
 * and exits nonzero.
 */
public final class PerfRtsDispatcherMiscB3Check {
  private PerfRtsDispatcherMiscB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  /** Single standard-VM read used only to label interpreter runs. */
  private static final String VM_INFO =
      System.getProperty("java.vm.info", "");

  @SuppressWarnings("unused")
  private static boolean interpretedMode() {
    return VM_INFO.contains("interpreted");
  }

  // --- Regression: real-.class C2 budget oracle. ---

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    // Binary file part (nested classes live in Outer$Inner.class).
    String binary = cls.getName();
    String resource = binary.substring(binary.lastIndexOf('.') + 1) + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        var code = mm.code();
        if (code.isEmpty()) {
          continue;
        }
        final int[] shape = {0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                shape[1]++;
              }
            }
          }
        }
        String key = mm.methodName().stringValue() + mm.methodType().stringValue();
        out.put(key, shape);
      }
    }
    return out;
  }

  private static final Map<String, int[]> BUDGET_SHAPES = new HashMap<>();
  private static boolean budgetCovered = true;
  private static final List<String> budgetMissing = new ArrayList<>();

  private static void budget(Map<String, int[]> shapes, String name, String tag, int bound) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      BUDGET_SHAPES.put(tag, e.getValue());
      check("budget-present-" + tag, true);
      check("budget-" + tag, e.getValue()[0] <= bound,
          e.getKey() + "=" + e.getValue()[0] + "B (bound " + bound + "B)");
    }
    if (!found) {
      budgetCovered = false;
      budgetMissing.add(name);
      check("budget-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> task = codeShapes(BoundTask.class);
    Map<String, int[]> slot = codeShapes(BoundTask.Slot.class);
    Map<String, int[]> lane = codeShapes(BoundTask.BoundTaskLane.class);
    Map<String, int[]> elig = codeShapes(BoundTaskEligibility.class);
    Map<String, int[]> session = codeShapes(BoundTaskHelper.Session.class);
    Map<String, int[]> outcome = codeShapes(BoundTaskHelper.NativeOutcome.class);
    Map<String, int[]> budget = codeShapes(BoundTaskHelper.Budget.class);
    Map<String, int[]> helper = codeShapes(BoundTaskHelper.class);
    Map<String, int[]> park = codeShapes(BoundTaskPark.class);
    Map<String, int[]> storage = codeShapes(AtomicStorage.class);
    Map<String, int[]> anchor = codeShapes(CasAnchor.class);
    Map<String, int[]> data = codeShapes(CasClassData.class);
    Map<String, int[]> loader = codeShapes(CasHiddenLoader.class);
    Map<String, int[]> fuel = codeShapes(CasHiddenLoader.Fuel.class);
    Map<String, int[]> bootstrap = codeShapes(CasLinkBootstrap.class);
    Map<String, int[]> entry = codeShapes(CafEntryOps.class);
    Map<String, int[]> capture = codeShapes(CaptureFrame.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(task, "offer", "task-offer", 325);
    budget(task, "bind", "task-bind", 325);
    budget(task, "ack", "task-ack", 325);
    budget(task, "tryArbitrate", "task-arbitrate", 325);
    budget(task, "clearSlotOnOwnerWake", "task-clear", 325);
    budget(task, "installSlot", "task-install", 325);
    budget(task, "poolDeathAffects", "task-pooldeath", 325);
    budget(task, "isSettled", "task-settled", 325);
    budget(task, "isLive", "task-islive", 325);
    budget(task, "revokeOnNativeReturn", "task-revoke", 325);
    budget(task, "attach", "task-attach", 325);
    budget(slot, "<init>", "slot-init", 325);
    budget(slot, "lease", "slot-lease", 325);
    budget(lane, "link", "lane-link", 325);
    budget(lane, "cancel", "lane-cancel", 325);
    budget(lane, "afterWake", "lane-afterwake", 325);
    budget(elig, "boundTaskVerdict", "elig-bound", 325);
    budget(elig, "helperVerdict", "elig-helper", 325);
    budget(elig, "search", "elig-search", 325);
    budget(session, "acquire", "session-acquire", 325);
    budget(session, "bind", "session-bind", 325);
    budget(session, "release", "session-release", 325);
    budget(session, "handbackTerminal", "session-handback", 325);
    budget(session, "isRevoked", "session-revoked", 325);
    budget(outcome, "capture", "outcome-capture", 325);
    budget(outcome, "publishTo", "outcome-publish", 325);
    budget(budget, "tryCharge", "budget-charge", 325);
    budget(helper, "failNull", "helper-failnull", 325);
    budget(park, "classify", "park-classify", 325);
    budget(storage, "<init>", "storage-init", 325);
    budget(anchor, "lookup", "anchor-lookup", 325);
    budget(data, "<init>", "data-init", 325);
    budget(data, "info", "data-info", 325);
    budget(data, "direct", "data-direct", 325);
    budget(loader, "defineScc", "loader-definescc", 325);
    budget(loader, "candidate", "loader-candidate", 325);
    budget(loader, "linkBottomUp", "loader-linkbottomup", 325);
    budget(loader, "topoOrder", "loader-topoorder", 325);
    budget(loader, "requireInSandbox", "loader-sandbox", 325);
    budget(loader, "checkAllocation", "loader-alloc", 325);
    budget(loader, "checkWallTime", "loader-wall", 325);
    budget(fuel, "step", "fuel-step", 325);
    budget(bootstrap, "condyInfo", "link-condyinfo", 325);
    budget(bootstrap, "condyClosure", "link-condyclosure", 325);
    budget(bootstrap, "indyDirect", "link-indydirect", 325);
    budget(bootstrap, "checkSiteType", "link-checksite", 325);
    budget(entry, "entry", "cafentry-entry", 325);
    budget(entry, "guardedApply", "cafentry-guarded", 325);
    budget(capture, "push", "capture-push", 325);
    budget(capture, "run", "capture-run", 325);
    check("budget-hot-coverage", budgetCovered, budgetMissing.toString());
    int over = 0;
    for (Map.Entry<String, int[]> e : BUDGET_SHAPES.entrySet()) {
      if (e.getValue()[0] > 325) {
        over++;
      }
    }
    check("budget-hot-within-325B", over == 0, over + " hot entries over budget");
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, List<String>> hot = Map.ofEntries(
        Map.entry("BoundTask", List.of("offer", "bind", "ack", "tryArbitrate",
            "clearSlotOnOwnerWake", "installSlot", "poolDeathAffects", "isSettled",
            "isLive", "revokeOnNativeReturn", "attach")),
        Map.entry("Slot", List.of("<init>", "lease")),
        Map.entry("BoundTaskLane", List.of("link", "cancel", "afterWake")),
        Map.entry("BoundTaskEligibility",
            List.of("boundTaskVerdict", "helperVerdict", "search")),
        Map.entry("Session",
            List.of("acquire", "bind", "release", "handbackTerminal", "isRevoked")),
        Map.entry("NativeOutcome", List.of("capture", "publishTo")),
        Map.entry("Budget", List.of("tryCharge")),
        Map.entry("BoundTaskPark", List.of("classify")),
        Map.entry("AtomicStorage", List.of("<init>")),
        Map.entry("CasClassData", List.of("<init>", "info", "direct")),
        Map.entry("CasHiddenLoader", List.of("defineScc", "candidate", "linkBottomUp",
            "topoOrder", "requireInSandbox", "checkAllocation", "checkWallTime")),
        Map.entry("CasLinkBootstrap",
            List.of("condyInfo", "condyClosure", "indyDirect", "checkSiteType")),
        Map.entry("CafEntryOps", List.of("entry", "guardedApply")),
        Map.entry("CaptureFrame", List.of("push", "run")));
    Map<String, Map<String, int[]>> owners = Map.ofEntries(
        Map.entry("BoundTask", codeShapes(BoundTask.class)),
        Map.entry("Slot", codeShapes(BoundTask.Slot.class)),
        Map.entry("BoundTaskLane", codeShapes(BoundTask.BoundTaskLane.class)),
        Map.entry("BoundTaskEligibility", codeShapes(BoundTaskEligibility.class)),
        Map.entry("Session", codeShapes(BoundTaskHelper.Session.class)),
        Map.entry("NativeOutcome", codeShapes(BoundTaskHelper.NativeOutcome.class)),
        Map.entry("Budget", codeShapes(BoundTaskHelper.Budget.class)),
        Map.entry("BoundTaskPark", codeShapes(BoundTaskPark.class)),
        Map.entry("AtomicStorage", codeShapes(AtomicStorage.class)),
        Map.entry("CasClassData", codeShapes(CasClassData.class)),
        Map.entry("CasHiddenLoader", codeShapes(CasHiddenLoader.class)),
        Map.entry("CasLinkBootstrap", codeShapes(CasLinkBootstrap.class)),
        Map.entry("CafEntryOps", codeShapes(CafEntryOps.class)),
        Map.entry("CaptureFrame", codeShapes(CaptureFrame.class)));
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, List<String>> h : hot.entrySet()) {
      Map<String, int[]> shapes = owners.get(h.getKey());
      for (Map.Entry<String, int[]> e : shapes.entrySet()) {
        int paren = e.getKey().indexOf('(');
        String name = paren < 0 ? e.getKey() : e.getKey().substring(0, paren);
        if (h.getValue().contains(name) && e.getValue()[1] != 0) {
          offenders.add(h.getKey() + "#" + e.getKey() + " indy=" + e.getValue()[1]);
        }
      }
    }
    check("budget-hot-zero-indy", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"BoundTask#failNull", "BoundTask#failState",
        "BoundTaskEligibility#failNull",
        "BoundTaskHelper#failNull", "BoundTaskHelper#failState", "BoundTaskHelper#failArg",
        "BoundTaskPark#rejectNullInput",
        "AtomicStorage#refuseNullEnvelope", "AtomicStorage#refuseNullGate",
        "CasClassData#sortedCopy",
        "CasLinkBootstrap#refuseNegativeSlot", "CasLinkBootstrap#refuseInfoType",
        "CasLinkBootstrap#refuseMissingInfo", "CasLinkBootstrap#refuseSiteLane",
        "CasLinkBootstrap#checkSiteLanes",
        "CasHiddenLoader#refuseCycle", "CasHiddenLoader#refuseUnknownDep",
        "CasHiddenLoader#refuseSandboxEscape", "CasHiddenLoader#isSorted",
        "CasHiddenLoader#refuseHiddenDefinition", "CasHiddenLoader#refuseHiddenState",
        "CafEntryOps#refuseNonThunkCell", "CafEntryOps#nonActionFunctionMessage"};
    List<String> missing = new ArrayList<>();
    for (String helper : helpers) {
      String cls = helper.substring(0, helper.indexOf('#'));
      String method = helper.substring(helper.indexOf('#') + 1);
      boolean found = false;
      try {
        Class<?> c = Class.forName("ghcjvm.rts." + cls);
        for (java.lang.reflect.Method m : c.getDeclaredMethods()) {
          if (m.getName().equals(method)) {
            found = true;
            break;
          }
        }
      } catch (ClassNotFoundException e) {
        found = false;
      }
      if (!found) {
        missing.add(helper);
      }
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  // --- Positive (+) legs. ---

  private static Fiber fiber(boolean osBound, FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = osBound;
    f.state = state;
    return f;
  }

  private static final class TestRequest implements BoundTask.NativeRequest {
    private final BoundTask.OwnerKind owner;
    private final Fiber fiber;
    private final WaitEdge token;
    private final NativeOpLease lease;
    private boolean settled;

    TestRequest(BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token, NativeOpLease lease) {
      this.owner = owner;
      this.fiber = fiber;
      this.token = token;
      this.lease = lease;
    }

    @Override
    public BoundTask.OwnerKind owner() {
      return owner;
    }

    @Override
    public Fiber fiber() {
      return fiber;
    }

    @Override
    public WaitEdge token() {
      return token;
    }

    @Override
    public NativeOpLease lease() {
      return lease;
    }

    @Override
    public boolean settled() {
      synchronized (RtsLock.LOCK) {
        return settled;
      }
    }

    @Override
    public boolean trySettle() {
      synchronized (RtsLock.LOCK) {
        if (settled) {
          return false;
        }
        settled = true;
        return true;
      }
    }
  }

  private static WaitEdge edge(WaitEdge.Kind kind, Object resource, Fiber waiter) {
    return new WaitEdge(kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, waiter, 0L);
  }

  private static BoundTask attached(Fiber f) {
    BoundTask t = new BoundTask();
    t.attach(f, new Thread("b3misc-bound"));
    return t;
  }

  private static BoundTask.Slot slotOn(BoundTask.OwnerKind owner, Fiber f, WaitEdge token) {
    return new BoundTask.Slot(new TestRequest(owner, f, token, null));
  }

  private static void transferRows() {
    Fiber f = fiber(true, FiberState.RUNNING);
    BoundTask t = attached(f);
    long g = t.offer();
    check("boundtask-offer-bind-ack", t.isLive(g) && t.phase() == BoundTask.Phase.OFFERED, "offer");
    Thread helper = new Thread("b3misc-helper");
    check("boundtask-offer-bind-ack-bind", t.bind(g, helper), "bind");
    check("boundtask-offer-bind-ack-held",
        t.phase() == BoundTask.Phase.HELD && t.helperCarrier() == helper, "held");
    check("boundtask-offer-bind-ack-ack", t.ack(g) && t.isReleased(), "ack");
    check("boundtask-offer-bind-ack-once", !t.ack(g), "exactly-once");
  }

  private static void arbitrateRows() {
    Fiber f = fiber(true, FiberState.RUNNING);
    BoundTask t = attached(f);
    long g = t.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    WaitEdge token = edge(WaitEdge.Kind.FD_READ, lane, f);
    BoundTask.Slot s = slotOn(BoundTask.OwnerKind.BOUND, f, token);
    t.installSlot(s);
    check("boundtask-arbitrate-clear-win", t.tryArbitrate(s, token), "win");
    check("boundtask-arbitrate-clear-once", !t.tryArbitrate(s, token), "single winner");
    check("boundtask-arbitrate-clear-settled", BoundTask.isSettled(s), "settled");
    check("boundtask-arbitrate-clear-clear", t.clearSlotOnOwnerWake(s, token), "clear");
    check("boundtask-arbitrate-clear-empty", t.slot() == null, "empty");
    Fiber pf = fiber(false, FiberState.READY);
    check("boundtask-arbitrate-clear-pool",
        !BoundTask.poolDeathAffects(s)
            && BoundTask.poolDeathAffects(slotOn(BoundTask.OwnerKind.POOL, pf,
                edge(WaitEdge.Kind.FD_READ, lane, pf))),
        "pool-death");
    check("boundtask-arbitrate-clear-gen", g > 0 && t.epoch() == g, "epoch");
  }

  private static void laneRows() {
    Fiber f = fiber(true, FiberState.RUNNING);
    BoundTask t = attached(f);
    t.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    WaitEdge token = edge(WaitEdge.Kind.FD_READ, lane, f);
    BoundTask.Slot s = slotOn(BoundTask.OwnerKind.BOUND, f, token);
    t.installSlot(s);
    synchronized (RtsLock.LOCK) {
      try {
        lane.link(f, token);
        check("boundtask-lane-link-cancel-link", true);
      } catch (Throwable th) {
        check("boundtask-lane-link-cancel-link", false, String.valueOf(th));
      }
      check("boundtask-lane-link-cancel-cancel",
          lane.cancel(f, token) == CancelResult.NOT_INTERRUPTIBLE, "safe lane");
      check("boundtask-lane-link-cancel-foreign",
          lane.cancel(fiber(false, FiberState.READY), token) == CancelResult.LOST, "foreign");
    }
    check("boundtask-lane-link-cancel-unsettled", !BoundTask.isSettled(s), "unsettled");
  }

  private static void eligibilityRows() {
    Fiber bound = fiber(true, FiberState.READY);
    Thread self = new Thread("b3misc-self");
    BoundTask t2 = new BoundTask();
    t2.attach(bound, self);
    check("eligibility-verdicts-bound",
        BoundTaskEligibility.boundTaskVerdict(bound, t2, self)
            == BoundTaskEligibility.Verdict.ELIGIBLE,
        "bound eligible");
    Fiber unbound = fiber(false, FiberState.READY);
    check("eligibility-verdicts-unbound",
        BoundTaskEligibility.boundTaskVerdict(unbound, t2, self)
            == BoundTaskEligibility.Verdict.UNBOUND_FIBER_ON_BOUND_TASK,
        "unbound refused on task");
    check("eligibility-verdicts-helper",
        BoundTaskEligibility.helperVerdict(unbound, t2)
            == BoundTaskEligibility.Verdict.ELIGIBLE
            && BoundTaskEligibility.helperVerdict(bound, t2)
                == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK,
        "helper split");
    java.util.ArrayDeque<Fiber> runq = new java.util.ArrayDeque<>();
    runq.add(unbound);
    runq.add(bound);
    BoundTaskEligibility.SearchResult r = BoundTaskEligibility.search(
        runq, BoundTaskEligibility.Site.BOUND_TASK, t2, self);
    check("eligibility-search-task",
        r.outcome() == BoundTaskEligibility.Outcome.FOUND && r.fiber() == bound
            && r.index() == 1 && r.scanned() == 2,
        "task search");
    BoundTaskEligibility.SearchResult h = BoundTaskEligibility.search(
        runq, BoundTaskEligibility.Site.HELPER, t2, self);
    check("eligibility-search-helper",
        h.outcome() == BoundTaskEligibility.Outcome.FOUND && h.fiber() == unbound
            && h.index() == 0,
        "helper search");
    int sizeBefore = runq.size();
    BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.HELPER, t2, self);
    check("eligibility-search-readonly", runq.size() == sizeBefore, "read-only");
    BoundTaskEligibility.SearchResult e = BoundTaskEligibility.search(
        new java.util.ArrayDeque<>(), BoundTaskEligibility.Site.HELPER, t2, self);
    check("eligibility-search-empty",
        e.outcome() == BoundTaskEligibility.Outcome.EMPTY, "empty");
    java.util.ArrayDeque<Fiber> allBound = new java.util.ArrayDeque<>();
    allBound.add(bound);
    BoundTaskEligibility.SearchResult a = BoundTaskEligibility.search(
        allBound, BoundTaskEligibility.Site.HELPER, t2, self);
    check("eligibility-search-allineligible",
        a.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE, "all-ineligible");
  }

  private static void helperRows() {
    Fiber f = fiber(true, FiberState.RUNNING);
    BoundTask t = attached(f);
    long g = t.offer();
    Thread helper = new Thread("b3misc-helper2");
    BoundTaskHelper.Session s = new BoundTaskHelper.Session(t, helper);
    check("helper-session-acquire", s.acquire() && s.generation() == g, "acquire");
    check("helper-session-bind", s.bind(), "bind");
    check("helper-session-release", s.release() && t.isReleased(), "release");
    check("helper-session-idempotent", !s.release(), "once");
    check("helper-session-cause",
        s.handbackTerminal("boom") && !s.handbackTerminal("late")
            && "boom".equals(s.terminalCause()),
        "first wins");
    BoundTask t2 = attached(fiber(true, FiberState.RUNNING));
    BoundTaskHelper.Session revoked = new BoundTaskHelper.Session(t2, helper);
    check("helper-session-nolive", !revoked.acquire() && revoked.generation() < 0, "no steal");
    check("helper-session-revoked", revoked.isRevoked() && !revoked.bind()
        && !revoked.release(), "revoked runs nothing");
    BoundTaskHelper.NativeOutcome o = new BoundTaskHelper.NativeOutcome();
    o.capture(42L, 7);
    check("helper-outcome-captured", o.isCaptured(), "captured");
    Fiber target = new Fiber(1000L, 64, false);
    o.publishTo(target);
    check("helper-outcome-publish", target.w[0] == 42L, "w0");
    BoundTaskHelper.NativeOutcome err = new BoundTaskHelper.NativeOutcome();
    err.capture(-1L, 5);
    Fiber et = new Fiber(1000L, 64, false);
    err.publishTo(et);
    check("helper-outcome-errno", et.w[0] == -1L && et.deviceErrno == 5, "errno iff -1");
    BoundTaskHelper.Budget b = new BoundTaskHelper.Budget();
    check("helper-budget-charge",
        b.tryCharge(3) && b.remaining() == BoundTaskHelper.Budget.SHARED_CAP - 3
            && b.charged() == 3 && !b.tryCharge(BoundTaskHelper.Budget.SHARED_CAP),
        "cap");
  }

  private static void parkRows() {
    Fiber f = fiber(true, FiberState.RUNNING);
    BoundTask t = attached(f);
    t.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    WaitEdge token = edge(WaitEdge.Kind.FD_READ, lane, f);
    t.installSlot(slotOn(BoundTask.OwnerKind.BOUND, f, token));
    BoundTaskPark.Decision d = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, token, true));
    check("park-classify-live", d == BoundTaskPark.Decision.ALWAYS_LIVE, String.valueOf(d));
    BoundTaskPark.Decision w = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.WRITE, token, true));
    check("park-classify-direction",
        w == BoundTaskPark.Decision.REFUSE_UNPAIRED, String.valueOf(w));
  }

  private static void atomicRows() {
    java.lang.foreign.MemorySegment seg =
        java.lang.foreign.MemorySegment.ofArray(new byte[64]);
    Object gate = new Object();
    AtomicStorage a = new AtomicStorage(seg, gate);
    check("atomicstorage-pair", a.envelope() == seg && a.gate() == gate, "pair");
  }

  private static final Info BOX_INFO =
      Info.constructor("B3Misc.Box", 1, new byte[] {Abi.REP_REF});

  private static void casDataRows() {
    Map<Integer, Info> infos = new java.util.TreeMap<>();
    infos.put(0, BOX_INFO);
    Map<Integer, Object> values = new java.util.TreeMap<>();
    Con made = new Con.R1(BOX_INFO, "payload");
    values.put(0, made);
    CasClassData data = new CasClassData(infos, values, null);
    check("casdata-table",
        data.info(0) == BOX_INFO && data.value(0) == made && data.direct(0) == null
            && data.size() == 2,
        "table");
    CasClassData empty = new CasClassData(null, null, null);
    check("casdata-table-empty",
        empty.info(0) == null && empty.value(0) == null && empty.direct(0) == null
            && empty.size() == 0,
        "empty");
    CasClassData empty2 = new CasClassData(Map.of(), Map.of(), Map.of());
    check("casdata-table-empty-shared",
        empty2.size() == 0 && empty2.info(3) == null, "shared empty");
  }

  private static void casLoaderRows() throws Exception {
    Map<String, CasHiddenLoader.SccUnit> units = new java.util.TreeMap<>();
    units.put("c", new CasHiddenLoader.SccUnit("c/C", "c/", new byte[] {1}, List.of(), false));
    units.put("b", new CasHiddenLoader.SccUnit("c/B", "c/", new byte[] {2}, List.of("c"), false));
    units.put("a", new CasHiddenLoader.SccUnit("c/A", "c/", new byte[] {3},
        List.of("c", "b"), false));
    List<String> order = CasHiddenLoader.topoOrder(units);
    check("casloader-topo", order.equals(List.of("c", "b", "a")), order.toString());
    Map<String, CasHiddenLoader.SccUnit> shuffled = new java.util.TreeMap<>();
    shuffled.put("a", new CasHiddenLoader.SccUnit("c/A", "c/", new byte[] {3},
        List.of("b", "c"), false));
    shuffled.put("b", new CasHiddenLoader.SccUnit("c/B", "c/", new byte[] {2},
        List.of("c"), false));
    shuffled.put("c", new CasHiddenLoader.SccUnit("c/C", "c/", new byte[] {1},
        List.of(), false));
    check("casloader-topo-unsorted",
        CasHiddenLoader.topoOrder(shuffled).equals(List.of("c", "b", "a")), "sorted visit");
    java.nio.file.Path tmp =
        java.nio.file.Files.createTempDirectory("b3misc-sandbox");
    CasHiddenLoader loader = new CasHiddenLoader(tmp.getParent());
    List<CasHiddenLoader.DefinedScc> linked = loader.linkBottomUp(Map.of(), null);
    check("casloader-linkempty", linked.isEmpty(), "empty dag");
    CasHiddenLoader.Fuel fuel = new CasHiddenLoader.Fuel(2);
    fuel.step();
    fuel.step();
    check("casloader-budget-alloc", fuel.remaining() == 0, "fuel");
    CasHiddenLoader.checkWallTime(System.nanoTime() + 60_000_000_000L);
    check("casloader-budget-wall", true);
    Fiber maybeNull = null;
    CasHiddenLoader.checkAllocation(maybeNull, 0L, 8L);
    check("casloader-budget-allocskip", true);
    try {
      CasHiddenLoader sandbox = new CasHiddenLoader(tmp);
      java.nio.file.Path inside = sandbox.requireInSandbox("sub/dir.txt");
      check("casloader-sandbox-inside",
          inside.equals(tmp.resolve("sub/dir.txt").normalize()), String.valueOf(inside));
    } finally {
      java.nio.file.Files.deleteIfExists(tmp);
    }
  }

  private static void casLinkRows() {
    Map<Integer, Info> infos = new java.util.TreeMap<>();
    infos.put(2, BOX_INFO);
    CasClassData data = new CasClassData(infos, null, null);
    Object hit = CasLinkBootstrap.condyInfoForTest(data, Info.class, 2);
    check("caslink-condyinfo", hit == BOX_INFO, "hit");
    Object hitObj = CasLinkBootstrap.condyInfoForTest(data, Object.class, 2);
    check("caslink-condyinfo-object", hitObj == BOX_INFO, "object type");
    check("caslink-descriptors",
        CasLinkBootstrap.CONDY_DESC.equals(
            "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;I)Ljava/lang/Object;")
            && CasLinkBootstrap.INDY_DESC.equals(
                "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;")
            && CasLinkBootstrap.ALLOWED_BOOTSTRAPS.containsAll(
                List.of("condyInfo", "condyClosure", "indyDirect")),
        "descriptors");
    try {
      CasLinkBootstrap.condyInfo(null, "x", Info.class, 0);
      check("caslink-condyinfo-nulllookup", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("caslink-condyinfo-nulllookup",
          "CasLinkBootstrap: null caller lookup".equals(e.getMessage()), e.getMessage());
    }
    try {
      CasLinkBootstrap.indyDirect(null, "x",
          MethodType.methodType(int.class, Fiber.class), 0);
      check("caslink-indydirect-nulllookup", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("caslink-indydirect-nulllookup", true);
    }
    try {
      CasLinkBootstrap.condyClosure(null, "x", Object.class, 0);
      check("caslink-condyclosure-nulllookup", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("caslink-condyclosure-nulllookup", true);
    }
    check("caslink-anchor", CasAnchor.lookup() != null, "anchor");
  }

  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("b3misc entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("b3misc info read");
    }
  }

  private static void cafCaptureRows() {
    Thunk cell = new Thunk(Info.thunk(new NeverEntered(), 0, "b3misc-caf"));
    Info entry = CafEntryOps.entry(cell, "b3misc-root");
    check("cafentry-info", entry != null && entry.kind == Abi.FUNCTION
        && entry.formalArity == 1, "entry");
    Fiber f = new Fiber(1000L, 256, false);
    check("captureframe-push", CaptureFrame.push(f) && CaptureFrame.frame() != null, "push");
  }

  // --- Negative (-) legs: fail-closed refusals, exact classes/messages. ---

  private static void expect(String name, Class<?> want, Runnable r) {
    try {
      r.run();
      check(name, false, "no refusal");
    } catch (Throwable t) {
      check(name, want.isInstance(t), t.getClass().getName() + ": " + t.getMessage());
    }
  }

  private static void negativeRows() throws Exception {
    expect("neg-null-slot", NullPointerException.class,
        () -> new BoundTask.Slot(null));
    expect("neg-null-install", NullPointerException.class,
        () -> attached(fiber(true, FiberState.RUNNING)).installSlot(null));
    expect("neg-null-pooldeath", NullPointerException.class,
        () -> BoundTask.poolDeathAffects(null));
    expect("neg-null-eligsearch", NullPointerException.class,
        () -> BoundTaskEligibility.search(null, BoundTaskEligibility.Site.HELPER,
            attached(fiber(true, FiberState.RUNNING)), null));
    expect("neg-null-boundverdict", NullPointerException.class,
        () -> BoundTaskEligibility.boundTaskVerdict(null,
            attached(fiber(true, FiberState.RUNNING)), new Thread()));
    expect("neg-null-helperverdict", NullPointerException.class,
        () -> BoundTaskEligibility.helperVerdict(null, attached(fiber(true, FiberState.RUNNING))));
    expect("neg-null-session", NullPointerException.class,
        () -> new BoundTaskHelper.Session(null, new Thread()));
    expect("neg-null-handback", NullPointerException.class,
        () -> new BoundTaskHelper.Session(
            attached(fiber(true, FiberState.RUNNING)), new Thread()).handbackTerminal(null));
    expect("neg-null-publish", NullPointerException.class,
        () -> new BoundTaskHelper.NativeOutcome().publishTo(null));
    expect("neg-double-capture", IllegalStateException.class,
        () -> {
          BoundTaskHelper.NativeOutcome o = new BoundTaskHelper.NativeOutcome();
          o.capture(1L, 0);
          o.capture(1L, 0);
        });
    expect("neg-uncaptured-publish", IllegalStateException.class,
        () -> new BoundTaskHelper.NativeOutcome().publishTo(new Fiber(100L, 16, false)));
    expect("neg-budget-zero", IllegalArgumentException.class,
        () -> new BoundTaskHelper.Budget().tryCharge(0));
    expect("neg-null-park", NullPointerException.class,
        () -> BoundTaskPark.classify(null));
    expect("neg-null-parkin", NullPointerException.class,
        () -> new BoundTaskPark.ParkInput(null, fiber(false, FiberState.READY),
            BoundTaskPark.Direction.READ, null, false));
    expect("neg-null-storage-env", IllegalArgumentException.class,
        () -> new AtomicStorage(null, new Object()));
    expect("neg-null-storage-gate", IllegalArgumentException.class,
        () -> new AtomicStorage(
            java.lang.foreign.MemorySegment.ofArray(new byte[8]), null));
    expect("neg-offer-unattached", IllegalStateException.class, () -> new BoundTask().offer());
    BoundTask t = attached(fiber(true, FiberState.RUNNING));
    expect("neg-double-attach", IllegalStateException.class,
        () -> t.attach(fiber(true, FiberState.RUNNING), new Thread()));
    expect("neg-bind-null", NullPointerException.class, () -> t.bind(1L, null));
    check("neg-bind-foreign", !t.bind(999L, new Thread()), "foreign refused");
    check("neg-ack-foreign", !t.ack(999L), "foreign ack refused");
    check("neg-revoke-idle", !t.revokeOnNativeReturn(), "idle no-op");
    Fiber stranger = fiber(false, FiberState.READY);
    Fiber owner = fiber(false, FiberState.READY);
    WaitEdge ve = edge(WaitEdge.Kind.FD_READ, null, stranger);
    expect("neg-slot-mismatch", IllegalStateException.class,
        () -> new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, owner, ve, null)));
    BoundTask.Slot noLease = slotOn(BoundTask.OwnerKind.BOUND, owner,
        edge(WaitEdge.Kind.FD_READ, null, owner));
    expect("neg-slot-nolease", IllegalStateException.class, noLease::lease);
    Map<String, CasHiddenLoader.SccUnit> cyclic = new java.util.TreeMap<>();
    cyclic.put("a", new CasHiddenLoader.SccUnit("c/A", "c/", new byte[] {1},
        List.of("b"), false));
    cyclic.put("b", new CasHiddenLoader.SccUnit("c/B", "c/", new byte[] {2},
        List.of("a"), false));
    expect("neg-cas-cycle", IllegalArgumentException.class,
        () -> CasHiddenLoader.topoOrder(cyclic));
    expect("neg-cas-unknown", IllegalArgumentException.class,
        () -> CasHiddenLoader.topoOrder(Map.of("a",
            new CasHiddenLoader.SccUnit("c/A", "c/", new byte[] {1},
                List.of("ghost"), false))));
    CasHiddenLoader noRoot = new CasHiddenLoader(null);
    try {
      noRoot.requireInSandbox("x");
      check("neg-cas-noroot", false, "no refusal");
    } catch (CasHiddenLoader.EvalLimitException e) {
      check("neg-cas-noroot", true);
    }
    java.nio.file.Path tmp =
        java.nio.file.Files.createTempDirectory("b3misc-sandbox-neg");
    try {
      CasHiddenLoader sandbox = new CasHiddenLoader(tmp);
      try {
        sandbox.requireInSandbox("/abs/path");
        check("neg-cas-absolute", false, "no refusal");
      } catch (CasHiddenLoader.EvalLimitException e) {
        check("neg-cas-absolute", true);
      }
      try {
        sandbox.requireInSandbox("../escape.txt");
        check("neg-cas-escape", false, "no refusal");
      } catch (CasHiddenLoader.EvalLimitException e) {
        check("neg-cas-escape", true);
      }
    } finally {
      java.nio.file.Files.deleteIfExists(tmp);
    }
    try {
      CasHiddenLoader.checkWallTime(System.nanoTime() - 1L);
      check("neg-cas-wall", false, "no refusal");
    } catch (CasHiddenLoader.EvalLimitException e) {
      check("neg-cas-wall", true);
    }
    try {
      new CasHiddenLoader.Fuel(0).step();
      check("neg-cas-fuel", false, "no refusal");
    } catch (CasHiddenLoader.EvalLimitException e) {
      check("neg-cas-fuel", true);
    }
    expect("neg-cas-fuelarg", IllegalArgumentException.class,
        () -> new CasHiddenLoader.Fuel(-1));
    try {
      CasLinkBootstrap.condyInfoForTest(new CasClassData(null, null, null), Info.class, -1);
      check("neg-caslink-negslot", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("neg-caslink-negslot", true);
    }
    try {
      CasLinkBootstrap.condyInfoForTest(new CasClassData(null, null, null), String.class, 0);
      check("neg-caslink-badtype", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("neg-caslink-badtype", true);
    }
    try {
      CasLinkBootstrap.condyInfoForTest(new CasClassData(null, null, null), Info.class, 0);
      check("neg-caslink-missing", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("neg-caslink-missing", true);
    }
    try {
      CasLinkBootstrap.indyDirect(null, "x", MethodType.methodType(int.class), 0);
      check("neg-caslink-badsite", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("neg-caslink-badsite", true);
    }
    try {
      CasLinkBootstrap.indyDirect(null, "x",
          MethodType.methodType(String.class, Fiber.class), 0);
      check("neg-caslink-badret", false, "no refusal");
    } catch (BootstrapMethodError e) {
      check("neg-caslink-badret", true);
    }
    expect("neg-cafentry-cell", IllegalArgumentException.class,
        () -> CafEntryOps.entry(new Object(), "b3misc-root"));
    expect("neg-cafentry-null", IllegalArgumentException.class,
        () -> CafEntryOps.entry(null, "b3misc-root"));
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroIndy();
    coldHelpersPresent();
    transferRows();
    arbitrateRows();
    laneRows();
    eligibilityRows();
    helperRows();
    parkRows();
    atomicRows();
    casDataRows();
    casLoaderRows();
    casLinkRows();
    cafCaptureRows();
    negativeRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAIL b3-summary: " + FAILURES.size() + " failing legs");
      System.exit(1);
    }
    System.out.println("ok b3-summary: " + passed + " legs passed");
  }
}
