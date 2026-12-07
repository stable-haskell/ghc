// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 slice {@code perf-rts-bco-bound-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS fast-path, bytecode-budget and allocation
 * improvements for the first BCO dialect plus the bound-task/FFI handoff
 * surface (no benchmark, module, symbol or constant special-casing; no new
 * flags).
 *
 * <p>See Note [B3 BCO Bound Hot-Path Budget] in {@link Bco}. Production
 * deltas under test:
 *
 * <ul>
 *   <li>{@code Bco}: the twelve hot-path refusal diagnostics in {@code
 *       dialectRefusal} (null/short/foreign instrs, byte mismatch, null/bad
 *       literals, null/bad ptrs, null ptr0, bad arity, null/bad bitmap)
 *       move into the cold {@code refuse*} builders, so the hot gate carries
 *       zero invokedynamic string concatenation.</li>
 *   <li>{@code BcoOps}: the {@code mkApUpd0} drift fault and the {@code
 *       Ap0.run} drift fault move into the cold {@code refuseMkApDrift} /
 *       {@code refuseApDrift} builders (byte-identical diagnostics), and the
 *       carrier-type gates fold to single literals; hot entries stay
 *       concat-free.</li>
 *   <li>{@code BoundThread}: the {@code "bound-tid " + id} trace rendering
 *       moves into the cold {@code boundTid} builder; the volatile /
 *       AtomicLong / latch publication and bound-thread FFI semantics are
 *       unchanged (INV-RTS-004, INV-FFI-002).</li>
 *   <li>{@code BoundTask} (lane + transfer + slot), {@code
 *       BoundTaskEligibility}, {@code BoundTaskHelper}, {@code
 *       BoundTaskPark}, and {@code Blocker} are audited under the same 325B
 *       budget (hot entries already concat-free with diagnostics outlined
 *       or constant); this check pins that state.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new outlined
 *       entries (absent pre-fix), and the {@code b3-code-*} legs pin the
 *       zero-concat hot paths and the 325B budget at the bytecode level
 *       (pre-fix sources concatenate in the hot entries, so they fail those
 *       legs first and pass after).</li>
 *   <li>positive (+): BCO admission/alias/copy parity, AP_UPD wrap parity,
 *       bound transfer/slot/arbitration parity, eligibility verdict parity,
 *       park-classifier parity, bound-thread FFI handoff parity, and warm
 *       timing/allocation behavior.</li>
 *   <li>negative (-): every non-dialect shape, transfer/slot misuse,
 *       verdict/classifier mismatch, helper/budget misuse, and carrier
 *       failure refuse deterministically with the exact pre-fix messages
 *       and statuses.</li>
 * </ul>
 *
 * <p>Run in default JIT mode and additionally under {@code -Xint
 * -Xverify:all}, {@code -XX:+UseCompactObjectHeaders}, and the user-FFI
 * gate; every leg is mode-aware and the tally line must match in all four
 * modes.
 */
public final class PerfRtsBcoBoundB3Check {
  private PerfRtsBcoBoundB3Check() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void check(String name, boolean ok, String reason) {
    if (!ok) {
      FAILURES.add(name + (reason.isEmpty() ? "" : ": " + reason));
      System.out.println("FAIL " + name + (reason.isEmpty() ? "" : " " + reason));
      return;
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** True under the interpreter or C1-only tiers (looser timing bounds, no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Resolve class bytes by binary name (nested classes included). */
  private static byte[] classBytes(Class<?> cls) throws Exception {
    String resource = cls.getName().replace('.', '/');
    resource = resource.substring(resource.lastIndexOf('/') + 1) + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getName() + ".class bytes unavailable");
      }
      return in.readAllBytes();
    }
  }

  /** Count matching invokes in one method body (real compiled .class bytes). */
  private static int countInvokes(Class<?> cls, String method, Opcode op, String owner,
      String... names) throws Exception {
    byte[] bytes = classBytes(cls);
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(method + " has no Code attribute");
      }
      CodeModel code = attr;
      int n = 0;
      for (var e : code.elementStream().toList()) {
        if (e instanceof InvokeInstruction ii
            && ii.opcode() == op
            && ii.owner().asInternalName().equals(owner)) {
          for (String name : names) {
            if (ii.name().stringValue().equals(name)) {
              n++;
            }
          }
        }
      }
      return n;
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Count StringConcatFactory sites in one method body (real compiled .class bytes). */
  private static int countConcat(Class<?> cls, String method) throws Exception {
    byte[] bytes = classBytes(cls);
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(method + " has no Code attribute");
      }
      int n = 0;
      for (CodeElement e : attr.elementStream().toList()) {
        if (e instanceof InvokeDynamicInstruction dyn
            && dyn.opcode() == Opcode.INVOKEDYNAMIC
            && dyn.bootstrapMethod().owner().displayName().endsWith("StringConcatFactory")) {
          n++;
        }
      }
      return n;
    }
    throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
  }

  /** Total StringConcatFactory sites across every method of one class. */
  private static int countConcatAll(Class<?> cls) throws Exception {
    byte[] bytes = classBytes(cls);
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        continue;
      }
      for (CodeElement e : attr.elementStream().toList()) {
        if (e instanceof InvokeDynamicInstruction dyn
            && dyn.opcode() == Opcode.INVOKEDYNAMIC
            && dyn.bootstrapMethod().owner().displayName().endsWith("StringConcatFactory")) {
          n++;
        }
      }
    }
    return n;
  }

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    byte[] bytes = classBytes(cls);
    ClassModel model = ClassFile.of().parse(bytes);
    Map<String, List<Integer>> out = new HashMap<>();
    for (MethodModel m : model.methods()) {
      int n = 0;
      boolean hasCode = false;
      if (!m.code().isEmpty() && m.code().get() instanceof CodeAttribute attr) {
        hasCode = true;
        for (CodeElement e : attr.elementStream().toList()) {
          if (e instanceof Instruction i) {
            n += i.sizeInBytes();
          }
        }
      }
      if (hasCode) {
        out.computeIfAbsent(m.methodName().stringValue(), k -> new ArrayList<>()).add(n);
      }
    }
    return out;
  }

  /**
   * Cold methods exempt from the 325B per-call budget, with the reason each
   * never runs on the hot path (refusal/message construction, one-time
   * publication checks, slow-path fallbacks).
   */
  private static final Set<String> COLD_BCO = Set.of("<init>", "<clinit>",
      "refuseNullInstrs", "refuseInstrsLength", "refuseInstrByte", "refuseNullLiterals",
      "refuseLiteralsLength", "refuseNullPtrs", "refusePtrsLength", "refuseNullPtr0",
      "refuseArity", "refuseNullBitmap", "refuseBitmapLength", "refuseBitmapWord");

  private static final Set<String> COLD_BCOOPS = Set.of("<init>", "<clinit>",
      "refuseBitmapLength", "refuseBitmapWord", "refuseShapes", "refuseConcurrent",
      "refuseWrap", "refuseMkApDrift", "refuseApDrift");

  private static final Set<String> COLD_THREAD = Set.of("<init>",
      "boundStartTimeout", "boundJoinTimeout", "carrierStillAlive", "rethrowCarrier",
      "boundTid");

  /** Per-call 325B budget sweep over one class; returns the max hot size. */
  private static int budgetSweep(Class<?> cls, Set<String> cold, String tag) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String name : cold) {
      if (!sizes.containsKey(name)) {
        check("b3-code-budget-" + tag, false, "cold-listed " + name + " missing");
        return -1;
      }
    }
    int maxHot = 0;
    String maxName = "";
    for (Map.Entry<String, List<Integer>> e : sizes.entrySet()) {
      if (cold.contains(e.getKey())) {
        continue;
      }
      for (int n : e.getValue()) {
        if (n > maxHot) {
          maxHot = n;
          maxName = e.getKey();
        }
        if (n > 325) {
          check("b3-code-budget-" + tag, false,
              "hot " + e.getKey() + " is " + n + "B > 325B");
          return n;
        }
      }
    }
    check("b3-code-budget-" + tag, true);
    System.out.println("ok b3-code-budget-" + tag + "-maxhot " + maxName + "=" + maxHot + "B");
    checks++;
    return maxHot;
  }

  /** 325B sweep over an explicit inline-leaf list. */
  private static void leafSweep(Class<?> cls, String tag, String... methods) throws Exception {
    Map<String, List<Integer>> sizes = codeSizes(cls);
    for (String method : methods) {
      List<Integer> got = sizes.get(method);
      if (got == null || got.isEmpty()) {
        check("b3-code-leaf-" + tag + "-" + method, false, "leaf missing");
        continue;
      }
      boolean fit = true;
      for (int n : got) {
        if (n > 325) {
          fit = false;
        }
      }
      checkQuiet("b3-code-leaf-" + tag + "-" + method, fit,
          method + " is " + got + "B > 325B");
    }
  }

  /** Zero string-concat sweep over the named hot methods of one class. */
  private static void concatSweep(Class<?> cls, String tag, String... methods) throws Exception {
    for (String method : methods) {
      int n = countConcat(cls, method);
      checkQuiet("b3-code-noconcat-" + tag + "-" + method, n == 0,
          method + " still carries " + n + " hot string-concat sites");
    }
  }

  // ------------------------------------------------- regression: entries

  private static void has(Class<?> cls, String name, Class<?>... params) throws Exception {
    try {
      cls.getDeclaredMethod(name, params);
      check("b3-refl-" + cls.getSimpleName() + "-" + name, true);
    } catch (NoSuchMethodException e) {
      check("b3-refl-" + cls.getSimpleName() + "-" + name, false, "missing outlined helper");
    }
  }

  private static void regressionEntriesPresent() throws Exception {
    has(Bco.class, "refuseNullInstrs");
    has(Bco.class, "refuseInstrsLength", int.class);
    has(Bco.class, "refuseInstrByte", int.class, int.class);
    has(Bco.class, "refuseNullLiterals");
    has(Bco.class, "refuseLiteralsLength", int.class);
    has(Bco.class, "refuseNullPtrs");
    has(Bco.class, "refusePtrsLength", int.class);
    has(Bco.class, "refuseNullPtr0");
    has(Bco.class, "refuseArity", long.class);
    has(Bco.class, "refuseNullBitmap");
    has(Bco.class, "refuseBitmapLength", int.class);
    has(Bco.class, "refuseBitmapWord", long.class);
    has(BcoOps.class, "refuseMkApDrift", Fiber.class, String.class);
    has(BcoOps.class, "refuseApDrift", Fiber.class, String.class);
    has(BoundThread.class, "boundTid", long.class);
  }

  // ------------------------------------------------- regression: code shapes

  private static void regressionCodeShapes() throws Exception {
    Class<?> ap0 = Class.forName("ghcjvm.rts.BcoOps$Ap0");
    boolean gateClean = countConcat(Bco.class, "dialectRefusal") == 0;
    checkQuiet("b3-code-noconcat-bco-dialectRefusal", gateClean,
        "dialectRefusal must carry zero hot string-concat sites");
    int bcoTotal = countConcatAll(Bco.class);
    checkQuiet("b3-code-noconcat-bco-total", bcoTotal == 7,
        "Bco carries " + bcoTotal + " concat sites, want exactly the 7 cold builders");
    concatSweep(BcoOps.class, "bcoops", "newBCO", "mkApUpd0");
    int ap0Run = countConcat(ap0, "run");
    checkQuiet("b3-code-noconcat-bcoops-ap0run", ap0Run == 0,
        "Ap0.run still carries " + ap0Run + " hot string-concat sites");
    concatSweep(BoundThread.class, "thread", "runBound", "lambda$runBound$0");
    // boundTid renders via String.concat (one plain invoke, zero
    // StringConcatFactory indy sites), so the hot-path budget counts zero
    // indy sites here; the verbatim "bound-tid <id>" rendering is pinned
    // functionally by b3-boundthread-run, not by an indy count.
    int tidConcat = countConcat(BoundThread.class, "boundTid");
    checkQuiet("b3-code-noconcat-thread-boundTid", tidConcat == 0,
        "boundTid carries " + tidConcat + " hot string-concat sites");
    concatSweep(BoundTask.class, "task",
        "attach", "offer", "bind", "revokeOnNativeReturn", "ack", "installSlot",
        "tryArbitrate", "clearSlotOnOwnerWake", "isLive", "isReleased", "isSettled",
        "poolDeathAffects");
    concatSweep(BoundTask.BoundTaskLane.class, "lane", "link", "cancel", "afterWake");
    concatSweep(BoundTaskEligibility.class, "elig",
        "boundTaskVerdict", "helperVerdict", "search");
    concatSweep(BoundTaskHelper.Session.class, "session",
        "acquire", "bind", "release", "handbackTerminal", "isRevoked");
    concatSweep(BoundTaskHelper.NativeOutcome.class, "outcome",
        "capture", "publishTo");
    concatSweep(BoundTaskHelper.Budget.class, "budget", "tryCharge");
    int parkConcat = countConcat(BoundTaskPark.class, "classify");
    checkQuiet("b3-code-noconcat-park-classify", parkConcat == 0,
        "classify still carries " + parkConcat + " hot string-concat sites");
    budgetSweep(Bco.class, COLD_BCO, "bco");
    budgetSweep(BcoOps.class, COLD_BCOOPS, "bcoops");
    budgetSweep(ap0, Set.of("<init>", "<clinit>"), "ap0");
    budgetSweep(BoundTask.class, Set.of("<init>"), "task");
    budgetSweep(BoundTask.BoundTaskLane.class, Set.of("<init>"), "lane");
    budgetSweep(BoundTaskEligibility.class, Set.of("<init>"), "elig");
    budgetSweep(BoundTaskHelper.Session.class, Set.of("<init>"), "session");
    budgetSweep(BoundTaskHelper.NativeOutcome.class, Set.of("<init>"), "outcome");
    budgetSweep(BoundTaskHelper.Budget.class, Set.of("<init>"), "budget");
    budgetSweep(BoundTaskPark.class, Set.of("<init>", "rejectNullInput"), "park");
    budgetSweep(BoundThread.class, COLD_THREAD, "thread");
    leafSweep(Bco.class, "bco", "dialectRefusal", "recheck", "select0");
    leafSweep(BoundThread.class, "thread", "runBound");
  }

  // ------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(1000L, 64, false);
  }

  private static Fiber osFiber(FiberState state) {
    Fiber f = fiber();
    f.osBound = true;
    f.state = state;
    return f;
  }

  /** The six instruction bytes {@code 0b 00 00 00 3a 00} (Word16 [11,0,58]). */
  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static ByteArray emptyLits() {
    return new ByteArray(0);
  }

  private static Con boxed42() {
    Info info = Info.constructor("ghc-bco-b3-probe-I", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {42L}, new Object[0]);
  }

  private static HsArray ptrsOf(Object value) {
    HsArray t = new HsArray(1);
    t.write(0, value);
    return t;
  }

  private static ByteArray zeroBitmap() {
    return new ByteArray(8);
  }

  private static Bco admit(Fiber f) {
    int status = BcoOps.newBCO(f, dialectInstrs(), emptyLits(), ptrsOf(boxed42()), 0L,
        zeroBitmap());
    if (status != Abi.RETURN || !(f.r[0] instanceof Bco)) {
      return null;
    }
    return (Bco) f.r[0];
  }

  /** Concrete test request: the lane's SAME object, RtsLock-guarded latch. */
  private static final class TestRequest implements BoundTask.NativeRequest {
    private final BoundTask.OwnerKind owner;
    private final Fiber fiber;
    private final WaitEdge token;
    private boolean settled;

    TestRequest(BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token) {
      this.owner = owner;
      this.fiber = fiber;
      this.token = token;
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
      return null;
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

  private static BoundTask attached() {
    BoundTask t = new BoundTask();
    t.attach(osFiber(FiberState.RUNNING), new Thread("b3-bound-task"));
    return t;
  }

  private static WaitEdge edgeFor(Blocker lane, Fiber f, WaitEdge.Kind kind) {
    return new WaitEdge(kind, WaitEdge.EdgeClass.ADMIN_ONLY, lane, f, 0L);
  }

  // ------------------------------------------------- positive: BCO dialect

  private static void bcoLegs() {
    Fiber f = fiber();
    f.w[0] = 0x123456789abcdef0L;
    f.r[1] = new Object();
    ByteArray instrs = dialectInstrs();
    ByteArray lits = emptyLits();
    HsArray ptrs = ptrsOf(boxed42());
    ByteArray bitmap = zeroBitmap();
    int status = BcoOps.newBCO(f, instrs, lits, ptrs, 0L, bitmap);
    boolean admitted = status == Abi.RETURN && f.r[0] instanceof Bco bco
        && bco.instrs() == instrs && bco.literals() == lits && bco.ptrs() == ptrs
        && bco.arity() == 0L && bco.recheck() == null && f.r[1] == null
        && f.w[0] == 0x123456789abcdef0L;
    checkQuiet("b3-bco-admit", admitted, "dialect admission moved");
    if (!admitted) {
      return;
    }
    Bco bco = (Bco) f.r[0];
    long[] copy = bco.bitmap();
    boolean copyOk = copy != null && copy.length == 1 && copy[0] == 0L;
    copy[0] = 99L;
    copyOk = copyOk && bco.bitmap()[0] == 0L && bco.recheck() == null;
    checkQuiet("b3-bco-bitmap-copy", copyOk, "bitmap copy contract moved");
    Object selected = null;
    boolean selectOk = false;
    try {
      selected = bco.select0();
      selectOk = selected == ptrs.read(0);
    } catch (IllegalStateException e) {
      selectOk = false;
    }
    checkQuiet("b3-bco-select0", selectOk, "bounded selection moved");
    Fiber m = fiber();
    m.w[0] = 0x123456789abcdef0L;
    int mk = BcoOps.mkApUpd0(m, bco);
    boolean wrapped = mk == Abi.RETURN && m.r[0] instanceof Thunk thunk
        && thunk.info == BcoOps.ap0Info() && thunk.info.kind == Abi.THUNK
        && thunk.info.tag == 0 && thunk.info.wordArgs == 0 && thunk.info.refArgs == 1
        && thunk.info.formalArity == 0 && thunk.refs().length == 1
        && thunk.refs()[0] == bco && m.w[0] == 0x123456789abcdef0L;
    checkQuiet("b3-bco-mkApUpd0", wrapped, "AP_UPD wrap moved");
  }

  // ------------------------------------------------- positive: transfer/slot

  private static void transferLegs() {
    BoundTask t = attached();
    boolean idle = t.phase() == BoundTask.Phase.IDLE && t.epoch() == 0 && !t.isLive(1);
    long g = t.offer();
    boolean offered = idle && g == 1 && t.phase() == BoundTask.Phase.OFFERED
        && t.isLive(1) && !t.isReleased() && !t.isReturnPending();
    Thread helper = new Thread("b3-helper");
    boolean held = offered && t.bind(g, helper) && t.phase() == BoundTask.Phase.HELD
        && t.helperCarrier() == helper && !t.bind(g, new Thread("b3-other"));
    boolean revoked = false;
    if (held) {
      revoked = !t.revokeOnNativeReturn() && t.isReturnPending();
    }
    boolean acked = revoked && t.ack(g) && t.phase() == BoundTask.Phase.RELEASED
        && t.isReleased() && !t.isLive(g) && !t.ack(g);
    long g2 = acked ? t.offer() : -1;
    boolean reacquired = acked && g2 == 2 && t.isLive(g2)
        && t.revokeOnNativeReturn() && t.phase() == BoundTask.Phase.IDLE;
    checkQuiet("b3-bound-transfer", reacquired, "offer/bind/revoke/ack cycle moved");
    BoundTask s = attached();
    long sg = s.offer();
    boolean installGuards = false;
    try {
      s.installSlot(null);
    } catch (NullPointerException e) {
      installGuards = true;
    }
    checkQuiet("b3-bound-slot-install-guard", installGuards && sg == 1,
        "slot install null guard moved");
    Fiber wf = osFiber(FiberState.READY);
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(s);
    WaitEdge edge = edgeFor(lane, wf, WaitEdge.Kind.FD_READ);
    BoundTask.Slot slot = new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, wf,
        edge));
    s.installSlot(slot);
    boolean duplicate = false;
    try {
      s.installSlot(slot);
    } catch (IllegalStateException e) {
      duplicate = true;
    }
    boolean won = duplicate && s.slot() == slot && s.tryArbitrate(slot, edge);
    boolean secondLoses = won && !s.tryArbitrate(slot, edge);
    boolean cleared = secondLoses && s.clearSlotOnOwnerWake(slot, edge) && s.slot() == null;
    checkQuiet("b3-bound-slot-arbitrate", cleared, "slot settle/clear cycle moved");
    checkQuiet("b3-bound-pool-death",
        !BoundTask.poolDeathAffects(slot)
            && BoundTask.poolDeathAffects(new BoundTask.Slot(new TestRequest(
                BoundTask.OwnerKind.POOL, wf, edgeFor(lane, wf, WaitEdge.Kind.FD_WRITE)))),
        "pool-death ownership moved");
  }

  // ------------------------------------------------- positive: eligibility/park

  private static void eligibilityLegs() {
    BoundTask t = attached();
    Fiber bound = t.boundFiber();
    // Dispatch eligibility is a READY-state verdict; park the attached fiber
    // READY for the verdict pins (fresh task, no scheduler involved).
    bound.state = FiberState.READY;
    Thread carrier = t.boundCarrier();
    Fiber unbound = osFiber(FiberState.READY);
    unbound.osBound = false;
    boolean verdicts = BoundTaskEligibility.boundTaskVerdict(bound, t, carrier)
            == BoundTaskEligibility.Verdict.ELIGIBLE
        && BoundTaskEligibility.boundTaskVerdict(unbound, t, carrier)
            == BoundTaskEligibility.Verdict.UNBOUND_FIBER_ON_BOUND_TASK
        && BoundTaskEligibility.boundTaskVerdict(bound, t, new Thread("b3-foreign"))
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK
        && BoundTaskEligibility.helperVerdict(unbound, t)
            == BoundTaskEligibility.Verdict.ELIGIBLE
        && BoundTaskEligibility.helperVerdict(bound, t)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK;
    checkQuiet("b3-elig-verdicts", verdicts, "dispatch verdicts moved");
    // HELPER search is carrier-aware: from the attached carrier nothing is
    // released (every unbound fiber reports UNBOUND_FIBER_ON_BOUND_TASK), so
    // the FOUND pin searches from a helper carrier while the release gate is
    // pinned explicitly from the attached carrier. Both searches are
    // read-only over the queue.
    Thread helperSelf = new Thread("b3-helper-search");
    java.util.ArrayDeque<Fiber> runq = new java.util.ArrayDeque<>();
    BoundTaskEligibility.SearchResult empty =
        BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.HELPER, t, helperSelf);
    runq.add(unbound);
    runq.add(bound);
    int sizeBefore = runq.size();
    BoundTaskEligibility.SearchResult found =
        BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.HELPER, t, helperSelf);
    boolean helperFound = empty.outcome() == BoundTaskEligibility.Outcome.EMPTY
        && found.outcome() == BoundTaskEligibility.Outcome.FOUND
        && found.fiber() == unbound && found.index() == 0 && found.scanned() == 1
        && runq.size() == sizeBefore;
    java.util.ArrayDeque<Fiber> boundQ = new java.util.ArrayDeque<>();
    boundQ.add(bound);
    BoundTaskEligibility.SearchResult allInel =
        BoundTaskEligibility.search(boundQ, BoundTaskEligibility.Site.HELPER, t, helperSelf);
    BoundTaskEligibility.SearchResult attachedRelease =
        BoundTaskEligibility.search(runq, BoundTaskEligibility.Site.HELPER, t, carrier);
    checkQuiet("b3-elig-search",
        helperFound && allInel.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE
            && attachedRelease.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE,
        "queue search moved, admitted from the attached carrier, or mutated the queue");
    BoundTask laneTask = attached();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(laneTask);
    Fiber wf = osFiber(FiberState.READY);
    WaitEdge edge = edgeFor(lane, wf, WaitEdge.Kind.FD_READ);
    BoundTaskPark.Decision live = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, wf, BoundTaskPark.Direction.READ, edge, true));
    BoundTaskPark.Decision dirMiss = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, wf, BoundTaskPark.Direction.WRITE, edge, true));
    BoundTaskPark.Decision noReq = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, wf, BoundTaskPark.Direction.READ, edge, false));
    checkQuiet("b3-park-classify",
        live == BoundTaskPark.Decision.ALWAYS_LIVE
            && dirMiss == BoundTaskPark.Decision.REFUSE_UNPAIRED
            && noReq == BoundTaskPark.Decision.REFUSE_NO_REQUEST,
        "park classifier moved");
  }

  // ------------------------------------------------- positive: bound thread

  private static void boundThreadLegs() throws Exception {
    List<String> trace = new java.util.ArrayList<>();
    BoundThread bt = new BoundThread(trace);
    String result = bt.runBound(() -> "b3-ok");
    boolean ran = "b3-ok".equals(result) && bt.wasEntered()
        && trace.size() == 3 && "bound-enter".equals(trace.get(0))
        && trace.get(1).equals("bound-tid " + bt.carrierJvmThreadId())
        && "bound-exit".equals(trace.get(2))
        && bt.carrierJvmThreadId() != -1;
    // The carrier id observed inside the action is the bound scope's id:
    // re-run and compare against the id seen on the carrier itself.
    List<String> trace2 = new java.util.ArrayList<>();
    BoundThread bt2 = new BoundThread(trace2);
    final long[] inside = new long[1];
    bt2.runBound(() -> {
      inside[0] = BoundThread.carrierIdOfCurrent();
      return null;
    });
    checkQuiet("b3-boundthread-run",
        ran && inside[0] == bt2.carrierJvmThreadId(), "bound handoff moved");
  }

  // ------------------------------------------------- positive: perf + allocation

  private static final com.sun.management.ThreadMXBean THREAD_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return THREAD_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void perfLegs() {
    Fiber warm = fiber();
    Bco seed = admit(warm);
    if (seed == null) {
      check("b3-perf-bco", false, "seed admission failed");
      return;
    }
    // Caller-owned probe arrays, hoisted out of the loop: newBCO aliases
    // (never mutates) its inputs, so reuse measures the entry itself.
    ByteArray instrs = dialectInstrs();
    ByteArray lits = emptyLits();
    HsArray ptrs = ptrsOf(boxed42());
    ByteArray bitmap = zeroBitmap();
    for (int i = 0; i < 2000; i++) {
      Fiber w = fiber();
      BcoOps.newBCO(w, instrs, lits, ptrs, 0L, bitmap);
    }
    long t0 = System.nanoTime();
    int rounds = LOW_TIER ? 2000 : 20000;
    for (int i = 0; i < rounds; i++) {
      Fiber w = fiber();
      if (BcoOps.newBCO(w, instrs, lits, ptrs, 0L, bitmap) != Abi.RETURN) {
        check("b3-perf-bco", false, "admission moved under load");
        return;
      }
    }
    long bcoNs = (System.nanoTime() - t0) / rounds;
    System.out.println("ok b3-perf-bco-ns " + bcoNs);
    checks++;
    long bcoBudget = LOW_TIER ? 1_000_000 : 100_000;
    check("b3-perf-bco", bcoNs < bcoBudget, "newBCO " + bcoNs + "ns/op over budget");
    BoundTask t = attached();
    Fiber f = osFiber(FiberState.READY);
    f.osBound = false;
    t0 = System.nanoTime();
    int vrounds = LOW_TIER ? 2000 : 200000;
    for (int i = 0; i < vrounds; i++) {
      if (BoundTaskEligibility.helperVerdict(f, t)
          != BoundTaskEligibility.Verdict.ELIGIBLE) {
        check("b3-perf-verdict", false, "verdict moved under load");
        return;
      }
    }
    long verdictNs = (System.nanoTime() - t0) / vrounds;
    System.out.println("ok b3-perf-verdict-ns " + verdictNs);
    checks++;
    check("b3-perf-verdict", verdictNs < 10_000, "helperVerdict " + verdictNs + "ns/op over budget");
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(attached());
    Fiber wf = osFiber(FiberState.READY);
    WaitEdge edge = edgeFor(lane, wf, WaitEdge.Kind.FD_READ);
    BoundTaskPark.ParkInput in =
        new BoundTaskPark.ParkInput(lane, wf, BoundTaskPark.Direction.READ, edge, true);
    t0 = System.nanoTime();
    for (int i = 0; i < vrounds; i++) {
      if (BoundTaskPark.classify(in) != BoundTaskPark.Decision.ALWAYS_LIVE) {
        check("b3-perf-classify", false, "classify moved under load");
        return;
      }
    }
    long classifyNs = (System.nanoTime() - t0) / vrounds;
    System.out.println("ok b3-perf-classify-ns " + classifyNs);
    checks++;
    check("b3-perf-classify", classifyNs < 10_000,
        "classify " + classifyNs + "ns/op over budget");
  }

  private static void allocLegs() {
    allocatedBytes();
    // Caller-owned probe arrays, hoisted out of the loop: the passing gate
    // itself must allocate nothing.
    ByteArray instrs = dialectInstrs();
    ByteArray lits = emptyLits();
    HsArray ptrs = ptrsOf(boxed42());
    long[] bitmap = new long[] {0L};
    for (int i = 0; i < 2000; i++) {
      if (Bco.dialectRefusal(instrs, lits, ptrs, 0L, bitmap) != null) {
        check("b3-alloc-bco-clean", false, "gate moved under warmup");
        return;
      }
    }
    long t0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      if (Bco.dialectRefusal(instrs, lits, ptrs, 0L, bitmap) != null) {
        check("b3-alloc-bco-clean", false, "gate moved under alloc probe");
        return;
      }
    }
    long delta = allocatedBytes() - t0;
    check("b3-alloc-bco-clean", delta == 0, "gate allocated " + delta + "B");
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(attached());
    Fiber wf = osFiber(FiberState.READY);
    WaitEdge edge = edgeFor(lane, wf, WaitEdge.Kind.FD_READ);
    BoundTaskPark.ParkInput in =
        new BoundTaskPark.ParkInput(lane, wf, BoundTaskPark.Direction.READ, edge, true);
    for (int i = 0; i < 2000; i++) {
      BoundTaskPark.classify(in);
    }
    long c0 = allocatedBytes();
    for (int i = 0; i < 10000; i++) {
      if (BoundTaskPark.classify(in) != BoundTaskPark.Decision.ALWAYS_LIVE) {
        check("b3-alloc-classify-clean", false, "classify moved under alloc probe");
        return;
      }
    }
    long cdelta = allocatedBytes() - c0;
    check("b3-alloc-classify-clean", cdelta == 0, "classify allocated " + cdelta + "B");
  }

  // ------------------------------------------------- negative: refusals

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action,
      String detail) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        check(name, false,
            "expected " + type.getSimpleName() + " got " + failure);
        return;
      }
      if (detail != null
          && (failure.getMessage() == null || !failure.getMessage().contains(detail))) {
        check(name, false, "message lacks '" + detail + "': " + failure);
        return;
      }
      check(name, true);
      return;
    }
    check(name, false, "expected " + type.getSimpleName());
  }

  private static void expectNewBcoRefused(String name, Object instr, Object lits, Object ptrs,
      long arity, Object bitmap, String needle) {
    Fiber f = fiber();
    f.w[0] = 0x123456789abcdef0L;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    int status = BcoOps.newBCO(f, instr, lits, ptrs, arity, bitmap);
    checkQuiet(name,
        status == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("REFUSED") && f.faultMessage().contains("newBCO#")
            && f.faultMessage().contains(needle) && f.r[0] == sentinel
            && f.w[0] == 0x123456789abcdef0L
            && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
        "refusal moved: " + f.faultMessage());
  }

  private static void expectDialectRefused(String name, ByteArray instrs, ByteArray lits,
      HsArray ptrs, long arity, long[] bitmap, String needle) {
    String refusal = Bco.dialectRefusal(instrs, lits, ptrs, arity, bitmap);
    checkQuiet(name,
        refusal != null && refusal.contains("bco partial dialect") && refusal.contains(needle),
        "dialect gate moved: " + refusal);
  }

  private static void negativeBcoLegs() {
    // Carrier-type gates (no defensive reshape, no checkcast): null included,
    // since null fails the instanceof gate before the dialect gate runs.
    expectNewBcoRefused("b3-neg-bco-instr-type", "0b0000003a00", emptyLits(), ptrsOf(boxed42()),
        0L, zeroBitmap(), "non-ByteArray# instrs");
    expectNewBcoRefused("b3-neg-bco-null-instrs", null, emptyLits(), ptrsOf(boxed42()),
        0L, zeroBitmap(), "non-ByteArray# instrs");
    expectNewBcoRefused("b3-neg-bco-lits-type", dialectInstrs(), "lits", ptrsOf(boxed42()),
        0L, zeroBitmap(), "non-ByteArray# literals");
    expectNewBcoRefused("b3-neg-bco-null-lits", dialectInstrs(), null, ptrsOf(boxed42()),
        0L, zeroBitmap(), "non-ByteArray# literals");
    expectNewBcoRefused("b3-neg-bco-ptrs-type", dialectInstrs(), emptyLits(), new ByteArray(8),
        0L, zeroBitmap(), "non-Array# ptrs");
    expectNewBcoRefused("b3-neg-bco-null-ptrs", dialectInstrs(), emptyLits(), null,
        0L, zeroBitmap(), "non-Array# ptrs");
    expectNewBcoRefused("b3-neg-bco-bitmap-type", dialectInstrs(), emptyLits(),
        ptrsOf(boxed42()), 0L, "bitmap", "non-ByteArray# bitmap");
    expectNewBcoRefused("b3-neg-bco-null-bitmap", dialectInstrs(), emptyLits(),
        ptrsOf(boxed42()), 0L, null, "non-ByteArray# bitmap");
    // The twelve dialect shape gates, needles byte-identical to the cold
    // builders (exercised directly: null fails the carrier gate above).
    expectDialectRefused("b3-neg-bco-dialect-null-instrs", null, emptyLits(),
        ptrsOf(boxed42()), 0L, new long[] {0L}, "instrs is null");
    expectDialectRefused("b3-neg-bco-dialect-null-lits", dialectInstrs(), null,
        ptrsOf(boxed42()), 0L, new long[] {0L}, "literals is null");
    expectDialectRefused("b3-neg-bco-dialect-null-ptrs", dialectInstrs(), emptyLits(), null,
        0L, new long[] {0L}, "ptrs is null");
    expectDialectRefused("b3-neg-bco-dialect-null-bitmap", dialectInstrs(), emptyLits(),
        ptrsOf(boxed42()), 0L, null, "bitmap is null");
    expectNewBcoRefused("b3-neg-bco-instr-length", new ByteArray(4), emptyLits(),
        ptrsOf(boxed42()), 0L, zeroBitmap(), "instrs length 4");
    ByteArray badByte = dialectInstrs();
    badByte.writeInt8(4, (byte) 0x7f);
    expectNewBcoRefused("b3-neg-bco-instr-byte", badByte, emptyLits(), ptrsOf(boxed42()),
        0L, zeroBitmap(), "instrs byte 4 is 127");
    expectNewBcoRefused("b3-neg-bco-lits-length", dialectInstrs(), new ByteArray(1),
        ptrsOf(boxed42()), 0L, zeroBitmap(), "literals length 1");
    expectNewBcoRefused("b3-neg-bco-ptrs-length", dialectInstrs(), emptyLits(),
        new HsArray(0), 0L, zeroBitmap(), "ptrs length 0");
    expectNewBcoRefused("b3-neg-bco-null-ptr0", dialectInstrs(), emptyLits(), new HsArray(1),
        0L, zeroBitmap(), "ptrs[0] is null");
    expectNewBcoRefused("b3-neg-bco-arity", dialectInstrs(), emptyLits(), ptrsOf(boxed42()),
        1L, zeroBitmap(), "arity 1");
    expectNewBcoRefused("b3-neg-bco-bitmap-length", dialectInstrs(), emptyLits(),
        ptrsOf(boxed42()), 0L, new ByteArray(7), "bitmap length 7");
    ByteArray dirtyBitmap = new ByteArray(8);
    dirtyBitmap.writeInt8(0, (byte) 1);
    expectNewBcoRefused("b3-neg-bco-bitmap-word", dialectInstrs(), emptyLits(),
        ptrsOf(boxed42()), 0L, dirtyBitmap, "nonzero bitmap word 1");
    // Direct carrier construction refuses with the same naming diagnostic.
    refuses("b3-neg-bco-ctor", IllegalArgumentException.class,
        () -> new Bco(new ByteArray(4), emptyLits(), ptrsOf(boxed42()), 0L,
            new long[] {0L}),
        "instrs length 4");
    // Live-shape drift refuses at wrap time (aliased arrays stay mutable).
    Fiber drift = fiber();
    Bco bco = admit(drift);
    if (bco == null) {
      check("b3-neg-bco-drift-wrap", false, "seed admission failed");
    } else {
      bco.instrs().writeInt8(0, (byte) 0x7f);
      Fiber w = fiber();
      Object sentinel = new Object();
      w.r[0] = sentinel;
      int st = BcoOps.mkApUpd0(w, bco);
      checkQuiet("b3-neg-bco-drift-wrap",
          st == Abi.FAULT && w.faultMessage() != null
              && w.faultMessage().contains("REFUSED: mkApUpd0# bco partial dialect")
              && w.r[0] == sentinel,
          "drift wrap moved: " + w.faultMessage());
      checkQuiet("b3-neg-bco-drift-recheck",
          bco.recheck() != null && bco.recheck().contains("instrs byte 0 is 127"),
          "drift recheck moved: " + bco.recheck());
      refuses("b3-neg-bco-drift-select", IllegalStateException.class, bco::select0,
          "instrs byte 0 is 127");
    }
    // Non-BCO wrap refuses without entering.
    Fiber nb = fiber();
    Object sentinel = new Object();
    nb.r[0] = sentinel;
    int nst = BcoOps.mkApUpd0(nb, boxed42());
    checkQuiet("b3-neg-bco-non-bco",
        nst == Abi.FAULT && nb.faultMessage() != null
            && nb.faultMessage().contains("mkApUpd0# on a non-BCO value")
            && nb.r[0] == sentinel,
        "non-BCO wrap moved: " + nb.faultMessage());
    // The outlined drift builders render verbatim (cold path, same bytes).
    try {
      java.lang.reflect.Method mkDrift =
          BcoOps.class.getDeclaredMethod("refuseMkApDrift", Fiber.class, String.class);
      mkDrift.setAccessible(true);
      Fiber rf = fiber();
      int rst = (int) mkDrift.invoke(null, rf, "bco partial dialect: arity 1 (need arity 0)");
      checkQuiet("b3-neg-bco-mk-drift-text",
          rst == Abi.FAULT && rf.faultMessage() != null && rf.faultMessage().equals(
              "REFUSED: mkApUpd0# bco partial dialect: arity 1 (need arity 0)"),
          "mk drift text moved: " + rf.faultMessage());
      java.lang.reflect.Method apDrift =
          BcoOps.class.getDeclaredMethod("refuseApDrift", Fiber.class, String.class);
      apDrift.setAccessible(true);
      Fiber af = fiber();
      int ast = (int) apDrift.invoke(null, af, "bco partial dialect: arity 1 (need arity 0)");
      checkQuiet("b3-neg-bco-ap-drift-text",
          ast == Abi.FAULT && af.faultMessage() != null && af.faultMessage().equals(
              "bco AP_UPD entry refused: bco partial dialect: arity 1 (need arity 0)"),
          "ap drift text moved: " + af.faultMessage());
    } catch (ReflectiveOperationException e) {
      check("b3-neg-bco-drift-text", false, "reflection failed: " + e);
    }
  }

  private static void negativeBoundLegs() {
    // Attach: one-shot, OS-bound fiber, non-null carrier.
    refuses("b3-neg-bound-attach-double", IllegalStateException.class, () -> {
      BoundTask t = attached();
      t.attach(osFiber(FiberState.RUNNING), new Thread("b3-second"));
    }, "already attached");
    refuses("b3-neg-bound-attach-fiber", NullPointerException.class, () -> {
      BoundTask t = new BoundTask();
      t.attach(null, new Thread("b3-x"));
    }, "fiber");
    refuses("b3-neg-bound-attach-task", NullPointerException.class, () -> {
      BoundTask t = new BoundTask();
      t.attach(osFiber(FiberState.RUNNING), null);
    }, "task");
    refuses("b3-neg-bound-attach-unbound", IllegalStateException.class, () -> {
      BoundTask t = new BoundTask();
      Fiber f = fiber();
      f.state = FiberState.RUNNING;
      t.attach(f, new Thread("b3-x"));
    }, "not OS-bound");
    // Transfer: unattached/dangling generations refuse without mutation.
    refuses("b3-neg-bound-offer-unattached", IllegalStateException.class,
        () -> new BoundTask().offer(), "not attached");
    BoundTask t = attached();
    long g = t.offer();
    refuses("b3-neg-bound-offer-outstanding", IllegalStateException.class, t::offer,
        "already outstanding");
    checkQuiet("b3-neg-bound-bind-foreign", !t.bind(g + 100, new Thread("b3-x")),
        "foreign generation bound");
    checkQuiet("b3-neg-bound-ack-unheld", !t.ack(g), "unheld generation acked");
    checkQuiet("b3-neg-bound-revoke-idle",
        !attached().revokeOnNativeReturn(), "idle revoke reported work");
    // Slot: install/arbitrate/clear guards.
    refuses("b3-neg-bound-install-nolive", IllegalStateException.class, () -> {
      BoundTask u = attached();
      Fiber wf = osFiber(FiberState.READY);
      BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(u);
      u.installSlot(new BoundTask.Slot(
          new TestRequest(BoundTask.OwnerKind.BOUND, wf, edgeFor(lane, wf,
              WaitEdge.Kind.FD_READ))));
    }, "no live generation");
    refuses("b3-neg-bound-slot-null-request", NullPointerException.class,
        () -> new BoundTask.Slot(null), "request");
    Fiber wf = osFiber(FiberState.READY);
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
    WaitEdge edge = edgeFor(lane, wf, WaitEdge.Kind.FD_READ);
    Fiber other = osFiber(FiberState.READY);
    refuses("b3-neg-bound-slot-foreign-token", IllegalStateException.class,
        () -> new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, other, edge)),
        "token waiter");
    refuses("b3-neg-bound-pool-null", NullPointerException.class,
        () -> BoundTask.poolDeathAffects(null), "slot");
    BoundTask.Slot foreign = new BoundTask.Slot(
        new TestRequest(BoundTask.OwnerKind.BOUND, wf, edgeFor(lane, wf,
            WaitEdge.Kind.FD_WRITE)));
    checkQuiet("b3-neg-bound-arbitrate-foreign", !t.tryArbitrate(foreign, edge),
        "foreign slot arbitrated");
    BoundTask u = attached();
    long ug = u.offer();
    BoundTask.Slot unsettled = new BoundTask.Slot(
        new TestRequest(BoundTask.OwnerKind.BOUND, wf, edgeFor(
            new BoundTask.BoundTaskLane(u), wf, WaitEdge.Kind.FD_READ)));
    u.installSlot(unsettled);
    checkQuiet("b3-neg-bound-clear-unsettled",
        !u.clearSlotOnOwnerWake(unsettled, unsettled.token()) && u.slot() == unsettled,
        "unsettled slot cleared");
    boolean nullBind = false;
    try {
      u.bind(ug, null);
    } catch (NullPointerException e) {
      nullBind = true;
    }
    checkQuiet("b3-neg-bound-bind-null-helper", nullBind, "null helper bound");
    // Lane cancel/afterWake: foreign waiter refuses without taking locks.
    Fiber stranger = osFiber(FiberState.READY);
    checkQuiet("b3-neg-lane-cancel-foreign",
        lane.cancel(stranger, edge) == CancelResult.LOST, "foreign cancel mutated");
    // Eligibility null guards.
    refuses("b3-neg-elig-null-runq", NullPointerException.class,
        () -> BoundTaskEligibility.search(null, BoundTaskEligibility.Site.HELPER, t,
            t.boundCarrier()),
        "runq");
    refuses("b3-neg-elig-null-task", NullPointerException.class,
        () -> BoundTaskEligibility.boundTaskVerdict(wf, null, t.boundCarrier()), "task");
    refuses("b3-neg-park-null", NullPointerException.class,
        () -> BoundTaskPark.classify(null), "input");
    // Park: foreign token and unpaired waits refuse.
    WaitEdge foreignTok = edgeFor(new BoundTask.BoundTaskLane(attached()), wf,
        WaitEdge.Kind.FD_READ);
    // A token linked on another lane is a valid edge for its own waiter but
    // is not paired with this lane: unpaired, not foreign.
    checkQuiet("b3-neg-park-foreign",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(lane, wf,
            BoundTaskPark.Direction.READ, foreignTok, true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "foreign-lane token admitted");
    checkQuiet("b3-neg-park-unpaired",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(lane, wf,
            BoundTaskPark.Direction.READ, new Object(), true))
            == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN,
        "non-edge token admitted");
    // Helper session + outcome + budget misuse.
    refuses("b3-neg-session-null-task", NullPointerException.class,
        () -> new BoundTaskHelper.Session(null, new Thread("b3-x")), "task");
    BoundTaskHelper.Session sess =
        new BoundTaskHelper.Session(attached(), new Thread("b3-x"));
    checkQuiet("b3-neg-session-unacquired",
        !sess.bind() && !sess.release() && sess.generation() == -1,
        "unacquired session acted");
    refuses("b3-neg-session-null-cause", NullPointerException.class,
        () -> sess.handbackTerminal(null), "cause");
    BoundTaskHelper.Session fail =
        new BoundTaskHelper.Session(attached(), new Thread("b3-x"));
    checkQuiet("b3-neg-session-handback",
        fail.handbackTerminal("boom") && !fail.handbackTerminal("second")
            && "boom".equals(fail.terminalCause()),
        "first-cause-wins moved");
    BoundTaskHelper.NativeOutcome out = new BoundTaskHelper.NativeOutcome();
    refuses("b3-neg-outcome-double", IllegalStateException.class, () -> {
      out.capture(0L, 0);
      out.capture(1L, 2);
    }, "already captured");
    refuses("b3-neg-outcome-uncaptured", IllegalStateException.class,
        () -> new BoundTaskHelper.NativeOutcome().publishTo(fiber()), "nothing captured");
    refuses("b3-neg-budget-nonpositive", IllegalArgumentException.class,
        () -> new BoundTaskHelper.Budget().tryCharge(0), "positive");
    checkQuiet("b3-neg-budget-overcap",
        !new BoundTaskHelper.Budget().tryCharge(
            BoundTaskHelper.Budget.SHARED_CAP + 1),
        "over-cap charged");
    // Carrier failure is rethrown by identity (FFI contract intact).
    IllegalStateException carrierFailure = new IllegalStateException("b3-carrier-boom");
    boolean rethrown = false;
    try {
      new BoundThread(new java.util.ArrayList<>()).runBound(() -> {
        throw carrierFailure;
      });
    } catch (IllegalStateException e) {
      rethrown = e == carrierFailure;
    } catch (Throwable e) {
      rethrown = false;
    }
    checkQuiet("b3-neg-thread-failure", rethrown, "carrier failure identity moved");
  }

  public static void main(String[] args) throws Exception {
    regressionEntriesPresent();
    regressionCodeShapes();
    bcoLegs();
    transferLegs();
    eligibilityLegs();
    boundThreadLegs();
    perfLegs();
    allocLegs();
    negativeBcoLegs();
    negativeBoundLegs();
    System.out.println("ok perf-rts-bco-bound-b3-triad (" + checks + " checks)");
    if (!FAILURES.isEmpty()) {
      // Fail closed: a non-empty FAILURES list must never exit 0 (job-1601
      // recorded 152 checks with an exit 0 because a failing check skips the
      // checks++ tally while main still reported success). Duplicate the
      // failure list to stderr so stderr-only harnesses still see the cause.
      System.out.println("failed: " + FAILURES);
      System.err.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}

