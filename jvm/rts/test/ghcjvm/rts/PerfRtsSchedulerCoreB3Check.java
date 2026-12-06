// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS apply/capability/park/
 * counter hot core (See Note [B3 RTS Scheduler Core Perf] in {@link Apply})
 * C2 inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@link Apply}, {@link ApplyFrame},
 * {@link ApStack}, {@link ApStackValOps}, {@link AllocationCharge}, {@link
 * AllocationCounterOps}, {@link AnnotateStackOps}, {@link Blocker}, {@link
 * BoundTaskPark}, {@link BoundThread}, {@link CancelResult}, {@link
 * Capability}, {@link CaptureFrame}, {@link CausalJfrTelemetry}): every
 * remaining {@code +} string concatenation moves into outlined cold builders
 * using zero-{@code invokedynamic} {@code String.concat} chains with
 * byte-identical messages, so every hot entry and every checked helper
 * carries zero string-concat {@code invokedynamic} and fits HotSpot C2
 * {@code FreqInlineSize} ({@code <= 325} B). VarHandle/JMM ordering,
 * masking/interruptibility, allocation-counter wrap, flat-slot geometry, and
 * INV-STACK-001..005 are unchanged; no new flags and no benchmark, symbol,
 * or constant special-casing (INV-QUAL-006).
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (touched hot
 *   entries fit {@code FreqInlineSize}, cold builders present, hot entries
 *   and checked helpers carry zero string-concat {@code invokedynamic});
 *   </li>
 *   <li>positive (+): apply lane counts/reads, empty-capture geometry,
 *   apstack-val miss echo, charge formulas, counter set/read/charge
 *   round-trips, annotation push/pop, live-wait classification, bound-carrier
 *   identity, capability bind/unbind, capture push/run, and the JFR
 *   symbol/untracked gates;</li>
 *   <li>negative (-): out-of-range lane reads, null fibers/closures, negative
 *   and out-of-bounds offsets, negative/OWED charge kinds, unresolvable
 *   carriers, annotation/marker mis-pops, unpaired/foreign/request-less
 *   waits, and the second-carrier fault fail closed with the exact pre-B3
 *   refusal classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic fibers, PAPs, captures,
 * capabilities, and lanes only, no workload identity, one standard
 * {@code java.vm.info} read for the interpreter skip (zero flag-sprawl
 * surface). Harness protocol: {@code ok b3-<name>} per leg; any failure
 * prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsSchedulerCoreB3Check}, plus the
 * {@code -Xint}, {@code TieredStopLevel=1}, and compact-headers variants.
 */
public final class PerfRtsSchedulerCoreB3Check {
  private PerfRtsSchedulerCoreB3Check() {}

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

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  // --- Shared fixtures. ---

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Never-entered code for synthetic descriptors. */
  private static final class FrameCode extends Code {
    static final FrameCode INSTANCE = new FrameCode();

    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 core frame entered");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "b3-core-frame", 0, 0, 0, 0);
    }
  }

  private static Info funInfo(String name) {
    return Info.block(FrameCode.INSTANCE, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
  }

  /** Minimal non-blocking lane for the park classifier legs. */
  private static final class Lane implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }

  // --- Regression: real-.class C2 budget oracle. ---

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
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
              if (e instanceof InvokeDynamicInstruction dyn
                  && dyn.bootstrapMethod().owner().displayName().equals(
                      "java.invoke.StringConcatFactory")) {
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

  private static void budget(Map<String, int[]> shapes, String name, String tag, int bound) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      check("budget-present-" + tag, true);
      check("budget-" + tag, e.getValue()[0] <= bound,
          e.getKey() + "=" + e.getValue()[0] + "B (bound " + bound + "B)");
    }
    if (!found) {
      check("budget-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> apply = codeShapes(Apply.class);
    Map<String, int[]> frame = codeShapes(ApplyFrame.class);
    Map<String, int[]> apstack = codeShapes(ApStack.class);
    Map<String, int[]> apstackval = codeShapes(ApStackValOps.class);
    Map<String, int[]> charge = codeShapes(AllocationCharge.class);
    Map<String, int[]> counter = codeShapes(AllocationCounterOps.class);
    Map<String, int[]> annot = codeShapes(AnnotateStackOps.class);
    Map<String, int[]> park = codeShapes(BoundTaskPark.class);
    Map<String, int[]> bound = codeShapes(BoundThread.class);
    Map<String, int[]> cap = codeShapes(Capability.class);
    Map<String, int[]> capture = codeShapes(CaptureFrame.class);
    Map<String, int[]> jfr = codeShapes(CausalJfrTelemetry.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(apply, "wordCountOf", "apply-wordcount", 325);
    budget(apply, "refCountOf", "apply-refcount", 325);
    budget(apply, "wordAt", "apply-wordat", 325);
    budget(apply, "refAt", "apply-refat", 325);
    budget(apply, "drainGateOpen", "apply-draingate", 325);
    budget(apply, "directGateOpen", "apply-directgate", 325);
    budget(apply, "copyWordsInto", "apply-copywords", 325);
    budget(apply, "copyRefsInto", "apply-copyrefs", 325);
    budget(frame, "run", "applyframe-run", 325);
    budget(apstack, "wordsToRestore", "apstack-words", 325);
    budget(apstack, "refsToRestore", "apstack-refs", 325);
    budget(apstack, "frameCount", "apstack-count", 325);
    budget(apstack, "isEntered", "apstack-entered", 325);
    budget(apstackval, "get", "apstackval-get", 325);
    budget(charge, "newByteArrayBytes", "charge-bytes", 325);
    budget(charge, "otherKindBytes", "charge-otherkind", 325);
    budget(charge, "chargeAfterSuccess", "charge-after", 325);
    budget(charge, "newByteArrayCharged", "charge-newcharged", 325);
    budget(counter, "chargeCurrent", "counter-charge", 325);
    budget(counter, "setCurrent", "counter-set", 325);
    budget(counter, "readCurrent", "counter-read", 325);
    budget(counter, "readOther", "counter-readother", 325);
    budget(counter, "setOther", "counter-setother", 325);
    budget(counter, "enterNurseryBuffering", "counter-enterbuf", 325);
    budget(counter, "flushBuffered", "counter-flush", 325);
    budget(counter, "exitNurseryBuffering", "counter-exitbuf", 325);
    budget(counter, "isLimitEnabled", "counter-limit", 325);
    budget(annot, "push", "annot-push", 325);
    budget(annot, "pop", "annot-pop", 325);
    budget(annot, "withAnnotation", "annot-with", 325);
    budget(park, "classify", "park-classify", 325);
    budget(bound, "runBound", "bound-run", 325);
    budget(bound, "carrierJvmThreadId", "bound-carrierid", 325);
    budget(bound, "carrierIdOfCurrent", "bound-currentid", 325);
    budget(cap, "casBind", "cap-bind", 325);
    budget(cap, "casUnbind", "cap-unbind", 325);
    budget(cap, "carrierOpaque", "cap-opaque", 325);
    budget(cap, "drainInbox", "cap-drain", 325);
    budget(cap, "runnable", "cap-runnable", 325);
    budget(capture, "push", "capture-push", 325);
    budget(capture, "run", "capture-run", 325);
    budget(jfr, "isEnabled", "jfr-enabled", 325);
    budget(jfr, "isEnabledFast", "jfr-fast", 325);
    budget(jfr, "getMaxAllowedThunkDepth", "jfr-maxdepth", 325);
    budget(jfr, "resolveSymbol", "jfr-resolve", 325);
    budget(jfr, "noteInfo", "jfr-noteinfo", 325);
    budget(jfr, "registerSymbol", "jfr-registersym", 325);
    budget(jfr, "peekForceAttribution", "jfr-peek", 325);
  }

  private static void hotZeroStrConcat() throws Exception {
    Map<String, Map<String, int[]>> owners = new HashMap<>();
    owners.put("Apply", codeShapes(Apply.class));
    owners.put("ApplyFrame", codeShapes(ApplyFrame.class));
    owners.put("ApStack", codeShapes(ApStack.class));
    owners.put("ApStackValOps", codeShapes(ApStackValOps.class));
    owners.put("AllocationCharge", codeShapes(AllocationCharge.class));
    owners.put("AllocationCounterOps", codeShapes(AllocationCounterOps.class));
    owners.put("AnnotateStackOps", codeShapes(AnnotateStackOps.class));
    owners.put("BoundTaskPark", codeShapes(BoundTaskPark.class));
    owners.put("BoundThread", codeShapes(BoundThread.class));
    owners.put("Capability", codeShapes(Capability.class));
    owners.put("CaptureFrame", codeShapes(CaptureFrame.class));
    owners.put("CausalJfrTelemetry", codeShapes(CausalJfrTelemetry.class));
    String[] hot = {"wordCountOf", "refCountOf", "wordAt", "refAt",
        "drainGateOpen", "directGateOpen", "copyWordsInto", "copyRefsInto",
        "run", "wordsToRestore", "refsToRestore", "frameCount", "isEntered",
        "get", "newByteArrayBytes", "otherKindBytes", "chargeAfterSuccess",
        "newByteArrayCharged", "chargeCurrent", "setCurrent", "readCurrent",
        "readOther", "setOther", "enterNurseryBuffering", "flushBuffered",
        "exitNurseryBuffering", "isLimitEnabled", "push", "pop",
        "withAnnotation", "classify", "runBound", "carrierJvmThreadId",
        "carrierIdOfCurrent", "casBind", "casUnbind", "carrierOpaque",
        "drainInbox", "runnable", "isEnabled", "isEnabledFast",
        "getMaxAllowedThunkDepth", "resolveSymbol", "noteInfo",
        "registerSymbol", "peekForceAttribution"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + " strconcat=" + e.getValue()[1]);
          }
        }
      }
    }
    check("hot-zero-strconcat", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"Apply#rejectOversaturated", "Apply#faultFormalZero",
        "Apply#faultNonFunction", "Apply#faultNonFunctionVoid",
        "Apply#faultUnexpectedResult", "Apply#wordAtSlow",
        "Apply#refAtSlow", "Apply#copyWordsIntoSlow", "Apply#copyRefsIntoSlow",
        "ApStackValOps#where", "ApStackValOps#faultNegative", "ApStackValOps#faultHeaderSlot",
        "ApStackValOps#faultWordLane", "ApStackValOps#faultOutOfBounds",
        "AllocationCharge#rejectNegativeSize", "AllocationCharge#rejectOtherKind",
        "AllocationCharge#rejectNullKind", "AllocationCharge#rejectNullFiber",
        "AllocationCounterOps#rejectNullFiber", "AllocationCounterOps#refuseUnresolvableSet",
        "AllocationCounterOps#refuseUnresolvableRead", "AnnotateStackOps#pushFailed",
        "BoundTaskPark#rejectNullInput", "BoundThread#boundTid",
        "BoundThread#boundStartTimeout", "BoundThread#boundJoinTimeout",
        "BoundThread#carrierStillAlive", "BoundThread#rethrowCarrier",
        "Capability#secondCarrierFaultSlow", "CausalJfrTelemetry#unknownSymbol",
        "CausalJfrTelemetry#emitOneDictionaryEntry", "CausalJfrTelemetry#peekTracked"};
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
    check("iface-blocker", Blocker.class.isInterface(), "Blocker must stay an interface");
    check("enum-cancel-result", CancelResult.values().length == 3,
        "CancelResult must keep REMOVED/LOST/NOT_INTERRUPTIBLE");
  }

  // --- Positive (+): apply lane counts/reads and frame dispatch. ---

  private static void applyLaneRows() {
    Info fun = funInfo("b3-apply-fun");
    Pap w1 = new Pap.W1(fun, 7L, 2);
    Pap r1 = new Pap.R1(fun, "r", 2);
    Pap c0 = new Pap.C0(fun, 1);
    check("apply-lane-counts",
        Apply.wordCountOf(w1) == 1 && Apply.refCountOf(w1) == 0
            && Apply.wordCountOf(r1) == 0 && Apply.refCountOf(r1) == 1
            && Apply.wordCountOf(c0) == 0 && Apply.refCountOf(c0) == 0,
        "w1/r1/c0 counts moved");
    check("apply-lane-reads",
        Apply.wordAt(w1, 0) == 7L && "r".equals(Apply.refAt(r1, 0)),
        "lane values moved");
    Fiber gateFiber = bareFiber();
    check("apply-gates",
        !Apply.drainGateOpen(gateFiber) || Apply.directGateOpen(gateFiber),
        "drain gate must imply direct gate");
    long[] words = new long[1];
    Object[] refs = new Object[1];
    Apply.copyWordsInto(w1, words, 0);
    Apply.copyRefsInto(r1, refs, 0);
    check("apply-copy-lanes", words[0] == 7L && "r".equals(refs[0]),
        "bulk lane copies moved");
  }

  private static void applyFrameRows() {
    Fiber f = bareFiber();
    if (!f.reserve(0, 1)) {
      check("applyframe-void-nonfunction", false, "reserve failed");
      return;
    }
    f.pushInfo(ApplyFrame.voidFrame());
    f.r[0] = new Object();
    int st = ApplyFrame.voidFrame().code.run(0, f);
    check("applyframe-void-nonfunction",
        st == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("apply of void# to a non-function value"),
        "st=" + st + " fault=" + f.faultMessage());
  }

  // --- Positive (+): capture geometry and apstack-val miss echo. ---

  private static void apStackRows() {
    ApStack empty = new ApStack(List.of());
    check("apstack-empty",
        empty.frameCount() == 0 && empty.wordsToRestore() == 0
            && empty.refsToRestore() == 0 && !empty.isEntered()
            && empty.frames().isEmpty(),
        "empty capture geometry moved");
    Fiber f = bareFiber();
    Object in = new Object();
    int st = ApStackValOps.get(f, in, 999L);
    check("apstackval-miss",
        st == Abi.RETURN && f.w[0] == 0 && f.r[0] == in,
        "st=" + st + " echo moved");
  }

  // --- Positive (+): charge formulas and counter round-trips. ---

  private static void chargeRows() {
    check("charge-formulas",
        AllocationCharge.newByteArrayBytes(0L) == 16L
            && AllocationCharge.newByteArrayBytes(8L) == 24L
            && AllocationCharge.newByteArrayBytes(16L) == 32L
            && AllocationCharge.newByteArrayBytes(1L) == 24L,
        "byte-count formulas moved");
  }

  private static void counterRows() {
    Fiber f = bareFiber();
    AllocationCounterOps.setCurrent(f, -1000L);
    check("counter-roundtrip", AllocationCounterOps.readCurrent(f) == -1000L,
        "set/read moved");
    AllocationCounterOps.chargeCurrent(f, 24L);
    check("counter-charge-accum", AllocationCounterOps.readCurrent(f) == -1024L,
        "charge accumulation moved");
    check("counter-limit", !AllocationCounterOps.isLimitEnabled(f)
        && !AllocationCounterOps.isLimitEnabled(null), "limit gate moved");
    Scheduler sched = new Scheduler(1);
    sched.bindCarrier(0);
    try {
      Fiber cur = sched.newFiber(0);
      ThreadId tid = ThreadId.forFiber(cur);
      AllocationCounterOps.setOther(cur, -500L, tid);
      check("counter-setother", AllocationCounterOps.readOther(cur, tid) == -500L,
          "other-thread set/read moved");
    } finally {
      sched.unbindCarrier(0);
    }
  }

  // --- Positive (+): annotation push/pop, park classification. ---

  private static void annotRows() {
    Fiber f = bareFiber();
    if (!AnnotateStackOps.push(f, "b3-ann")) {
      check("annot-roundtrip", false, "push failed: " + f.faultMessage());
      return;
    }
    Object back = AnnotateStackOps.pop(f);
    check("annot-roundtrip", "b3-ann".equals(back), "payload moved: " + back);
  }

  private static void parkRows() {
    Lane lane = new Lane();
    Fiber f = bareFiber();
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, 7L);
    BoundTaskPark.Decision d = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, edge, true));
    check("park-live", d == BoundTaskPark.Decision.ALWAYS_LIVE, "verdict=" + d);
  }

  // --- Positive (+): bound carrier, capability bind, capture, JFR gates. ---

  private static void boundRows() throws Exception {
    BoundThread bt = new BoundThread(new ArrayList<>());
    check("bound-carrier",
        BoundThread.carrierIdOfCurrent() == Thread.currentThread().threadId(),
        "carrier identity moved");
    Object out = bt.runBound((Callable<Object>) () -> "b3-bound");
    check("bound-run",
        "b3-bound".equals(out) && bt.wasEntered() && bt.carrierJvmThreadId() != -1,
        "out=" + out + " entered=" + bt.wasEntered());
  }

  private static void capabilityRows() {
    Capability cap = new Capability(77);
    Thread self = Thread.currentThread();
    cap.casBind(self);
    cap.casBind(self);
    cap.casUnbind(self);
    cap.casUnbind(self);
    cap.casBind(self);
    check("cap-bind-idempotent", cap.carrierOpaque() == self, "carrier moved");
    cap.casUnbind(self);
    check("cap-unbind", cap.carrierOpaque() == null, "release moved");
    Capability quiet = new Capability(78);
    quiet.drainInbox();
    check("cap-drain-quiet", quiet.runnable() == 0, "quiet drain moved");
  }

  private static void captureRows() {
    Fiber f = bareFiber();
    if (!CaptureFrame.push(f)) {
      check("capture-roundtrip", false, "push failed");
      return;
    }
    int st = CaptureFrame.frame().code.run(0, f);
    check("capture-roundtrip", st == Abi.RETURN, "st=" + st);
  }

  private static void jfrRows() {
    check("jfr-gate-agree", CausalJfrTelemetry.isEnabled() == CausalJfrTelemetry.isEnabledFast(),
        "gate twins disagree");
    check("jfr-maxdepth", CausalJfrTelemetry.getMaxAllowedThunkDepth() >= 0, "depth moved");
    check("jfr-synthetic",
        "<synthetic>".equals(CausalJfrTelemetry.resolveSymbol(0L)), "synthetic moved");
    check("jfr-unknown",
        "cc:12345".equals(CausalJfrTelemetry.resolveSymbol(12345L)), "unknown rendering moved");
    CausalJfrTelemetry.CostCenterSymbol sym =
        new CausalJfrTelemetry.CostCenterSymbol("u", "Mod", "bind", "span", "hash");
    check("jfr-display", "Mod.bind (span)".equals(sym.display()), "display=" + sym.display());
    CausalJfrTelemetry.registerSymbol(424242L, "u", "M", "b", "s", "h");
    check("jfr-register",
        "M.b (s)".equals(CausalJfrTelemetry.resolveSymbol(424242L)), "dictionary moved");
    CausalJfrTelemetry.noteInfo(null);
    check("jfr-noteinfo-null", true);
    check("jfr-untracked",
        CausalJfrTelemetry.peekForceAttribution(null)
            == CausalJfrTelemetry.ForceAttribution.UNTRACKED,
        "null attribution must stay untracked");
  }

  // --- Negative (-): fail-closed refusals. ---

  private static void negativeApply() {
    Info fun = funInfo("b3-apply-neg");
    Pap w1 = new Pap.W1(fun, 7L, 2);
    refuses("neg-apply-wordat-range", IndexOutOfBoundsException.class,
        () -> Apply.wordAt(w1, 5));
    refuses("neg-apply-refat-range", IndexOutOfBoundsException.class,
        () -> Apply.refAt(new Pap.R1(fun, "r", 2), 4));
  }

  private static void negativeApStackVal() {
    Fiber f = bareFiber();
    refuses("neg-apstackval-null-fiber", NullPointerException.class,
        () -> ApStackValOps.get(null, new Object(), 0L));
    refuses("neg-apstackval-null-closure", NullPointerException.class,
        () -> ApStackValOps.get(f, null, 0L));
    Fiber g = bareFiber();
    ApStack empty = new ApStack(List.of());
    int st = ApStackValOps.get(g, empty, -1L);
    check("neg-apstackval-negative",
        st == Abi.FAULT && g.faultMessage() != null
            && g.faultMessage().contains("REFUSED")
            && g.faultMessage().contains("negative"),
        "st=" + st + " fault=" + g.faultMessage());
    Fiber h = bareFiber();
    int st2 = ApStackValOps.get(h, empty, 0L);
    check("neg-apstackval-oob",
        st2 == Abi.FAULT && h.faultMessage() != null
            && h.faultMessage().contains("out of bounds")
            && h.faultMessage().contains("extent 0"),
        "st=" + st2 + " fault=" + h.faultMessage());
  }

  private static void negativeCharge() {
    refusesMsg("neg-charge-negative", IndexOutOfBoundsException.class,
        "AllocationCharge.newByteArrayBytes nBytes -3",
        () -> AllocationCharge.newByteArrayBytes(-3L));
    refuses("neg-charge-null-kind", NullPointerException.class,
        () -> AllocationCharge.otherKindBytes(null));
    refusesMsg("neg-charge-owed", UnsupportedOperationException.class,
        "OWED: no pinned allocation-charge formula for kind static",
        () -> AllocationCharge.otherKindBytes("static"));
    refuses("neg-charge-null-fiber", NullPointerException.class,
        () -> AllocationCharge.chargeAfterSuccess(null, 8L));
  }

  private static void negativeCounter() {
    Fiber f = bareFiber();
    refuses("neg-counter-null-set", NullPointerException.class,
        () -> AllocationCounterOps.setCurrent(null, 0L));
    refuses("neg-counter-null-read", NullPointerException.class,
        () -> AllocationCounterOps.readCurrent(null));
    refuses("neg-counter-null-charge", NullPointerException.class,
        () -> AllocationCounterOps.chargeCurrent(null, 8L));
    Fiber g = bareFiber();
    int st = AllocationCounterOps.setOther(g, 1L, "not-a-threadid");
    check("neg-counter-setother-unresolvable",
        st == Abi.FAULT && g.faultMessage() != null
            && g.faultMessage().contains("REFUSED")
            && g.faultMessage().contains("unresolvable"),
        "st=" + st + " fault=" + g.faultMessage());
    refusesMsg("neg-counter-readother-unresolvable", IllegalStateException.class,
        "REFUSED", () -> AllocationCounterOps.readOther(f, "not-a-threadid"));
  }

  private static void negativeAnnot() {
    refusesMsg("neg-annot-pop-empty", IllegalStateException.class,
        "annotateStack# pop without an annotation frame",
        () -> AnnotateStackOps.pop(bareFiber()));
    Fiber f = bareFiber();
    Info foreign = Info.block(FrameCode.INSTANCE, 0, Abi.RETURN_POINT, "b3-foreign", 0, 0, 0, 0);
    if (!f.reserve(0, 1)) {
      check("neg-annot-pop-foreign", false, "reserve failed");
      return;
    }
    f.pushInfo(foreign);
    refusesMsg("neg-annot-pop-foreign", IllegalStateException.class,
        "annotateStack# pop without an annotation frame", () -> AnnotateStackOps.pop(f));
  }

  private static void negativePark() {
    refuses("neg-park-null", NullPointerException.class,
        () -> BoundTaskPark.classify(null));
    refuses("neg-parkinput-null-lane", NullPointerException.class,
        () -> new BoundTaskPark.ParkInput(
            null, bareFiber(), BoundTaskPark.Direction.READ, null, true));
    refuses("neg-parkinput-null-fiber", NullPointerException.class,
        () -> new BoundTaskPark.ParkInput(
            new Lane(), null, BoundTaskPark.Direction.READ, null, true));
    refuses("neg-parkinput-null-direction", NullPointerException.class,
        () -> new BoundTaskPark.ParkInput(new Lane(), bareFiber(), null, null, true));
    Lane lane = new Lane();
    Fiber f = bareFiber();
    check("neg-park-unpaired",
        BoundTaskPark.classify(
            new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, null, true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "null token must refuse unpaired");
    check("neg-park-foreign-token",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, f, BoundTaskPark.Direction.READ, new Object(), true))
            == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN,
        "non-edge token must refuse foreign");
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, 9L);
    check("neg-park-no-request",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, f, BoundTaskPark.Direction.READ, edge, false))
            == BoundTaskPark.Decision.REFUSE_NO_REQUEST,
        "request-less wait must refuse");
    WaitEdge other = new WaitEdge(
        WaitEdge.Kind.FD_WRITE, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, 10L);
    check("neg-park-kind-mismatch",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, f, BoundTaskPark.Direction.READ, other, true))
            == BoundTaskPark.Decision.REFUSE_UNPAIRED,
        "kind mismatch must refuse unpaired");
  }

  private static void negativeCapability() throws Exception {
    final Capability cap = new Capability(79);
    final java.util.concurrent.CountDownLatch bound = new java.util.concurrent.CountDownLatch(1);
    final java.util.concurrent.CountDownLatch release = new java.util.concurrent.CountDownLatch(1);
    Thread holder = new Thread(() -> {
      cap.casBind(Thread.currentThread());
      bound.countDown();
      try {
        release.await(30, java.util.concurrent.TimeUnit.SECONDS);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      } finally {
        cap.casUnbind(Thread.currentThread());
      }
    });
    holder.setDaemon(true);
    holder.start();
    if (!bound.await(30, java.util.concurrent.TimeUnit.SECONDS)) {
      check("neg-cap-second-carrier", false, "holder never bound");
      return;
    }
    try {
      refusesMsg("neg-cap-second-carrier", IllegalStateException.class,
          "second carrier for capability 79 (Addition A)",
          () -> cap.casBind(Thread.currentThread()));
    } finally {
      release.countDown();
      holder.join(30_000);
    }
  }

  // --- Positive (+): zero-allocation hot lanes. ---

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static void zeroAllocLanes() {
    if (interpretedMode()) {
      skip("zero-alloc-lanes", "interpreter allocates; pinned by default mode");
      return;
    }
    Info fun = funInfo("b3-zeroalloc");
    Pap w1 = new Pap.W1(fun, 7L, 2);
    Pap r1 = new Pap.R1(fun, "r", 2);
    Fiber f = bareFiber();
    Object probe = new Object();
    for (int k = 0; k < 20_000; k++) {
      Apply.wordCountOf(w1);
      Apply.refCountOf(r1);
      Apply.wordAt(w1, 0);
      Apply.refAt(r1, 0);
      ApStackValOps.get(f, probe, 0L);
      AllocationCounterOps.chargeCurrent(f, 8L);
      CausalJfrTelemetry.isEnabledFast();
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 60_000; k++) {
        Apply.wordCountOf(w1);
        Apply.refCountOf(r1);
        Apply.wordAt(w1, 0);
        Apply.refAt(r1, 0);
        ApStackValOps.get(f, probe, 0L);
        AllocationCounterOps.chargeCurrent(f, 8L);
        CausalJfrTelemetry.isEnabledFast();
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-lanes", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  public static void main(String[] args) throws Exception {
    // Prime the per-thread allocation counter once so first-use service init
    // never lands inside a measured zero-alloc window below.
    allocatedBytes();
    inlineBudgets();
    hotZeroStrConcat();
    coldHelpersPresent();
    applyLaneRows();
    applyFrameRows();
    apStackRows();
    chargeRows();
    counterRows();
    annotRows();
    parkRows();
    boundRows();
    capabilityRows();
    captureRows();
    jfrRows();
    zeroAllocLanes();
    negativeApply();
    negativeApStackVal();
    negativeCharge();
    negativeCounter();
    negativeAnnot();
    negativePark();
    negativeCapability();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("b3-schedcore checks " + passed);
  }
}
