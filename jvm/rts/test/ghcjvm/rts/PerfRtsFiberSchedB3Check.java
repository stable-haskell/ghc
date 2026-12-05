// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS fiber/scheduling
 * hot-path (handoff lanes, reserve/snap, async queue + unwind, mask,
 * killThread, keepAlive) C2 inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code Fiber}, {@code FiberState},
 * {@code Interruptibility}, {@code KeepAlive}, {@code KillThreadOps}, {@code
 * MaskFrame}, {@code AsyncReq}, {@code AsyncResume}, {@code AsyncUnwind}):
 * the W14-2 handoff-lane refusals move to {@code handoffArgSlow} / {@code
 * handoffStateSlow}, the {@code restoreTopSlice} offset refusal to {@code
 * restoreSliceOffsetSlow}, the {@code snapAndPop} underflow fault to {@code
 * throwSnapAndPopUnderflowSlow}, and the {@code reserve} stack-limit fault
 * (message + {@code STACK_OVERFLOW} raise + Slice 4 stamp) to {@code
 * faultStackLimitSlow}; the masked-slot settle probe drops its {@code
 * STATES} enum projection for the unboxed {@code isPending()} int
 * comparison; the async walks hoist their pure constant frame identities
 * out of the loop and short-circuit the empty-segment capture probe; and
 * the two scheduling enums gain cached {@code VALUES} tables plus total
 * {@code fromOrdinal} projections so no hot path pays a {@code values()}
 * clone or a {@code valueOf} lookup. Every refusal class and message is
 * byte-identical, VarHandle/JMM ordering, masking, interruptibility, and
 * INV-STACK-001..005 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (touched hot
 *   entries fit {@code FreqInlineSize}, cold helpers present, hot entries
 *   carry zero {@code invokedynamic} string concats);</li>
 *   <li>positive (+): mounted/parked handoff round-trips, snapshot
 *   round-trip, stack-limit fault shape, masked-slot settle, exactly-once
 *   async claim, empty-stack and mask-arm unwinds, mask restore, enum
 *   projections, and zero-allocation hot paths;</li>
 *   <li>negative (-): handoff arg/extent, snapshot underflow,
 *   restore-offset, special-frame push, frame underflow, wild-ordinal,
 *   null-async, and null-handshake refusals fail closed with the exact
 *   pre-B3 refusal classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic fibers and requests only,
 * no workload identity, one standard {@code java.vm.info} read for the
 * interpreter skip (zero flag-sprawl surface). Harness protocol:
 * {@code ok b3-<name>} per leg; any failure prints {@code FAIL b3-<name>}
 * and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsFiberSchedB3Check}, plus the
 * {@code -Xint}, {@code TieredStopLevel=1}, and compact-headers variants.
 */
public final class PerfRtsFiberSchedB3Check {
  private PerfRtsFiberSchedB3Check() {}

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

  private static Info frame(String name, int refSlots, int wordSlots) {
    return Info.block(FrameCode.INSTANCE, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
  }

  /** Never-entered code for synthetic frame descriptors. */
  private static final class FrameCode extends Code {
    static final FrameCode INSTANCE = new FrameCode();

    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 frame entered");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "b3-frame", 0, 0, 0, 0);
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
    Map<String, int[]> fib = codeShapes(Fiber.class);
    Map<String, int[]> req = codeShapes(AsyncReq.class);
    Map<String, int[]> unwind = codeShapes(AsyncUnwind.class);
    Map<String, int[]> resume = codeShapes(AsyncResume.class);
    Map<String, int[]> mask = codeShapes(MaskFrame.class);
    Map<String, int[]> kill = codeShapes(KillThreadOps.class);
    Map<String, int[]> keep = codeShapes(KeepAlive.class);
    Map<String, int[]> fstate = codeShapes(FiberState.class);
    Map<String, int[]> intr = codeShapes(Interruptibility.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(fib, "writeHandoffRef", "fiber-handoff-wref", 325);
    budget(fib, "writeHandoffWord", "fiber-handoff-wword", 325);
    budget(fib, "readHandoffRef", "fiber-handoff-rref", 325);
    budget(fib, "readHandoffWord", "fiber-handoff-rword", 325);
    budget(fib, "snapAndPop", "fiber-snap", 325);
    budget(fib, "pushContinuation", "fiber-pushcont", 325);
    budget(fib, "pushInfo", "fiber-pushinfo", 325);
    budget(fib, "pushMaskInfo", "fiber-pushmask", 325);
    budget(fib, "popFrame", "fiber-popframe", 325);
    budget(fib, "hasPendingAsync", "fiber-haspending", 325);
    budget(fib, "enqueueAsync", "fiber-enqueue", 325);
    budget(fib, "dropSettledMaskedSlot", "fiber-dropslot", 325);
    budget(fib, "reserve", "fiber-reserve", 325);
    budget(mask, "push", "mask-push", 325);
    budget(mask, "finishInline", "mask-finish", 325);
    budget(mask, "finishNestedInline", "mask-nested", 325);
    budget(kill, "canResumeInline", "kill-inline", 325);
    budget(kill, "killThread", "kill-thread", 325);
    budget(keep, "apply", "keepalive-apply", 325);
    budget(req, "isPending", "async-ispending", 325);
    budget(req, "delivered", "async-delivered", 325);
    budget(req, "claimRaised", "async-claim", 325);
    budget(unwind, "run", "unwind-run", 325);
    budget(unwind, "unwindWithoutCapture", "unwind-nocap", 325);
    budget(unwind, "needsApStackCapture", "unwind-probe", 325);
    budget(resume, "run", "resume-run", 325);
    budget(fstate, "fromOrdinal", "enum-fiberstate", 325);
    budget(intr, "fromOrdinal", "enum-interrupt", 325);
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, Map<String, int[]>> owners = Map.of(
        "Fiber", codeShapes(Fiber.class),
        "MaskFrame", codeShapes(MaskFrame.class),
        "KillThreadOps", codeShapes(KillThreadOps.class),
        "KeepAlive", codeShapes(KeepAlive.class),
        "AsyncReq", codeShapes(AsyncReq.class),
        "AsyncUnwind", codeShapes(AsyncUnwind.class),
        "AsyncResume", codeShapes(AsyncResume.class));
    String[] hot = {"writeHandoffRef", "writeHandoffWord", "readHandoffRef", "readHandoffWord",
        "snapAndPop", "pushContinuation", "pushInfo", "pushMaskInfo", "popFrame",
        "hasPendingAsync", "enqueueAsync", "dropSettledMaskedSlot", "reserve",
        "push", "finishInline", "finishNestedInline",
        "canResumeInline", "killThread", "apply",
        "isPending", "delivered", "claimRaised", "state",
        "run", "unwindWithoutCapture", "needsApStackCapture"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + "[indy=" + e.getValue()[1] + "]");
          }
        }
      }
    }
    check("hot-zero-indy", offenders.isEmpty(), String.join(",", offenders));
  }

  private static void coldHelpersPresent() throws Exception {
    for (String m : new String[] {"handoffArgSlow", "handoffStateSlow",
        "restoreSliceOffsetSlow", "throwSnapAndPopUnderflowSlow", "growReserveCold"}) {
      check("cold-helpers-present", hasDeclared(Fiber.class, m), "Fiber." + m + " missing");
    }
    check("cold-helpers-present", hasDeclared(Fiber.class, "faultStackLimitSlow"),
        "Fiber.faultStackLimitSlow missing");
    check("cold-helpers-present", hasDeclared(AsyncReq.class, "isPending"),
        "AsyncReq.isPending missing");
    check("cold-helpers-present", hasDeclared(FiberState.class, "fromOrdinal"),
        "FiberState.fromOrdinal missing");
    check("cold-helpers-present", hasDeclared(Interruptibility.class, "fromOrdinal"),
        "Interruptibility.fromOrdinal missing");
  }

  private static boolean hasDeclared(Class<?> cls, String name) {
    for (java.lang.reflect.Method m : cls.getDeclaredMethods()) {
      if (m.getName().equals(name)) {
        return true;
      }
    }
    return false;
  }

  // --- Positive (+): repaired hot paths keep exact semantics. ---

  private static void handoffMountedRoundTrip() {
    Fiber f = bareFiber();
    Object v = new Object();
    f.writeHandoffRef(1, v);
    f.writeHandoffWord(1, 77L);
    check("handoff-mounted-roundtrip",
        f.readHandoffRef(1) == v && f.readHandoffWord(1) == 77L, "mounted handoff mismatch");
  }

  private static void handoffParkedRoundTrip() {
    Fiber f = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    Object v = new Object();
    f.writeHandoffRef(0, v);
    f.writeHandoffWord(1, 78L);
    check("handoff-parked-roundtrip",
        f.readHandoffRef(0) == v && f.readHandoffWord(1) == 78L, "parked handoff mismatch");
  }

  private static void snapRoundTrip() {
    Fiber f = bareFiber();
    Info info = frame("b3-snap", 2, 1);
    if (!f.reserve(1, 3)) {
      check("snap-roundtrip", false, "setup reserve: " + f.faultMessage());
      return;
    }
    Object a = new Object();
    Object b = new Object();
    f.pushR(a);
    f.pushR(b);
    f.pushW(11L);
    f.pushContinuation(info);
    int depthW = f.stackDepthWords();
    int depthR = f.stackDepthRefs();
    ApStack.FrameSnap snap = f.snapAndPop(info);
    check("snap-roundtrip",
        snap.words.length == 1 && snap.refs.length == 2
            && snap.refs[0] == a && snap.refs[1] == b
            && f.stackDepthWords() == depthW - 1 && f.stackDepthRefs() == depthR - 3,
        "snap mismatch");
  }

  private static void reserveLimitFault() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    boolean ok = f.reserve(0, 1000);
    check("reserve-limit-fault",
        !ok && f.reserveFailed() == Abi.RAISE
            && f.faultMessage() != null
            && f.faultMessage().startsWith("stack limit exceeded: 64 slots per lane (word 0, reference 1000)")
            && f.raised != null && "stackOverflow".equals(f.raised.tag()),
        "fault=" + f.faultMessage() + " raised=" + f.raised);
  }

  private static HsException userEx(Object payload) {
    return new HsException(HsException.USER, payload);
  }

  private static void maskedSlotDrop() {
    Fiber f = bareFiber();
    AsyncReq req = new AsyncReq(7, userEx("b3"), "b3-drop");
    f.maskedSlot = req;
    f.dropSettledMaskedSlot();
    boolean keptPending = f.maskedSlot == req;
    boolean claimed = req.claimRaised();
    f.dropSettledMaskedSlot();
    check("maskedslot-drop", keptPending && claimed && f.maskedSlot == null && !req.isPending(),
        "settle mishandled");
  }

  private static void asyncReqOnce() {
    AsyncReq req = new AsyncReq(9, userEx("b3-once"), "b3-once");
    boolean first = req.claimRaised();
    boolean second = req.claimRaised();
    boolean revoke = req.claimRevoked();
    boolean release = req.claimReleased();
    check("asyncreq-once",
        req.isPending() == false && first && !second && !revoke && !release
            && req.delivered() && req.state() == AsyncReq.State.RAISED,
        "claim mishandled");
  }

  private static void unwindEmpty() {
    Fiber f = bareFiber();
    int st = AsyncUnwind.run(f);
    check("unwind-empty-fault", st == Abi.FAULT, "st=" + st);
  }

  private static void unwindMaskArm() {
    Fiber f = bareFiber();
    if (!MaskFrame.push(f, 7)) {
      check("unwind-mask-arm", false, "setup push");
      return;
    }
    f.mask = 9;
    int st = AsyncUnwind.run(f);
    check("unwind-mask-arm", st == Abi.FAULT && f.mask == 7,
        "st=" + st + " mask=" + f.mask);
  }

  private static void maskRunRestores() {
    Fiber f = bareFiber();
    if (!MaskFrame.push(f, 3)) {
      check("mask-run-restores", false, "setup push");
      return;
    }
    f.mask = 5;
    int st = MaskFrame.frame().code.run(0, f);
    check("mask-run-restores", st == Abi.RETURN && f.mask == 3, "st=" + st + " mask=" + f.mask);
  }

  private static void enumProjection() {
    check("enum-projection",
        FiberState.fromOrdinal(0) == FiberState.RUNNING
            && FiberState.fromOrdinal(3) == FiberState.DONE
            && Interruptibility.fromOrdinal(0) == Interruptibility.UNINTERRUPTIBLE
            && Interruptibility.fromOrdinal(1) == Interruptibility.INTERRUPTIBLE
            && Interruptibility.fromOrdinal(2) == Interruptibility.DEFERRED_TO_CALL_RETURN,
        "projection mismatch");
  }

  // --- Positive (+): zero-allocation hot paths. ---

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static void zeroAllocHandoff() {
    if (interpretedMode()) {
      skip("zero-alloc-handoff", "interpreter allocates; pinned by default mode");
      return;
    }
    Fiber f = bareFiber();
    Object v = new Object();
    for (int k = 0; k < 20_000; k++) {
      f.writeHandoffRef(1, v);
      f.writeHandoffWord(1, k);
      f.readHandoffRef(1);
      f.readHandoffWord(1);
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 40_000; k++) {
        f.writeHandoffRef(1, v);
        f.writeHandoffWord(1, k);
        f.readHandoffRef(1);
        f.readHandoffWord(1);
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-handoff", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  private static void zeroAllocPending() {
    if (interpretedMode()) {
      skip("zero-alloc-pending", "interpreter allocates; pinned by default mode");
      return;
    }
    Fiber f = bareFiber();
    AsyncReq req = new AsyncReq(11, userEx("b3-zero"), "b3-zero");
    f.maskedSlot = req;
    for (int k = 0; k < 20_000; k++) {
      f.hasPendingAsync();
      f.dropSettledMaskedSlot();
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 40_000; k++) {
        f.hasPendingAsync();
        f.dropSettledMaskedSlot();
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-pending", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }
  // --- Negative (-): refusals fail closed with identical shape. ---

  private static void negHandoffArg() {
    Fiber f = bareFiber();
    refusesMsg("neg-handoff-arg", IllegalArgumentException.class, "handoff slot -1",
        () -> f.writeHandoffRef(-1, new Object()));
    refusesMsg("neg-handoff-arg", IllegalArgumentException.class,
        "handoff slot " + Abi.REGISTER_CAPACITY,
        () -> f.readHandoffWord(Abi.REGISTER_CAPACITY));
  }

  private static void negHandoffExtent() {
    Fiber f = Fiber.newScheduledFiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.savedR = new Object[2];
    refusesMsg("neg-handoff-extent", IllegalStateException.class,
        "handoff slot 5 outside the parked extent", () -> f.writeHandoffRef(5, new Object()));
    f.savedW = new long[2];
    refusesMsg("neg-handoff-extent", IllegalStateException.class,
        "handoff slot 5 outside the parked extent", () -> f.readHandoffWord(5));
  }

  private static void negSnapUnderflow() {
    Fiber f = bareFiber();
    Info info = frame("b3-negsnap", 4, 0);
    refusesMsg("neg-snap-underflow", IllegalStateException.class, "snapAndPop: underflow",
        () -> f.snapAndPop(info));
  }

  private static void negRestoreOffset() {
    Fiber f = bareFiber();
    refusesMsg("neg-restore-offset", IllegalArgumentException.class,
        "mask offset outside slice",
        () -> f.restoreTopSlice(new long[1], new Object[1], 0, 7, 0L));
  }

  private static void negPushcontSpecial() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    Info special = Info.block(SpecialCode2.INSTANCE, 0, Abi.RETURN_POINT, "b3-special", 0, 0, 0, 0);
    refusesMsg("neg-pushcont-special", IllegalStateException.class,
        "pushContinuation of special frame", () -> f.pushContinuation(special));
  }

  /** Never-entered special code: its Info carries a non-normal unwind kind. */
  private static final class SpecialCode2 extends Code {
    static final SpecialCode2 INSTANCE = new SpecialCode2();

    @Override
    public int run(int label, Fiber f) {
      return f.fault("b3 special entered");
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.RETURN_POINT, "b3-special", 0, 0, 0, 0);
    }

    @Override
    public int unwind(Fiber f) {
      return Abi.FAULT;
    }
  }

  private static void negPopframeUnderflow() {
    Fiber f = bareFiber();
    Info info = frame("b3-negpop", 1, 0);
    refusesMsg("neg-popframe-underflow", IllegalStateException.class, "popFrame: underflow",
        () -> f.popFrame(info));
    refuses("neg-popframe-underflow", NullPointerException.class, () -> f.popFrame(null));
  }

  private static void negEnumWild() {
    refusesMsg("neg-enum-wild", IllegalArgumentException.class, "wild FiberState ordinal",
        () -> FiberState.fromOrdinal(99));
    refusesMsg("neg-enum-wild", IllegalArgumentException.class, "wild Interruptibility ordinal",
        () -> Interruptibility.fromOrdinal(-1));
  }

  private static void negAsyncReqNull() {
    refuses("neg-asyncreq-null", IllegalArgumentException.class,
        () -> new AsyncReq(1, null, "b3-null"));
  }

  private static void negKillThreadNulls() {
    Fiber f = bareFiber();
    Object ex = new Object();
    refusesMsg("neg-killthread-null-sender", NullPointerException.class, "sender fiber",
        () -> KillThreadOps.killThread(null, new Object(), ex));
    refusesMsg("neg-killthread-null-target", NullPointerException.class, "ThreadId#",
        () -> KillThreadOps.killThread(f, null, ex));
    refusesMsg("neg-killthread-null-ex", NullPointerException.class, "exception",
        () -> KillThreadOps.killThread(f, new Object(), null));
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroIndy();
    coldHelpersPresent();
    handoffMountedRoundTrip();
    handoffParkedRoundTrip();
    snapRoundTrip();
    reserveLimitFault();
    maskedSlotDrop();
    asyncReqOnce();
    unwindEmpty();
    unwindMaskArm();
    maskRunRestores();
    enumProjection();
    zeroAllocHandoff();
    zeroAllocPending();
    negHandoffArg();
    negHandoffExtent();
    negSnapUnderflow();
    negRestoreOffset();
    negPushcontSpecial();
    negPopframeUnderflow();
    negEnumWild();
    negAsyncReqNull();
    negKillThreadNulls();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("b3-fibersched checks " + passed);
  }
}
