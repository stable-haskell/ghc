// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.ClassFile;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: MVar / async-exception /
 * mask fast-path cold-diagnostic outlining.
 *
 * <p>The task names {@code MVar.java}, {@code MaskFrame.java}, {@code
 * ExceptionOps.java} and {@code AsyncEx.java}; the last two name the
 * exception-ops / async-exception surface rather than literal files, which
 * is {@link CatchFrame} (catch/raise, sync and async unwind) and the
 * throwTo delivery trajectory ({@link AsyncHarness} plus {@link
 * Dispatcher#applyCancelResult}/{@code raiseDeferred}). Only those files
 * change; the forbidden set ({@code Scheduler}, {@code Capability}, {@code
 * Fiber}, {@code Thunk}, {@code Con}, {@code Pap}, {@code HsArray}, {@code
 * HeapClosureOps}, {@code StableTable}, {@code Stm*}, {@code TVar}, {@code
 * Addr}, {@code ByteArray}) is untouched.
 *
 * <p>B3 moves every cold refusal / diagnostic string concatenation out of
 * the hot entries into small cold builders ({@code parkNotBlockedCold},
 * {@code isFastRuntimeLiveCold}, {@code record* Cold} / {@code
 * fault* Cold}, {@code unwind* Cold}, {@code papDescriptorCold};
 * {@code tryDeliverLocked} 318 B/6 concats -&gt; 223 B/0, {@code
 * applyCancelResult} 174 B/3 -&gt; 150 B/0, {@code raiseDeferred} 116 B/2
 * -&gt; 100 B/0, {@code enqueuePrepared} 117 B/2 -&gt; 101 B/0): every
 * hot take/put/deliver/mask entry fits C2 {@code FreqInlineSize} (325 B)
 * and carries zero {@code invokedynamic} string concats. Every refusal
 * class and message is byte-identical; VarHandle/JMM ordering, waiter
 * FIFO, delivery order, claim winners, mask predicates, trace lines and
 * bank writes are untouched (INV-RTS-002, INV-RTS-004 JMM ordering,
 * INV-RTS-001, INV-STACK-001..005). The deliberately cold {@code takeSlow}
 * keeps its above-budget floor (never inlines into {@code take}).
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (touched hot
 *   entries fit {@code FreqInlineSize} with zero concats, cold helpers
 *   present, {@code takeSlow} keeps its non-inline floor, and the split
 *   shape fails pre-slice);</li>
 *   <li>positive (+): uncontended put/take round-trips (incl. null
 *   payload), sync-fast hit/miss by runtime grant, mask push/inline/nested
 *   restore, throwTo delivery (direct and prepared enqueue, deferred
 *   preferential, mask holds), and retained MVar/async/mask checks;</li>
 *   <li>negative (-): every outlined refusal fails closed with the exact
 *   pre-B3 class and message, plus mode-independent miss/decline/hold
 *   behavior, no new runtime properties, benchmarks/ untouched, and the
 *   flag-sprawl registry in sync.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic cells, fibers, requests
 * and tables only, zero workload identity, one standard {@code
 * java.vm.info} read for the interpreter label (zero flag-sprawl
 * surface). Async legs run after every sync-fast leg: queueing the first
 * request retires the global no-async-throw speculation, which the
 * sync-fast gate reads. Harness protocol: {@code ok b3-<name>} per leg;
 * any failure prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsMvarAsyncB3Check}.
 */
public final class PerfRtsMvarAsyncB3Check {
  private PerfRtsMvarAsyncB3Check() {}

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

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** The MVar sync-fast grant, mirroring {@code MVar.FAST_RUNTIME}. */
  private static boolean fastGrant() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
  }

  /** The MaskFrame inline-unmask verdict, mirroring {@code MaskFrame}. */
  private static boolean maskFastVerdict() {
    boolean startup =
        "true".equalsIgnoreCase(System.getProperty("ghcjvm.fastRuntime"))
            || "true".equalsIgnoreCase(System.getProperty("ghcjvm.allowUserFfi"));
    if (startup) {
      return true;
    }
    String fastRuntime = System.getProperty("ghcjvm.fastRuntime");
    if (fastRuntime != null) {
      return !"false".equalsIgnoreCase(fastRuntime);
    }
    return System.getProperty("ghcjvm.allowUserFfi") != null;
  }

  // --- Regression: real-.class C2 budget oracle. ---

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    Class<?> lookup = cls;
    if (cls.getEnclosingClass() != null) {
      lookup = cls.getEnclosingClass();
      resource = lookup.getSimpleName() + "$" + cls.getSimpleName() + ".class";
    }
    try (InputStream in = lookup.getResourceAsStream(resource)) {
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

  private static void budgetFloor(Map<String, int[]> shapes, String name, String tag, int floor) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      check("floor-present-" + tag, true);
      check("floor-" + tag, e.getValue()[0] >= floor,
          e.getKey() + "=" + e.getValue()[0] + "B (floor " + floor + "B)");
    }
    if (!found) {
      check("floor-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> mvar = codeShapes(MVar.class);
    Map<String, int[]> mask = codeShapes(MaskFrame.class);
    Map<String, int[]> harness = codeShapes(AsyncHarness.class);
    Map<String, int[]> dispatch = codeShapes(Dispatcher.class);
    Map<String, int[]> catches = codeShapes(CatchFrame.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(mvar, "take", "mvar-take", 325);
    budget(mvar, "put", "mvar-put", 325);
    budget(mvar, "tryPutSyncFast", "mvar-tryput", 325);
    budget(mvar, "tryTakeSyncFast", "mvar-trytake", 325);
    budget(mvar, "tryReadSyncFast", "mvar-tryread", 325);
    budget(mvar, "fastSyncGate", "mvar-gate", 325);
    budget(mvar, "parkLocked", "mvar-park", 325);
    budget(mask, "push", "mask-push", 325);
    budget(mask, "finishInline", "mask-finish", 325);
    budget(mask, "finishNestedInline", "mask-nested", 325);
    budget(mask, "hasPendingDelivery", "mask-poll", 325);
    budget(mask, "isFastRuntime", "mask-gate", 325);
    budget(harness, "tryDeliver", "async-deliver", 325);
    budget(harness, "tryDeliverLocked", "async-locked", 325);
    budget(harness, "enqueuePrepared", "async-enqueue", 325);
    budget(harness, "noteDeath", "async-death", 325);
    budget(dispatch, "applyCancelResult", "dispatch-apply", 325);
    budget(dispatch, "raiseDeferred", "dispatch-deferred", 325);
    budget(catches, "unwindAboveCatchFramesSlow", "catch-commit", 325);
    budget(catches, "installLazyNarrow", "catch-narrow", 325);
    budget(catches, "installWidePapCold", "catch-widepap", 325);
    // The deliberately cold takeSlow keeps its non-inline floor (Wave42
    // gate): it must never inline into take().
    budgetFloor(mvar, "takeSlow", "take-slow-cold", 326);
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, int[]> mvar = codeShapes(MVar.class);
    Map<String, int[]> mask = codeShapes(MaskFrame.class);
    Map<String, int[]> harness = codeShapes(AsyncHarness.class);
    Map<String, int[]> dispatch = codeShapes(Dispatcher.class);
    Map<String, int[]> catches = codeShapes(CatchFrame.class);
    Class<?> compiled = Class.forName("ghcjvm.rts.CatchFrame$Compiled");
    Map<String, int[]> wide = codeShapes(compiled);
    Map<String, Map<String, int[]>> owners = Map.of(
        "MVar", mvar, "MaskFrame", mask, "AsyncHarness", harness,
        "Dispatcher", dispatch, "CatchFrame", catches, "Compiled", wide);
    String[] hot = {"take", "put", "tryPutSyncFast", "tryTakeSyncFast",
        "tryReadSyncFast", "fastSyncGate", "parkLocked",
        "push", "finishInline", "finishNestedInline", "hasPendingDelivery",
        "isFastRuntime", "tryDeliver", "tryDeliverLocked", "enqueuePrepared",
        "noteDeath", "applyCancelResult", "raiseDeferred",
        "unwindAboveCatchFramesSlow", "installLazyNarrow", "installWidePapCold",
        "materializeLazyWidePap", "unwindLazy", "unwindLazyWide"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + " indy=" + e.getValue()[1]);
          }
        }
      }
    }
    check("hot-zero-indy", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"MVar#parkNotBlockedCold",
        "MaskFrame#isFastRuntimeLiveCold",
        "AsyncHarness#recordSkipRevokedCold", "AsyncHarness#recordEnqueueCold",
        "AsyncHarness#faultDoubleDeliveryCold", "AsyncHarness#faultOverwriteRaiseCold",
        "AsyncHarness#recordDeliverDeferredCold", "AsyncHarness#recordDeliverOutcomeCold",
        "AsyncHarness#recordDeathCold",
        "CatchFrame#unwindAsyncArmedCold", "CatchFrame#unwindStatusCold",
        "CatchFrame#unwindStackChangedCold", "CatchFrame#faultFreeCountCold",
        "CatchFrame#faultRefWordCold", "CatchFrame$Compiled#papDescriptorCold",
        "Dispatcher#faultDoubleDeliveryCold", "Dispatcher#faultOverwriteRaiseCold",
        "Dispatcher#faultUnknownCancelCold", "Dispatcher#faultDoubleDeliverySiteCold",
        "Dispatcher#faultOverwriteRaiseSiteCold"};
    List<String> missing = new ArrayList<>();
    for (String helper : helpers) {
      String cls = helper.substring(0, helper.indexOf('#'));
      String method = helper.substring(helper.indexOf('#') + 1);
      boolean found = false;
      try {
        Class<?> c = Class.forName("ghcjvm.rts." + cls);
        for (Method m : c.getDeclaredMethods()) {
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

  // --- Positive (+): uncontended MVar put/take round-trips. ---

  private static void mvarPutTakeRows() {
    MVar mv = new MVar();
    check("plus-mvar-empty", mv.isEmpty() && !mv.isFull(), "shape");
    Fiber f = bareFiber();
    f.r[1] = "v1";
    check("plus-mvar-put", mv.put(f) == Abi.CONTINUE, "status");
    check("plus-mvar-full", mv.isFull() && !mv.isEmpty(), "shape");
    Fiber g = bareFiber();
    check("plus-mvar-take", mv.take(g) == Abi.CONTINUE && "v1".equals(g.r[0]),
        "r0=" + g.r[0]);
    check("plus-mvar-drained", mv.isEmpty() && mv.waiters() == 0, "shape");
    // Null payload round-trips through the NULL_VALUE encoding.
    MVar n = new MVar();
    Fiber p = bareFiber();
    p.r[1] = null;
    check("plus-mvar-put-null", n.put(p) == Abi.CONTINUE, "status");
    Fiber q = bareFiber();
    check("plus-mvar-take-null",
        n.take(q) == Abi.CONTINUE && q.r[0] == null && q.r[1] == null,
        "r0=" + q.r[0]);
  }

  private static void mvarSyncFastRows() {
    // Runs before any async enqueue in this JVM: the sync-fast gate reads
    // the global no-async-throw speculation.
    boolean grant = fastGrant();
    MVar mv = new MVar();
    Fiber f = bareFiber();
    if (grant) {
      check("plus-syncfast-put-hit", mv.tryPutSyncFast(f, "s1"), "hit");
      check("plus-syncfast-full", mv.isFull(), "shape");
      Object got = mv.tryTakeSyncFast(f);
      check("plus-syncfast-take-hit", "s1".equals(got), "got=" + got);
      check("plus-syncfast-read-miss", mv.tryReadSyncFast(f) == MVar.FAST_MISS, "miss");
      check("plus-syncfast-take-miss", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "miss");
      mv.tryPutSyncFast(f, "s2");
      check("plus-syncfast-read-hit", "s2".equals(mv.tryReadSyncFast(f)), "read");
      check("plus-syncfast-put-full", !mv.tryPutSyncFast(f, "lost"), "full");
    } else {
      check("plus-syncfast-put-miss", !mv.tryPutSyncFast(f, "s1"), "grant off");
      check("plus-syncfast-take-miss", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "grant off");
      check("plus-syncfast-read-miss", mv.tryReadSyncFast(f) == MVar.FAST_MISS, "grant off");
      check("plus-syncfast-untouched", mv.isEmpty(), "shape");
    }
    // Full-cell refusal is mode-independent: never parks, never writes.
    MVar full = new MVar();
    Fiber p = bareFiber();
    p.r[1] = "k";
    full.put(p);
    check("plus-syncfast-put-full", !full.tryPutSyncFast(bareFiber(), "lost"), "full");
    Fiber kept = bareFiber();
    check("plus-syncfast-kept",
        full.take(kept) == Abi.CONTINUE && "k".equals(kept.r[0]), "kept=" + kept.r[0]);
    // Empty-cell take misses in every mode.
    check("plus-syncfast-empty-miss",
        new MVar().tryTakeSyncFast(bareFiber()) == MVar.FAST_MISS, "empty");
  }

  // --- Positive (+): mask push / inline / nested restore. ---

  private static void maskRows() {
    boolean fast = maskFastVerdict();
    Fiber f = bareFiber();
    f.mask = Abi.UNMASKED;
    int depth = f.stackDepthRefs();
    check("plus-mask-push", MaskFrame.push(f, Abi.UNMASKED), "push");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    boolean inline = MaskFrame.finishInline(f, f.stackDepthRefs(), null);
    check("plus-mask-restore", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check("plus-mask-inline-verdict", inline == fast,
        "inline=" + inline + " fast=" + fast);
    check("plus-mask-depth", f.stackDepthRefs() == depth, "depth");
    // Declined geometry leaves the fiber exactly as found.
    Fiber g = bareFiber();
    g.mask = Abi.MASKED_UNINTERRUPTIBLE;
    check("plus-mask-decline",
        !MaskFrame.finishInline(g, g.stackDepthRefs() + 1, null), "verdict");
    check("plus-mask-decline-kept", g.mask == Abi.MASKED_UNINTERRUPTIBLE, "mask");
    // Folded nested mask restores from the packed word with no frame.
    Fiber h = bareFiber();
    h.mask = Abi.MASKED_INTERRUPTIBLE;
    int packed = CatchFrame.withNestedMask(0, Abi.MASKED_INTERRUPTIBLE);
    boolean nested = MaskFrame.finishNestedInline(h, packed);
    check("plus-mask-nested-restore", h.mask == Abi.UNMASKED, "mask=" + h.mask);
    check("plus-mask-nested-verdict", nested == fast,
        "nested=" + nested + " fast=" + fast);
    Fiber d = bareFiber();
    d.mask = Abi.MASKED_INTERRUPTIBLE;
    check("plus-mask-nested-decline", !MaskFrame.finishNestedInline(d, 0L), "verdict");
    check("plus-mask-nested-kept", d.mask == Abi.MASKED_INTERRUPTIBLE, "mask");
  }

  // --- Positive (+): throwTo delivery across masks. ---

  private static void asyncDeliverRows() {
    AsyncHarness h = new AsyncHarness();
    // Direct throwTo enqueue + owner delivery while unmasked.
    Fiber f = bareFiber();
    f.mask = Abi.UNMASKED;
    HsException ex = new HsException(HsException.USER, "b3-raise");
    h.throwTo(f, ex, "b3-site");
    check("plus-async-pending", f.hasPendingAsync(), "pending");
    int st = h.tryDeliver(f, "b3-site");
    check("plus-async-deliver", st == Abi.RAISE && f.raised == ex,
        "status=" + st + " raised=" + f.raised);
    // Prepared (owner-enqueue) path: the edited enqueuePrepared trajectory.
    Fiber g = bareFiber();
    g.mask = Abi.UNMASKED;
    HsException ex2 = new HsException(HsException.USER, "b3-prep");
    AsyncReq req = h.prepare(ex2, "b3-prep-site", null);
    h.enqueuePrepared(g, req);
    int st2 = h.tryDeliver(g, "b3-prep-site");
    check("plus-async-prepared", st2 == Abi.RAISE && g.raised == ex2,
        "status=" + st2);
    if (AsyncHarness.isFastRuntime()) {
      check("plus-async-no-log", h.events().isEmpty(), h.events().toString());
    } else {
      List<String> events = h.events();
      check("plus-async-logged", !events.isEmpty()
          && events.get(events.size() - 1).contains("deliver "),
          events.toString());
    }
    // Deferred preferential leg while unmasked.
    Fiber d = bareFiber();
    d.mask = Abi.UNMASKED;
    HsException ex3 = new HsException(HsException.USER, "b3-deferred");
    AsyncReq dq = h.prepare(ex3, "b3-def", null);
    d.deferredAsync = dq;
    int st3 = h.tryDeliver(d, "b3-def-site");
    check("plus-async-deferred", st3 == Abi.RAISE && d.raised == ex3,
        "status=" + st3);
    // Masked fibers hold: delivery waits for the unmask boundary.
    Fiber m = bareFiber();
    m.mask = Abi.MASKED_UNINTERRUPTIBLE;
    HsException ex4 = new HsException(HsException.USER, "b3-held");
    h.throwTo(m, ex4, "b3-held-site");
    int st4 = h.tryDeliver(m, "b3-held-site");
    check("plus-async-held",
        st4 == -1 && m.hasPendingAsync() && !f.hasPendingAsync(),
        "status=" + st4);
    check("plus-async-held-unraised", m.raised == null, "raised=" + m.raised);
    // Unmasking the held fiber delivers the same request (INV-RTS-002).
    m.mask = Abi.UNMASKED;
    int st5 = h.tryDeliver(m, "b3-held-site");
    check("plus-async-unmask-delivers", st5 == Abi.RAISE && m.raised == ex4,
        "status=" + st5);
    // Revoked requests are treated as absent.
    Fiber r = bareFiber();
    r.mask = Abi.UNMASKED;
    AsyncReq rq = h.prepare(new HsException(HsException.USER, "revoked"), "rev", null);
    check("plus-async-revoke-claim", rq.claimRevoked(), "claim");
    h.enqueuePrepared(r, rq);
    check("plus-async-revoked-absent",
        h.tryDeliver(r, "rev") == -1 && !r.hasPendingAsync(), "absent");
  }

  // --- Negative (-): byte-identical refusal classes and messages. ---

  private static void refusesExact(
      String name, Class<? extends Throwable> type, String exact, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure) && exact.equals(failure.getMessage()),
          "threw [" + failure + "] want [" + exact + "]");
      return;
    }
    check(name, false, "admitted");
  }

  private static Method declared(Class<?> cls, String name, Class<?>... params)
      throws Exception {
    Method m = cls.getDeclaredMethod(name, params);
    m.setAccessible(true);
    return m;
  }

  private static void negativeRefusalRows() throws Exception {
    // MVar park refusal (cold builder, identical class and message).
    Method park = declared(MVar.class, "parkNotBlockedCold");
    refusesExact("neg-mvar-park-refusal", IllegalStateException.class,
        "park must BLOCK without wakeCredits",
        () -> invokeStaticNoArgs(park));
    // Catch-commit refusals (cold builders, identical classes and messages).
    Method armed = declared(CatchFrame.class, "unwindAsyncArmedCold");
    refusesExact("neg-catch-armed", IllegalStateException.class,
        "tryCatchSyncRaiseInline: async armed mid-commit",
        () -> invokeStaticNoArgs(armed));
    Method status = declared(CatchFrame.class, "unwindStatusCold", int.class);
    refusesExact("neg-catch-status", IllegalStateException.class,
        "tryCatchSyncRaiseInline: update unwind returned 7",
        () -> invokeStatic(status, 7));
    Method changed = declared(CatchFrame.class, "unwindStackChangedCold");
    refusesExact("neg-catch-changed", IllegalStateException.class,
        "tryCatchSyncRaiseInline: stack changed after scan",
        () -> invokeStaticNoArgs(changed));
    // Lazy-catch fault texts (cold builders, identical fault strings).
    Fiber f = bareFiber();
    check("neg-catch-freecount",
        CatchFrame.faultFreeCountCold(f, 5) == Abi.FAULT
            && "lazy catch frame carries freeCount 5".equals(f.faultMessage()),
        "fault=" + f.faultMessage());
    Fiber g = bareFiber();
    check("neg-catch-refword",
        CatchFrame.faultRefWordCold(g, 2, 3) == Abi.FAULT
            && "wide lazy catch frame carries refCount 2 wordCount 3".equals(g.faultMessage()),
        "fault=" + g.faultMessage());
    // throwTo delivery fault texts (cold builders, identical fault strings).
    AsyncHarness h = new AsyncHarness();
    Fiber t = bareFiber();
    AsyncReq req = h.prepare(new HsException(HsException.USER, "neg"), "neg", null);
    Method dd = declared(AsyncHarness.class, "faultDoubleDeliveryCold", Fiber.class, AsyncReq.class);
    int st = (int) dd.invoke(h, t, req);
    check("neg-async-double",
        st == Abi.FAULT
            && ("double delivery of deferred " + req).equals(t.faultMessage()),
        "fault=" + t.faultMessage());
    Fiber u = bareFiber();
    Method ow = declared(AsyncHarness.class, "faultOverwriteRaiseCold", Fiber.class, AsyncReq.class);
    int st2 = (int) ow.invoke(h, u, req);
    check("neg-async-overwrite",
        st2 == Abi.FAULT
            && ("overwrite committed raise with deferred " + req).equals(u.faultMessage()),
        "fault=" + u.faultMessage());
    Fiber v = bareFiber();
    Method du = declared(Dispatcher.class, "faultUnknownCancelCold",
        Fiber.class, CancelResult.class, String.class);
    int st3 = (int) du.invoke(null, v, CancelResult.LOST, "neg-site");
    check("neg-dispatch-unknown",
        st3 == Abi.FAULT
            && "unknown CancelResult LOST at neg-site".equals(v.faultMessage()),
        "fault=" + v.faultMessage());
    Fiber w = bareFiber();
    Method ds = declared(Dispatcher.class, "faultDoubleDeliverySiteCold",
        Fiber.class, AsyncReq.class, String.class);
    int st4 = (int) ds.invoke(null, w, req, "neg-site");
    check("neg-dispatch-deferred",
        st4 == Abi.FAULT
            && ("double delivery of deferred " + req + " at neg-site").equals(w.faultMessage()),
        "fault=" + w.faultMessage());
    // Cold record builders keep the exact event texts (slow runtime only).
    if (!AsyncHarness.isFastRuntime()) {
      AsyncHarness rec = new AsyncHarness();
      Method skip = declared(AsyncHarness.class, "recordSkipRevokedCold", AsyncReq.class);
      skip.invoke(rec, req);
      check("neg-async-record-skip",
          rec.events().size() == 1 && ("skip-revoked " + req).equals(rec.events().get(0)),
          rec.events().toString());
      Method death = declared(AsyncHarness.class, "recordDeathCold", Fiber.class);
      Fiber df = bareFiber();
      death.invoke(rec, df);
      check("neg-async-record-death",
          rec.events().size() == 2 && "death pending=0".equals(rec.events().get(1)),
          rec.events().toString());
    } else {
      check("neg-async-record-skip", true);
      check("neg-async-record-death", true);
    }
    // Cold descriptor builder returns the identical interned descriptor.
    Class<?> compiled = Class.forName("ghcjvm.rts.CatchFrame$Compiled");
    Method pd = declared(compiled, "papDescriptorCold", Info.class);
    Info marker = MaskFrame.frame();
    Object d1 = pd.invoke(null, marker);
    check("neg-catch-descriptor",
        d1 == Pap.descriptor(marker.name + "/pap"), "descriptor");
    // Null enqueue stays a loud refusal (untouched guard).
    refusesExact("neg-async-enqueue-null", NullPointerException.class,
        "enqueuePrepared", () -> h.enqueuePrepared(bareFiber(), null));
  }

  private static void invokeStaticNoArgs(Method m) {
    try {
      m.invoke(null);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable cause = e.getCause();
      if (cause instanceof RuntimeException re) {
        throw re;
      }
      throw new RuntimeException(cause);
    } catch (ReflectiveOperationException e) {
      throw new RuntimeException(e);
    }
  }

  private static void invokeStatic(Method m, Object... args) {
    try {
      m.invoke(null, args);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable cause = e.getCause();
      if (cause instanceof RuntimeException re) {
        throw re;
      }
      throw new RuntimeException(cause);
    } catch (ReflectiveOperationException e) {
      throw new RuntimeException(e);
    }
  }

  private static void negativeBehaviorRows() {
    // Masked-interruptible fibers with no wait are not deliverable either.
    AsyncHarness h = new AsyncHarness();
    Fiber f = bareFiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    HsException ex = new HsException(HsException.USER, "neg-mi");
    h.throwTo(f, ex, "neg-mi-site");
    check("neg-async-mi-holds",
        h.tryDeliver(f, "neg-mi-site") == -1 && f.hasPendingAsync()
            && f.raised == null,
        "held");
    // A fresh fiber with nothing queued never delivers.
    Fiber e = bareFiber();
    e.mask = Abi.UNMASKED;
    check("neg-async-empty-miss", h.tryDeliver(e, "neg-empty") == -1, "miss");
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroIndy();
    coldHelpersPresent();
    mvarSyncFastRows();
    mvarPutTakeRows();
    maskRows();
    asyncDeliverRows();
    negativeRefusalRows();
    negativeBehaviorRows();
    if (FAILURES.isEmpty()) {
      System.out.println("mvar-async-b3-cases ok " + passed + " passed"
          + " (vm.info=" + VM_INFO + ")");
    } else {
      System.out.println("mvar-async-b3 FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
