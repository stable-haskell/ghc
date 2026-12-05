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
 * B3 {@code perf:suite37-warm-temurin} slice check: hot exception / mask /
 * async-unwind entries fit the C2 inline budget with zero allocations.
 *
 * <p>The {@code exception-catch-unwind:async} (9.56x) and {@code :sync}
 * (7.47x) outliers funnel through {@code catch#} install/unwind, {@code
 * maskAsyncExceptions#} / {@code unmaskAsyncExceptions#}, {@code raise#} /
 * {@code raiseIO#}, and the async unwind walk. This slice keeps every one
 * of those hot entries under C2 {@code FreqInlineSize} (325 B) with zero
 * {@code invokedynamic} string concats by outlining three cold tails
 * (See Note [B3 Exception Async Inline Budget] in {@link CatchFrame}):
 * the shared direct-transfer guard prefix ({@code
 * directTransferGuardsOk}), the wide scalar-coverage gate ({@code
 * isScalarCoveredWide}), and the wide-Pap {@code ofN} fallback tail
 * ({@code materializeLazyWidePapWideCold}, which takes the single
 * over-budget entry from 431 B to budget); plus the uncaught-path message
 * builder ({@code messageForTagCold} in {@link HaskellRuntimeException},
 * zero-indy constructors). Every outline is pure code motion: same
 * verdicts, same mutation order, same fault classes and messages, same
 * delivery order and mask restoration (INV-RTS-002, INV-RTS-004 JMM
 * ordering, INV-STACK-001..005). Zero new flags, zero workload identity
 * (INV-QUAL-006).
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (hot entries
 *   fit {@code FreqInlineSize} with zero concats, cold helpers present,
 *   and the pre-slice 431 B shape pinned absent);</li>
 *   <li>positive (+): {@code raise#} parity (status, carrier, payload,
 *   wrapper reuse), catch push/pop round-trips, handler-argument
 *   projection, mask push/inline/nested restore, throwTo delivery
 *   (direct, prepared, deferred preferential, masked hold, unmask
 *   delivers, LIFO drain), sync and async unwind installs, singleton and
 *   enum parity, independent-thread throwTo, and a timing microbench;</li>
 *   <li>negative (-): every outlined refusal and validator fails closed
 *   with the exact pre-B3 class and message, plus mode-independent
 *   decline/hold behavior and slice hygiene.</li>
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
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsExceptionAsyncB3Check}.
 */
public final class PerfRtsExceptionAsyncB3Check {
  private PerfRtsExceptionAsyncB3Check() {}

  /** Minimal return-point Info for the fused compiled-catch push legs. */
  private static final class Pop extends Code {
    final Info self;

    Pop(String name) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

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
        CodeModel code = mm.code().orElse(null);
        if (code == null) {
          continue;
        }
        final int[] shape = {0, 0};
        if (code instanceof CodeAttribute attr) {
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
    Map<String, int[]> harness = codeShapes(AsyncHarness.class);
    Map<String, int[]> resume = codeShapes(AsyncResume.class);
    Map<String, int[]> unwind = codeShapes(AsyncUnwind.class);
    Map<String, int[]> catches = codeShapes(CatchFrame.class);
    Class<?> compiled = Class.forName("ghcjvm.rts.CatchFrame$Compiled");
    Map<String, int[]> wide = codeShapes(compiled);
    Map<String, int[]> mask = codeShapes(MaskFrame.class);
    Map<String, int[]> raise = codeShapes(RaiseOps.class);
    Map<String, int[]> carrier = codeShapes(HsException.class);
    Map<String, int[]> hre = codeShapes(HaskellRuntimeException.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(harness, "tryDeliver", "async-deliver", 325);
    budget(harness, "tryDeliverLocked", "async-locked", 325);
    budget(harness, "enqueuePrepared", "async-enqueue", 325);
    budget(harness, "noteDeath", "async-death", 325);
    budget(harness, "deliverable", "async-deliverable", 325);
    budget(harness, "maskAllows", "async-mask", 325);
    budget(resume, "run", "resume-run", 325);
    budget(unwind, "run", "unwind-run", 325);
    budget(unwind, "unwindWithoutCapture", "unwind-nocap", 325);
    budget(unwind, "needsApStackCapture", "unwind-probe", 325);
    budget(catches, "tryUnwindSyncRaiseInline", "catch-inline", 325);
    budget(catches, "popCompiledInline", "catch-pop", 325);
    budget(catches, "popCompiledLazy2Inline", "catch-pop-narrow", 325);
    budget(catches, "popCompiledLazyWideInline", "catch-pop-wide", 325);
    budget(catches, "scanAboveRun", "catch-scan", 325);
    budget(catches, "checkCatchGeometry", "catch-geom", 325);
    budget(catches, "tryDirectLazyTransferNarrow", "catch-direct-narrow", 325);
    budget(catches, "tryDirectLazyTransferWide", "catch-direct-wide", 325);
    budget(catches, "installLazyNarrow", "catch-narrow", 325);
    budget(catches, "tryInstallLazyWide", "catch-wide", 325);
    budget(catches, "handlerArgument", "catch-arg", 325);
    budget(catches, "finishRaiseInline", "catch-finish", 325);
    budget(catches, "directHandlerTransfer", "catch-transfer", 325);
    budget(catches, "directTransferGuardsOk", "catch-guards", 325);
    budget(catches, "isScalarCoveredWide", "catch-covered", 325);
    budget(wide, "unwind", "compiled-unwind", 325);
    budget(wide, "unwindCompiledStandard", "compiled-standard", 325);
    budget(wide, "unwindLazy", "compiled-lazy", 325);
    budget(wide, "unwindLazyWide", "compiled-lazy-wide", 325);
    budget(wide, "materializeLazyWidePap", "compiled-mat", 325);
    budget(wide, "materializeLazyWidePapWideCold", "compiled-mat-cold", 1024);
    budget(mask, "push", "mask-push", 325);
    budget(mask, "finishInline", "mask-finish", 325);
    budget(mask, "finishNestedInline", "mask-nested", 325);
    budget(mask, "hasPendingDelivery", "mask-poll", 325);
    budget(mask, "isFastRuntime", "mask-gate", 325);
    budget(raise, "raise", "raise-raise", 325);
    budget(carrier, "<init>", "carrier-init", 325);
    budget(carrier, "stampRaiseSite", "carrier-stamp", 325);
    budget(hre, "<init>", "hre-init", 325);
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, int[]> harness = codeShapes(AsyncHarness.class);
    Map<String, int[]> resume = codeShapes(AsyncResume.class);
    Map<String, int[]> unwind = codeShapes(AsyncUnwind.class);
    Map<String, int[]> catches = codeShapes(CatchFrame.class);
    Class<?> compiled = Class.forName("ghcjvm.rts.CatchFrame$Compiled");
    Map<String, int[]> wide = codeShapes(compiled);
    Map<String, int[]> mask = codeShapes(MaskFrame.class);
    Map<String, int[]> raise = codeShapes(RaiseOps.class);
    Map<String, int[]> carrier = codeShapes(HsException.class);
    Map<String, int[]> hre = codeShapes(HaskellRuntimeException.class);
    Map<String, Map<String, int[]>> owners = Map.of(
        "AsyncHarness", harness, "AsyncResume", resume, "AsyncUnwind", unwind,
        "CatchFrame", catches, "Compiled", wide, "MaskFrame", mask,
        "RaiseOps", raise, "HsException", carrier, "HaskellRuntimeException", hre);
    String[] hot = {"tryDeliver", "tryDeliverLocked", "enqueuePrepared", "prepare",
        "noteDeath", "deliverable", "maskAllows", "currentWaitInterruptible",
        "run", "unwindWithoutCapture", "needsApStackCapture",
        "tryUnwindSyncRaiseInline", "popCompiledInline",
        "popCompiledLazy2Inline", "popCompiledLazyWideInline", "scanAboveRun",
        "checkCatchGeometry", "tryDirectLazyTransferNarrow", "tryDirectLazyTransferWide",
        "installLazyNarrow", "tryInstallLazyWide", "handlerArgument",
        "finishRaiseInline", "directHandlerTransfer", "directTransferGuardsOk",
        "isScalarCoveredWide", "unwind", "unwindCompiledStandard", "unwindLazy",
        "unwindLazyWide", "materializeLazyWidePap",
        "push", "finishInline", "finishNestedInline", "hasPendingDelivery",
        "isFastRuntime", "raise", "<init>", "stampRaiseSite",
        "fromOrdinal", "spaceLeak"};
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
    String[] helpers = {"CatchFrame#directTransferGuardsOk",
        "CatchFrame#isScalarCoveredWide",
        "CatchFrame$Compiled#materializeLazyWidePapWideCold",
        "CatchFrame$Compiled#papDescriptorCold",
        "CatchFrame#unwindRetryCold",
        "CatchFrame$Compiled#unwindLazyPopNarrow",
        "CatchFrame$Compiled#unwindLazyPopWide",
        "CatchFrame#faultFreeCountCold", "CatchFrame#faultRefWordCold",
        "CatchFrame#unwindStatusCold", "CatchFrame#unwindStackChangedCold",
        "CatchFrame#unwindAsyncArmedCold", "CatchFrame#installLegacyCold",
        "CatchFrame$Compiled#unwindLazyRetryCold",
        "CatchFrame$Compiled#unwindLazyWideRetryCold",
        "HaskellRuntimeException#messageForTagCold",
        "AsyncHarness#recordSkipRevokedCold", "AsyncHarness#recordEnqueueCold",
        "AsyncHarness#faultDoubleDeliveryCold", "AsyncHarness#faultOverwriteRaiseCold",
        "AsyncHarness#recordDeliverDeferredCold", "AsyncHarness#recordDeliverOutcomeCold",
        "AsyncHarness#recordDeathCold",
        "MaskFrame#isFastRuntimeLiveCold", "MaskFrame#hasPendingDelivery"};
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

  // --- Positive (+): raise# / raiseIO# parity (zero per-reraise allocation). ---

  private static void raiseRows() {
    Fiber f = bareFiber();
    Object payload = new Object();
    check("plus-raise-status", RaiseOps.raise(f, payload) == Abi.RAISE, "status");
    check("plus-raise-carrier", f.raised != null
        && HsException.USER.equals(f.raised.tag()), "tag");
    check("plus-raise-payload", f.raised != null && f.raised.payload() == payload, "identity");
    // Re-raising the identical payload reuses the fiber-private wrapper.
    HsException first = f.raised;
    check("plus-raise-reraise", RaiseOps.raise(f, payload) == Abi.RAISE, "status");
    check("plus-raise-reuse", f.raised == first, "wrapper identity");
    // A new payload rotates the wrapper; the latest raise wins.
    Object other = new Object();
    RaiseOps.raise(f, other);
    check("plus-raise-rotate", f.raised != first && f.raised.payload() == other, "rotation");
    // Null payload stays null under the USER tag.
    Fiber n = bareFiber();
    check("plus-raise-null", RaiseOps.raise(n, null) == Abi.RAISE
        && n.raised != null && n.raised.payload() == null
        && HsException.USER.equals(n.raised.tag()), "null");
    // The payload is never forced or observed.
    Fiber g = bareFiber();
    int maskBefore = g.mask;
    RaiseOps.raise(g, payload);
    check("plus-raise-mask-kept", g.mask == maskBefore, "mask=" + g.mask);
  }

  // --- Positive (+): catch push/pop round-trips. ---

  private static void catchRows() {
    // Direct geometry push + manual pop restores the exact depth (a normal
    // return into the direct frame faults; only unwind consumes it).
    Fiber f = bareFiber();
    int depth = f.stackDepthRefs();
    Info handler = CatchFrame.standardTrampoline();
    check("plus-catch-push", CatchFrame.push(f, handler, Abi.UNMASKED), "push");
    check("plus-catch-top",
        f.topInfo() != null && CatchFrame.isFrame(f.topInfo()), "top");
    f.popR(); // direct Info
    Object poppedHandler = f.popR();
    f.popW(); // saved mask
    check("plus-catch-pop-handler", poppedHandler == handler, "handler");
    check("plus-catch-pop-depth", f.stackDepthRefs() == depth, "depth");
    // Compiled geometry fused push + return-point pop restores the depth.
    Fiber g = bareFiber();
    int depthG = g.stackDepthRefs();
    Pop popCatch = new Pop("<b3-pop>");
    check("plus-catch-compiled-push",
        CatchFrame.pushCompiledWithPop(
            g, handler, new Object(), Abi.UNMASKED, popCatch.self), "push");
    check("plus-catch-compiled-top",
        g.topInfo() == popCatch.self, "top=" + g.topInfo());
    CatchFrame.popFromReturnPoint(g);
    check("plus-catch-compiled-pop-depth", g.stackDepthRefs() == depthG, "depth");
    // Fail-closed installs mutate nothing.
    Fiber h = bareFiber();
    int depthH = h.stackDepthRefs();
    check("plus-catch-null-decline", !CatchFrame.pushCompiled(h, null, new Object(), 0), "null");
    check("plus-catch-null-kept", h.stackDepthRefs() == depthH, "depth");
    // Handler-argument projection: USER delivers the payload, control
    // carriers never reach here.
    Object pl = new Object();
    check("plus-arg-user", CatchFrame.handlerArgument(new HsException(HsException.USER, pl)) == pl,
        "user");
    check("plus-arg-null-payload",
        CatchFrame.handlerArgument(new HsException(HsException.USER, null)) == null, "null");
    HsException so = new HsException(HsException.STACK_OVERFLOW, pl);
    check("plus-arg-overflow", CatchFrame.handlerArgument(so) == pl, "overflow");
    check("plus-arg-null-raised", CatchFrame.handlerArgument(null) == null, "null-raised");
  }

  // --- Positive (+): mask push / inline / nested restore. ---

  private static void maskRows() {
    Fiber f = bareFiber();
    f.mask = Abi.UNMASKED;
    int depth = f.stackDepthRefs();
    check("plus-mask-push", MaskFrame.push(f, Abi.UNMASKED), "push");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    MaskFrame.finishInline(f, f.stackDepthRefs(), null);
    check("plus-mask-restore", f.mask == Abi.UNMASKED, "mask=" + f.mask);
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
    MaskFrame.finishNestedInline(h, packed);
    check("plus-mask-nested-restore", h.mask == Abi.UNMASKED, "mask=" + h.mask);
    Fiber d = bareFiber();
    d.mask = Abi.MASKED_INTERRUPTIBLE;
    check("plus-mask-nested-decline", !MaskFrame.finishNestedInline(d, 0L), "verdict");
    check("plus-mask-nested-kept", d.mask == Abi.MASKED_INTERRUPTIBLE, "mask");
  }

  // --- Positive (+): throwTo delivery across masks (LIFO drain). ---

  private static void asyncDeliverRows() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = bareFiber();
    f.mask = Abi.UNMASKED;
    HsException ex = new HsException(HsException.USER, "b3-raise");
    h.throwTo(f, ex, "b3-site");
    check("plus-async-pending", f.hasPendingAsync(), "pending");
    check("plus-async-deliver",
        h.tryDeliver(f, "b3-site") == Abi.RAISE && f.raised == ex, "deliver");
    // Prepared (owner-enqueue) path: the edited enqueuePrepared trajectory.
    Fiber g = bareFiber();
    g.mask = Abi.UNMASKED;
    HsException ex2 = new HsException(HsException.USER, "b3-prep");
    AsyncReq req = h.prepare(ex2, "b3-prep-site", null);
    h.enqueuePrepared(g, req);
    check("plus-async-prepared",
        h.tryDeliver(g, "b3-prep-site") == Abi.RAISE && g.raised == ex2, "prepared");
    // Deferred preferential leg while unmasked.
    Fiber d = bareFiber();
    d.mask = Abi.UNMASKED;
    HsException ex3 = new HsException(HsException.USER, "b3-deferred");
    d.deferredAsync = h.prepare(ex3, "b3-def", null);
    check("plus-async-deferred",
        h.tryDeliver(d, "b3-def-site") == Abi.RAISE && d.raised == ex3, "deferred");
    // Masked fibers hold; unmasking delivers the same request (INV-RTS-002).
    Fiber m = bareFiber();
    m.mask = Abi.MASKED_UNINTERRUPTIBLE;
    HsException ex4 = new HsException(HsException.USER, "b3-held");
    h.throwTo(m, ex4, "b3-held-site");
    check("plus-async-held",
        h.tryDeliver(m, "b3-held-site") == -1 && m.hasPendingAsync()
            && m.raised == null,
        "held");
    m.mask = Abi.UNMASKED;
    check("plus-async-unmask-delivers",
        h.tryDeliver(m, "b3-held-site") == Abi.RAISE && m.raised == ex4, "deliver");
    // Sequential enqueues drain newest-first (native LIFO order).
    Fiber q = bareFiber();
    q.mask = Abi.UNMASKED;
    Object p1 = "p1";
    Object p2 = "p2";
    Object p3 = "p3";
    h.throwTo(q, new HsException(HsException.USER, p1), "s1");
    h.throwTo(q, new HsException(HsException.USER, p2), "s2");
    h.throwTo(q, new HsException(HsException.USER, p3), "s3");
    Object[] want = {p3, p2, p1};
    boolean lifo = true;
    for (Object w : want) {
      int st = h.tryDeliver(q, "drain");
      lifo = lifo && st == Abi.RAISE && q.raised != null && q.raised.payload() == w;
      q.raised = null;
      q.deliveringAsync = false;
    }
    check("plus-async-lifo-drain", lifo, "lifo");
    check("plus-async-drained", !q.hasPendingAsync()
        && h.tryDeliver(q, "drain") == -1, "empty");
    // Revoked requests are treated as absent.
    Fiber r = bareFiber();
    r.mask = Abi.UNMASKED;
    AsyncReq rq = h.prepare(new HsException(HsException.USER, "revoked"), "rev", null);
    check("plus-async-revoke-claim", rq.claimRevoked(), "claim");
    h.enqueuePrepared(r, rq);
    check("plus-async-revoked-absent",
        h.tryDeliver(r, "rev") == -1 && !r.hasPendingAsync(), "absent");
  }

  // --- Positive (+): sync and async unwind installs. ---

  private static void unwindRows() {
    // Sync unwind through a direct catch installs the handler (CONTINUE).
    Fiber f = bareFiber();
    f.mask = Abi.UNMASKED;
    Object payload = new Object();
    CatchFrame.push(f, CatchFrame.standardTrampoline(), Abi.UNMASKED);
    RaiseOps.raise(f, payload);
    int st = CatchFrame.frame().code.unwind(f);
    check("plus-unwind-install", st == Abi.CONTINUE, "status=" + st);
    check("plus-unwind-arg", f.r[0] == payload, "r0");
    check("plus-unwind-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check("plus-unwind-cleared", f.raised == null && !f.deliveringAsync, "delivery");
    // STM_RETRY propagates past catch# without running any handler.
    Fiber t = bareFiber();
    t.mask = Abi.UNMASKED;
    CatchFrame.push(t, CatchFrame.standardTrampoline(), Abi.UNMASKED);
    t.raised = HsException.STM_RETRY_SHARED;
    int st2 = CatchFrame.frame().code.unwind(t);
    check("plus-unwind-retry", st2 == Abi.RAISE && t.mask == Abi.UNMASKED, "propagate");
    // Async unwind through a direct catch installs the handler (CONTINUE).
    Fiber a = bareFiber();
    a.mask = Abi.UNMASKED;
    Object ap = new Object();
    CatchFrame.push(a, CatchFrame.standardTrampoline(), Abi.UNMASKED);
    HsException aex = new HsException(HsException.USER, ap);
    a.raised = aex;
    a.deliveringAsync = true;
    int st3 = AsyncUnwind.run(a);
    check("plus-async-unwind-install", st3 == Abi.CONTINUE && a.r[0] == ap,
        "status=" + st3);
    check("plus-async-unwind-mask", a.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + a.mask);
    // Async unwind with no catch reaches the bottom fail-closed (FAULT).
    Fiber b = bareFiber();
    b.raised = new HsException(HsException.USER, "bottom");
    b.deliveringAsync = true;
    int st4 = AsyncUnwind.run(b);
    check("plus-async-unwind-bottom", st4 == Abi.FAULT
        && b.faultMessage() != null && b.faultMessage().startsWith("uncaught user"),
        "fault=" + b.faultMessage());
    // Async unwind propagates STM_RETRY past catch# like the sync walk.
    Fiber c = bareFiber();
    c.mask = Abi.UNMASKED;
    CatchFrame.push(c, CatchFrame.standardTrampoline(), Abi.UNMASKED);
    c.raised = HsException.STM_RETRY_SHARED;
    c.deliveringAsync = true;
    int st5 = AsyncUnwind.run(c);
    check("plus-async-unwind-retry", st5 == Abi.RAISE && c.mask == Abi.UNMASKED, "propagate");
  }

  // --- Positive (+): carriers, singletons, enum, outbound failure. ---

  private static void carrierRows() {
    HsException e = new HsException(HsException.USER, "v");
    check("plus-carrier-tag", HsException.USER.equals(e.tag()), "tag");
    check("plus-carrier-payload", "v".equals(e.payload()), "payload");
    check("plus-retry-shared", HsException.STM_RETRY_SHARED != null
        && HsException.STM_RETRY.equals(HsException.STM_RETRY_SHARED.tag())
        && HsException.STM_RETRY_SHARED.payload() == null, "shared");
    check("plus-spaceleak",
        HsException.SPACE_LEAK.equals(HsException.spaceLeak("prod").tag())
            && "prod".equals(HsException.spaceLeak("prod").payload()), "spaceleak");
    check("plus-singletons",
        RtsExceptions.stackOverflow() != null
            && RtsExceptions.blockedIndefinitelyOnSTM() != null
            && RtsExceptions.blockedIndefinitelyOnMVar() != null
            && RtsExceptions.nonTermination() != null
            && RtsExceptions.tagToEnumOutOfRange() != null
            && RtsExceptions.underflow() != null
            && RtsExceptions.overflow() != null
            && RtsExceptions.divZero() != null
            && RtsExceptions.awaitEventBadFd() != null
            && RtsExceptions.allocationLimitExceeded() != null, "singletons");
    check("plus-singleton-identity",
        RtsExceptions.stackOverflow() == RtsExceptions.stackOverflow()
            && RtsExceptions.divZero() == RtsExceptions.divZero(), "identity");
    check("plus-interruptibility",
        Interruptibility.fromOrdinal(Interruptibility.INTERRUPTIBLE.ordinal())
            == Interruptibility.INTERRUPTIBLE
            && Interruptibility.fromOrdinal(0) == Interruptibility.UNINTERRUPTIBLE
            && Interruptibility.VALUES.length == 3, "enum");
    // Outbound trampoline failure carries the tag and payload.
    HaskellRuntimeException hre = new HaskellRuntimeException("user", "pay");
    check("plus-hre-tag", "user".equals(hre.hsTag()), "tag");
    check("plus-hre-payload", "pay".equals(hre.hsPayload()), "payload");
    check("plus-hre-message",
        "uncaught Haskell exception tag=user".equals(hre.getMessage()), hre.getMessage());
    HaskellRuntimeException hre2 = new HaskellRuntimeException("trampoline fault");
    check("plus-hre-plain",
        "HaskellRuntimeException".equals(hre2.hsTag())
            && "trampoline fault".equals(hre2.hsPayload())
            && "trampoline fault".equals(hre2.getMessage()), "plain");
  }

  // --- Positive (+): independent-thread throwTo + timing microbench. ---

  private static void concurrencyRows() throws Exception {
    final int threads = 4;
    final int perThread = 250;
    final boolean[] ok = new boolean[threads];
    Thread[] ts = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      final int id = t;
      ts[t] = new Thread(() -> {
        try {
          AsyncHarness h = new AsyncHarness();
          for (int i = 0; i < perThread; i++) {
            // Thread-local fibers only: enqueueAsync is an owner-side
            // structure, so threads never share a fiber here.
            Fiber f = bareFiber();
            f.mask = Abi.UNMASKED;
            HsException ex = new HsException(HsException.USER, "t" + id + "-" + i);
            h.throwTo(f, ex, "conc");
            if (h.tryDeliver(f, "conc") != Abi.RAISE || f.raised != ex) {
              return;
            }
          }
          ok[id] = true;
        } catch (Throwable th) {
          ok[id] = false;
        }
      });
      ts[t].start();
    }
    for (Thread th : ts) {
      th.join(120000);
    }
    boolean all = true;
    for (boolean b : ok) {
      all = all && b;
    }
    check("plus-conc-threads", all, "threads");
    // Deterministic two-fiber interleave on one thread.
    AsyncHarness h = new AsyncHarness();
    Fiber a = bareFiber();
    Fiber b = bareFiber();
    a.mask = Abi.UNMASKED;
    b.mask = Abi.UNMASKED;
    HsException ea = new HsException(HsException.USER, "A");
    HsException eb = new HsException(HsException.USER, "B");
    h.throwTo(a, ea, "A");
    h.throwTo(b, eb, "B");
    check("plus-conc-interleave",
        h.tryDeliver(b, "B") == Abi.RAISE && b.raised == eb
            && h.tryDeliver(a, "A") == Abi.RAISE && a.raised == ea,
        "interleave");
  }

  private static void microbenchRows() {
    // Hot raise/commit microbench: N raise# + handler-argument resolves.
    // Informational timing (never a threshold); the leg passes when all
    // outcomes are exact.
    final int warm = 20000;
    final int iters = 200000;
    Fiber f = bareFiber();
    Object payload = new Object();
    for (int i = 0; i < warm; i++) {
      RaiseOps.raise(f, payload);
      Object arg = CatchFrame.handlerArgument(f.raised);
      if (arg != payload) {
        check("plus-bench-warm", false, "warmup");
        return;
      }
    }
    long start = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      RaiseOps.raise(f, payload);
      Object arg = CatchFrame.handlerArgument(f.raised);
      if (arg != payload) {
        check("plus-bench-exact", false, "iter " + i);
        return;
      }
    }
    long nanos = System.nanoTime() - start;
    check("plus-bench-exact", true);
    System.out.println("info b3-bench-raise-ns-per-op=" + (nanos / iters)
        + " (vm.info=" + VM_INFO + ")");
    // Hot mask push/restore microbench: N push + inline finish.
    Fiber g = bareFiber();
    g.mask = Abi.UNMASKED;
    long startM = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      if (!MaskFrame.push(g, Abi.UNMASKED)) {
        check("plus-bench-mask", false, "push " + i);
        return;
      }
      g.mask = Abi.MASKED_INTERRUPTIBLE;
      MaskFrame.finishInline(g, g.stackDepthRefs(), null);
      if (g.mask != Abi.UNMASKED) {
        check("plus-bench-mask", false, "restore " + i);
        return;
      }
    }
    long nanosM = System.nanoTime() - startM;
    check("plus-bench-mask", true);
    System.out.println("info b3-bench-mask-ns-per-op=" + (nanosM / iters)
        + " (vm.info=" + VM_INFO + ")");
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

  private static Object invokeStatic(Method m, Object... args) throws Exception {
    try {
      return m.invoke(null, args);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable cause = e.getCause();
      if (cause instanceof RuntimeException re) {
        throw re;
      }
      throw new RuntimeException(cause);
    }
  }

  private static void negativeRefusalRows() throws Exception {
    // Outbound failure validation (fail-closed, exact classes/messages).
    refusesExact("neg-hre-null-tag", NullPointerException.class,
        "hsTag", () -> new HaskellRuntimeException(null, "p"));
    refusesExact("neg-hre-empty-tag", IllegalArgumentException.class,
        "hsTag", () -> new HaskellRuntimeException("", "p"));
    refusesExact("neg-hre-null-message", NullPointerException.class,
        "message", () -> new HaskellRuntimeException(null));
    // Carrier validation (fail-closed, exact messages).
    refusesExact("neg-carrier-null-tag", IllegalArgumentException.class,
        "exception tag", () -> new HsException(null, "p"));
    refusesExact("neg-carrier-empty-tag", IllegalArgumentException.class,
        "exception tag", () -> new HsException("", "p"));
    // Enum projection is total; wild ordinals fail closed.
    refusesExact("neg-ordinal-low", IllegalArgumentException.class,
        "wild Interruptibility ordinal -1", () -> Interruptibility.fromOrdinal(-1));
    refusesExact("neg-ordinal-high", IllegalArgumentException.class,
        "wild Interruptibility ordinal 99", () -> Interruptibility.fromOrdinal(99));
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
    // Cold descriptor builder returns the identical interned descriptor.
    Class<?> compiled = Class.forName("ghcjvm.rts.CatchFrame$Compiled");
    Method pd = declared(compiled, "papDescriptorCold", Info.class);
    Info marker = MaskFrame.frame();
    Object d1 = pd.invoke(null, marker);
    check("neg-catch-descriptor",
        d1 == Pap.descriptor(marker.name + "/pap"), "descriptor");
    // Cold uncaught-path message builder renders the identical text.
    Method msg = declared(HaskellRuntimeException.class, "messageForTagCold", String.class);
    check("neg-hre-message",
        "uncaught Haskell exception tag=boom".equals(invokeStatic(msg, "boom")), "message");
    // Null enqueue stays a loud refusal (untouched guard).
    refusesExact("neg-async-enqueue-null", NullPointerException.class,
        "enqueuePrepared", () -> h.enqueuePrepared(bareFiber(), null));
    // Outlined transfer guards decline exactly like the inline prefix.
    Method guards = declared(CatchFrame.class, "directTransferGuardsOk",
        HsException.class, String.class, Info.class);
    Info fun = MaskFrame.frame();
    check("neg-guards-null-raised",
        Boolean.FALSE.equals(guards.invoke(null, null, HsException.USER, fun)), "null");
    HsException retry = HsException.STM_RETRY_SHARED;
    check("neg-guards-retry",
        Boolean.FALSE.equals(guards.invoke(null, retry, HsException.STM_RETRY, fun)), "retry");
    HsException overflow = new HsException(HsException.STACK_OVERFLOW, "x");
    check("neg-guards-overflow",
        Boolean.FALSE.equals(
            guards.invoke(null, overflow, HsException.STACK_OVERFLOW, fun)), "overflow");
    check("neg-guards-null-entry",
        Boolean.FALSE.equals(
            guards.invoke(null, new HsException(HsException.USER, "x"), HsException.USER, null)),
        "entry");
    final Info[] entryCell = new Info[1];
    Code entryCode = new Code() {
      @Override
      public int run(int label, Fiber f) {
        return Abi.RETURN;
      }

      @Override
      public Info info(int label) {
        return entryCell[0];
      }
    };
    Info entry = Info.block(entryCode, 0, Abi.FUNCTION, "b3-entry", 0, 0, 0, 0);
    entryCell[0] = entry;
    check("neg-guards-admit",
        Boolean.TRUE.equals(guards.invoke(null,
            new HsException(HsException.USER, "x"), HsException.USER, entry)), "admit");
    // Outlined scalar-coverage gate admits exactly the covered images.
    Method covered = declared(CatchFrame.class, "isScalarCoveredWide", int.class, int.class);
    check("neg-covered-00",
        Boolean.TRUE.equals(covered.invoke(null, 0, 0)), "00");
    check("neg-covered-10",
        Boolean.TRUE.equals(covered.invoke(null, 1, 0)), "10");
    check("neg-covered-20",
        Boolean.TRUE.equals(covered.invoke(null, 2, 0)), "20");
    check("neg-covered-01",
        Boolean.TRUE.equals(covered.invoke(null, 0, 1)), "01");
    check("neg-covered-11",
        Boolean.TRUE.equals(covered.invoke(null, 1, 1)), "11");
    check("neg-covered-02",
        Boolean.TRUE.equals(covered.invoke(null, 0, 2)), "02");
    check("neg-covered-30",
        Boolean.FALSE.equals(covered.invoke(null, 3, 0)), "30");
    check("neg-covered-03",
        Boolean.FALSE.equals(covered.invoke(null, 0, 3)), "03");
    // Wide-Pap materialization: envelope violations fail closed with null;
    // admissible shapes build the exact flat constructors.
    Method mat = declared(compiled, "materializeLazyWidePap",
        Info.class, Object.class, Object.class, Object.class, Object.class,
        long.class, long.class, int.class, int.class, int.class);
    Object badCount = mat.invoke(null, entry, null, null, null, null, 0L, 0L, 5, 0, 0);
    check("neg-mat-bad-count", badCount == null, "count");
    Object badMask = mat.invoke(null, entry, null, null, null, null, 0L, 0L, 1, 0, 0x20);
    check("neg-mat-bad-mask", badMask == null, "mask");
    Object tiny0 = mat.invoke(null, entry, null, null, null, null, 0L, 0L, 0, 0, 0);
    Object tiny1 = mat.invoke(null, entry, "c0", null, null, null, 0L, 0L, 1, 0, 1);
    Object tiny2 = mat.invoke(null, entry, "c0", "c1", null, null, 0L, 0L, 2, 0, 3);
    check("plus-mat-tiny",
        tiny0 instanceof Pap.C0 && tiny1 instanceof Pap.R1 && tiny2 instanceof Pap.R2, "tiny");
    Object wide3 = mat.invoke(null, entry, "c0", "c1", "c2", null, 0L, 0L, 3, 0, 7);
    check("plus-mat-wide", wide3 != null, "wide=" + wide3);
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
    // A delivering fiber refuses new delivery at the gate.
    Fiber d = bareFiber();
    d.deliveringAsync = true;
    check("neg-async-armed", h.tryDeliver(d, "armed") == Abi.RAISE, "gate");
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroIndy();
    coldHelpersPresent();
    raiseRows();
    catchRows();
    maskRows();
    asyncDeliverRows();
    unwindRows();
    carrierRows();
    concurrencyRows();
    microbenchRows();
    negativeRefusalRows();
    negativeBehaviorRows();
    if (FAILURES.isEmpty()) {
      System.out.println("exception-async-b3-cases ok " + passed + " passed"
          + " (vm.info=" + VM_INFO + ")");
    } else {
      System.out.println("exception-async-b3 FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
