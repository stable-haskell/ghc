// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 30C: zero-lock synchronous {@code catch#} unwind and fast-loop
 * continuity ({@link Code}, {@link CatchFrame}, {@link Dispatcher}).
 *
 * <p>Covers the Wave 30C slice: the cached {@link Code#defaultUnwind} field
 * agrees with {@link Dispatcher#usesDefaultUnwind} for default-unwind codes
 * and for the custom-unwind frames; a deep 64-frame nested compiled-catch
 * plus mask chain unwinds through the inline paths in exact LIFO order with
 * the mask, poll word, and one-shot skip restored; a queued unmasked async
 * request present at handler install still lets the first handler block run
 * before the async delivers on the next boundary (the bare-{@code SKIP}
 * fast clear never fires while {@code QUEUED} is also set); and the
 * compiled {@code resolveRtsExceptionCaf} fast path still rejects
 * non-{@code C0} payloads while resolving linked placeholders, with
 * stack-overflow fault clearing intact.
 *
 * <p>Pure in-process RTS check, mode-agnostic: passes in default mode and
 * with {@code -Dghcjvm.fastRuntime=true -Dghcjvm.allowUserFfi=true}.
 */
public final class Wave30CRtsUnwindFastPathCheck {
  private Wave30CRtsUnwindFastPathCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave30CRtsUnwindFastPathCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Exception {
    checkDefaultUnwindMatches();
    checkDeepCatchChain();
    checkSkipQueuedPreservation();
    checkResolveAndFaultClearing();
    System.out.println("wave30c-rts-unwind-fastpath " + checks);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // ---------------------------------------------------------- 1. defaultUnwind

  private static Code plainCode() {
    return new Code() {
      private final Info self = Info.block(this, 0, Abi.FUNCTION, "w30c-plain", 0, 0, 0, 0);

      @Override
      public int run(int label, Fiber f) {
        return Abi.RETURN;
      }

      @Override
      public Info info(int label) {
        return self;
      }
    };
  }

  private static void checkDefaultUnwindMatches() {
    Code plainA = plainCode();
    Code plainB = plainCode();
    check("plain-a cached true", plainA.defaultUnwind);
    check("plain-a matches probe", Dispatcher.usesDefaultUnwind(plainA.getClass()));
    check("plain-b cached true", plainB.defaultUnwind);
    check("plain-b matches probe", Dispatcher.usesDefaultUnwind(plainB.getClass()));

    check("catch-direct cached false", !CatchFrame.frame().code.defaultUnwind);
    check(
        "catch-direct matches probe",
        !Dispatcher.usesDefaultUnwind(CatchFrame.frame().code.getClass()));
    check("catch-compiled cached false", !CatchFrame.compiledFrame().code.defaultUnwind);
    check(
        "catch-compiled matches probe",
        !Dispatcher.usesDefaultUnwind(CatchFrame.compiledFrame().code.getClass()));
    check("mask cached false", !MaskFrame.frame().code.defaultUnwind);
    check(
        "mask matches probe",
        !Dispatcher.usesDefaultUnwind(MaskFrame.frame().code.getClass()));
    check("update cached false", !ThunkUpdate.frame().code.defaultUnwind);
    check(
        "update matches probe",
        !Dispatcher.usesDefaultUnwind(ThunkUpdate.frame().code.getClass()));
    check("stop cached false", !Stop.frame(0, 0).code.defaultUnwind);
    check(
        "stop matches probe",
        !Dispatcher.usesDefaultUnwind(Stop.frame(0, 0).code.getClass()));
  }

  // ---------------------------------------------------------- 2. deep 64-frame chain

  /** Raise-only pop: proves the fused pop frames unwind without ever running. */
  private static final class ChainPop extends Code {
    static final ChainPop CODE = new ChainPop();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<w30c-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w30c pop ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private static final class ChainTrampoline extends Code {
    final int index;
    final Object closure;
    final Info entry;

    static int[] order;
    static int cursor;
    static Object payload;
    static boolean mismatch;

    ChainTrampoline(int index, Object closure) {
      this.index = index;
      this.closure = closure;
      this.entry = Info.block(this, 0, Abi.FUNCTION, "<w30c-tramp>", 0, 2, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (f.r[1] != closure) {
        mismatch = true;
      }
      order[cursor++] = index;
      if (index > 0) {
        return f.raiseUser(payload);
      }
      f.r[0] = "w30c-done";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class ChainRaise extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<w30c-raise>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.raiseUser(ChainTrampoline.payload);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void checkDeepCatchChain() {
    final int n = 64;
    ChainTrampoline.order = new int[n];
    ChainTrampoline.cursor = 0;
    ChainTrampoline.mismatch = false;
    ChainTrampoline.payload = new Object();

    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    for (int i = 0; i < n; i++) {
      Object closure = new Object();
      ChainTrampoline tramp = new ChainTrampoline(i, closure);
      check(
          "deep push catch " + i,
          CatchFrame.pushCompiledWithPop(
              f, tramp.entry, closure, Abi.UNMASKED, ChainPop.FRAME));
      check("deep push mask " + i, MaskFrame.push(f, Abi.UNMASKED));
    }
    f.mask = Abi.UNMASKED;
    f.next = new ChainRaise().entry;

    int status = Dispatcher.run(f);
    check("deep chain DONE", status == Abi.DONE);
    check("deep chain count", ChainTrampoline.cursor == n);
    check("deep chain no closure mismatch", !ChainTrampoline.mismatch);
    for (int k = 0; k < n; k++) {
      check("deep chain LIFO " + k, ChainTrampoline.order[k] == n - 1 - k);
    }
    check("deep chain mask restored", f.mask == Abi.UNMASKED);
    check("deep chain pollFlags clear", f.pollFlags == 0);
    check("deep chain skip consumed", !f.skipAsyncPoll);
    check("deep chain no fault", f.faultMessage() == null);
    check("deep chain result", "w30c-done".equals(f.r[0]));
  }

  // ---------------------------------------------------------- 3. SKIP|QUEUED preservation

  private static final List<String> raceOrder = new ArrayList<>();
  private static Object raceSyncSeen;
  private static Object raceAsyncSeen;

  private static final class RaceMain extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<w30c-race-main>", 0, 0, 0, 0);
    final Object syncPayload;
    final Object asyncPayload;

    RaceMain(Object syncPayload, Object asyncPayload) {
      this.syncPayload = syncPayload;
      this.asyncPayload = asyncPayload;
    }

    @Override
    public int run(int label, Fiber f) {
      f.enqueueAsync(
          new AsyncReq(0L, new HsException(HsException.USER, asyncPayload), "w30c-async"));
      return f.raiseUser(syncPayload);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class RaceH1 extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<w30c-race-h1>", 0, 1, 0, 0);
    final Info h2;

    RaceH1(Info h2) {
      this.h2 = h2;
    }

    @Override
    public int run(int label, Fiber f) {
      raceOrder.add("h1");
      raceSyncSeen = f.r[0];
      // Unmask so the queued async is deliverable on the next boundary.
      f.mask = Abi.UNMASKED;
      f.next = h2;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class RaceH2 extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<w30c-race-h2>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      raceOrder.add("h2");
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static final class RaceOuter extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<w30c-race-outer>", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      raceOrder.add("ha");
      raceAsyncSeen = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void checkSkipQueuedPreservation() {
    raceOrder.clear();
    raceSyncSeen = null;
    raceAsyncSeen = null;
    Object syncPayload = new Object();
    Object asyncPayload = new Object();

    RaceH2 h2 = new RaceH2();
    RaceH1 h1 = new RaceH1(h2.entry);
    RaceOuter outer = new RaceOuter();

    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    check("race push outer", CatchFrame.push(f, outer.entry, Abi.UNMASKED));
    check("race push inner", CatchFrame.push(f, h1.entry, Abi.UNMASKED));
    f.mask = Abi.UNMASKED;
    f.next = new RaceMain(syncPayload, asyncPayload).entry;

    int status = Dispatcher.run(f);
    check("race DONE", status == Abi.DONE);
    check("race two handler runs", raceOrder.size() == 2);
    check("race h1 first", raceOrder.get(0).equals("h1"));
    check("race outer handles async", raceOrder.get(1).equals("ha"));
    check("race sync payload", raceSyncSeen == syncPayload);
    check("race async payload", raceAsyncSeen == asyncPayload);
    check("race mask restored", f.mask == Abi.UNMASKED);
    check("race pollFlags clear", f.pollFlags == 0);
    check("race skip consumed", !f.skipAsyncPoll);
    check("race no fault", f.faultMessage() == null);
  }

  // ---------------------------------------------------------- 4. resolve + fault clearing

  private static final class NopHandler extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<w30c-nop>", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void checkResolveAndFaultClearing() throws Exception {
    Class<?> compiled = Class.forName("ghcjvm.rts.CatchFrame$Compiled");
    Method resolve = compiled.getDeclaredMethod("resolveRtsExceptionCaf", Object.class);
    resolve.setAccessible(true);

    Info r2Info = Info.constructor("w30c-r2", 1, new byte[0]);
    Object r2 = new Con.R2(r2Info, new Object(), new Object());
    check("resolve fast-rejects R2", resolve.invoke(null, r2) == null);
    check("resolve fast-rejects null", resolve.invoke(null, (Object) null) == null);
    check("resolve fast-rejects String", resolve.invoke(null, "w30c-user") == null);

    Object divZero = RtsExceptions.divZero();
    Object expected =
        CafRegistry.lookup(
            "GHC.Internal.Exception.Type.{\"entity\":\"binding\","
                + "\"module\":\"GHC.Internal.Exception.Type\","
                + "\"name\":\"divZeroException\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}");
    check("resolve divZero linked-or-null", resolve.invoke(null, divZero) == expected);

    // Direct unwind clears a stack-overflow fault but preserves other faults.
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    f.mask = Abi.UNMASKED;
    f.fault("stack limit exceeded: w30c");
    check("direct push", CatchFrame.push(f, new NopHandler().entry, Abi.UNMASKED));
    f.raised = new HsException(HsException.USER, new Object());
    check("direct unwind CONTINUE", CatchFrame.frame().code.unwind(f) == Abi.CONTINUE);
    check("direct unwind clears stack fault", f.faultMessage() == null);

    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 0));
    g.mask = Abi.UNMASKED;
    g.fault("w30c-boom");
    check("direct push other", CatchFrame.push(g, new NopHandler().entry, Abi.UNMASKED));
    g.raised = new HsException(HsException.USER, new Object());
    check("direct unwind CONTINUE other", CatchFrame.frame().code.unwind(g) == Abi.CONTINUE);
    check("direct unwind preserves other fault", "w30c-boom".equals(g.faultMessage()));

    // Compiled unwind under allowUserFfi: STACK_OVERFLOW clears the fault
    // via clearFault and still delivers the placeholder (or linked CAF).
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Object closure = new Object();
      NopHandler tramp = new NopHandler();
      Fiber h = fiber();
      h.pushInfo(Stop.frame(0, 0));
      h.mask = Abi.UNMASKED;
      h.fault("w30c-pending");
      check(
          "compiled push",
          CatchFrame.pushCompiled(h, tramp.entry, closure, Abi.UNMASKED));
      h.raised = new HsException(HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow());
      check(
          "compiled unwind CONTINUE",
          CatchFrame.compiledFrame().code.unwind(h) == Abi.CONTINUE);
      check("compiled unwind clears fault", h.faultMessage() == null);
      check("compiled unwind delivers closure", h.r[1] == closure);
      check("compiled unwind delivers payload", h.r[0] != null);

      // The R2 fast-reject through the real unwind path: the user payload
      // passes through untouched.
      NopHandler tramp2 = new NopHandler();
      Fiber k = fiber();
      k.pushInfo(Stop.frame(0, 0));
      k.mask = Abi.UNMASKED;
      Object closure2 = new Object();
      check(
          "compiled push R2",
          CatchFrame.pushCompiled(k, tramp2.entry, closure2, Abi.UNMASKED));
      k.raised = new HsException(HsException.USER, r2);
      check("compiled unwind R2 CONTINUE", CatchFrame.compiledFrame().code.unwind(k)
          == Abi.CONTINUE);
      check("compiled unwind R2 passthrough", k.r[0] == r2);
      check("compiled unwind R2 closure", k.r[1] == closure2);
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }
}
