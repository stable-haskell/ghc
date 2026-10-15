// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Compiled catch frame balances: normal completion discards the whole 1W2REF
 * shape, USER raises deliver the payload in {@code r[0]} plus the handler
 * closure in {@code r[1]} to a 0W2R trampoline, committed async delivery
 * takes the same path through {@link AsyncUnwind}, and {@code STM_RETRY}
 * drops both refs and restores the mask with no handler. Repeated
 * normal-plus-throwing resumes alternate across all three masks.
 */
public final class CatchCompiledUnwindCheck {
  private CatchCompiledUnwindCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private record Box(long value) {}

  private static Fiber fiber(int limit) {
    return new Fiber(10_000, limit, true);
  }

  private static int mapped(int mask) {
    return mask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : mask;
  }

  /** Returns {@code result} in {@code r[0]} with no stack effect. */
  private static final class ValueBlock extends Code {
    final Object result;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "ccu-value", 0, 0, 0, 0);

    ValueBlock(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Raises {@code ex} with no stack effect. */
  private static final class RaiseBlock extends Code {
    final HsException ex;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "ccu-raise", 0, 0, 0, 0);

    RaiseBlock(HsException ex) {
      this.ex = ex;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Success-path pop for the compiled layout: discards pop info, compiled
   * info, trampoline, closure, then the saved word (the integrator
   * {@code catchPopFrame(List)} pop order), and returns.
   */
  private static final class PopCompiled extends Code {
    static final PopCompiled CODE = new PopCompiled();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // pop-catch Info
      f.popR(); // compiledCatchInfo
      f.popR(); // trampoline
      f.popR(); // handlerClosure
      f.popW(); // savedMask
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Raise-only pop: unwinds past the compiled frame, never runs. */
  private static final class PopRaiseOnly extends Code {
    static final PopRaiseOnly CODE = new PopRaiseOnly();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("raise-only pop ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /**
   * 0W2R trampoline stand-in: reads the closure from {@code r[1]} and the
   * exception from {@code r[0]} with no stack pop, records the entry mask,
   * takes {@code r[1]} (consumer-cleared handoff scratch, as production
   * must), and returns {@code outcome} ({@code null} keeps the payload).
   */
  private static final class Trampoline extends Code {
    final Object expected;
    final Object payload;
    final Object outcome;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    int calls;
    int entryMask = -1;
    boolean sawClosure;
    boolean sawPayload;

    Trampoline(Object expected, Object payload, Object outcome) {
      this.expected = expected;
      this.payload = payload;
      this.outcome = outcome;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      sawClosure = f.r[1] == expected;
      sawPayload = f.r[0] == payload;
      entryMask = f.mask;
      if (!sawClosure || !sawPayload) {
        return f.fault("trampoline handoff mismatch r0=" + f.r[0] + " r1=" + f.r[1]);
      }
      f.r[1] = null; // take the handoff register: consumer-cleared scratch.
      if (outcome != null) {
        f.r[0] = outcome;
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static void normalPaths() {
    int[] contexts = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int context : contexts) {
      Object closure = new Box(100 + context);
      Object result = new Box(200 + context);
      Trampoline trampoline = new Trampoline(closure, null, null);
      Fiber f = fiber(128);
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, context)) {
        throw new AssertionError("normal push failed: " + f.faultMessage());
      }
      if (!f.reserve(0, 1)) {
        throw new AssertionError("normal pop reserve failed: " + f.faultMessage());
      }
      f.pushInfo(PopCompiled.FRAME);
      f.mask = context;
      f.next = new ValueBlock(result).entry;
      int status = Dispatcher.run(f);
      String tag = "normal context=" + context;
      check(tag + " completes", status == Abi.DONE);
      check(tag + " delivers the result", f.r[0] == result);
      check(tag + " trampoline never ran", trampoline.calls == 0);
      check(tag + " mask untouched", f.mask == context);
      check(tag + " stack empty",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    }
  }

  private static void userPaths() {
    int[] contexts = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int context : contexts) {
      Object closure = new Box(300 + context);
      Object payload = new Box(400 + context);
      Object outcome = new Box(500 + context);
      Trampoline trampoline = new Trampoline(closure, payload, outcome);
      Fiber f = fiber(128);
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, context)) {
        throw new AssertionError("user push failed: " + f.faultMessage());
      }
      if (!f.reserve(0, 1)) {
        throw new AssertionError("user pop reserve failed: " + f.faultMessage());
      }
      f.pushInfo(PopRaiseOnly.FRAME);
      f.mask = context;
      f.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
      int status = Dispatcher.run(f);
      String tag = "user context=" + context;
      check(tag + " completes", status == Abi.DONE);
      check(tag + " trampoline got r0=payload/r1=closure",
          trampoline.calls == 1 && trampoline.sawPayload && trampoline.sawClosure);
      check(tag + " handler entry=" + mapped(context), trampoline.entryMask == mapped(context));
      check(tag + " handler outcome delivered", f.r[0] == outcome);
      check(tag + " restore returns to " + context, f.mask == context);
      check(tag + " stack empty",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    }
  }

  private static void asyncPaths() {
    int[] contexts = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int context : contexts) {
      Object closure = new Box(600 + context);
      Object payload = new Box(700 + context);
      Trampoline trampoline = new Trampoline(closure, payload, null);
      Fiber f = fiber(128);
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, context)) {
        throw new AssertionError("async push failed: " + f.faultMessage());
      }
      f.mask = context;
      // Committed async delivery: the dispatcher enters AsyncUnwind, which
      // must recognize the compiled frame by exact identity.
      f.next = new ValueBlock(null).entry;
      f.raised = new HsException(HsException.USER, payload);
      f.deliveringAsync = true;
      int status = Dispatcher.run(f);
      String tag = "async context=" + context;
      check(tag + " completes", status == Abi.DONE);
      check(tag + " trampoline got r0=payload/r1=closure",
          trampoline.calls == 1 && trampoline.sawPayload && trampoline.sawClosure);
      check(tag + " handler entry=" + mapped(context), trampoline.entryMask == mapped(context));
      check(tag + " payload delivered", f.r[0] == payload);
      check(tag + " restore returns to " + context, f.mask == context);
      check(tag + " stack empty",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    }
  }

  private static void retryBypass() {
    Object closure = new Box(800);
    Object payload = new Box(801);
    Trampoline trampoline = new Trampoline(closure, payload, null);
    int saved = Abi.MASKED_UNINTERRUPTIBLE;
    // Direct unwind: bypass effects without dispatcher terminal noise.
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, saved)) {
      throw new AssertionError("retry push failed: " + f.faultMessage());
    }
    f.mask = Abi.UNMASKED;
    f.raised = new HsException(HsException.STM_RETRY, payload);
    int st = CatchFrame.compiledFrame().code.unwind(f);
    check("retry unwind propagates", st == Abi.RAISE);
    check("retry drops both refs", f.stackDepthWords() == 0 && f.stackDepthRefs() == 1);
    check("retry restores the saved mask", f.mask == saved);
    check("retry keeps the exception live",
        f.raised != null && HsException.STM_RETRY.equals(f.raised.tag()));
    check("retry installs no handler", trampoline.calls == 0);
    // Full loop: the retry passes the catch and reaches the bottom.
    Fiber g = fiber(128);
    g.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.pushCompiled(g, trampoline.entry, closure, saved)) {
      throw new AssertionError("retry loop push failed: " + g.faultMessage());
    }
    if (!g.reserve(0, 1)) {
      throw new AssertionError("retry pop reserve failed: " + g.faultMessage());
    }
    g.pushInfo(PopRaiseOnly.FRAME);
    g.mask = Abi.UNMASKED;
    g.next = new RaiseBlock(new HsException(HsException.STM_RETRY, payload)).entry;
    int status = Dispatcher.run(g);
    check("retry loop ends uncaught", status == Abi.FAULT);
    check("retry loop fault names the tag",
        g.faultMessage() != null && g.faultMessage().contains("uncaught")
            && g.faultMessage().contains(HsException.STM_RETRY));
    check("retry loop restores the saved mask", g.mask == saved);
    check("retry loop leaves the stack empty",
        g.stackDepthWords() == 0 && g.stackDepthRefs() == 0);
    check("retry loop installs no handler", trampoline.calls == 0);
  }

  private static void alternatingResumes() {
    int[] contexts = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int context : contexts) {
      for (int mode = 0; mode < 2; mode++) {
        boolean throwing = mode == 1;
        Object closure = new Box(900 + context * 2 + mode);
        Object payload = new Box(1000 + context * 2 + mode);
        Object result = new Box(1100 + context * 2 + mode);
        Trampoline trampoline = new Trampoline(closure, payload, throwing ? result : null);
        Fiber f = fiber(128);
        f.pushInfo(Stop.frame(0, 1));
        if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, context)) {
          throw new AssertionError("alternating push failed: " + f.faultMessage());
        }
        if (!f.reserve(0, 1)) {
          throw new AssertionError("alternating pop reserve failed: " + f.faultMessage());
        }
        f.pushInfo((throwing ? PopRaiseOnly.FRAME : PopCompiled.FRAME));
        f.mask = context;
        f.next = throwing
            ? new RaiseBlock(new HsException(HsException.USER, payload)).entry
            : new ValueBlock(result).entry;
        int status = Dispatcher.run(f);
        String tag = "alternating context=" + context + (throwing ? " throwing" : " normal");
        check(tag + " completes", status == Abi.DONE);
        check(tag + " delivers", f.r[0] == result);
        check(tag + " mask restored", f.mask == context);
        check(tag + " stack empty",
            f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
      }
    }
  }

  public static void main(String[] args) {
    normalPaths();
    userPaths();
    asyncPaths();
    retryBypass();
    alternatingResumes();
    System.out.println("catch-compiled-unwind " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
