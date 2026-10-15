// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * R5 correction 2: the {@code catch#} raise-path handoff between
 * {@link CatchFrame} unwind and the emitted handler trampoline.
 *
 * <p>Production {@code catch#} lays out a compiled 1W2REF frame (saved mask
 * word; handler closure and trampoline Info refs under one compiled catch
 * Info). Unwind pops both refs plus the saved word, installs the
 * {@link MaskFrame} restore for the raise-context mask, and sends the
 * exception in {@code r[0]} plus the handler closure in {@code r[1]} to the
 * trampoline (0W2R/arity2, no stack pop). The trampoline's opening move is
 * register reads, never a {@code popR} for the closure.
 *
 * <p>This check mirrors the trampoline's register contract (identity of the
 * {@code r[1]} closure and the {@code r[0]} payload, with entry stack depths
 * proving no pop happened) plus the T23513 entry/restore masks, in checking
 * mode. The nested direct chain below pins the unchanged 1W1REF direct
 * geometry. Full compiled acceptance (production trampoline bytecode plus
 * {@code applyRef}) runs through the out-of-tree probe; see the slice
 * report.
 */
public final class R5CorrCatchHandoffCheck {
  private R5CorrCatchHandoffCheck() {}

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

  /** Raiser records the action mask, then raises USER. */
  private static final class Raiser extends Code {
    final int[] seen = {-1};
    final Object payload;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "r5corr-raise", 0, 0, 0, 0);

    Raiser(Object payload) {
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      seen[0] = f.mask;
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Hand-rolled stand-in for the emitted {@code <catch-handler>} trampoline:
   * same name, same 0W2R/arity2 incoming geometry (exception in {@code r[0]},
   * handler closure in {@code r[1]}), no stack pop. Asserts the handoff
   * identities, records the entry mask and entry depths (Stop plus the
   * restore below prove nothing was popped), takes {@code r[1]} (the handoff
   * register is consumer-cleared scratch — the production trampoline must do
   * the same, see the slice report), and returns the payload so the restore
   * below is exercised too.
   */
  private static final class Trampoline extends Code {
    final Object expected;
    final Object payload;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    int calls;
    int entryMask = -1;
    int entryRefs = -1;
    int entryWords = -1;
    boolean sawClosure;
    boolean sawPayload;

    Trampoline(Object expected, Object payload) {
      this.expected = expected;
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      entryRefs = f.stackDepthRefs();
      entryWords = f.stackDepthWords();
      sawClosure = f.r[1] == expected;
      sawPayload = f.r[0] == payload;
      entryMask = f.mask;
      if (f.r[1] != expected) {
        return f.fault("trampoline read r1=" + f.r[1] + ", want the handler closure");
      }
      if (f.r[0] != payload) {
        return f.fault("trampoline read r0=" + f.r[0] + ", want the exception payload");
      }
      f.r[1] = null; // take the handoff register: consumer-cleared scratch.
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Stand-in for the emitted {@code <catch-pop>} frame (unwinds, never runs here). */
  private static final class PopCatch extends Code {
    static final PopCatch CODE = new PopCatch();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("pop-catch ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Direct (non-trampoline) handler: records entry, then re-raises its payload. */
  private static final class ChainHandler extends Code {
    final Object expect;
    final Object nextPayload; // null means return instead of re-raising.
    final Info entry;
    int calls;
    int entryMask = -1;
    boolean sawPayload;

    ChainHandler(String name, Object expect, Object nextPayload) {
      this.expect = expect;
      this.nextPayload = nextPayload;
      this.entry = Info.block(this, 0, Abi.FUNCTION, name, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      entryMask = f.mask;
      sawPayload = f.r[0] == expect;
      if (nextPayload != null) {
        return f.raise(new HsException(HsException.USER, nextPayload));
      }
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static int mapped(int mask) {
    return mask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : mask;
  }

  private static void trampolinePaths() {
    int[] contexts = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int context : contexts) {
      // A stale saved word must never steer the handler: entry follows the
      // raise context, and the restore returns to it.
      int stale = context == Abi.UNMASKED ? Abi.MASKED_UNINTERRUPTIBLE : Abi.UNMASKED;
      Object closure = new Box(500 + context);
      Object payload = new Box(600 + context);
      Raiser raiser = new Raiser(payload);
      Trampoline trampoline = new Trampoline(closure, payload);
      Fiber f = fiber(128);
      f.pushInfo(Stop.frame(0, 1));
      if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, stale)) {
        throw new AssertionError("catch push failed: " + f.faultMessage());
      }
      if (!f.reserve(0, 1)) {
        throw new AssertionError("pop-catch reserve failed: " + f.faultMessage());
      }
      f.pushInfo(PopCatch.FRAME);
      f.mask = context;
      f.next = raiser.entry;
      int status = Dispatcher.run(f);
      String tag = "context=" + context + " saved=" + stale;
      check(tag + " completes", status == Abi.DONE);
      check(tag + " action ran masked " + context, raiser.seen[0] == context);
      check(tag + " trampoline read r0=payload/r1=closure with no stack pop",
          trampoline.calls == 1 && trampoline.sawClosure && trampoline.sawPayload
              && trampoline.entryRefs == 2 && trampoline.entryWords == 1);
      check(tag + " handler entry=" + mapped(context) + " actual=" + trampoline.entryMask,
          trampoline.entryMask == mapped(context));
      check(tag + " payload delivered", f.r[0] == payload);
      check(tag + " restore returns to " + context, f.mask == context);
      check(tag + " stack empty",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    }
  }

  private static void nestedDirectChain() {
    // Direct-path lock: an inner catch directly above an outer catch frame
    // (nonzero slots below) must leave the outer frame's slots aligned.
    // The inner handler re-raises; the unwind must pass through the inner
    // restore (mask back to the raise context) and reach the outer handler
    // with ITS slots intact. A restore inserted between the outer frame's
    // Info and slots would install the wrong handler here.
    int context = Abi.MASKED_INTERRUPTIBLE;
    Object p1 = new Box(701);
    Object p2 = new Box(702);
    ChainHandler inner = new ChainHandler("r5corr-inner", p1, p2);
    ChainHandler outer = new ChainHandler("r5corr-outer", p2, null);
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 1));
    if (!CatchFrame.push(f, outer.entry, Abi.UNMASKED)
        || !CatchFrame.push(f, inner.entry, Abi.MASKED_UNINTERRUPTIBLE)) {
      throw new AssertionError("nested catch push failed: " + f.faultMessage());
    }
    f.mask = context;
    f.next = new Raiser(p1).entry;
    int status = Dispatcher.run(f);
    check("nested direct chain completes", status == Abi.DONE);
    check("inner handler saw p1 under entry " + mapped(context),
        inner.calls == 1 && inner.sawPayload && inner.entryMask == mapped(context));
    check("outer handler saw re-raised p2 under entry " + mapped(context),
        outer.calls == 1 && outer.sawPayload && outer.entryMask == mapped(context));
    check("chain restores to " + context, f.mask == context);
    check("chain delivers p2", f.r[0] == p2);
    check("chain leaves the stack empty",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  public static void main(String[] args) {
    trampolinePaths();
    nestedDirectChain();
    System.out.println("r5corr-catch-handoff " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
