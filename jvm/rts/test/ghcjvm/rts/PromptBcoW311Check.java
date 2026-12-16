// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W311 triad check: PromptTag identity/missing-prompt, continuation slice
 * bounds, BcoOps gate order, RaiseOps mask state. Regression legs are the
 * short-bank (unmounted/scheduled fiber, {@code r.length == 0}) entries that
 * previously escaped as raw {@code ArrayIndexOutOfBoundsException} — in
 * {@code control0} after {@code detach} had already popped the slice.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.PromptBcoW311Check}.
 */
public final class PromptBcoW311Check {
  private PromptBcoW311Check() {}
  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) failures++;
  }

  private static Fiber fiber() { return new Fiber(100000, 100000, false); }

  private static Pap handlerPap() {
    Code code = new Code() {
      @Override public int run(int label, Fiber f) { return Abi.RETURN; }
      @Override public Info info(int label) { return null; }
    };
    return Pap.ofFunction(Info.blockWithFormal(
        code, 0, Abi.FUNCTION, "w311-handler", 0, 0, 1, 0, 0));
  }

  private static ByteArray instrs() {
    ByteArray a = new ByteArray(6);
    byte[] p = {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < p.length; i++) a.writeInt8(i, p[i]);
    return a;
  }

  private static HsArray ptrs() {
    HsArray t = new HsArray(1);
    t.write(0, new Object());
    return t;
  }

  private static Bco bco() { return new Bco(instrs(), new ByteArray(0), ptrs(), 0, new long[] {0L}); }

  /** Stage prompt+control0 on a mounted fiber; return the Enter code. */
  private static Code enterCode(PromptTag tag) {
    Fiber f = fiber();
    f.mask = Abi.UNMASKED;
    PromptTagOps.prompt(f, tag, handlerPap());
    ContinuationOps.control0(f, tag, handlerPap());
    return f.next.code;
  }

  public static void main(String[] args) {
    PromptTag t1 = PromptTag.fresh();
    PromptTag t2 = PromptTag.fresh();
    check("pos-tag-distinct", t1 != t2 && !t1.equals(t2) && t1.equals(t1));
    // Positive: matching prompt captures; wrong tag raises the GHC exception.
    {
      Fiber f = fiber(); f.mask = Abi.MASKED_INTERRUPTIBLE;
      check("pos-prompt", PromptTagOps.prompt(f, t1, handlerPap()) == Abi.CONTINUE
          || f.faultMessage() == null);
      int dw = f.stackDepthWords(), dr = f.stackDepthRefs(); int mask = f.mask;
      int st = PromptTagOps.control0(f, t2, handlerPap());
      check("pos-wrongtag-raises", st == Abi.RAISE && f.raised != null
          && PromptTagOps.isMissingPromptException(f.raised.payload())
          && f.mask == mask);
      Fiber g = fiber(); g.mask = Abi.UNMASKED;
      PromptTagOps.prompt(g, t1, handlerPap());
      check("pos-righttag", ContinuationOps.control0(g, t1, handlerPap()) == Abi.CONTINUE
          && g.next != null);
    }
    // Regression: missing prompt on empty stack raises, mask/stack intact.
    {
      Fiber f = fiber(); f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      int st = PromptTagOps.control0(f, PromptTag.fresh(), handlerPap());
      check("reg-missing-prompt", st == Abi.RAISE && f.raised != null
          && PromptTagOps.isMissingPromptException(f.raised.payload())
          && f.mask == Abi.MASKED_UNINTERRUPTIBLE
          && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    }
    // Negative: null tag / bad mask stay FAULT (never the GHC raise), no mutation.
    {
      Fiber f = fiber(); f.mask = Abi.UNMASKED;
      int st = PromptTagOps.control0(f, null, handlerPap());
      check("neg-nulltag-fault", st == Abi.FAULT && f.raised == null
          && f.faultMessage() != null && f.faultMessage().contains("invalid tag"));
      Fiber g = fiber(); g.mask = 999;
      int st2 = PromptTagOps.control0(g, PromptTag.fresh(), handlerPap());
      check("neg-badmask-fault", st2 == Abi.FAULT && g.faultMessage() != null
          && g.faultMessage().contains("invalid tag") && g.mask == 999);
      Fiber h = fiber();
      check("neg-prompt-nulltag", PromptTagOps.prompt(h, null, handlerPap()) == Abi.FAULT
          && h.stackDepthRefs() == 0);
      check("neg-prompt-badaction", PromptTagOps.prompt(h, PromptTag.fresh(), "x") == Abi.FAULT
          && h.stackDepthRefs() == 0 && h.faultMessage().contains("applicable"));
    }
    // Regression: short/unmounted register banks fail closed with FAULT,
    // zero stack mutation — never a raw ArrayIndexOutOfBoundsException.
    {
      Fiber sched = Fiber.newScheduledFiber(1000, 1000, false);
      int st = Abi.FAULT;
      boolean threw = false;
      try { st = BcoOps.newBCO(sched, instrs(), new ByteArray(0), ptrs(), 0, new ByteArray(8)); }
      catch (Throwable e) { threw = true; }
      check("reg-bco-shortbank", !threw && st == Abi.FAULT
          && sched.faultMessage() != null && sched.faultMessage().contains("register bank")
          && sched.stackDepthWords() == 0 && sched.stackDepthRefs() == 0);
      Fiber sched2 = Fiber.newScheduledFiber(1000, 1000, false);
      threw = false; st = Abi.FAULT;
      try { st = BcoOps.mkApUpd0(sched2, bco()); } catch (Throwable e) { threw = true; }
      check("reg-mkap-shortbank", !threw && st == Abi.FAULT
          && sched2.faultMessage() != null && sched2.faultMessage().contains("register bank"));
      Fiber sched3 = Fiber.newScheduledFiber(1000, 1000, false);
      threw = false; st = Abi.FAULT;
      try { st = BcoOps.ap0Info().code.run(0, sched3); } catch (Throwable e) { threw = true; }
      check("reg-ap0-shortbank", !threw && st == Abi.FAULT
          && sched3.faultMessage() != null && sched3.faultMessage().contains("register bank"));
    }
    // Regression: control0 on a short bank must not detach/pop the slice.
    {
      Fiber f = fiber(); f.mask = Abi.UNMASKED;
      PromptTagOps.prompt(f, t1, handlerPap());
      int dw = f.stackDepthWords(), dr = f.stackDepthRefs();
      f.r = new Object[0];
      int st = ContinuationOps.control0(f, t1, handlerPap());
      check("reg-control0-shortbank", st == Abi.FAULT
          && f.faultMessage() != null && f.faultMessage().contains("register bank")
          && f.stackDepthWords() == dw && f.stackDepthRefs() == dr);
    }
    // Regression: Enter stage slice bounds (labels 0..3 register needs).
    {
      Code enter = enterCode(t1);
      Fiber g = fiber(); g.r = new Object[1]; g.r[0] = handlerPap();
      check("reg-enter3-shortbank", enter.run(3, g) == Abi.FAULT
          && g.faultMessage() != null && g.faultMessage().contains("register bank"));
      Fiber g0 = fiber(); g0.r = new Object[0];
      check("reg-enter2-shortbank", enter.run(2, g0) == Abi.FAULT
          && g0.faultMessage() != null && g0.faultMessage().contains("register bank"));
      Fiber g1 = fiber(); g1.r = new Object[0];
      check("reg-enter1-shortbank", enter.run(1, g1) == Abi.FAULT
          && g1.faultMessage() != null && g1.faultMessage().contains("register bank"));
      check("pos-enter-badlabel", enter.run(99, fiber()) == Abi.FAULT);
    }
    // Negative: applyHandler validates before pushing the void apply frame.
    {
      Code enter = enterCode(t1);
      Fiber h = fiber(); h.r[0] = null; h.r[1] = new Object();
      int dw = h.stackDepthWords(), dr = h.stackDepthRefs();
      int st = enter.run(3, h);
      check("neg-handler-null-nostack", st == Abi.FAULT
          && h.stackDepthWords() == dw && h.stackDepthRefs() == dr
          && h.faultMessage() != null && h.faultMessage().contains("applicable handler"));
      Fiber h2 = fiber(); h2.r[0] = "str"; h2.r[1] = new Object();
      int dw2 = h2.stackDepthWords(), dr2 = h2.stackDepthRefs();
      check("neg-handler-string-nostack", enter.run(3, h2) == Abi.FAULT
          && h2.stackDepthWords() == dw2 && h2.stackDepthRefs() == dr2);
    }
    // Regression: BcoOps gate order — instrs/literals/arity faults precede
    // bitmap faults (dialectRefusal order); single-fault texts unchanged.
    {
      Fiber f = fiber();
      int st = BcoOps.newBCO(f, new ByteArray(4), new ByteArray(0), ptrs(), 0, new ByteArray(7));
      check("reg-bco-gateorder-instrs", st == Abi.FAULT && f.faultMessage() != null
          && f.faultMessage().contains("instrs length 4"));
      Fiber g = fiber();
      int st2 = BcoOps.newBCO(g, instrs(), new ByteArray(0), ptrs(), 5L, new ByteArray(7));
      check("reg-bco-gateorder-arity", st2 == Abi.FAULT && g.faultMessage() != null
          && g.faultMessage().contains("arity 5"));
      Fiber h = fiber();
      int st3 = BcoOps.newBCO(h, instrs(), new ByteArray(1), ptrs(), 0, new ByteArray(7));
      check("reg-bco-gateorder-lits", st3 == Abi.FAULT && h.faultMessage() != null
          && h.faultMessage().contains("literals length 1"));
      Fiber ok = fiber();
      check("pos-bco-clean", BcoOps.newBCO(ok, instrs(), new ByteArray(0), ptrs(), 0,
          new ByteArray(8)) == Abi.RETURN && ok.r[0] instanceof Bco);
      Fiber bm = fiber();
      check("neg-bco-bitmap-only", BcoOps.newBCO(bm, instrs(), new ByteArray(0), ptrs(), 0,
          new ByteArray(7)) == Abi.FAULT && bm.faultMessage().contains("bitmap length 7"));
    }
    // Positive/negative: RaiseOps mask + cache state (INV-STACK-002).
    {
      Fiber f = fiber(); f.mask = Abi.MASKED_INTERRUPTIBLE; Object pay = new Object();
      int st = RaiseOps.raise(f, pay);
      check("pos-raise", st == Abi.RAISE && f.raised != null && f.raised.payload() == pay
          && f.mask == Abi.MASKED_INTERRUPTIBLE);
      Fiber g = fiber(); g.mask = Abi.MASKED_UNINTERRUPTIBLE;
      int dw = g.stackDepthWords();
      int st2 = RaiseOps.raise(g, null);
      check("neg-raise-nullpayload", st2 == Abi.FAULT && g.raised == null
          && g.peekCachedUserExceptionForTest() == null
          && g.mask == Abi.MASKED_UNINTERRUPTIBLE && g.stackDepthWords() == dw);
      boolean npe = false;
      try { RaiseOps.raise(null, pay); } catch (NullPointerException e) { npe = true; }
      check("neg-raise-nullfiber", npe);
    }
    // Positive: ContinueResume valid/bad labels.
    {
      Fiber f = fiber();
      check("pos-continue-resume", ContinueResume.frame().code.run(0, f) == Abi.RETURN);
      check("neg-continue-resume-label", ContinueResume.frame().code.run(7, f) == Abi.FAULT
          && f.faultMessage() != null && f.faultMessage().contains("invalid stage"));
    }
    if (failures != 0) { System.out.println("w311-prompt-bco FAIL " + failures); System.exit(1); }
    System.out.println("w311-prompt-bco PASS");
  }
}
