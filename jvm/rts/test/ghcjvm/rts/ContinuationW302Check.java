// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W302: compiled lazy-handler catch frames below an unmatched prompt must
 * not stop the capture scan. Regression (cont_missing_prompt_err, exit 4):
 * the scan rejected COMPILED_LAZY_HANDLER / COMPILED_LAZY_WIDE catch frames
 * as "malformed catch frame payload" (FAULT) instead of walking past them
 * to the STOP barrier and raising NoMatchingContinuationPrompt.
 */
public final class ContinuationW302Check {
  private ContinuationW302Check() {}

  private static int checks;

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
  }

  private static final class Fn extends Code {
    final Info controlHandler =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w302-control-handler", 0, 1, 2, 0, 0);
    final Info popCatch = Info.block(this, 1, Abi.RETURN_POINT, "w302-pop-catch", 0, 0, 0, 0);
    final Info lazyHandler =
        Info.blockWithFormal(this, 2, Abi.FUNCTION, "w302-lazy-handler", 0, 2, 3, 0, 0);
    final Info site = Info.block(this, 3, Abi.FUNCTION, "w302-site", 0, 0, 0, 0);
    final Object result = new Object();
    Object controlSeen;
    Object lazySeen;
    PromptTag siteTag;
    Object siteHandler;

    @Override public int run(int label, Fiber f) {
      if (label == 0) {
        controlSeen = f.r[0];
        f.clearResultBank();
        f.r[0] = result;
        return Abi.RETURN;
      }
      if (label == 2) {
        lazySeen = f.r[0];
        f.clearResultBank();
        f.r[0] = "caught-w302";
        return Abi.RETURN;
      }
      if (label == 3) {
        return PromptTagOps.control0(f, siteTag, siteHandler);
      }
      return Abi.RETURN; // popCatch normal return
    }

    @Override public Info info(int label) {
      return switch (label) {
        case 0 -> controlHandler;
        case 1 -> popCatch;
        case 2 -> lazyHandler;
        default -> site;
      };
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void prompt(Fiber f, PromptTag tag) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("prompt reserve");
    }
    f.pushR(tag);
    f.pushInfo(PromptFrame.frame());
  }

  private static Fiber lazyNarrowBelow(Fn d) {
    Fiber f = fiber();
    if (!CatchFrame.pushCompiledLazy2WithPop(f, d.lazyHandler, "c0", null,
        Abi.UNMASKED | (1 << 8), d.popCatch)) {
      throw new AssertionError("lazy narrow push");
    }
    return f;
  }

  private static Fiber lazyWideBelow(Fn d) {
    Fiber f = fiber();
    if (!CatchFrame.pushCompiledLazyWideWithPop(f, d.lazyHandler, "c0", null, null, null,
        7L, 0L, Abi.UNMASKED, d.popCatch)) {
      throw new AssertionError("lazy wide push");
    }
    return f;
  }

  private static void missingRaises(String leg, Fiber f, Fn d) {
    prompt(f, PromptTag.fresh());
    int refs = f.stackDepthRefs();
    int words = f.stackDepthWords();
    int st = PromptTagOps.control0(f, PromptTag.fresh(), d.controlHandler);
    check(leg + ".raises", st == Abi.RAISE && f.raised != null
        && "user".equals(f.raised.tag()) && f.faultMessage() == null, st + "/" + f.faultMessage());
    check(leg + ".rendering", TopHandler.report("cont_missing_prompt_err", f.raised.payload())
        .equals("cont_missing_prompt_err: Uncaught exception "
            + "ghc-internal:GHC.Internal.Control.Exception.Base.NoMatchingContinuationPrompt:\n\n"
            + "GHC.Internal.Exts.control0#: no matching prompt in the current continuation\n"), leg);
    check(leg + ".stack-preserved", f.stackDepthRefs() == refs && f.stackDepthWords() == words, leg);
    check(leg + ".uncaught", TopHandler.isUncaughtHaskell(f), leg);
  }

  public static void main(String[] args) {
    Fn d = new Fn();
    // Regression: lazy catch geometries below the unmatched prompt.
    missingRaises("reg-lazy-narrow", lazyNarrowBelow(d), d);
    missingRaises("reg-lazy-wide", lazyWideBelow(d), d);

    // Positive: the raise unwinds through the lazy catch handler.
    Fn d2 = new Fn();
    Fiber caught = lazyNarrowBelow(d2);
    prompt(caught, PromptTag.fresh());
    d2.siteTag = PromptTag.fresh();
    d2.siteHandler = d2.controlHandler;
    caught.next = d2.site;
    int cst = Dispatcher.run(caught);
    check("pos-lazy-catch-observes", cst == Abi.DONE && d2.lazySeen != null
        && "caught-w302".equals(caught.r[0]), cst + "/" + d2.lazySeen);

    // Positive: matching prompt above a lazy catch still captures.
    Fn d3 = new Fn();
    Fiber ok = lazyNarrowBelow(d3);
    PromptTag tag = PromptTag.fresh();
    prompt(ok, tag);
    int ost = PromptTagOps.control0(ok, tag, d3.controlHandler);
    check("pos-match-captures", ost == Abi.CONTINUE && ok.faultMessage() == null, ost);
    // The dummy popCatch block RETURNs straight into the lazy catch frame
    // (a fault in CatchFrame semantics), so only the capture/handler
    // observation is asserted here, not the drain completion.
    Dispatcher.run(ok);
    check("pos-handler-gets-pap", d3.controlSeen instanceof Pap, d3.controlSeen);

    // Negative: a lazy narrow frame whose handler-entry slot is not an
    // Info is genuinely malformed and still faults closed, no raise.
    Fn d4 = new Fn();
    Fiber bad = fiber();
    if (!bad.reserve(1, 3)) {
      throw new AssertionError("bad reserve");
    }
    bad.pushW(Abi.UNMASKED | (1 << 8));
    bad.pushR("c0");
    bad.pushR(null);
    bad.pushR("not-an-info");
    bad.pushInfo(CatchFrame.compiledLazyFrame());
    prompt(bad, PromptTag.fresh());
    int bst = PromptTagOps.control0(bad, PromptTag.fresh(), d4.controlHandler);
    check("neg-malformed-lazy", bst == Abi.FAULT && bad.raised == null
        && "control0 capture rejected: malformed catch frame payload".equals(bad.faultMessage()),
        bst + "/" + bad.faultMessage());

    System.out.println("ContinuationW302Check PASS checks=" + checks);
  }
}
