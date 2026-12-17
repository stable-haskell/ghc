// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W307 slot 09 triad: prompt-tag identity/missing-prompt, catch/STM frame
 * payload validation, ApStack entry geometry, and BCO dialect payloads
 * (INV-STACK-002: the explicit Haskell stack must stay well-formed; corrupt
 * slots fail closed with a naming FAULT, never a Java exception escape or a
 * silent half-restore).
 */
public final class StackPromptBcoW307Check {
  private StackPromptBcoW307Check() {}

  private static int failures;

  private static void check(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) {
      failures++;
    }
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void promptBadTag() {
    // Regression: a non-PromptTag payload under the prompt Info returned
    // RETURN (run) / RAISE (generic unwind) silently, masking corruption
    // that capture (ContinuationCapture) rejects by type.
    Fiber run = fiber();
    run.pushR("bogus-tag");
    run.pushInfo(PromptFrame.frame());
    int st = PromptFrame.frame().code.run(0, run);
    check("reg-prompt-bad-tag-run-faults", st == Abi.FAULT
        && run.faultMessage() != null
        && run.faultMessage().contains("prompt frame without a PromptTag"),
        "st=" + st + " fault=" + run.faultMessage());

    Fiber unwind = fiber();
    unwind.pushR(new Object());
    unwind.pushInfo(PromptFrame.frame());
    int ust = PromptFrame.frame().code.unwind(unwind);
    check("reg-prompt-bad-tag-unwind-faults", ust == Abi.FAULT
        && unwind.faultMessage() != null
        && unwind.faultMessage().contains("prompt frame without a PromptTag"),
        "st=" + ust + " fault=" + unwind.faultMessage());
  }

  private static void promptValid() {
    PromptTag tag = PromptTag.fresh();
    check("pos-tags-distinct", tag != PromptTag.fresh(), "fresh tags must differ");
    Fiber run = fiber();
    run.pushR(tag);
    run.pushInfo(PromptFrame.frame());
    check("pos-prompt-valid-run", PromptFrame.frame().code.run(0, run) == Abi.RETURN
        && run.stackDepthRefs() == 1, run.stackDepthRefs());
    Fiber unwind = fiber();
    unwind.pushR(tag);
    unwind.pushInfo(PromptFrame.frame());
    check("pos-prompt-valid-unwind", PromptFrame.frame().code.unwind(unwind) == Abi.RAISE
        && unwind.stackDepthRefs() == 1, unwind.stackDepthRefs());
  }

  private static void missingPromptRaises() {
    // Positive semantics: control0# with a fresh unmatched tag converts the
    // capture rejection into the GHC NoMatchingContinuationPrompt raise.
    Fiber f = fiber();
    Code noop = new Code() {
      @Override public int run(int label, Fiber fiber) { return Abi.RETURN; }
      @Override public Info info(int label) { return null; }
    };
    Info handlerInfo = Info.blockWithFormal(noop, 0, Abi.FUNCTION, "w307-handler", 0, 0, 1, 0, 0);
    int st = PromptTagOps.control0(f, PromptTag.fresh(), Pap.ofFunction(handlerInfo));
    check("pos-missing-prompt-raises", st == Abi.RAISE && f.raised != null
        && PromptTagOps.isMissingPromptException(f.raised.payload()),
        "st=" + st + " raised=" + (f.raised == null ? null : f.raised.payload()));
    // Negative: null tag stays a FAULT (contract violation, not a raise).
    Fiber bad = fiber();
    int bst = PromptTagOps.control0(bad, null, Pap.ofFunction(handlerInfo));
    check("neg-null-tag-faults", bst == Abi.FAULT, "st=" + bst);
  }

  private static void catchStmBadParent() {
    // Regression: (StmTxn) casts on the parent slot threw ClassCastException
    // out of run/unwind instead of the naming FAULT.
    Fiber run = fiber();
    run.pushR("not-a-txn");
    run.pushR(new Object());
    run.pushR(new Object());
    run.pushInfo(CatchStmFrame.frame());
    int st = CatchStmFrame.frame().code.run(0, run);
    check("reg-catchstm-bad-parent-run-faults", st == Abi.FAULT
        && run.faultMessage() != null
        && run.faultMessage().contains("catchStm return without txn"),
        "st=" + st + " fault=" + run.faultMessage());

    Fiber unwind = fiber();
    unwind.pushR(Integer.valueOf(7));
    unwind.pushR(new Object());
    unwind.pushR(new Object());
    unwind.pushInfo(CatchStmFrame.frame());
    int ust = CatchStmFrame.frame().code.unwind(unwind);
    check("reg-catchstm-bad-parent-unwind-faults", ust == Abi.FAULT
        && unwind.faultMessage() != null
        && unwind.faultMessage().contains("catchStm unwind without parent txn"),
        "st=" + ust + " fault=" + unwind.faultMessage());
  }

  private static void catchStmValid() {
    Fiber f = fiber();
    StmTxn parent = new StmTxn(new ArrayList<>());
    f.currentTxn = parent;
    check("pos-catchstm-push", CatchStmFrame.push(f, new Object(), new Object()),
        f.faultMessage());
    int st = CatchStmFrame.frame().code.run(0, f);
    check("pos-catchstm-valid-run", st == Abi.RETURN && f.currentTxn == parent,
        "st=" + st + " txn=" + f.currentTxn);
  }

  private static void apStackGeometry() {
    // Regression: a snap whose arrays disagree with the Info's declared
    // slots restored a corrupt frame geometry and marked the capture
    // entered before any check ran.
    ApStack bad = new ApStack(List.of(
        new ApStack.FrameSnap(CatchFrame.frame(), new long[0], new Object[0])));
    Fiber f = fiber();
    int before = f.stackDepthRefs();
    int st = bad.entry().code.run(0, f);
    check("reg-apstack-geometry-faults-before-mutation", st == Abi.FAULT
        && f.faultMessage() != null
        && f.faultMessage().contains("ApStack frame geometry mismatch")
        && f.stackDepthRefs() == before && !bad.isEntered(),
        "st=" + st + " fault=" + f.faultMessage() + " entered=" + bad.isEntered());

    // Positive: matching geometry restores and returns.
    ApStack good = new ApStack(List.of(new ApStack.FrameSnap(
        CatchFrame.frame(), new long[] {Abi.UNMASKED}, new Object[] {new Object()})));
    Fiber g = fiber();
    int gst = good.entry().code.run(0, g);
    check("pos-apstack-valid-restores", gst == Abi.RETURN && good.isEntered()
        && g.topInfo() == CatchFrame.frame()
        && g.stackDepthWords() == 1 && g.stackDepthRefs() == 3,
        "st=" + gst + " top=" + g.topInfo());
    // Negative: second entry still faults.
    int second = good.entry().code.run(0, fiber());
    check("neg-apstack-entered-twice", second == Abi.FAULT, "st=" + second);
  }

  private static ByteArray dialectInstrs() {
    ByteArray a = new ByteArray(6);
    byte[] program = new byte[] {11, 0, 0, 0, 58, 0};
    for (int i = 0; i < program.length; i++) {
      a.writeInt8(i, program[i]);
    }
    return a;
  }

  private static HsArray ptrsOf(Object value) {
    HsArray t = new HsArray(1);
    t.write(0, value);
    return t;
  }

  private static void bcoPayloads() {
    Info conInfo = Info.constructor("w307-bco-probe", 1, new byte[] {Abi.REP_INT});
    Object boxed = Con.make(conInfo, new long[] {42L}, new Object[0]);
    Fiber ok = fiber();
    int st = BcoOps.newBCO(ok, dialectInstrs(), new ByteArray(0), ptrsOf(boxed), 0L,
        new ByteArray(8));
    check("pos-bco-valid", st == Abi.RETURN && ok.r[0] instanceof Bco
        && ((Bco) ok.r[0]).recheck() == null, "st=" + st + " fault=" + ok.faultMessage());
    // Negative: nonzero bitmap word and negative arity refuse as FAULTs.
    ByteArray bitmap = new ByteArray(8);
    bitmap.writeInt8(0, (byte) 1);
    Fiber badBitmap = fiber();
    int bst = BcoOps.newBCO(badBitmap, dialectInstrs(), new ByteArray(0), ptrsOf(boxed),
        0L, bitmap);
    check("neg-bco-nonzero-bitmap", bst == Abi.FAULT
        && badBitmap.faultMessage() != null
        && badBitmap.faultMessage().contains("REFUSED"), badBitmap.faultMessage());
    Fiber badArity = fiber();
    int ast = BcoOps.newBCO(badArity, dialectInstrs(), new ByteArray(0), ptrsOf(boxed),
        -1L, new ByteArray(8));
    check("neg-bco-negative-arity", ast == Abi.FAULT
        && badArity.faultMessage() != null
        && badArity.faultMessage().contains("negative arity"), badArity.faultMessage());
    // Negative: drifted ptr table refuses mkApUpd0 instead of wrapping.
    Fiber drift = fiber();
    int dst = BcoOps.newBCO(drift, dialectInstrs(), new ByteArray(0), ptrsOf(boxed), 0L,
        new ByteArray(8));
    Bco bco = (Bco) drift.r[0];
    bco.ptrs().write(0, null);
    Fiber wrap = fiber();
    int wst = BcoOps.mkApUpd0(wrap, bco);
    check("neg-bco-drifted-ptrs", dst == Abi.RETURN && wst == Abi.FAULT
        && wrap.faultMessage() != null
        && wrap.faultMessage().contains("REFUSED"), wrap.faultMessage());
  }

  public static void main(String[] args) {
    promptBadTag();
    promptValid();
    missingPromptRaises();
    catchStmBadParent();
    catchStmValid();
    apStackGeometry();
    bcoPayloads();
    if (failures != 0) {
      System.out.println("w307-check FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w307-check PASS");
  }
}
