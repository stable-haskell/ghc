// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;

/**
 * Wave 305 CAF/apply parity check (INV-RTS-003, INV-QUAL-007 triad).
 *
 * <p>Regression legs pin the defects fixed in this wave: malformed-PAP
 * saturation silently mis-entering (generic Apply entrypoints and the
 * ApplyFrame shortcut), applyRefVoid/applyWordVoid leaking the marker
 * void frame on fault, Queue2VoidApply masking a count violation behind
 * the non-function message, CafBootstrap sealing a second unit's site to
 * the first unit's CAF cell, and CafRegistry reset leaving a link stage
 * live. Positive legs prove well-formed saturation, drain, extension,
 * void-apply, and same-unit CAF sharing keep their exact semantics;
 * negative legs prove counts, formal-0 lane applies, and malformed drain
 * images fault with zero stack mutation.
 */
public final class CafApplyW305Check {
  private CafApplyW305Check() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private static void check(String leg, boolean ok, Object detail) {
    check(leg, ok);
    if (!ok) {
      System.out.println("  detail: " + detail);
    }
  }

  private static final class Done extends Code {
    final Info self;

    Done(String name, int w, int r, int arity) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, w, r, arity, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static boolean msgHas(Fiber f, String needle) {
    String m = f.faultMessage();
    return m != null && m.contains(needle);
  }

  public static void main(String[] args) throws Throwable {
    cafLegs();
    registryLegs();
    malformedPapLegs();
    voidVoidLegs();
    queue2Legs();
    positiveLegs();
    if (failures != 0) {
      System.out.println("w305-caf-apply FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w305-caf-apply PASS");
  }

  private static void cafLegs() throws Throwable {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    Con cell = Con.of0(11);
    CafRegistry.register("W305M.x", cell);
    CallSite siteA = CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "unitA", "W305M", "x");
    check("pos-caf-same-unit-sealed", CafBootstrap.isSealedForTest(siteA)
        && CafBootstrap.slowGetKeyed((CafBootstrap.CafSite) siteA, "W305M.x") == cell);
    CallSite siteA2 = CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "unitA", "W305M", "x");
    check("pos-caf-second-site-same-unit", CafBootstrap.isSealedForTest(siteA2)
        && siteA2.getTarget().invokeExact() == cell);
    boolean refused = false;
    try {
      CafBootstrap.bootstrap(
          MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "unitB", "W305M", "x");
    } catch (BootstrapMethodError e) {
      refused = e.getMessage() != null && e.getMessage().contains("unitB")
          && e.getMessage().contains("unitA");
    }
    check("reg-caf-cross-unit-alias-refused", refused);
    check("neg-caf-alias-no-site", CafBootstrap.registeredSiteCountForTest() == 2,
        CafBootstrap.registeredSiteCountForTest());
    CafBootstrap.resetAll();
    CallSite siteB = CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "unitB", "W305M", "x");
    check("pos-caf-unit-rebind-after-reset", CafBootstrap.isSealedForTest(siteB)
        && siteB.getTarget().invokeExact() == cell);
  }

  private static void registryLegs() {
    Con cell = Con.of0(12);
    CafRegistry.resetForTests();
    CafRegistry.beginLinkStage();
    CafRegistry.register("W305S.k", cell);
    CafRegistry.resetForTests();
    check("reg-registry-reset-aborts-stage", CafRegistry.lookup("W305S.k") == null
        && CafRegistry.stageCountForTest() == 0,
        "lookup=" + CafRegistry.lookup("W305S.k") + " stages=" + CafRegistry.stageCountForTest());
    CafRegistry.beginLinkStage();
    CafRegistry.register("W305S.k", cell);
    CafRegistry.commitLinkStage();
    check("pos-registry-stage-commit", CafRegistry.lookup("W305S.k") == cell
        && CafRegistry.stageCountForTest() == 0);
  }

  private static void malformedPapLegs() {
    Done fun = new Done("w305-f2", 1, 1, 2);
    // Regression: captured 0 lanes against declared 1W+1R (remaining
    // lanes 2 > arityLeft 1), saturating applies used to mis-enter.
    Fiber f1 = fiber();
    f1.w[0] = 99L;
    int s1 = Apply.applyVoid(f1, new Pap.C0(fun.self, 1));
    check("reg-malformed-void-faults", s1 == Abi.FAULT && f1.next == null && f1.w[0] == 99L
        && msgHas(f1, "malformed PAP"), f1.faultMessage());
    Fiber f2 = fiber();
    int s2 = Apply.applyWord(f2, new Pap.C0(fun.self, 1), 7L);
    check("reg-malformed-word-faults", s2 == Abi.FAULT && msgHas(f2, "malformed PAP"),
        f2.faultMessage());
    Fiber f3 = fiber();
    int s3 = Apply.applyRef(f3, new Pap.C0(fun.self, 1), "a");
    check("reg-malformed-ref-faults", s3 == Abi.FAULT && msgHas(f3, "malformed PAP"),
        f3.faultMessage());
    Done funR = new Done("w305-frr", 0, 3, 2);
    Fiber f4 = fiber();
    int s4 = Apply.applyRR(f4, new Pap.C0(funR.self, 2), "a", "b");
    check("reg-malformed-rr-faults", s4 == Abi.FAULT && msgHas(f4, "malformed PAP"),
        f4.faultMessage());
    // Negative: the ApplyFrame void shortcut must not bypass the guard.
    Fiber f5 = fiber();
    check("neg-frame-push", f5.tryPushContinuation(ApplyFrame.voidFrame()));
    f5.r[0] = new Pap.C0(fun.self, 1);
    int s5 = ApplyFrame.voidFrame().code.run(0, f5);
    check("neg-malformed-applyframe-void", s5 == Abi.FAULT && msgHas(f5, "malformed PAP"),
        f5.faultMessage());
    // Negative: malformed drain image (word+word frames, ref lane due)
    // faults before any frame is popped.
    Done fun3 = new Done("w305-f3", 2, 1, 3);
    Fiber f6 = fiber();
    f6.reserve(0, 4);
    f6.pushWordFrame(4L, ApplyFrame.word());
    f6.pushWordFrame(5L, ApplyFrame.word());
    int depth = f6.stackDepthRefs();
    int s6 = Apply.applyWord(f6, Pap.ofFunction(fun3.self), 9L);
    check("neg-malformed-drain-no-pop", s6 == Abi.FAULT && msgHas(f6, "malformed PAP")
        && f6.stackDepthRefs() == depth, f6.faultMessage() + " depth=" + f6.stackDepthRefs());
  }

  private static void voidVoidLegs() {
    Fiber f1 = fiber();
    int s1 = Apply.applyRefVoid(f1, null, "x");
    check("reg-refvoid-null-no-frame-leak", s1 == Abi.FAULT && f1.stackDepthRefs() == 0
        && msgHas(f1, "apply of non-function"), f1.faultMessage());
    Fiber f2 = fiber();
    int s2 = Apply.applyWordVoid(f2, null, 1L);
    check("reg-wordvoid-null-no-frame-leak", s2 == Abi.FAULT && f2.stackDepthRefs() == 0
        && msgHas(f2, "apply of non-function"), f2.faultMessage());
    Done fun = new Done("w305-f2", 1, 1, 2);
    Fiber f3 = fiber();
    int s3 = Apply.applyRefVoid(f3, new Pap.C0(fun.self, 1), "x");
    check("reg-refvoid-malformed-no-push", s3 == Abi.FAULT && f3.stackDepthRefs() == 0
        && msgHas(f3, "malformed PAP"), f3.faultMessage());
    Done fun0 = new Done("w305-f0", 0, 0, 0);
    Fiber f4 = fiber();
    int s4 = Apply.applyWord(f4, fun0.self, 3L);
    check("neg-formal0-word-faults", s4 == Abi.FAULT && msgHas(f4, "formal-0"),
        f4.faultMessage());
  }

  private static void queue2Legs() {
    Done fun1 = new Done("w305-q1", 0, 0, 1);
    Fiber f1 = fiber();
    int s1 = Queue2VoidApply.applyVoids(f1, null, 2);
    check("reg-queue2-count-before-target", s1 == Abi.FAULT && msgHas(f1, "exactly 1"),
        f1.faultMessage());
    Fiber f2 = fiber();
    int s2 = Queue2VoidApply.applyVoids(f2, Pap.ofFunction(fun1.self), 2);
    check("neg-queue2-multi-void", s2 == Abi.FAULT && msgHas(f2, "exactly 1")
        && f2.stackDepthRefs() == 0, f2.faultMessage());
    Fiber f3 = fiber();
    int s3 = Queue2VoidApply.applyVoids(f3, Pap.ofFunction(fun1.self), 0);
    check("neg-queue2-zero-void", s3 == Abi.FAULT && msgHas(f3, ">= 1 void actuals"),
        f3.faultMessage());
    Fiber f4 = fiber();
    int s4 = Queue2VoidApply.applyVoids(f4, null, 1);
    check("neg-queue2-null-target", s4 == Abi.FAULT && msgHas(f4, "non-function")
        && f4.stackDepthRefs() == 0, f4.faultMessage());
    Fiber f5 = fiber();
    int s5 = Queue2VoidApply.applyVoids(f5, Pap.ofFunction(fun1.self), 1);
    check("pos-queue2-single-void", s5 == Abi.CONTINUE && f5.next == fun1.self,
        "status=" + s5);
  }

  private static void positiveLegs() {
    Done fun = new Done("w305-ok2", 1, 1, 2);
    Info papInfo = Info.block(new Done("w305-papinfo", 0, 0, 0), 0, Abi.PAP, "w305-pap", 0, 0, 0, 0);
    Pap captured = Pap.ofW1R1(papInfo, fun.self, 5L, "x",
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    Fiber f1 = fiber();
    int s1 = Apply.applyVoid(f1, captured);
    check("pos-wellformed-void-saturates", s1 == Abi.CONTINUE && f1.next == fun.self
        && f1.w[0] == 5L && "x".equals(f1.r[0]), "status=" + s1 + " fault=" + f1.faultMessage());
    Fiber f2 = fiber();
    int s2 = Apply.applyWord(f2, Pap.ofFunction(fun.self), 42L);
    check("pos-undersaturated-extension", s2 == Abi.RETURN && f2.r[0] instanceof Pap p
        && p.arityLeft == 1 && Apply.wordCountOf(p) == 1 && Apply.wordAt(p, 0) == 42L,
        "status=" + s2);
    Done fun3 = new Done("w305-ok3", 2, 1, 3);
    Fiber f3 = fiber();
    f3.reserve(0, 4);
    f3.pushRefFrame("r", ApplyFrame.ref());
    f3.pushWordFrame(7L, ApplyFrame.word());
    int s3 = Apply.applyWord(f3, Pap.ofFunction(fun3.self), 9L);
    check("pos-drain-saturates", s3 == Abi.CONTINUE && f3.next == fun3.self
        && f3.w[0] == 9L && f3.w[1] == 7L && "r".equals(f3.r[0]),
        "status=" + s3 + " fault=" + f3.faultMessage());
    Done funRV = new Done("w305-okrv", 0, 1, 2);
    Fiber f4 = fiber();
    int s4 = Apply.applyRefVoid(f4, Pap.ofFunction(funRV.self), "a");
    check("pos-refvoid-saturates", s4 == Abi.CONTINUE && f4.next == funRV.self
        && "a".equals(f4.r[0]), "status=" + s4 + " fault=" + f4.faultMessage());
  }
}
