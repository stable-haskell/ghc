// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Saturated word/ref+void applies (arityLeft 2) must enter through the register
 * tail without consulting the PapSpecializer SITE_WORD/SITE_REF probe:
 * usableSite requires arityLeft 1 for those sites, so the probe could only
 * MISS after spec lookup and profiler observation. Done has no direct entry,
 * so only the register transfer debits fuel (fast mode).
 */
public final class ApplySaturatedVoidSpecProbeCheck {
  private ApplySaturatedVoidSpecProbeCheck() {}
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) failures++;
  }
  private static final class Done extends Code {
    final Info self;
    Done(String name, int w, int r, int arity) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, w, r, arity, 0, 0);
    }
    @Override public int run(int label, Fiber f) { return Abi.DONE; }
    @Override public Info info(int label) { return self; }
  }
  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }
  private static boolean fastRuntime() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
  }
  private static Info papInfo(String name) {
    return Info.block(new Done(name, 0, 0, 0), 0, Abi.PAP, name, 0, 0, 0, 0);
  }
  private static byte[] reps(int words, int refs) {
    byte[] reps = new byte[words + refs];
    for (int i = 0; i < words; i++) reps[i] = Abi.REP_INT;
    for (int i = words; i < reps.length; i++) reps[i] = Abi.REP_REF;
    return reps;
  }
  /** Captured 4W+9R pap against a 5W(r) two-formal function (arityLeft 2). */
  private static Pap wideWordPap(Done fun) {
    return Pap.ofN(papInfo(fun.self.name + "-pap"), fun.self, new long[] {10L, 20L, 30L, 40L},
        new Object[] {"r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7", "r8"}, reps(4, 9), 2);
  }
  public static void main(String[] args) {
    System.out.println("mode fastRuntime=" + fastRuntime());
    regressionLeg();
    positiveLegs();
    negativeLegs();
    if (failures != 0) {
      System.out.println("apply-saturated-void-spec FAIL " + failures);
      System.exit(1);
    }
    System.out.println("apply-saturated-void-spec PASS");
  }
  // Pre-fix the dead probe observed this shape on every call: countFor reached
  // HOT_THRESHOLD and a hidden class was synthesized for a site that can never
  // serve arityLeft 2. Post-fix neither may move.
  private static void regressionLeg() {
    PapSpecializer.resetForTests();
    Done fun = new Done("wv-reg", 5, 9, 2);
    boolean allOk = true;
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 88; i++) {
      Fiber f = fiber();
      int st = Apply.applyWordVoid(f, wideWordPap(fun), 50L);
      allOk &= st == Abi.CONTINUE && f.next == fun.self && f.w[0] == 10L
          && f.w[4] == 50L && "r8".equals(f.r[8]);
    }
    check("reg-wordvoid-no-spec-observation", allOk
        && PapSpecializer.countFor(fun.self, 4, 9, null) == 0L
        && PapSpecializer.specializationCount() == 0,
        "count=" + PapSpecializer.countFor(fun.self, 4, 9, null));
  }
  private static void check(String leg, boolean ok, String detail) {
    check(leg, ok);
    if (!ok) System.out.println("  detail: " + detail);
  }
  private static void positiveLegs() {
    Done fun = new Done("narrow-word", 2, 1, 2);
    Pap pap = Pap.ofW1R1(papInfo("narrow-word-pap"), fun.self, 7L, "cap",
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 2);
    Fiber f1 = fiber();
    long fuel1 = f1.fuel;
    int s1 = Apply.applyWordVoid(f1, pap, 42L);
    check("pos-narrow-wordvoid-saturates", s1 == Abi.CONTINUE && f1.next == fun.self
        && f1.w[0] == 7L && f1.w[1] == 42L && "cap".equals(f1.r[0])
        && f1.fuel == (fastRuntime() ? fuel1 - 1 : fuel1), "status=" + s1);
    Done funB = new Done("bare-word", 1, 0, 2);
    Fiber f2 = fiber();
    int s2 = Apply.applyWordVoid(f2, funB.self, 13L);
    check("pos-bare-wordvoid-saturates", s2 == Abi.CONTINUE && f2.next == funB.self
        && f2.w[0] == 13L, "status=" + s2 + " fault=" + f2.faultMessage());
    Done funR = new Done("rv-reg", 4, 9, 2);
    boolean ok = true;
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 88; i++) {
      Pap papR = Pap.ofN(papInfo("rv-reg-pap"), funR.self, new long[] {10L, 20L, 30L, 40L},
          new Object[] {"r0", "r1", "r2", "r3", "r4", "r5", "r6", "r7"}, reps(4, 8), 2);
      Fiber f = fiber();
      int st = Apply.applyRefVoid(f, papR, "r8");
      ok &= st == Abi.CONTINUE && f.next == funR.self && "r8".equals(f.r[8]);
    }
    check("pos-reg-refvoid-saturates-nospec", ok
        && PapSpecializer.countFor(funR.self, 4, 8, null) == 0L,
        "count=" + PapSpecializer.countFor(funR.self, 4, 8, null));
  }
  private static void negativeLegs() {
    Done funBad = new Done("wide-badlanes", 5, 8, 2);
    Fiber f1 = fiber();
    int s1 = Apply.applyWordVoid(f1, wideWordPap(funBad), 50L);
    String m1 = f1.faultMessage();
    check("neg-wide-lane-mismatch-faults", s1 == Abi.FAULT && f1.stackDepthRefs() == 0
        && m1 != null && m1.contains("malformed PAP"), "status=" + s1 + " fault=" + m1);
    Done funN = new Done("narrow-checking", 2, 1, 2);
    Pap papN = Pap.ofW1R1(papInfo("narrow-checking-pap"), funN.self, 7L, "cap",
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 2);
    Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
    f2.w[2] = 99L;
    f2.r[1] = "stale";
    int s2 = Apply.applyWordVoid(f2, papN, 42L);
    check("neg-checking-narrow-clears-lanes", s2 == Abi.CONTINUE && f2.next == funN.self
        && f2.w[0] == 7L && f2.w[1] == 42L && f2.w[2] == 0L && "cap".equals(f2.r[0])
        && f2.r[1] == null, "status=" + s2 + " fault=" + f2.faultMessage());
    Fiber f3 = fiber();
    int s3 = Apply.applyWordVoid(f3, null, 1L);
    check("neg-null-target-faults", s3 == Abi.FAULT && f3.stackDepthRefs() == 0,
        "status=" + s3 + " fault=" + f3.faultMessage());
  }
}
