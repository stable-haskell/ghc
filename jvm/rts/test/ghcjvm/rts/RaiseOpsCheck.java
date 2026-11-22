// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused {@code raise#} / {@code raiseIO#} bridge checks: status routing,
 * USER carrier identity (including null), fiber-state preservation, payload
 * non-forcing, and latest-raise-wins overwrite.
 */
public final class RaiseOpsCheck {
  private static int passed;

  private RaiseOpsCheck() {}

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /** Records an observation whenever the runtime forces or prints this value. */
  private static final class Probe {
    static int observations;

    @Override
    public String toString() {
      observations++;
      return "probe";
    }

    @Override
    public boolean equals(Object o) {
      observations++;
      return this == o;
    }

    @Override
    public int hashCode() {
      observations++;
      return System.identityHashCode(this);
    }
  }

  private static void raiseReturnsRaiseStatus() {
    Fiber f = fiber();
    Object payload = new Object();
    int st = RaiseOps.raise(f, payload);
    check("raise returns Abi.RAISE", st == Abi.RAISE, st);
  }

  private static void raisedCarrierIdentity() {
    Object first = new Object();
    String second = "raise-payload";
    Integer third = 42;
    Object[] payloads = new Object[] {first, second, third};
    for (int i = 0; i < payloads.length; i++) {
      Fiber f = fiber();
      int st = RaiseOps.raise(f, payloads[i]);
      check("carrier status " + i, st == Abi.RAISE, st);
      check("carrier non-null " + i, f.raised != null, f.raised);
      check("carrier USER tag " + i,
          f.raised != null && HsException.USER.equals(f.raised.tag()),
          f.raised == null ? null : f.raised.tag());
      check("carrier payload identity " + i,
          f.raised != null && f.raised.payload() == payloads[i], i);
    }
  }

  private static void nullPayload() {
    Fiber f = fiber();
    int st = RaiseOps.raise(f, null);
    check("null payload returns Abi.RAISE", st == Abi.RAISE, st);
    check("null payload carrier non-null", f.raised != null, f.raised);
    check("null payload USER tag",
        f.raised != null && HsException.USER.equals(f.raised.tag()),
        f.raised == null ? null : f.raised.tag());
    check("null payload stays null", f.raised != null && f.raised.payload() == null,
        f.raised == null ? null : f.raised.payload());
  }

  private static void fiberStateUntouched() {
    Fiber f = fiber();
    f.r[0] = "r0-marker";
    f.r[1] = new Object();
    f.deliveringAsync = true;
    int maskBefore = f.mask;
    int wordsBefore = f.stackDepthWords();
    int refsBefore = f.stackDepthRefs();
    Object[] rBefore = f.r.clone();
    Object payload = new Object();
    int st = RaiseOps.raise(f, payload);
    check("state probe returns Abi.RAISE", st == Abi.RAISE, st);
    check("mask untouched", f.mask == maskBefore, f.mask);
    check("word depth untouched", f.stackDepthWords() == wordsBefore, f.stackDepthWords());
    check("ref depth untouched", f.stackDepthRefs() == refsBefore, f.stackDepthRefs());
    boolean rSame = f.r.length == rBefore.length;
    for (int i = 0; rSame && i < f.r.length; i++) {
      rSame = f.r[i] == rBefore[i];
    }
    check("r-bank untouched", rSame, "r-bank differs");
    check("raised slot set", f.raised != null && f.raised.payload() == payload, f.raised);
    check("deliveringAsync false", !f.deliveringAsync, f.deliveringAsync);
  }

  private static void payloadUnevaluated() {
    Probe probe = new Probe();
    Probe.observations = 0;
    Fiber f = fiber();
    int st = RaiseOps.raise(f, probe);
    check("probe raise returns Abi.RAISE", st == Abi.RAISE, st);
    check("probe payload identical", f.raised != null && f.raised.payload() == probe,
        Probe.observations);
    check("probe never observed", Probe.observations == 0, Probe.observations);
  }

  private static void latestRaiseWins() {
    Fiber f = fiber();
    Object first = new Object();
    Object second = new Object();
    check("first raise returns Abi.RAISE", RaiseOps.raise(f, first) == Abi.RAISE, "first");
    check("second raise returns Abi.RAISE", RaiseOps.raise(f, second) == Abi.RAISE, "second");
    check("latest payload wins", f.raised != null && f.raised.payload() == second, "overwrite");
    check("latest tag stays USER",
        f.raised != null && HsException.USER.equals(f.raised.tag()),
        f.raised == null ? null : f.raised.tag());
  }

  private static void wrapperReusedForIdenticalPayload() {
    Fiber f = fiber();
    Object payload = new Object();
    check("first raise returns Abi.RAISE", RaiseOps.raise(f, payload) == Abi.RAISE, "first");
    HsException first = f.raised;
    check("second raise returns Abi.RAISE", RaiseOps.raise(f, payload) == Abi.RAISE, "second");
    check("identical payload reuses the USER wrapper (no per-reraise allocation)",
        f.raised == first, "wrapper identity");
    Object other = new Object();
    RaiseOps.raise(f, other);
    check("new payload installs a new wrapper", f.raised != first, "wrapper rotation");
    check("new payload wins", f.raised != null && f.raised.payload() == other, "overwrite");
  }

  /**
   * Wave 29X sync-catch hint wiring: pushing a catch records the hint, and
   * the synchronous pre-pass stops with the handler on top across raises —
   * identically with or without the validated hint short-circuit.
   */
  private static void syncCatchHintRecordedAndPrepassStable() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve");
    }
    if (!CatchFrame.push(f, CatchFrame.standardTrampoline(), Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("catch reserve");
    }
    if (!f.reserve(1, 1)) {
      throw new AssertionError("apply reserve");
    }
    f.pushW(0xCA7CL);
    f.pushInfo(ApplyFrame.word());
    check("catch push records sync catch hint", f.syncCatchHint >= 0, f.syncCatchHint);
    Object payload = new Object();
    check("raise over catch returns Abi.RAISE", RaiseOps.raise(f, payload) == Abi.RAISE, "raise");
    check("handler on top after pre-pass", f.topInfo() == CatchFrame.frame(), f.topInfo());
    check("re-raise returns Abi.RAISE", RaiseOps.raise(f, payload) == Abi.RAISE, "reraise");
    check("handler still on top", f.topInfo() == CatchFrame.frame(), f.topInfo());
  }

  public static void main(String[] args) {
    raiseReturnsRaiseStatus();
    raisedCarrierIdentity();
    nullPayload();
    fiberStateUntouched();
    payloadUnevaluated();
    latestRaiseWins();
    wrapperReusedForIdenticalPayload();
    syncCatchHintRecordedAndPrepassStable();
    System.out.println("raise-ops-cases " + passed);
  }
}
