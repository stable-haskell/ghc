// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

/** Exercise the same gates that bound nested unboxed calls between bounces. */
public final class PureRecPollCheck {
  private PureRecPollCheck() {}

  private static void expect(Fiber f, boolean abort, String reason) {
    long fuel = f.fuel;
    if (JvmDirectSupport.pureRecMustBail(f) != abort || f.fuel != fuel) {
      throw new AssertionError(reason);
    }
  }

  public static void main(String[] args) {
    Fiber f = new Fiber(65, 64, false);
    expect(f, false, "eager steps available");
    f.yieldToScheduler = true;
    expect(f, true, "standalone yield at the next quantum");
    f.yieldToScheduler = false;
    f.pollFlags = 1;
    expect(f, true, "pending poll");
    f.pollFlags = 0;
    f.debugStepping = true;
    expect(f, true, "debugger");
    f.debugStepping = false;
    f.allocLimitEnabled = true;
    expect(f, true, "allocation limit");
    f.allocLimitEnabled = false;
    f.deliveringAsync = true;
    expect(f, true, "async exception delivery");
    f.deliveringAsync = false;
    expect(f, false, "clear gates");
    expect(new Fiber(65, 64, true), true, "checking mode");
    Fiber scheduled = Fiber.newScheduledFiber(65, 64, false);
    scheduled.yieldToScheduler = true;
    expect(scheduled, !RtsSwitchPoints.isSingleFiberUnbounded(), "scheduled birth flag");
    System.out.println("PureRecPollCheck passed");
  }
}
