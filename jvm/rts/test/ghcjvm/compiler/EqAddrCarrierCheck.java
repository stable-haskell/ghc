// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.StableTable;

/**
 * Carrier-aware {@code eqAddr#} leg (Goal 0028 sharedCAF): {@code
 * Addr} pairs compare by value (existing contract preserved), {@code
 * StablePtr} pairs by carrier identity, mixed carriers answer false,
 * and Java null refuses loudly. Emitter end-to-end coverage stays in
 * {@code tests/primops/test_eqaddr_exec.py} and {@code
 * test_eqaddr_admission.py} (real pipeline, real Addr# values).
 */
public final class EqAddrCarrierCheck {
  private EqAddrCarrierCheck() {}
  private static int checks;

  public static void main(String[] args) {
    NativeSegment seg = new NativeSegment(8);
    Addr a0 = seg.addr(0);
    check("addr same cell eq", Addr.eqCarrier(a0, seg.addr(0)));
    check("addr distinct cells ne", !Addr.eqCarrier(a0, seg.addr(4)));
    check("pure tokens eq", Addr.eqCarrier(Addr.pure(7), Addr.pure(7)));
    check("pure tokens ne", !Addr.eqCarrier(Addr.pure(7), Addr.pure(8)));
    check("cross-profile false", !Addr.eqCarrier(a0, Addr.pure(0)));
    StableTable.StablePtr s1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr s2 = StableTable.RUNTIME.mkPtr(new Object());
    try {
      check("stableptr self eq", Addr.eqCarrier(s1, s1));
      check("stableptr distinct ne", !Addr.eqCarrier(s1, s2));
      check("mixed addr/ptr false", !Addr.eqCarrier(a0, s1));
      check("mixed ptr/addr false", !Addr.eqCarrier(s1, a0));
      check("mixed pure/ptr false", !Addr.eqCarrier(Addr.pure(1), s1));
    } finally {
      StableTable.RUNTIME.free(s1.id);
      StableTable.RUNTIME.free(s2.id);
    }
    refused("null left", () -> Addr.eqCarrier(null, a0));
    refused("null right", () -> Addr.eqCarrier(a0, null));
    System.out.println("EqAddrCarrierCheck: " + checks + " checks passed");
  }

  private static void refused(String name, Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      check(name + " (" + e.getMessage() + ")",
          String.valueOf(e.getMessage()).contains("REFUSED"));
      return;
    }
    throw new AssertionError(name + " did not refuse");
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
