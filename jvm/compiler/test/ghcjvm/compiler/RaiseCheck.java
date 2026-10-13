// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.TopHandler;
import java.util.Map;
import java.util.Set;

/**
 * Goal 0024 P4 (C4) raise-trio check: {@code raiseUnderflow#},
 * {@code raiseOverflow#}, {@code raiseDivZero#} route via the existing
 * fault-carrier/control-effect machinery.
 *
 * <p>Routing (C4 §3-§4): {@code HsException(USER,
 * RtsExceptions.<underflow|overflow|divZero>())} via {@code Fiber.raise}
 * -&gt; {@code Abi.RAISE}, {@code ireturn}, no delivery (control-effect;
 * mirrors the {@code raise#}/tagToEnum placeholder pattern).
 *
 * <p>Coverage: placeholders exist at WHNF ({@code seq}-observable),
 * distinct singletons with {@code rts-placeholder:} info names; {@code
 * TopHandler} renders the PINNED Show texts ("divide by zero",
 * "arithmetic overflow", "arithmetic underflow") on the uncaught path
 * (exit 1; coordinator verifies byte-equality differentially vs the pinned
 * oracle); {@code ExceptionFamily} owns the three emitters plus {@code
 * controlEffects}; {@code Fiber.raise} returns {@code Abi.RAISE} and sets
 * {@code raised} with the {@code USER} tag (so {@code CatchFrame} delivers
 * the payload to {@code catch#} handlers per {@code CatchFrame.java:70-71};
 * handler-runs + WHNF-observed).
 *
 * <p>HELD (XU-D5, same interim as tagToEnum TC-R2): typed {@code
 * ArithException} matching. Placeholders are {@code Con.C0}, not {@code
 * SomeException}-wrapped {@code ArithException}; handlers observe them only
 * polymorphically via {@code seq} (WHNF) or argument-ignoring. NO
 * typed-catch claims. See {@code tests/primops/fixtures/raise/README.md}.
 *
 * <p>Imprecise (botDiv, like {@code raise#}): the trio may float or
 * duplicate per imprecise-exception semantics; forcing the result raises.
 * See the {@code RaiseFloat.hs} fixture.
 *
 * <p>Coordinator-owned (NOT asserted here beyond the family maps): {@code
 * Primops} Spec rows {@code (1,1,[VOID],[LIFTED])} + {@code
 * resultRepPoly(.,0)} + {@code isControlEffect} arms + {@code
 * EXCEPTION_FAMILY} names, Admission PR-3/PR-7 plants, generated regen
 * (table/refusals/AR-6/counts). Pre-wiring, {@code Main.compile} on a trio
 * document refuses with "not supported".
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts>:<compiler>:<check>
 * ghcjvm.compiler.RaiseCheck}. Red-gate: vs fixed {@code
 * /tmp/w3-parent-jars} this FAILS (no trio methods/emitters); record jar
 * hashes. Narrow build: host {@code javac} of the rts + compiler + check
 * modules is green.
 */
public final class RaiseCheck {
  private RaiseCheck() {}
  private static int checks;

  public static void main(String[] args) {
    // Placeholders: existence, WHNF shape, singleton identity, distinctness.
    Con underflow = RtsExceptions.underflow();
    Con overflow = RtsExceptions.overflow();
    Con divZero = RtsExceptions.divZero();
    check("underflow placeholder exists", underflow != null);
    check("overflow placeholder exists", overflow != null);
    check("divZero placeholder exists", divZero != null);
    check("placeholders are Con.C0 at WHNF (seq-observable)",
        underflow instanceof Con.C0 && overflow instanceof Con.C0 && divZero instanceof Con.C0);
    check("placeholders are singletons",
        RtsExceptions.underflow() == underflow && RtsExceptions.overflow() == overflow
            && RtsExceptions.divZero() == divZero);
    check("placeholders are pairwise distinct",
        underflow != overflow && overflow != divZero && underflow != divZero);
    check("placeholders carry rts-placeholder info names",
        underflow.info.name.startsWith("rts-placeholder:")
            && overflow.info.name.startsWith("rts-placeholder:")
            && divZero.info.name.startsWith("rts-placeholder:"));
    check("placeholders are distinct from tagToEnum/stackOverflow stand-ins",
        underflow != RtsExceptions.tagToEnumOutOfRange()
            && overflow != RtsExceptions.tagToEnumOutOfRange()
            && divZero != RtsExceptions.tagToEnumOutOfRange()
            && underflow != RtsExceptions.stackOverflow()
            && overflow != RtsExceptions.stackOverflow()
            && divZero != RtsExceptions.stackOverflow());

    // HELD typed matching (XU-D5): placeholders are NOT ArithException
    // constructors; a typed match faults. Only seq/ignoring handlers apply.
    check("HELD: underflow info is not an ArithException constructor",
        !underflow.info.name.contains("ArithException"));
    check("HELD: overflow info is not an ArithException constructor",
        !overflow.info.name.contains("ArithException"));
    check("HELD: divZero info is not an ArithException constructor",
        !divZero.info.name.contains("ArithException"));

    // TopHandler uncaught rendering: PINNED Show texts (coordinator verifies
    // the full type line + message differentially vs pinned oracle).
    String underReport = TopHandler.report("program", underflow);
    String overReport = TopHandler.report("program", overflow);
    String divReport = TopHandler.report("program", divZero);
    check("uncaught underflow report carries PINNED 'arithmetic underflow'",
        underReport.contains("arithmetic underflow"));
    check("uncaught overflow report carries PINNED 'arithmetic overflow'",
        overReport.contains("arithmetic overflow"));
    check("uncaught divZero report carries PINNED 'divide by zero'",
        divReport.contains("divide by zero"));
    check("uncaught reports use 'prog: Uncaught exception ' + trailing newline",
        underReport.startsWith("program: Uncaught exception ") && underReport.endsWith("\n")
            && overReport.startsWith("program: Uncaught exception ") && overReport.endsWith("\n")
            && divReport.startsWith("program: Uncaught exception ") && divReport.endsWith("\n"));
    check("uncaught exit is 1 (Abi.EXIT_UNCAUGHT)",
        TopHandler.EXIT_UNCAUGHT == 1 && Abi.EXIT_UNCAUGHT == 1);

    // Fiber.raise routing: USER carrier -> Abi.RAISE, sets raised.
    Fiber f1 = new Fiber(1000, 100, true);
    int st1 = f1.raise(new HsException(HsException.USER, underflow));
    check("raise underflow returns Abi.RAISE", st1 == Abi.RAISE);
    check("raise underflow sets USER carrier with placeholder payload",
        f1.raised != null && HsException.USER.equals(f1.raised.tag())
            && f1.raised.payload() == underflow);
    check("uncaught-Haskell predicate holds for USER carrier",
        TopHandler.isUncaughtHaskell(f1));

    Fiber f2 = new Fiber(1000, 100, true);
    int st2 = f2.raise(new HsException(HsException.USER, overflow));
    check("raise overflow returns Abi.RAISE", st2 == Abi.RAISE);
    check("raise overflow sets USER carrier with placeholder payload",
        f2.raised != null && HsException.USER.equals(f2.raised.tag())
            && f2.raised.payload() == overflow);

    Fiber f3 = new Fiber(1000, 100, true);
    int st3 = f3.raise(new HsException(HsException.USER, divZero));
    check("raise divZero returns Abi.RAISE", st3 == Abi.RAISE);
    check("raise divZero sets USER carrier with placeholder payload",
        f3.raised != null && HsException.USER.equals(f3.raised.tag())
            && f3.raised.payload() == divZero);

    // ExceptionFamily: three emitters + controlEffects (C4 §4 + §7b).
    ExceptionFamily family = new ExceptionFamily();
    Map<String, Primops.Emitter> emitters = family.emitters();
    Set<String> controls = family.controlEffects();
    check("family id is exception", "exception".equals(family.id()));
    check("emitters own raiseUnderflow#", emitters.containsKey("raiseUnderflow#")
        && emitters.get("raiseUnderflow#") != null);
    check("emitters own raiseOverflow#", emitters.containsKey("raiseOverflow#")
        && emitters.get("raiseOverflow#") != null);
    check("emitters own raiseDivZero#", emitters.containsKey("raiseDivZero#")
        && emitters.get("raiseDivZero#") != null);
    check("controlEffects contains the trio",
        controls.contains("raiseUnderflow#") && controls.contains("raiseOverflow#")
            && controls.contains("raiseDivZero#"));
    check("trio are not codegenOwned (plain emitters, ireturn, no delivery)",
        !family.codegenOwned().contains("raiseUnderflow#")
            && !family.codegenOwned().contains("raiseOverflow#")
            && !family.codegenOwned().contains("raiseDivZero#"));

    System.out.println("RaiseCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }
}
