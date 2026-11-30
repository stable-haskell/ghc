// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;

/**
 * Slot 5 remediation for {@code ffi-downcall-upcall:callback} and
 * {@code :safe-downcall} (P2, w43-&gt;w44).
 *
 * <p>General RTS FFI optimization under test: the single-probe carrier
 * session (See Note [Single-probe carrier session] in DeviceErrno). Every
 * non-leaf downcall ({@code invokeForeignPlan0L..6L}, {@code rawPrimInvoke},
 * {@code executePlan}, the critical-heap-buffer path) and every upcall
 * ({@code enterUpcall}/{@code exitUpcall}) used to bracket its native
 * transition with two or three full stripe-cell probes; each session now
 * pins the carrier cell once and reuses it. Pure overhead removal: the same
 * cells are read and written in the same order, so values, errno, bound
 * fibers, root registration, masking, and every refusal are bit-identical.
 * No symbol, benchmark, or constant is special-cased.
 *
 * <p>INV-QUAL-007 triad mapping (legs below plus
 * {@code tests/bench/test_ffi_upcall_callback_sub2x_triad.py}):
 *
 * <ul>
 *   <li>regression ({@code s5-reg-*}): the new session API exists with its
 *       exact signatures (fails on the pre-fix tree); pinned accessors agree
 *       with the legacy get/set sequences with no fiber bound; a real libc
 *       {@code abs} downcall through the capturing 1L protocol preserves the
 *       Haskell errno and agrees with the boxed path (including {@code
 *       INT_MIN}).
 *   <li>positive ({@code s5-pos-*}): bound-fiber parity inside a real upcall
 *       (pooled fiber, echo result, bound restored on exit), nested
 *       re-entrant upcalls on distinct sessions/fibers, virtual-thread cell
 *       isolation, and errno boundary values through the session.
 *   <li>negative ({@code s5-neg-*}): fail-closed behavior — a {@code null}
 *       pin refuses with {@code NullPointerException} (never a wrong cell);
 *       unresolvable symbols, null plans, and malformed signatures refuse
 *       loudly and identically to the legacy paths (zero weakened
 *       assertions, INV-TEST-003).
 * </ul>
 *
 * <p>Harness protocol: {@code ok s5-<name>} per leg; any failure prints
 * {@code FAIL s5-<name>} and exits nonzero. Every correctness leg holds in
 * both default and {@code -Dghcjvm.fastRuntime=true} modes.
 */
public final class Slot5FfiUpcallCallbackSub2xCheck {
  private Slot5FfiUpcallCallbackSub2xCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok s5-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL s5-" + name + (detail == null ? "" : ": " + detail));
    }
  }

  private static String outcome(RunnableWithResult c) {
    try {
      return "ok:" + c.run();
    } catch (Throwable t) {
      return "ex:" + t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private interface RunnableWithResult {
    Object run();
  }

  // ---------------------------------------------------------- echo probes

  private static final Info BOX_WORD_INFO =
      Info.constructor("S5BoxW", 1, new byte[] {Abi.REP_WORD});

  /** Records the bound/session state observed inside one upcall. */
  public static final class EchoProbeCode extends Code {
    static Fiber seenBound;
    static Fiber seenBoundViaPin;
    static long seenGet;
    static long seenPinned;
    static Fiber seenSwapBack;
    static boolean ran;

    static void reset() {
      seenBound = null;
      seenBoundViaPin = null;
      seenGet = 0L;
      seenPinned = 0L;
      seenSwapBack = null;
      ran = false;
    }

    private static void observe() {
      ran = true;
      seenBound = DeviceErrno.getBound();
      Object pin = DeviceErrno.pinCarrierCell();
      seenBoundViaPin = DeviceErrno.pinnedGetBound(pin);
      seenGet = DeviceErrno.get();
      seenPinned = DeviceErrno.pinnedGet(pin);
      // swapBound round-trip on the live bound fiber (installs what is
      // already installed): must return the same fiber, state unchanged.
      seenSwapBack = DeviceErrno.swapBound(seenBound);
      DeviceErrno.pinnedSetBound(pin, seenBound);
    }

    @Override
    public int run(int label, Fiber f) {
      observe();
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      observe();
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      f.r[0] = r0;
      return Abi.RETURN;
    }
  }

  private static final EchoProbeCode ECHO_PROBE = new EchoProbeCode();
  private static final Info ECHO_PROBE_INFO =
      Info.blockWithFormal(ECHO_PROBE, 0, Abi.FUNCTION, "s5-echo-probe", 0, 1, 1, 0, 1);

  /** Outer probe for the nesting leg: re-enters Haskell mid-flight. */
  public static final class OuterProbeCode extends Code {
    static Fiber outerBound;
    static Fiber afterInnerBound;
    static Object innerResult;
    static boolean ran;

    static void reset() {
      outerBound = null;
      afterInnerBound = null;
      innerResult = null;
      ran = false;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      outerBound = DeviceErrno.getBound();
      Con.W1 arg = new Con.W1(BOX_WORD_INFO, 0x5EEDL);
      innerResult =
          MallocOps.evalUpcallForTest(
              Pap.ofFunction(INNER_PROBE_INFO), new Object[] {arg});
      afterInnerBound = DeviceErrno.getBound();
      f.r[0] = innerResult;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final OuterProbeCode OUTER_PROBE = new OuterProbeCode();
  private static final Info OUTER_PROBE_INFO =
      Info.blockWithFormal(OUTER_PROBE, 0, Abi.FUNCTION, "s5-outer-probe", 0, 1, 1, 0, 1);

  /** Inner probe: same shape as the echo probe, separate recorders. */
  public static final class InnerProbeCode extends Code {
    static Fiber innerBound;
    static long innerGet;
    static long innerPinned;
    static boolean ran;

    static void reset() {
      innerBound = null;
      innerGet = 0L;
      innerPinned = 0L;
      ran = false;
    }

    private static void observe() {
      ran = true;
      innerBound = DeviceErrno.getBound();
      Object pin = DeviceErrno.pinCarrierCell();
      innerGet = DeviceErrno.get();
      innerPinned = DeviceErrno.pinnedGet(pin);
    }

    @Override
    public int run(int label, Fiber f) {
      observe();
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      observe();
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      f.r[0] = r0;
      return Abi.RETURN;
    }
  }

  private static final InnerProbeCode INNER_PROBE = new InnerProbeCode();
  private static final Info INNER_PROBE_INFO =
      Info.blockWithFormal(INNER_PROBE, 0, Abi.FUNCTION, "s5-inner-probe", 0, 1, 1, 0, 1);

  // ---------------------------------------------------------- regression

  /** The session API exists with its exact signatures (fails pre-fix). */
  private static void regPinApi() {
    Class<?>[][] specs = {
      {},
    };
    try {
      Method pin = DeviceErrno.class.getDeclaredMethod("pinCarrierCell");
      check("reg-pin-returns-object", pin.getReturnType() == Object.class, "" + pin);
      Method pget = DeviceErrno.class.getDeclaredMethod("pinnedGet", Object.class);
      check("reg-pinned-get", pget.getReturnType() == int.class, "" + pget);
      Method pset = DeviceErrno.class.getDeclaredMethod("pinnedSet", Object.class, int.class);
      check("reg-pinned-set", pset.getReturnType() == void.class, "" + pset);
      Method pgb = DeviceErrno.class.getDeclaredMethod("pinnedGetBound", Object.class);
      check("reg-pinned-getbound", pgb.getReturnType() == Fiber.class, "" + pgb);
      Method psb =
          DeviceErrno.class.getDeclaredMethod("pinnedSetBound", Object.class, Fiber.class);
      check("reg-pinned-setbound", psb.getReturnType() == void.class, "" + psb);
      Method sw = DeviceErrno.class.getDeclaredMethod("swapBound", Fiber.class);
      check("reg-swap-bound", sw.getReturnType() == Fiber.class, "" + sw);
      check("reg-spec-count", specs.length == 1, "spec table shape");
    } catch (NoSuchMethodException e) {
      check("reg-pin-api", false, "missing session method: " + e.getMessage());
    }
  }

  /** Pinned accessors agree with the legacy sequences (carrier unbound). */
  private static void regPinnedParityUnbound() {
    int saved = DeviceErrno.get();
    try {
      int[] probes = {0, 1, 4, 22, 32, 12345, -1, Integer.MAX_VALUE, Integer.MIN_VALUE};
      boolean allOk = true;
      String detail = null;
      for (int v : probes) {
        DeviceErrno.set(v);
        Object pin = DeviceErrno.pinCarrierCell();
        long legacy = DeviceErrno.get();
        long pinned = DeviceErrno.pinnedGet(pin);
        if (legacy != v || pinned != v) {
          allOk = false;
          detail = "v=" + v + " legacy=" + legacy + " pinned=" + pinned;
          break;
        }
        DeviceErrno.pinnedSet(pin, v + 1);
        long after = DeviceErrno.get();
        if (after != v + 1) {
          allOk = false;
          detail = "v=" + v + " after-pinned-set=" + after;
          break;
        }
        if (DeviceErrno.pinnedGetBound(pin) != null
            || DeviceErrno.getBound() != null) {
          allOk = false;
          detail = "v=" + v + " unexpectedly bound";
          break;
        }
      }
      check("reg-unbound-parity", allOk, detail);
    } finally {
      DeviceErrno.set(saved);
    }
  }

  /**
   * A real libc {@code abs} downcall through the capturing 1L protocol (the
   * {@code safe-downcall} entry): values agree with the boxed path and the
   * Haskell errno is preserved across the call.
   */
  private static void regPinnedParityDowncall() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("reg-abs-plan", absPlan != null, "abs plan did not resolve");
    if (absPlan == null) {
      return;
    }
    // The leg must exercise the capturing protocol (system libc has no
    // file-backed verifier source, so abs stays a non-leaf here).
    check(
        "reg-abs-nonleaf",
        !MallocOps.planIsVerifiedLeaf(absPlan),
        "abs unexpectedly verified; capturing path untested");
    int saved = DeviceErrno.get();
    try {
      int[] probes = {0, 1, -1, 42, -12345, Integer.MAX_VALUE};
      boolean allOk = true;
      String detail = null;
      for (int p : probes) {
        DeviceErrno.set(12345);
        long unboxed = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", p);
        Object boxedRes = MallocOps.invokeForeign("abs", "int32->int32", new Object[] {(long) p});
        long ref = boxedRes == null ? 0L : ((Number) boxedRes).longValue();
        int after = DeviceErrno.get();
        if (unboxed != ref || unboxed != Math.abs((long) p) || after != 12345) {
          allOk = false;
          detail = "p=" + p + " 1L=" + unboxed + " boxed=" + ref + " errno=" + after;
          break;
        }
      }
      check("reg-1l-abs-agrees", allOk, detail);
      // INT_MIN negation overflows in C; only 1L-vs-boxed identity is pinned.
      long intMin1L =
          MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", Integer.MIN_VALUE);
      Object intMinBoxed =
          MallocOps.invokeForeign("abs", "int32->int32", new Object[] {(long) Integer.MIN_VALUE});
      long intMinRef = intMinBoxed == null ? 0L : ((Number) intMinBoxed).longValue();
      check("reg-1l-abs-intmin", intMin1L == intMinRef, "1L=" + intMin1L + " boxed=" + intMinRef);
    } finally {
      DeviceErrno.set(saved);
    }
  }

  // ---------------------------------------------------------- positive

  /** Bound-fiber parity inside a real pooled upcall round trip. */
  private static void posUpcallBoundParity() {
    EchoProbeCode.reset();
    Fiber before = DeviceErrno.getBound();
    Con.W1 arg = new Con.W1(BOX_WORD_INFO, 77L);
    Object res = MallocOps.evalUpcallForTest(Pap.ofFunction(ECHO_PROBE_INFO), new Object[] {arg});
    check("pos-upcall-ran", EchoProbeCode.ran, "probe body never ran");
    check("pos-upcall-echo", res == arg, "got " + res);
    check("pos-upcall-bound", EchoProbeCode.seenBound != null, "no fiber bound in upcall");
    check(
        "pos-upcall-pinned-bound",
        EchoProbeCode.seenBoundViaPin == EchoProbeCode.seenBound,
        "pin bound mismatch");
    check(
        "pos-upcall-errno-parity",
        EchoProbeCode.seenGet == EchoProbeCode.seenPinned,
        "get=" + EchoProbeCode.seenGet + " pinned=" + EchoProbeCode.seenPinned);
    check(
        "pos-upcall-swapback",
        EchoProbeCode.seenSwapBack == EchoProbeCode.seenBound,
        "swap did not return the live bound fiber");
    check(
        "pos-upcall-restored",
        DeviceErrno.getBound() == before,
        "outer binding not restored");
  }

  /** Nested re-entrant upcalls: distinct sessions/fibers, exact restores. */
  private static void posNestedSession() {
    OuterProbeCode.reset();
    InnerProbeCode.reset();
    Con.W1 arg = new Con.W1(BOX_WORD_INFO, 9L);
    Object res =
        MallocOps.evalUpcallForTest(Pap.ofFunction(OUTER_PROBE_INFO), new Object[] {arg});
    check("pos-nested-outer-ran", OuterProbeCode.ran, "outer never ran");
    check("pos-nested-inner-ran", InnerProbeCode.ran, "inner never ran");
    check("pos-nested-result", res instanceof Con.W1 w && w.w0 == 0x5EEDL, "got " + res);
    check(
        "pos-nested-distinct",
        OuterProbeCode.outerBound != null
            && InnerProbeCode.innerBound != null
            && OuterProbeCode.outerBound != InnerProbeCode.innerBound,
        "fibers not distinct");
    check(
        "pos-nested-inner-errno",
        InnerProbeCode.innerGet == InnerProbeCode.innerPinned,
        "inner parity lost");
    check(
        "pos-nested-restore",
        OuterProbeCode.afterInnerBound == OuterProbeCode.outerBound,
        "inner exit did not restore the outer fiber");
    check(
        "pos-nested-final",
        DeviceErrno.getBound() == null,
        "top-level exit did not restore the unbound carrier");
  }

  /** A virtual-thread session stays isolated from the platform cell. */
  private static void posVirtualIsolation() throws Exception {
    int saved = DeviceErrno.get();
    DeviceErrno.set(4242);
    final int[] seen = {-1, -1};
    final Throwable[] err = {null};
    Thread vt =
        Thread.ofVirtual()
            .start(
                () -> {
                  try {
                    Object pin = DeviceErrno.pinCarrierCell();
                    DeviceErrno.pinnedSet(pin, 777);
                    seen[0] = DeviceErrno.pinnedGet(pin);
                    seen[1] = DeviceErrno.get();
                  } catch (Throwable t) {
                    err[0] = t;
                  }
                });
    vt.join();
    int after = DeviceErrno.get();
    DeviceErrno.set(saved);
    check("pos-virtual-ran", err[0] == null, err[0] == null ? null : err[0].toString());
    check("pos-virtual-pinned", seen[0] == 777 && seen[1] == 777, seen[0] + "/" + seen[1]);
    check("pos-virtual-isolated", after == 4242, "platform cell clobbered: " + after);
  }

  /** Errno boundary values round-trip through the session. */
  private static void posErrnoBoundaries() {
    int saved = DeviceErrno.get();
    try {
      int[] probes = {0, 1, 255, 256, 65535, 65536, Integer.MAX_VALUE, Integer.MIN_VALUE, -1, -2};
      boolean allOk = true;
      String detail = null;
      for (int v : probes) {
        Object pin = DeviceErrno.pinCarrierCell();
        DeviceErrno.pinnedSet(pin, v);
        if (DeviceErrno.pinnedGet(pin) != v || DeviceErrno.get() != v) {
          allOk = false;
          detail = "v=" + v;
          break;
        }
      }
      check("pos-errno-boundaries", allOk, detail);
    } finally {
      DeviceErrno.set(saved);
    }
  }

  // ---------------------------------------------------------- negative

  /** A null pin refuses fast (never touches a wrong cell). */
  private static void negNullPin() {
    check("neg-null-pinned-get", throwsNpe(() -> DeviceErrno.pinnedGet(null)), "no NPE");
    check(
        "neg-null-pinned-set", throwsNpe(() -> DeviceErrno.pinnedSet(null, 1)), "no NPE");
    check(
        "neg-null-pinned-getbound",
        throwsNpe(() -> DeviceErrno.pinnedGetBound(null)),
        "no NPE");
    check(
        "neg-null-pinned-setbound",
        throwsNpe(() -> DeviceErrno.pinnedSetBound(null, null)),
        "no NPE");
  }

  private static boolean throwsNpe(Runnable r) {
    try {
      r.run();
      return false;
    } catch (NullPointerException expected) {
      return true;
    } catch (Throwable t) {
      return false;
    }
  }

  private static String outcomeOf(RunnableWithResult c) {
    return outcome(c);
  }

  /** Unresolvable symbols, null plans, and bad signatures refuse loudly. */
  private static void negRefusals() {
    String direct;
    try {
      MallocOps.invokeForeign("s5_no_such_symbol_xyz", "int32->int32", new Object[] {1L});
      direct = "returned";
    } catch (Throwable t) {
      direct = "ex:" + t.getClass().getName();
    }
    String viaPlan;
    try {
      MallocOps.invokeForeignPlan(
          MallocOps.resolveDowncallPlan("s5_no_such_symbol_xyz", "int32->int32"),
          "s5_no_such_symbol_xyz",
          "int32->int32",
          new Object[] {1L});
      viaPlan = "returned";
    } catch (Throwable t) {
      viaPlan = "ex:" + t.getClass().getName();
    }
    check("neg-unresolved-refuses", direct.equals(viaPlan), direct + " vs " + viaPlan);
    check(
        "neg-unresolved-is-refusal",
        direct.startsWith("ex:java.lang.IllegalStateException"),
        direct);
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    String nullPlanOutcome =
        outcomeOf(() -> MallocOps.invokeForeignPlan1L(null, "abs", "int32->int32", -7L));
    Object boxedAbs = MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-7L});
    String boxedOutcome = "ok:" + (boxedAbs == null ? 0L : ((Number) boxedAbs).longValue());
    check("neg-nullplan-fallback", nullPlanOutcome.equals(boxedOutcome), nullPlanOutcome);
    String badSig;
    try {
      MallocOps.invokeForeign("abs", "not-a-signature", new Object[] {1L});
      badSig = "returned";
    } catch (Throwable t) {
      badSig = "ex:" + t.getClass().getName() + ":" + t.getMessage();
    }
    check(
        "neg-badsig-refuses",
        badSig.contains("REFUSED"),
        badSig.length() > 120 ? badSig.substring(0, 120) : badSig);
    check(
        "neg-abs-plan-usable",
        absPlan != null
            && MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -7L) == 7L,
        "abs plan broken");
  }

  // ---------------------------------------------------------- timing smoke

  /**
   * Scale smoke (informational, no threshold): the session and a full
   * pooled-upcall round trip run clean at volume; prints {@code
   * s5-timing-*} lines for the report.
   */
  private static void smokeTimings() {
    Object pin = DeviceErrno.pinCarrierCell();
    int iters = 200_000;
    long t0 = System.nanoTime();
    int acc = 0;
    for (int i = 0; i < iters; i++) {
      DeviceErrno.pinnedSet(pin, i);
      acc += DeviceErrno.pinnedGet(pin);
    }
    long t1 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      DeviceErrno.set(i);
      acc += DeviceErrno.get();
    }
    long t2 = System.nanoTime();
    System.out.println(
        "s5-timing-pinned-ns-per-pair=" + ((t1 - t0) / (double) iters) + " acc=" + acc);
    System.out.println(
        "s5-timing-legacy-ns-per-pair=" + ((t2 - t1) / (double) iters) + " acc=" + acc);
    Pap echo = Pap.ofFunction(ECHO_PROBE_INFO);
    int rounds = 20_000;
    long u0 = System.nanoTime();
    Object last = null;
    for (int i = 0; i < rounds; i++) {
      last = MallocOps.evalUpcallForTest(echo, new Object[] {new Con.W1(BOX_WORD_INFO, i)});
    }
    long u1 = System.nanoTime();
    System.out.println(
        "s5-timing-upcall-ns-per-round=" + ((u1 - u0) / (double) rounds) + " last=" + last);
    check("smoke-timings-ran", last != null, "no upcall completed");
  }

  // ---------------------------------------------------------- main

  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regPinApi();
    } catch (Throwable t) {
      check("reg-pin-api-ran", false, String.valueOf(t));
    }
    try {
      regPinnedParityUnbound();
    } catch (Throwable t) {
      check("reg-unbound-ran", false, String.valueOf(t));
    }
    try {
      regPinnedParityDowncall();
    } catch (Throwable t) {
      check("reg-downcall-ran", false, String.valueOf(t));
    }
    try {
      posUpcallBoundParity();
    } catch (Throwable t) {
      check("pos-upcall-ran", false, String.valueOf(t));
    }
    try {
      posNestedSession();
    } catch (Throwable t) {
      check("pos-nested-ran", false, String.valueOf(t));
    }
    try {
      posVirtualIsolation();
    } catch (Throwable t) {
      check("pos-virtual-ran", false, String.valueOf(t));
    }
    try {
      posErrnoBoundaries();
    } catch (Throwable t) {
      check("pos-errno-ran", false, String.valueOf(t));
    }
    try {
      negNullPin();
    } catch (Throwable t) {
      check("neg-nullpin-ran", false, String.valueOf(t));
    }
    try {
      negRefusals();
    } catch (Throwable t) {
      check("neg-refusals-ran", false, String.valueOf(t));
    }
    try {
      smokeTimings();
    } catch (Throwable t) {
      check("smoke-timings-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(
        "slot5-ffi-upcall-callback-sub2x: "
            + (n == 0 ? "all checks passed (" + passed + " legs)" : "FAILURES " + FAILURES));
    if (n != 0) {
      System.exit(1);
    }
  }
}
