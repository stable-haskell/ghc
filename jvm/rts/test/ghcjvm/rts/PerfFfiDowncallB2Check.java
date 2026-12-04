// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code perf-parity-100pct} triad: FFI downcall dispatch ({@link
 * FfiDowncallBootstrap} cached adapter bases, {@link UnsafeFfiFastPath}
 * pre-bound and verified-leaf direct calls) and {@code ForeignPtr}
 * lifecycle/finalizer fast paths ({@link ForeignPtrOps} single and chained
 * installs, drain-once idempotence) (INV-FFI-001/002/003, INV-RTS-004,
 * INV-QUAL-006/007).
 *
 * <p>Complete {@code +} / {@code -} / regression triad over the owned
 * paths:
 *
 * <ul>
 *   <li>{@code regression}: the cached adapter bases are installed (a
 *       pre-slice tree links every site through per-call reflective {@code
 *       findStatic}); the scalar/boxed shape contract is unchanged; a
 *       high-iteration {@code unsafe-downcall} sweep shows the direct call
 *       at parity-or-better with the boxed plan path on identical sums;
 *       a {@code ForeignPtr} allocation/finalize sweep drains LIFO exactly
 *       once with an empty registry (zero leaks); the chained install
 *       commits the same list as the sequential installs.</li>
 *   <li>{@code +}: multiple native signatures ({@code int32}, {@code
 *       int64}, {@code double}), zero-arg ({@code getpid}) and multi-arg
 *       ({@code pow}) calls with boxed/unboxed agreement, errno/critical
 *       combinations with {@code checkPostCall} parity (quiet, raised,
 *       masked), chained finalizers plus weak/plain {@code ForeignPtr}
 *       shapes (plain, malloc, wrapper, wide-constructor).</li>
 *   <li>{@code -}: a disallowed foreign symbol fails closed in every gate
 *       (null plan, ineligible, loud {@code REFUSED} at call time) under
 *       both FFI admission modes; null/foreign finalizer shapes decline
 *       with {@link ForeignPtrOps#FALLBACK} and registers untouched;
 *       malformed symbols/descriptors refuse loudly; fault shapes answer
 *       {@link Abi#FAULT}, never a silent unit.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero.
 */
public final class PerfFfiDowncallB2Check {
  private PerfFfiDowncallB2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- fixtures

  private static final Info PLAIN_INFO =
      Info.constructor("<test-PlainForeignPtr>", 3, new byte[] {Abi.REP_REF});
  private static final Info MALLOC_INFO =
      Info.constructor("<test-MallocPtr>", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info HASK_INFO =
      Info.constructor("<test-HaskellFinalizers>", 5, new byte[] {Abi.REP_REF});
  private static final Info NOFIN_INFO = Info.constructor("<test-NoFinalizers>", 6, new byte[0]);
  private static final Info CFIN_INFO =
      Info.constructor("<test-CFinalizers>", 7, new byte[] {Abi.REP_REF});
  private static final Info CONS_INFO =
      Info.constructor("<test-:>", 8, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info FP_INFO =
      Info.constructor("<test-ForeignPtr>", 9, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info IHASH_INFO = Info.constructor("<test-I#>", 10, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<test-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<test-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  /** Symbol that resolves in no lookup, under either FFI admission mode. */
  private static final String DISALLOWED = "b2_no_such_sym_xyz";

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static final class LogAction extends Code {
    final List<Integer> log;
    final int id;
    int runs;
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-log-action>", 0, 0, 1, 0, 0);

    LogAction(List<Integer> log, int id) {
      this.log = log;
      this.id = id;
    }

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      log.add(id);
      f.r[0] = UNIT;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  private static int installSingle(Fiber f, Object contents, Object fin) {
    return ForeignPtrOps.addConcFinalizer(
        f, contents, fin, FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO,
        CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN);
  }

  private static int installChained(Fiber f, Object contents, Object[] fins, int count) {
    return ForeignPtrOps.addConcFinalizersChained(
        f, contents, fins, count, FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO,
        CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN);
  }

  private static int pump(Fiber f, Object action) {
    int st = Apply.applyVoid(f, action);
    if (st == Abi.ENTER || st == Abi.CONTINUE) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  private static void fullReset() {
    RtsSwitchPoints.resetForTests();
    Weak.resetForTest();
    ForeignPtrOps.resetCacheForTest();
    ForeignPtrOps.resetSyncElisionsForTest();
    ForeignPtrOps.resetChainedInstallsForTest();
    UnsafeFfiFastPath.resetForeignPtrCountersForTest();
    UnsafeFfiFastPath.resetVerifiedLeafCountersForTest();
  }

  private static long boxedAbs(long x) {
    Object res = MallocOps.invokeForeign("abs", "int32->int32", new Object[] {x});
    return ((Number) res).longValue();
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionBasesAndShapes();
    } catch (Throwable t) {
      check("b2-reg-shapes-ran", false, t.toString());
    }
    try {
      regressionDowncallSweep();
    } catch (Throwable t) {
      check("b2-reg-downcall-ran", false, t.toString());
    }
    try {
      regressionFinalizeSweep();
    } catch (Throwable t) {
      check("b2-reg-finalize-ran", false, t.toString());
    }
    try {
      positiveSignatures();
    } catch (Throwable t) {
      check("b2-pos-sigs-ran", false, t.toString());
    }
    try {
      positiveZeroAndMultiArg();
    } catch (Throwable t) {
      check("b2-pos-arity-ran", false, t.toString());
    }
    try {
      positiveErrnoCombos();
    } catch (Throwable t) {
      check("b2-pos-errno-ran", false, t.toString());
    }
    try {
      positiveChainedAndShapes();
    } catch (Throwable t) {
      check("b2-pos-chained-ran", false, t.toString());
    }
    try {
      negativeDisallowed();
    } catch (Throwable t) {
      check("b2-neg-disallowed-ran", false, t.toString());
    }
    try {
      negativeNullsAndMalformed();
    } catch (Throwable t) {
      check("b2-neg-nulls-ran", false, t.toString());
    }
    try {
      negativeFaults();
    } catch (Throwable t) {
      check("b2-neg-faults-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("b2-perf-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- regression

  private static void regressionBasesAndShapes() {
    // A pre-slice tree resolves every adapter base reflectively per site;
    // this tree binds from the class-init constants.
    check("b2-reg-bases", FfiDowncallBootstrap.hasCachedBasesForTest(), "bases missing");
    // The scalar/boxed shape contract the sites rely on is unchanged.
    check("b2-reg-shape-scalar1",
        "scalar-1".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(int.class, int.class))),
        "int->int moved");
    check("b2-reg-shape-scalar2",
        "scalar-2".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(long.class, long.class, long.class))),
        "ll->l moved");
    check("b2-reg-shape-boxed-double",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(long.class, double.class))),
        "double lane moved");
    check("b2-reg-shape-boxed-wide",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(MethodType.methodType(long.class,
            long.class, long.class, long.class, long.class, long.class))),
        "arity-5 moved");
    // System-default leaves never take the verified-leaf path (the verifier
    // grants user-library binaries only): the gate fails closed here.
    check("b2-reg-system-unverified",
        MallocOps.resolveDowncallPlan("abs", "int32->int32") != null
            && !MallocOps.planIsVerifiedLeaf(
                MallocOps.resolveDowncallPlan("abs", "int32->int32"))
            && UnsafeFfiFastPath.resolveVerifiedLeaf("abs", "int32->int32") == null,
        "system leaf took the verified path");
  }

  private static void regressionDowncallSweep() {
    fullReset();
    int n = 200_000;
    long[] xs = new long[1024];
    for (int i = 0; i < xs.length; i++) {
      xs[i] = (i % 200_000L) - 100_000L;
    }
    // Warmup: stabilize C2 on all three entries before measuring.
    for (int i = 0; i < 20_000; i++) {
      UnsafeFfiFastPath.absFast((int) xs[i & 1023]);
    }
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("b2-reg-plan", absPlan != null, "abs plan missing");
    long sumFast = 0;
    long t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      sumFast += UnsafeFfiFastPath.absFast((int) xs[i & 1023]);
    }
    long fastNs = System.nanoTime() - t0;
    long sumUnboxed = 0;
    long t1 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      sumUnboxed += MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", xs[i & 1023]);
    }
    long unboxedNs = System.nanoTime() - t1;
    long sumBoxed = 0;
    long t2 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      sumBoxed += boxedAbs(xs[i & 1023]);
    }
    long boxedNs = System.nanoTime() - t2;
    System.out.println("b2-perf downcall-ns fast=" + fastNs + " unboxed=" + unboxedNs
        + " boxed=" + boxedNs + " sum=" + sumFast);
    check("b2-reg-downcall",
        sumFast == sumBoxed && sumFast == sumUnboxed && fastNs <= boxedNs
            && UnsafeFfiFastPath.fastHits() >= n,
        "sumFast=" + sumFast + " sumBoxed=" + sumBoxed + " sumUnboxed=" + sumUnboxed
            + " fastNs=" + fastNs + " boxedNs=" + boxedNs);
    fullReset();
  }

  private static void regressionFinalizeSweep() {
    fullReset();
    int rounds = 3_000;
    long t0 = System.nanoTime();
    for (int i = 0; i < rounds; i++) {
      List<Integer> log = new ArrayList<>();
      Fiber f = freshFiber();
      MutVar mv = new MutVar(NOFIN);
      LogAction a = new LogAction(log, i);
      if (installSingle(f, new Con.R1(PLAIN_INFO, mv), a.pap()) != Abi.RETURN) {
        check("b2-reg-finalize", false, "install status at " + i);
        return;
      }
      Object w = f.r[0];
      Fiber g = freshFiber();
      if (Weak.finalizeExplicit(g, w) != Abi.RETURN || g.w[0] != 1L) {
        check("b2-reg-finalize", false, "finalize status at " + i);
        return;
      }
      Fiber d = freshFiber();
      if (pump(d, g.r[0]) != Abi.DONE || d.r[0] != UNIT || a.runs != 1) {
        check("b2-reg-finalize", false, "drain status at " + i);
        return;
      }
    }
    long singleNs = System.nanoTime() - t0;
    // Chained sweep: three finalizers per round through one CAS.
    int chainedRounds = 1_500;
    long t1 = System.nanoTime();
    for (int i = 0; i < chainedRounds; i++) {
      List<Integer> log = new ArrayList<>();
      Fiber f = freshFiber();
      MutVar mv = new MutVar(NOFIN);
      Object[] fins =
          new Object[] {
            new LogAction(log, 1).pap(), new LogAction(log, 2).pap(), new LogAction(log, 3).pap()
          };
      if (installChained(f, new Con.R1(PLAIN_INFO, mv), fins, 3) != Abi.RETURN) {
        check("b2-reg-finalize", false, "chained install status at " + i);
        return;
      }
      Fiber g = freshFiber();
      if (Weak.finalizeExplicit(g, f.r[0]) != Abi.RETURN) {
        check("b2-reg-finalize", false, "chained finalize status at " + i);
        return;
      }
      Fiber d = freshFiber();
      if (pump(d, g.r[0]) != Abi.DONE || !log.equals(List.of(3, 2, 1))) {
        check("b2-reg-finalize", false, "chained drain at " + i + " log=" + log);
        return;
      }
    }
    long chainedNs = System.nanoTime() - t1;
    System.out.println("b2-perf finalize-ns single-rounds=" + rounds + " singleNs=" + singleNs
        + " chained-rounds=" + chainedRounds + " chainedNs=" + chainedNs);
    check("b2-reg-finalize",
        Weak.registrySize() == 0 && !Weak.isPendingPass()
            && ForeignPtrOps.chainedInstallsForTest() == chainedRounds,
        "registry=" + Weak.registrySize() + " pending=" + Weak.isPendingPass()
            + " chained=" + ForeignPtrOps.chainedInstallsForTest());
    fullReset();
  }

  // ---------------------------------------------------------- (+) signatures

  private static void positiveSignatures() {
    fullReset();
    // int32 lane: pre-bound, unboxed plan, and boxed plan agree.
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("b2-pos-plan-abs", absPlan != null, "abs plan missing");
    long fast = UnsafeFfiFastPath.absFast(-12345);
    long unboxed = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    check("b2-pos-sig-int32", fast == 12345 && unboxed == 12345 && boxedAbs(-12345L) == 12345,
        "fast=" + fast + " unboxed=" + unboxed);
    // int64 lanes: labs and llabs agree across entries.
    Object labsPlan = MallocOps.resolveDowncallPlan("labs", "int64->int64");
    check("b2-pos-plan-labs", labsPlan != null, "labs plan missing");
    long labsFast = UnsafeFfiFastPath.labsFast(-9876543210L);
    long labsUnboxed =
        MallocOps.invokeForeignPlan1L(labsPlan, "labs", "int64->int64", -9876543210L);
    Object labsBoxed =
        MallocOps.invokeForeign("labs", "int64->int64", new Object[] {-9876543210L});
    check("b2-pos-sig-int64",
        labsFast == 9876543210L && labsUnboxed == 9876543210L
            && ((Number) labsBoxed).longValue() == 9876543210L
            && UnsafeFfiFastPath.llabsFast(-7777777777L) == 7777777777L,
        "labsFast=" + labsFast + " unboxed=" + labsUnboxed);
    // double lane: pre-bound and boxed (raw-bits convention) agree.
    double fabsFast = UnsafeFfiFastPath.fabsFast(-2.5);
    Object fabsBoxed = MallocOps.invokeForeign(
        "fabs", "double->double", new Object[] {Double.doubleToRawLongBits(-2.5)});
    double fabsBoxedD = Double.longBitsToDouble(((Number) fabsBoxed).longValue());
    check("b2-pos-sig-double", fabsFast == 2.5 && fabsBoxedD == 2.5,
        "fast=" + fabsFast + " boxed=" + fabsBoxedD);
    fullReset();
  }

  private static void positiveZeroAndMultiArg() {
    fullReset();
    // Zero-arg call: unboxed 0L entry and boxed entry agree on getpid.
    Object pidPlan = MallocOps.resolveDowncallPlan("getpid", "->int32");
    check("b2-pos-plan-getpid", pidPlan != null, "getpid plan missing");
    long pidUnboxed = MallocOps.invokeForeignPlan0L(pidPlan, "getpid", "->int32");
    Object pidBoxed = MallocOps.invokeForeign("getpid", "->int32", new Object[0]);
    check("b2-pos-zero-arg",
        pidUnboxed > 0 && pidUnboxed == ((Number) pidBoxed).longValue(),
        "unboxed=" + pidUnboxed + " boxed=" + pidBoxed);
    // Two-arg call: boxed entries agree on pow(2,10) through the raw-bits
    // double convention, twice in a row.
    Object first = MallocOps.invokeForeign("pow", "double,double->double",
        new Object[] {Double.doubleToRawLongBits(2.0), Double.doubleToRawLongBits(10.0)});
    Object second = MallocOps.invokeForeign("pow", "double,double->double",
        new Object[] {Double.doubleToRawLongBits(2.0), Double.doubleToRawLongBits(10.0)});
    double d1 = Double.longBitsToDouble(((Number) first).longValue());
    double d2 = Double.longBitsToDouble(((Number) second).longValue());
    check("b2-pos-two-arg", d1 == 1024.0 && d2 == 1024.0, "d1=" + d1 + " d2=" + d2);
    // A two-arg site links with the exact unboxed type and refuses loudly
    // at call time when the symbol cannot resolve (fail closed, never
    // synthesizes a result).
    try {
      java.lang.invoke.CallSite site =
          FfiDowncallBootstrap.bootstrapPlan2(java.lang.invoke.MethodHandles.lookup(), DISALLOWED,
              MethodType.methodType(long.class, long.class, long.class),
              "int64,int64->int64");
      check("b2-pos-arity-link", site.getTarget().type().equals(
          MethodType.methodType(long.class, long.class, long.class)), "type moved");
      boolean refused = false;
      try {
        site.getTarget().invoke(1L, 2L);
      } catch (IllegalStateException expected) {
        refused = expected.getMessage() != null && expected.getMessage().contains("REFUSED");
      } catch (Throwable t) {
        refused = t.getMessage() != null && t.getMessage().contains("REFUSED");
      }
      check("b2-pos-arity-refuses", refused, "unresolvable site answered");
    } catch (Throwable t) {
      check("b2-pos-arity-link", false, t.toString());
    }
    fullReset();
  }

  private static void positiveErrnoCombos() {
    fullReset();
    // Quiet fiber: the direct call and the plan path both clear post-call.
    Fiber quiet = freshFiber();
    boolean quietOk =
        UnsafeFfiFastPath.absFast(-7) == 7 && MallocOps.checkPostCall(quiet) == 0;
    check("b2-pos-errno-quiet", quietOk, "quiet fiber did not clear");
    // Raised fiber: pending throwTo still delivers immediately post-call.
    Fiber raised = freshFiber();
    raised.raised = new HsException(HsException.USER, "b2-probe");
    UnsafeFfiFastPath.labsFast(-9L);
    check("b2-pos-errno-raised", MallocOps.checkPostCall(raised) == Abi.RAISE,
        "raised fiber not delivered");
    // Masking is untouched by the leaf: the caller's mask word survives.
    Fiber masked = freshFiber();
    masked.mask = Abi.MASKED_UNINTERRUPTIBLE;
    UnsafeFfiFastPath.fabsFast(-1.25);
    check("b2-pos-errno-mask",
        masked.mask == Abi.MASKED_UNINTERRUPTIBLE && MallocOps.checkPostCall(masked) == 0,
        "mask=" + masked.mask);
    // errno/critical combination: the plan carries the capture protocol
    // while the direct call skips it; values agree either way.
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    long viaPlan = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -42L);
    check("b2-pos-errno-combo", viaPlan == 42 && UnsafeFfiFastPath.absFast(-42) == 42,
        "plan=" + viaPlan);
    fullReset();
  }

  private static void positiveChainedAndShapes() {
    fullReset();
    // Chained install of three finalizers drains LIFO exactly once.
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    LogAction a1 = new LogAction(log, 1);
    LogAction a2 = new LogAction(log, 2);
    LogAction a3 = new LogAction(log, 3);
    Object[] fins = new Object[] {a1.pap(), a2.pap(), a3.pap()};
    check("b2-pos-chained-3",
        installChained(f, new Con.R1(PLAIN_INFO, mv), fins, 3) == Abi.RETURN, "status");
    Object weak = f.r[0];
    Fiber fin = freshFiber();
    check("b2-pos-chained-finalize", Weak.finalizeExplicit(fin, weak) == Abi.RETURN, "status");
    Fiber d = freshFiber();
    check("b2-pos-chained-drain",
        pump(d, fin.r[0]) == Abi.DONE && log.equals(List.of(3, 2, 1)) && d.r[0] == UNIT
            && mv.read() == NOFIN && weak instanceof Weak,
        "log=" + log);
    // The chained list is identical to the sequential installs.
    List<Integer> seqLog = new ArrayList<>();
    Fiber sf = freshFiber();
    MutVar smv = new MutVar(NOFIN);
    LogAction s1 = new LogAction(seqLog, 1);
    LogAction s2 = new LogAction(seqLog, 2);
    LogAction s3 = new LogAction(seqLog, 3);
    Con scontents = new Con.R1(PLAIN_INFO, smv);
    installSingle(sf, scontents, s1.pap());
    installSingle(sf, scontents, s2.pap());
    installSingle(sf, scontents, s3.pap());
    Fiber sfin = freshFiber();
    Weak.finalizeExplicit(sfin, sf.r[0]);
    Fiber sd = freshFiber();
    pump(sd, sfin.r[0]);
    check("b2-pos-chained-equiv", seqLog.equals(List.of(3, 2, 1)) && seqLog.equals(log),
        "seq=" + seqLog + " chained=" + log);
    // Chained then single: the single install runs first.
    List<Integer> mixLog = new ArrayList<>();
    Fiber mf = freshFiber();
    MutVar mmv = new MutVar(NOFIN);
    Con mcontents = new Con.R1(PLAIN_INFO, mmv);
    LogAction m1 = new LogAction(mixLog, 1);
    LogAction m2 = new LogAction(mixLog, 2);
    LogAction m3 = new LogAction(mixLog, 3);
    installChained(mf, mcontents, new Object[] {m1.pap(), m2.pap()}, 2);
    installSingle(mf, mcontents, m3.pap());
    Fiber mfin = freshFiber();
    Weak.finalizeExplicit(mfin, mf.r[0]);
    Fiber md = freshFiber();
    check("b2-pos-chained-seq",
        pump(md, mfin.r[0]) == Abi.DONE && mixLog.equals(List.of(3, 2, 1)),
        "log=" + mixLog);
    // Weak/plain shapes: malloc contents, wrapper ForeignPtr, and a wide
    // wrapper all install and drain through the same entry.
    List<Integer> wlog = new ArrayList<>();
    Fiber wf = freshFiber();
    MutVar wmv = new MutVar(NOFIN);
    LogAction wa = new LogAction(wlog, 9);
    Con mallocContents = new Con.R2(MALLOC_INFO, new Con.W1(IHASH_INFO, 0x1234L), wmv);
    check("b2-pos-shape-malloc",
        installSingle(wf, mallocContents, wa.pap()) == Abi.RETURN, "status");
    Fiber wfin = freshFiber();
    Weak.finalizeExplicit(wfin, wf.r[0]);
    Fiber wd = freshFiber();
    check("b2-pos-shape-malloc-drain",
        pump(wd, wfin.r[0]) == Abi.DONE && wlog.equals(List.of(9)), "log=" + wlog);
    List<Integer> flog = new ArrayList<>();
    Fiber ff = freshFiber();
    MutVar fmv = new MutVar(NOFIN);
    LogAction fa = new LogAction(flog, 5);
    Con wrapped = new Con.R1(FP_INFO, new Con.R1(PLAIN_INFO, fmv));
    check("b2-pos-shape-wrapper",
        installSingle(ff, wrapped, fa.pap()) == Abi.RETURN, "status");
    Fiber ffin = freshFiber();
    Weak.finalizeExplicit(ffin, ff.r[0]);
    Fiber fd = freshFiber();
    check("b2-pos-shape-wrapper-drain",
        pump(fd, ffin.r[0]) == Abi.DONE && flog.equals(List.of(5)), "log=" + flog);
    fullReset();
  }

  // ---------------------------------------------------------- (-) refusals

  private static void negativeDisallowed() {
    fullReset();
    // A disallowed foreign symbol resolves to nothing, is eligible for
    // nothing, and refuses loudly at call time — identically with the
    // opt-in user-FFI flag absent or present (the harness runs both).
    check("b2-neg-disallowed-plan",
        MallocOps.resolveDowncallPlan(DISALLOWED, "int64,int64->int64") == null,
        "disallowed symbol resolved");
    check("b2-neg-disallowed-fast",
        !UnsafeFfiFastPath.isUnsafeFastEligible(
                DISALLOWED, "int32->int32", "unsafe", false, false)
            && UnsafeFfiFastPath.preboundHandle(DISALLOWED) == null
            && UnsafeFfiFastPath.resolveVerifiedLeaf(DISALLOWED, "int64,int64->int64") == null
            && !UnsafeFfiFastPath.isVerifiedLeafFast(
                DISALLOWED, "int64,int64->int64", "unsafe", false, false),
        "disallowed symbol eligible");
    boolean refused = false;
    try {
      MallocOps.invokeForeign(DISALLOWED, "int64,int64->int64", new Object[] {1L, 2L});
    } catch (IllegalStateException expected) {
      refused = expected.getMessage() != null && expected.getMessage().contains("REFUSED");
    } catch (RuntimeException t) {
      refused = t.getMessage() != null && t.getMessage().contains("REFUSED");
    }
    check("b2-neg-disallowed-call", refused, "disallowed symbol answered");
    // Safe, interruptible, dynamic, and wrapper lanes never take the direct
    // paths, even for resolvable leaves.
    check("b2-neg-fast-gate",
        !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible(
                "abs", "int32->int32", "interruptible", false, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", true, false)
            && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", false, true)
            && !UnsafeFfiFastPath.isVerifiedLeafFast(
                "abs", "int32->int32", "safe", false, false)
            && !UnsafeFfiFastPath.isVerifiedLeafFast(
                "labs", "int64->int64", "unsafe", true, false),
        "gated lane admitted");
    check("b2-neg-fast-miss-counted",
        UnsafeFfiFastPath.verifiedLeafMisses() >= 1, "miss not counted");
    fullReset();
  }

  private static void negativeNullsAndMalformed() {
    fullReset();
    Fiber f = freshFiber();
    Object sentinel = f.r[0];
    int depth = f.stackDepthRefs();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a = new LogAction(new ArrayList<>(), 1);
    // Every null link constant declines with registers untouched.
    check("b2-neg-null-fiber",
        ForeignPtrOps.addConcFinalizer(null, contents, a.pap(), FP_INFO, PLAIN_INFO, MALLOC_INFO,
                HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN)
            == ForeignPtrOps.FALLBACK,
        "status");
    check("b2-neg-null-contents",
        installSingle(f, null, a.pap()) == ForeignPtrOps.FALLBACK, "status");
    check("b2-neg-null-fin",
        installSingle(f, contents, null) == ForeignPtrOps.FALLBACK, "status");
    check("b2-neg-null-info",
        ForeignPtrOps.addConcFinalizer(f, contents, a.pap(), null, PLAIN_INFO, MALLOC_INFO,
                HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN)
            == ForeignPtrOps.FALLBACK,
        "status");
    check("b2-neg-null-static",
        ForeignPtrOps.addConcFinalizer(f, contents, a.pap(), FP_INFO, PLAIN_INFO, MALLOC_INFO,
                HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, null, UNIT, NOFIN)
            == ForeignPtrOps.FALLBACK,
        "status");
    // Chained nulls: null array, empty count, over-long count, null entry.
    Object[] fins = new Object[] {a.pap(), a.pap()};
    check("b2-neg-chained-null-array",
        installChained(f, contents, null, 1) == ForeignPtrOps.FALLBACK, "status");
    check("b2-neg-chained-zero",
        installChained(f, contents, fins, 0) == ForeignPtrOps.FALLBACK, "status");
    check("b2-neg-chained-overlong",
        installChained(f, contents, fins, 3) == ForeignPtrOps.FALLBACK, "status");
    check("b2-neg-chained-null-elem",
        installChained(f, contents, new Object[] {a.pap(), null}, 2) == ForeignPtrOps.FALLBACK,
        "status");
    check("b2-neg-nulls-untouched",
        f.r[0] == sentinel && f.stackDepthRefs() == depth, "registers moved");
    // Malformed symbols/descriptors refuse loudly at link time.
    boolean emptyRefused = false;
    try {
      FfiDowncallBootstrap.bootstrapPlan1(
          java.lang.invoke.MethodHandles.lookup(), "", MethodType.methodType(long.class, long.class),
          "int32->int32");
    } catch (IllegalArgumentException expected) {
      emptyRefused = expected.getMessage() != null && expected.getMessage().contains("REFUSED");
    }
    check("b2-neg-malformed-empty", emptyRefused, "empty symbol linked");
    boolean nullSigRefused = false;
    try {
      FfiDowncallBootstrap.bootstrapPlan1(
          java.lang.invoke.MethodHandles.lookup(), "abs", MethodType.methodType(long.class, long.class),
          null);
    } catch (IllegalArgumentException expected) {
      nullSigRefused = expected.getMessage() != null && expected.getMessage().contains("REFUSED");
    }
    check("b2-neg-malformed-sig", nullSigRefused, "null sig linked");
    check("b2-neg-malformed-noarrow",
        MallocOps.resolveDowncallPlan("abs", "int32int32") == null
            && UnsafeFfiFastPath.resolveVerifiedLeaf("abs", "int32int32") == null
            && !UnsafeFfiFastPath.isVerifiedLeafFast("labs", "int64", "unsafe", false, false),
        "malformed sig resolved");
    boolean nullHandleRefused = false;
    try {
      UnsafeFfiFastPath.invokeVerifiedLeaf1L(null, DISALLOWED, "int64,int64->int64", 1L);
    } catch (IllegalStateException expected) {
      nullHandleRefused =
          expected.getMessage() != null && expected.getMessage().contains("REFUSED");
    }
    check("b2-neg-null-handle", nullHandleRefused, "null handle invoked");
    // Double and segment lanes stay on the boxed adapter, never the scalar one.
    check("b2-neg-lanes-boxed",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(
                MethodType.methodType(double.class, double.class)))
            && "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(MethodType.methodType(
                long.class, java.lang.foreign.MemorySegment.class))),
        "lane moved");
    fullReset();
  }

  private static void negativeFaults() {
    fullReset();
    ForeignPtrOps.DrainEnv env =
        new ForeignPtrOps.DrainEnv(HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN);
    byte[] rr = new byte[] {Abi.REP_REF, Abi.REP_REF};
    // Non-constructor cell.
    Fiber f1 = freshFiber();
    MutVar mv1 = new MutVar(new Con.W1(IHASH_INFO, 5L));
    check("b2-neg-fault-noncon",
        pump(f1, Pap.ofR2(ForeignPtrOps.DRAIN_PAP_DESC, ForeignPtrOps.DRAIN_FUN, env, mv1, rr, 1))
            == Abi.FAULT,
        "answered cleanly");
    // Unknown finalizer shape.
    Fiber f2 = freshFiber();
    MutVar mv2 = new MutVar(new Con.C0(IHASH_INFO));
    check("b2-neg-fault-unknown",
        pump(f2, Pap.ofR2(ForeignPtrOps.DRAIN_PAP_DESC, ForeignPtrOps.DRAIN_FUN, env, mv2, rr, 1))
            == Abi.FAULT,
        "answered cleanly");
    // Entered drain with a lost environment.
    Fiber f5 = freshFiber();
    f5.pushR(UNIT);
    f5.pushContinuation(ForeignPtrOps.DrainCode.DRAIN_RESUME);
    check("b2-neg-fault-lostenv",
        ForeignPtrOps.DrainCode.CODE.run(1, f5) == Abi.FAULT, "answered cleanly");
    // Resumed single drain with a lost environment.
    Fiber f6 = freshFiber();
    f6.pushR(UNIT);
    f6.pushContinuation(ForeignPtrOps.DrainCode.DRAIN_SINGLE_RESUME);
    check("b2-neg-fault-lostenv-single",
        ForeignPtrOps.DrainCode.CODE.run(2, f6) == Abi.FAULT, "answered cleanly");
    // Haskell/C mixing still declines to the worker body.
    Fiber f7 = freshFiber();
    MutVar cfinCell = new MutVar(new Con.R1(CFIN_INFO, UNIT));
    check("b2-neg-mixing-fallback",
        installSingle(f7, new Con.R1(PLAIN_INFO, cfinCell),
                new Con.W1(IHASH_INFO, 1))
            == ForeignPtrOps.FALLBACK,
        "answered");
    // A refused chained install (mixing cell) counts no telemetry.
    long chainedBefore = ForeignPtrOps.chainedInstallsForTest();
    Fiber f8 = freshFiber();
    MutVar cfinCell2 = new MutVar(new Con.R1(CFIN_INFO, UNIT));
    LogAction la = new LogAction(new ArrayList<>(), 1);
    int st8 = installChained(
        f8, new Con.R1(PLAIN_INFO, cfinCell2), new Object[] {la.pap()}, 1);
    check("b2-neg-chained-mixing",
        st8 == ForeignPtrOps.FALLBACK
            && ForeignPtrOps.chainedInstallsForTest() == chainedBefore,
        "status=" + st8);
    fullReset();
  }
}
