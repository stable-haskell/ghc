// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code perf-parity-100pct} triad: B3 FFI downcall dispatch and lease
 * fast paths ({@link FfiDowncallBootstrap} cached-base unboxed linkage,
 * {@link UnsafeFfiFastPath} verified-leaf cache invalidation, the
 * monitor-guarded in-segment {@link NativeOpLease} pin count, and the shared
 * {@link ForeignPtrOps} install-arg prologue) (INV-FFI-001/002/003,
 * INV-HEAP-002, INV-QUAL-006/007).
 *
 * <p>Complete {@code +} / {@code -} / regression triad over the owned
 * paths:
 *
 * <ul>
 *   <li>{@code regression}: the cached unboxed bases serve every long-lane
 *       arity with no per-site reflective lookup (the old tree resolves
 *       {@code findStatic} per site); the C2 {@code <= 325B} inline budget
 *       holds on the rewritten entries (the old {@code unboxedAdapterFor}
 *       and chained-install entries exceed it); a shadowing library flushes
 *       the verified-leaf cache so no stale handle survives (the old tree
 *       keeps serving the shadowed binary's handle).</li>
 *   <li>{@code +}: linked {@code (long)long} and {@code (int)int} sites
 *       agree with the boxed plan path; the in-segment pin count shares one
 *       counter across span leases with idempotent release; single and
 *       chained installs drain LIFO exactly once; the leaf/shadow/restore
 *       sequence answers the live binary's value at every step.</li>
 *   <li>{@code -}: non-long lanes, malformed sites, and disallowed symbols
 *       fail closed in every gate; lease overflows, closed owners, and the
 *       int32 lane refuse loudly; null/overlong/empty install shapes decline
 *       with {@link ForeignPtrOps#FALLBACK} and registers untouched; a
 *       shadowed leaf resolves to {@code null}, never a stale handle.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class PerfFfiDowncallB3Check {
  private PerfFfiDowncallB3Check() {}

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
  private static final String DISALLOWED = "b3_no_such_sym_xyz";

  /** C2 {@code FreqInlineSize}: hot entries above this never inline. */
  private static final int FREQ_INLINE_SIZE = 325;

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
    UnsafeFfiFastPath.clearVerifiedLeafCache();
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionStaleShadow();
    } catch (Throwable t) {
      check("b3-stale-ran", false, String.valueOf(t));
    }
    try {
      regressionC2Budgets();
    } catch (Throwable t) {
      check("b3-reg-c2-ran", false, String.valueOf(t));
    }
    try {
      regressionCachedBases();
    } catch (Throwable t) {
      check("b3-reg-bases-ran", false, String.valueOf(t));
    }
    try {
      positiveBootstrapLinks();
    } catch (Throwable t) {
      check("b3-pos-links-ran", false, String.valueOf(t));
    }
    try {
      positiveLeaseCounter();
    } catch (Throwable t) {
      check("b3-pos-lease-ran", false, String.valueOf(t));
    }
    try {
      positiveInstallParity();
    } catch (Throwable t) {
      check("b3-pos-install-ran", false, String.valueOf(t));
    }
    try {
      negativeLanesAndMalformed();
    } catch (Throwable t) {
      check("b3-neg-lanes-ran", false, String.valueOf(t));
    }
    try {
      negativeLeaseAndInstall();
    } catch (Throwable t) {
      check("b3-neg-lease-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("b3-perf-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- regression: C2 budgets

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (java.io.InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static int c2Expect(Map<String, Integer> code, String prefix) {
    int found = -1;
    for (Map.Entry<String, Integer> e : code.entrySet()) {
      if (e.getKey().startsWith(prefix)) {
        check("b3-reg-c2-single-" + prefix.replace("(", ""), found < 0, "duplicate " + e.getKey());
        found = e.getValue();
      }
    }
    check("b3-reg-c2-present-" + prefix.replace("(", ""), found >= 0, "missing");
    return found;
  }

  private static void c2Pin(Map<String, Integer> code, String prefix, String label) {
    int got = c2Expect(code, prefix);
    System.out.println("b3-c2-" + label + "=" + got);
    check("b3-reg-c2-" + label, got >= 0 && got <= FREQ_INLINE_SIZE, "bytes=" + got);
  }

  private static void regressionC2Budgets() throws Exception {
    fullReset();
    Map<String, Integer> bootstrap = codeLengths(FfiDowncallBootstrap.class);
    Map<String, Integer> foreignPtr = codeLengths(ForeignPtrOps.class);
    Map<String, Integer> lease = codeLengths(NativeOpLease.class);
    // B3 rewrites: the old per-site reflective linkage (595B) and the old
    // chained entry (358B) both exceed the budget; the rewrites must hold it.
    c2Pin(bootstrap, "unboxedAdapterFor(", "unboxed");
    c2Pin(foreignPtr, "addConcFinalizer(L", "single");
    c2Pin(foreignPtr, "addConcFinalizersChained(", "chained");
    c2Pin(lease, "acquireCommon(", "acquire");
    c2Pin(lease, "release()V", "release");
    c2Pin(lease, "leasedCount(", "consult");
    // Budget parity: neighbors that were already inside must stay inside.
    c2Pin(bootstrap, "planSite(", "plansite");
    c2Pin(bootstrap, "scalarAdapter(", "scalar");
    c2Pin(foreignPtr, "sharedEnv(", "sharenv");
    c2Pin(foreignPtr, "resolveOldList(", "oldlist");
    fullReset();
  }

  // ---------------------------------------------------------- regression: cached bases

  private static void regressionCachedBases() {
    fullReset();
    // Every long-lane arity binds from a class-init constant: no reflective
    // lookup, no descriptor parsing, no MethodType allocation per site.
    for (int n = 0; n <= 6; n++) {
      MethodHandle base = FfiDowncallBootstrap.unboxedCachedBaseForTest(n);
      Class<?>[] params = new Class<?>[n + 3];
      params[0] = Object.class;
      params[1] = String.class;
      params[2] = String.class;
      java.util.Arrays.fill(params, 3, params.length, long.class);
      MethodType want = MethodType.methodType(long.class, params);
      check("b3-reg-base-" + n, base != null && base.type().equals(want),
          "base=" + (base == null ? "null" : base.type()));
    }
    check("b3-reg-base-below",
        FfiDowncallBootstrap.unboxedCachedBaseForTest(-1) == null, "below admitted");
    check("b3-reg-base-above",
        FfiDowncallBootstrap.unboxedCachedBaseForTest(7) == null, "above admitted");
    // The scalar/boxed shape contract the sites rely on is unchanged.
    check("b3-reg-shape-scalar1",
        "scalar-1".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(int.class, int.class))),
        "int->int moved");
    check("b3-reg-shape-boxed-arity7",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(MethodType.methodType(long.class,
            long.class, long.class, long.class, long.class, long.class, long.class, long.class))),
        "arity-7 moved");
    fullReset();
  }

  // ---------------------------------------------------------- (+) linked sites

  private static void positiveBootstrapLinks() throws Throwable {
    fullReset();
    // The (long)long labs site binds the cached-base unboxed path with the
    // exact boxed-plan errno and borrow semantics: values agree bit-for-bit.
    Object labsPlan = MallocOps.resolveDowncallPlan("labs", "int64->int64");
    check("b3-pos-plan-labs", labsPlan != null, "labs plan missing");
    java.lang.invoke.CallSite labsSite = FfiDowncallBootstrap.bootstrapPlan1(
        java.lang.invoke.MethodHandles.lookup(), "labs",
        MethodType.methodType(long.class, long.class), "int64->int64");
    check("b3-pos-link-labs",
        labsSite.getTarget().type().equals(MethodType.methodType(long.class, long.class)),
        "type=" + labsSite.getTarget().type());
    long linked = (long) labsSite.getTarget().invokeExact(-9876543210L);
    long unboxed =
        MallocOps.invokeForeignPlan1L(labsPlan, "labs", "int64->int64", -9876543210L);
    Object boxed = MallocOps.invokeForeign("labs", "int64->int64", new Object[] {-9876543210L});
    check("b3-pos-value-labs",
        linked == 9876543210L && unboxed == 9876543210L
            && ((Number) boxed).longValue() == 9876543210L,
        "linked=" + linked + " unboxed=" + unboxed + " boxed=" + boxed);
    // The (int)int abs site binds the cached scalar path with identical
    // conversions: 32-bit lanes agree bit-for-bit, including the sign edge.
    java.lang.invoke.CallSite absSite = FfiDowncallBootstrap.bootstrapPlan1(
        java.lang.invoke.MethodHandles.lookup(), "abs",
        MethodType.methodType(int.class, int.class), "int32->int32");
    int absLinked = (int) absSite.getTarget().invokeExact(-12345);
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    long absUnboxed = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    check("b3-pos-value-abs32",
        absLinked == 12345 && absUnboxed == 12345L, "linked=" + absLinked);
    int absMin = (int) absSite.getTarget().invokeExact(Integer.MIN_VALUE);
    check("b3-pos-value-absmin", absMin == Integer.MIN_VALUE, "min=" + absMin);
    fullReset();
  }

  // ---------------------------------------------------------- (+) lease counter

  private static void positiveLeaseCounter() {
    fullReset();
    // The pin lives in the segment itself: claim/drop/consult agree without
    // any registry map, and the messages match the retired registry errors.
    NativeSegment seg = new NativeSegment(32);
    try {
      check("b3-pos-lease-zero", seg.leaseCount() == 0, "fresh counted");
      seg.claimLease();
      check("b3-pos-lease-one", seg.leaseCount() == 1, "claim missed");
      seg.claimLease();
      check("b3-pos-lease-two", seg.leaseCount() == 2, "second claim missed");
      seg.dropLease();
      check("b3-pos-lease-drop", seg.leaseCount() == 1, "drop missed");
      seg.dropLease();
      check("b3-pos-lease-empty", seg.leaseCount() == 0, "drain missed");
      boolean emptyRefused = false;
      try {
        seg.dropLease();
      } catch (IllegalStateException expected) {
        emptyRefused = "NativeOpLease release without a registry entry".equals(expected.getMessage());
      }
      check("b3-pos-lease-empty-refusal", emptyRefused, "wrong empty error");
    } finally {
      seg.close();
    }
    // One counter across lanes: a span lease and the segment counter agree,
    // and a pinned close refuses before any state changes.
    NativeSegment shared = new NativeSegment(32);
    NativeOpLease span = NativeOpLease.acquireSpan(shared.addr(0), 8L);
    try {
      check("b3-pos-lease-shared",
          NativeOpLease.leasedCount(shared) == 1 && shared.leaseCount() == 1, "split count");
      boolean closeRefused = false;
      try {
        shared.close();
      } catch (IllegalStateException expected) {
        closeRefused = expected.getMessage() != null && expected.getMessage().contains("REFUSED");
      }
      check("b3-pos-lease-pinclose", closeRefused && !shared.isClosed()
          && NativeOpLease.leasedCount(shared) == 1, "pinned close moved");
    } finally {
      span.release();
    }
    span.release();
    check("b3-pos-lease-idempotent",
        NativeOpLease.leasedCount(shared) == 0, "repeat release moved");
    shared.close();
    check("b3-pos-lease-closed", shared.isClosed(), "close after release revoked nothing");
    // The authoritative closed check keeps its exact refusal: an acquire on
    // a closed owner fails closed with no pin behind.
    NativeSegment doomed = new NativeSegment(32);
    Addr doomedAddr = doomed.addr(0);
    doomed.close();
    boolean closedRefused = false;
    try {
      NativeOpLease.acquireSpan(doomedAddr, 8L);
    } catch (IllegalStateException expected) {
      closedRefused = "REFUSED: NativeOpLease acquire native Addr owner closed or missing"
          .equals(expected.getMessage());
    }
    check("b3-pos-lease-closed-refusal",
        closedRefused && NativeOpLease.leasedCount(doomed) == 0, "closed acquire pinned");
    fullReset();
  }

  // ---------------------------------------------------------- (+) install parity

  private static void positiveInstallParity() {
    fullReset();
    // Single installs through the shared prologue drain LIFO exactly once
    // with the canonical unit and an empty registry.
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a1 = new LogAction(log, 1);
    LogAction a2 = new LogAction(log, 2);
    check("b3-pos-install-1", installSingle(f, contents, a1.pap()) == Abi.RETURN, "status");
    Object first = f.r[0];
    check("b3-pos-install-2", installSingle(f, contents, a2.pap()) == Abi.RETURN, "status");
    Fiber fin = freshFiber();
    check("b3-pos-install-finalize",
        Weak.finalizeExplicit(fin, f.r[0]) == Abi.RETURN, "status");
    Fiber d = freshFiber();
    check("b3-pos-install-drain",
        pump(d, fin.r[0]) == Abi.DONE && log.equals(List.of(2, 1)) && d.r[0] == UNIT
            && mv.read() == NOFIN && first instanceof Weak,
        "log=" + log);
    // Chained installs commit the same list as the sequential installs.
    List<Integer> clog = new ArrayList<>();
    Fiber cf = freshFiber();
    MutVar cmv = new MutVar(NOFIN);
    Object[] fins =
        new Object[] {
          new LogAction(clog, 1).pap(), new LogAction(clog, 2).pap(), new LogAction(clog, 3).pap()
        };
    check("b3-pos-chained-3",
        installChained(cf, new Con.R1(PLAIN_INFO, cmv), fins, 3) == Abi.RETURN, "status");
    Fiber cfin = freshFiber();
    check("b3-pos-chained-finalize",
        Weak.finalizeExplicit(cfin, cf.r[0]) == Abi.RETURN, "status");
    Fiber cd = freshFiber();
    check("b3-pos-chained-drain",
        pump(cd, cfin.r[0]) == Abi.DONE && clog.equals(List.of(3, 2, 1)) && cd.r[0] == UNIT
            && cmv.read() == NOFIN
            && ForeignPtrOps.chainedInstallsForTest() == 1,
        "log=" + clog);
    // Drain-once idempotence: the first install's weak is still live; its
    // explicit finalize wins a claim but the repeat drain answers the
    // canonical unit with the log unchanged (the already-drained read).
    Fiber fin1 = freshFiber();
    check("b3-pos-install-first-finalize",
        Weak.finalizeExplicit(fin1, first) == Abi.RETURN && fin1.w[0] == 1L, "status");
    Fiber d1 = freshFiber();
    check("b3-pos-install-idem-drain",
        pump(d1, fin1.r[0]) == Abi.DONE && d1.r[0] == UNIT && log.equals(List.of(2, 1)),
        "log=" + log);
    check("b3-pos-registry-clean",
        Weak.registrySize() == 0 && !Weak.isPendingPass(), "registry dirty");
    fullReset();
  }

  // ---------------------------------------------------------- (-) lanes and malformed

  private static void negativeLanesAndMalformed() {
    fullReset();
    // Non-long lanes never take the unboxed path: double, pointer, and void
    // shapes stay boxed, exactly as before the slice.
    check("b3-neg-lane-double",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(double.class, double.class))),
        "double lane moved");
    check("b3-neg-lane-pointer",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(MethodType.methodType(
            long.class, java.lang.foreign.MemorySegment.class))),
        "pointer lane moved");
    check("b3-neg-lane-void-wide",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(MethodType.methodType(void.class,
            long.class, long.class, long.class, long.class, long.class))),
        "void wide lane moved");
    // A disallowed symbol resolves to nothing, is eligible for nothing, and
    // refuses loudly at call time — with no cached handle behind it.
    check("b3-neg-disallowed-plan",
        MallocOps.resolveDowncallPlan(DISALLOWED, "int64->int64") == null,
        "disallowed symbol resolved");
    check("b3-neg-disallowed-leaf",
        UnsafeFfiFastPath.resolveVerifiedLeaf(DISALLOWED, "int64->int64") == null
            && !UnsafeFfiFastPath.isVerifiedLeafFast(
                DISALLOWED, "int64->int64", "unsafe", false, false)
            && UnsafeFfiFastPath.verifiedLeafCacheSizeForTest() == 0,
        "disallowed symbol cached");
    boolean refused = false;
    try {
      MallocOps.invokeForeign(DISALLOWED, "int64->int64", new Object[] {1L});
    } catch (IllegalStateException expected) {
      refused = expected.getMessage() != null && expected.getMessage().contains("REFUSED");
    } catch (RuntimeException t) {
      refused = t.getMessage() != null && t.getMessage().contains("REFUSED");
    }
    check("b3-neg-disallowed-call", refused, "disallowed symbol answered");
    // Malformed sites refuse loudly at link time.
    boolean emptyRefused = false;
    try {
      FfiDowncallBootstrap.bootstrapPlan1(
          java.lang.invoke.MethodHandles.lookup(), "",
          MethodType.methodType(long.class, long.class), "int64->int64");
    } catch (IllegalArgumentException expected) {
      emptyRefused = expected.getMessage() != null && expected.getMessage().contains("REFUSED");
    }
    check("b3-neg-malformed-empty", emptyRefused, "empty symbol linked");
    check("b3-neg-malformed-noarrow",
        MallocOps.resolveDowncallPlan("labs", "int64int64") == null
            && UnsafeFfiFastPath.resolveVerifiedLeaf("labs", "int64int64") == null,
        "malformed sig resolved");
    boolean nullHandleRefused = false;
    try {
      UnsafeFfiFastPath.invokeVerifiedLeaf1L(null, DISALLOWED, "int64->int64", 1L);
    } catch (IllegalStateException expected) {
      nullHandleRefused =
          expected.getMessage() != null && expected.getMessage().contains("REFUSED");
    }
    check("b3-neg-null-handle", nullHandleRefused, "null handle invoked");
    fullReset();
  }

  // ---------------------------------------------------------- (-) lease and install refusals

  private static void negativeLeaseAndInstall() {
    fullReset();
    // The int32 lane is exact: a wide fd refuses before any consult.
    NativeSegment seg = new NativeSegment(32);
    try {
      boolean wideRefused = false;
      try {
        NativeOpLease.acquire(1L << 40, seg.addr(0), 8L);
      } catch (IllegalStateException expected) {
        wideRefused = expected.getMessage() != null
            && expected.getMessage().contains("outside the int32 lane");
      }
      check("b3-neg-lease-wide-fd", wideRefused, "wide fd admitted");
      check("b3-neg-lease-wide-clean",
          NativeOpLease.leasedCount(seg) == 0, "wide fd pinned");
      // A span lease carries no fd lane: fd() refuses loudly, hasFd is false.
      NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 8L);
      try {
        check("b3-neg-lease-span-lane", !span.hasFd(), "span reports a lane");
        boolean laneRefused = false;
        try {
          span.fd();
        } catch (IllegalStateException expected) {
          laneRefused =
              expected.getMessage() != null && expected.getMessage().contains("REFUSED");
        }
        check("b3-neg-lease-span-fd", laneRefused, "span fd() answered");
        check("b3-neg-lease-span-count",
            span.buf() == seg.addr(0) || span.count() == 8L, "accessor moved");
      } finally {
        span.release();
      }
    } finally {
      seg.close();
    }
    // Every null install shape declines with registers untouched, through
    // both the single and the chained entries.
    Fiber f = freshFiber();
    Object sentinel = f.r[0];
    int depth = f.stackDepthRefs();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a = new LogAction(new ArrayList<>(), 1);
    check("b3-neg-install-null-fiber",
        ForeignPtrOps.addConcFinalizer(null, contents, a.pap(), FP_INFO, PLAIN_INFO, MALLOC_INFO,
                HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN)
            == ForeignPtrOps.FALLBACK,
        "status");
    check("b3-neg-install-null-contents",
        installSingle(f, null, a.pap()) == ForeignPtrOps.FALLBACK, "status");
    check("b3-neg-install-null-fin",
        installSingle(f, contents, null) == ForeignPtrOps.FALLBACK, "status");
    check("b3-neg-install-null-info",
        ForeignPtrOps.addConcFinalizer(f, contents, a.pap(), null, PLAIN_INFO, MALLOC_INFO,
                HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN)
            == ForeignPtrOps.FALLBACK,
        "status");
    Object[] fins = new Object[] {a.pap(), a.pap()};
    check("b3-neg-chained-null-array",
        installChained(f, contents, null, 1) == ForeignPtrOps.FALLBACK, "status");
    check("b3-neg-chained-zero",
        installChained(f, contents, fins, 0) == ForeignPtrOps.FALLBACK, "status");
    check("b3-neg-chained-overlong",
        installChained(f, contents, fins, 3) == ForeignPtrOps.FALLBACK, "status");
    check("b3-neg-chained-null-elem",
        installChained(f, contents, new Object[] {a.pap(), null}, 2) == ForeignPtrOps.FALLBACK,
        "status");
    check("b3-neg-install-untouched",
        f.r[0] == sentinel && f.stackDepthRefs() == depth, "registers moved");
    fullReset();
  }

  // ---------------------------------------------------------- regression: shadow invalidation

  private static final String SHADOW_SYM = "b3_shadow_leaf";
  private static final String SHADOW_SIG = "int64->int64";
  private static final String LEAF_A_SRC = "long " + SHADOW_SYM + "(long x) { return x + 1; }\n";
  private static final String SHADOW_B_SRC =
      "long " + SHADOW_SYM + "(long x) { errno = EINVAL; return x + 100; }\n";

  private static String findCompiler() {
    for (String cand : new String[] {"cc", "clang", "gcc"}) {
      String path = System.getenv("PATH");
      if (path == null) {
        return null;
      }
      for (String dir : path.split(java.io.File.pathSeparator)) {
        java.nio.file.Path p = java.nio.file.Path.of(dir, cand);
        if (java.nio.file.Files.isExecutable(p)) {
          return p.toString();
        }
      }
    }
    return null;
  }

  private static java.nio.file.Path compileLeafLib(String cc, String body, String tag)
      throws Exception {
    boolean darwin =
        System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
    java.nio.file.Path dir = java.nio.file.Files.createTempDirectory("b3shadow-");
    java.nio.file.Path src = dir.resolve(tag + ".c");
    java.nio.file.Files.writeString(src, "#include <stdint.h>\n#include <errno.h>\n" + body);
    String libName = darwin ? "lib" + tag + ".dylib" : "lib" + tag + ".so";
    java.nio.file.Path lib = dir.resolve(libName);
    List<String> cmd = new ArrayList<>();
    cmd.add(cc);
    if (darwin) {
      cmd.addAll(List.of("-dynamiclib", "-O2", "-o", lib.toString(), src.toString()));
    } else {
      cmd.addAll(List.of("-shared", "-fPIC", "-O2", "-o", lib.toString(), src.toString()));
    }
    Process p = new ProcessBuilder(cmd).redirectErrorStream(true).start();
    String out = new String(p.getInputStream().readAllBytes());
    int rc = p.waitFor();
    check("b3-stale-cc-" + tag, rc == 0, "rc=" + rc + " out=" + out);
    if (rc != 0) {
      throw new IllegalStateException("C compile failed for " + tag + ": " + out);
    }
    return lib;
  }

  /**
   * B3 stale-handle regression: a verified leaf resolves and caches; a
   * shadowing library (prepended lookup, no binary image, non-leaf symbol)
   * flushes the derived cache so the pair resolves to {@code null} instead
   * of the shadowed handle; removing the shadow restores the leaf. Runs
   * first: it owns the library-set caches for its duration. The leaf
   * library registers through the embedded path (its image is retained for
   * binary verification) and stays registered afterwards — there is no
   * embedded unregister seam, but its symbol is unique to this check, so
   * later sections resolve exactly as before.
   */
  private static void regressionStaleShadow() throws Exception {
    fullReset();
    String cc = findCompiler();
    check("b3-stale-cc", cc != null, "no C compiler on PATH");
    if (cc == null) {
      throw new IllegalStateException("no C compiler on PATH");
    }
    java.nio.file.Path libA = compileLeafLib(cc, LEAF_A_SRC, "b3showa");
    java.nio.file.Path libB = compileLeafLib(cc, SHADOW_B_SRC, "b3showb");
    boolean darwin =
        System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("mac");
    MallocOps.registerEmbeddedLibrary(
        darwin ? "b3showa.dylib" : "b3showa.so",
        java.nio.file.Files.readAllBytes(libA));
    java.lang.foreign.SymbolLookup shadowLookup = null;
    try {
      Object planA = MallocOps.resolveDowncallPlan(SHADOW_SYM, SHADOW_SIG);
      check("b3-reg-shadow-plan-leaf",
          planA != null && MallocOps.planIsVerifiedLeaf(planA), "leaf plan missing");
      MethodHandle h = UnsafeFfiFastPath.resolveVerifiedLeaf(SHADOW_SYM, SHADOW_SIG);
      check("b3-reg-shadow-cached",
          h != null && UnsafeFfiFastPath.verifiedLeafCacheSizeForTest() == 1,
          "leaf not cached");
      long leaf = UnsafeFfiFastPath.invokeVerifiedLeaf1L(h, SHADOW_SYM, SHADOW_SIG, 41L);
      check("b3-pos-shadow-leaf-call", leaf == 42L, "leaf=" + leaf);
      // The shadow wins resolution (prepended, no image, non-leaf) and the
      // library-set change flushes the derived cache: no stale handle.
      shadowLookup = java.lang.foreign.SymbolLookup.libraryLookup(
          libB, java.lang.foreign.Arena.global());
      MallocOps.addTestLookupForCheck(shadowLookup);
      check("b3-reg-shadow-flushed",
          UnsafeFfiFastPath.verifiedLeafCacheSizeForTest() == 0, "flush missed");
      Object planB = MallocOps.resolveDowncallPlan(SHADOW_SYM, SHADOW_SIG);
      check("b3-reg-shadow-plan-shadowed",
          planB != null && !MallocOps.planIsVerifiedLeaf(planB), "shadow lost");
      check("b3-neg-shadow-stale",
          UnsafeFfiFastPath.resolveVerifiedLeaf(SHADOW_SYM, SHADOW_SIG) == null,
          "stale handle survived shadowing");
      long shadowed = MallocOps.invokeForeignPlan1L(planB, SHADOW_SYM, SHADOW_SIG, 41L);
      check("b3-pos-shadow-shadow-call", shadowed == 141L, "shadowed=" + shadowed);
      // Removing the shadow restores the leaf through a fresh handle.
      MallocOps.removeTestLookupForCheck(shadowLookup);
      shadowLookup = null;
      Object planA2 = MallocOps.resolveDowncallPlan(SHADOW_SYM, SHADOW_SIG);
      MethodHandle h3 = UnsafeFfiFastPath.resolveVerifiedLeaf(SHADOW_SYM, SHADOW_SIG);
      long restored = h3 == null
          ? Long.MIN_VALUE
          : UnsafeFfiFastPath.invokeVerifiedLeaf1L(h3, SHADOW_SYM, SHADOW_SIG, 41L);
      check("b3-pos-shadow-restored",
          planA2 != null && MallocOps.planIsVerifiedLeaf(planA2) && restored == 42L,
          "restored=" + restored);
    } finally {
      if (shadowLookup != null) {
        try {
          MallocOps.removeTestLookupForCheck(shadowLookup);
        } catch (RuntimeException ignored) {
          // Best effort: the failure is already recorded above. The
          // removal already flushed the derived cache, so later sections
          // resolve from a clean slate.
        }
      }
    }
    fullReset();
  }
}
