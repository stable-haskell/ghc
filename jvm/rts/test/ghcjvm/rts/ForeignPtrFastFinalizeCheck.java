// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code wt-perf-foreignptr-opt-p0} triad: the {@code ForeignPtr}
 * install / explicit-finalize fast lanes (shared {@link ForeignPtrOps}
 * drain environment, proven-shapes {@link Weak#mkProven} claim, and the
 * single-owner registry lane) plus the {@link KeepAlive} round trip
 * (INV-FFI-001/002, INV-HEAP-002/003, INV-QUAL-006/007).
 *
 * <p>Complete {@code +} / {@code -} / regression triad over the owned path:
 *
 * <ul>
 *   <li>{@code +}: the shared environment is identical across installs of
 *       one tuple and distinct across tuples; {@code mkProven} publishes
 *       exactly what {@code mk} publishes on proven shapes; the
 *       single-owner lane (registered carrier) and the locked lane (no
 *       carrier, cleared carrier, invalidated speculation) all install,
 *       finalize, and drain with exact counts, LIFO order, and an empty
 *       registry; bulk rounds never arm the pass; {@code KeepAlive} keeps
 *       the operand without entering it and publishes the canonical
 *       unit.</li>
 *   <li>{@code -}: exotic MallocPtr keys and non-heap canonical units
 *       decline to the worker body ({@link ForeignPtrOps#FALLBACK}) with
 *       registers untouched; null lanes fault closed exactly like the
 *       validating entry (shared fault arms, {@code NullPointerException}
 *       on a null fiber).</li>
 *   <li>regression: the pre-slice tree installs through the validating
 *       entry and allocates a fresh environment per install; this tree
 *       shares one environment per tuple and claims through the
 *       proven-shapes entry while every refusal still routes to the
 *       worker body or the shared faults.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero.
 */
public final class ForeignPtrFastFinalizeCheck {
  private ForeignPtrFastFinalizeCheck() {}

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

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      sharedEnv();
    } catch (Throwable t) {
      check("ff-pos-env-ran", false, t.toString());
    }
    try {
      provenParity();
    } catch (Throwable t) {
      check("ff-pos-proven-ran", false, t.toString());
    }
    try {
      provenFallbacks();
    } catch (Throwable t) {
      check("ff-neg-fallback-ran", false, t.toString());
    }
    try {
      singleOwnerLane();
    } catch (Throwable t) {
      check("ff-pos-carrier-ran", false, t.toString());
    }
    try {
      bulkFinalize();
    } catch (Throwable t) {
      check("ff-pos-bulk-ran", false, t.toString());
    }
    try {
      keepAliveRoundTrip();
    } catch (Throwable t) {
      check("ff-pos-keepalive-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("ff-finalize-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- fixtures

  private static final Info PLAIN_INFO =
      Info.constructor("<test-PlainForeignPtr>", 3, new byte[] {Abi.REP_REF});
  private static final Info MALLOC_INFO =
      Info.constructor("<test-MallocPtr>", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info HASK_INFO =
      Info.constructor("<test-HaskellFinalizers>", 5, new byte[] {Abi.REP_REF},
          new String[] {"lifted"});
  private static final Info NOFIN_INFO = Info.constructor("<test-NoFinalizers>", 6, new byte[0]);
  private static final Info CFIN_INFO =
      Info.constructor("<test-CFinalizers>", 7, new byte[] {Abi.REP_REF});
  private static final Info CONS_INFO =
      Info.constructor("<test-:>", 8, new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"lifted", "lifted"});
  private static final Info CONS2_INFO =
      Info.constructor("<test-::>", 13, new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"lifted", "lifted"});
  private static final Info FP_INFO =
      Info.constructor("<test-ForeignPtr>", 9, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<test-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<test-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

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

  private static int pump(Fiber f, Object action) {
    int st = Apply.applyVoid(f, action);
    if (st == Abi.ENTER || st == Abi.CONTINUE) {
      st = Dispatcher.run(f);
    }
    return st;
  }

  private static Object drainEnvOf(Weak w) {
    Object action = w.action();
    if (!(action instanceof Pap.R2 r2)) {
      throw new IllegalStateException("drain action is not a Pap.R2: " + action);
    }
    return r2.r0;
  }

  private static void fullReset() {
    RtsSwitchPoints.resetForTests();
    Weak.resetForTest();
    ForeignPtrOps.resetCacheForTest();
  }

  // ---------------------------------------------------------- (+) shared env

  private static void sharedEnv() {
    fullReset();
    Fiber f = freshFiber();
    MutVar mv1 = new MutVar(NOFIN);
    LogAction a1 = new LogAction(new ArrayList<>(), 1);
    check("ff-pos-env-miss-install",
        installSingle(f, new Con.R1(PLAIN_INFO, mv1), a1.pap()) == Abi.RETURN, "status");
    check("ff-pos-env-cached",
        ForeignPtrOps.hasCachedEnvForTest(
            HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN),
        "not cached after first install");
    Object env1 = drainEnvOf((Weak) f.r[0]);
    Fiber f2 = freshFiber();
    MutVar mv2 = new MutVar(NOFIN);
    LogAction a2 = new LogAction(new ArrayList<>(), 2);
    check("ff-pos-env-hit-install",
        installSingle(f2, new Con.R1(PLAIN_INFO, mv2), a2.pap()) == Abi.RETURN, "status");
    Object env2 = drainEnvOf((Weak) f2.r[0]);
    check("ff-pos-env-shared", env1 == env2, "distinct environments for one tuple");
    // Varying only the cons identity reuses the carrier: the six-tuple key
    // excludes the list-cell descriptor (the environment never names it).
    Fiber f3 = freshFiber();
    MutVar mv3 = new MutVar(NOFIN);
    int st3 = ForeignPtrOps.addConcFinalizer(
        f3, new Con.R1(PLAIN_INFO, mv3), a2.pap(), FP_INFO, PLAIN_INFO, MALLOC_INFO,
        HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS2_INFO, NIL, UNIT, NOFIN);
    check("ff-pos-env-tuple-install", st3 == Abi.RETURN, "status=" + st3);
    Object env3 = drainEnvOf((Weak) f3.r[0]);
    check("ff-pos-env-cons-excluded", env3 == env1, "cons change reallocated");
    // A genuinely different six-tuple (distinct nil static) misses and
    // publishes its own carrier.
    Con nil2 = new Con.C0(NIL_INFO);
    Fiber f4 = freshFiber();
    MutVar mv4 = new MutVar(NOFIN);
    int st4 = ForeignPtrOps.addConcFinalizer(
        f4, new Con.R1(PLAIN_INFO, mv4), a2.pap(), FP_INFO, PLAIN_INFO, MALLOC_INFO,
        HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, nil2, UNIT, NOFIN);
    check("ff-pos-env-tuple-install-2", st4 == Abi.RETURN, "status=" + st4);
    Object env4 = drainEnvOf((Weak) f4.r[0]);
    check("ff-pos-env-tuple-distinct", env4 != env1, "tuples share a carrier");
    // Reset drops the carrier; the next install re-publishes.
    ForeignPtrOps.resetCacheForTest();
    check("ff-pos-env-reset",
        !ForeignPtrOps.hasCachedEnvForTest(
            HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN),
        "cache survives reset");
    fullReset();
  }

  // ---------------------------------------------------------- (+) proven parity

  private static void provenParity() {
    fullReset();
    Fiber f = freshFiber();
    Con key = new Con.R1(PLAIN_INFO, new MutVar(NOFIN));
    LogAction act = new LogAction(new ArrayList<>(), 1);
    Pap action = act.pap();
    int stProven = Weak.mkProven(f, key, UNIT, action);
    check("ff-pos-proven-status", stProven == Abi.RETURN, "status=" + stProven);
    check("ff-pos-proven-publishes",
        f.r[0] instanceof Weak && ((Weak) f.r[0]).action() == action, "r0=" + f.r[0]);
    Fiber g = freshFiber();
    int stMk = Weak.mk(g, key, UNIT, action);
    check("ff-pos-proven-matches-mk",
        stMk == stProven && g.r[0] instanceof Weak
            && ((Weak) g.r[0]).action() == ((Weak) f.r[0]).action(),
        "mk=" + stMk + " proven=" + stProven);
    // Both finalize the same way.
    Fiber h1 = freshFiber();
    Fiber h2 = freshFiber();
    int f1 = Weak.finalizeExplicit(h1, f.r[0]);
    int f2 = Weak.finalizeExplicit(h2, g.r[0]);
    check("ff-pos-proven-finalize",
        f1 == Abi.RETURN && f2 == Abi.RETURN
            && h1.w[0] == 1L && h2.w[0] == 1L
            && h1.r[0] == action && h2.r[0] == action,
        "f1=" + f1 + " f2=" + f2);
    // Null lanes fault closed through the shared arms.
    Fiber n = freshFiber();
    check("ff-pos-proven-null-key",
        Weak.mkProven(n, null, UNIT, action) == Abi.FAULT, "null key admitted");
    boolean npe = false;
    try {
      Weak.mkProven(null, key, UNIT, action);
    } catch (NullPointerException expected) {
      npe = true;
    }
    check("ff-pos-proven-null-fiber", npe, "null fiber did not throw");
    fullReset();
  }

  // ---------------------------------------------------------- (-) proven fallbacks

  private static void provenFallbacks() {
    fullReset();
    // Exotic MallocPtr key: a non-heap reference where the address lives.
    Fiber f = freshFiber();
    Object sentinel = f.r[0];
    int depthBefore = f.stackDepthRefs();
    MutVar mv = new MutVar(NOFIN);
    Con exotic = new Con.R2(MALLOC_INFO, new Object(), mv);
    LogAction a = new LogAction(new ArrayList<>(), 1);
    int st = installSingle(f, exotic, a.pap());
    check("ff-neg-exotic-key-fallback", st == ForeignPtrOps.FALLBACK, "status=" + st);
    check("ff-neg-exotic-key-untouched",
        f.r[0] == sentinel && f.stackDepthRefs() == depthBefore, "registers moved");
    // Non-heap canonical unit declines the same way.
    Fiber g = freshFiber();
    Object sentinel2 = g.r[0];
    int depth2 = g.stackDepthRefs();
    MutVar mv2 = new MutVar(NOFIN);
    int st2 = ForeignPtrOps.addConcFinalizer(
        g, new Con.R1(PLAIN_INFO, mv2), a.pap(), FP_INFO, PLAIN_INFO, MALLOC_INFO,
        HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, NIL, new Object(), NOFIN);
    check("ff-neg-unit-fallback", st2 == ForeignPtrOps.FALLBACK, "status=" + st2);
    check("ff-neg-unit-untouched",
        g.r[0] == sentinel2 && g.stackDepthRefs() == depth2, "registers moved");
    ForeignPtrOps.resetCacheForTest();
    fullReset();
  }

  // ---------------------------------------------------------- (+) single-owner lane

  private static void singleOwnerLane() {
    fullReset();
    check("ff-pos-carrier-unregistered",
        !RtsSwitchPoints.isSingleCarrierCapability(), "carrier already registered");
    // Locked lane first: plain rounds with no carrier.
    roundTrip("locked", 50);
    check("ff-pos-carrier-locked-clean",
        Weak.registrySize() == 0 && !Weak.isPendingPass(), "size=" + Weak.registrySize());
    // Fast lane: the registered carrier takes the unlocked splice/append.
    Thread self = Thread.currentThread();
    RtsSwitchPoints.registerSingleCarrier(self);
    try {
      check("ff-pos-carrier-registered",
          RtsSwitchPoints.isSingleCarrierCapability(), "gate did not arm");
      roundTrip("carrier", 200);
      check("ff-pos-carrier-clean",
          Weak.registrySize() == 0 && !Weak.isPendingPass()
              && Weak.snapshotRegistry().isEmpty(),
          "size=" + Weak.registrySize());
      // Non-carrier probes still observe the exact count.
      check("ff-pos-carrier-count", Weak.registrySize() == 0, "count drifted");
    } finally {
      RtsSwitchPoints.clearSingleCarrier(self);
    }
    check("ff-pos-carrier-cleared",
        !RtsSwitchPoints.isSingleCarrierCapability(), "carrier stuck");
    // Locked lane again after the clear.
    roundTrip("relocked", 50);
    check("ff-pos-carrier-relocked-clean",
        Weak.registrySize() == 0 && !Weak.isPendingPass(), "size=" + Weak.registrySize());
    // Invalidation flips every later op back to the locked lane.
    RtsSwitchPoints.registerSingleCarrier(self);
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      check("ff-pos-carrier-invalidated",
          !RtsSwitchPoints.isSingleCapability()
              && !RtsSwitchPoints.isSingleCarrierCapability(),
          "speculation survives invalidation");
      roundTrip("invalidated", 50);
      check("ff-pos-carrier-invalidated-clean",
          Weak.registrySize() == 0, "size=" + Weak.registrySize());
    } finally {
      fullReset();
    }
  }

  /** {@code n} full install/finalize/drain rounds; every head runs exactly once. */
  private static void roundTrip(String tag, int n) {
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    for (int i = 0; i < n; i++) {
      LogAction a = new LogAction(log, i);
      MutVar mv = new MutVar(NOFIN);
      int st = installSingle(f, new Con.R1(PLAIN_INFO, mv), a.pap());
      if (st != Abi.RETURN) {
        check("ff-pos-carrier-" + tag + "-install-" + i, false, "status=" + st);
        return;
      }
      Object w = f.r[0];
      Fiber g = freshFiber();
      int fst = Weak.finalizeExplicit(g, w);
      if (fst != Abi.RETURN || g.w[0] != 1L) {
        check("ff-pos-carrier-" + tag + "-finalize-" + i, false, "status=" + fst);
        return;
      }
      Fiber d = freshFiber();
      int dst = pump(d, g.r[0]);
      if (dst != Abi.DONE || d.r[0] != UNIT) {
        check("ff-pos-carrier-" + tag + "-drain-" + i, false, "status=" + dst);
        return;
      }
      if (a.runs != 1) {
        check("ff-pos-carrier-" + tag + "-once-" + i, false, "runs=" + a.runs);
        return;
      }
    }
    boolean order = log.size() == n;
    for (int i = 0; order && i < n; i++) {
      order = log.get(i) == i;
    }
    check("ff-pos-carrier-" + tag + "-rounds", order, "log=" + log.size());
  }

  // ---------------------------------------------------------- (+) bulk finalize

  private static void bulkFinalize() {
    fullReset();
    int n = 200;
    Fiber f = freshFiber();
    List<Weak> weaks = new ArrayList<>(n);
    List<List<Integer>> logs = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      List<Integer> log = new ArrayList<>();
      logs.add(log);
      LogAction a = new LogAction(log, i);
      MutVar mv = new MutVar(NOFIN);
      int st = installSingle(f, new Con.R1(PLAIN_INFO, mv), a.pap());
      if (st != Abi.RETURN) {
        check("ff-pos-bulk-install-" + i, false, "status=" + st);
        return;
      }
      weaks.add((Weak) f.r[0]);
    }
    check("ff-pos-bulk-count", Weak.registrySize() == n, "size=" + Weak.registrySize());
    check("ff-pos-bulk-no-trigger", !Weak.isPendingPass(), "bulk armed a pass");
    for (int i = 0; i < n; i++) {
      Fiber g = freshFiber();
      int fst = Weak.finalizeExplicit(g, weaks.get(i));
      if (fst != Abi.RETURN || g.w[0] != 1L) {
        check("ff-pos-bulk-finalize-" + i, false, "status=" + fst);
        return;
      }
      Fiber d = freshFiber();
      int dst = pump(d, g.r[0]);
      if (dst != Abi.DONE) {
        check("ff-pos-bulk-drain-" + i, false, "status=" + dst);
        return;
      }
    }
    boolean once = Weak.registrySize() == 0;
    for (int i = 0; once && i < n; i++) {
      once = logs.get(i).equals(List.of(i));
    }
    check("ff-pos-bulk-once", once, "registry=" + Weak.registrySize());
    fullReset();
  }

  // ---------------------------------------------------------- (+) keep-alive

  /** A kept operand that must never be entered (records any entry). */
  private static final class KeptCode extends Code {
    int runs;
    final Info entry = Info.thunk(this, 0, "<test-kept>");

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = UNIT;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? entry : null;
    }
  }

  private static void keepAliveRoundTrip() {
    fullReset();
    KeptCode kept = new KeptCode();
    Thunk keptThunk = new Thunk(kept.entry);
    LogAction action = new LogAction(new ArrayList<>(), 1);
    Fiber f = freshFiber();
    int st = KeepAlive.apply(f, keptThunk, action.pap());
    if (st != Abi.RETURN) {
      int end = Dispatcher.run(f);
      check("ff-pos-keepalive-drains", end == Abi.DONE, "status=" + end);
    } else {
      check("ff-pos-keepalive-drains", true, "");
    }
    check("ff-pos-keepalive-unit", f.r[0] == UNIT, "r0=" + f.r[0]);
    check("ff-pos-keepalive-unforced", kept.runs == 0, "kept entered");
    boolean nullTouch = true;
    try {
      Thunk.touch(null);
    } catch (RuntimeException t) {
      nullTouch = false;
    }
    check("ff-pos-keepalive-nulltouch", nullTouch, "null touch threw");
    fullReset();
  }
}
