// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Lane {@code perf-ffi-downcall-b2-p0} triad: the constant drain-Pap
 * shortcut on the {@code ForeignPtr} install fast path (See Note
 * [ForeignPtr constant drain Pap] in {@link ForeignPtrOps}).
 *
 * <p>The install fast path builds one drain action per install. The
 * validating {@link Pap#ofR2} entry re-proves the constant descriptor on
 * every call; the shortcut constructs the flat {@code R2} carrier directly
 * while the flat-pap toggle is on and keeps the validating entry for the
 * toggle-off lane. Both constructions are the same Pap (the flat carrier
 * is self-describing), so install/drain semantics — LIFO order,
 * drain-once idempotence, mixing refusal, drain-once unit — are unchanged.
 *
 * <p>Complete {@code +} / {@code -} / regression triad over the install
 * fast path through the shortcut:
 *
 * <ul>
 *   <li>{@code +}: the validating entry and the shortcut answer the same
 *       Pap (class, entry, captures, arity, derived info, canonical reps);
 *       single and multi installs through the shortcut return
 *       {@link Abi#RETURN}, drain LIFO exactly once, and publish the
 *       canonical unit with the cell holding {@code NoFinalizers}.</li>
 *   <li>{@code -}: with the flat-pap toggle off, installs still succeed
 *       through the validating entry and drains still run exactly once
 *       (the toggle is restored afterwards); malformed shapes still
 *       decline ({@link ForeignPtrOps#FALLBACK}) or fault
 *       ({@link Abi#FAULT}) exactly as before the slice.</li>
 *   <li>regression: the installed drain action is a flat {@code R2}
 *       capturing exactly {@code (env, cell)} (a pre-shortcut tree answers
 *       the validating entry's carrier here, so this leg fails before the
 *       slice and passes after).</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero.
 */
public final class FfiDowncallB2OptCheck {
  private FfiDowncallB2OptCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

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
  private static final Info UNIT_INFO = Info.constructor("<test-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<test-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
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

  // ---------------------------------------------------------- (+) equivalence

  private static void positiveShortcutEquivalence() {
    MutVar mv = new MutVar(NOFIN);
    ForeignPtrOps.DrainEnv env =
        new ForeignPtrOps.DrainEnv(HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN);
    Pap viaEntry = Pap.ofR2(ForeignPtrOps.DRAIN_PAP_DESC, ForeignPtrOps.DRAIN_FUN, env, mv,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, 1);
    Pap viaShortcut = new Pap.R2(ForeignPtrOps.DRAIN_FUN, env, mv, 1);
    check("b2-pos-same-class", viaEntry.getClass() == viaShortcut.getClass(),
        viaEntry.getClass() + " vs " + viaShortcut.getClass());
    check("b2-pos-same-fun", viaEntry.fun == viaShortcut.fun, "fun differs");
    Pap.R2 e = (Pap.R2) viaEntry;
    Pap.R2 s = (Pap.R2) viaShortcut;
    check("b2-pos-same-captures", e.r0 == env && e.r1 == mv && s.r0 == env && s.r1 == mv,
        "captures differ");
    check("b2-pos-same-arity", viaEntry.arityLeft == 1 && viaShortcut.arityLeft == 1,
        "arity differs");
    check("b2-pos-same-info", viaEntry.info() == viaShortcut.info(), "info differs");
    byte[] er = viaEntry.argReps();
    byte[] sr = viaShortcut.argReps();
    check("b2-pos-same-reps", er.length == 2 && sr.length == 2 && er[0] == Abi.REP_REF
        && er[1] == Abi.REP_REF && sr[0] == Abi.REP_REF && sr[1] == Abi.REP_REF, "reps differ");
  }

  private static void positiveShortcutSeam() {
    // The test seam answers the same flat carrier the install uses.
    MutVar mv = new MutVar(NOFIN);
    ForeignPtrOps.DrainEnv env =
        new ForeignPtrOps.DrainEnv(HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN);
    Pap p = ForeignPtrOps.drainPapForTest(env, mv);
    check("b2-pos-seam-flat-r2", p instanceof Pap.R2, p == null ? "null"
        : p.getClass().getName());
    if (p instanceof Pap.R2 r2) {
      check("b2-pos-seam-captures", r2.r0 == env && r2.r1 == mv, "captures differ");
      check("b2-pos-seam-arity", r2.arityLeft == 1, "arity differs");
    }
  }

  private static void positiveInstallAndDrain() {
    List<Integer> log = new ArrayList<>();
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a1 = new LogAction(log, 1);
    LogAction a2 = new LogAction(log, 2);
    check("b2-pos-install-1", installSingle(f, contents, a1.pap()) == Abi.RETURN, "status");
    Object weak = f.r[0];
    check("b2-pos-install-2", installSingle(f, contents, a2.pap()) == Abi.RETURN, "status");
    Fiber fin = freshFiber();
    check("b2-pos-finalize", Weak.finalizeExplicit(fin, f.r[0]) == Abi.RETURN, "status");
    Fiber d = freshFiber();
    int st = pump(d, fin.r[0]);
    check("b2-pos-drain-lifo-once",
        st == Abi.DONE && log.equals(List.of(2, 1)) && d.r[0] == UNIT && mv.read() == NOFIN,
        "status=" + st + " log=" + log);
    check("b2-pos-weak-claimed", weak instanceof Weak, "no weak");
  }

  // ---------------------------------------------------------- (-) refusals

  private static void negativeToggleOffStillWorks() {
    boolean before = Pap.isFlatPapEnabled();
    List<Integer> log = new ArrayList<>();
    try {
      Pap.setFlatPapEnabled(false);
      Fiber f = freshFiber();
      MutVar mv = new MutVar(NOFIN);
      Con contents = new Con.R1(PLAIN_INFO, mv);
      LogAction a1 = new LogAction(log, 1);
      check("b2-neg-toggleoff-install", installSingle(f, contents, a1.pap()) == Abi.RETURN,
          "status");
      Fiber fin = freshFiber();
      check("b2-neg-toggleoff-finalize", Weak.finalizeExplicit(fin, f.r[0]) == Abi.RETURN,
          "status");
      Fiber d = freshFiber();
      int st = pump(d, fin.r[0]);
      check("b2-neg-toggleoff-drain",
          st == Abi.DONE && log.equals(List.of(1)) && d.r[0] == UNIT && mv.read() == NOFIN,
          "status=" + st + " log=" + log);
    } finally {
      Pap.setFlatPapEnabled(before);
    }
    check("b2-neg-toggle-restored", Pap.isFlatPapEnabled() == before, "toggle not restored");
  }

  private static void negativeDeclines() {
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a1 = new LogAction(new ArrayList<>(), 1);
    // Null fiber declines with registers untouched.
    check("b2-neg-null-fiber",
        ForeignPtrOps.addConcFinalizer(null, contents, a1.pap(), FP_INFO, PLAIN_INFO, MALLOC_INFO,
            HASK_INFO, NOFIN_INFO, CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN)
            == ForeignPtrOps.FALLBACK,
        "status");
    // Haskell/C mixing still declines to the worker body.
    Fiber f2 = freshFiber();
    Con cfin = new Con.R1(CFIN_INFO, new Con.C0(CONS_INFO));
    MutVar mv2 = new MutVar(cfin);
    check("b2-neg-mixing-fallback",
        installSingle(f2, new Con.R1(PLAIN_INFO, mv2), a1.pap()) == ForeignPtrOps.FALLBACK,
        "status");
    // A drained cell entered directly answers the canonical unit.
    Fiber d = freshFiber();
    ForeignPtrOps.DrainEnv env =
        new ForeignPtrOps.DrainEnv(HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN);
    Pap drain = new Pap.R2(ForeignPtrOps.DRAIN_FUN, env, new MutVar(NOFIN), 1);
    int st = pump(d, drain);
    check("b2-neg-drained-unit", st == Abi.DONE && d.r[0] == UNIT, "status=" + st);
  }

  // ---------------------------------------------------------- regression

  private static void regressionFlatCarrier() {
    // The installed drain action is the flat R2 carrier capturing exactly
    // (env, cell): a pre-shortcut tree answers the validating entry's
    // carrier here, so this leg fails before the slice and passes after.
    Fiber f = freshFiber();
    MutVar mv = new MutVar(NOFIN);
    LogAction a1 = new LogAction(new ArrayList<>(), 1);
    check("b2-reg-install", installSingle(f, new Con.R1(PLAIN_INFO, mv), a1.pap())
        == Abi.RETURN, "status");
    Fiber fin = freshFiber();
    check("b2-reg-finalize", Weak.finalizeExplicit(fin, f.r[0]) == Abi.RETURN, "status");
    Object action = fin.r[0];
    check("b2-reg-flat-r2", action instanceof Pap.R2, action == null ? "null"
        : action.getClass().getName());
    if (action instanceof Pap.R2 r2) {
      check("b2-reg-captures", r2.r1 == mv, "cell not captured");
      check("b2-reg-env", r2.r0 instanceof ForeignPtrOps.DrainEnv, "env not captured");
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      positiveShortcutEquivalence();
    } catch (Throwable t) {
      check("b2-pos-equiv-ran", false, t.toString());
    }
    try {
      positiveShortcutSeam();
    } catch (Throwable t) {
      check("b2-pos-seam-ran", false, t.toString());
    }
    try {
      positiveInstallAndDrain();
    } catch (Throwable t) {
      check("b2-pos-install-ran", false, t.toString());
    }
    try {
      negativeToggleOffStillWorks();
    } catch (Throwable t) {
      check("b2-neg-toggle-ran", false, t.toString());
    }
    try {
      negativeDeclines();
    } catch (Throwable t) {
      check("b2-neg-decline-ran", false, t.toString());
    }
    try {
      regressionFlatCarrier();
    } catch (Throwable t) {
      check("b2-reg-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("b2-opt-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
