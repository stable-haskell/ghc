// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * WO-B7 Wave 42 Pass 3 (Cold-Arm Outliner): the two editable in-scope methods
 * over HotSpot C2 {@code FreqInlineSize} (325 B) — {@code MVar.tryTakeSlow}
 * (332 B) and {@code StmTxn.reset} (360 B) — keep their flat-word fast
 * prefix inline with the cold contention/block/slow arms out of line, and
 * every shape still takes/puts/retries with exact pre-pass semantics.
 *
 * <p>See Note [W42 Capability Inline Budget] in {@link MVar} for the
 * optimization contract: {@code tryTakeSlow} keeps its flat-word fast
 * prefix inline and delegates its contended-FULL take with putter refill
 * to {@code takeFullContendedLocked} (Slot 1 single-lock retired the
 * monitor-only pre-claim {@code tryTakePreClaimSlow}: the RtsLock loop
 * decides flat words first); {@code StmTxn.reset} delegates slots {@code
 * 2..7} to {@code resetUpperSlots} and the overflow scratch clear to
 * {@code clearFlatScratch}. {@code MVar.takeSlow} stays deliberately
 * above budget (cold, never inlined into {@code take});
 * {@code Capability.drainInbox} and every {@code Stack} method were already
 * under budget; {@code Thunk}/{@code Fiber} are untouched by this pass.
 *
 * <p>Cover: (regression) per-method {@code Code} budgets plus structural
 * outlining pins that fail on the pre-fix 332 B / 360 B shapes and pass
 * after; (+) uncontended put/take/tryTake/tryPut/tryRead round trips,
 * traced-cell pre-claims, the contended-FULL take with putter refill, 2/6/9
 * TVar commits with pooled reuse, and 2-thread tryPut/tryTake conservation;
 * (-) tryTake on empty fails closed, take on empty parks (BLOCK, waiter
 * queued, then cancelled), STM conflict aborts, and pooled roots retain zero
 * guest references.
 */
public final class Wave42CapabilityInlineBudgetCheck {
  private Wave42CapabilityInlineBudgetCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  /** C2 {@code FreqInlineSize}: methods above this never inline when hot. */
  private static final int FREQ_INLINE_SIZE = 325;

  public static void main(String[] args) throws Exception {
    failures = 0;
    methodBudgets();
    outliningPins();
    mvarUncontended();
    mvarTracedPreClaim();
    mvarContendedFullTake();
    mvarParkAndCancel();
    stmCommitsAndReuse();
    stmConflictAbort();
    mvarThreadConservation();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("wave42-capability-inline-budget-cases ok");
  }

  private static Fiber bareFiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  /** Fiber staged to park: return frame plus the RC-2 resume point. */
  private static Fiber parked(Scheduler sched, Capability cap) {
    Fiber t = mounted(sched, cap);
    t.pushInfo(Stop.frame(0, 1));
    t.next = ContinueResume.frame();
    return t;
  }

  /** {@code Code} length per method, keyed by JVM name+descriptor. */
  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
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

  /**
   * Count {@code owner.name} method invocations inside {@code methodName}'s
   * {@code Code} (any invoke opcode).
   */
  private static int countInvokes(Class<?> cls, String methodName, String owner, String name)
      throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(methodName)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute)) {
          throw new IllegalStateException(methodName + " has no Code attribute");
        }
        CodeModel code = m.code().get();
        int n = 0;
        for (var e : code.elementStream().toList()) {
          if (e instanceof InvokeInstruction ii
              && ii.owner().asInternalName().equals(owner)
              && ii.name().stringValue().equals(name)) {
            n++;
          }
        }
        return n;
      }
    }
    throw new IllegalStateException(methodName + " not found in " + cls.getSimpleName());
  }

  // ------------------------------------------------------- regression: budgets

  private static void budget(Map<String, Integer> codes, String key, String tag) {
    Integer v = codes.get(key);
    check("w42cap-present-" + tag, v != null, "no Code for " + key);
    if (v != null) {
      check("w42cap-budget-" + tag, v <= FREQ_INLINE_SIZE, key + "=" + v + "B");
    }
  }

  private static void methodBudgets() throws Exception {
    Map<String, Integer> mvar = codeLengths(MVar.class);
    Map<String, Integer> txn = codeLengths(StmTxn.class);
    Map<String, Integer> cap = codeLengths(Capability.class);
    budget(mvar, "tryTakeSlow(Lghcjvm/rts/Fiber;)I", "tryTakeSlow");
    budget(txn, "reset(Ljava/util/List;)V", "reset");
    budget(cap, "drainInbox()V", "drainInbox");
    // Hot entries stay tiny (fast paths inline into callers).
    budget(mvar, "take(Lghcjvm/rts/Fiber;)I", "take");
    budget(mvar, "put(Lghcjvm/rts/Fiber;)I", "put");
    budget(mvar, "tryTake(Lghcjvm/rts/Fiber;)I", "tryTake");
    budget(mvar, "tryPut(Lghcjvm/rts/Fiber;)I", "tryPut");
    budget(mvar, "read(Lghcjvm/rts/Fiber;)I", "read");
    budget(mvar, "tryRead(Lghcjvm/rts/Fiber;)I", "tryRead");
    // Cold helpers exist and are out of line. Slot 1 single-lock retired
    // the monitor-only pre-claim: pin its absence (the RtsLock loop below
    // decides flat words first with identical results).
    check("w42cap-helper-preclaim-retired",
        mvar.get("tryTakePreClaimSlow(Lghcjvm/rts/Fiber;)Z") == null,
        "tryTakePreClaimSlow still present");
    check("w42cap-helper-fulltake",
        mvar.get(
                "takeFullContendedLocked(Lghcjvm/rts/Fiber;Lghcjvm/rts/MVar$Contended;)V")
            != null,
        "no takeFullContendedLocked");
    check("w42cap-helper-upperslots",
        txn.get("resetUpperSlots(II)V") != null, "no resetUpperSlots");
    check("w42cap-helper-scratch",
        txn.get("clearFlatScratch()V") != null, "no clearFlatScratch");
    // takeSlow is deliberately cold and monolithic: above budget so C2 never
    // inlines the park/block arms into the uncontended take() CAS fast path.
    Integer takeSlow = mvar.get("takeSlow(Lghcjvm/rts/Fiber;)I");
    check("w42cap-present-takeSlow", takeSlow != null, "no Code for takeSlow");
    if (takeSlow != null) {
      check("w42cap-takeSlow-stays-cold", takeSlow > FREQ_INLINE_SIZE,
          "takeSlow=" + takeSlow + "B (must stay above inline budget)");
    }
  }

  private static void outliningPins() throws Exception {
    // The hot slow entry delegates the FULL arm; the flat-word claim stays
    // inline in the RtsLock loop (Slot 1: no pre-claim outline to delegate).
    check("w42cap-slow-inlines-flat-claim",
        countInvokes(MVar.class, "tryTakeSlow", "java/lang/invoke/VarHandle",
            "compareAndSet")
            > 0,
        "tryTakeSlow lost its inline flat-word CAS claim");
    check("w42cap-slow-delegates-fulltake",
        countInvokes(MVar.class, "tryTakeSlow", "ghcjvm/rts/MVar", "takeFullContendedLocked") > 0,
        "tryTakeSlow does not delegate the FULL take");
    check("w42cap-fulltake-wakes-putter",
        countInvokes(MVar.class, "takeFullContendedLocked", "ghcjvm/rts/MVar", "wakePutterLocked")
            > 0,
        "FULL-take helper lost its putter refill");
    check("w42cap-reset-delegates-upper",
        countInvokes(StmTxn.class, "reset", "ghcjvm/rts/StmTxn", "resetUpperSlots") > 0,
        "reset does not delegate upper slots");
    check("w42cap-reset-delegates-scratch",
        countInvokes(StmTxn.class, "reset", "ghcjvm/rts/StmTxn", "clearFlatScratch") > 0,
        "reset does not delegate scratch clear");
  }

  // ------------------------------------------------------------------ MVar (+)

  private static void mvarUncontended() {
    RtsSwitchPoints.resetForTests();
    Fiber f = bareFiber();
    MVar mv = new MVar();
    for (int i = 0; i < 200; i++) {
      Object val = (i % 5 == 0) ? null : Integer.valueOf(i);
      f.r[1] = val;
      check("w42cap:put[" + i + "]", mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
      check("w42cap:read[" + i + "]",
          mv.read(f) == Abi.CONTINUE && (f.r[0] == null ? val == null : f.r[0].equals(val)), "");
      check("w42cap:take[" + i + "]",
          mv.take(f) == Abi.CONTINUE && (f.r[0] == null ? val == null : f.r[0].equals(val))
              && mv.isEmpty(),
          "");
      check("w42cap:tryTake-empty[" + i + "]",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L, "");
      f.r[1] = val;
      check("w42cap:tryPut[" + i + "]",
          mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L && mv.isFull(), "");
      check("w42cap:tryRead[" + i + "]",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 1L
              && (f.r[0] == null ? val == null : f.r[0].equals(val)),
          "");
      check("w42cap:tryTake-full[" + i + "]",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L
              && (f.r[0] == null ? val == null : f.r[0].equals(val)) && mv.isEmpty(),
          "");
    }
    check("w42cap:noWaiters", mv.waiters() == 0, "waiters=" + mv.waiters());
  }

  private static void mvarTracedPreClaim() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    MVar mv = new MVar(trace);
    Fiber f = bareFiber();
    // Traced cells always take the outlined pre-claim arm.
    f.r[1] = Integer.valueOf(7);
    check("w42cap:traced-put", mv.put(f) == Abi.CONTINUE && mv.isFull(), trace.toString());
    check("w42cap:traced-tryTake",
        mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && Integer.valueOf(7).equals(f.r[0]),
        trace.toString());
    check("w42cap:traced-lines",
        trace.contains("mvar-put") && trace.contains("mvar-try-take"), trace.toString());
    check("w42cap:traced-empty",
        mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L, trace.toString());
    check("w42cap:traced-fail-line", trace.contains("mvar-try-take-fail"), trace.toString());
  }

  private static void mvarContendedFullTake() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      MVar mv = new MVar();
      Fiber f1 = mounted(s, cap);
      Fiber f2 = parked(s, cap);
      // Fill, then park a putter: Contended FULL episode with a queued putter.
      f1.r[1] = "A";
      check("w42cap:ct-fill", mv.put(f1) == Abi.CONTINUE, "");
      f2.r[1] = "B";
      check("w42cap:ct-putter-parks", mv.put(f2) == Abi.BLOCK, "");
      // The outlined FULL-take arm consumes A and refills B from the putter.
      check("w42cap:ct-take",
          mv.tryTake(f1) == Abi.CONTINUE && f1.w[0] == 1L && "A".equals(f1.r[0]) && mv.isFull(),
          "r0=" + f1.r[0]);
      check("w42cap:ct-refill",
          mv.tryTake(f1) == Abi.CONTINUE && f1.w[0] == 1L && "B".equals(f1.r[0]) && mv.isEmpty(),
          "r0=" + f1.r[0]);
      check("w42cap:ct-drained", mv.waiters() == 0, "waiters=" + mv.waiters());
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------------------------------------------------------ MVar (-)

  private static void mvarParkAndCancel() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
    MVar mv = new MVar();
    Fiber taker = parked(s, cap);
    // Take on empty parks (BLOCK) with a queued waiter, never a lost wakeup.
    check("w42cap:park-block", mv.take(taker) == Abi.BLOCK, "");
    check("w42cap:park-queued", mv.waiters() == 1, "waiters=" + mv.waiters());
    check("w42cap:cancel-removes",
        mv.cancel(taker, null) == CancelResult.REMOVED, "");
    check("w42cap:cancel-drained", mv.waiters() == 0, "waiters=" + mv.waiters());
    // A racing put after the cancel lands normally (no stranded waiter).
    Fiber f = mounted(s, cap);
    f.r[1] = "late";
    check("w42cap:put-after-cancel",
        mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
    check("w42cap:take-after-cancel",
        mv.take(f) == Abi.CONTINUE && "late".equals(f.r[0]), "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------------------------------------------------------- STM (+)

  private static TVar[] newTVars(int n, Object initial, List<String> trace) {
    TVar[] out = new TVar[n];
    for (int i = 0; i < n; i++) {
      out[i] = new TVar(initial, trace);
    }
    return out;
  }

  private static void stmCommitsAndReuse() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    // 2-TVar: hot inline reset path (slots 0-1 stay in reset()).
    TVar[] two = newTVars(2, Integer.valueOf(0), trace);
    StmTxn t2 = StmTxn.acquire(f, trace);
    t2.write(two[0], Integer.valueOf(11));
    t2.write(two[1], Integer.valueOf(22));
    check("w42cap:stm2-commit", t2.finish(f, false) == StmTxn.Outcome.COMMITTED, trace.toString());
    check("w42cap:stm2-values",
        Integer.valueOf(11).equals(two[0].readRaw()) && Integer.valueOf(22).equals(two[1].readRaw()),
        two[0].readRaw() + "/" + two[1].readRaw());
    // Pooled reuse runs reset(); the pool retains zero guest references.
    StmTxn pooled = f.stmTxnCache;
    check("w42cap:stm2-pooled", pooled != null, "no pooled txn");
    if (pooled != null) {
      check("w42cap:stm2-hygiene",
          pooled.readsSnapshot().isEmpty() && !pooled.flatScratchRetainedForTest(), "retained");
    }
    // 6-TVar: upper-slot cold arm (slots 2..5) commits, then reuse scrubs.
    TVar[] six = newTVars(6, Integer.valueOf(0), trace);
    StmTxn t6 = StmTxn.acquire(f, trace);
    long sum = 0;
    for (TVar tv : six) {
      sum += ((Integer) t6.read(tv)).intValue();
      t6.write(tv, Integer.valueOf(100 + (int) sum));
    }
    check("w42cap:stm6-validate", t6.validate(), trace.toString());
    check("w42cap:stm6-commit", t6.finish(f, false) == StmTxn.Outcome.COMMITTED, trace.toString());
    StmTxn pooled6 = f.stmTxnCache;
    check("w42cap:stm6-pooled", pooled6 != null, "no pooled txn");
    if (pooled6 != null) {
      check("w42cap:stm6-hygiene",
          pooled6.readsSnapshot().isEmpty() && !pooled6.flatScratchRetainedForTest(), "retained");
    }
    // 9-TVar: general path through the same outlined reset arms.
    TVar[] nine = newTVars(9, Integer.valueOf(0), trace);
    StmTxn t9 = StmTxn.acquire(f, trace);
    for (int i = 0; i < nine.length; i++) {
      t9.write(nine[i], Integer.valueOf(200 + i));
    }
    check("w42cap:stm9-commit", t9.finish(f, false) == StmTxn.Outcome.COMMITTED, trace.toString());
    boolean ok9 = true;
    for (int i = 0; i < nine.length; i++) {
      ok9 &= Integer.valueOf(200 + i).equals(nine[i].readRaw());
    }
    check("w42cap:stm9-values", ok9, "mismatch");
  }

  private static void stmConflictAbort() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar tv = new TVar(Integer.valueOf(0), trace);
    StmTxn loser = StmTxn.acquire(f, trace);
    loser.read(tv);
    StmTxn winner = StmTxn.acquire(f, trace);
    winner.write(tv, Integer.valueOf(1));
    check("w42cap:conflict-winner",
        winner.finish(f, false) == StmTxn.Outcome.COMMITTED, trace.toString());
    loser.write(tv, Integer.valueOf(2));
    check("w42cap:conflict-loser-aborts",
        loser.finish(f, false) != StmTxn.Outcome.COMMITTED, trace.toString());
    check("w42cap:conflict-value", Integer.valueOf(1).equals(tv.readRaw()), "" + tv.readRaw());
  }

  // ------------------------------------------------------- contention (+ live)

  private static void mvarThreadConservation() throws Exception {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int rounds = 2000;
    final AtomicInteger consumed = new AtomicInteger();
    final long[] sums = new long[1];
    Thread producer = new Thread(() -> {
      Fiber f = bareFiber();
      int sent = 0;
      while (sent < rounds) {
        f.r[1] = Integer.valueOf(sent);
        if (mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L) {
          sent++;
        } else {
          Thread.yield();
        }
      }
    });
    Thread consumer = new Thread(() -> {
      Fiber f = bareFiber();
      int got = 0;
      long sum = 0;
      while (got < rounds) {
        if (mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L) {
          sum += ((Integer) f.r[0]).intValue();
          got++;
        } else {
          Thread.yield();
        }
      }
      sums[0] = sum;
      consumed.set(got);
    });
    producer.start();
    consumer.start();
    producer.join(120_000);
    consumer.join(120_000);
    check("w42cap:threads-join", !producer.isAlive() && !consumer.isAlive(), "thread stuck");
    check("w42cap:threads-count", consumed.get() == rounds, "got=" + consumed.get());
    long expect = (long) rounds * (rounds - 1) / 2;
    check("w42cap:threads-conserve", sums[0] == expect, "sum=" + sums[0]);
    check("w42cap:threads-drained", mv.waiters() == 0 && mv.isEmpty(), "");
  }
}
