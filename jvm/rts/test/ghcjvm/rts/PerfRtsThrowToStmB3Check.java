// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * B3 check for the {@code perf-rts-throwto-stm-b3} slice (Goal 0005
 * {@code perf-parity-100pct}).
 *
 * <p>High-impact, 100% general-purpose B3 costs removed from the eleven owned
 * files (no benchmark, symbol, or workload names anywhere: INV-QUAL-006):
 *
 * <ul>
 *   <li>{@link Stm}: the four identical retry-arm sequences funnel through
 *       the shared {@link Stm#armResume} helper; the outside-transaction and
 *       not-a-function diagnostics live in cold builders.</li>
 *   <li>{@link StmCatchOps}: the stale-nest repair faults live in cold
 *       builders (one site per message instead of inline copies).</li>
 *   <li>{@link StmRetryGroup}: the constructor refusal lives in a cold
 *       builder.</li>
 *   <li>{@link ThreadCensus}: the two collect entries share one
 *       outcome-assembly site per terminal outcome.</li>
 *   <li>{@link ThreadId}: the contended miss (lock, re-check, validate,
 *       allocate) lives in the cold {@code forFiberCold} builder; the hot
 *       entry keeps only the volatile memo load and the identity fast-hit.</li>
 *   <li>{@link ThreadLabelOps}: all four refusals share one cold builder.</li>
 *   <li>{@link ThrowToBlocker}: both refusals share one cold builder.</li>
 *   <li>{@link ThrowToWaitIndex}: the pair-level unlink end and the re-park
 *       prune drop every matching edge in one iterator pass (no repeated
 *       re-scan per stale edge); the shared byTarget-side removal lives in
 *       one helper.</li>
 *   <li>{@link TimeoutOps}: queue maintenance runs one locked scan per
 *       mutation (remove plus minimum recompute together) instead of a
 *       remove scan plus a second full refresh scan.</li>
 *   <li>{@link WaitEdge}: every settle path is already a single lock-free
 *       instruction; anchor only.</li>
 *   <li>{@link Waker}: the interface shape is already minimal; anchor only.</li>
 * </ul>
 *
 * <p>Every hot method stays {@code <= 325} B of HotSpot C2 {@code
 * FreqInlineSize} bytecode, measured from the compiled class bytes.
 * Locking, fences, delivery, masking, interruptibility, black-hole update,
 * and STM validate/commit semantics are unchanged (INV-RTS-001/002/004,
 * INV-STACK-001..005). See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_throwto_stm_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the new cold/shared helpers exist by reflection and the
 *       C2 budget pins hold (every hot method {@code <= 325} B). Pre-fix
 *       sources lack the helpers and carry the inline copies.</li>
 *   <li>positive (+): valid behavior that must stay green — STM
 *       commit/read/orElse/retry-arm paths, ThreadId memo identity and
 *       ordering, label round-trips, retry-group claim/cancel, census epoch
 *       lifecycle, wait-index link/unlink/drain, blocker park/cancel,
 *       timeout arm/fire/complete/catch, wait-edge settle, waker shape, and
 *       ns/op timing.</li>
 *   <li>negative (-): null/foreign/mismatched/unset inputs fail closed with
 *       the exact pre-fix messages and statuses (INV-TEST-003: refusal legs
 *       stay unconditional in every mode).</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; one leg-group name runs
 * that group ({@code sizes}, {@code reg}, {@code pos}, {@code neg},
 * {@code timing}); any other argument list is refused with exit code 2.
 * The timing group scales down under {@code -Xint}.
 */
public final class PerfRtsThrowToStmB3Check {
  private PerfRtsThrowToStmB3Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static void expectMessage(String name, String want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.equals(t.getMessage()));
      return;
    }
    check(name, false);
  }

  private static boolean isXint() {
    for (String arg : java.lang.management.ManagementFactory.getRuntimeMXBean()
        .getInputArguments()) {
      if (arg.equals("-Xint")) {
        return true;
      }
    }
    return false;
  }

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String res;
    if (cls.getEnclosingClass() != null) {
      res = cls.getEnclosingClass().getSimpleName() + "$" + cls.getSimpleName() + ".class";
    } else {
      res = cls.getSimpleName() + ".class";
    }
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    java.lang.classfile.ClassModel cm = java.lang.classfile.ClassFile.of().parse(bytes);
    int best = -1;
    for (java.lang.classfile.MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = code.get().elementList().stream()
          .mapToInt(e -> e instanceof java.lang.classfile.Instruction ins ? ins.sizeInBytes()
              : 0)
          .sum();
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + cls.getName() + "#" + name);
    }
    return best;
  }

  private static Scheduler freshScheduler() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.clear();
    }
    return s;
  }

  private static void closeScheduler(Scheduler s) {
    s.unbindCarrier(0);
    s.shutdown();
  }

  private static HsException userEx(String payload) {
    return new HsException(HsException.USER, payload);
  }

  private static WaitEdge freshEdge(Fiber f, Object resource, WaitEdge.Kind kind) {
    return new WaitEdge(
        kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, f, 0L);
  }

  public static void main(String[] argv) throws Exception {
    if (argv.length == 0) {
      sizesLeg();
      regLeg();
      posLeg();
      negLeg();
      timingLeg();
    } else if (argv.length == 1) {
      switch (argv[0]) {
        case "sizes" -> sizesLeg();
        case "reg" -> regLeg();
        case "pos" -> posLeg();
        case "neg" -> negLeg();
        case "timing" -> timingLeg();
        default -> {
          System.out.println("usage: PerfRtsThrowToStmB3Check [sizes|reg|pos|neg|timing]");
          System.exit(2);
        }
      }
    } else {
      System.out.println("usage: PerfRtsThrowToStmB3Check [sizes|reg|pos|neg|timing]");
      System.exit(2);
    }
    if (failures == 0) {
      System.out.println("ok perf-rts-throwto-stm-b3-triad (" + checks + " checks)");
    }
    System.exit(failures == 0 ? 0 : 1);
  }

  /**
   * Hot fast-path methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B), measured from the compiled class bytes. Cold builders (Stm
   * refusal/fault/arm helpers, catchSTM repair faults, ThreadId miss path,
   * census outcome builders, timeout scrub/select helpers) and the cold
   * stale-nest repair walk ({@code StmCatchOps.restartOuter}) are
   * deliberately excluded: they run once per cold trajectory and must never
   * bloat the hot entries.
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.Stm", "note", "b3-code-stm-note"},
    {"ghcjvm.rts.Stm", "readTVarIO", "b3-code-stm-readTVarIO"},
    {"ghcjvm.rts.Stm", "readTVar", "b3-code-stm-readTVar"},
    {"ghcjvm.rts.Stm", "writeTVar", "b3-code-stm-writeTVar"},
    {"ghcjvm.rts.Stm", "retry", "b3-code-stm-retry"},
    {"ghcjvm.rts.Stm", "enterNullaryAction", "b3-code-stm-enterNullaryAction"},
    {"ghcjvm.rts.Stm", "atomically", "b3-code-stm-atomically"},
    {"ghcjvm.rts.Stm", "resumeIfPending", "b3-code-stm-resumeIfPending"},
    {"ghcjvm.rts.Stm", "clearResume", "b3-code-stm-clearResume"},
    {"ghcjvm.rts.Stm", "atomicallyValue", "b3-code-stm-atomicallyValue"},
    {"ghcjvm.rts.Stm", "orElse", "b3-code-stm-orElse"},
    {"ghcjvm.rts.Stm", "finishMerged", "b3-code-stm-finishMerged"},
    {"ghcjvm.rts.Stm", "cancel", "b3-code-stm-cancel"},
    {"ghcjvm.rts.StmCatchOps", "abortChild", "b3-code-catch-abortChild"},
    {"ghcjvm.rts.StmCatchOps", "rerun", "b3-code-catch-rerun"},
    {"ghcjvm.rts.StmCatchOps", "enterHandler", "b3-code-catch-enterHandler"},
    {"ghcjvm.rts.StmRetryGroup", "tryClaimWake", "b3-code-group-tryClaimWake"},
    {"ghcjvm.rts.StmRetryGroup", "tryCancel", "b3-code-group-tryCancel"},
    {"ghcjvm.rts.StmRetryGroup", "isCancelled", "b3-code-group-isCancelled"},
    {"ghcjvm.rts.StmRetryGroup", "tryClaimWakeUnderLock", "b3-code-group-claimUnderLock"},
    {"ghcjvm.rts.StmRetryGroup", "tryCancelUnderLock", "b3-code-group-cancelUnderLock"},
    {"ghcjvm.rts.StmRetryGroup", "isCancelledUnderLock", "b3-code-group-cancelledUnderLock"},
    {"ghcjvm.rts.StmRetryGroup", "fiber", "b3-code-group-fiber"},
    {"ghcjvm.rts.StmRetryGroup", "canonical", "b3-code-group-canonical"},
    {"ghcjvm.rts.ThreadCensus", "collect", "b3-code-census-collect"},
    {"ghcjvm.rts.ThreadCensus", "collectRuntime", "b3-code-census-collectRuntime"},
    {"ghcjvm.rts.ThreadCensus", "begin", "b3-code-census-begin"},
    {"ghcjvm.rts.ThreadCensus$Epoch", "bind", "b3-code-epoch-bind"},
    {"ghcjvm.rts.ThreadCensus$Epoch", "publish", "b3-code-epoch-publish"},
    {"ghcjvm.rts.ThreadCensus$Epoch", "close", "b3-code-epoch-close"},
    {"ghcjvm.rts.ThreadCensus$Epoch", "scheduler", "b3-code-epoch-scheduler"},
    {"ghcjvm.rts.ThreadCensus$Epoch", "generation", "b3-code-epoch-generation"},
    {"ghcjvm.rts.ThreadId", "forFiber", "b3-code-threadid-forFiber"},
    {"ghcjvm.rts.ThreadId", "equals", "b3-code-threadid-equals"},
    {"ghcjvm.rts.ThreadId", "hashCode", "b3-code-threadid-hashCode"},
    {"ghcjvm.rts.ThreadId", "compareTo", "b3-code-threadid-compareTo"},
    {"ghcjvm.rts.ThreadId", "toString", "b3-code-threadid-toString"},
    {"ghcjvm.rts.ThreadLabelOps", "setLabel", "b3-code-label-setLabel"},
    {"ghcjvm.rts.ThreadLabelOps", "label", "b3-code-label-label"},
    {"ghcjvm.rts.ThreadLabelOps", "isCurrentThreadBound", "b3-code-label-isBound"},
    {"ghcjvm.rts.ThreadLabelOps", "rtsSupportsBoundThreads", "b3-code-label-supports"},
    {"ghcjvm.rts.ThrowToBlocker", "link", "b3-code-blocker-link"},
    {"ghcjvm.rts.ThrowToBlocker", "cancel", "b3-code-blocker-cancel"},
    {"ghcjvm.rts.ThrowToBlocker", "arrangePark", "b3-code-blocker-arrangePark"},
    {"ghcjvm.rts.ThrowToWaitIndex", "link", "b3-code-idx-link"},
    {"ghcjvm.rts.ThrowToWaitIndex", "unlink", "b3-code-idx-unlink"},
    {"ghcjvm.rts.ThrowToWaitIndex", "hasSender", "b3-code-idx-hasSender"},
    {"ghcjvm.rts.ThrowToWaitIndex", "hasWaiters", "b3-code-idx-hasWaiters"},
    {"ghcjvm.rts.ThrowToWaitIndex", "removeAll", "b3-code-idx-removeAll"},
    {"ghcjvm.rts.ThrowToWaitIndex", "size", "b3-code-idx-size"},
    {"ghcjvm.rts.ThrowToWaitIndex", "isEmpty", "b3-code-idx-isEmpty"},
    {"ghcjvm.rts.ThrowToWaitIndex", "clear", "b3-code-idx-clear"},
    {"ghcjvm.rts.ThrowToWaitIndex", "removeSender", "b3-code-idx-removeSender"},
    {"ghcjvm.rts.ThrowToWaitIndex", "dropFromTarget", "b3-code-idx-dropFromTarget"},
    {"ghcjvm.rts.TimeoutOps", "enterTimeout", "b3-code-timeout-enter"},
    {"ghcjvm.rts.TimeoutOps", "arm", "b3-code-timeout-arm"},
    {"ghcjvm.rts.TimeoutOps", "cancelAndPrune", "b3-code-timeout-cancel"},
    {"ghcjvm.rts.TimeoutOps", "completeAndWrap", "b3-code-timeout-complete"},
    {"ghcjvm.rts.TimeoutOps", "catchTimeout", "b3-code-timeout-catch"},
    {"ghcjvm.rts.TimeoutOps", "fireDue", "b3-code-timeout-fireDue"},
    {"ghcjvm.rts.TimeoutOps", "deliver", "b3-code-timeout-deliver"},
    {"ghcjvm.rts.TimeoutOps", "entryForMessage", "b3-code-timeout-entryFor"},
    {"ghcjvm.rts.TimeoutOps", "hasDueFast", "b3-code-timeout-hasDueFast"},
    {"ghcjvm.rts.TimeoutOps$Queue", "removeAndRefresh", "b3-code-queue-removeRefresh"},
    {"ghcjvm.rts.TimeoutOps$Queue", "selectDueLocked", "b3-code-queue-selectDue"},
    {"ghcjvm.rts.TimeoutOps$Queue", "hasDueFast", "b3-code-queue-hasDueFast"},
    {"ghcjvm.rts.WaitEdge", "state", "b3-code-edge-state"},
    {"ghcjvm.rts.WaitEdge", "tryAwake", "b3-code-edge-tryAwake"},
    {"ghcjvm.rts.WaitEdge", "awakeUnderLock", "b3-code-edge-awakeUnderLock"},
    {"ghcjvm.rts.WaitEdge", "tryCancel", "b3-code-edge-tryCancel"},
  };

  private static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check(entry[2] + "=" + bytes, bytes <= 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("b3-code-budget-all", worst > 0 && worst <= 325);
  }

  // ---- regression: structural repair-site pins ---------------------------

  private static void hasMethod(String leg, Class<?> cls, String name, Class<?>... params) {
    try {
      cls.getDeclaredMethod(name, params);
      check(leg, true);
    } catch (NoSuchMethodException e) {
      check(leg, false);
    }
  }

  private static void regLeg() throws Exception {
    // Stm: the four retry-arm sequences share one helper; the diagnostics
    // live in cold builders. Failed before (inline copies, no helpers).
    hasMethod("b3-refl-stm-armResume", Stm.class, "armResume",
        Fiber.class, List.class, java.util.function.Supplier.class);
    hasMethod("b3-refl-stm-failOutside", Stm.class, "failOutsideTxn", String.class);
    hasMethod("b3-refl-stm-faultNotFunction", Stm.class, "faultNotFunction", Fiber.class);
    // StmCatchOps: one cold builder per repair message.
    hasMethod("b3-refl-catch-noAtomically", StmCatchOps.class, "faultNoAtomically", Fiber.class);
    hasMethod("b3-refl-catch-badSegment", StmCatchOps.class, "faultBadSegment", Fiber.class);
    hasMethod("b3-refl-catch-badUpdate", StmCatchOps.class, "faultBadUpdate", Fiber.class);
    // StmRetryGroup: constructor refusal outlined.
    hasMethod(
        "b3-refl-group-rejectNull", StmRetryGroup.class, "rejectNullGroup");
    // ThreadCensus: one outcome-assembly site per terminal outcome.
    hasMethod("b3-refl-census-stale", ThreadCensus.class, "staleResult",
        WeakTrace.PassResult.class);
    hasMethod("b3-refl-census-published", ThreadCensus.class, "publishedResult",
        WeakTrace.PassResult.class);
    hasMethod("b3-refl-census-snapshotFailed", ThreadCensus.class, "snapshotFailedResult",
        RootSnapshot.SnapshotFailedException.class);
    boolean staleReason;
    try {
      java.lang.reflect.Field f = ThreadCensus.class.getDeclaredField("STALE_REASON");
      f.setAccessible(true);
      staleReason = f.getType() == String.class
          && "epoch superseded, consumed, or evidence mismatch".equals(f.get(null));
    } catch (ReflectiveOperationException e) {
      staleReason = false;
    }
    check("b3-refl-census-staleReason", staleReason);
    // ThreadId: the contended miss lives out of line.
    hasMethod("b3-refl-threadid-cold", ThreadId.class, "forFiberCold", Fiber.class);
    hasMethod("b3-refl-threadid-rejectNull", ThreadId.class, "rejectNullFiber");
    hasMethod("b3-refl-threadid-foreign", ThreadId.class, "foreignMemo", Fiber.class);
    hasMethod("b3-refl-threadid-noScheduler", ThreadId.class, "rejectNoScheduler", Fiber.class);
    hasMethod("b3-refl-threadid-unassigned", ThreadId.class, "rejectUnassigned", Fiber.class);
    // ThreadLabelOps: one refusal builder for all four entries.
    hasMethod("b3-refl-label-rejectNull", ThreadLabelOps.class, "rejectNull", String.class);
    // ThrowToBlocker: both refusals share one builder.
    hasMethod("b3-refl-blocker-rejectNull", ThrowToBlocker.class, "rejectNull", String.class);
    // ThrowToWaitIndex: single-pass removal shares one byTarget-side helper.
    hasMethod(
        "b3-refl-idx-dropFromTarget", ThrowToWaitIndex.class, "dropFromTarget",
        Class.forName("ghcjvm.rts.ThrowToWaitIndex$WaitEntry"));
    // TimeoutOps: one locked scan per queue mutation.
    hasMethod("b3-refl-timeout-removeRefresh", TimeoutOps.Queue.class, "removeAndRefresh",
        TimeoutOps.TimeoutEntry.class);
    hasMethod("b3-refl-timeout-scrubAfter", TimeoutOps.class, "scrubAfterComplete",
        TimeoutOps.TimeoutEntry.class);
    hasMethod("b3-refl-timeout-selectDue", TimeoutOps.Queue.class, "selectDueLocked", long.class);
    // Guards: WaitEdge still settles lock-free via one VarHandle; Waker is
    // still a single-abstract-method interface. These held before and hold
    // after (no regression either way).
    boolean varHandle;
    try {
      java.lang.reflect.Field f = WaitEdge.class.getDeclaredField("STATE");
      varHandle = java.lang.invoke.VarHandle.class.isAssignableFrom(f.getType());
    } catch (ReflectiveOperationException e) {
      varHandle = false;
    }
    check("b3-refl-edge-varhandle", varHandle);
    check("b3-refl-waker-sam",
        Waker.class.isInterface() && Waker.class.getDeclaredMethods().length == 1
            && Waker.class.getDeclaredMethods()[0].getName().equals("postToOwner"));
  }

  // ---- positive (+): valid behavior stays green --------------------------

  private static void posLeg() {
    // STM commit / read-your-writes / value / orElse.
    {
      Scheduler s = freshScheduler();
      try {
        Fiber f = s.newFiber(0);
        List<String> trace = new ArrayList<>();
        TVar tv = Stm.newTVar("v0", trace);
        StmTxn.Outcome out = Stm.atomically(f, trace, txn -> txn.write(tv, "v1"));
        check("b3-pos-stm-commit", out == StmTxn.Outcome.COMMITTED);
        List<String> seen = new ArrayList<>();
        StmTxn.Outcome out2 = Stm.atomically(f, trace, txn -> seen.add((String) txn.read(tv)));
        check("b3-pos-stm-read", out2 == StmTxn.Outcome.COMMITTED
            && seen.size() == 1 && "v1".equals(seen.get(0)));
        check("b3-pos-stm-readTVarIO", "v1".equals(Stm.readTVarIO(tv)));
        Stm.Result<String> res = Stm.atomicallyValue(f, trace, txn -> {
          txn.write(tv, "v2");
          return "done";
        });
        check("b3-pos-stm-value",
            res.outcome == StmTxn.Outcome.COMMITTED && "done".equals(res.value)
                && "v2".equals(Stm.readTVarIO(tv)));
        StmTxn.Outcome left = Stm.orElse(f, trace,
            txn -> txn.write(tv, "L"), txn -> txn.write(tv, "R"));
        check("b3-pos-stm-orelse-left",
            left == StmTxn.Outcome.COMMITTED && "L".equals(Stm.readTVarIO(tv)));
        StmTxn.Outcome right = Stm.orElse(f, trace,
            txn -> {
              txn.read(tv);
              txn.requestRetry();
            },
            txn -> txn.write(tv, "R"));
        check("b3-pos-stm-orelse-right",
            right == StmTxn.Outcome.COMMITTED && "R".equals(Stm.readTVarIO(tv)));
      } finally {
        closeScheduler(s);
      }
    }
    // STM retry parks, arms the resume body, and cancels cleanly.
    {
      Scheduler s = freshScheduler();
      try {
        TVar tx = new TVar(0L, StmTxn.NO_TRACE);
        TVar ty = new TVar(0L, StmTxn.NO_TRACE);
        Fiber a = s.newFiber(0);
        a.next = ContinueResume.frame();
        synchronized (RtsLock.LOCK) {
          s.caps.get(0).runq.remove(a);
          a.runQueueCap = -1;
        }
        StmTxn.Outcome parked = Stm.atomically(a, StmTxn.NO_TRACE, txn -> {
          long x = (Long) txn.read(tx);
          txn.read(ty);
          if (x == 0L) {
            Stm.retry();
          }
        });
        check("b3-pos-stm-retry-parked",
            parked == StmTxn.Outcome.RETRY && a.state == FiberState.BLOCKED);
        check("b3-pos-stm-resume-armed", a.stmResumeBody != null);
        Stm.cancel(a);
        check("b3-pos-stm-cancel-clears", a.stmResumeBody == null);
      } finally {
        closeScheduler(s);
      }
    }
    // ThreadId memo identity, equality, ordering, and rendering.
    {
      Scheduler s = freshScheduler();
      try {
        Fiber f = s.newFiber(0);
        Fiber g = s.newFiber(0);
        ThreadId h = ThreadId.forFiber(f);
        check("b3-pos-threadid-memo", ThreadId.forFiber(f) == h);
        ThreadId i = ThreadId.forFiber(g);
        check("b3-pos-threadid-distinct", i != h && !i.equals(h) && h.equals(h));
        check("b3-pos-threadid-hash",
            h.hashCode() == System.identityHashCode(f) && !h.equals("x"));
        check("b3-pos-threadid-order",
            (h.compareTo(i) < 0) == (f.id < g.id)
                && (i.compareTo(h) > 0) == (g.id > f.id)
                && h.compareTo(h) == 0);
        check("b3-pos-threadid-show", ("ThreadId " + f.id).equals(h.toString()));
      } finally {
        closeScheduler(s);
      }
    }
    // Labels: unset reads null, set aliases by reference, relabel replaces.
    {
      Scheduler s = freshScheduler();
      try {
        Fiber f = s.newFiber(0);
        ThreadId h = ThreadId.forFiber(f);
        check("b3-pos-label-unset", ThreadLabelOps.label(h) == null);
        ByteArray b = new ByteArray(4);
        ThreadLabelOps.setLabel(h, b);
        check("b3-pos-label-roundtrip", ThreadLabelOps.label(h) == b);
        ByteArray c = new ByteArray(4);
        ThreadLabelOps.setLabel(h, c);
        check("b3-pos-label-relabel", ThreadLabelOps.label(h) == c);
        check("b3-pos-label-supports", ThreadLabelOps.rtsSupportsBoundThreads() == 0L);
        Fiber plain = new Fiber(1000L, 64, false);
        check("b3-pos-bound-unbound", ThreadLabelOps.isCurrentThreadBound(plain) == 0L);
        plain.osBound = true;
        check("b3-pos-bound-bound", ThreadLabelOps.isCurrentThreadBound(plain) == 1L);
      } finally {
        closeScheduler(s);
      }
    }
    // Retry groups: exactly-once claim, cancel, and under-lock endpoints.
    {
      Scheduler s = freshScheduler();
      try {
        Fiber f = s.newFiber(0);
        WaitEdge edge = freshEdge(f, f, WaitEdge.Kind.STM_RETRY);
        StmRetryGroup grp = new StmRetryGroup(f, edge);
        check("b3-pos-group-fiber", grp.fiber() == f && grp.canonical() == edge);
        check("b3-pos-group-claim", grp.tryClaimWake());
        check("b3-pos-group-claim-once", !grp.tryClaimWake());
        check("b3-pos-group-cancel-after-claim", !grp.tryCancel() && !grp.isCancelled());
        StmRetryGroup grp2 = new StmRetryGroup(f, edge);
        check("b3-pos-group-cancel", grp2.tryCancel() && grp2.isCancelled());
        check("b3-pos-group-claim-after-cancel", !grp2.tryClaimWake());
        StmRetryGroup grp3 = new StmRetryGroup(f, edge);
        synchronized (RtsLock.LOCK) {
          check("b3-pos-group-underlock",
              grp3.tryClaimWakeUnderLock() && !grp3.isCancelledUnderLock()
                  && !grp3.tryCancelUnderLock());
        }
      } finally {
        closeScheduler(s);
      }
    }
    // Census epochs: bind/publish lifecycle without a pass.
    {
      Scheduler s = freshScheduler();
      try {
        ThreadCensus.Epoch e1 = ThreadCensus.begin(s);
        check("b3-pos-epoch-begin", e1.scheduler() == s);
        ThreadCensus.Epoch e2 = ThreadCensus.begin(s);
        check("b3-pos-epoch-supersede", e2.generation() > e1.generation());
        e1.close();
        e2.close();
        check("b3-pos-epoch-close-idempotent", true);
        WeakTrace.PassResult aborted =
            new WeakTrace.PassResult(true, "t", 0, 0, 0, null, null, null);
        ThreadCensus.Epoch e3 = ThreadCensus.begin(s);
        try {
          check("b3-pos-epoch-publish-unbound", !e3.publish(aborted));
        } finally {
          e3.close();
        }
      } finally {
        closeScheduler(s);
      }
    }
    // Wait index: fast slot, map fan-out, single-pass pair ends, re-park.
    {
      Scheduler s = freshScheduler();
      try {
        ThrowToWaitIndex idx = s.throwToWaitIndex;
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        Object b0 = new Object();
        synchronized (RtsLock.LOCK) {
          idx.link(target, sender, b0);
          check("b3-pos-idx-fast-linked",
              idx.size() == 1 && idx.hasSender(sender) && idx.hasWaiters(target));
          idx.link(target, sender, b0);
          check("b3-pos-idx-fast-idempotent", idx.size() == 1);
          idx.unlink(target, sender, b0);
          check("b3-pos-idx-fast-unlinked", idx.isEmpty() && idx.size() == 0);
          idx.unlink(target, sender, b0);
          check("b3-pos-idx-unlink-idempotent", idx.isEmpty());
        }
        Fiber a = s.newFiber(0);
        Fiber b = s.newFiber(0);
        Object ea = new Object();
        Object eb = new Object();
        synchronized (RtsLock.LOCK) {
          idx.link(target, a, ea);
          idx.link(target, b, eb);
          check("b3-pos-idx-map-two", idx.size() == 2 && idx.hasWaiters(target));
          List<Fiber> drained = idx.removeAll(target);
          check("b3-pos-idx-map-drained",
              drained != null && drained.size() == 2
                  && drained.contains(a) && drained.contains(b) && idx.isEmpty());
        }
        Object b1 = new Object();
        Object b2 = new Object();
        Fiber t1 = s.newFiber(0);
        Fiber t2 = s.newFiber(0);
        Fiber r = s.newFiber(0);
        synchronized (RtsLock.LOCK) {
          idx.link(t1, r, b1);
          idx.link(t2, r, b2);
          check("b3-pos-idx-repark-one",
              idx.size() == 1 && !idx.hasWaiters(t1) && idx.hasWaiters(t2));
          idx.unlink(t1, r);
          check("b3-pos-idx-stale-noop", idx.size() == 1 && idx.hasWaiters(t2));
          idx.unlink(t2, r);
          check("b3-pos-idx-pair-clears", idx.isEmpty());
          idx.link(t1, r, b1);
          idx.removeSender(r);
          check("b3-pos-idx-removeSender", idx.isEmpty() && !idx.hasSender(r));
          idx.link(t1, r, b1);
          idx.clear();
          check("b3-pos-idx-clear", idx.isEmpty());
        }
      } finally {
        closeScheduler(s);
      }
    }
    // Blocker: park publishes one edge; revoke wins once; stale loses.
    {
      Scheduler s = freshScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        HsException ex = userEx("x");
        AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
        ThrowToBlocker blocker =
            new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, true);
        ThrowToBlocker.arrangePark(sender, blocker);
        Object token = sender.waitToken;
        boolean parked;
        synchronized (RtsLock.LOCK) {
          parked = sender.state == FiberState.BLOCKED && sender.blockedOn == blocker
              && s.throwToWaitIndex.hasSender(sender);
        }
        check("b3-pos-blocker-parked", parked && token != null);
        check("b3-pos-blocker-cancel-stale",
            blocker.cancel(sender, freshEdge(sender, target, WaitEdge.Kind.THROWTO_SENDER))
                == CancelResult.LOST);
        check("b3-pos-blocker-cancel-revoked",
            blocker.cancel(sender, token) == CancelResult.REMOVED);
        check("b3-pos-blocker-cancel-second",
            blocker.cancel(sender, token) == CancelResult.LOST);
        synchronized (RtsLock.LOCK) {
          if (sender.blockedOn == blocker) {
            sender.blockedOn = null;
          }
          if (sender.lastThrowToWaitIndex != null) {
            sender.lastThrowToWaitIndex.removeSender(sender);
            sender.lastThrowToWaitIndex = null;
          }
        }
        sender.waitToken = null;
        check("b3-pos-blocker-cleanup", s.throwToWaitIndex.isEmpty());
      } finally {
        closeScheduler(s);
      }
    }
    // Timeout: gates, arm/cancel, fire/deliver, complete/wrap, catch, lookup.
    {
      Scheduler s = freshScheduler();
      try {
        TimeoutOps.Queue q = s.timeoutQueue();
        Fiber f = new Fiber(1000L, 64, false);
        Object nothing = new Object();
        check("b3-pos-timeout-fallback-box",
            TimeoutOps.enterTimeout(f, "nope", null, TimeoutOps.POP_INFO,
                TimeoutOps.POP_INFO, nothing) == TimeoutOps.FALLBACK);
        check("b3-pos-timeout-fallback-negative",
            TimeoutOps.enterTimeout(f, new Con.W1(TimeoutOps.POP_INFO, -5L), null,
                TimeoutOps.POP_INFO, TimeoutOps.POP_INFO, nothing)
                == TimeoutOps.FALLBACK);
        int zero = TimeoutOps.enterTimeout(f, new Con.W1(TimeoutOps.POP_INFO, 0L), null,
            TimeoutOps.POP_INFO, TimeoutOps.POP_INFO, nothing);
        check("b3-pos-timeout-zero",
            zero == Abi.RETURN && f.r[0] == nothing && f.r[1] == null);
        Fiber target = s.newFiber(0);
        TimeoutOps.TimeoutEntry armed =
            TimeoutOps.arm(q, target, 100_000L, TimeoutOps.POP_INFO, nothing);
        boolean queued;
        synchronized (RtsLock.LOCK) {
          queued = q.entries.contains(armed) && q.nextDeadlineNanos != Long.MAX_VALUE;
        }
        check("b3-pos-timeout-armed", queued && !armed.cancelled && !armed.consumed);
        TimeoutOps.cancelAndPrune(armed);
        boolean pruned;
        synchronized (RtsLock.LOCK) {
          pruned = !q.entries.contains(armed) && q.nextDeadlineNanos == Long.MAX_VALUE;
        }
        check("b3-pos-timeout-cancelled", pruned && armed.cancelled);
        TimeoutOps.cancelAndPrune(armed);
        check("b3-pos-timeout-cancel-idempotent", armed.cancelled && q.entries.isEmpty());
        TimeoutOps.TimeoutEntry due = TimeoutOps.arm(q, target, 0L, TimeoutOps.POP_INFO, nothing);
        int fired = TimeoutOps.fireDue(q);
        boolean drained;
        synchronized (RtsLock.LOCK) {
          drained = q.entries.isEmpty() && q.nextDeadlineNanos == Long.MAX_VALUE;
        }
        check("b3-pos-timeout-fired", fired == 1 && due.fired && drained);
        synchronized (RtsLock.LOCK) {
          s.caps.get(0).inbox.clear();
        }
        Fiber fin = new Fiber(1000L, 64, false);
        fin.r[0] = "v";
        TimeoutOps.TimeoutEntry done =
            TimeoutOps.arm(q, target, 100_000L, TimeoutOps.POP_INFO, nothing);
        TimeoutOps.completeAndWrap(fin, done);
        check("b3-pos-timeout-complete",
            done.consumed && done.cancelled && q.entries.isEmpty()
                && fin.r[0] instanceof Con.R1 && fin.r[1] == null);
        Fiber h = new Fiber(1000L, 64, false);
        h.pushInfo(Stop.frame(0, 0));
        TimeoutOps.TimeoutEntry match =
            TimeoutOps.arm(q, target, 100_000L, TimeoutOps.POP_INFO, nothing);
        int caught = TimeoutOps.catchTimeout(h, match, match);
        check("b3-pos-timeout-caught",
            caught == Abi.RETURN && h.r[0] == nothing && h.r[1] == null
                && q.entries.isEmpty());
        check("b3-pos-timeout-entryFor-null", TimeoutOps.entryForMessage(null) == null);
        Fiber mSender = new Fiber(1000L, 64, false);
        MessageThrowTo other = new MessageThrowTo(target, mSender, userEx("y"), true);
        check("b3-pos-timeout-entryFor-other",
            TimeoutOps.entryForMessage(other) == null);
        check("b3-pos-timeout-hasDueFast-null", !TimeoutOps.hasDueFast(null));
      } finally {
        closeScheduler(s);
      }
    }
    // Wait edges: exactly-once settle in both directions plus release store.
    {
      Scheduler s = freshScheduler();
      try {
        Fiber f = s.newFiber(0);
        WaitEdge e = freshEdge(f, f, WaitEdge.Kind.STM_RETRY);
        check("b3-pos-edge-blocked", e.state() == WaitEdge.State.BLOCKED);
        check("b3-pos-edge-awake", e.tryAwake() && e.state() == WaitEdge.State.AWAKE);
        check("b3-pos-edge-awake-once", !e.tryAwake() && !e.tryCancel());
        WaitEdge c = freshEdge(f, f, WaitEdge.Kind.TIMER);
        check("b3-pos-edge-cancel", c.tryCancel() && c.state() == WaitEdge.State.CANCELLED);
        check("b3-pos-edge-cancel-once", !c.tryCancel() && !c.tryAwake());
        WaitEdge u = freshEdge(f, f, WaitEdge.Kind.MVAR);
        synchronized (RtsLock.LOCK) {
          u.awakeUnderLock();
        }
        check("b3-pos-edge-release",
            u.state() == WaitEdge.State.AWAKE && !u.tryAwake());
      } finally {
        closeScheduler(s);
      }
    }
    // Waker: the funnel stays a single-method recording post.
    {
      List<Message> inbox = new ArrayList<>();
      Waker w = (fiber, message) -> inbox.add(message);
      Scheduler s = freshScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        MessageThrowTo m = new MessageThrowTo(target, sender, userEx("z"), true);
        w.postToOwner(target, m);
        check("b3-pos-waker-post", inbox.size() == 1 && inbox.get(0) == m);
      } finally {
        closeScheduler(s);
      }
    }
  }

  // ---- negative (-): refusals fail closed, messages verbatim --------------

  private static void negLeg() {
    Scheduler s = freshScheduler();
    try {
      Fiber f = s.newFiber(0);
      TVar tv = Stm.newTVar("v");
      // Outside-transaction primops fail with the exact pre-fix messages.
      expectThrow("b3-neg-stm-read-outside-type", IllegalStateException.class,
          () -> {
            Stm.readTVar(f, tv);
          });
      expectMessage("b3-neg-stm-read-outside-msg", "readTVar# outside atomically#",
          () -> {
            Stm.readTVar(f, tv);
          });
      expectThrow("b3-neg-stm-write-outside-type", IllegalStateException.class,
          () -> {
            Stm.writeTVar(f, tv, "x");
          });
      expectMessage("b3-neg-stm-write-outside-msg", "writeTVar# outside atomically#",
          () -> {
            Stm.writeTVar(f, tv, "x");
          });
      // Non-function STM actions fault loudly with the verbatim message.
      Fiber g = new Fiber(1000L, 64, false);
      int st = Stm.enterNullaryAction(g, 42);
      check("b3-neg-stm-not-function",
          st == Abi.FAULT && "STM action is not a function value".equals(g.faultMessage()));
      // RetrySignal is the exact shared carrier.
      expectThrow("b3-neg-stm-retry-signal", Stm.RetrySignal.class, () -> Stm.retry());
      try {
        Stm.retry();
        check("b3-neg-stm-retry-identity", false);
      } catch (Stm.RetrySignal r) {
        check("b3-neg-stm-retry-identity", r == Stm.RetrySignal.INSTANCE);
      }
      // CatchSTM child abort is null-safe on both sides.
      StmCatchOps.abortChild(null, null);
      StmTxn txn = StmTxn.acquire(f, new ArrayList<>());
      try {
        StmCatchOps.abortChild(null, txn);
        StmCatchOps.abortChild(txn, null);
        check("b3-neg-catch-abort-nullsafe", true);
      } finally {
        txn.finish(f, false);
      }
      // ThreadId: null, foreign memo, allocator-unowned, id-unassigned.
      expectMessage("b3-neg-threadid-null", "ThreadId.forFiber fiber",
          () -> {
            ThreadId.forFiber(null);
          });
      Fiber owned = s.newFiber(0);
      Fiber alien = s.newFiber(0);
      ThreadId foreign = ThreadId.forFiber(alien);
      owned.threadId = foreign;
      expectThrow("b3-neg-threadid-foreign", IllegalStateException.class,
          () -> {
            ThreadId.forFiber(owned);
          });
      owned.threadId = null;
      Fiber bare = new Fiber(1000L, 64, false);
      expectMessage("b3-neg-threadid-noScheduler",
          "ThreadId.forFiber: fiber " + bare.id + " has no scheduler",
          () -> {
            ThreadId.forFiber(bare);
          });
      Fiber zero = s.newFiber(0);
      int savedId = zero.id;
      zero.id = 0;
      try {
        expectMessage("b3-neg-threadid-unassigned",
            "ThreadId.forFiber: fiber id 0 unassigned",
            () -> {
              ThreadId.forFiber(zero);
            });
      } finally {
        zero.id = savedId;
      }
      expectThrow("b3-neg-threadid-compare-null", NullPointerException.class,
          () -> {
            ThreadId.forFiber(f).compareTo(null);
          });
      // Labels: every null refuses with its verbatim message.
      expectMessage("b3-neg-label-set-holder", "ThreadLabelOps.setLabel holder",
          () -> {
            ThreadLabelOps.setLabel(null, new ByteArray(4));
          });
      expectMessage("b3-neg-label-set-label", "ThreadLabelOps.setLabel label",
          () -> {
            ThreadLabelOps.setLabel(ThreadId.forFiber(f), null);
          });
      expectMessage("b3-neg-label-get-holder", "ThreadLabelOps.label holder",
          () -> {
            ThreadLabelOps.label(null);
          });
      expectMessage("b3-neg-label-bound-null", "ThreadLabelOps.isCurrentThreadBound fiber",
          () -> {
            ThreadLabelOps.isCurrentThreadBound(null);
          });
      // Retry groups: null construction refuses verbatim.
      WaitEdge edge = freshEdge(f, f, WaitEdge.Kind.STM_RETRY);
      expectMessage("b3-neg-group-null-fiber", "StmRetryGroup(fiber, canonical)",
          () -> {
            new StmRetryGroup(null, edge);
          });
      expectMessage("b3-neg-group-null-canonical", "StmRetryGroup(fiber, canonical)",
          () -> {
            new StmRetryGroup(f, null);
          });
      // Census: nulls refuse; double bind and unbound/closed publish fail.
      expectThrow("b3-neg-census-collect-nullSched", NullPointerException.class,
          () -> {
            ThreadCensus.collect(null, f);
          });
      expectThrow("b3-neg-census-collect-nullParked", NullPointerException.class,
          () -> {
            ThreadCensus.collect(s, null);
          });
      expectThrow("b3-neg-census-begin-null", NullPointerException.class,
          () -> {
            ThreadCensus.begin(null);
          });
      ThreadCensus.Epoch epoch = ThreadCensus.begin(s);
      try {
        expectThrow("b3-neg-census-bind-null", NullPointerException.class,
            () -> {
              epoch.bind(null);
            });
        check("b3-neg-census-publish-unbound-aborted",
            !epoch.publish(new WeakTrace.PassResult(true, "t", 0, 0, 0, null, null, null)));
        expectThrow("b3-neg-census-publish-null", NullPointerException.class,
            () -> {
              epoch.publish(null);
            });
      } finally {
        epoch.close();
        epoch.close();
        check("b3-neg-census-close-idempotent", true);
      }
      // Wait index: null links refuse; null unlinks are silent; a sender
      // with no live park cannot link.
      synchronized (RtsLock.LOCK) {
        expectThrow("b3-neg-idx-link-nullTarget", NullPointerException.class,
            () -> {
              s.throwToWaitIndex.link(null, f, new Object());
            });
        expectThrow("b3-neg-idx-link-nullSender", NullPointerException.class,
            () -> {
              s.throwToWaitIndex.link(f, null, new Object());
            });
        expectThrow("b3-neg-idx-link-nullBlocker", NullPointerException.class,
            () -> {
              s.throwToWaitIndex.link(f, f, null);
            });
      }
      Fiber lone = s.newFiber(0);
      synchronized (RtsLock.LOCK) {
        expectThrow("b3-neg-idx-link-noPark", IllegalStateException.class,
            () -> {
              s.throwToWaitIndex.link(f, lone);
            });
        int before = s.throwToWaitIndex.size();
        s.throwToWaitIndex.unlink(null, lone, new Object());
        s.throwToWaitIndex.unlink(f, null, new Object());
        s.throwToWaitIndex.unlink(f, lone, null);
        check("b3-neg-idx-unlink-silent",
            s.throwToWaitIndex.size() == before && s.throwToWaitIndex.isEmpty());
      }
      check("b3-neg-idx-sender-absent", !s.throwToWaitIndex.hasSender(lone));
      check("b3-neg-idx-waiters-absent", !s.throwToWaitIndex.hasWaiters(lone));
      // Blocker and message construction refuse nulls verbatim.
      expectMessage("b3-neg-blocker-nullScheduler", "ThrowToBlocker",
          () -> {
            new ThrowToBlocker(null, new MessageThrowTo(f, lone, userEx("x"), true),
                new AsyncReq(0L, userEx("x"), "audit", f), true);
          });
      expectMessage("b3-neg-blocker-nullMessage", "ThrowToBlocker",
          () -> {
            new ThrowToBlocker(s, null, null, true);
          });
      expectMessage("b3-neg-blocker-arrange-nullSender", "arrangePark",
          () -> {
            ThrowToBlocker.arrangePark(null, null);
          });
      expectMessage("b3-neg-message-nullTarget", "target",
          () -> {
            new MessageThrowTo(null, lone, userEx("x"), true);
          });
      expectMessage("b3-neg-message-nullSender", "sender",
          () -> {
            new MessageThrowTo(f, null, userEx("x"), true);
          });
      expectMessage("b3-neg-message-nullException", "exception",
          () -> {
            new MessageThrowTo(f, lone, null, true);
          });
      // Timeout: null queue probes stay silent.
      check("b3-neg-timeout-fireDue-null", TimeoutOps.fireDue(null) == 0);
      check("b3-neg-timeout-hasDueFast-null", !TimeoutOps.hasDueFast(null));
    } finally {
      closeScheduler(s);
    }
  }

  // ---- timing: steady-state ns/op plus the budget metric ------------------

  private static void timingLeg() {
    int iters = isXint() ? 200 : 20_000;
    // Wait-index link/unlink cycle (fast slot, no allocation).
    {
      Scheduler s = freshScheduler();
      try {
        ThrowToWaitIndex idx = s.throwToWaitIndex;
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        Object b = new Object();
        synchronized (RtsLock.LOCK) {
          idx.link(target, sender, b);
          idx.unlink(target, sender, b);
        }
        long start = System.nanoTime();
        synchronized (RtsLock.LOCK) {
          for (int i = 0; i < iters; i++) {
            idx.link(target, sender, b);
            idx.unlink(target, sender, b);
          }
        }
        long elapsed = System.nanoTime() - start;
        check("b3-timing-link-cycle", idx.isEmpty());
        System.out.println("metric link-cycle-ns-per-op=" + (elapsed / (2L * iters)));
      } finally {
        closeScheduler(s);
      }
    }
    // ThreadId memo hit (volatile load plus identity check, no lock).
    {
      Scheduler s = freshScheduler();
      try {
        Fiber f = s.newFiber(0);
        ThreadId.forFiber(f);
        long start = System.nanoTime();
        for (int i = 0; i < iters; i++) {
          ThreadId.forFiber(f);
        }
        long elapsed = System.nanoTime() - start;
        check("b3-timing-threadid-hit", ThreadId.forFiber(f) != null);
        System.out.println("metric threadid-hit-ns-per-op=" + (elapsed / iters));
      } finally {
        closeScheduler(s);
      }
    }
  }
}
