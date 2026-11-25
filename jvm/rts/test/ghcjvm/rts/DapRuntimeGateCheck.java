// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * Slice 4–6 verification: zero-deopt {@link DapRuntimeGate}, peek-without-
 * forcing {@link ShadowEvalContext}, all-stop {@link DebugStackSnapshot},
 * and {@link ThunkRevertJournal} undo.
 *
 * <p>Run: {@code java -ea -Xmx2g -cp <classes>
 * ghcjvm.rts.DapRuntimeGateCheck}. Exits non-zero on any failure.
 */
public final class DapRuntimeGateCheck {
  private DapRuntimeGateCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      checks++;
    } else {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------------- scaffolds

  /** Minimal thunk body block. */
  private static final class ValueBlock extends Code {
    final Object value;
    final Info self;

    ValueBlock(Object value, String name) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1_000_000, false);
  }

  private static Con intBox(long value) {
    Info info = Info.constructor("DapCheck.IntBox", 1, new byte[] {Abi.REP_INT});
    return Con.make(info, new long[] {value}, new Object[0]);
  }

  // ---------------------------------------------------------------- gate

  private static void gateDisarmedByDefault() {
    DapRuntimeGate.setArmed(false);
    DapRuntimeGate.untrapAll();
    check("gate-disarmed-by-default", !DapRuntimeGate.isArmedFast(), "armed without request");
    Fiber f = freshFiber();
    DapRuntimeGate.markStepping(f);
    // Stepping mark alone never bounces while the gate is disarmed.
    check(
        "gate-disarmed-no-bounce",
        !DapRuntimeGate.shouldBounce(f, 1L, null),
        "bounce while disarmed");
    DapRuntimeGate.clearStepping(f);
    check(
        "gate-poll-bit-cleared",
        (f.pollFlags & DapRuntimeGate.POLL_DEBUG_BIT) == 0,
        "POLL_DEBUG_BIT stuck, pollFlags=" + f.pollFlags);
    check(
        "gate-poll-bit-no-alias",
        (DapRuntimeGate.POLL_DEBUG_BIT
                & (Fiber.POLL_INBOX_BIT
                    | Fiber.POLL_DELIVERING_BIT
                    | Fiber.POLL_LIMIT_BIT
                    | Fiber.POLL_SKIP_BIT
                    | Fiber.POLL_QUEUED_BIT))
            == 0,
        "POLL_DEBUG_BIT aliases an existing poll bit");
  }

  private static void gateArmedBounce() {
    DapRuntimeGate.setArmed(true);
    try {
      Fiber plain = freshFiber();
      ValueBlock b = new ValueBlock(intBox(1), "DapCheck.plain");
      check(
          "gate-armed-untraced-no-bounce",
          !DapRuntimeGate.shouldBounce(plain, b.self.lexicalCostCenterId, b.self),
          "untraced fiber bounces on armed gate");

      Fiber stepping = freshFiber();
      DapRuntimeGate.markStepping(stepping);
      check(
          "gate-stepping-bounces",
          DapRuntimeGate.shouldBounce(stepping, 0L, null),
          "stepping fiber does not bounce");
      check("gate-is-stepping", DapRuntimeGate.isStepping(stepping), "mark lost");
      DapRuntimeGate.clearStepping(stepping);
      check(
          "gate-cleared-no-bounce",
          !DapRuntimeGate.shouldBounce(stepping, 0L, null),
          "cleared fiber still bounces");

      long cc = 701L;
      DapRuntimeGate.trapCostCenter(cc);
      check(
          "gate-trapped-cc-bounces",
          DapRuntimeGate.shouldBounce(plain, cc, null),
          "trapped cc does not bounce");
      check(
          "gate-other-cc-quiet",
          !DapRuntimeGate.shouldBounce(plain, cc + 1, null),
          "untrapped cc bounces");
      DapRuntimeGate.untrapCostCenter(cc);
      check(
          "gate-untrapped-cc-quiet",
          !DapRuntimeGate.shouldBounce(plain, cc, null),
          "untrap failed");

      ValueBlock tb = new ValueBlock(intBox(2), "DapCheck.trapped");
      DapRuntimeGate.trapInfo(tb.self, DapRuntimeGate.TRAP_ENTRY);
      check(
          "gate-trap-flags",
          DapRuntimeGate.trapFlagsOf(tb.self) == DapRuntimeGate.TRAP_ENTRY,
          "flags mismatch");
      check(
          "gate-trapped-info-bounces",
          DapRuntimeGate.shouldBounce(plain, 0L, tb.self),
          "trapped info does not bounce");
      DapRuntimeGate.untrapInfo(tb.self);
      check(
          "gate-untrapped-info-quiet",
          !DapRuntimeGate.shouldBounce(plain, 0L, tb.self)
              && DapRuntimeGate.trapFlagsOf(tb.self) == 0,
          "untrap info failed");
      check("gate-traps-released", !DapRuntimeGate.hasTraps(), "trap table not empty");
    } finally {
      DapRuntimeGate.untrapAll();
      DapRuntimeGate.setArmed(false);
    }
    check("gate-disarmed-again", !DapRuntimeGate.isArmedFast(), "still armed");
  }

  // ---------------------------------------------------------------- peek

  private static void peekNeverClaims() {
    ValueBlock b = new ValueBlock(intBox(7), "DapCheck.peekThunk");
    Thunk t = Thunk.of(b.self, new long[] {1L, 2L}, new Object[] {intBox(3)});
    ShadowEvalContext ctx = new ShadowEvalContext(1L);
    for (int i = 0; i < 10_000; i++) {
      String s = ctx.peek(t);
      if (i == 0) {
        check("peek-renders-thunk", s.startsWith("<thunk: DapCheck.peekThunk"), "got: " + s);
      }
    }
    check(
        "peek-zero-claim-unevaluated",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "peek mutated state to " + t.stateAcquire());
    check("peek-zero-claim-owner", t.blackholeOwner() == null, "peek installed a blackhole");
    check(
        "peek-env-intact",
        t.refCount() == 1 && t.wordCount() == 2,
        "peek disturbed env: refs=" + t.refCount() + " words=" + t.wordCount());
    check("peek-memo-empty", ctx.memoSize() == 0, "pure peek memoized");
  }

  private static void peekBlackholed() {
    Fiber owner = freshFiber();
    Fiber paused = freshFiber();
    ValueBlock b = new ValueBlock(intBox(9), "DapCheck.bhThunk");
    Thunk t = new Thunk(b.self);
    boolean claimed = t.tryClaimUnevaluated(owner);
    check("peek-bh-setup-claimed", claimed, "test claim failed");
    ShadowEvalContext ctx = new ShadowEvalContext(2L);
    ctx.addPausedFiber(paused, 7);
    // Owner is `owner`, not in the paused table: generic running-fiber label.
    check(
        "peek-bh-running-owner",
        ctx.peek(t).equals("<blackholed by running fiber>"),
        "got: " + ctx.peek(t));
    ctx.addPausedFiber(owner, 3);
    check(
        "peek-bh-paused-owner",
        ctx.peek(t).equals("<blackholed by paused Fiber #3>"),
        "got: " + ctx.peek(t));
    Set<Fiber> pausedSet = new HashSet<>();
    pausedSet.add(owner);
    check(
        "peek-bh-paused-detect",
        ShadowEvalContext.isBlackholedByPaused(t, pausedSet),
        "paused-owner not detected");
    check(
        "peek-bh-stranger-quiet",
        !ShadowEvalContext.isBlackholedByPaused(t, new HashSet<>()),
        "false positive on empty paused set");
    // Owner-death revert restores UNEVALUATED (journal path covers this too).
    t.revertBlackhole();
    check(
        "peek-bh-reverted",
        t.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + t.stateAcquire());
  }

  private static void shadowWatchRules() {
    ShadowEvalContext ctx = new ShadowEvalContext(3L);
    ValueBlock b = new ValueBlock(intBox(11), "DapCheck.watchThunk");
    Thunk t = new Thunk(b.self);
    Object r1 = ctx.resolveShadow(t);
    Object r2 = ctx.resolveShadow(t);
    check("watch-shadow-identity", r1 == t && r2 == t, "unevaluated thunk mis-resolved");
    check("watch-shadow-memo", ctx.memoSize() == 1, "memo size=" + ctx.memoSize());
    check(
        "watch-shadow-no-claim",
        t.stateAcquire() == Thunk.UNEVALUATED && t.blackholeOwner() == null,
        "shadow resolve claimed");
    ctx.discard();
    check("watch-discard", ctx.memoSize() == 0, "discard leaked memo");

    String[] fenced = {"writeMutVar#", "takeMVar#", "putMVar#", "retry#", "ffiCall"};
    for (String prim : fenced) {
      boolean aborted = false;
      String rendered = "";
      try {
        ctx.fenceMutating(prim, "Watch.hs:1:1");
      } catch (ShadowEvalContext.PureFenceAbort a) {
        aborted = true;
        rendered = a.render();
      }
      check("watch-fence-" + prim, aborted, "no abort for " + prim);
      if (aborted) {
        check(
            "watch-fence-render-" + prim,
            rendered.contains(prim) && rendered.contains("Force In-Place"),
            "render: " + rendered);
      }
    }
  }

  private static void peekEvaluatedChain() {
    Con v = intBox(42);
    ValueBlock b = new ValueBlock(v, "DapCheck.settled");
    Thunk t = new Thunk(b.self);
    check("peek-setup-claimed", t.tryClaimUnevaluated(freshFiber()), "claim failed");
    t.publish(v);
    check("peek-setup-published", t.stateAcquire() == Thunk.INDIRECTION, "not published");
    String s = ShadowEvalContext.peekStatic(t);
    check("peek-published", s.contains("42"), "got: " + s);
    String cs = ShadowEvalContext.peekStatic(v);
    check("peek-con", cs.contains("42"), "got: " + cs);
  }

  // ---------------------------------------------------------------- snapshots

  private static void snapshotRoundTrip() {
    Fiber f = freshFiber();
    f.pushW(11L);
    f.pushW(22L);
    f.pushR(intBox(1));
    ThunkRevertJournal journal = new ThunkRevertJournal();
    DebugStackSnapshot.Ring ring = new DebugStackSnapshot.Ring(8, 1);
    long seq = journal.sequence();
    DebugStackSnapshot s0 = ring.captureForced(f, seq);
    check("snap-captured", ring.size() == 1, "ring size=" + ring.size());
    f.pushW(33L);
    f.pushR(intBox(2));
    // Step forward then back: detach path.
    long t0 = System.nanoTime();
    boolean ok = s0.restoreOnto(f);
    long dtNs = System.nanoTime() - t0;
    check("snap-stepback", ok, "restore refused");
    Fiber.StackView v = f.exportForClone();
    check("snap-depth", v.wsp == 2 && v.rsp == 1, "wsp=" + v.wsp + " rsp=" + v.rsp);
    check("snap-words", v.ws[0] == 11L && v.ws[1] == 22L, "word lane changed");
    System.out.println(
        "info snap-stepback-ns=" + dtNs + " (" + dtNs / 1000 + "us)");
    check("snap-stepback-fast", dtNs < 100_000_000L, dtNs + "ns >= 100ms");
    // Pop below the checkpoint, then step back forward: restore path.
    f.popW();
    f.popW();
    f.popR();
    Fiber.StackView empty = f.exportForClone();
    check("snap-emptied", empty.wsp == 0 && empty.rsp == 0, "pop failed");
    long t1 = System.nanoTime();
    boolean ok2 = s0.restoreOnto(f);
    long dt2 = System.nanoTime() - t1;
    check("snap-restore-push", ok2, "push-restore refused");
    Fiber.StackView v2 = f.exportForClone();
    check("snap-depth-2", v2.wsp == 2 && v2.rsp == 1, "wsp=" + v2.wsp + " rsp=" + v2.rsp);
    System.out.println("info snap-restore-ns=" + dt2 + " (" + dt2 / 1000 + "us)");
    ring.clear();
    check("snap-ring-cleared", ring.size() == 0, "ring retained checkpoints");
  }

  private static void journalUndo() {
    Fiber owner = freshFiber();
    ValueBlock b = new ValueBlock(intBox(5), "DapCheck.journalThunk");
    Thunk t = new Thunk(b.self);
    ThunkRevertJournal journal = new ThunkRevertJournal();
    long s0 = journal.checkpoint(t);
    check("journal-checkpoint", journal.size() == 1, "size=" + journal.size());
    check("journal-seq", s0 == 1, "seq=" + s0);
    boolean claimed = t.tryClaimUnevaluated(owner);
    check("journal-setup-claimed", claimed, "claim failed");
    ThunkRevertJournal.RevertOutcome out = journal.revertTo(0);
    check("journal-reverted", out.reverted == 1, "reverted=" + out.reverted);
    check(
        "journal-unevaluated",
        t.stateAcquire() == Thunk.UNEVALUATED && t.blackholeOwner() == null,
        "state=" + t.stateAcquire());
    check("journal-no-false-loop", journal.size() == 0, "entries retained");

    // Published values are irreversible fences, never silent un-publishes.
    Thunk p = new Thunk(b.self);
    journal.checkpoint(p);
    check("journal-fence-setup-claimed", p.tryClaimUnevaluated(owner), "claim failed");
    p.publish(intBox(6));
    ThunkRevertJournal.RevertOutcome out2 = journal.revertAll();
    check(
        "journal-published-fence",
        out2.irreversibleFences == 1 && p.stateAcquire() == Thunk.INDIRECTION,
        "fences=" + out2.irreversibleFences + " state=" + p.stateAcquire());
    journal.clear();
    check("journal-cleared", journal.size() == 0 && journal.sequence() == 0, "leak");
  }

  // ---------------------------------------------------------------- main

  public static void main(String[] args) {
    gateDisarmedByDefault();
    gateArmedBounce();
    peekNeverClaims();
    peekBlackholed();
    shadowWatchRules();
    peekEvaluatedChain();
    snapshotRoundTrip();
    journalUndo();
    System.out.println("checks=" + checks + " failures=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILED: " + FAILURES);
      System.exit(1);
    }
    System.out.println("DapRuntimeGateCheck: all green");
  }
}
