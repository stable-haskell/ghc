// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.DataInputStream;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 29AZ {@code System.Timeout.timeout} {@link TimeoutOps} fast-path,
 * single-cap/multi-cap CAS fast-path, and cold slow-path regression.
 *
 * <p>Functional assertions only (no timing): negative/zero/nonzero timeout
 * semantics, fast completion with zero watchdog fibers, real expiry waking a
 * blocked {@code takeMVar}, masking discipline, nested disambiguation, stale
 * self-timeout scrub, cancel idempotence, plus bytecode budgets keeping the
 * uncontended CAS fast entries tiny and the monitor-heavy slow paths cold.
 */
public final class Wave29AZTimeoutTimerServiceAndCasCheck {
  private Wave29AZTimeoutTimerServiceAndCasCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ test doubles

  /** Sentinel {@code Nothing} value (stands in for the real constructor). */
  private static final Object TEST_NOTHING = new Object() {
    @Override
    public String toString() {
      return "Nothing";
    }
  };

  /** Test-double {@code Just} constructor info. */
  private static final Info TEST_JUST_INFO =
      Info.constructor("<test-Just>", 2, new byte[] {1});

  /** Test-double {@code I#} constructor info (unbox identity gate). */
  private static final Info TEST_IHASH_INFO =
      Info.constructor("<test-I#>", 1, new byte[] {1});

  private static Con.W1 boxed(long micros) {
    return new Con.W1(TEST_IHASH_INFO, micros);
  }

  // ---------------------------------------------------------- test actions

  /** One-shot action completing with a fixed value (never blocks). */
  private static final class PureValue extends Code implements ResumePoint {
    final Object value;
    final Info fun;
    final Info resume;

    PureValue(Object value) {
      this.value = value;
      this.fun = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-pure>", 0, 0, 1, 0, 0);
      this.resume = Info.block(this, 1, Abi.RETURN_POINT, "<test-pure-resume>", 0, 1, 0, 1);
    }

    @Override
    public Info info() {
      return resume;
    }

    @Override
    public int run(int label, Fiber f) {
      f.next = resume;
      f.r[0] = value;
      f.r[1] = null;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : resume;
    }
  }

  /**
   * One-shot {@code takeMVar} action (mirrors the Wave29AX pinger
   * park/resume shape: skip the re-take when woken with a handed-off
   * value).
   */
  private static final class TakeAction extends Code implements ResumePoint {
    final MVar mv;
    final Info fun;
    final Info resume;
    boolean inFlight;

    TakeAction(MVar mv) {
      this.mv = mv;
      this.fun = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-take>", 0, 0, 1, 0, 0);
      this.resume = Info.block(this, 1, Abi.RETURN_POINT, "<test-take-resume>", 0, 1, 0, 1);
    }

    @Override
    public Info info() {
      return resume;
    }

    @Override
    public int run(int label, Fiber f) {
      f.next = resume;
      if (!(inFlight && f.blockedOn == null)) {
        int st = mv.take(f);
        if (st == Abi.BLOCK) {
          inFlight = true;
          return Abi.BLOCK;
        }
        if (st != Abi.CONTINUE) {
          return st;
        }
      }
      inFlight = false;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : resume;
    }
  }

  /**
   * Outer nesting action: runs an inner {@code enterTimeout} and returns its
   * status verbatim (the inner completion lands on the outer pop frame, so
   * the outer wrap applies exactly once to the inner result).
   */
  private static final class NestAction extends Code implements ResumePoint {
    final Object innerBoxed;
    final Object innerAction;
    final Info fun;
    final Info resume;

    NestAction(Object innerBoxed, Object innerAction) {
      this.innerBoxed = innerBoxed;
      this.innerAction = innerAction;
      this.fun = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-nest>", 0, 0, 1, 0, 0);
      this.resume =
          Info.block(this, 1, Abi.RETURN_POINT, "<test-nest-resume>", 0, 1, 0, 1);
    }

    @Override
    public Info info() {
      return resume;
    }

    @Override
    public int run(int label, Fiber f) {
      f.next = resume;
      return TimeoutOps.enterTimeout(
          f, innerBoxed, innerAction, TEST_IHASH_INFO, TEST_JUST_INFO, TEST_NOTHING);
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : resume;
    }
  }

  /** Fiber entry driving one {@code enterTimeout} under a done recorder. */
  private static final class Driver extends Code {
    static final Info DONE_REC =
        Info.block(new DoneRecorder(), 0, Abi.RETURN_POINT, "<test-timeout-done>", 0, 1, 0, 1);

    final Object nBoxed;
    final Object action;
    final int[] outcome = new int[] {-424242};
    final Object[] result = new Object[1];
    final Info entry;

    Driver(Object nBoxed, Object action) {
      this.nBoxed = nBoxed;
      this.action = action;
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, "<test-timeout-driver>", 0, 2, 0, 2);
    }

    @Override
    public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      DoneRecorder rec = new DoneRecorder(outcome, result);
      f.pushContinuation(DoneRecorder.infoFor(rec));
      int st = TimeoutOps.enterTimeout(
          f, nBoxed, action, TEST_IHASH_INFO, TEST_JUST_INFO, TEST_NOTHING);
      if (st == TimeoutOps.FALLBACK) {
        outcome[0] = TimeoutOps.FALLBACK;
        return Abi.DONE;
      }
      return st;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Records the completion value; one instance per driver (holds the boxes). */
  private static final class DoneRecorder extends Code {
    final int[] outcome;
    final Object[] result;

    DoneRecorder() {
      this.outcome = null;
      this.result = null;
    }

    DoneRecorder(int[] outcome, Object[] result) {
      this.outcome = outcome;
      this.result = result;
    }

    static Info infoFor(DoneRecorder rec) {
      return Info.block(rec, 0, Abi.RETURN_POINT, "<test-timeout-done>", 0, 1, 0, 1);
    }

    @Override
    public int run(int label, Fiber f) {
      result[0] = f.r[0];
      f.r[0] = null;
      outcome[0] = Abi.DONE;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Driver.DONE_REC;
    }
  }

  // ------------------------------------------------------------- harness

  private static Scheduler newScheduler() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    return s;
  }

  private static void dequeueForTest(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.remove(f);
      f.runQueueCap = -1;
    }
  }

  private static Fiber spawnDriver(Scheduler s, Driver d) {
    Fiber f = s.newFiber(0);
    f.mountedCap = s.caps.get(0);
    f.next = d.entry;
    return f;
  }

  private static void pumpUntil(Scheduler s, Fiber f, long nanosBound) {
    long end = System.nanoTime() + nanosBound;
    while (f.state != FiberState.DONE && System.nanoTime() < end) {
      if (!s.step()) {
        try {
          Thread.sleep(1);
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
          return;
        }
      }
    }
  }

  // ----------------------------------------------------------------- tests

  public static void main(String[] args) throws Exception {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    System.setProperty("ghcjvm.fastRuntime", "true");
    try {
      RtsSwitchPoints.resetForTests();
      fallbackDeclines();
      zeroReturnsNothing();
      fastCompletionSpawnsNoFiber();
      realExpiryWakesBlocked();
      realExpiryTiming();
      maskedRespectsDelivery();
      nestedInnerFires();
      nestedOuterFires();
      staleScrubWins();
      cancelIdempotent();
      checkBytecodeBudgets();
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave29az-timeout-timerservice-and-cas-cases " + passed);
  }

  private static void fallbackDeclines() {
    // No scheduler: decline to the base body.
    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    Object act = Pap.ofFunction(new PureValue(null).fun);
    check("fallback schedulerless",
        TimeoutOps.enterTimeout(bare, boxed(5_000_000L), act, TEST_IHASH_INFO, TEST_JUST_INFO,
            TEST_NOTHING)
            == TimeoutOps.FALLBACK,
        "expected FALLBACK");
    // Negative micros: base runs Just <$> f with no watchdog.
    Scheduler s = newScheduler();
    try {
      Fiber f = s.newFiber(0);
      dequeueForTest(s, f);
      check("fallback negative",
          TimeoutOps.enterTimeout(f, boxed(-1L), act, TEST_IHASH_INFO, TEST_JUST_INFO,
              TEST_NOTHING)
              == TimeoutOps.FALLBACK,
          "expected FALLBACK");
      // Unboxed shape the runtime cannot prove: decline.
      check("fallback non-W1",
          TimeoutOps.enterTimeout(f, new Object(), act, TEST_IHASH_INFO, TEST_JUST_INFO,
              TEST_NOTHING)
              == TimeoutOps.FALLBACK,
          "expected FALLBACK");
      // Wrong constructor identity: decline (never unbox a foreign W1).
      Info foreign =
          Info.constructor("<test-foreign>", 1, new byte[] {1});
      check("fallback foreign-W1",
          TimeoutOps.enterTimeout(f, new Con.W1(foreign, 5L), act, TEST_IHASH_INFO,
              TEST_JUST_INFO, TEST_NOTHING)
              == TimeoutOps.FALLBACK,
          "expected FALLBACK");
      f.mountedCap = null;
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void zeroReturnsNothing() {
    Scheduler s = newScheduler();
    try {
      Driver d = new Driver(boxed(0L), Pap.ofFunction(new PureValue(null).fun));
      Fiber f = spawnDriver(s, d);
      pumpUntil(s, f, 2_000_000_000L);
      check("zero done", f.state == FiberState.DONE, "state=" + f.state);
      check("zero nothing", d.result[0] == TEST_NOTHING, "r=" + d.result[0]);
      check("zero no timer", s.timeoutQueue().entries.isEmpty(), "armed");
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void fastCompletionSpawnsNoFiber() {
    Scheduler s = newScheduler();
    try {
      Object v = new Object();
      PureValue pure = new PureValue(v);
      Driver d = new Driver(boxed(5_000_000L), actionPap(pure));
      Fiber f = spawnDriver(s, d);
      int othersBefore = othersAlive(s, f);
      pumpUntil(s, f, 2_000_000_000L);
      check("fast done", f.state == FiberState.DONE, "state=" + f.state);
      check("fast no extra fiber", othersAlive(s, f) == othersBefore,
          "others=" + othersAlive(s, f) + " before=" + othersBefore);
      Object r = d.result[0];
      check("fast just",
          r instanceof Con.R1 c && c.info == TEST_JUST_INFO && c.r0 == v, "r=" + r);
      check("fast queue clean", s.timeoutQueue().entries.isEmpty(), "armed");
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** Fibers other than the driver (a watchdog fork would show up here). */
  private static int othersAlive(Scheduler s, Fiber self) {
    int n = 0;
    for (Fiber fib : s.censusEligibleSnapshot()) {
      if (fib != self) {
        n++;
      }
    }
    return n;
  }

  /** Wrap a per-test action code in an applicable Pap. */
  private static Pap actionPap(PureValue pure) {
    return Pap.ofFunction(pure.fun);
  }

  private static void realExpiryWakesBlocked() {
    Scheduler s = newScheduler();
    try {
      MVar mv = new MVar();
      TakeAction take = new TakeAction(mv);
      Info takeFun =
          Info.blockWithFormal(take, 0, Abi.FUNCTION, "<test-take-act>", 0, 0, 1, 0, 0);
      Driver d = new Driver(boxed(1L), Pap.ofFunction(takeFun));
      Fiber f = spawnDriver(s, d);
      pumpUntil(s, f, 5_000_000_000L);
      check("expiry done", f.state == FiberState.DONE, "state=" + f.state);
      check("expiry nothing", d.result[0] == TEST_NOTHING, "r=" + d.result[0]);
      check("expiry queue clean", s.timeoutQueue().entries.isEmpty(), "armed");
      // The MVar is still empty: nobody put.
      Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 256, false);
      check("expiry mvar empty", mv.tryTake(probe) == Abi.CONTINUE && probe.w[0] == 0,
          "w=" + probe.w[0]);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void realExpiryTiming() {
    // One real-timing leg: a 20ms timeout over a blocked take resolves to
    // Nothing promptly (bounded 5s pump so a delivery regression fails,
    // never hangs).
    Scheduler s = newScheduler();
    try {
      MVar mv = new MVar();
      TakeAction take = new TakeAction(mv);
      Info takeFun =
          Info.blockWithFormal(take, 0, Abi.FUNCTION, "<test-take-act2>", 0, 0, 1, 0, 0);
      Driver d = new Driver(boxed(20_000L), Pap.ofFunction(takeFun));
      Fiber f = spawnDriver(s, d);
      long start = System.nanoTime();
      pumpUntil(s, f, 5_000_000_000L);
      long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
      check("timing done", f.state == FiberState.DONE, "state=" + f.state);
      check("timing nothing", d.result[0] == TEST_NOTHING, "r=" + d.result[0]);
      check("timing prompt", elapsedMs < 5_000L, elapsedMs + "ms");
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void maskedRespectsDelivery() {
    Scheduler s = newScheduler();
    try {
      MVar mv = new MVar();
      TakeAction take = new TakeAction(mv);
      Info takeFun =
          Info.blockWithFormal(take, 0, Abi.FUNCTION, "<test-take-act3>", 0, 0, 1, 0, 0);
      Driver d = new Driver(boxed(1L), Pap.ofFunction(takeFun));
      Fiber f = spawnDriver(s, d);
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      // Pump while masked: the timer fires but delivery must stay pending.
      long end = System.nanoTime() + 1_000_000_000L;
      while (f.state != FiberState.BLOCKED && System.nanoTime() < end) {
        if (!s.step()) {
          try {
            Thread.sleep(1);
          } catch (InterruptedException ie) {
            Thread.currentThread().interrupt();
            break;
          }
        }
      }
      check("masked parks", f.state == FiberState.BLOCKED, "state=" + f.state);
      pumpUntil(s, f, 500_000_000L);
      check("masked stays blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
      // Wake the take while still masked: the completion revokes the
      // fired-but-undelivered Timeout (stale scrub wins) and wraps Just.
      // A direct put from a helper fiber never parks on an empty MVar.
      Object v = new Object();
      Fiber helper = new Fiber(Abi.DEFAULT_FUEL, 256, false);
      helper.r[1] = v;
      int putSt = mv.put(helper);
      helper.r[1] = null;
      check("masked put", putSt == Abi.CONTINUE, "st=" + putSt);
      pumpUntil(s, f, 2_000_000_000L);
      check("masked-wake done", f.state == FiberState.DONE, "state=" + f.state);
      Object r = d.result[0];
      check("masked-wake just",
          r instanceof Con.R1 c && c.info == TEST_JUST_INFO && c.r0 == v, "r=" + r);
      check("masked-wake queue clean", s.timeoutQueue().entries.isEmpty(), "armed");
      // Settle: no late spurious Timeout can reach the done fiber.
      s.runUntilIdle();
      check("masked-wake quiet", f.state == FiberState.DONE, "state=" + f.state);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void nestedInnerFires() {
    // timeout 50_000 (timeout 5_000 blocked) -> Just Nothing.
    Scheduler s = newScheduler();
    try {
      MVar mv = new MVar();
      TakeAction innerTake = new TakeAction(mv);
      Info innerFun =
          Info.blockWithFormal(innerTake, 0, Abi.FUNCTION, "<test-inner1>", 0, 0, 1, 0, 0);
      NestAction outer = new NestAction(boxed(1L), Pap.ofFunction(innerFun));
      Info outerFun =
          Info.blockWithFormal(outer, 0, Abi.FUNCTION, "<test-outer1>", 0, 0, 1, 0, 0);
      Driver d = new Driver(saturatedBoxed(), Pap.ofFunction(outerFun));
      Fiber f = spawnDriver(s, d);
      pumpUntil(s, f, 5_000_000_000L);
      check("nested-inner done", f.state == FiberState.DONE, "state=" + f.state);
      Object r = d.result[0];
      check("nested-inner just-nothing",
          r instanceof Con.R1 c && c.info == TEST_JUST_INFO && c.r0 == TEST_NOTHING, "r=" + r);
      check("nested-inner queue clean", s.timeoutQueue().entries.isEmpty(), "armed");
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  private static void nestedOuterFires() {
    // timeout 5_000 (timeout 500_000 blocked) -> Nothing; the abandoned inner
    // entry is cancelled by the mismatch leg (never fires late).
    Scheduler s = newScheduler();
    try {
      MVar mv = new MVar();
      TakeAction innerTake = new TakeAction(mv);
      Info innerFun =
          Info.blockWithFormal(innerTake, 0, Abi.FUNCTION, "<test-inner2>", 0, 0, 1, 0, 0);
      NestAction outer = new NestAction(saturatedBoxed(), Pap.ofFunction(innerFun));
      Info outerFun =
          Info.blockWithFormal(outer, 0, Abi.FUNCTION, "<test-outer2>", 0, 0, 1, 0, 0);
      Driver d = new Driver(boxed(1L), Pap.ofFunction(outerFun));
      Fiber f = spawnDriver(s, d);
      pumpUntil(s, f, 5_000_000_000L);
      check("nested-outer done", f.state == FiberState.DONE, "state=" + f.state);
      check("nested-outer nothing", d.result[0] == TEST_NOTHING, "r=" + d.result[0]);
      check("nested-outer queue clean", s.timeoutQueue().entries.isEmpty(), "armed");
      // Settle fully: no late inner fire can reach the done fiber.
      pumpUntil(s, f, 200_000_000L);
      check("nested-outer settled", s.timeoutQueue().entries.isEmpty(), "armed");
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** Never-firing deadline (saturates to Long.MAX in {@link TimeoutOps#arm}). */
  private static Con.W1 saturatedBoxed() {
    return boxed(Long.MAX_VALUE);
  }

  private static void staleScrubWins() {
    // Fire, then complete before the owner drains: the revoke plus the
    // owner-inbox removal must suppress the stale Timeout exactly.
    Scheduler s = newScheduler();
    try {
      Fiber f = s.newFiber(0);
      dequeueForTest(s, f);
      f.mountedCap = s.caps.get(0);
      TimeoutOps.Queue q = s.timeoutQueue();
      TimeoutOps.TimeoutEntry e =
          TimeoutOps.arm(q, f, 1L, TEST_JUST_INFO, TEST_NOTHING);
      int fired = TimeoutOps.fireDue(q);
      check("scrub fired", fired == 1, "fired=" + fired);
      check("scrub posted", e.msg != null && e.req != null, "no message");
      // Complete before any drain: must revoke + remove the inbox message.
      Object v = new Object();
      f.r[0] = v;
      TimeoutOps.completeAndWrap(f, e);
      check("scrub consumed", e.consumed, "not consumed");
      check("scrub revoked",
          e.req.state() == AsyncReq.State.REVOKED, "req=" + e.req.state());
      boolean inboxHas =
          s.caps.get(f.capId).inbox.stream().anyMatch(m -> m == e.msg);
      check("scrub inbox clean", !inboxHas, "message retained");
      check("scrub wraps",
          f.r[0] instanceof Con.R1 c && c.info == TEST_JUST_INFO && c.r0 == v, "r=" + f.r[0]);
      // Drain fully: nothing is delivered to the (running) fiber.
      s.runUntilIdle();
      check("scrub quiet", !f.deliveringAsync && f.raised == null,
          "delivered=" + f.deliveringAsync);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  // ------------------------------------------------------- bytecode budgets

  /**
   * Fast-entry vs cold-slow-path split (WO-W29AZ Deliverable 2): the
   * uncontended CAS entries stay under C2's 325B {@code FreqInlineSize} (the
   * same bar the tracked WO-W29AX suite holds for these exact {@code MVar}
   * methods) so the hot caller keeps them inlined, while the monitor-heavy
   * slows stay deliberately larger than 325B so they never inline into the
   * fast caller. The timeout ingress probes ({@code hasDueFast}) stay tiny
   * because they run on every scheduler step.
   */
  private static void checkBytecodeBudgets() {
    Map<String, Integer> mvar;
    Map<String, Integer> ops;
    try {
      mvar = codeLengths(Class.forName("ghcjvm.rts.MVar"));
      ops = codeLengths(Class.forName("ghcjvm.rts.TimeoutOps"));
    } catch (Exception e) {
      check("budgets load", false, e.toString());
      return;
    }
    check("budget mvar present", mvar.containsKey("take")
        && mvar.containsKey("put")
        && mvar.containsKey("tryTake")
        && mvar.containsKey("tryPut")
        && mvar.containsKey("takeSlow")
        && mvar.containsKey("putSlow"), "missing=" + mvar.keySet());
    budget(mvar, "take", 325);
    budget(mvar, "put", 325);
    budget(mvar, "tryTake", 325);
    budget(mvar, "tryPut", 325);
    // Cold slows: above the C2 inline threshold, below a sane ceiling.
    budgetRange(mvar, "takeSlow", 326, 512);
    budget(mvar, "putSlow", 512);
    check("budget timeoutops present", ops.containsKey("enterTimeout")
        && ops.containsKey("completeAndWrap")
        && ops.containsKey("catchTimeout")
        && ops.containsKey("fireDue")
        && ops.containsKey("arm"), "missing=" + ops.keySet());
    budget(ops, "enterTimeout", 325);
    budget(ops, "completeAndWrap", 325);
    budget(ops, "catchTimeout", 325);
    budget(ops, "fireDue", 325);
    budget(ops, "hasDueFast", 120);
    budget(ops, "arm", 325);
  }

  private static void budget(Map<String, Integer> lens, String method, int max) {
    Integer len = lens.get(method);
    check("budget " + method + " <" + max, len != null && len < max, method + "=" + len);
  }

  private static void budgetRange(
      Map<String, Integer> lens, String method, int min, int max) {
    Integer len = lens.get(method);
    check("budget " + method + " " + min + ".." + max,
        len != null && len >= min && len < max, method + "=" + len);
  }

  /**
   * Minimal classfile parser: maps each method name to its {@code Code}
   * {@code code_length} (absence means native/abstract). No external tools.
   * Mirrors {@code Wave29AXConcurrencyAndCancelSub2xCheck.codeLengths}.
   */
  private static Map<String, Integer> codeLengths(Class<?> c) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = c.getSimpleName() + ".class";
    try (InputStream raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      DataInputStream in = new DataInputStream(raw);
      if (in.readInt() != 0xCAFEBABE) {
        throw new AssertionError("bad class magic");
      }
      in.readUnsignedShort();
      in.readUnsignedShort();
      int cpCount = in.readUnsignedShort();
      String[] utf8 = new String[cpCount];
      for (int i = 1; i < cpCount; i++) {
        int tag = in.readUnsignedByte();
        switch (tag) {
          case 1 -> {
            int len = in.readUnsignedShort();
            byte[] b = new byte[len];
            in.readFully(b);
            utf8[i] = new String(b, StandardCharsets.UTF_8);
          }
          case 3, 4 -> in.skipBytes(4);
          case 5, 6 -> {
            in.skipBytes(8);
            i++;
          }
          case 7, 8, 16, 19, 20 -> in.skipBytes(2);
          case 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
          case 15 -> in.skipBytes(3);
          default -> throw new AssertionError("bad cp tag " + tag);
        }
      }
      in.skipBytes(6);
      int ifaces = in.readUnsignedShort();
      in.skipBytes(2 * ifaces);
      int fields = in.readUnsignedShort();
      for (int k = 0; k < fields; k++) {
        in.skipBytes(6);
        int attrs = in.readUnsignedShort();
        for (int a = 0; a < attrs; a++) {
          in.skipBytes(2);
          skipFully(in, in.readInt());
        }
      }
      int methods = in.readUnsignedShort();
      for (int k = 0; k < methods; k++) {
        in.skipBytes(2);
        int nameIdx = in.readUnsignedShort();
        in.skipBytes(2);
        int attrs = in.readUnsignedShort();
        String name = utf8[nameIdx];
        Integer codeLen = null;
        for (int a = 0; a < attrs; a++) {
          int attrName = in.readUnsignedShort();
          int attrLen = in.readInt();
          if ("Code".equals(utf8[attrName]) && codeLen == null) {
            in.skipBytes(4);
            codeLen = in.readInt();
            skipFully(in, attrLen - 8);
          } else {
            skipFully(in, attrLen);
          }
        }
        if (codeLen != null && !out.containsKey(name)) {
          out.put(name, codeLen);
        }
      }
    }
    return out;
  }

  private static void skipFully(DataInputStream in, long n) throws Exception {
    long remaining = n;
    while (remaining > 0) {
      long skipped = in.skip(remaining);
      if (skipped <= 0) {
        if (in.read() == -1) {
          throw new AssertionError("truncated classfile");
        }
        remaining--;
      } else {
        remaining -= skipped;
      }
    }
  }

  private static void cancelIdempotent() {
    Scheduler s = newScheduler();
    try {
      Fiber f = s.newFiber(0);
      dequeueForTest(s, f);
      f.mountedCap = s.caps.get(0);
      TimeoutOps.Queue q = s.timeoutQueue();
      TimeoutOps.TimeoutEntry e =
          TimeoutOps.arm(q, f, 1_000_000L, TEST_JUST_INFO, TEST_NOTHING);
      TimeoutOps.cancelAndPrune(e);
      TimeoutOps.cancelAndPrune(e);
      check("cancel prunes", q.entries.isEmpty(), "armed=" + q.entries.size());
      check("cancel no fire", TimeoutOps.fireDue(q) == 0, "fired");
      check("cancel min reset", q.nextDeadlineNanos == Long.MAX_VALUE,
          "min=" + q.nextDeadlineNanos);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }
}
