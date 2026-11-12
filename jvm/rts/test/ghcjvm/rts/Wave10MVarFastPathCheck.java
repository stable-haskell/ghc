// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;

/**
 * Wave 10-6: uncontended {@code MVar} synchronous inline fast paths.
 *
 * <p>Covers the {@link MVar#tryPutSyncFast}, {@link MVar#tryTakeSyncFast} and
 * {@link MVar#tryReadSyncFast} contract that the {@code Codegen} MVar emitter
 * calls before pushing a return frame: hits complete synchronously with
 * results staged exactly like the slow path (take/read: {@code f.r[0]}
 * value, {@code f.r[1]} null; put: VOID with both nulled), so generated code
 * jumps straight to its inline continuation delivery with no
 * {@code ReturnFrame}, no 256-slot {@code clearResultBank}, no resume
 * install, and no {@code Dispatcher} round trip. Misses fall through to the
 * exact slow path.
 *
 * <p>Shape of coverage (no {@code ghcjvm.compiler} references: this module
 * builds against the RTS alone, so the Codegen-emission half is the
 * pre-existing {@code MVarPutEmitCheck}, which runs the same
 * {@code emitMVarBlocking} handler through verify plus execution):
 * uncontended loops with frame/fuel/bank accounting, tail and non-tail
 * continuation protocol blocks through {@link Dispatcher}, contended
 * ping-pong with FIFO waiter fairness and reader coexistence, async
 * {@code throwTo} while blocked (masked, unmasked, interruptible) with value
 * conservation, fuel exhaustion yielding, and the exact emitted call shapes
 * as classfile bytes through {@link Loader#check} plus reflective execution.
 *
 * <p>Run default (slow: every fast path misses) and with
 * {@code -Dghcjvm.fastRuntime=true} (fast: uncontended ops hit).
 */
public final class Wave10MVarFastPathCheck {
  private Wave10MVarFastPathCheck() {}

  /** Mirrors the W10-6 gate flag in {@link MVar} (and {@link Apply}). */
  static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static Fiber bare(boolean checking) {
    return new Fiber(Abi.DEFAULT_FUEL, 1024, checking);
  }

  /** Fiber with a Stop frame declaring one live ref result (take/read geometry). */
  private static Fiber valueFiber(boolean checking) {
    Fiber f = bare(checking);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Stage a blocking put exactly like generated code does before MVar.put. */
  private static void stagePut(Fiber f, MVar m, Object value) {
    f.clearResultBank();
    f.r[0] = m;
    f.r[1] = value;
    f.next = MVarPutResume.frame();
  }

  /** Fill every reference lane above index 1 with a fresh sentinel. */
  private static Object[] poisonBank(Fiber f) {
    Object[] sentinels = new Object[f.r.length - 2];
    for (int i = 2; i < f.r.length; i++) {
      sentinels[i - 2] = new Object();
      f.r[i] = sentinels[i - 2];
    }
    return sentinels;
  }

  private static boolean bankIntact(Fiber f, Object[] sentinels) {
    for (int i = 2; i < f.r.length; i++) {
      if (f.r[i] != sentinels[i - 2]) {
        return false;
      }
    }
    return true;
  }

  /**
   * Uncontended newMVar/put/take/read loops: hits stage exact slow-path
   * results with zero frames, exact fuel debit, and an untouched bank past
   * the staging lanes. Checking fibers and slow mode always miss and keep
   * exact slow-path behavior.
   */
  private static void uncontended() {
    MVar m = new MVar();
    Object v = new Object();
    Object w = new Object();

    Fiber f = valueFiber(false);
    Object[] sentinels = poisonBank(f);
    long fuel0 = f.fuel;
    long frames0 = f.framesPushed;
    if (FAST) {
      check("uncontended put hits", m.tryPutSyncFast(f, v));
      check("put hit stages VOID", f.r[0] == null && f.r[1] == null);
      check("put hit publishes FULL", m.isFull() && m.peekTrace() == v);
      check("put hit pushes no frame", f.framesPushed == frames0);
      check("put hit debits one fuel", f.fuel == fuel0 - 1);
      check("put hit leaves bank past staging", bankIntact(f, sentinels));
      check("uncontended take hits", m.tryTakeSyncFast(f) && f.r[0] == v && f.r[1] == null);
      check("take hit empties", m.isEmpty() && m.peekTrace() == null);
      check("take hit pushes no frame", f.framesPushed == frames0);
      check("uncontended read misses when empty", !m.tryReadSyncFast(f));
      check("read miss leaves registers", f.r[0] == v && bankIntact(f, sentinels));
      check("uncontended put hits again", m.tryPutSyncFast(f, w));
      check("uncontended read hits when full", m.tryReadSyncFast(f) && f.r[0] == w);
      check("read hit preserves FULL", m.isFull() && m.peekTrace() == w);
      check("read hit pushes no frame", f.framesPushed == frames0);
      // Tight loop: 1000 put/take pairs, every one a hit, zero frames.
      for (int i = 0; i < 1000; i++) {
        if (!m.tryTakeSyncFast(f) || !m.tryPutSyncFast(f, v)) {
          throw new AssertionError("uncontended loop miss at " + i);
        }
      }
      checks++;
      check("loop hits push no frame", f.framesPushed == frames0);
      check("loop debits exact fuel", f.fuel == fuel0 - 5 - 2000);
      check("loop leaves bank past staging", bankIntact(f, sentinels));
      check("loop conserves value", m.tryTakeSyncFast(f) && f.r[0] == v && m.isEmpty());
    } else {
      long slowFuel = f.fuel;
      check("slow-mode put misses", !m.tryPutSyncFast(f, v));
      check("slow-mode take misses", !m.tryTakeSyncFast(f));
      check("slow-mode read misses", !m.tryReadSyncFast(f));
      check("slow-mode miss consumes no fuel", f.fuel == slowFuel);
      check("slow-mode miss touches nothing", f.r[0] == null && f.r[1] == null && m.isEmpty());
      stagePut(f, m, v);
      check("slow-mode put works", m.put(f) == Abi.CONTINUE && m.peekTrace() == v);
      Fiber taker = valueFiber(false);
      check("slow-mode take works", m.take(taker) == Abi.CONTINUE && taker.r[0] == v && m.isEmpty());
    }

    // Checking fibers always miss (exact frame + extent verification path).
    Fiber c = valueFiber(true);
    Object[] cSentinels = poisonBank(c);
    long cFuel = c.fuel;
    check("checking put misses", !m.tryPutSyncFast(c, v));
    check("checking take misses", !m.tryTakeSyncFast(c));
    check("checking read misses", !m.tryReadSyncFast(c));
    check("checking miss consumes no fuel", c.fuel == cFuel);
    check("checking miss touches nothing", c.r[0] == null && bankIntact(c, cSentinels));
    stagePut(c, m, v);
    check("checking put works", m.put(c) == Abi.CONTINUE && m.peekTrace() == v);
    Fiber cTaker = valueFiber(true);
    check("checking take works", m.take(cTaker) == Abi.CONTINUE && cTaker.r[0] == v);
    Fiber cReader = valueFiber(true);
    stagePut(c, m, w);
    check("checking refills", m.put(c) == Abi.CONTINUE);
    check("checking read works", m.read(cReader) == Abi.CONTINUE && cReader.r[0] == w && m.isFull());
  }

  /**
   * Emulates exactly what the W10-6 emitter does around a fast-path hit: on
   * a hit, tail returns with results already in the registers, while
   * non-tail installs the return block as {@code f.next} and returns
   * CONTINUE (the transfer equivalent); a miss is a loud fault here because
   * the slow path is covered by direct calls elsewhere in this check.
   */
  static final class FastOp extends Code {
    final MVar m;
    final String op;
    final Object putVal;
    final boolean tail;
    final Info entry;
    final Info ret;
    Object seen;

    FastOp(MVar m, String op, Object putVal, boolean tail) {
      this.m = m;
      this.op = op;
      this.putVal = putVal;
      this.tail = tail;
      entry = Info.block(this, 0, Abi.FUNCTION, "w10-op", 0, 0, 0, 0);
      ret = Info.block(this, 1, Abi.RETURN_POINT, "w10-ret", 0, 1, 0, 0);
    }

    @Override
    public Info info(int label) {
      return label == 0 ? entry : ret;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        // No frame was ever pushed on the hit path, so the return block
        // consumes the registers directly (the transfer equivalent).
        seen = "put".equals(op) ? "VOID" : f.r[0];
        return Abi.RETURN;
      }
      boolean hit =
          switch (op) {
            case "put" -> m.tryPutSyncFast(f, putVal);
            case "take" -> m.tryTakeSyncFast(f);
            default -> m.tryReadSyncFast(f);
          };
      if (!hit) {
        return f.fault("w10: unexpected fast-path miss for " + op);
      }
      if (tail) {
        return Abi.RETURN;
      }
      f.next = ret;
      return Abi.CONTINUE;
    }
  }

  /** Tail and non-tail continuation delivery on fast-path hits. */
  private static void protocol() {
    if (!FAST) {
      // Slow mode: the blocks below would fault on the guaranteed miss;
      // cover the same triple through direct slow-path calls instead.
      MVar m = new MVar();
      Object v = new Object();
      Fiber p = valueFiber(false);
      stagePut(p, m, v);
      check("slow protocol put works", m.put(p) == Abi.CONTINUE && m.peekTrace() == v);
      Fiber t = valueFiber(false);
      check("slow protocol take works", m.take(t) == Abi.CONTINUE && t.r[0] == v);
      Fiber q = valueFiber(false);
      stagePut(q, m, v);
      check("slow protocol refill works", m.put(q) == Abi.CONTINUE);
      Fiber r = valueFiber(false);
      check("slow protocol read works", m.read(r) == Abi.CONTINUE && r.r[0] == v);
      return;
    }
    for (boolean tail : List.of(false, true)) {
      for (String op : List.of("put", "take", "read")) {
        MVar m = new MVar();
        Object payload = new Object();
        Object putVal = new Object();
        if (!"put".equals(op)) {
          Fiber seed = bare(false);
          seed.r[1] = payload;
          if (m.put(seed) != Abi.CONTINUE) {
            throw new AssertionError("protocol seed put");
          }
          checks++;
        }
        Fiber f = valueFiber(false);
        Object[] sentinels = poisonBank(f);
        long frames0 = f.framesPushed;
        FastOp body = new FastOp(m, op, putVal, tail);
        f.next = body.entry;
        int status = Dispatcher.run(f);
        String tag = "protocol " + op + (tail ? " tail" : " non-tail");
        check(tag + " completes", status == Abi.DONE);
        if ("put".equals(op)) {
          check(tag + " void result", tail || "VOID".equals(body.seen));
          check(tag + " publishes", m.peekTrace() == putVal && m.isFull());
        } else {
          check(tag + " delivers value", (tail ? f.r[0] : body.seen) == payload);
          if ("take".equals(op)) {
            check(tag + " consumes", m.isEmpty());
          } else {
            check(tag + " preserves", m.isFull() && m.peekTrace() == payload);
          }
        }
        check(tag + " pushes no frame", f.framesPushed == frames0);
        check(tag + " leaves bank past staging", bankIntact(f, sentinels));
      }
    }
  }

  private static Fiber parkedTaker(Scheduler s, MVar m) {
    Fiber t = MVarCheck.newUnqueued(s, 0);
    t.yieldToScheduler = false;
    t.next = ContinueResume.frame();
    if (m.take(t) != Abi.BLOCK || t.state != FiberState.BLOCKED) {
      throw new AssertionError("taker did not park");
    }
    checks++;
    return t;
  }

  private static Fiber parkedPutter(Scheduler s, MVar m, Object value) {
    Fiber p = MVarCheck.newUnqueued(s, 0);
    p.yieldToScheduler = false;
    stagePut(p, m, value);
    if (m.put(p) != Abi.BLOCK || p.state != FiberState.BLOCKED) {
      throw new AssertionError("putter did not park");
    }
    checks++;
    return p;
  }

  private static Fiber parkedReader(Scheduler s, MVar m) {
    Fiber r = MVarCheck.newUnqueued(s, 0);
    r.yieldToScheduler = false;
    r.next = ContinueResume.frame();
    if (m.read(r) != Abi.BLOCK || r.state != FiberState.BLOCKED) {
      throw new AssertionError("reader did not park");
    }
    checks++;
    return r;
  }

  private static void drain(Scheduler s) {
    s.caps.get(0).drainInbox();
  }

  /**
   * Contended MVar ping-pong: the non-blocking half of every handoff (put
   * waking a parked taker, take refilling from a parked putter) completes
   * synchronously with waiter FIFO fairness and reader coexistence.
   */
  private static void contended() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber putter = bare(false);

    if (!FAST) {
      Fiber t = parkedTaker(s, m);
      check("slow-mode handoff parks taker", m.waiters() == 1);
      Fiber slowPutter = bare(false);
      stagePut(slowPutter, m, "S");
      check("slow-mode put hands off", m.put(slowPutter) == Abi.CONTINUE && m.isEmpty());
      drain(s);
      check("slow-mode handoff delivers", t.state == FiberState.READY && "S".equals(t.r[0]));
      check("slow-mode fast methods miss", !m.tryPutSyncFast(putter, "X") && m.isEmpty());
      return;
    }

    // Ping-pong: every put wakes the parked taker without parking itself.
    for (int round = 0; round < 50; round++) {
      Fiber taker = parkedTaker(s, m);
      String payload = "ping-" + round;
      long frames0 = putter.framesPushed;
      check("ping-put hits with waiter", m.tryPutSyncFast(putter, payload));
      check("ping-put stages VOID", putter.r[0] == null && putter.r[1] == null);
      check("ping-put pushes no frame", putter.framesPushed == frames0);
      check("ping handoff leaves EMPTY", m.isEmpty() && m.waiters() == 0);
      drain(s);
      check("ping delivers in order", taker.state == FiberState.READY && payload.equals(taker.r[0]));
    }

    // FIFO waiter fairness: three takers park in order, three puts serve them in order.
    Fiber t1 = parkedTaker(s, m);
    Fiber t2 = parkedTaker(s, m);
    Fiber t3 = parkedTaker(s, m);
    check("three takers queued", m.waiters() == 3);
    check("fifo put A hits", m.tryPutSyncFast(putter, "A"));
    check("fifo put B hits", m.tryPutSyncFast(putter, "B"));
    check("fifo put C hits", m.tryPutSyncFast(putter, "C"));
    check("fifo leaves EMPTY", m.isEmpty() && m.waiters() == 0);
    drain(s);
    check("fifo older gets A", "A".equals(t1.r[0]) && t1.state == FiberState.READY);
    check("fifo middle gets B", "B".equals(t2.r[0]) && t2.state == FiberState.READY);
    check("fifo newer gets C", "C".equals(t3.r[0]) && t3.state == FiberState.READY);

    // Multiple putters with take refill: takes complete synchronously and refill FULL.
    Fiber seed = bare(false);
    seed.r[1] = "S";
    check("refill seed", m.put(seed) == Abi.CONTINUE && m.isFull());
    Fiber p1 = parkedPutter(s, m, "X");
    Fiber p2 = parkedPutter(s, m, "Y");
    check("two putters queued", m.waiters() == 2);
    Fiber taker = bare(false);
    check("refill take S hits", m.tryTakeSyncFast(taker) && "S".equals(taker.r[0]));
    check("refill take S stays FULL", m.isFull() && "X".equals(m.peekTrace()));
    drain(s);
    check("refill wakes p1 READY", p1.state == FiberState.READY);
    check("refill consumes p1 staging", p1.r[0] == null && p1.r[1] == null);
    Fiber taker2 = bare(false);
    check("refill take X hits", m.tryTakeSyncFast(taker2) && "X".equals(taker2.r[0]));
    check("refill take X stays FULL", m.isFull() && "Y".equals(m.peekTrace()));
    drain(s);
    check("refill wakes p2 READY", p2.state == FiberState.READY);
    Fiber taker3 = bare(false);
    check("refill take Y hits", m.tryTakeSyncFast(taker3) && "Y".equals(taker3.r[0]));
    check("refill drains to EMPTY", m.isEmpty() && m.waiters() == 0);

    // Read coexistence: read hits on FULL without disturbing a queued putter.
    Fiber seeder = bare(false);
    seeder.r[1] = "R";
    check("read seed", m.put(seeder) == Abi.CONTINUE);
    Fiber pw = parkedPutter(s, m, "W");
    check("putter queued on FULL", m.waiters() == 1);
    Fiber reader = bare(false);
    check("read hits with queued putter", m.tryReadSyncFast(reader) && "R".equals(reader.r[0]));
    check("read preserves FULL and waiter", m.isFull() && "R".equals(m.peekTrace()) && m.waiters() == 1);
    Fiber drainer = bare(false);
    check("take refills waiter", m.tryTakeSyncFast(drainer) && "R".equals(drainer.r[0]) && m.isFull());
    drain(s);
    check("take wakes putter READY", pw.state == FiberState.READY && "W".equals(m.peekTrace()));

    // Readers queued on EMPTY plus a taker: one put wakes everyone with the value.
    MVar m2 = new MVar(s.trace);
    Fiber r1 = parkedReader(s, m2);
    Fiber r2 = parkedReader(s, m2);
    Fiber rt = parkedTaker(s, m2);
    check("readers plus taker queued", m2.waiters() == 3);
    check("broadcast put hits", m2.tryPutSyncFast(putter, "V"));
    check("broadcast leaves EMPTY", m2.isEmpty() && m2.waiters() == 0);
    drain(s);
    check("broadcast wakes r1", r1.state == FiberState.READY && "V".equals(r1.r[0]));
    check("broadcast wakes r2", r2.state == FiberState.READY && "V".equals(r2.r[0]));
    check("broadcast wakes taker", rt.state == FiberState.READY && "V".equals(rt.r[0]));
    check("broadcast conserves single value", m2.isEmpty());
  }

  /** Catch handler recording delivery for the async scenarios. */
  static final class CatchIt extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w10-catch", 0, 1, 0, 0);
    boolean ran;

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      return Abi.DONE;
    }
  }

  /** Slow blocking take through the Dispatcher (parks when EMPTY). */
  static final class SlowTakeBlock extends Code {
    final MVar m;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w10-slow-take", 0, 0, 0, 0);

    SlowTakeBlock(MVar m) {
      this.m = m;
    }

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.next = ContinueResume.frame();
      return m.take(f);
    }
  }

  /** Slow blocking put through the Dispatcher (parks when FULL). */
  static final class SlowPutBlock extends Code {
    final MVar m;
    final Object val;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w10-slow-put", 0, 0, 0, 0);

    SlowPutBlock(MVar m, Object val) {
      this.m = m;
      this.val = val;
    }

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.next = MVarPutResume.frame();
      f.r[0] = m;
      f.r[1] = val;
      return m.put(f);
    }
  }

  private static Fiber takeBlockFiber(Scheduler s, int mask, CatchIt handler) {
    Fiber f = MVarCheck.newUnqueued(s, 0);
    f.yieldToScheduler = false;
    f.mask = mask;
    f.pushInfo(Stop.frame(0, 1));
    if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed");
    }
    checks++;
    return f;
  }

  /**
   * Async throwTo while blocked on takeMVar#/putMVar#: unmasked and
   * interruptible delivery raises, masked-uninterruptible stays parked, and
   * no MVar item is lost. Any armed delivery state also forces a fast-path
   * miss, while a bare mask alone still hits.
   */
  private static void async() {
    // Unmasked take-block: the request is pending when the fiber parks, so
    // the BLOCK-arm poll cancels the wait (REMOVED) and raises into the
    // handler; the cell stays EMPTY with no waiter left behind.
    {
      Scheduler s = new Scheduler(1);
      MVar m = new MVar(s.trace);
      CatchIt handler = new CatchIt();
      Fiber f = takeBlockFiber(s, Abi.UNMASKED, handler);
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, new Object()), "w10-take");
      f.next = new SlowTakeBlock(m).self;
      int status = Dispatcher.run(f);
      check("unmasked take-block delivers DONE", status == Abi.DONE && handler.ran);
      check("unmasked take-block conserves EMPTY", m.isEmpty() && m.waiters() == 0);
    }

    // Masked-interruptible take-block: still delivered (MVar is interruptible).
    {
      Scheduler s = new Scheduler(1);
      MVar m = new MVar(s.trace);
      CatchIt handler = new CatchIt();
      Fiber f = takeBlockFiber(s, Abi.MASKED_INTERRUPTIBLE, handler);
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, new Object()), "w10-take-mi");
      f.next = new SlowTakeBlock(m).self;
      int status = Dispatcher.run(f);
      check("masked-interruptible take-block delivers DONE", status == Abi.DONE && handler.ran);
      check("masked-interruptible conserves EMPTY", m.isEmpty() && m.waiters() == 0);
    }

    // Masked-uninterruptible take-block: no delivery, stays parked.
    {
      Scheduler s = new Scheduler(1);
      MVar m = new MVar(s.trace);
      CatchIt handler = new CatchIt();
      Fiber f = takeBlockFiber(s, Abi.MASKED_UNINTERRUPTIBLE, handler);
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, new Object()), "w10-take-mu");
      f.next = new SlowTakeBlock(m).self;
      int status = Dispatcher.run(f);
      check("masked-uninterruptible take-block stays BLOCK", status == Abi.BLOCK && !handler.ran);
      check("masked-uninterruptible stays parked", f.state == FiberState.BLOCKED && m.waiters() == 1);
      check("masked-uninterruptible keeps request", f.pendingAsyncCount() >= 1);
    }

    // Put-block throwTo: the cell value is conserved, the new payload never injected.
    {
      Scheduler s = new Scheduler(1);
      MVar m = new MVar(s.trace);
      Fiber seed = bare(false);
      seed.r[1] = "KEEP";
      check("put-block seed", m.put(seed) == Abi.CONTINUE);
      CatchIt handler = new CatchIt();
      Fiber p = takeBlockFiber(s, Abi.UNMASKED, handler);
      p.asyncHarness.throwTo(p, new HsException(HsException.USER, new Object()), "w10-put");
      p.next = new SlowPutBlock(m, "NEW").self;
      int status = Dispatcher.run(p);
      check("put-block throwTo delivers DONE", status == Abi.DONE && handler.ran);
      check("put-block conserves cell", m.isFull() && "KEEP".equals(m.peekTrace()));
    }

    // Gate unit tests: any armed delivery state forces a miss without consuming fuel.
    {
      MVar m = new MVar();
      Fiber seed = bare(false);
      seed.r[1] = "G";
      check("gate seed", m.put(seed) == Abi.CONTINUE);
      AsyncReq req = new AsyncReq(0L, new HsException(HsException.USER, new Object()), "w10-gate", null);

      Fiber pending = bare(false);
      pending.enqueueAsync(req);
      long fuelBefore = pending.fuel;
      check("pending async misses take", !m.tryTakeSyncFast(pending));
      check("pending async misses read", !m.tryReadSyncFast(pending));
      check("pending async misses put", !m.tryPutSyncFast(pending, "X"));
      check("pending miss consumes no fuel", pending.fuel == fuelBefore);
      check("pending miss disturbs nothing", m.isFull() && "G".equals(m.peekTrace()));

      Fiber delivering = bare(false);
      delivering.deliveringAsync = true;
      check("delivering async misses", !m.tryTakeSyncFast(delivering));

      Fiber skipped = bare(false);
      skipped.skipAsyncPoll = true;
      check("skipAsyncPoll misses", !m.tryTakeSyncFast(skipped));

      Fiber deferred = bare(false);
      deferred.deferredAsync = req;
      check("deferred async misses", !m.tryTakeSyncFast(deferred));

      Fiber limited = bare(false);
      limited.allocLimitEnabled = true;
      check("alloc limit misses", !m.tryTakeSyncFast(limited));

      // A bare mask with nothing pending still hits in fast mode: masking only
      // matters at delivery (in slow mode every fast path misses anyway).
      Fiber masked = bare(false);
      masked.mask = Abi.MASKED_UNINTERRUPTIBLE;
      if (FAST) {
        check("bare mask still hits", m.tryReadSyncFast(masked) && "G".equals(masked.r[0]));
      } else {
        check("slow mode misses under mask", !m.tryReadSyncFast(masked));
      }
    }
  }

  /** One-shot block returning CONTINUE once, then DONE (fuel/YIELD probe). */
  static final class YieldProbe extends Code {
    final MVar m;
    final Object payload;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w10-yield", 0, 0, 0, 0);
    int runs;

    YieldProbe(MVar m, Object payload) {
      this.m = m;
      this.payload = payload;
    }

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (runs > 1) {
        return Abi.DONE;
      }
      if (m.tryTakeSyncFast(f)) {
        return Abi.RETURN;
      }
      f.next = ContinueResume.frame();
      int status = m.take(f);
      if (status == Abi.CONTINUE) {
        // Re-enter this probe: generated blocks always install the next
        // block before returning CONTINUE.
        f.next = self;
      }
      return status;
    }
  }

  /**
   * Fuel exhaustion: the gate leaves fuel at most 0 on a miss, and the slow
   * path / frame boundary yields promptly on a tight uncontended loop.
   */
  private static void fuel() {
    // Unit: fuel=1 forces a miss and leaves fuel <= 0 in fast mode.
    {
      MVar m = new MVar();
      Fiber seed = bare(false);
      seed.r[1] = "F";
      check("fuel seed", m.put(seed) == Abi.CONTINUE);
      Fiber f = new Fiber(1, 1024, false);
      f.pushInfo(Stop.frame(0, 1));
      check("fuel=1 misses", !m.tryTakeSyncFast(f));
      if (FAST) {
        check("fuel exhausted stays <= 0", f.fuel <= 0);
      } else {
        check("slow mode keeps fuel", f.fuel == 1);
      }
      check("fuel miss disturbs nothing", m.isFull() && "F".equals(m.peekTrace()));
    }

    // Dispatcher: a tight uncontended loop with spent fuel yields promptly.
    {
      MVar m = new MVar();
      Object payload = new Object();
      Fiber seed = bare(false);
      seed.r[1] = payload;
      check("yield seed", m.put(seed) == Abi.CONTINUE);
      Fiber f = new Fiber(1, 1024, false);
      f.pushInfo(Stop.frame(0, 1));
      YieldProbe body = new YieldProbe(m, payload);
      f.next = body.self;
      int status = Dispatcher.run(f);
      check("tight loop completes", status == Abi.DONE && body.runs == 2);
      check("tight loop takes value", f.r[0] == payload && m.isEmpty());
      if (FAST) {
        check("spent fuel yields", f.yields >= 1);
        check("fuel reset after yield", f.fuel > 0);
      } else {
        check("slow mode never yields", f.yields == 0);
      }
    }
  }

  static final String PROBE = "ghcjvm/rts/Wave10MVarFastPathProbe";

  /**
   * Builds a probe class whose static methods replicate the exact call
   * shapes the W10-6 emitter emits (checkcast, fiber load, optional value
   * load, the new invokevirtual, the miss branch, and the hit-path
   * {@code f.r[0]} load), so {@link Loader#check} and the host verifier
   * judge the real shapes. Only allowlisted references are used
   * ({@code Code}, {@code MVar}, {@code Fiber}, {@code Info},
   * {@code java/lang/Object}, primitives), with the class naming itself as
   * its own module prefix.
   */
  static byte[] probeBytes() {
    ClassDesc self = ClassDesc.ofInternalName(PROBE);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc mvar = ClassDesc.of("ghcjvm.rts.MVar");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
    ClassDesc refs = ConstantDescs.CD_Object.arrayType();
    return ClassFile.of()
        .build(
            self,
            clb -> {
              clb.withSuperclass(code);
              clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
              clb.withMethodBody(
                  "<init>",
                  MethodTypeDesc.of(ConstantDescs.CD_void),
                  ClassFile.ACC_PUBLIC,
                  cb -> {
                    cb.aload(0);
                    cb.invokespecial(code, "<init>", MethodTypeDesc.of(ConstantDescs.CD_void));
                    cb.return_();
                  });
              clb.withMethodBody(
                  "run",
                  MethodTypeDesc.of(
                      ConstantDescs.CD_int, ConstantDescs.CD_int, fiber),
                  ClassFile.ACC_PUBLIC,
                  cb -> {
                    cb.ldc(Abi.DONE);
                    cb.ireturn();
                  });
              clb.withMethodBody(
                  "info",
                  MethodTypeDesc.of(info, ConstantDescs.CD_int),
                  ClassFile.ACC_PUBLIC,
                  cb -> {
                    cb.aconst_null();
                    cb.areturn();
                  });
              // static boolean probePut(MVar, Fiber, Object): the emitted put shape.
              clb.withMethodBody(
                  "probePut",
                  MethodTypeDesc.of(
                      ConstantDescs.CD_boolean, mvar, fiber, ConstantDescs.CD_Object),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                  cb -> {
                    Label slow = cb.newLabel();
                    cb.aload(0);
                    cb.checkcast(mvar);
                    cb.aload(1);
                    cb.aload(2);
                    cb.invokevirtual(
                        mvar,
                        "tryPutSyncFast",
                        MethodTypeDesc.of(
                            ConstantDescs.CD_boolean, fiber, ConstantDescs.CD_Object));
                    cb.ifeq(slow);
                    cb.iconst_1();
                    cb.ireturn();
                    cb.labelBinding(slow);
                    cb.iconst_0();
                    cb.ireturn();
                  });
              // static Object probeTake(MVar, Fiber): the emitted take shape
              // with the hit-path f.r[0] load.
              clb.withMethodBody(
                  "probeTake",
                  MethodTypeDesc.of(ConstantDescs.CD_Object, mvar, fiber),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                  cb -> {
                    Label slow = cb.newLabel();
                    cb.aload(0);
                    cb.checkcast(mvar);
                    cb.aload(1);
                    cb.invokevirtual(
                        mvar, "tryTakeSyncFast", MethodTypeDesc.of(ConstantDescs.CD_boolean, fiber));
                    cb.ifeq(slow);
                    cb.aload(1);
                    cb.getfield(fiber, "r", refs);
                    cb.iconst_0();
                    cb.aaload();
                    cb.areturn();
                    cb.labelBinding(slow);
                    cb.aconst_null();
                    cb.areturn();
                  });
              // static Object probeRead(MVar, Fiber): the emitted read shape.
              clb.withMethodBody(
                  "probeRead",
                  MethodTypeDesc.of(ConstantDescs.CD_Object, mvar, fiber),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                  cb -> {
                    Label slow = cb.newLabel();
                    cb.aload(0);
                    cb.checkcast(mvar);
                    cb.aload(1);
                    cb.invokevirtual(
                        mvar, "tryReadSyncFast", MethodTypeDesc.of(ConstantDescs.CD_boolean, fiber));
                    cb.ifeq(slow);
                    cb.aload(1);
                    cb.getfield(fiber, "r", refs);
                    cb.iconst_0();
                    cb.aaload();
                    cb.areturn();
                    cb.labelBinding(slow);
                    cb.aconst_null();
                    cb.areturn();
                  });
            });
  }

  /**
   * Bytecode verification of the emitted fast-path shapes: the probe passes
   * {@link Loader#check} (strict verification when
   * {@code -Dghcjvm.allowUserFfi=false}), links through {@link Loader}, and
   * its methods execute the real fast paths with mode-exact outcomes. Run
   * this JVM with {@code -Xverify:all} for the belt-and-braces pass.
   */
  private static void bytecode() throws Exception {
    byte[] bytes = probeBytes();
    try {
      Loader.check(PROBE, PROBE, bytes);
    } catch (Loader.Rejected rejected) {
      throw new AssertionError("probe Loader.check rejected: " + rejected.getMessage());
    }
    checks++;
    Class<?> probe = new Loader(Map.of(PROBE, bytes)).load(PROBE, PROBE);
    check("probe links", probe.getName().equals(PROBE.replace('/', '.')));
    MVar m = new MVar();
    Object v = new Object();
    Object putResult =
        probe
            .getMethod("probePut", MVar.class, Fiber.class, Object.class)
            .invoke(null, m, bare(false), v);
    if (FAST) {
      check("probe put hits", Boolean.TRUE.equals(putResult) && m.isFull());
    } else {
      check("slow probe put misses", Boolean.FALSE.equals(putResult) && m.isEmpty());
    }
    Object takeResult =
        probe.getMethod("probeTake", MVar.class, Fiber.class).invoke(null, m, bare(false));
    if (FAST) {
      check("probe take hits with value", v.equals(takeResult) && m.isEmpty());
      Object emptyTake =
          probe.getMethod("probeTake", MVar.class, Fiber.class).invoke(null, m, bare(false));
      check("probe take on EMPTY misses", emptyTake == null && m.isEmpty());
      Object putAgain =
          probe
              .getMethod("probePut", MVar.class, Fiber.class, Object.class)
              .invoke(null, m, bare(false), v);
      check("probe put-again hits", Boolean.TRUE.equals(putAgain) && m.isFull());
      Object seen =
          probe.getMethod("probeRead", MVar.class, Fiber.class).invoke(null, m, bare(false));
      check("probe read hits with value", v.equals(seen) && m.isFull());
    } else {
      check("slow probe take misses", takeResult == null && m.isEmpty());
      Object readResult =
          probe.getMethod("probeRead", MVar.class, Fiber.class).invoke(null, m, bare(false));
      check("slow probe read misses", readResult == null && m.isEmpty());
    }
  }

  public static void main(String[] args) throws Exception {
    uncontended();
    protocol();
    contended();
    async();
    fuel();
    bytecode();
    System.out.println("Wave10MVarFastPathCheck PASS " + checks + (FAST ? " fast" : " slow"));
  }
}
