// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * Wave 10-6: uncontended {@code MVar} synchronous inline fast paths.
 *
 * <p>Covers the {@link MVar#tryPutSyncFast}, {@link MVar#tryTakeSyncFast} and
 * {@link MVar#tryReadSyncFast} contract that the {@code Codegen} MVar emitter
 * calls before pushing a return frame. Hits complete synchronously with NO
 * staging through {@code f.r} (INV-HEAP-002): take/read return the payload
 * {@code Object} directly (or {@link MVar#FAST_MISS} on a miss), leaving the
 * caller fiber's registers untouched, and put returns a boolean hit flag
 * likewise without touching the caller bank; only woken waiter fibers'
 * registers are written, exactly as the slow path writes them. Generated
 * code moves the payload straight into a Java local (or pops it when the
 * continuation takes no value) and jumps straight to its inline
 * continuation delivery with no {@code ReturnFrame}, no 256-slot {@code
 * clearResultBank}, no resume install, and no {@code Dispatcher} round
 * trip. Misses fall through to the exact slow path.
 *
 * <p>Shape of coverage (no static {@code ghcjvm.compiler} references: this
 * module builds against the RTS alone, so the real Codegen/MVarFamily
 * emission below is driven reflectively with the compiler classes on the
 * run classpath, alongside the pre-existing {@code MVarPutEmitCheck}):
 * uncontended loops with frame/fuel/bank accounting, tail and non-tail
 * continuation protocol blocks through {@link Dispatcher}, contended
 * ping-pong with FIFO waiter fairness and reader coexistence, async
 * {@code throwTo} while blocked (masked, unmasked, interruptible) with value
 * conservation, owner-capability inbox gating, cancellation racing fast
 * waiter handoff, real-emission stale-root probes (discarding Scrut and
 * empty-join continuations), a 10-deep non-tail read chain with linear
 * method/size bounds, fuel exhaustion yielding, and the exact emitted call
 * shapes as classfile bytes through {@link Loader#check} plus reflective
 * execution.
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
   * Uncontended newMVar/put/take/read loops: hits return the payload
   * directly (or a boolean for put) with zero frames, exact fuel debit, an
   * untouched caller bank INCLUDING the staging lanes (P1 INV-HEAP-002: the
   * fast path never writes {@code f.r}), and an untouched bank past the
   * staging lanes. Checking fibers and slow mode always miss and keep exact
   * slow-path behavior.
   */
  private static void uncontended() {
    MVar m = new MVar();
    Object v = new Object();
    Object w = new Object();

    Fiber f = valueFiber(false);
    Object[] sentinels = poisonBank(f);
    // P1: the staging lanes carry caller-owned values across the op; a hit
    // must leave them exactly as found (no f.r staging, no clearing).
    Object lane0 = new Object();
    Object lane1 = new Object();
    f.r[0] = lane0;
    f.r[1] = lane1;
    long fuel0 = f.fuel;
    long frames0 = f.framesPushed;
    if (FAST) {
      check("uncontended put hits", m.tryPutSyncFast(f, v));
      check("put hit leaves caller lanes", f.r[0] == lane0 && f.r[1] == lane1);
      check("put hit publishes FULL", m.isFull() && m.peekTrace() == v);
      check("put hit pushes no frame", f.framesPushed == frames0);
      check("put hit debits one fuel", f.fuel == fuel0 - 1);
      check("put hit leaves bank past staging", bankIntact(f, sentinels));
      check("uncontended take hits", m.tryTakeSyncFast(f) == v);
      check("take hit leaves caller lanes", f.r[0] == lane0 && f.r[1] == lane1);
      check("take hit empties", m.isEmpty() && m.peekTrace() == null);
      check("take hit pushes no frame", f.framesPushed == frames0);
      check("uncontended read misses when empty", m.tryReadSyncFast(f) == MVar.FAST_MISS);
      check("read miss leaves registers", f.r[0] == lane0 && f.r[1] == lane1
          && bankIntact(f, sentinels));
      check("uncontended put hits again", m.tryPutSyncFast(f, w));
      check("put hit leaves caller lanes again", f.r[0] == lane0 && f.r[1] == lane1);
      check("uncontended read hits when full", m.tryReadSyncFast(f) == w);
      check("read hit leaves caller lanes", f.r[0] == lane0 && f.r[1] == lane1);
      check("read hit preserves FULL", m.isFull() && m.peekTrace() == w);
      check("read hit pushes no frame", f.framesPushed == frames0);
      // Tight loop: 1000 put/take pairs, every one a hit, zero frames.
      // The cell holds w on entry, then v from the first put on.
      for (int i = 0; i < 1000; i++) {
        Object got = m.tryTakeSyncFast(f);
        if (got == MVar.FAST_MISS) {
          throw new AssertionError("uncontended loop take miss at " + i);
        }
        if (got != (i == 0 ? w : v)) {
          throw new AssertionError("uncontended loop value flip at " + i);
        }
        if (!m.tryPutSyncFast(f, v)) {
          throw new AssertionError("uncontended loop put miss at " + i);
        }
      }
      checks++;
      check("loop hits push no frame", f.framesPushed == frames0);
      check("loop leaves caller lanes", f.r[0] == lane0 && f.r[1] == lane1);
      check("loop debits exact fuel", f.fuel == fuel0 - 5 - 2000);
      check("loop leaves bank past staging", bankIntact(f, sentinels));
      check("loop conserves value", m.tryTakeSyncFast(f) == v && m.isEmpty());
    } else {
      long slowFuel = f.fuel;
      check("slow-mode put misses", !m.tryPutSyncFast(f, v));
      check("slow-mode take misses", m.tryTakeSyncFast(f) == MVar.FAST_MISS);
      check("slow-mode read misses", m.tryReadSyncFast(f) == MVar.FAST_MISS);
      check("slow-mode miss consumes no fuel", f.fuel == slowFuel);
      check("slow-mode miss touches nothing", f.r[0] == lane0 && f.r[1] == lane1 && m.isEmpty());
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
    check("checking take misses", m.tryTakeSyncFast(c) == MVar.FAST_MISS);
    check("checking read misses", m.tryReadSyncFast(c) == MVar.FAST_MISS);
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
      // The RTS fast path never stages through f.r (P1 INV-HEAP-002):
      // take/read hand back the payload Object, put a boolean. Staging the
      // payload into the registers here mimics exactly what the emitted
      // probe does with it (astore to a local, then deliver), so the
      // transfer-equivalent return block below observes the same shape.
      Object got;
      boolean hit;
      if ("put".equals(op)) {
        hit = m.tryPutSyncFast(f, putVal);
        got = null;
      } else if ("take".equals(op)) {
        got = m.tryTakeSyncFast(f);
        hit = got != MVar.FAST_MISS;
      } else {
        got = m.tryReadSyncFast(f);
        hit = got != MVar.FAST_MISS;
      }
      if (!hit) {
        return f.fault("w10: unexpected fast-path miss for " + op);
      }
      if (got != null) {
        f.r[0] = got;
        f.r[1] = null;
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
    // P1: the handoff path leaves the CALLER lanes untouched (only the woken
    // waiter fiber's registers are written, exactly as the slow path does).
    Object pingLane0 = new Object();
    Object pingLane1 = new Object();
    putter.r[0] = pingLane0;
    putter.r[1] = pingLane1;
    for (int round = 0; round < 50; round++) {
      Fiber taker = parkedTaker(s, m);
      String payload = "ping-" + round;
      long frames0 = putter.framesPushed;
      check("ping-put hits with waiter", m.tryPutSyncFast(putter, payload));
      check("ping-put leaves caller lanes", putter.r[0] == pingLane0 && putter.r[1] == pingLane1);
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
    check("refill take S hits", "S".equals(m.tryTakeSyncFast(taker)) && taker.r[0] == null);
    check("refill take S stays FULL", m.isFull() && "X".equals(m.peekTrace()));
    drain(s);
    check("refill wakes p1 READY", p1.state == FiberState.READY);
    check("refill consumes p1 staging", p1.r[0] == null && p1.r[1] == null);
    Fiber taker2 = bare(false);
    check("refill take X hits", "X".equals(m.tryTakeSyncFast(taker2)) && taker2.r[0] == null);
    check("refill take X stays FULL", m.isFull() && "Y".equals(m.peekTrace()));
    drain(s);
    check("refill wakes p2 READY", p2.state == FiberState.READY);
    Fiber taker3 = bare(false);
    check("refill take Y hits", "Y".equals(m.tryTakeSyncFast(taker3)) && taker3.r[0] == null);
    check("refill drains to EMPTY", m.isEmpty() && m.waiters() == 0);

    // Read coexistence: read hits on FULL without disturbing a queued putter.
    Fiber seeder = bare(false);
    seeder.r[1] = "R";
    check("read seed", m.put(seeder) == Abi.CONTINUE);
    Fiber pw = parkedPutter(s, m, "W");
    check("putter queued on FULL", m.waiters() == 1);
    Fiber reader = bare(false);
    check("read hits with queued putter", "R".equals(m.tryReadSyncFast(reader)) && reader.r[0] == null);
    check("read preserves FULL and waiter", m.isFull() && "R".equals(m.peekTrace()) && m.waiters() == 1);
    Fiber drainer = bare(false);
    check("take refills waiter",
        "R".equals(m.tryTakeSyncFast(drainer)) && drainer.r[0] == null && m.isFull());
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
      check("pending async misses take", m.tryTakeSyncFast(pending) == MVar.FAST_MISS);
      check("pending async misses read", m.tryReadSyncFast(pending) == MVar.FAST_MISS);
      check("pending async misses put", !m.tryPutSyncFast(pending, "X"));
      check("pending miss consumes no fuel", pending.fuel == fuelBefore);
      check("pending miss disturbs nothing", m.isFull() && "G".equals(m.peekTrace()));

      Fiber delivering = bare(false);
      delivering.deliveringAsync = true;
      check("delivering async misses", m.tryTakeSyncFast(delivering) == MVar.FAST_MISS);

      Fiber skipped = bare(false);
      skipped.skipAsyncPoll = true;
      check("skipAsyncPoll misses", m.tryTakeSyncFast(skipped) == MVar.FAST_MISS);

      Fiber deferred = bare(false);
      deferred.deferredAsync = req;
      check("deferred async misses", m.tryTakeSyncFast(deferred) == MVar.FAST_MISS);

      Fiber limited = bare(false);
      limited.allocLimitEnabled = true;
      check("alloc limit misses", m.tryTakeSyncFast(limited) == MVar.FAST_MISS);

      // A bare mask with nothing pending still hits in fast mode: masking only
      // matters at delivery (in slow mode every fast path misses anyway).
      Fiber masked = bare(false);
      masked.mask = Abi.MASKED_UNINTERRUPTIBLE;
      if (FAST) {
        check("bare mask still hits", "G".equals(m.tryReadSyncFast(masked)) && masked.r[0] == null);
      } else {
        check("slow mode misses under mask", m.tryReadSyncFast(masked) == MVar.FAST_MISS);
      }
    }
  }

  /** One-shot block returning CONTINUE once, then DONE (fuel/YIELD probe). */
  static final class YieldProbe extends Code {
    final MVar m;
    final Object payload;
    final Info self = Info.block(this, 0, Abi.FUNCTION, "w10-yield", 0, 0, 0, 0);
    int runs;
    Object seen;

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
      // The payload arrives as the fast-path return value, never staged
      // through f.r by the RTS (P1 INV-HEAP-002).
      Object got = m.tryTakeSyncFast(f);
      if (got != MVar.FAST_MISS) {
        seen = got;
        return Abi.RETURN;
      }
      f.next = ContinueResume.frame();
      int status = m.take(f);
      if (status == Abi.CONTINUE) {
        // The slow path stages through f.r exactly like generated code
        // observes it; capture what it staged.
        seen = f.r[0];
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
      check("fuel=1 misses", m.tryTakeSyncFast(f) == MVar.FAST_MISS);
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
      check("tight loop takes value", body.seen == payload && m.isEmpty());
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
   * load, the new invokevirtual, the {@code FAST_MISS} miss branch, and the
   * payload-on-the-stack hit path with no {@code f.r} staging), so {@link
   * Loader#check} and the host verifier judge the real shapes. Only
   * allowlisted references are used ({@code Code}, {@code MVar}, {@code
   * Fiber}, {@code Info}, {@code java/lang/Object}, primitives), with the
   * class naming itself as its own module prefix.
   */
  static byte[] probeBytes() {
    ClassDesc self = ClassDesc.ofInternalName(PROBE);
    ClassDesc code = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc mvar = ClassDesc.of("ghcjvm.rts.MVar");
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    ClassDesc info = ClassDesc.of("ghcjvm.rts.Info");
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
              // (payload on the stack, FAST_MISS check, astore on a hit —
              // never staged through f.r: P1 INV-HEAP-002).
              clb.withMethodBody(
                  "probeTake",
                  MethodTypeDesc.of(ConstantDescs.CD_Object, mvar, fiber),
                  ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                  cb -> {
                    Label slowPop = cb.newLabel();
                    Label slow = cb.newLabel();
                    cb.aload(0);
                    cb.checkcast(mvar);
                    cb.aload(1);
                    cb.invokevirtual(
                        mvar, "tryTakeSyncFast", MethodTypeDesc.of(ConstantDescs.CD_Object, fiber));
                    cb.dup();
                    cb.getstatic(mvar, "FAST_MISS", ConstantDescs.CD_Object);
                    cb.if_acmpeq(slowPop);
                    cb.areturn();
                    cb.labelBinding(slowPop);
                    cb.pop();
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
                    Label slowPop = cb.newLabel();
                    Label slow = cb.newLabel();
                    cb.aload(0);
                    cb.checkcast(mvar);
                    cb.aload(1);
                    cb.invokevirtual(
                        mvar, "tryReadSyncFast", MethodTypeDesc.of(ConstantDescs.CD_Object, fiber));
                    cb.dup();
                    cb.getstatic(mvar, "FAST_MISS", ConstantDescs.CD_Object);
                    cb.if_acmpeq(slowPop);
                    cb.areturn();
                    cb.labelBinding(slowPop);
                    cb.pop();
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

  // -------------------------------------------- reflective Codegen harness
  //
  // The RTS test module compiles against the RTS alone, so every
  // ghcjvm.compiler reference below is reflective (class names as strings
  // only); at run time the checks execute with the compiler classes on the
  // classpath. Failures surface as AssertionError carrying the underlying
  // Codegen.Failure message.

  private static Class<?> compilerClass(String simple) throws Exception {
    return Class.forName("ghcjvm.compiler." + simple);
  }

  private static Constructor<?> ctor(Class<?> c, Class<?>... ps) throws Exception {
    Constructor<?> k = c.getDeclaredConstructor(ps);
    k.setAccessible(true);
    return k;
  }

  private static Method reflect(Class<?> c, String name, Class<?>... ps) throws Exception {
    Method m = c.getDeclaredMethod(name, ps);
    m.setAccessible(true);
    return m;
  }

  private static Object construct(Constructor<?> k, Object... args) {
    try {
      return k.newInstance(args);
    } catch (Exception e) {
      throw new AssertionError("reflect construct: " + e);
    }
  }

  private static Object call(Method m, Object recv, Object... args) {
    try {
      return m.invoke(recv, args);
    } catch (java.lang.reflect.InvocationTargetException e) {
      throw new AssertionError("reflect call failed: " + e.getCause());
    } catch (Exception e) {
      throw new AssertionError("reflect call failed: " + e);
    }
  }

  private static void setInt(Object o, String field, int value) {
    try {
      java.lang.reflect.Field f = o.getClass().getDeclaredField(field);
      f.setAccessible(true);
      f.setInt(o, value);
    } catch (Exception e) {
      throw new AssertionError("reflect setInt: " + e);
    }
  }

  private static void setField(Object o, String field, Object value) {
    try {
      java.lang.reflect.Field f = o.getClass().getDeclaredField(field);
      f.setAccessible(true);
      f.set(o, value);
    } catch (Exception e) {
      throw new AssertionError("reflect setField: " + e);
    }
  }

  private static Object getField(Object o, String field) {
    try {
      java.lang.reflect.Field f = o.getClass().getDeclaredField(field);
      f.setAccessible(true);
      return f.get(o);
    } catch (Exception e) {
      throw new AssertionError("reflect get: " + e);
    }
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> localsOf(Object method) {
    try {
      java.lang.reflect.Field f = method.getClass().getDeclaredField("locals");
      f.setAccessible(true);
      return (Map<String, Object>) f.get(method);
    } catch (Exception e) {
      throw new AssertionError("reflect locals: " + e);
    }
  }

  private static Object rep(String name) throws Exception {
    return compilerClass("Jstg$Rep").getField(name).get(null);
  }

  /** A local variable ident (function scope, so free-variable walks see it). */
  private static Object newIdent(String name) throws Exception {
    return construct(
        ctor(compilerClass("Jstg$Ident"), String.class, String.class, String.class, String.class,
            String.class, String.class, String.class, int.class),
        name, "value", null, null, "var", name, null, 0);
  }

  /** A global ident: skipped by free-variable collection (used for State#). */
  private static Object globalIdent(String name) throws Exception {
    return construct(
        ctor(compilerClass("Jstg$Ident"), String.class, String.class, String.class, String.class,
            String.class, String.class, String.class, int.class),
        name, "value", null, "w10mod", "var", name, null, 0);
  }

  private static Object intLit(String value) throws Exception {
    return construct(
        ctor(compilerClass("Jstg$Lit"), String.class, String.class, String.class, String.class,
            byte[].class, List.class, String.class, String.class),
        "number", "int", value, null, null, null, null, null);
  }

  private static Object primop(String name) throws Exception {
    return construct(
        ctor(compilerClass("Jstg$Op"), String.class, String.class, String.class, String.class,
            String.class, String.class, Boolean.class),
        "primop", name, null, null, null, null, null);
  }

  private static Object varArg(Object ident) throws Exception {
    return construct(ctor(compilerClass("Jstg$VarArg"), compilerClass("Jstg$Ident")), ident);
  }

  private static Object localBinder(Object ident, Object rep) throws Exception {
    return construct(ctor(compilerClass("Jstg$Binder"), compilerClass("Jstg$Ident"), List.class,
        boolean.class), ident, List.of(rep), false);
  }

  private static Object litE(Object lit) throws Exception {
    return construct(ctor(compilerClass("Jstg$LitE"), compilerClass("Jstg$Lit")), lit);
  }

  private static Object appE(Object fun) throws Exception {
    return construct(
        ctor(compilerClass("Jstg$App"), compilerClass("Jstg$Ident"), List.class), fun, List.of());
  }

  /** {@code case scrut of _ { DEFAULT -> rhs }} (poly, single default). */
  private static Object polyDefault(Object scrut, Object binder, Object rhs) throws Exception {
    Object alt = construct(
        ctor(compilerClass("Jstg$Alt"), String.class, compilerClass("Jstg$Ident"),
            compilerClass("Jstg$Lit"), List.class, compilerClass("Jstg$Expr")),
        "default", null, null, List.of(), rhs);
    Object altType = construct(
        ctor(compilerClass("Jstg$AltType"), String.class, int.class, compilerClass("Jstg$Ident"),
            compilerClass("Jstg$Rep")),
        "poly", 0, null, null);
    return construct(
        ctor(compilerClass("Jstg$CaseE"), compilerClass("Jstg$Expr"), compilerClass("Jstg$Binder"),
            compilerClass("Jstg$AltType"), List.class),
        scrut, binder, altType, List.of(alt));
  }

  /** Blocking MVar op applied to a local cell and the (global) state token. */
  private static Object mvarOp(String op, Object mvar, Object state) throws Exception {
    return construct(
        ctor(compilerClass("Jstg$OpE"), compilerClass("Jstg$Op"), List.class, List.class,
            compilerClass("Jstg$Ident")),
        primop(op), List.of(varArg(mvar), varArg(state)), List.of(rep("VOID"), rep("LIFTED")),
        null);
  }

  /** Live Codegen plus cached reflective handles for one emitted module. */
  private static final class Emission {
    Object cg;
    Object ctx;
    Method newBlock;
    Method buildClass;
    Method classNameOf;
    Method expr;
    Method lower;
    Constructor<?> methodCtor;
    Constructor<?> localCtor;
    Constructor<?> tailCtor;
    Constructor<?> toBlockCtor;
    Constructor<?> scrutCtor;
    Object localFunctionsNone;
    Map<?, ?> handlers;
  }

  private static Emission newEmission(String module) throws Exception {
    Emission e = new Emission();
    Class<?> docClass = compilerClass("Jstg$Doc");
    Class<?> ifaceClass = compilerClass("Jstg$Interface");
    Object doc = construct(
        ctor(docClass, String.class, String.class, List.class, List.class, Map.class, Map.class,
            Map.class, ifaceClass),
        "w10-unit", module, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        construct(ctor(ifaceClass, String.class, Map.class), "0", Map.of()));
    Class<?> admission = compilerClass("Admission");
    Object adm = construct(ctor(admission, Map.class), Map.of(module, doc));
    Class<?> codegen = compilerClass("Codegen");
    e.cg = construct(ctor(codegen, admission, docClass, Map.class), adm, doc, Map.of());
    java.lang.reflect.Field ctxF = codegen.getDeclaredField("ctx");
    ctxF.setAccessible(true);
    e.ctx = ctxF.get(e.cg);
    e.newBlock = reflect(codegen, "newBlock", int.class, String.class);
    e.buildClass = reflect(codegen, "buildClass", ClassBuilder.class);
    e.classNameOf = reflect(codegen, "classNameOf", String.class, String.class);
    Class<?> methodClass = compilerClass("Codegen$Method");
    Class<?> localFunctions = compilerClass("LocalFunctions");
    e.methodCtor = ctor(methodClass, codegen, CodeBuilder.class, Map.class, Map.class,
        localFunctions);
    e.localCtor = ctor(compilerClass("Codegen$Local"), int.class, boolean.class);
    e.tailCtor = ctor(compilerClass("Codegen$Tail"));
    e.toBlockCtor = ctor(compilerClass("Codegen$ToBlock"), int.class, List.class, List.class);
    e.scrutCtor = ctor(compilerClass("Codegen$Scrut"), compilerClass("Jstg$CaseE"),
        compilerClass("Codegen$Cont"));
    java.lang.reflect.Field noneF = localFunctions.getDeclaredField("NONE");
    noneF.setAccessible(true);
    e.localFunctionsNone = noneF.get(null);
    Object family = construct(ctor(compilerClass("MVarFamily")));
    e.handlers = (Map<?, ?>) compilerClass("MVarFamily").getMethod("handlers").invoke(family);
    // Look lower up on the public Handler interface: the registered handler
    // itself is a method reference (a package-private synthetic lambda class
    // that this module cannot access directly).
    e.lower = compilerClass("Handler").getMethod("lower", compilerClass("Jstg$OpE"),
        compilerClass("Codegen$Cont"), methodClass, compilerClass("CodegenCtx"));
    e.expr = reflect(codegen, "expr", compilerClass("Jstg$Expr"), compilerClass("Codegen$Cont"),
        methodClass, compilerClass("Codegen$ChainSlot"));
    return e;
  }

  /** A FUNCTION entry block taking one MVar# cell in {@code f.r[0]}. */
  private static Object newEntry(Emission e, String name) {
    Object entry = call(e.newBlock, e.cg, Abi.FUNCTION, name);
    setInt(entry, "wordArgs", 0);
    setInt(entry, "refArgs", 1);
    setInt(entry, "formalArity", 1);
    return entry;
  }

  /** Entry method state: the cell local in slot 4 (mirrors MVarPutEmitCheck). */
  private static Object entryMethod(Emission e, CodeBuilder cb, String mvarKey) {
    Object m = construct(e.methodCtor, e.cg, cb, Map.of(), Map.of(), e.localFunctionsNone);
    localsOf(m).put(mvarKey, construct(e.localCtor, 4, true));
    setInt(m, "next", 6);
    // A function body: case dispatch may inline (as in real closures).
    setField(m, "allowInlineCase", true);
    return m;
  }

  /** Generated-code prologue: move {@code f.r[reg]} into a Java local (clearing it). */
  private static void takeToSlot(CodeBuilder cb, int reg, int slot) {
    cb.aload(1);
    cb.ldc(reg);
    cb.invokevirtual(ClassDesc.of("ghcjvm.rts.Fiber"), "takeR",
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_int));
    cb.astore(slot);
  }

  private record Built(String internalName, byte[] bytes) {}

  private static Built buildBytes(Emission e, String module, String tag) throws Exception {
    String internalName = (String) call(e.classNameOf, null, "w10-unit", module);
    byte[] bytes = ClassFile.of().build(ClassDesc.ofInternalName(internalName), clb -> {
      call(e.buildClass, e.cg, clb);
    });
    try {
      Loader.check(internalName, internalName, bytes);
    } catch (Loader.Rejected rejected) {
      throw new AssertionError(tag + " Loader.check rejected: " + rejected.getMessage());
    }
    checks++;
    return new Built(internalName, bytes);
  }

  private static Code loadCode(Built b, String tag) throws Exception {
    Loader loader = new Loader(Map.of(b.internalName(), b.bytes()));
    Class<?> generated = loader.load(b.internalName(), b.internalName());
    check(tag + " links", generated.getName().equals(b.internalName().replace('/', '.')));
    java.util.List<?> verifyErrors;
    try {
      verifyErrors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
          ClassHierarchyResolver.ofClassLoading(loader))).verify(b.bytes());
    } catch (Exception ex) {
      throw new AssertionError(tag + " verify failed: " + ex);
    }
    if (!verifyErrors.isEmpty()) {
      throw new AssertionError(tag + " verify errors: " + verifyErrors);
    }
    checks++;
    try {
      return (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
          .newInstance(new Info[0], new Object[0], new Info[0]);
    } catch (Exception ex) {
      throw new AssertionError(tag + " instantiate failed: " + ex);
    }
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  /**
   * P1 (INV-HEAP-002): real MVarFamily-emitted takeMVar#/readMVar# with a
   * non-tail case continuation that discards the taken value and returns
   * 42. After a fast hit {@code f.r[0]}/{@code f.r[1]} must be null (no
   * stale guest root — matching the slow path's takeR clearing); an empty
   * cell BLOCKs. In fast mode no frame is pushed on the hit.
   */
  private static void emittedDiscard() throws Exception {
    for (String op : List.of("takeMVar#", "readMVar#")) {
      boolean take = op.equals("takeMVar#");
      String module = "W10Discard" + (take ? "Take" : "Read");
      Emission e = newEmission(module);
      Object entry = newEntry(e, "w10-entry");
      Object tail = construct(e.tailCtor);
      Object caseE = polyDefault(appE(newIdent("wild")), localBinder(newIdent("x"), rep("LIFTED")),
          litE(intLit("42")));
      Object scrut = construct(e.scrutCtor, caseE, tail);
      Object opE = mvarOp(op, newIdent("mvar"), globalIdent("s"));
      Object handler = e.handlers.get(op);
      check("discard " + op + " handler present", handler != null);
      setField(entry, "body", (Consumer<CodeBuilder>) cb -> {
        takeToSlot(cb, 0, 4);
        call(e.lower, handler, opE, scrut, entryMethod(e, cb, "mvar"), e.ctx);
      });
      Code code = loadCode(buildBytes(e, module, "discard " + op), "discard " + op);

      Info conInfo = Info.constructor("W10M", 1, new byte[] {Abi.REP_WORD});
      Object payload = Con.make(conInfo, new long[] {7}, new Object[0]);
      MVar m = new MVar();
      Fiber seed = bare(false);
      seed.r[1] = payload;
      check("discard " + op + " seed put", m.put(seed) == Abi.CONTINUE);

      Fiber f = new Fiber(1000, 1000, false);
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = m;
      long frames0 = f.framesPushed;
      f.next = code.info(0);
      check("discard " + op + " completes", runToDone(f) == Abi.DONE);
      check("discard " + op + " returns 42", f.w[0] == 42L);
      check("discard " + op + " clears stale take root", f.r[0] == null && f.r[1] == null);
      if (FAST) {
        check("discard " + op + " pushes no frame", f.framesPushed == frames0);
      }
      if (take) {
        check("discard take consumes", m.isEmpty());
      } else {
        check("discard read preserves", m.isFull());
      }

      MVar empty = new MVar();
      Fiber g = new Fiber(1000, 1000, false);
      g.pushInfo(Stop.frame(1, 0));
      g.r[0] = empty;
      g.next = code.info(0);
      check("discard " + op + " empty blocks", Dispatcher.run(g) == Abi.BLOCK);
      check("discard " + op + " empty parks", empty.waiters() == 1);
    }
  }

  /**
   * P1 (INV-HEAP-002) pop path: real MVarFamily-emitted takeMVar#/readMVar#
   * with an empty (value-less) join continuation. The hit payload is popped,
   * never staged in {@code f.r}; the join witnesses {@code f.r[0] == null}
   * in {@code f.w[1]} and returns 42 in {@code f.w[0]}. The slow path keeps
   * its exact legacy staging, so the null witness is asserted on the fast
   * hit only.
   */
  private static void emittedEmptyJoin() throws Exception {
    for (String op : List.of("takeMVar#", "readMVar#")) {
      boolean take = op.equals("takeMVar#");
      String module = "W10EmptyJoin" + (take ? "Take" : "Read");
      Emission e = newEmission(module);
      Object entry = newEntry(e, "w10-entry");
      Object after = call(e.newBlock, e.cg, Abi.JOIN, "w10-after");
      setInt(after, "wordArgs", 0);
      setInt(after, "refArgs", 0);
      setField(after, "body", (Consumer<CodeBuilder>) cb -> {
        ClassDesc fiberDesc = ClassDesc.of("ghcjvm.rts.Fiber");
        ClassDesc refsDesc = ConstantDescs.CD_Object.arrayType();
        ClassDesc wordsDesc = ConstantDescs.CD_long.arrayType();
        Label isNull = cb.newLabel();
        Label done = cb.newLabel();
        cb.aload(1);
        cb.getfield(fiberDesc, "r", refsDesc);
        cb.iconst_0();
        cb.aaload();
        cb.ifnull(isNull);
        cb.aload(1);
        cb.getfield(fiberDesc, "w", wordsDesc);
        cb.iconst_1();
        cb.lconst_0();
        cb.lastore();
        cb.goto_(done);
        cb.labelBinding(isNull);
        cb.aload(1);
        cb.getfield(fiberDesc, "w", wordsDesc);
        cb.iconst_1();
        cb.lconst_1();
        cb.lastore();
        cb.labelBinding(done);
        cb.aload(1);
        cb.getfield(fiberDesc, "w", wordsDesc);
        cb.iconst_0();
        cb.ldc(42);
        cb.i2l();
        cb.lastore();
        cb.ldc(Abi.RETURN);
        cb.ireturn();
      });
      int afterLabel = ((Integer) getField(after, "label")).intValue();
      Object join = construct(e.toBlockCtor, afterLabel, List.of(), List.of());
      Object opE = mvarOp(op, newIdent("mvar"), globalIdent("s"));
      Object handler = e.handlers.get(op);
      check("empty-join " + op + " handler present", handler != null);
      setField(entry, "body", (Consumer<CodeBuilder>) cb -> {
        takeToSlot(cb, 0, 4);
        call(e.lower, handler, opE, join, entryMethod(e, cb, "mvar"), e.ctx);
      });
      Code code = loadCode(buildBytes(e, module, "empty-join " + op), "empty-join " + op);

      MVar m = new MVar();
      Object payload = new Object();
      Fiber seed = bare(false);
      seed.r[1] = payload;
      check("empty-join " + op + " seed put", m.put(seed) == Abi.CONTINUE);

      Fiber f = new Fiber(1000, 1000, false);
      f.pushInfo(Stop.frame(2, 0));
      f.r[0] = m;
      long frames0 = f.framesPushed;
      f.next = code.info(0);
      check("empty-join " + op + " completes", runToDone(f) == Abi.DONE);
      check("empty-join " + op + " returns 42", f.w[0] == 42L);
      if (FAST) {
        check("empty-join " + op + " pops without staging", f.w[1] == 1L);
        check("empty-join " + op + " pushes no frame", f.framesPushed == frames0);
      }
      if (take) {
        check("empty-join take consumes", m.isEmpty());
      } else {
        check("empty-join read preserves", m.isFull());
      }
    }
  }

  /**
   * P2 (INV-RTS-002): a {@code MessageThrowTo} sitting in the owner
   * capability's inbox forces every fast path to miss without consuming
   * fuel, so the slow/dispatcher boundary drains the throwTo instead of an
   * inline hit skipping it.
   */
  private static void inboxPending() {
    Scheduler s = new Scheduler(1);
    Fiber target = s.newFiber(0);
    target.mask = Abi.UNMASKED;
    Fiber sender = s.newFiber(0);
    MVar m = new MVar();
    Fiber seed = bare(false);
    seed.r[1] = "V";
    check("inbox seed put", m.put(seed) == Abi.CONTINUE);
    s.postToOwner(target,
        new MessageThrowTo(target, sender, new HsException(HsException.USER, new Object()), true));
    check("inbox pending raised", s.caps.get(0).inboxPending);
    long fuel0 = target.fuel;
    check("inbox take misses", m.tryTakeSyncFast(target) == MVar.FAST_MISS);
    check("inbox read misses", m.tryReadSyncFast(target) == MVar.FAST_MISS);
    check("inbox put misses", !m.tryPutSyncFast(target, "X"));
    check("inbox miss consumes no fuel", target.fuel == fuel0);
    check("inbox miss disturbs nothing",
        m.isFull() && "V".equals(m.peekTrace()) && target.r[0] == null && target.r[1] == null);
  }

  /**
   * Cancellation racing a fast waiter handoff conserves the MVar value: a
   * cancelled taker is gone before the put (the value publishes with no
   * phantom wake), and a put that already handed off is unaffected by a
   * late cancel (the cancel loses). Survivors are served FIFO.
   */
  private static void cancelRace() {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber putter = bare(false);
    if (!FAST) {
      Fiber t = parkedTaker(s, m);
      check("slow cancel removes", m.cancel(t));
      check("slow cancel leaves none", m.waiters() == 0);
      stagePut(putter, m, "S");
      check("slow put publishes", m.put(putter) == Abi.CONTINUE && m.isFull());
      drain(s);
      check("slow no phantom wake", t.state == FiberState.READY && t.r[0] == null);
      check("slow conserves value", "S".equals(m.peekTrace()));
      return;
    }
    // Cancel-then-put: every waiter is gone, so the value publishes.
    Fiber t1 = parkedTaker(s, m);
    Fiber t2 = parkedTaker(s, m);
    check("two takers queued", m.waiters() == 2);
    check("cancel first removes", m.cancel(t1));
    check("cancel second removes", m.cancel(t2));
    check("cancel leaves none", m.waiters() == 0);
    Object lane0 = new Object();
    Object lane1 = new Object();
    putter.r[0] = lane0;
    putter.r[1] = lane1;
    check("put after cancel hits", m.tryPutSyncFast(putter, "V"));
    check("put after cancel leaves caller", putter.r[0] == lane0 && putter.r[1] == lane1);
    check("put after cancel publishes", m.isFull() && "V".equals(m.peekTrace()));
    drain(s);
    check("cancelled stay ready valueless",
        t1.state == FiberState.READY && t1.r[0] == null && t2.state == FiberState.READY
            && t2.r[0] == null);
    // Handoff-then-cancel: the value already left; the late cancel loses.
    MVar m2 = new MVar(s.trace);
    Fiber u = parkedTaker(s, m2);
    check("handoff put hits", m2.tryPutSyncFast(putter, "W"));
    check("handoff leaves EMPTY", m2.isEmpty() && m2.waiters() == 0);
    check("late cancel loses", !m2.cancel(u));
    drain(s);
    check("handoff delivers", u.state == FiberState.READY && "W".equals(u.r[0]));
    // FIFO: survivors are served in order, every value conserved.
    Fiber v1 = parkedTaker(s, m2);
    Fiber v2 = parkedTaker(s, m2);
    check("fifo put one hits", m2.tryPutSyncFast(putter, "X"));
    check("fifo put two hits", m2.tryPutSyncFast(putter, "Y"));
    check("fifo drains", m2.isEmpty() && m2.waiters() == 0);
    drain(s);
    check("fifo order", "X".equals(v1.r[0]) && "Y".equals(v2.r[0])
        && v1.state == FiberState.READY && v2.state == FiberState.READY);
  }

  /**
   * P2: ten sequential non-tail {@code readMVar#} operations compiled through
   * real Codegen/MVarFamily stay linear in methods and bytes, and execute to
   * the exact result. Each level's continuation is a case dispatch containing
   * the rest of the chain; without the probe bound every level duplicated
   * its continuation twice (fast inline plus slow return block: 1,033
   * methods / 220 KB). Outer levels exceed the bound (slow path only) while
   * the innermost level still probes, so the total stays O(N).
   */
  private static void chainTen() throws Exception {
    Emission e = newEmission("W10ChainTen");
    Object entry = newEntry(e, "w10-entry");
    Object mvarId = newIdent("mvar");
    Object stateId = globalIdent("s");
    Object body = litE(intLit("42"));
    for (int i = 10; i >= 1; i--) {
      body = polyDefault(
          mvarOp("readMVar#", mvarId, stateId), localBinder(newIdent("x" + i), rep("LIFTED")),
          body);
    }
    Object tail = construct(e.tailCtor);
    final Object chain = body;
    setField(entry, "body", (Consumer<CodeBuilder>) cb -> {
      takeToSlot(cb, 0, 4);
      call(e.expr, e.cg, chain, tail, entryMethod(e, cb, "mvar"), null);
    });
    Built b = buildBytes(e, "W10ChainTen", "chain ten");
    int methods = ClassFile.of().parse(b.bytes()).methods().size();
    check("chain ten stays linear in methods (" + methods + ")", methods < 40);
    check("chain ten stays small in bytes (" + b.bytes().length + ")",
        b.bytes().length < 15 * 1024);
    Code code = loadCode(b, "chain ten");

    MVar m = new MVar();
    Info conInfo = Info.constructor("W10M", 1, new byte[] {Abi.REP_WORD});
    Object payload = Con.make(conInfo, new long[] {7}, new Object[0]);
    Fiber seed = bare(false);
    seed.r[1] = payload;
    check("chain ten seed put", m.put(seed) == Abi.CONTINUE);

    Fiber f = new Fiber(1000, 1000, false);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = m;
    f.next = code.info(0);
    check("chain ten completes", runToDone(f) == Abi.DONE);
    check("chain ten exact result", f.w[0] == 42L);
    check("chain ten clears take roots", f.r[0] == null && f.r[1] == null);
    check("chain ten conserves cell", m.isFull() && m.peekTrace() == payload);
  }

  /**
   * W10-6: ten-deep non-tail {@code readMVar#} chain threaded through
   * {@code let-no-escape} joins ({@code E_0 = 42}, {@code E_n = case readMVar#
   * m s of x -> let-no-escape j = E_{n-1} in j}) stays linear in methods and
   * bytes and executes to the exact result. Before the Closure-body walk fix
   * the counter skipped join bodies, every level probed, and each level
   * duplicated its continuation twice (5,143 methods / 839 KB at depth 10).
   */
  private static void chainTenJoin() throws Exception {
    Emission e = newEmission("W10ChainTenJoin");
    Object entry = newEntry(e, "w10-entry");
    Object mvarId = newIdent("mvar");
    Object stateId = globalIdent("s");
    Class<?> exprClass = compilerClass("Jstg$Expr");
    Class<?> binderClass = compilerClass("Jstg$Binder");
    Class<?> rhsClass = compilerClass("Jstg$Rhs");
    Constructor<?> closureCtor = ctor(compilerClass("Jstg$Closure"), String.class, String.class,
        List.class, List.class, exprClass, List.class, boolean.class);
    Constructor<?> bindCtor = ctor(compilerClass("Jstg$Bind"), binderClass, rhsClass);
    Constructor<?> letCtor =
        ctor(compilerClass("Jstg$LetE"), boolean.class, boolean.class, List.class, exprClass);
    Object body = litE(intLit("42"));
    for (int i = 10; i >= 1; i--) {
      Object j = newIdent("w10j" + i);
      Object closure = construct(closureCtor, "single", "none", List.of(), List.of(), body,
          List.of(rep("INT")), false);
      Object bind = construct(bindCtor, localBinder(j, rep("INT")), closure);
      Object joinLet = construct(letCtor, true, false, List.of(bind), appE(j));
      body = polyDefault(mvarOp("readMVar#", mvarId, stateId),
          localBinder(newIdent("x" + i), rep("LIFTED")), joinLet);
    }
    Object tail = construct(e.tailCtor);
    final Object chain = body;
    setField(entry, "body", (Consumer<CodeBuilder>) cb -> {
      takeToSlot(cb, 0, 4);
      call(e.expr, e.cg, chain, tail, entryMethod(e, cb, "mvar"), null);
    });
    Built b = buildBytes(e, "W10ChainTenJoin", "chain ten join");
    int methods = ClassFile.of().parse(b.bytes()).methods().size();
    check("chain ten join stays linear in methods (" + methods + ")", methods < 50);
    check("chain ten join stays small in bytes (" + b.bytes().length + ")",
        b.bytes().length < 20 * 1024);
    Code code = loadCode(b, "chain ten join");

    MVar m = new MVar();
    Info conInfo = Info.constructor("W10M", 1, new byte[] {Abi.REP_WORD});
    Object payload = Con.make(conInfo, new long[] {7}, new Object[0]);
    Fiber seed = bare(false);
    seed.r[1] = payload;
    check("chain ten join seed put", m.put(seed) == Abi.CONTINUE);

    Fiber f = new Fiber(1000, 1000, false);
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = m;
    f.next = code.info(0);
    check("chain ten join completes", runToDone(f) == Abi.DONE);
    check("chain ten join exact result", f.w[0] == 42L);
    check("chain ten join clears take roots", f.r[0] == null && f.r[1] == null);
    check("chain ten join conserves cell", m.isFull() && m.peekTrace() == payload);
  }

  public static void main(String[] args) throws Exception {
    uncontended();
    protocol();
    contended();
    async();
    inboxPending();
    cancelRace();
    fuel();
    bytecode();
    emittedDiscard();
    emittedEmptyJoin();
    chainTen();
    chainTenJoin();
    System.out.println("Wave10MVarFastPathCheck PASS " + checks + (FAST ? " fast" : " slow"));
  }
}
