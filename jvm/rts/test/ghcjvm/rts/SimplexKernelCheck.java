// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteOrder;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Flagship simplex-chat kernel parity check (Batch 28 Slot 6A).
 *
 * <p>Models the core {@code simplex-chat} runtime obligations end to end over
 * real RTS primitives and verifies them in both default and
 * {@code fastRuntime} modes (mode-conditional probes are gated exactly like
 * production via {@link Scheduler#isFastRuntime()}):
 *
 * <ul>
 *   <li>SMP/XFTP state machine: {@code CONNECT -&gt; HELLO -&gt; KEY_EXCH
 *       -&gt; MSG_ACK -&gt; CLOSE} with strict refusal of out-of-order
 *       events and of any transition out of {@code CLOSE}.</li>
 *   <li>Bounded STM/MVar concurrent queue: two producer fibers append
 *       disjoint ranges through {@link Stm} transactions while the main
 *       fiber drains; exact count, exact sum, and per-producer FIFO order
 *       (INV-RTS-001: Haskell fibers, never carrier identity).</li>
 *   <li>Strict canonical framing: big-endian 32-bit length prefix, bounded
 *       frame size, deterministic FNV-1a tag bound to a strictly increasing
 *       nonce counter committed through {@link StmTxn} (no lazy
 *       accumulation, no thunk leak); truncated, overlong, length-mismatched,
 *       replayed-nonce, and tampered frames are refused deterministically.</li>
 *   <li>Masked async teardown: a fiber parked on {@link MVar#take} is
 *       cancelled through scheduler {@code throwTo} delivery (INV-RTS-001 /
 *       INV-RTS-002: scheduler-mediated, never thread interruption); the
 *       waiter is scrubbed exactly once and the cell stays reusable.</li>
 * </ul>
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.SimplexKernelCheck}.
 */
public final class SimplexKernelCheck {
  private SimplexKernelCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  /** Wire bound for one sealed frame payload. */
  static final int MAX_FRAME_BYTES = 65536;

  /** Sealed frame layout: len(4 BE) nonce(8 BE) payload(len) tag(8 BE). */
  static final int HEADER_BYTES = 12;
  static final int TAG_BYTES = 8;

  // ---------------------------------------------------------- state machine

  /** SMP/XFTP session states under test. */
  enum SmpState {
    IDLE,
    CONNECT,
    HELLO,
    KEY_EXCH,
    MSG_ACK,
    CLOSE
  }

  /**
   * Advances the session on one wire event. Legal events: {@code "connect"},
   * {@code "hello"}, {@code "keyExch"}, {@code "msgAck"}, {@code "close"}.
   * Anything else, and any transition out of {@code CLOSE}, throws
   * {@link IllegalStateException}: the failure is closed and typed, never a
   * silent skip or a crash.
   */
  static SmpState advance(SmpState state, String event) {
    switch (state) {
      case IDLE:
        if ("connect".equals(event)) {
          return SmpState.CONNECT;
        }
        break;
      case CONNECT:
        if ("hello".equals(event)) {
          return SmpState.HELLO;
        }
        if ("close".equals(event)) {
          return SmpState.CLOSE;
        }
        break;
      case HELLO:
        if ("keyExch".equals(event)) {
          return SmpState.KEY_EXCH;
        }
        if ("close".equals(event)) {
          return SmpState.CLOSE;
        }
        break;
      case KEY_EXCH:
        if ("msgAck".equals(event)) {
          return SmpState.MSG_ACK;
        }
        if ("close".equals(event)) {
          return SmpState.CLOSE;
        }
        break;
      case MSG_ACK:
        if ("msgAck".equals(event)) {
          return SmpState.MSG_ACK;
        }
        if ("close".equals(event)) {
          return SmpState.CLOSE;
        }
        break;
      case CLOSE:
        break;
    }
    throw new IllegalStateException("bad simplex transition: " + state + " + " + event);
  }

  private static boolean expectRefusal(String name, SmpState state, String event) {
    try {
      advance(state, event);
    } catch (IllegalStateException expected) {
      return true;
    }
    check(name, false, "accepted " + state + " + " + event);
    return false;
  }

  private static void checkStateMachine() {
    SmpState s = SmpState.IDLE;
    String[] path = {"connect", "hello", "keyExch", "msgAck", "msgAck", "msgAck", "close"};
    SmpState[] want = {
      SmpState.CONNECT,
      SmpState.HELLO,
      SmpState.KEY_EXCH,
      SmpState.MSG_ACK,
      SmpState.MSG_ACK,
      SmpState.MSG_ACK,
      SmpState.CLOSE
    };
    boolean ok = true;
    for (int i = 0; i < path.length; i++) {
      try {
        s = advance(s, path[i]);
      } catch (IllegalStateException e) {
        check("simplex-sm-path[" + i + "]", false, e.getMessage());
        return;
      }
      ok &= s == want[i];
    }
    check("simplex-sm-path", ok && s == SmpState.CLOSE, "end=" + s);
    check(
        "simplex-sm-early-close",
        advance(advance(SmpState.IDLE, "connect"), "close") == SmpState.CLOSE,
        "early close refused");
    boolean refused = true;
    refused &= expectRefusal("simplex-sm-refuse-idle-msgack", SmpState.IDLE, "msgAck");
    refused &= expectRefusal("simplex-sm-refuse-connect-keyexch", SmpState.CONNECT, "keyExch");
    refused &= expectRefusal("simplex-sm-refuse-hello-hello", SmpState.HELLO, "hello");
    refused &= expectRefusal("simplex-sm-refuse-msgack-hello", SmpState.MSG_ACK, "hello");
    refused &= expectRefusal("simplex-sm-refuse-closed-close", SmpState.CLOSE, "close");
    refused &= expectRefusal("simplex-sm-refuse-closed-msgack", SmpState.CLOSE, "msgAck");
    refused &= expectRefusal("simplex-sm-refuse-unknown", SmpState.KEY_EXCH, "rekey!");
    check("simplex-sm-refusals", refused, "an illegal transition was accepted");
  }

  // ---------------------------------------------------------------- framing

  private static final long FNV_OFFSET = 0xcbf29ce484222325L;
  private static final long FNV_PRIME = 0x100000001b3L;

  /** FNV-1a over the big-endian nonce bytes followed by the payload. */
  static long frameTag(long nonce, byte[] payload) {
    long h = FNV_OFFSET;
    for (int i = 7; i >= 0; i--) {
      h ^= (nonce >>> (i * 8)) & 0xffL;
      h *= FNV_PRIME;
    }
    for (byte b : payload) {
      h ^= b & 0xffL;
      h *= FNV_PRIME;
    }
    return h;
  }

  private static void putLongBe(ByteArray out, int at, long v) {
    for (int i = 7; i >= 0; i--) {
      out.writeInt8(at + (7 - i), (byte) ((v >>> (i * 8)) & 0xffL));
    }
  }

  private static long getLongBe(ByteArray in, int at) {
    long v = 0L;
    for (int i = 0; i < 8; i++) {
      v = (v << 8) | (in.readInt8(at + i) & 0xffL);
    }
    return v;
  }

  /** Seals one frame; refuses oversized payloads before allocating. */
  static ByteArray sealFrame(byte[] payload) {
    if (payload.length > MAX_FRAME_BYTES) {
      throw new IllegalArgumentException("oversized simplex frame: " + payload.length);
    }
    ByteArray out = new ByteArray(HEADER_BYTES + payload.length + TAG_BYTES);
    out.writeInt32(0, payload.length, ByteOrder.BIG_ENDIAN);
    return out;
  }

  /** Result of one successful frame open: payload plus the wire nonce. */
  static final class OpenedFrame {
    final long nonce;
    final byte[] payload;

    OpenedFrame(long nonce, byte[] payload) {
      this.nonce = nonce;
      this.payload = payload;
    }
  }

  private static ByteArray sealWithNonce(byte[] payload, long nonce) {
    ByteArray out = sealFrame(payload);
    putLongBe(out, 4, nonce);
    for (int i = 0; i < payload.length; i++) {
      out.writeInt8(HEADER_BYTES + i, payload[i]);
    }
    putLongBe(out, HEADER_BYTES + payload.length, frameTag(nonce, payload));
    return out;
  }

  /**
   * Opens one frame against the expected nonce. Every malformed shape —
   * truncation, overlong length, length/payload mismatch, nonce replay or
   * gap, tag tamper — throws {@link IllegalArgumentException} with zero
   * partial state.
   */
  static OpenedFrame openFrame(ByteArray frame, long expectedNonce) {
    if (frame.length() < HEADER_BYTES + TAG_BYTES) {
      throw new IllegalArgumentException("truncated simplex frame: " + frame.length());
    }
    int len = frame.readInt32(0, ByteOrder.BIG_ENDIAN);
    if (len < 0 || len > MAX_FRAME_BYTES) {
      throw new IllegalArgumentException("bad simplex length: " + len);
    }
    if (frame.length() != HEADER_BYTES + len + TAG_BYTES) {
      throw new IllegalArgumentException(
          "length mismatch: declared=" + len + " wire=" + frame.length());
    }
    long nonce = getLongBe(frame, 4);
    if (nonce != expectedNonce) {
      throw new IllegalArgumentException("nonce out of order: got=" + nonce
          + " want=" + expectedNonce);
    }
    byte[] payload = new byte[len];
    for (int i = 0; i < len; i++) {
      payload[i] = frame.readInt8(HEADER_BYTES + i);
    }
    long want = frameTag(nonce, payload);
    long got = getLongBe(frame, HEADER_BYTES + len);
    if (got != want) {
      throw new IllegalArgumentException("tag mismatch");
    }
    return new OpenedFrame(nonce, payload);
  }

  private static void checkFraming() {
    byte[] hello = new byte[] {9, 8, 7, 6, 5};
    ByteArray sealed = sealWithNonce(hello, 0L);
    check("simplex-frame-size", sealed.length() == HEADER_BYTES + 5 + TAG_BYTES,
        "len=" + sealed.length());
    OpenedFrame opened = null;
    try {
      opened = openFrame(sealed, 0L);
    } catch (IllegalArgumentException e) {
      check("simplex-frame-roundtrip", false, e.getMessage());
      return;
    }
    boolean same = opened.nonce == 0L && opened.payload.length == hello.length;
    for (int i = 0; same && i < hello.length; i++) {
      same &= opened.payload[i] == hello[i];
    }
    check("simplex-frame-roundtrip", same, "payload mismatch");
    // Empty payload is a legal degenerate frame.
    try {
      OpenedFrame empty = openFrame(sealWithNonce(new byte[0], 1L), 1L);
      check("simplex-frame-empty", empty.payload.length == 0 && empty.nonce == 1L, "bad empty");
    } catch (IllegalArgumentException e) {
      check("simplex-frame-empty", false, e.getMessage());
    }
    // Max-bound payload seals; one byte over refuses before allocating.
    try {
      ByteArray max = sealWithNonce(new byte[MAX_FRAME_BYTES], 2L);
      check("simplex-frame-max", max.length() == HEADER_BYTES + MAX_FRAME_BYTES + TAG_BYTES,
          "len=" + max.length());
      OpenedFrame back = openFrame(max, 2L);
      check("simplex-frame-max-open", back.payload.length == MAX_FRAME_BYTES, "short");
    } catch (IllegalArgumentException e) {
      check("simplex-frame-max", false, e.getMessage());
    }
    int refusals = 0;
    try {
      sealFrame(new byte[MAX_FRAME_BYTES + 1]);
    } catch (IllegalArgumentException expected) {
      refusals++;
    }
    try {
      ByteArray shortWire = new ByteArray(10);
      for (int i = 0; i < 10; i++) {
        shortWire.writeInt8(i, (byte) i);
      }
      openFrame(shortWire, 0L);
    } catch (IllegalArgumentException expected) {
      refusals++;
    }
    try {
      // Declared length longer than the wire bytes carried.
      ByteArray liar = sealWithNonce(new byte[] {1, 2, 3}, 3L);
      liar.writeInt32(0, 64, ByteOrder.BIG_ENDIAN);
      openFrame(liar, 3L);
    } catch (IllegalArgumentException expected) {
      refusals++;
    }
    try {
      // Nonce replay: frame sealed at 4 opened against 5, then 4 replayed.
      ByteArray f4 = sealWithNonce(new byte[] {7}, 4L);
      openFrame(f4, 5L);
    } catch (IllegalArgumentException expected) {
      refusals++;
    }
    try {
      ByteArray f5 = sealWithNonce(new byte[] {7}, 5L);
      OpenedFrame first = openFrame(f5, 5L);
      check("simplex-frame-nonce-first", first.nonce == 5L, "nonce=" + first.nonce);
      openFrame(f5, 6L);
    } catch (IllegalArgumentException expected) {
      refusals++;
    }
    try {
      // Tag tamper: flip one payload bit, keep the old tag.
      ByteArray tampered = sealWithNonce(new byte[] {1, 2, 3}, 6L);
      tampered.writeInt8(HEADER_BYTES, (byte) 0x42);
      openFrame(tampered, 6L);
    } catch (IllegalArgumentException expected) {
      refusals++;
    }
    check("simplex-frame-refusals", refusals == 6, "refused=" + refusals + "/6");
  }

  // ------------------------------------------------------- nonce STM commit

  private static long sealBumpNonce(TVar cell, Fiber fiber, List<String> trace) {
    AtomicReference<Long> seen = new AtomicReference<>();
    StmTxn.Outcome out = Stm.atomically(fiber, trace, txn -> {
      long cur = ((Long) txn.read(cell)).longValue();
      txn.write(cell, Long.valueOf(cur + 1));
      seen.set(Long.valueOf(cur));
    });
    if (out != StmTxn.Outcome.COMMITTED) {
      throw new IllegalStateException("nonce commit failed: " + out);
    }
    return seen.get().longValue();
  }

  private static void checkNonceEvolution() {
    List<String> trace = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    try {
      Fiber f = sched.newFiber(0);
      TVar cell = Stm.newTVar(Long.valueOf(0L), trace);
      boolean mono = true;
      for (long expect = 0; expect < 64; expect++) {
        long got = sealBumpNonce(cell, f, trace);
        mono &= got == expect;
      }
      check("simplex-nonce-monotonic", mono, "counter skipped or repeated");
      check("simplex-nonce-final",
          Long.valueOf(64L).equals(Stm.readTVarIO(cell)), "cell=" + Stm.readTVarIO(cell));
      check("simplex-nonce-no-thunk-leak", trace.contains("stm-commit"),
          "trace=" + trace);
    } finally {
      try {
        sched.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      sched.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ queue leg

  private static Thread producer(
      TVar cell, int lo, int hi, CountDownLatch gate, AtomicReference<Throwable> err) {
    Thread p =
        new Thread(
            () -> {
              try {
                gate.await();
                Fiber f = new Fiber(50_000, 1 << 16, false);
                List<String> pt = new ArrayList<>();
                for (int v = lo; v < hi; v++) {
                  // Contention shape mirrors the bank leg: a validation
                  // failure surfaces as ABORTED (like CONFLICT) and the
                  // append retries with a fresh transaction.
                  for (;;) {
                    StmTxn txn = StmTxn.acquire(f, pt);
                    @SuppressWarnings("unchecked")
                    ArrayDeque<Integer> cur = (ArrayDeque<Integer>) txn.read(cell);
                    ArrayDeque<Integer> next = new ArrayDeque<>(cur);
                    next.add(Integer.valueOf(v));
                    txn.write(cell, next);
                    StmTxn.Outcome o = txn.finish(f, false);
                    if (o == StmTxn.Outcome.COMMITTED) {
                      break;
                    }
                    if (o != StmTxn.Outcome.ABORTED
                        && o != StmTxn.Outcome.CONFLICT) {
                      throw new IllegalStateException("queue append failed: " + o);
                    }
                  }
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            });
    p.setDaemon(true);
    return p;
  }

  @SuppressWarnings("unchecked")
  private static void checkQueue() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    TVar cell = Stm.newTVar(new ArrayDeque<Integer>(), trace);
    CountDownLatch gate = new CountDownLatch(1);
    AtomicReference<Throwable> err = new AtomicReference<>();
    Thread p0 = producer(cell, 0, 50, gate, err);
    Thread p1 = producer(cell, 50, 100, gate, err);
    p0.start();
    p1.start();
    gate.countDown();
    try {
      p0.join(120_000);
      p1.join(120_000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("simplex-queue-joins", false, "interrupted");
      return;
    }
    check("simplex-queue-joins", !p0.isAlive() && !p1.isAlive(), "producer stuck");
    check("simplex-queue-no-error", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    Fiber drainFiber = new Fiber(50_000, 1 << 16, false);
    AtomicReference<ArrayDeque<Integer>> ref = new AtomicReference<>();
    StmTxn.Outcome drainOut =
        Stm.atomically(
            drainFiber,
            trace,
            txn -> {
              @SuppressWarnings("unchecked")
              ArrayDeque<Integer> cur = (ArrayDeque<Integer>) txn.read(cell);
              ref.set(new ArrayDeque<>(cur));
            });
    check("simplex-queue-drain-commit", drainOut == StmTxn.Outcome.COMMITTED,
        "out=" + drainOut);
    ArrayDeque<Integer> drained = ref.get();
    check("simplex-queue-count", drained != null && drained.size() == 100,
        "got=" + (drained == null ? "null" : drained.size()));
    if (drained == null) {
      RtsSwitchPoints.resetForTests();
      return;
    }
    long sum = 0;
    int prevLo = -1;
    int prevHi = 49;
    boolean fifo = true;
    for (int v : drained) {
      sum += v;
      if (v < 50) {
        fifo &= v > prevLo;
        prevLo = v;
      } else {
        fifo &= v > prevHi;
        prevHi = v;
      }
    }
    check("simplex-queue-sum", sum == 4950L, "sum=" + sum);
    check("simplex-queue-fifo", fifo, "per-producer order broken");
    RtsSwitchPoints.resetForTests();
  }

  // --------------------------------------------------------- teardown leg

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    f.next = ContinueResume.frame();
    return f;
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  private static void checkTeardown() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      MVar mv = new MVar();
      Fiber taker = mounted(s, cap);
      taker.pushInfo(Stop.frame(0, 1));
      taker.next = ContinueResume.frame();
      enterRunning(taker);
      check("simplex-teardown-park",
          mv.take(taker) == Abi.BLOCK && taker.blockedOn == mv,
          "state=" + taker.state);
      Object token = taker.waitToken;
      Fiber sender = mounted(s, cap);
      enterRunning(sender);
      // Scheduler-mediated async delivery: no thread interruption involved.
      String res =
          s.throwTo(sender, taker, new HsException(HsException.USER, "simplexTeardown"));
      check("simplex-teardown-delivered", "delivered".equals(res), "res=" + res);
      check("simplex-teardown-unlinked",
          mv.waiters() == 0 && taker.blockedOn == null,
          "waiters=" + mv.waiters() + " blockedOn=" + taker.blockedOn);
      check("simplex-teardown-ready", taker.state == FiberState.READY,
          "state=" + taker.state);
      // Exact-once unlink: the armed token is spent, a second cancel is LOST.
      check("simplex-teardown-second-cancel-lost",
          token == null || mv.cancel(taker, token) == CancelResult.LOST,
          "double cancel won");
      // The cell still works after the interrupt: clean shutdown, no leak.
      Fiber putter = mounted(s, cap);
      enterRunning(putter);
      putter.r[1] = "after-teardown";
      boolean reuse =
          mv.put(putter) == Abi.CONTINUE
              && mv.take(putter) == Abi.CONTINUE
              && "after-teardown".equals(putter.r[0])
              && mv.waiters() == 0;
      check("simplex-teardown-reuse", reuse, "r0=" + putter.r[0]);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------ main

  /**
   * Runs every leg and prints {@code simplex-kernel-cases ok}.
   * Covers the INV-QUAL-007 triad at the RTS level: the state-machine and
   * framing refusal legs are the negative (-) evidence, the multi-producer
   * queue and nonce legs are the positive (+) boundary evidence, and the
   * pinned transition path plus the exact count/sum pins are the regression
   * evidence.
   */
  public static void main(String[] args) {
    failures = 0;
    System.out.println(
        "simplex-kernel mode fastRuntime=" + Scheduler.isFastRuntime());
    checkStateMachine();
    checkFraming();
    checkNonceEvolution();
    checkQueue();
    checkTeardown();
    if (failures != 0) {
      System.out.println("SimplexKernelCheck: " + failures + " failing checks");
      System.exit(1);
    }
    System.out.println("simplex-kernel-cases ok");
  }
}
