// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 17 Track W17-4 checks: range-unwind {@code CatchFrame} skipping via
 * the {@code Fiber} special-frame side stack, the lock-free uncontended
 * {@code MVar} {@code VarHandle} fast path, and per-fiber reusable
 * {@code StmTxn} objects with small-transaction scalar paths.
 *
 * <p>Sections (all deterministic; every failure is collected and reported):
 * <ol>
 *   <li>Unwind-special audit: {@link Fiber#isUnwindSpecial} recognises every
 *       {@link Code#unwind} override and nothing else.</li>
 *   <li>Deep {@code Catch} unwind across ~700 nested frames with interleaved
 *       claimed {@code UpdateFrame}s (blackholes must update, never hang),
 *       a {@code MaskFrame} (mask state must restore), and the handler must
 *       catch — with {@code unwindFastJumps > 0} proving the range fast
 *       path engaged — plus a warm ns/op report.</li>
 *   <li>Checking-fiber (slow-path bail) unwind with identical outcomes.</li>
 *   <li>Uncontended {@code MVar} put/take conservation + null payload +
 *       read/try ops + ns/op report.</li>
 *   <li>8-thread {@code MVar} ping-pong / producer-consumer linearizability
 *       hammer (200k ops: zero lost wakeups, zero duplicate deliveries,
 *       exact conservation).</li>
 *   <li>Contended waiter handoff, episode uninstall, and trace protocol.</li>
 *   <li>Blocking {@code readMVar} vs lock-free {@code putMVar} /
 *       {@code takeMVar} race hammer (B1: no parked-while-full, bounded
 *       waits, exact budgets).</li>
 *   <li>Multi-threaded 1-{@code TVar} and 2-{@code TVar} STM bank-transfer
 *       conservation (100k txns) + warm ns/op report.</li>
 *   <li>Spill-to-many-{@code TVar} (&gt;2 reads, &gt;1 writes),
 *       {@code retry}/{@code orElse}, and pool acquire-identity/reset.</li>
 * </ol>
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave17CatchMVarStmCheck}.
 */
public final class Wave17CatchMVarStmCheck {
  private Wave17CatchMVarStmCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  // ---------------------------------------------------------- unwind audit

  /** Default-unwind frame shape (ordinary generated return point). */
  private static final class CaseLike extends Code {
    private static final CaseLike CODE = new CaseLike();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "w17-case", 0, 0, 0, 0);

    static Info frame() {
      return FRAME;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w17-case ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Raises a fresh USER payload when run. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w17-raise", 0, 0, 0, 0);
    Object payload;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      payload = new Object();
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Records the handler argument and the entry mask, then ends the fiber. */
  private static final class RecordingHandler extends Code {
    // refArgs=1: installHandler delivers the exception in r[0], which the
    // checking live-extent rule admits only when declared.
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w17-handler", 0, 1, 0, 0);
    Object got;
    int maskSeen = Integer.MIN_VALUE;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      maskSeen = f.mask;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Evaluates a thunk (for post-unwind re-raise probes). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w17-enter", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void auditSpecials() {
    check("audit: update", Fiber.isUnwindSpecial(ThunkUpdate.frame()));
    check("audit: catch", Fiber.isUnwindSpecial(CatchFrame.frame()));
    check("audit: catch-compiled", Fiber.isUnwindSpecial(CatchFrame.compiledFrame()));
    check("audit: mask", Fiber.isUnwindSpecial(MaskFrame.frame()));
    check("audit: atomically", Fiber.isUnwindSpecial(AtomicallyFrame.frame()));
    check("audit: atomically-restart", Fiber.isUnwindSpecial(AtomicallyRestartFrame.frame()));
    check("audit: catch-retry", Fiber.isUnwindSpecial(CatchRetryFrame.frame()));
    check("audit: catch-stm", Fiber.isUnwindSpecial(CatchStmFrame.frame()));
    check("audit: underflow", Fiber.isUnwindSpecial(UnderflowFrame.frame()));
    check("audit: r0seed", Fiber.isUnwindSpecial(StmCatchOps.R0Seed.frame()));
    check("audit: enter-updatee", Fiber.isUnwindSpecial(Thunk.EnterUpdatee.frame()));
    check("audit: async-resume", Fiber.isUnwindSpecial(AsyncResume.frame()));
    check("audit: stop-00", Fiber.isUnwindSpecial(Stop.frame(0, 0)));
    check("audit: stop-12", Fiber.isUnwindSpecial(Stop.frame(1, 2)));
    check("audit: annotate", Fiber.isUnwindSpecial(AnnotateStackFrame.frame()));
    check("audit: annotate-geom", Fiber.isUnwindSpecial(AnnotateStackFrame.frameFor(1, 1)));
    check("audit: default-case", !Fiber.isUnwindSpecial(CaseLike.frame()));
    check("audit: null", !Fiber.isUnwindSpecial(null));
  }

  // ------------------------------------------------- deep catch unwinding

  private static final int UNWIND_GROUPS = 120;
  private static final int REF_ITERS = 10;
  private static final int UNWIND_CASES_PER_GROUP = 5;

  /** Shared counting body for updatee thunks (must never run). */
  private static final class NeverRuns extends Code {
    private final Info self = Info.thunk(this, 0, "w17-never");
    int count;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      return f.raise(new HsException(HsException.USER, new Object()));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pushCases(Fiber f, int n) {
    for (int k = 0; k < n; k++) {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("reserve failed: " + f.faultMessage());
      }
      f.pushInfo(CaseLike.frame());
    }
  }

  /** Builds Stop + Catch + groups of (5 cases + 1 claimed update), mask at midpoint. */
  private static Fiber buildDeepStack(
      RecordingHandler h, NeverRuns body, List<Thunk> updatees, boolean checking) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, checking);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed: " + f.faultMessage());
    }
    for (int g = 0; g < UNWIND_GROUPS; g++) {
      pushCases(f, UNWIND_CASES_PER_GROUP);
      Thunk t = new Thunk(body.entry());
      if (!t.tryClaimForTest()) {
        throw new AssertionError("claim failed at group " + g);
      }
      t.installUpdateFrameForTest(f);
      updatees.add(t);
      if (g == UNWIND_GROUPS / 2 && !MaskFrame.push(f, Abi.MASKED_UNINTERRUPTIBLE)) {
        throw new AssertionError("mask reserve failed: " + f.faultMessage());
      }
    }
    return f;
  }

  private static int runDeepStack(Fiber f) {
    Raiser r = new Raiser();
    f.next = r.entry();
    int st = Dispatcher.run(f);
    if (st != Abi.DONE) {
      throw new AssertionError("deep run st=" + st + " fault=" + f.faultMessage());
    }
    return st;
  }

  private static void deepCatchUnwind() {
    NeverRuns body = new NeverRuns();
    RecordingHandler h = new RecordingHandler();
    List<Thunk> updatees = new ArrayList<>();
    Fiber f = buildDeepStack(h, body, updatees, false);
    check("unwind: single segment", f.isTopSegmentOnly());
    Raiser r = new Raiser();
    f.next = r.entry();
    int st = Dispatcher.run(f);
    check("unwind: done", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("unwind: handler caught", h.got == r.payload, "got=" + h.got);
    check(
        "unwind: fast jumps engaged",
        f.unwindFastJumps > 50,
        "jumps=" + f.unwindFastJumps);
    check(
        "unwind: handler mask",
        h.maskSeen == Abi.MASKED_UNINTERRUPTIBLE,
        "mask=" + h.maskSeen);
    boolean allIndirect = true;
    for (Thunk t : updatees) {
      if (t.stateAcquire() != Thunk.INDIRECTION) {
        allIndirect = false;
        break;
      }
    }
    check("unwind: all blackholes updated", allIndirect);
    check("unwind: bodies never ran", body.count == 0, "count=" + body.count);
    // Re-forcing updated thunks re-raises without re-running (no hang, no repeat).
    for (int k = 0; k < 3; k++) {
      Thunk t = updatees.get(k * 40);
      Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
      g.pushInfo(Stop.frame(0, 0));
      RecordingHandler h2 = new RecordingHandler();
      if (!CatchFrame.push(g, h2.self(), Abi.UNMASKED)) {
        check("unwind: reforce push " + k, false, "reserve failed");
        continue;
      }
      g.next = new EnterThunk(t).entry();
      int st2 = Dispatcher.run(g);
      check(
          "unwind: reforce " + k + " re-raises",
          st2 == Abi.DONE && h2.got == r.payload && body.count == 0,
          "st=" + st2 + " same=" + (h2.got == r.payload) + " count=" + body.count);
    }
    // Warm timing: build vs raise-to-handler, eager vs frame-by-frame.
    for (int w = 0; w < 10; w++) {
      List<Thunk> scratch = new ArrayList<>();
      runDeepStack(buildDeepStack(new RecordingHandler(), new NeverRuns(), scratch, false));
    }
    int iters = 30;
    long buildStart = System.nanoTime();
    List<Fiber> built = new ArrayList<>(iters);
    List<Raiser> raisers = new ArrayList<>(iters);
    List<RecordingHandler> handlers = new ArrayList<>(iters);
    for (int k = 0; k < iters; k++) {
      List<Thunk> scratch = new ArrayList<>();
      RecordingHandler hh = new RecordingHandler();
      Fiber ff = buildDeepStack(hh, new NeverRuns(), scratch, false);
      Raiser rr = new Raiser();
      ff.next = rr.entry();
      built.add(ff);
      raisers.add(rr);
      handlers.add(hh);
    }
    long buildNs = (System.nanoTime() - buildStart) / iters;
    long runStart = System.nanoTime();
    for (int k = 0; k < iters; k++) {
      int tst = Dispatcher.run(built.get(k));
      if (tst != Abi.DONE || handlers.get(k).got != raisers.get(k).payload) {
        check("unwind: timed run " + k, false, "st=" + tst);
        return;
      }
    }
    long runNs = (System.nanoTime() - runStart) / iters;
    System.out.println("w17-unwind-build-ns-per-op " + buildNs);
    System.out.println(
        "w17-unwind-raise-ns-per-op " + runNs + " (" + UNWIND_GROUPS + " updates/"
            + (UNWIND_GROUPS * UNWIND_CASES_PER_GROUP) + " cases, eager jumps)");
    // Frame-by-frame reference on the identical stack (checking fiber forces
    // the dispatcher slow loop; includes per-frame verification overhead).
    List<Fiber> refBuilt = new ArrayList<>(REF_ITERS);
    List<Raiser> refRaisers = new ArrayList<>(REF_ITERS);
    for (int k = 0; k < REF_ITERS; k++) {
      List<Thunk> scratch = new ArrayList<>();
      RecordingHandler hh = new RecordingHandler();
      Fiber ff = buildDeepStack(hh, new NeverRuns(), scratch, true);
      Raiser rr = new Raiser();
      ff.next = rr.entry();
      refBuilt.add(ff);
      refRaisers.add(rr);
    }
    for (int k = 0; k < refBuilt.size(); k++) {
      int rst = Dispatcher.run(refBuilt.get(k));
      if (rst != Abi.DONE) {
        check("unwind: ref warmup " + k, false, "st=" + rst);
        return;
      }
      List<Thunk> scratch = new ArrayList<>();
      RecordingHandler hh = new RecordingHandler();
      Fiber ff = buildDeepStack(hh, new NeverRuns(), scratch, true);
      Raiser rr = new Raiser();
      ff.next = rr.entry();
      refBuilt.set(k, ff);
      refRaisers.set(k, rr);
    }
    long refStart = System.nanoTime();
    for (int k = 0; k < refBuilt.size(); k++) {
      int rst = Dispatcher.run(refBuilt.get(k));
      if (rst != Abi.DONE) {
        check("unwind: ref run " + k, false, "st=" + rst);
        return;
      }
    }
    long refNs = (System.nanoTime() - refStart) / refBuilt.size();
    System.out.println("w17-unwind-raise-slow-ns-per-op " + refNs + " (checking frame-by-frame)");
  }

  private static Fiber buildCheckingStack(RecordingHandler h, NeverRuns body) {
    Fiber f = new Fiber(10_000, 1 << 16, true);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("catch reserve failed: " + f.faultMessage());
    }
    pushCases(f, 5);
    if (!MaskFrame.push(f, Abi.MASKED_UNINTERRUPTIBLE)) {
      throw new AssertionError("mask reserve failed: " + f.faultMessage());
    }
    pushCases(f, 3);
    return f;
  }

  private static void sparseCatchUnwind() {
    // Sparse shape: one catch under ~900 default frames. Eager unwind is a
    // single jump + one handler install; the slow loop pays per-frame
    // dispatch for all 900. Stays single-segment (< 1024 slots).
    RecordingHandler h = new RecordingHandler();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.pushInfo(Stop.frame(0, 0));
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("unwind-sparse: push", false, "reserve failed");
      return;
    }
    pushCases(f, 900);
    check("unwind-sparse: single segment", f.isTopSegmentOnly());
    Raiser r = new Raiser();
    f.next = r.entry();
    for (int w = 0; w < 5; w++) {
      RecordingHandler hw = new RecordingHandler();
      Fiber fw = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      fw.pushInfo(Stop.frame(0, 0));
      CatchFrame.push(fw, hw.self(), Abi.UNMASKED);
      pushCases(fw, 900);
      Raiser rw = new Raiser();
      fw.next = rw.entry();
      if (Dispatcher.run(fw) != Abi.DONE || hw.got != rw.payload) {
        check("unwind-sparse: warmup", false, "st");
        return;
      }
    }
    int st = Dispatcher.run(f);
    check("unwind-sparse: done", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("unwind-sparse: caught", h.got == r.payload, "got=" + h.got);
    check("unwind-sparse: one jump", f.unwindFastJumps == 1, "jumps=" + f.unwindFastJumps);
    int iters = 50;
    List<Fiber> built = new ArrayList<>(iters);
    for (int k = 0; k < iters; k++) {
      RecordingHandler hh = new RecordingHandler();
      Fiber ff = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      ff.pushInfo(Stop.frame(0, 0));
      CatchFrame.push(ff, hh.self(), Abi.UNMASKED);
      pushCases(ff, 900);
      Raiser rr = new Raiser();
      ff.next = rr.entry();
      built.add(ff);
    }
    long start = System.nanoTime();
    for (int k = 0; k < iters; k++) {
      if (Dispatcher.run(built.get(k)) != Abi.DONE) {
        check("unwind-sparse: timed", false, "st");
        return;
      }
    }
    long eagerNs = (System.nanoTime() - start) / iters;
    List<Fiber> refBuilt = new ArrayList<>(REF_ITERS);
    for (int k = 0; k < REF_ITERS; k++) {
      RecordingHandler hh = new RecordingHandler();
      Fiber ff = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      ff.pushInfo(Stop.frame(0, 0));
      CatchFrame.push(ff, hh.self(), Abi.UNMASKED);
      pushCases(ff, 900);
      Raiser rr = new Raiser();
      ff.next = rr.entry();
      refBuilt.add(ff);
    }
    for (Fiber rf : refBuilt) {
      if (Dispatcher.run(rf) != Abi.DONE) {
        check("unwind-sparse: ref warmup", false, "st");
        return;
      }
    }
    for (int k = 0; k < REF_ITERS; k++) {
      RecordingHandler hh = new RecordingHandler();
      Fiber ff = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      ff.pushInfo(Stop.frame(0, 0));
      CatchFrame.push(ff, hh.self(), Abi.UNMASKED);
      pushCases(ff, 900);
      Raiser rr = new Raiser();
      ff.next = rr.entry();
      refBuilt.set(k, ff);
    }
    long refStart = System.nanoTime();
    for (Fiber rf : refBuilt) {
      if (Dispatcher.run(rf) != Abi.DONE) {
        check("unwind-sparse: ref run", false, "st");
        return;
      }
    }
    long slowNs = (System.nanoTime() - refStart) / refBuilt.size();
    System.out.println("w17-unwind-sparse-eager-ns-per-op " + eagerNs);
    System.out.println("w17-unwind-sparse-slow-ns-per-op " + slowNs);
  }

  private static void checkingBailUnwind() {
    RecordingHandler h = new RecordingHandler();
    Fiber f = buildCheckingStack(h, new NeverRuns());
    Raiser r = new Raiser();
    f.next = r.entry();
    int st = Dispatcher.run(f);
    check("unwind-checking: done", st == Abi.DONE, "st=" + st + " fault=" + f.faultMessage());
    check("unwind-checking: handler caught", h.got == r.payload, "got=" + h.got);
    check(
        "unwind-checking: handler mask",
        h.maskSeen == Abi.MASKED_UNINTERRUPTIBLE,
        "mask=" + h.maskSeen);
    check("unwind-checking: slow path", f.unwindFastJumps == 0, "jumps=" + f.unwindFastJumps);
  }

  // ---------------------------------------------------------- MVar paths

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  private static void mvarUncontended() {
    Fiber f = bareFiber();
    MVar m = new MVar();
    int n = 200_000;
    for (int w = 0; w < 3; w++) {
      for (int i = 0; i < 1000; i++) {
        f.r[1] = Integer.valueOf(i);
        m.put(f);
        if (m.take(f) != Abi.CONTINUE || !Integer.valueOf(i).equals(f.r[0])) {
          check("mvar: warm pair " + i, false, "r0=" + f.r[0]);
          return;
        }
      }
    }
    long start = System.nanoTime();
    for (int i = 0; i < n; i++) {
      f.r[1] = Integer.valueOf(i);
      if (m.put(f) != Abi.CONTINUE) {
        check("mvar: put " + i, false, "status");
        return;
      }
      if (m.take(f) != Abi.CONTINUE || !Integer.valueOf(i).equals(f.r[0])) {
        check("mvar: take " + i, false, "r0=" + f.r[0]);
        return;
      }
    }
    long ns = (System.nanoTime() - start) / (2L * n);
    check("mvar: 200k put/take pairs exact", true);
    System.out.println("w17-mvar-uncontended-ns-per-op " + ns);
    // Null payload round-trips through the NULL_VALUE encoding.
    f.r[1] = null;
    check("mvar: null put", m.put(f) == Abi.CONTINUE);
    check("mvar: null take", m.take(f) == Abi.CONTINUE && f.r[0] == null);
    // Read/try family on a full cell.
    f.r[1] = "R";
    m.put(f);
    check("mvar: read", m.read(f) == Abi.CONTINUE && "R".equals(f.r[0]));
    check("mvar: tryRead", m.tryRead(f) == Abi.CONTINUE && "R".equals(f.r[0]) && f.w[0] == 1);
    check("mvar: tryPut-full", m.tryPut(f) == Abi.CONTINUE && f.w[0] == 0);
    check("mvar: tryTake", m.tryTake(f) == Abi.CONTINUE && "R".equals(f.r[0]) && f.w[0] == 1);
    check("mvar: tryTake-empty", m.tryTake(f) == Abi.CONTINUE && f.w[0] == 0);
    check("mvar: tryRead-empty", m.tryRead(f) == Abi.CONTINUE && f.w[0] == 0);
    check("mvar: empty at end", m.isEmpty() && m.waiters() == 0);
  }

  private static void mvarHammer() throws Exception {
    // Role split: putters fill, takers drain (a single MVar holds one value,
    // so same-thread put-then-take phases would wedge once full). 100k puts
    // + 100k takes across 8 threads: every value delivered exactly once.
    int putters = 4;
    int takers = 4;
    int perThread = 25_000;
    MVar m = new MVar();
    AtomicInteger ticket = new AtomicInteger();
    ConcurrentHashMap<Integer, Boolean> taken = new ConcurrentHashMap<>();
    AtomicInteger takeCount = new AtomicInteger();
    AtomicInteger putCount = new AtomicInteger();
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(putters + takers);
    AtomicInteger failuresSeen = new AtomicInteger();
    for (int t = 0; t < putters; t++) {
      Thread th =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  go.await(30, TimeUnit.SECONDS);
                  for (int i = 0; i < perThread; i++) {
                    int v = ticket.getAndIncrement();
                    // Re-stage every spin: a failed tryPut clears the handoff.
                    do {
                      f.r[1] = Integer.valueOf(v);
                      m.tryPut(f);
                    } while (f.w[0] != 1);
                    putCount.incrementAndGet();
                  }
                } catch (Throwable th2) {
                  failuresSeen.incrementAndGet();
                } finally {
                  done.countDown();
                }
              });
      th.setDaemon(true);
      th.start();
    }
    for (int t = 0; t < takers; t++) {
      Thread th =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  go.await(30, TimeUnit.SECONDS);
                  for (int i = 0; i < perThread; i++) {
                    while (m.tryTake(f) != Abi.CONTINUE || f.w[0] != 1) {
                      Thread.yield();
                    }
                    Integer v = (Integer) f.r[0];
                    if (taken.putIfAbsent(v, Boolean.TRUE) != null) {
                      failuresSeen.incrementAndGet();
                    }
                    takeCount.incrementAndGet();
                  }
                } catch (Throwable th2) {
                  failuresSeen.incrementAndGet();
                } finally {
                  done.countDown();
                }
              });
      th.setDaemon(true);
      th.start();
    }
    go.countDown();
    boolean finished = done.await(300, TimeUnit.SECONDS);
    int total = putters * perThread;
    check("mvar: hammer finished", finished);
    check("mvar: no duplicates/errors", failuresSeen.get() == 0, "bad=" + failuresSeen.get());
    check("mvar: puts conserved", putCount.get() == total, "put=" + putCount.get());
    check("mvar: takes conserved", takeCount.get() == total, "took=" + takeCount.get());
    check("mvar: values conserved", taken.size() == total, "distinct=" + taken.size());
    check("mvar: empty at end", m.isEmpty() && m.waiters() == 0);
  }

  private static void mvarContendedHandoff() {
    Scheduler s = new Scheduler(1);
    List<String> trace = new ArrayList<>();
    MVar m = new MVar(trace);
    Fiber taker = s.newFiber(0);
    taker.next = ContinueResume.frame();
    check("mvar: take parks", m.take(taker) == Abi.BLOCK, "st");
    check("mvar: still empty", m.isEmpty(), "parked take must read empty");
    Fiber putter = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(putter);
    }
    putter.r[1] = "H";
    putter.next = ContinueResume.frame();
    check("mvar: put hands off", m.put(putter) == Abi.CONTINUE);
    check("mvar: empty after taker", m.isEmpty(), "still full");
    check(
        "mvar: wake trace",
        trace.contains("mvar-put") && trace.contains("mvar-wake"),
        trace.toString());
    s.caps.get(0).drainInbox();
    check("mvar: taker ready", taker.state == FiberState.READY, "state=" + taker.state);
    check("mvar: taker saw H", "H".equals(taker.r[0]), "r0=" + taker.r[0]);
    check("mvar: queues drained", m.waiters() == 0, "waiters=" + m.waiters());
    // The episode uninstalled: uncontended ops work and the word is flat.
    Fiber f = bareFiber();
    f.r[1] = "Z";
    check("mvar: reuse after drain", m.put(f) == Abi.CONTINUE && m.take(f) == Abi.CONTINUE);
  }

  // ------------------------------------------------- B1 read-race hammer

  /**
   * B1: blocking {@code readMVar} against lock-free {@code putMVar} /
   * {@code takeMVar} churn. Spinning {@code tryPut}/{@code tryTake} never
   * queue, so the cell stays a flat word and every success is the lock-free
   * CAS the lost-wakeup window needs; blocking readers park only transiently.
   * Pre-fix, a reader that loses the post-{@code EMPTY} race parks on a FULL
   * {@code Contended} cell and is rescued only by the next put; the sampler
   * below observes exactly that ({@code FULL} + queued reader) state, which
   * is unreachable post-fix. Every wait is bounded: a completion that never
   * arrives fails fast instead of hanging the suite.
   */
  private static void mvarReadRace() throws Exception {
    MVar m = new MVar();
    AtomicBoolean stop = new AtomicBoolean();
    AtomicInteger ticket = new AtomicInteger();
    AtomicInteger putOk = new AtomicInteger();
    AtomicInteger takeOk = new AtomicInteger();
    AtomicInteger readOk = new AtomicInteger();
    AtomicInteger parkedFull = new AtomicInteger();
    AtomicInteger failuresSeen = new AtomicInteger();
    int putters = 2;
    int takers = 2;
    int readers = 4;
    int readsEach = 200_000;
    // Putter budgets are unreachable before the readers finish (10x margin):
    // puts must keep flowing so every legitimate park is rescued promptly.
    int putsEach = 10_000_000;
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch readersDone = new CountDownLatch(readers);
    CountDownLatch done = new CountDownLatch(putters + takers + readers + 1);
    for (int t = 0; t < putters; t++) {
      Thread th =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  f.next = ContinueResume.frame();
                  go.await(30, TimeUnit.SECONDS);
                  int n = 0;
                  while (!stop.get() && n < putsEach) {
                    f.r[1] = Integer.valueOf(ticket.getAndIncrement());
                    if (m.tryPut(f) == Abi.CONTINUE && f.w[0] == 1) {
                      n++;
                    }
                  }
                  putOk.addAndGet(n);
                } catch (Throwable th2) {
                  failuresSeen.incrementAndGet();
                } finally {
                  done.countDown();
                }
              });
      th.setDaemon(true);
      th.start();
    }
    for (int t = 0; t < takers; t++) {
      Thread th =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  f.next = ContinueResume.frame();
                  go.await(30, TimeUnit.SECONDS);
                  int n = 0;
                  while (!stop.get()) {
                    if (m.tryTake(f) == Abi.CONTINUE && f.w[0] == 1) {
                      if (!(f.r[0] instanceof Integer)) {
                        failuresSeen.incrementAndGet();
                        return;
                      }
                      n++;
                    } else {
                      Thread.yield();
                    }
                  }
                  takeOk.addAndGet(n);
                } catch (Throwable th2) {
                  failuresSeen.incrementAndGet();
                } finally {
                  done.countDown();
                }
              });
      th.setDaemon(true);
      th.start();
    }
    for (int t = 0; t < readers; t++) {
      Thread th =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  f.next = ContinueResume.frame();
                  go.await(30, TimeUnit.SECONDS);
                  int n = 0;
                  while (n < readsEach) {
                    f.state = FiberState.RUNNING;
                    int st = m.read(f);
                    if (st == Abi.CONTINUE) {
                      if (!(f.r[0] instanceof Integer)) {
                        failuresSeen.incrementAndGet();
                        return;
                      }
                      n++;
                    } else if (st == Abi.BLOCK) {
                      // Bounded wake wait (fail-fast on a lost wakeup): the
                      // waker publishes under RtsLock + monitor, so polling
                      // state under the monitor is a correct cross-thread
                      // signal with no skew.
                      long deadline = System.nanoTime() + 10_000_000_000L;
                      Object v = null;
                      boolean woken = false;
                      while (!woken) {
                        synchronized (m) {
                          if (f.state != FiberState.BLOCKED) {
                            v = f.readHandoffRef(0);
                            woken = true;
                          }
                        }
                        if (!woken) {
                          if (System.nanoTime() >= deadline) {
                            failuresSeen.incrementAndGet();
                            return;
                          }
                          Thread.yield();
                        }
                      }
                      if (!(v instanceof Integer)) {
                        failuresSeen.incrementAndGet();
                        return;
                      }
                      n++;
                    } else {
                      failuresSeen.incrementAndGet();
                      return;
                    }
                  }
                  readOk.addAndGet(n);
                } catch (Throwable th2) {
                  failuresSeen.incrementAndGet();
                } finally {
                  readersDone.countDown();
                  done.countDown();
                }
              });
      th.setDaemon(true);
      th.start();
    }
    Thread sampler =
        new Thread(
            () -> {
              try {
                go.await(30, TimeUnit.SECONDS);
                int spins = 0;
                while (!stop.get()) {
                  if (m.readParkedWhileFullForTest()) {
                    parkedFull.incrementAndGet();
                  }
                  if ((spins++ & 63) == 0) {
                    Thread.yield();
                  }
                }
              } catch (Throwable th2) {
                failuresSeen.incrementAndGet();
              } finally {
                done.countDown();
              }
            });
    sampler.setDaemon(true);
    sampler.start();
    go.countDown();
    // Readers carry exact budgets, so a clean run joins promptly; a lost
    // wakeup (or any hang) trips a join timeout instead of hanging forever.
    // Spinners run until the readers are done: puts must keep flowing so
    // every legitimate park is rescued promptly.
    boolean readersFinished = readersDone.await(120, TimeUnit.SECONDS);
    stop.set(true);
    boolean finished = done.await(60, TimeUnit.SECONDS);
    check("mvar: read-race finished", readersFinished && finished);
    check("mvar: read-race no errors", failuresSeen.get() == 0, "bad=" + failuresSeen.get());
    check("mvar: read-race no parked-while-full", parkedFull.get() == 0,
        "hits=" + parkedFull.get());
    check("mvar: read-race reads completed", readOk.get() == readers * readsEach,
        "read=" + readOk.get());
    check("mvar: read-race churned", putOk.get() > 0 && takeOk.get() > 0,
        "put=" + putOk.get() + " take=" + takeOk.get());
    // Drain the one resident value; the episode must uninstall exactly.
    Fiber f = bareFiber();
    int drained = 0;
    while (m.tryTake(f) == Abi.CONTINUE && f.w[0] == 1) {
      drained++;
    }
    check("mvar: read-race drained", drained <= 1, "drained=" + drained);
    check("mvar: read-race empty at end", m.isEmpty() && m.waiters() == 0,
        "waiters=" + m.waiters());
  }

  // ---------------------------------------------------------- STM paths

  private static void stmBank() throws Exception {
    // 1-TVar counter conservation across 4 carriers x 25k increments.
    TVar counter = Stm.newTVar(0L);
    int carriers = 4;
    int perCarrier = 25_000;
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(carriers);
    AtomicInteger bad = new AtomicInteger();
    for (int c = 0; c < carriers; c++) {
      Thread th =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  go.await(30, TimeUnit.SECONDS);
                  for (int i = 0; i < perCarrier; i++) {
                    // A contended commit can abort; production re-runs, so loop.
                    StmTxn.Outcome o;
                    do {
                      o =
                          Stm.atomically(
                              f,
                              StmTxn.NO_TRACE,
                              txn -> {
                                long v = (Long) txn.read(counter);
                                txn.write(counter, v + 1);
                              });
                    } while (o != StmTxn.Outcome.COMMITTED);
                  }
                } catch (Throwable th2) {
                  bad.incrementAndGet();
                } finally {
                  done.countDown();
                }
              });
      th.setDaemon(true);
      th.start();
    }
    go.countDown();
    check("stm: bank finished", done.await(300, TimeUnit.SECONDS));
    check("stm: no errors", bad.get() == 0, "bad=" + bad.get());
    check("stm: 1-tvar conserved", Long.valueOf(carriers * perCarrier).equals(counter.readRaw()),
        "counter=" + counter.readRaw());
    // 2-TVar transfer conservation (sum constant, endpoints exact).
    TVar a = Stm.newTVar(1_000_000L);
    TVar b = Stm.newTVar(0L);
    CountDownLatch go2 = new CountDownLatch(1);
    CountDownLatch done2 = new CountDownLatch(carriers);
    for (int c = 0; c < carriers; c++) {
      Thread th =
          new Thread(
              () -> {
                try {
                  Fiber f = bareFiber();
                  go2.await(30, TimeUnit.SECONDS);
                  for (int i = 0; i < perCarrier; i++) {
                    StmTxn.Outcome o;
                    do {
                      o =
                          Stm.atomically(
                              f,
                              StmTxn.NO_TRACE,
                              txn -> {
                                long av = (Long) txn.read(a);
                                long bv = (Long) txn.read(b);
                                txn.write(a, av - 1);
                                txn.write(b, bv + 1);
                              });
                    } while (o != StmTxn.Outcome.COMMITTED);
                  }
                } catch (Throwable th2) {
                  bad.incrementAndGet();
                } finally {
                  done2.countDown();
                }
              });
      th.setDaemon(true);
      th.start();
    }
    go2.countDown();
    check("stm: transfer finished", done2.await(300, TimeUnit.SECONDS));
    check("stm: no transfer errors", bad.get() == 0, "bad=" + bad.get());
    long av = (Long) a.readRaw();
    long bv = (Long) b.readRaw();
    check("stm: 2-tvar conserved", av + bv == 1_000_000L, "a=" + av + " b=" + bv);
    check("stm: endpoints exact", av == 900_000L && bv == 100_000L, "a=" + av + " b=" + bv);
    // Warm 1-TVar increment ns/op report.
    Fiber f = bareFiber();
    TVar t = Stm.newTVar(0L);
    for (int i = 0; i < 20_000; i++) {
      Stm.atomically(
          f, StmTxn.NO_TRACE, txn -> txn.write(t, (Long) txn.read(t) + 1));
    }
    int iters = 50_000;
    long start = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      Stm.atomically(
          f, StmTxn.NO_TRACE, txn -> txn.write(t, (Long) txn.read(t) + 1));
    }
    long ns = (System.nanoTime() - start) / iters;
    check("stm: timed increments conserved",
        Long.valueOf(20_000L + iters).equals(t.readRaw()), "t=" + t.readRaw());
    System.out.println("w17-stm-1tvar-ns-per-txn " + ns);
  }

  private static void stmSpillRetryOrElsePool() {
    // Spill: 5 distinct TVars (>2 reads, >1 writes) commit exactly.
    List<String> trace = new ArrayList<>();
    Fiber f = bareFiber();
    TVar[] vs = new TVar[5];
    for (int i = 0; i < 5; i++) {
      vs[i] = Stm.newTVar((long) i, trace);
    }
    Stm.atomically(
        f,
        trace,
        txn -> {
          long sum = 0;
          for (int i = 0; i < 5; i++) {
            sum += (Long) txn.read(vs[i]);
          }
          for (int i = 0; i < 5; i++) {
            txn.write(vs[i], sum + i);
          }
        });
    boolean spillOk = true;
    for (int i = 0; i < 5; i++) {
      if (!Long.valueOf(10L + i).equals(vs[i].readRaw())) {
        spillOk = false;
      }
    }
    check("stm: 5-tvar spill commits", spillOk);
    // orElse: left retries, right commits.
    List<String> trace2 = new ArrayList<>();
    TVar tv = Stm.newTVar(0L, trace2);
    Fiber f2 = bareFiber();
    StmTxn.Outcome out =
        Stm.orElse(
            f2,
            trace2,
            txn -> {
              txn.read(tv);
              Stm.retry();
            },
            txn -> txn.write(tv, 42L));
    check("stm: orElse committed", out == StmTxn.Outcome.COMMITTED, "out=" + out);
    check("stm: orElse value", Long.valueOf(42L).equals(tv.readRaw()), "tv=" + tv.readRaw());
    // retry arms the resume body (no scheduler needed for the helper path).
    List<String> trace3 = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    Fiber fr = s.newFiber(0);
    TVar rv = Stm.newTVar(0L, trace3);
    Stm.atomically(
        fr,
        trace3,
        txn -> {
          long v = (Long) txn.read(rv);
          if (v == 0) {
            Stm.retry();
          }
          txn.write(rv, v + 1);
        });
    check("stm: retry armed", fr.stmResumeBody != null && trace3.contains("stm-resume-armed"),
        trace3.toString());
    // Pool: acquire -> commit -> acquire returns the same reset object.
    List<String> traceA = new ArrayList<>();
    List<String> traceB = new ArrayList<>();
    Fiber fp = bareFiber();
    TVar pv = Stm.newTVar(10L, traceA);
    StmTxn t1 = StmTxn.acquire(fp, traceA);
    t1.write(pv, 11L);
    check("stm: pool txn commits", t1.finish(fp, false) == StmTxn.Outcome.COMMITTED);
    StmTxn t2 = StmTxn.acquire(fp, traceB);
    check("stm: pool reuses", t1 == t2, "reused=" + (t1 == t2));
    check("stm: pool sees commit", Long.valueOf(11L).equals(t2.read(pv)), "v=" + t2.read(pv));
    t2.write(pv, 12L);
    check("stm: pool retrace commits", t2.finish(fp, false) == StmTxn.Outcome.COMMITTED);
    // The commit note went to the reinstalled trace; TVar-side apply notes
    // still route to the TVar's own trace (pre-existing routing), so the
    // first trace keeps exactly its own commit.
    check("stm: pool trace switched", traceB.contains("stm-commit"), "b=" + traceB);
    check("stm: pool trace clean", java.util.Collections.frequency(traceA, "stm-commit") == 1,
        "a=" + traceA);
    check("stm: pool value", Long.valueOf(12L).equals(pv.readRaw()), "pv=" + pv.readRaw());
  }

  public static void main(String[] args) throws Exception {
    auditSpecials();
    deepCatchUnwind();
    sparseCatchUnwind();
    checkingBailUnwind();
    mvarUncontended();
    mvarHammer();
    mvarContendedHandoff();
    mvarReadRace();
    stmBank();
    stmSpillRetryOrElsePool();
    System.out.println("wave17-catch-mvar-stm: " + checks + " checks, " + failures + " failures");
    if (failures != 0) {
      System.exit(1);
    }
  }
}
