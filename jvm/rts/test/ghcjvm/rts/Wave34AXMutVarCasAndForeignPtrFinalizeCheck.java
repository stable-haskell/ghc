// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.DataInputStream;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 34AX {@code MutVar} strict-modify / {@code casMutVar#} and {@code ForeignPtr}
 * Haskell-finalizer fast-path regression.
 *
 * <p>Functional assertions only (no timing): exact lazy ({@code atomicModifyIORef} must not
 * force the application when it is unused) versus strict ({@code atomicModifyIORef'} forces
 * both pair fields) semantics, multi-thread contention conservation, {@code casMutVar#}
 * hit/miss token and value identity, exact Haskell-finalizer LIFO order, multi-finalizer
 * accumulation, drain-once idempotence, mixing-refusal fallback parity, the {@code
 * RTS_ALLOWLIST} entry, and C2 inline budgets keeping the new fast entries tiny.
 */
public final class Wave34AXMutVarCasAndForeignPtrFinalizeCheck {
  private Wave34AXMutVarCasAndForeignPtrFinalizeCheck() {}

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

  // ---------------------------------------------------------- constructor doubles

  private static final Info STREF_INFO =
      Info.constructor("<test-STRef>", 1, new byte[] {Abi.REP_REF});
  private static final Info PAIR_INFO =
      Info.constructor("<test-(,)>", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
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
  private static final Info IHASH_INFO = Info.constructor("<test-I#>", 10, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<test-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<test-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  private static Con.W1 boxed(long v) {
    return new Con.W1(IHASH_INFO, v);
  }

  // ---------------------------------------------------------- fiber driving

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  // ---------------------------------------------------------- strict/lazy markers

  /** Records entry, then stages a fixed boxed value. Function bodies and pair fields. */
  private static final class Mark extends Code {
    int entered;
    final Object value;
    // One reference formal, no void: marker thunks are complete applications, so the plain
    // thunk entry evaluates them fully (void-taking actions would stop one step early).
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-mark>", 0, 1, 1, 0, 0);

    Mark(Object value) {
      this.value = value;
    }

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    Thunk thunk() {
      return Thunk.ofRef2(MutVar.AtomicApply.APP_INFO, pap(), UNIT);
    }

    @Override
    public int run(int label, Fiber f) {
      entered++;
      f.takeR(0); // the dummy argument the marker application carries
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  /** Strict application function: {@code old -> (newThunk, resThunk)}, recording entry. */
  private static final class StrictFn extends Code {
    int entered;
    final Thunk newThunk;
    final Thunk resThunk;
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-strict-fn>", 0, 1, 1, 0, 0);

    StrictFn(Thunk newThunk, Thunk resThunk) {
      this.newThunk = newThunk;
      this.resThunk = resThunk;
    }

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    @Override
    public int run(int label, Fiber f) {
      entered++;
      f.takeR(0);
      f.r[0] = new Con.R2(PAIR_INFO, newThunk, resThunk);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  private static void strictForcesBothFields() {
    Con.W1 newBoxed = boxed(41);
    Con.W1 resBoxed = boxed(42);
    Mark newMark = new Mark(newBoxed);
    Mark resMark = new Mark(resBoxed);
    StrictFn fn = new StrictFn(newMark.thunk(), resMark.thunk());
    MutVar mv = new MutVar(boxed(0));
    Con ref = new Con.R1(STREF_INFO, mv);
    Fiber f = fresh();
    int enter = MutVar.modifyStrictEnter(f, ref, fn.pap(), STREF_INFO, PAIR_INFO);
    check("strict enter status", enter == Abi.ENTER, "status=" + enter);
    int st = runToDoneAfterEnter(f);
    check("strict run done", st == Abi.DONE, "status=" + st);
    check("strict fn entered once", fn.entered == 1, "entered=" + fn.entered);
    check("strict new forced once", newMark.entered == 1, "entered=" + newMark.entered);
    check("strict res forced once", resMark.entered == 1, "entered=" + resMark.entered);
    check("strict stages res value", f.r[0] == resBoxed, "r0=" + f.r[0]);
    check("strict cell holds forced new", mv.read() == newBoxed, "cell=" + mv.read());
  }

  private static void strictLostRaceSkipsWriteback() {
    Con.W1 newBoxed = boxed(7);
    Con.W1 resBoxed = boxed(8);
    Mark newMark = new Mark(newBoxed);
    Mark resMark = new Mark(resBoxed);
    StrictFn fn = new StrictFn(newMark.thunk(), resMark.thunk());
    MutVar mv = new MutVar(boxed(0));
    Con ref = new Con.R1(STREF_INFO, mv);
    Fiber f = fresh();
    int st = MutVar.modifyStrictEnter(f, ref, fn.pap(), STREF_INFO, PAIR_INFO);
    check("strict race install enters", st == Abi.ENTER, "status=" + st);
    Object z = f.r[0];
    // A concurrent winner claims the cell between install and writeback.
    Con.W1 winner = boxed(99);
    check("strict race winner installs", mv.cas(z, winner), "cas lost");
    int done = runToDoneAfterEnter(f);
    check("strict race run done", done == Abi.DONE, "status=" + done);
    check("strict race skips writeback", mv.read() == winner, "cell=" + mv.read());
    check("strict race still forces both", newMark.entered == 1 && resMark.entered == 1,
        "new=" + newMark.entered + " res=" + resMark.entered);
    check("strict race stages res", f.r[0] == resBoxed, "r0=" + f.r[0]);
  }

  /**
   * Drives an already-entered fiber (the op answered {@link Abi#ENTER} with registers staged)
   * to completion through the real dispatcher.
   */
  private static int runToDoneAfterEnter(Fiber f) {
    Object t = f.r[0];
    if (!(t instanceof Thunk th)) {
      throw new AssertionError("expected installed thunk, got " + t);
    }
    int first = th.enter(f);
    if (first != Abi.RETURN && first != Abi.ENTER && first != Abi.CONTINUE) {
      return first;
    }
    return Dispatcher.run(f);
  }

  private static void strictRefusesShapes() {
    Fiber f = fresh();
    MutVar mv = new MutVar(boxed(0));
    StrictFn fn = new StrictFn(new Mark(boxed(1)).thunk(), new Mark(boxed(2)).thunk());
    Object before0 = f.r[0];
    check("strict refuses null ref",
        MutVar.modifyStrictEnter(f, null, fn.pap(), STREF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK,
        "answered");
    check("strict refuses non-con",
        MutVar.modifyStrictEnter(f, boxed(3), fn.pap(), STREF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK,
        "answered");
    check("strict refuses wrong info",
        MutVar.modifyStrictEnter(f, new Con.R1(PLAIN_INFO, mv), fn.pap(), STREF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK,
        "answered");
    check("strict refuses non-mutvar cell",
        MutVar.modifyStrictEnter(
                f, new Con.R1(STREF_INFO, boxed(4)), fn.pap(), STREF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK,
        "answered");
    check("strict refusal preserves r0", f.r[0] == before0, "r0=" + f.r[0]);
  }

  private static void lazyDoesNotForce() {
    MutVar mv = new MutVar(boxed(0));
    Mark fnMark = new Mark(new Con.R2(PAIR_INFO, boxed(1), boxed(2)));
    Object[] out = MutVar.modify2(mv, fnMark.pap());
    check("lazy returns old", out[0] instanceof Con.W1 w && w.w0 == 0L, "old=" + out[0]);
    check("lazy does not enter fn", fnMark.entered == 0, "entered=" + fnMark.entered);
    Object installed = mv.read();
    check("lazy installs selector thunk", installed instanceof Thunk, "cell=" + installed);
    // Entering the shared application afterwards evaluates exactly once.
    Fiber f = fresh();
    f.r[0] = out[1];
    int st = runToDoneAfterEnter(f);
    check("lazy shared app runs", st == Abi.DONE, "status=" + st);
    check("lazy shared app enters fn once", fnMark.entered == 1, "entered=" + fnMark.entered);
    check("lazy cell keeps selector", mv.read() == installed, "cell=" + mv.read());
  }

  // ---------------------------------------------------------- casMutVar# parity

  /**
   * Emitter-parity {@code casMutVar#} model (mirrors {@code MutVarFamily}: raw hit or
   * holder-transparent hit swaps with token 0 and the update as the final value; a miss
   * reports token 1 with the previous value).
   */
  private static Object[] casMutVar(MutVar mv, Object expect, Object update) {
    Object prev = mv.compareAndExchange(expect, update);
    if (prev == expect || Thunk.derefLinkHolder(prev) == Thunk.derefLinkHolder(expect)) {
      return new Object[] {0L, update};
    }
    return new Object[] {1L, prev};
  }

  private static void casHitIdentity() {
    MutVar mv = new MutVar(boxed(10));
    Con.W1 expect = boxed(10);
    mv.write(expect);
    Con.W1 update = boxed(20);
    // Identity hit: the exact expected reference swaps.
    Object[] out = casMutVar(mv, expect, update);
    check("cas hit token", (Long) out[0] == 0L, "token=" + out[0]);
    check("cas hit value identity", out[1] == update, "value=" + out[1]);
    check("cas hit commits", mv.read() == update, "cell=" + mv.read());
    check("casStatus hit", mv.casStatus(update, boxed(21)) == 0, "status miss");
    check("casStatus hit commits", ((Con.W1) mv.read()).w0 == 21L, "cell=" + mv.read());
    // Distinct boxes with an equal payload do NOT swap: compare-and-exchange matches by
    // reference (modulo link-holder transparency), never by value.
    MutVar mv2 = new MutVar(boxed(30));
    Con.W1 current = (Con.W1) mv2.read();
    Object[] out2 = casMutVar(mv2, boxed(30), boxed(31));
    check("cas equal-box miss token", (Long) out2[0] == 1L, "token=" + out2[0]);
    check("cas equal-box miss identity", out2[1] == current, "value=" + out2[1]);
    check("cas equal-box keeps cell", mv2.read() == current, "cell=" + mv2.read());
  }

  private static void casMissIdentity() {
    MutVar mv = new MutVar(boxed(10));
    Con.W1 current = (Con.W1) mv.read();
    Con.W1 update = boxed(99);
    Object[] out = casMutVar(mv, boxed(11), update);
    check("cas miss token", (Long) out[0] == 1L, "token=" + out[0]);
    check("cas miss value identity", out[1] == current, "value=" + out[1]);
    check("cas miss keeps cell", mv.read() == current, "cell=" + mv.read());
    check("casStatus miss", mv.casStatus(boxed(12), update) == 1, "status hit");
  }

  private static void contentionConserves() throws Exception {
    final int threads = 8;
    final int perThread = 10_000;
    final MutVar mv = new MutVar(boxed(0));
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(threads);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    for (int t = 0; t < threads; t++) {
      Thread worker =
          new Thread(
              () -> {
                ready.countDown();
                try {
                  if (!go.await(30, TimeUnit.SECONDS)) {
                    throw new AssertionError("start gate timed out");
                  }
                  for (int i = 0; i < perThread; i++) {
                    for (;;) {
                      Object cur = mv.read();
                      long next = ((Con.W1) cur).w0 + 1;
                      if (mv.cas(cur, boxed(next))) {
                        break;
                      }
                    }
                  }
                } catch (Throwable e) {
                  failure.compareAndSet(null, e);
                } finally {
                  done.countDown();
                }
              });
      worker.setDaemon(true);
      worker.start();
    }
    if (!ready.await(30, TimeUnit.SECONDS)) {
      throw new AssertionError("workers did not start");
    }
    go.countDown();
    if (!done.await(120, TimeUnit.SECONDS)) {
      throw new AssertionError("workers did not finish");
    }
    if (failure.get() != null) {
      throw new AssertionError("worker failed", failure.get());
    }
    Object end = mv.read();
    check(
        "contention conserves",
        end instanceof Con.W1 w && w.w0 == (long) threads * perThread,
        "cell=" + end);
  }

  // ---------------------------------------------------------- ForeignPtr add/drain

  /** Records entry order in the shared log, then stages unit. Finalizer actions. */
  private static final class LogAction extends Code {
    final List<Integer> log;
    final int id;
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
      log.add(id);
      f.r[0] = UNIT;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  private static int addConc(Fiber f, Object contents, Object fin) {
    return ForeignPtrOps.addConcFinalizer(
        f,
        contents,
        fin,
        FP_INFO,
        PLAIN_INFO,
        MALLOC_INFO,
        HASK_INFO,
        NOFIN_INFO,
        CFIN_INFO,
        CONS_INFO,
        NIL,
        UNIT,
        NOFIN);
  }

  private static List<Object> readFinList(Object cell) {
    List<Object> out = new ArrayList<>();
    if (!(cell instanceof Con.R1 r1) || r1.r0 == null) {
      return out;
    }
    Object list = r1.r0;
    while (list != NIL) {
      if (!(list instanceof Con.R2 c)) {
        return out;
      }
      out.add(c.r0);
      list = c.r1;
    }
    return out;
  }

  private static void addConcAccumulatesLifo() {
    Fiber f = fresh();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    Object fin1 = new Con.W1(IHASH_INFO, 1);
    Object fin2 = new Con.W1(IHASH_INFO, 2);
    Object fin3 = new Con.W1(IHASH_INFO, 3);
    check("addConc first", addConc(f, contents, fin1) == Abi.RETURN, "status");
    check("addConc second", addConc(f, contents, fin2) == Abi.RETURN, "status");
    check("addConc third", addConc(f, contents, fin3) == Abi.RETURN, "status");
    List<Object> fins = readFinList(mv.read());
    check(
        "addConc lifo order",
        fins.size() == 3 && fins.get(0) == fin3 && fins.get(1) == fin2 && fins.get(2) == fin1,
        "list=" + fins);
  }

  private static void addConcRefusals() {
    Fiber f = fresh();
    Object fin = new Con.W1(IHASH_INFO, 1);
    check("addConc refuses non-con",
        addConc(f, boxed(5), fin) == ForeignPtrOps.FALLBACK, "answered");
    check("addConc refuses wrong info",
        addConc(f, new Con.R1(FP_INFO, boxed(6)), fin) == ForeignPtrOps.FALLBACK, "answered");
    MutVar thunkCell = new MutVar(UNIT);
    // An unevaluated previous install (a lazy selector from the worker body): must decline.
    thunkCell.write(Thunk.ofRef2(MutVar.AtomicApply.APP_INFO, UNIT, UNIT));
    check("addConc refuses thunk contents",
        addConc(f, new Con.R1(PLAIN_INFO, thunkCell), fin) == ForeignPtrOps.FALLBACK, "answered");
    MutVar cfinCell = new MutVar(new Con.R1(CFIN_INFO, UNIT));
    check("addConc refuses CFinalizers",
        addConc(f, new Con.R1(PLAIN_INFO, cfinCell), fin) == ForeignPtrOps.FALLBACK, "answered");
    // Forced CAS loss under a real spinning writer: the single-attempt install must
    // decline so the worker body runs its own retry loop. Bounded: the loop exits as soon
    // as both outcomes have been observed (collisions are near-certain within a handful
    // of attempts against a continuous writer).
    MutVar raced = new MutVar(NOFIN);
    Con racedContents = new Con.R1(PLAIN_INFO, raced);
    AtomicBoolean stop = new AtomicBoolean();
    AtomicLong writerSpins = new AtomicLong();
    AtomicReference<Throwable> writerFailure = new AtomicReference<>();
    Thread writer =
        new Thread(
            () -> {
              try {
                while (!stop.get()) {
                  raced.write(NOFIN);
                  writerSpins.incrementAndGet();
                }
              } catch (Throwable e) {
                writerFailure.compareAndSet(null, e);
              }
            });
    writer.setDaemon(true);
    writer.start();
    // Start gate: the near-certain-collision argument above assumes a continuous
    // writer, so prove the writer is scheduled before racing. Without this gate a
    // descheduled writer lets the loop run the full 50k uncontended iterations,
    // and the registry backpressure below exhausts any fixed reset cap (status=4).
    long gateStart = System.nanoTime();
    while (writerSpins.get() == 0 && System.nanoTime() - gateStart < 30_000_000_000L) {
      Thread.onSpinWait();
    }
    check("addConc writer spinning before race", writerSpins.get() > 0, "writer never scheduled");
    int falls = 0;
    int oks = 0;
    int resets = 0;
    try {
      for (int i = 0; i < 50_000 && (falls == 0 || oks == 0); i++) {
        int st = addConc(fresh(), racedContents, fin);
        if (st == ForeignPtrOps.FALLBACK) {
          falls++;
        } else if (st == Abi.RETURN) {
          oks++;
        } else if (st == Abi.EXIT_FAULT) {
          // Weak-registry pass backpressure, orthogonal to the CAS path: the CAS
          // already committed, only the weak-pass bounce differs (Abi.YIELD and
          // Abi.EXIT_FAULT share the value 4; the emitted worker returns either
          // verbatim and the dispatcher drives the pending pass). Count the
          // committed install, drain the test registry, and keep racing with no
          // fixed cap: a full-length uncontended run would exhaust any cap.
          resets++;
          Weak.resetForTest();
        } else {
          check("addConc raced answers RETURN-or-FALLBACK-or-YIELD", false, "status=" + st);
        }
      }
    } finally {
      stop.set(true);
      try {
        writer.join(10_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      }
      // Leave a clean registry: the drain phases below claim their own weaks.
      Weak.resetForTest();
    }
    check("addConc writer ran", writerSpins.get() > 0, "spins=" + writerSpins.get());
    check("addConc writer clean", writerFailure.get() == null, "" + writerFailure.get());
    check("addConc declines lost race", falls > 0, "falls=" + falls);
    check("addConc succeeds uncontended", oks > 0, "oks=" + oks);
  }

  private static void mallocBranch() {
    Fiber f = fresh();
    MutVar mv = new MutVar(NOFIN);
    Object addr = new Con.W1(IHASH_INFO, 0x1234L);
    Con contents = new Con.R2(MALLOC_INFO, addr, mv);
    Object fin = new Con.W1(IHASH_INFO, 9);
    check("addConc malloc", addConc(f, contents, fin) == Abi.RETURN, "status");
    List<Object> fins = readFinList(mv.read());
    check("addConc malloc accumulates", fins.size() == 1 && fins.get(0) == fin, "list=" + fins);
  }

  private static Pap drainPap(ForeignPtrOps.DrainEnv env, MutVar mv) {
    return Pap.ofR2(
        ForeignPtrOps.DRAIN_PAP_DESC,
        ForeignPtrOps.DRAIN_FUN,
        env,
        mv,
        new byte[] {Abi.REP_REF, Abi.REP_REF},
        1);
  }

  private static ForeignPtrOps.DrainEnv testEnv() {
    return new ForeignPtrOps.DrainEnv(HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN);
  }

  private static int runDrain(Fiber f, ForeignPtrOps.DrainEnv env, MutVar mv) {
    Pap drain = drainPap(env, mv);
    int first = Apply.applyVoid(f, drain);
    if (first != Abi.RETURN && first != Abi.ENTER && first != Abi.CONTINUE) {
      return first;
    }
    return Dispatcher.run(f);
  }

  private static void drainSequencingLifo() {
    List<Integer> log = new ArrayList<>();
    Fiber f = fresh();
    ForeignPtrOps.DrainEnv env = testEnv();
    MutVar mv = new MutVar(NOFIN);
    Con contents = new Con.R1(PLAIN_INFO, mv);
    LogAction a1 = new LogAction(log, 1);
    LogAction a2 = new LogAction(log, 2);
    LogAction a3 = new LogAction(log, 3);
    addConc(f, contents, a1.pap());
    addConc(f, contents, a2.pap());
    addConc(f, contents, a3.pap());
    int st = runDrain(fresh(), env, mv);
    check("drain runs", st == Abi.DONE, "status=" + st);
    check("drain lifo", log.equals(List.of(3, 2, 1)), "log=" + log);
    Object cur = mv.read();
    check("drain swaps to NoFinalizers", cur == NOFIN, "cell=" + cur);
    // Drain-once idempotence: a second death runs nothing.
    int st2 = runDrain(fresh(), env, mv);
    check("drain idempotent", st2 == Abi.DONE && log.equals(List.of(3, 2, 1)), "log=" + log);
  }

  private static void drainEmptyNoop() {
    List<Integer> log = new ArrayList<>();
    Fiber f = fresh();
    int st = runDrain(f, testEnv(), new MutVar(NOFIN));
    check("drain empty runs", st == Abi.DONE, "status=" + st);
    check("drain empty stages unit", f.r[0] == UNIT, "r0=" + f.r[0]);
    check("drain empty logs nothing", log.isEmpty(), "log=" + log);
  }

  private static void drainClaimsCOnce() {
    List<Integer> log = new ArrayList<>();
    Fiber setup = fresh();
    LogAction act = new LogAction(log, 7);
    Object key = boxed(0xC0);
    int mk = Weak.mk(setup, key, UNIT, act.pap());
    check("drain weak claims setup", mk == Abi.RETURN, "status=" + mk);
    Object w = setup.r[0];
    MutVar mv = new MutVar(new Con.R1(CFIN_INFO, w));
    int st = runDrain(fresh(), testEnv(), mv);
    check("drain c-finalizer runs", st == Abi.DONE, "status=" + st);
    check("drain c-finalizer claims once", log.equals(List.of(7)), "log=" + log);
    int st2 = runDrain(fresh(), testEnv(), mv);
    check("drain c-finalizer idempotent", st2 == Abi.DONE && log.equals(List.of(7)), "log=" + log);
  }

  private static void loaderAllowlist() {
    check("loader allowlists ForeignPtrOps",
        Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/ForeignPtrOps"),
        "missing=" + Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/ForeignPtrOps"));
  }

  // ---------------------------------------------------------- bytecode budgets

  /**
   * The new fast entries stay under C2's 325B {@code FreqInlineSize} so their callers keep
   * them inlined; the multi-step resume chains stay small enough to inline into the cold
   * runtime callers without blowing the budget.
   */
  private static void checkBytecodeBudgets() {
    Map<String, Integer> mutVar;
    Map<String, Integer> ops;
    try {
      mutVar = codeLengths(Class.forName("ghcjvm.rts.MutVar"));
      ops = codeLengths(Class.forName("ghcjvm.rts.ForeignPtrOps"));
    } catch (Exception e) {
      check("budgets load", false, e.toString());
      return;
    }
    check("budget mutvar present",
        mutVar.containsKey("modifyStrictAttempt") && mutVar.containsKey("modifyStrictEnter"),
        "missing=" + mutVar.keySet());
    budget(mutVar, "modifyStrictAttempt", 325);
    budget(mutVar, "modifyStrictEnter", 325);
    check("budget ops present",
        ops.containsKey("addConcFinalizer"), "missing=" + ops.keySet());
    budget(ops, "addConcFinalizer", 325);
  }

  private static void budget(Map<String, Integer> lens, String method, int max) {
    Integer len = lens.get(method);
    check("budget " + method + " <" + max, len != null && len < max, method + "=" + len);
  }

  /**
   * Minimal classfile parser: maps each outermost method name to its {@code Code} {@code
   * code_length} (absence means native/abstract). No external tools. Mirrors the Wave29AZ
   * harness.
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
            utf8[i] = new String(b, java.nio.charset.StandardCharsets.UTF_8);
          }
          case 7, 8, 16, 19, 20 -> in.skipBytes(2);
          case 15 -> in.skipBytes(3);
          case 3, 4, 9, 10, 11, 12, 17, 18 -> in.skipBytes(4);
          case 5, 6 -> {
            in.skipBytes(8);
            i++;
          }
          default -> throw new AssertionError("bad cp tag " + tag);
        }
      }
      in.skipBytes(6);
      int ifaces = in.readUnsignedShort();
      in.skipBytes(ifaces * 2);
      int fields = in.readUnsignedShort();
      for (int fi = 0; fi < fields; fi++) {
        in.skipBytes(6);
        int attrs = in.readUnsignedShort();
        for (int a = 0; a < attrs; a++) {
          in.skipBytes(2);
          int len = in.readInt();
          in.skipBytes(len);
        }
      }
      int methods = in.readUnsignedShort();
      for (int mi = 0; mi < methods; mi++) {
        in.skipBytes(2);
        String name = utf8[in.readUnsignedShort()];
        in.skipBytes(2);
        int attrs = in.readUnsignedShort();
        Integer codeLen = null;
        for (int a = 0; a < attrs; a++) {
          String aname = utf8[in.readUnsignedShort()];
          int len = in.readInt();
          if ("Code".equals(aname)) {
            in.skipBytes(4);
            codeLen = in.readInt();
            in.skipBytes(len - 8);
          } else {
            in.skipBytes(len);
          }
        }
        // Inner-class methods share names with outer ones (run/step): keep the max so the
        // budget covers the largest same-named entry.
        if (codeLen != null) {
          out.merge(name, codeLen, Math::max);
        }
      }
    }
    return out;
  }

  // ---------------------------------------------------------- main

  public static void main(String[] args) throws Exception {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    System.setProperty("ghcjvm.fastRuntime", "true");
    try {
      RtsSwitchPoints.resetForTests();
      Weak.resetForTest();
      strictForcesBothFields();
      strictLostRaceSkipsWriteback();
      strictRefusesShapes();
      lazyDoesNotForce();
      casHitIdentity();
      casMissIdentity();
      contentionConserves();
      addConcAccumulatesLifo();
      addConcRefusals();
      mallocBranch();
      drainSequencingLifo();
      drainEmptyNoop();
      drainClaimsCOnce();
      loaderAllowlist();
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
    System.out.println("wave34ax-mutvar-cas-and-foreignptr-finalize-cases " + passed);
  }
}
