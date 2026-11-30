// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Slot-5 atomic-primops-cas sub-2x contract check (ADR 0022 D4 word lanes,
 * Goal 0024 narrow-Addr gate, INV-RTS-004).
 *
 * <p>Pins the general atomic primop surface the {@code atomic-primops-cas}
 * kernel hammers ({@code atomicReadWord} / {@code casWord} /
 * {@code fetchAddWord} over a single 8-byte cell) plus the sibling int32
 * cover lane (See Note [Single-guard int32 cover] in ByteArray) and the
 * {@code atomicModifyMutVar2#} lazy/strict pair shapes:
 *
 * <ul>
 *   <li>regression: the single-guard int32 cover answers bit-identically to
 *   the exact locked path (neighbor preservation, sign-extended witnesses,
 *   sub-word/pinned/frozen fallback) and the primop-called {@code Object}
 *   overloads answer bit-identically to the typed overloads;</li>
 *   <li>positive (+): fetchAdd conservation and CAS single-winner/ABA witness
 *   laws under threads, int32 neighbor preservation under contention, and
 *   the lazy/strict modify pair returns;</li>
 *   <li>negative (-): null, wrong-type, out-of-bounds, misaligned, and
 *   frozen inputs refuse identically on both overload shapes (fail-closed,
 *   never a silent third outcome).</li>
 * </ul>
 *
 * <p>No benchmark, symbol, or constant is special-cased: every leg uses
 * synthetic operand grids and small thread counts. Harness protocol:
 * {@code ok sub2x-<name>} per leg; any failure prints
 * {@code FAIL sub2x-<name>} and exits nonzero.
 */
public final class Slot5AtomicPrimopsCasSub2xCheck {
  private Slot5AtomicPrimopsCasSub2xCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok sub2x-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL sub2x-" + name + ": " + detail);
    }
  }

  private static String outcome(Call c) {
    try {
      return "ok:" + c.run();
    } catch (Throwable t) {
      return "ex:" + t.getClass().getName() + ":" + t.getMessage();
    }
  }

  private interface Call {
    long run();
  }

  private static ByteArray cell() {
    return ByteArrayOps.newByteArray(32);
  }

  private static ByteArray cellWith(long v) {
    ByteArray a = cell();
    a.atomicWriteWord(0, v);
    return a;
  }

  private static void sameOutcome(String name, Call a, Call b) {
    String ra = outcome(a);
    String rb = outcome(b);
    check(name, ra.equals(rb), "obj=" + ra + " typed=" + rb);
  }

  /** Start daemon workers, join with a loud timeout, rethrow first failure. */
  private static void runWorkers(String name, Runnable... bodies) {
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] workers = new Thread[bodies.length];
    for (int i = 0; i < bodies.length; i++) {
      final int at = i;
      workers[i] = new Thread(() -> {
        try {
          bodies[at].run();
        } catch (Throwable e) {
          failure.compareAndSet(null, e);
        }
      }, name + "-" + at);
      workers[i].setDaemon(true);
      workers[i].start();
    }
    for (Thread worker : workers) {
      try {
        worker.join(30_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        throw new AssertionError(name + ": join interrupted", e);
      }
      if (worker.isAlive()) {
        throw new AssertionError(name + ": worker stuck");
      }
    }
    if (failure.get() != null) {
      throw new AssertionError(name + ": worker failed", failure.get());
    }
  }

  // --- Regression: single-guard int32 cover vs exact locked path. ---

  private static void coverNeighbor() {
    long[] neighbors = {0L, 1L, -1L, 0x1122334455667788L, Long.MIN_VALUE, Long.MAX_VALUE};
    for (long high : neighbors) {
      for (long low : new long[] {0L, 1L, -1L, 0x80000000L, 0xFFFFFFFFL}) {
        ByteArray a = cell();
        a.atomicWriteWord(0, (high << 32) | (low & 0xFFFFFFFFL));
        long wit = ByteArrayOps.casInt32(a, 0, low, low ^ 0xA5A5A5A5L);
        check("cover-neighbor", wit == (int) low
            && a.atomicReadWord(0) == ((high << 32) | ((low ^ 0xA5A5A5A5L) & 0xFFFFFFFFL)),
            "high=" + Long.toHexString(high) + " low=" + Long.toHexString(low)
                + " wit=" + wit);
        ByteArray b = cell();
        b.atomicWriteWord(0, (high << 32) | (low & 0xFFFFFFFFL));
        long witHi = ByteArrayOps.casInt32(b, 1, high, high + 1);
        check("cover-neighbor", witHi == (int) high
            && b.atomicReadWord(0) == (((high + 1) << 32) | (low & 0xFFFFFFFFL)),
            "high=" + Long.toHexString(high) + " wit=" + witHi);
      }
    }
  }

  private static void coverSign() {
    ByteArray a = cell();
    // Low-32 inputs select the lane value; the witness returns sign-extended.
    check("cover-sign",
        ByteArrayOps.casInt32(a, 0, 0L, -1L) == 0L && a.readInt32(0) == -1,
        "fresh");
    check("cover-sign",
        ByteArrayOps.casInt32(a, 0, 0x1FFFFFFFFL, 0L) == -1L && a.readInt32(0) == 0,
        "witness");
    ByteArrayOps.casInt32(a, 1, 0L, 0xFF00000005L);
    check("cover-sign",
        a.readInt32(4) == 5 && a.atomicReadWord(0) == 0x0000000500000000L,
        "index");
  }

  private static void coverFallback() {
    // Sub-word array: the 8-byte cover overhangs, so the exact path decides.
    ByteArray tiny = ByteArrayOps.newByteArray(4);
    check("cover-fallback",
        ByteArrayOps.casInt32(tiny, 0, 0L, 7L) == 0L && tiny.readInt32(0) == 7,
        "tiny");
    // Pinned array: the exact gated path decides (same value contract).
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(32);
    check("cover-fallback",
        ByteArrayOps.casInt32(pinned, 0, 0L, 9L) == 0L && pinned.readInt32(0) == 9,
        "pinned");
    // Frozen array: refusal, identical on the exact path.
    ByteArray frozen = cell().freeze();
    sameOutcome("cover-fallback",
        () -> ByteArrayOps.casInt32((Object) frozen, 0, 0L, 1L),
        () -> frozen.casInt32(0, 0, 1));
    try {
      ByteArrayOps.casInt32(frozen, 0, 0L, 1L);
      check("cover-fallback", false, "frozen accepted");
    } catch (IllegalStateException e) {
      check("cover-fallback", true, "frozen refuses");
    }
  }

  private static void coverExactParity() {
    long[] words = {
      0L, 1L, -1L, 0x1122334455667788L, Long.MIN_VALUE, Long.MAX_VALUE,
      0x00000001FFFFFFFFL, 0xFFFFFFFF00000000L,
    };
    long[] expect = {0L, 1L, -1L, 0x80000000L, 0x7FFFFFFFL, 0xFFFFFFFFL, 0x12345678L};
    long[] desire = {0L, 1L, -1L, 5L, 0xFFFFFFFFL, 0x80000000L};
    for (long w : words) {
      for (long lane : new long[] {0L, 1L}) {
        for (long e : expect) {
          for (long d : desire) {
            final long ff = w;
            final long ll = lane;
            final long ee = e;
            final long dd = d;
            sameOutcome("cover-exact-parity",
                () -> {
                  ByteArray a = cell();
                  a.atomicWriteWord(0, ff);
                  return ByteArrayOps.casInt32((Object) a, ll, ee, dd)
                      | (a.atomicReadWord(0) * 31);
                },
                () -> {
                  ByteArray b = cell();
                  b.atomicWriteWord(0, ff);
                  long wit = b.casInt32((int) (ll * 4), (int) ee, (int) dd);
                  return wit | (b.atomicReadWord(0) * 31);
                });
          }
        }
      }
    }
  }

  // --- Regression: Object vs typed equivalence (trio + int64 + fetch family). ---

  private static void positiveEquivalence() {
    long[] vals = {0L, 1L, -1L, 7L, 0x123456789ABCDEF0L, Long.MIN_VALUE, Long.MAX_VALUE};
    long[] idx = {0L, 1L, 2L, 3L};
    for (long v : vals) {
      for (long i : idx) {
        final long vv = v;
        final long ii = i;
        sameOutcome("equiv-read",
            () -> ByteArrayOps.atomicReadWord((Object) cellWith(vv), ii),
            () -> ByteArrayOps.atomicReadWord(cellWith(vv), ii));
        sameOutcome("equiv-cas",
            () -> ByteArrayOps.casWord((Object) cellWith(vv), ii, vv, vv + 1),
            () -> ByteArrayOps.casWord(cellWith(vv), ii, vv, vv + 1));
        sameOutcome("equiv-cas64",
            () -> ByteArrayOps.casInt64((Object) cellWith(vv), ii, vv, vv + 1),
            () -> ByteArrayOps.casInt64(cellWith(vv), ii, vv, vv + 1));
        sameOutcome("equiv-cas32",
            () -> ByteArrayOps.casInt32((Object) cellWith(vv), ii, vv, vv + 1),
            () -> ByteArrayOps.casInt32(cellWith(vv), ii, vv, vv + 1));
        sameOutcome("equiv-fetchadd",
            () -> ByteArrayOps.fetchAddWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchAddWord(cellWith(vv), ii, vv));
        sameOutcome("equiv-fetchsub",
            () -> ByteArrayOps.fetchSubWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchSubWord(cellWith(vv), ii, vv));
        sameOutcome("equiv-fetchand",
            () -> ByteArrayOps.fetchAndWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchAndWord(cellWith(vv), ii, vv));
        sameOutcome("equiv-fetchor",
            () -> ByteArrayOps.fetchOrWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchOrWord(cellWith(vv), ii, vv));
        sameOutcome("equiv-fetchxor",
            () -> ByteArrayOps.fetchXorWord((Object) cellWith(vv), ii, vv),
            () -> ByteArrayOps.fetchXorWord(cellWith(vv), ii, vv));
      }
    }
    for (long v : vals) {
      for (long i : idx) {
        ByteArray ao = cell();
        ByteArray to = cell();
        String ra = outcome(() -> {
          ByteArrayOps.atomicWriteWord((Object) ao, i, v);
          return ByteArrayOps.atomicReadWord(ao, i);
        });
        String rb = outcome(() -> {
          ByteArrayOps.atomicWriteWord(to, i, v);
          return ByteArrayOps.atomicReadWord(to, i);
        });
        check("equiv-write", ra.equals(rb), "obj=" + ra + " typed=" + rb);
      }
    }
  }

  // --- Positive: contention, winners, ABA. ---

  private static void trioConservation() {
    ByteArray c = ByteArrayOps.newByteArray(8);
    runWorkers("trio",
        () -> addLoop(c, 250),
        () -> addLoop(c, 250),
        () -> addLoop(c, 250),
        () -> addLoop(c, 250));
    check("trio-conservation", c.atomicReadWord(0) == 1000L,
        "final=" + c.atomicReadWord(0));
  }

  private static void addLoop(ByteArray c, int n) {
    for (int k = 0; k < n; k++) {
      c.fetchAddWord(0, 1L);
    }
  }

  private static void casSingleWinner() {
    int races = 0;
    for (int t = 0; t < 200; t++) {
      ByteArray c = ByteArrayOps.newByteArray(8);
      final long[] r1 = new long[1];
      final long[] r2 = new long[1];
      runWorkers("caswin",
          () -> r1[0] = c.casWord(0, 0L, 1L),
          () -> r2[0] = c.casWord(0, 0L, 2L));
      long fin = c.atomicReadWord(0);
      boolean exactlyOne = (r1[0] == 0L) != (r2[0] == 0L);
      boolean loserSeesWinner =
          (r1[0] == 0L && r2[0] == 1L && fin == 1L)
              || (r2[0] == 0L && r1[0] == 2L && fin == 2L);
      if (!exactlyOne || !loserSeesWinner || (fin != 1L && fin != 2L)) {
        check("cas-single-winner", false,
            "trial=" + t + " r1=" + r1[0] + " r2=" + r2[0] + " fin=" + fin);
        return;
      }
      races++;
    }
    check("cas-single-winner", races == 200, "races=" + races);
  }

  private static void casAba() {
    ByteArray c = ByteArrayOps.newByteArray(8);
    long a = 0x1111111111111111L;
    long b = 0x2222222222222222L;
    c.atomicWriteWord(0, a);
    check("cas-aba", c.casWord(0, a, b) == a && c.atomicReadWord(0) == b, "a->b");
    check("cas-aba", c.casWord(0, b, a) == b && c.atomicReadWord(0) == a, "b->a");
    // A stale witness never wins: the intermediate value is observable.
    check("cas-aba", c.casWord(0, b, 0L) == a && c.atomicReadWord(0) == a, "stale");
  }

  private static void coverContentionNeighbor() {
    ByteArray c = ByteArrayOps.newByteArray(8);
    c.atomicWriteWord(0, 0xAABBCCDD00000000L);
    runWorkers("covercon",
        () -> casInt32Loop(c, 250),
        () -> casInt32Loop(c, 250),
        () -> casInt32Loop(c, 250),
        () -> casInt32Loop(c, 250));
    long fin = c.atomicReadWord(0);
    check("cover-contention-neighbor", fin == 0xAABBCCDD000003E8L,
        "final=" + Long.toHexString(fin));
  }

  private static void casInt32Loop(ByteArray c, int n) {
    for (int k = 0; k < n; k++) {
      for (;;) {
        // Volatile-lane read plus single cover CAS; the witness decides.
        int cur = (int) ByteArrayOps.atomicReadWord(c, 0);
        if (ByteArrayOps.casInt32(c, 0, cur, cur + 1) == cur) {
          break;
        }
      }
    }
  }

  // --- Positive: atomicModifyMutVar2# lazy/strict pair shapes. ---

  private static final Info IHASH_INFO = Info.constructor("<test-I#>", 100, new byte[0]);
  private static final Info STREF_INFO =
      Info.constructor("<test-STRef>", 101, new byte[] {Abi.REP_REF});
  private static final Info PAIR_INFO =
      Info.constructor("<test-(,)>", 102, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<test-()>", 103, new byte[0]);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  private static Con.W1 boxed(long v) {
    return new Con.W1(IHASH_INFO, v);
  }

  /** Records entry, then stages a fixed boxed value. */
  private static final class Mark extends Code {
    int entered;
    final Object value;
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-mark>", 0, 1, 1, 0, 0);

    Mark(Object value) {
      this.value = value;
    }

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    @Override
    public int run(int label, Fiber f) {
      entered++;
      f.takeR(0);
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  private static void modify2Pair() {
    MutVar mv = new MutVar(boxed(0));
    Mark fnMark = new Mark(new Con.R2(PAIR_INFO, boxed(1), boxed(2)));
    Object[] out = MutVar.modify2(mv, fnMark.pap());
    check("modify2-pair", out != null && out.length == 2, "shape");
    check("modify2-pair",
        out[0] instanceof Con.W1 w && w.w0 == 0L, "old=" + out[0]);
    check("modify2-pair", fnMark.entered == 0, "entered=" + fnMark.entered);
    check("modify2-pair", mv.read() instanceof Thunk, "cell=" + mv.read());
    check("modify2-pair", out[1] instanceof Thunk, "z=" + out[1]);
  }

  private static void modifyStrictPair() {
    MutVar mv = new MutVar(boxed(0));
    Mark fnMark = new Mark(new Con.R2(PAIR_INFO, boxed(3), boxed(4)));
    Object[] out = MutVar.modifyStrictAttempt(mv, fnMark.pap());
    check("modifystrict-pair", out != null && out.length == 2, "shape");
    check("modifystrict-pair",
        out[0] instanceof Con.W1 w && w.w0 == 0L, "old=" + out[0]);
    check("modifystrict-pair", fnMark.entered == 0, "entered=" + fnMark.entered);
    check("modifystrict-pair", mv.read() == out[1], "installed");
    // Contended installs: every attempt either wins with {old, z} or loses
    // with null; every observed old is the initial value or a prior z.
    // Losses are timing-dependent, so workers run until at least one loss
    // and enough wins are both observed (bounded poll, never unbounded).
    MutVar shared = new MutVar(boxed(0));
    java.util.concurrent.atomic.LongAdder wins = new java.util.concurrent.atomic.LongAdder();
    java.util.concurrent.atomic.LongAdder losses =
        new java.util.concurrent.atomic.LongAdder();
    java.util.concurrent.atomic.AtomicBoolean stop =
        new java.util.concurrent.atomic.AtomicBoolean(false);
    runWorkers("strictrace",
        () -> strictLoop(shared, fnMark, stop, wins, losses),
        () -> strictLoop(shared, fnMark, stop, wins, losses),
        () -> {
          long deadline = System.nanoTime() + 30_000_000_000L;
          while (!stop.get() && System.nanoTime() < deadline) {
            if (wins.sum() >= 100 && losses.sum() >= 1) {
              stop.set(true);
            } else {
              Thread.yield();
            }
          }
          stop.set(true);
        });
    check("modifystrict-pair", wins.sum() >= 100, "wins=" + wins.sum());
    check("modifystrict-pair", losses.sum() >= 1, "losses=" + losses.sum());
    check("modifystrict-pair", shared.read() instanceof Thunk,
        "cell=" + shared.read());
  }

  private static void strictLoop(
      MutVar mv,
      Mark fn,
      java.util.concurrent.atomic.AtomicBoolean stop,
      java.util.concurrent.atomic.LongAdder wins,
      java.util.concurrent.atomic.LongAdder losses) {
    while (!stop.get()) {
      Object[] out = MutVar.modifyStrictAttempt(mv, fn.pap());
      if (out == null) {
        losses.increment();
        continue;
      }
      boolean oldOk = out.length == 2
          && (out[0] instanceof Con.W1 || out[0] instanceof Thunk)
          && out[1] instanceof Thunk;
      if (!oldOk) {
        throw new AssertionError("bad strict pair: old=" + out[0]);
      }
      wins.increment();
    }
  }

  private static void modifyStrictEnter() {
    MutVar mv = new MutVar(boxed(0));
    Mark newMark = new Mark(boxed(41));
    Mark resMark = new Mark(boxed(42));
    StrictFn fn = new StrictFn(newMark, resMark);
    Con ref = new Con.R1(STREF_INFO, mv);
    Fiber f = freshFiber();
    int enter = MutVar.modifyStrictEnter(f, ref, fn.pap(), STREF_INFO, PAIR_INFO);
    check("modifystrict-enter", enter == Abi.ENTER, "status=" + enter);
    check("modifystrict-enter", f.r[0] == mv.read(), "r0 installed");
    check("modifystrict-enter", fn.entered == 0, "entered=" + fn.entered);
    // Shape refusals leave registers untouched.
    Fiber g = freshFiber();
    Object before0 = g.r[0];
    check("modifystrict-enter",
        MutVar.modifyStrictEnter(g, null, fn.pap(), STREF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK,
        "null");
    check("modifystrict-enter", g.r[0] == before0, "r0");
  }

  /** Strict application function: {@code old -> (newThunk, resThunk)}. */
  private static final class StrictFn extends Code {
    int entered;
    final Thunk newThunk;
    final Thunk resThunk;
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<test-strict-fn>", 0, 1, 1, 0, 0);

    StrictFn(Mark newMark, Mark resMark) {
      this.newThunk =
          Thunk.ofRef2(MutVar.AtomicApply.APP_INFO, newMark.pap(), UNIT);
      this.resThunk =
          Thunk.ofRef2(MutVar.AtomicApply.APP_INFO, resMark.pap(), UNIT);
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

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  // --- Negative: fail-closed refusals on both overload shapes. ---

  private static void refuseNull() {
    String[] lanes = {
      outcome(() -> ByteArrayOps.atomicReadWord((Object) null, 0)),
      outcome(() -> ByteArrayOps.atomicReadWord((ByteArray) null, 0)),
      outcome(() -> ByteArrayOps.casWord((Object) null, 0, 0L, 1L)),
      outcome(() -> ByteArrayOps.casInt32((Object) null, 0, 0L, 1L)),
      outcome(() -> ByteArrayOps.casInt64((Object) null, 0, 0L, 1L)),
      outcome(() -> ByteArrayOps.fetchAddWord((Object) null, 0, 1L)),
    };
    for (String s : lanes) {
      check("refuse-null",
          s.equals("ex:java.lang.IllegalArgumentException:not a ByteArray: null"), s);
    }
  }

  private static void refuseWrongType() {
    Object notArray = "not-a-bytearray";
    String a = outcome(() -> ByteArrayOps.atomicReadWord(notArray, 0));
    String b = outcome(() -> ByteArrayOps.casWord(notArray, 0, 0L, 1L));
    String c = outcome(() -> ByteArrayOps.casInt32(notArray, 0, 0L, 1L));
    String d = outcome(() -> ByteArrayOps.fetchAddWord(notArray, 0, 1L));
    for (String s : new String[] {a, b, c, d}) {
      check("refuse-wrongtype",
          s.startsWith("ex:java.lang.IllegalArgumentException:not a ByteArray:"), s);
    }
  }

  /** Same refusal class on both shapes (messages may name elem vs byte). */
  private static void sameRefusal(String name, Call a, Call b) {
    String ra = outcome(a);
    String rb = outcome(b);
    String ca = ra.contains(":") ? ra.substring(0, ra.indexOf(':', 3)) : ra;
    String cb = rb.contains(":") ? rb.substring(0, rb.indexOf(':', 3)) : rb;
    check(name, ra.startsWith("ex:") && ca.equals(cb), "obj=" + ra + " typed=" + rb);
  }

  private static void refuseOob() {
    ByteArray a = ByteArrayOps.newByteArray(16);
    // Negative element index: both shapes refuse with the bounds class.
    sameRefusal("refuse-oob",
        () -> ByteArrayOps.atomicReadWord((Object) a, -1),
        () -> ByteArrayOps.atomicReadWord(a, -1));
    // Past-end and straddle element lanes.
    sameRefusal("refuse-oob",
        () -> ByteArrayOps.casWord((Object) a, 2, 0L, 1L),
        () -> ByteArrayOps.casWord(a, 2, 0L, 1L));
    // Huge index and index*width overflow: the size class on the Object lane.
    check("refuse-oob",
        outcome(() -> ByteArrayOps.atomicReadWord((Object) a, 1L << 29))
            .startsWith("ex:java.lang.ArithmeticException:"),
        "int-size");
    check("refuse-oob",
        outcome(() -> ByteArrayOps.atomicReadWord((Object) a, (1L << 62) + 1L))
            .startsWith("ex:java.lang.IndexOutOfBoundsException:"),
        "overflow");
    check("refuse-oob",
        outcome(() -> ByteArrayOps.casInt32((Object) a, 1L << 30, 0L, 0L))
            .startsWith("ex:java.lang.ArithmeticException:"),
        "int32-size");
    // Shrunk-away lane refuses on both shapes.
    a.shrink(8);
    sameRefusal("refuse-oob",
        () -> ByteArrayOps.atomicReadWord((Object) a, 1),
        () -> ByteArrayOps.atomicReadWord(a, 1));
    sameRefusal("refuse-oob",
        () -> ByteArrayOps.fetchAddWord((Object) a, 1, 1L),
        () -> ByteArrayOps.fetchAddWord(a, 1, 1L));
  }

  private static void refuseMisaligned() {
    // Element-indexed Object lanes always map to aligned bytes (elem scales
    // by the width), so misalignment is expressible only on the typed
    // byte-offset lanes, which refuse with the bounds class.
    ByteArray a = cell();
    for (int off = 1; off < 8; off++) {
      final int at = off;
      check("refuse-misaligned",
          outcome(() -> a.atomicReadWord(at)).startsWith(
              "ex:java.lang.IndexOutOfBoundsException:"),
          "read@" + at);
      check("refuse-misaligned",
          outcome(() -> a.casWord(at, 0L, 1L)).startsWith(
              "ex:java.lang.IndexOutOfBoundsException:"),
          "cas@" + at);
      check("refuse-misaligned",
          outcome(() -> a.fetchAddWord(at, 1L)).startsWith(
              "ex:java.lang.IndexOutOfBoundsException:"),
          "fetch@" + at);
    }
    for (int off : new int[] {1, 2, 3, 5, 6, 7}) {
      final int at = off;
      check("refuse-misaligned",
          outcome(() -> a.casInt32(at, 0, 1)).startsWith(
              "ex:java.lang.IndexOutOfBoundsException:"),
          "cas32@" + at);
    }
    // Element 1 of the int32 lane is bytes 4..7 (aligned): it succeeds.
    ByteArray b = cell();
    check("refuse-misaligned",
        ByteArrayOps.casInt32(b, 1, 0L, 3L) == 0L && b.readInt32(4) == 3,
        "elem1-aligned");
  }

  private static void refuseFrozen() {
    ByteArray f = cell().freeze();
    sameOutcome("refuse-frozen",
        () -> ByteArrayOps.atomicReadWord((Object) f, 0),
        () -> ByteArrayOps.atomicReadWord(f, 0));
    check("refuse-frozen",
        outcome(() -> ByteArrayOps.atomicReadWord((Object) f, 0))
            .startsWith("ex:java.lang.IllegalStateException:"),
        "read");
    sameOutcome("refuse-frozen",
        () -> ByteArrayOps.casWord((Object) f, 0, 0L, 1L),
        () -> ByteArrayOps.casWord(f, 0, 0L, 1L));
    sameOutcome("refuse-frozen",
        () -> ByteArrayOps.fetchAddWord((Object) f, 0, 1L),
        () -> ByteArrayOps.fetchAddWord(f, 0, 1L));
  }

  public static void main(String[] args) {
    coverNeighbor();
    coverSign();
    coverFallback();
    coverExactParity();
    positiveEquivalence();
    trioConservation();
    casSingleWinner();
    casAba();
    coverContentionNeighbor();
    modify2Pair();
    modifyStrictPair();
    modifyStrictEnter();
    refuseNull();
    refuseWrongType();
    refuseOob();
    refuseMisaligned();
    refuseFrozen();
    if (!FAILURES.isEmpty()) {
      System.out.println("sub2x-atomic-primops-cas-cases FAIL: " + FAILURES.size());
      System.exit(1);
    }
    System.out.println("sub2x-atomic-primops-cas-cases ok: " + passed);
  }
}
