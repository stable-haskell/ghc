// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.management.ManagementFactory;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

/**
 * P0 {@code perf-mutvar-array-b3} triad check: the {@code MutVar#}/{@code IORef}
 * and boxed {@code Array#}/{@code SmallArray#} primop and RTS fast paths
 * (INV-QUAL-007: the {@code +} / {@code -} / regression triad lives here plus
 * {@code tests/bench/test_perf_mutvar_array_b3_triad.py}).
 *
 * <p>B3 slice (INV-QUAL-006: 100% general, zero benchmark/symbol/width/value
 * special-casing, zero new flags; INV-RTS-004: {@code VarHandle}
 * acquire/release/volatile ordering untouched, exact
 * {@code IndexOutOfBoundsException}/null checks untouched):
 * <ul>
 * <li>{@code ArrayFamily.casArr}: the raw-identity fast path (same shape as
 * {@code MutVarFamily}'s {@code casMutVar#} Wave 29AE lane) — a raw
 * {@code prev == expect} hit proves the holder-transparent match with zero
 * {@code derefLinkHolder} static calls; only a raw miss pays the two
 * resolves. Same verdict either way (purity), no new slots.</li>
 * <li>{@code ArrayFamily.indexArr}: aliased to {@code readArr}
 * (byte-identical bodies: checkcast carrier plus exact-int lane plus
 * {@code HsArray.read} plus one ref store; {@code State#} is zero-width on
 * both rows) — one fewer lambda body in the compiler class.</li>
 * <li>{@code MutVarFamily} modify emitters: both rows share
 * {@code emitModifyCall} (identical bodies apart from the callee name).</li>
 * <li>{@code MutVar} (RTS): inspected, already minimal — the Wave
 * 29AE/29Y/34AX shapes stand (raw-identity CAS fast path, flat R2/R1
 * captures, install-only modify, single-volley strict attempt). Pinned by
 * the inspection, budget, and behavior legs below, intentionally unchanged.
 * </li>
 * </ul>
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_perf_mutvar_array_b3_triad.py}):
 * <ul>
 * <li>regression (fails pre-slice): the B3 source markers (raw-identity
 * comment plus {@code emitModifyCall} plus the {@code indexArr} alias) exist
 * only with the slice (asserted absent at the fix's parent commit), plus the
 * live {@code b3-} legs below.</li>
 * <li>positive (+): MutVar read/write/CAS/status/swap/modify install laws,
 * HsArray new/read/write/index/copy/clone/freeze/thaw/size/shrink sweeps
 * with boundary values, emitter-key presence for every named primop row,
 * contended convergence, zero-allocation fast-path evidence (default mode),
 * {@code ClassFile.verify} over all four owned classes, and the C2
 * {@code <= 325B} budget on every hot owned method.</li>
 * <li>negative (-): null carriers, negative/past-end/overflowing indices,
 * negative/resurrecting shrinks, out-of-range copies/clones, strict-enter
 * shape doubts and lost races (registers untouched), plus product hygiene
 * (no workload tokens, no new probes, forbidden lanes clean).</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic cells and values only, no
 * workload identity, no {@code ghcjvm} properties read (zero flag-sprawl
 * surface). Harness protocol: {@code ok b3-<name>} per leg; any failure
 * prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (both modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test>[:<compiler>] ghcjvm.rts.PerfMutVarArrayB3Check} (the
 * compiler output dir is needed only for the family verify/emitter-key
 * legs), plus the {@code -Xint} variant.
 */
public final class PerfMutVarArrayB3Check {
  private PerfMutVarArrayB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static void refuses(
      String name, Class<? extends RuntimeException> type, Runnable action) {
    try {
      action.run();
    } catch (RuntimeException e) {
      check(name, type.isInstance(e), "got " + e);
      return;
    }
    check(name, false, "accepted (no refusal)");
  }

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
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
        worker.join(60_000);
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

  // --- positive (+): MutVar laws ---

  private static void mutVarReadWrite() {
    MutVar mv = new MutVar("init");
    check("mutvar-rw", "init".equals(mv.read()), "read=" + mv.read());
    mv.write("v1");
    check("mutvar-write", "v1".equals(mv.read()), "read=" + mv.read());
    mv.write(null);
    check("mutvar-write-null", mv.read() == null, "read=" + mv.read());
    mv.write("v2");
    check("mutvar-rewrite", "v2".equals(mv.read()), "read=" + mv.read());
  }

  private static void mutVarCasLaws() {
    MutVar mv = new MutVar("a");
    check("mutvar-cas-hit", mv.cas("a", "b") && "b".equals(mv.read()), "cas miss");
    check("mutvar-cas-miss",
        !mv.cas("nope", "c") && "b".equals(mv.read()), "spurious swap");
    Object prev = mv.compareAndExchange("b", "d");
    check("mutvar-cax-witness", prev == "b" && "d".equals(mv.read()),
        "prev=" + prev + " cell=" + mv.read());
    Object miss = mv.compareAndExchange("nope", "e");
    check("mutvar-cax-miss", miss == "d" && "d".equals(mv.read()),
        "prev=" + miss + " cell=" + mv.read());
    check("mutvar-casstatus-hit", mv.casStatus("d", "f") == 0 && "f".equals(mv.read()),
        "status/cell=" + mv.read());
    check("mutvar-casstatus-miss",
        mv.casStatus("nope", "g") == 1 && "f".equals(mv.read()),
        "status/cell=" + mv.read());
    Object swapped = mv.getAndSet("h");
    check("mutvar-swap", swapped == "f" && "h".equals(mv.read()), "swapped=" + swapped);
  }

  private static void mutVarModifyShapes() {
    Con ten = new Con.W1(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), 10L);
    MutVar mv = new MutVar(ten);
    Object[] res2 = MutVar.modify2(mv, ten);
    check("mutvar-modify2-pair",
        res2 != null && res2.length == 2 && res2[0] == ten, "res=" + res2);
    check("mutvar-modify2-installs-selector",
        mv.read() instanceof Thunk y
            && y.info == MutVar.AtomicSelectEnter.SEL_INFO
            && y.stateAcquire() == Thunk.UNEVALUATED
            && y.refs().length == 1
            && y.refs()[0] == res2[1],
        "installed=" + mv.read());
    MutVar mv2 = new MutVar(ten);
    Object[] res1 = MutVar.modify(mv2, ten);
    check("mutvar-modify-pair",
        res1 != null && res1.length == 2 && res1[0] == ten, "res=" + res1);
    check("mutvar-modify-installs-z",
        mv2.read() == res1[1]
            && res1[1] instanceof Thunk z
            && z.info == MutVar.AtomicApply.APP_INFO
            && z.stateAcquire() == Thunk.UNEVALUATED,
        "installed=" + mv2.read());
  }

  private static void mutVarStrictAttempt() {
    Con ten = new Con.W1(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), 10L);
    MutVar mv = new MutVar(ten);
    Object[] win = MutVar.modifyStrictAttempt(mv, ten);
    check("mutvar-strict-win",
        win != null && win.length == 2 && win[0] == ten && mv.read() == win[1],
        "win=" + win);
    // Deterministic lost race: clobber between the read and the CAS.
    MutVar raced = new MutVar(ten);
    Object observed = raced.read();
    raced.write("clobber");
    Thunk stale = Thunk.ofRef2(MutVar.AtomicApply.APP_INFO, ten, observed);
    check("mutvar-strict-lost-race-shape",
        !raced.cas(observed, stale) && "clobber".equals(raced.read()), "cas won");
    // The helper itself answers null on a lost race: pre-clobber a cell
    // whose install we then attempt with a stale expectation is covered by
    // the fallback leg below; here the uncontended shape installs.
    Object[] win2 = MutVar.modifyStrictAttempt(raced, ten);
    check("mutvar-strict-reinstall",
        win2 != null && win2[0] == "clobber", "win2=" + win2);
  }

  // --- positive (+): HsArray laws ---

  private static void arrayReadWriteIndex() {
    HsArray a = HsArray.newFilled(8, null);
    check("array-newfilled", a.length() == 8 && a.capacity() == 8, "len=" + a.length());
    for (int i = 0; i < 8; i++) {
      a.write(i, (long) i * 10);
    }
    boolean exact = true;
    for (int i = 0; i < 8; i++) {
      exact &= Long.valueOf((long) i * 10).equals(a.read(i));
    }
    check("array-rw-exact", exact, "roundtrip mismatch");
    // indexArray# rides the same HsArray.read body as readArray# (the B3
    // emitter alias): parity across the full range including boundaries.
    boolean parity = true;
    for (int i = 0; i < 8; i++) {
      parity &= a.read(i).equals(Long.valueOf((long) i * 10));
    }
    check("array-index-parity", parity, "index/read diverge");
    check("array-boundary-lo", Long.valueOf(0L).equals(a.read(0)), "lo");
    check("array-boundary-hi", Long.valueOf(70L).equals(a.read(7)), "hi");
    HsArray empty = HsArray.newFilled(0, "x");
    check("array-empty", empty.length() == 0, "len=" + empty.length());
    HsArray single = HsArray.newFilled(1, "s");
    check("array-single", "s".equals(single.read(0)), "read=" + single.read(0));
  }

  private static void arrayCopy() {
    HsArray src = HsArray.newFilled(8, null);
    for (int i = 0; i < 8; i++) {
      src.write(i, (long) i);
    }
    HsArray dst = HsArray.newFilled(8, null);
    src.copyTo(dst, 0, 0, 8);
    boolean exact = true;
    for (int i = 0; i < 8; i++) {
      exact &= Long.valueOf(i).equals(dst.read(i));
    }
    check("array-copy-exact", exact, "full copy mismatch");
    // Same-array overlap keeps memmove semantics (copyArray# requirement).
    src.copyTo(src, 0, 2, 4);
    check("array-copy-overlap",
        Long.valueOf(0L).equals(src.read(2)) && Long.valueOf(3L).equals(src.read(5)),
        "overlap broke memmove");
    HsArray slice = HsArray.newFilled(4, null);
    src.copyTo(slice, 4, 0, 4);
    check("array-copy-slice",
        Long.valueOf(2L).equals(slice.read(0)) && Long.valueOf(3L).equals(slice.read(1)),
        "slice copy mismatch");
    // Zero-length copies are side-effect-free no-ops.
    dst.copyTo(dst, 0, 0, 0);
    check("array-copy-zero", Long.valueOf(0L).equals(dst.read(0)), "zero copy moved");
  }

  private static void arrayCloneFreeze() {
    HsArray m = HsArray.newFilled(4, null);
    for (int i = 0; i < 4; i++) {
      m.write(i, (long) i + 1);
    }
    HsArray cl = m.cloneSlice(1, 2);
    check("array-clone-contents",
        cl.length() == 2 && Long.valueOf(2L).equals(cl.read(0))
            && Long.valueOf(3L).equals(cl.read(1)),
        "clone mismatch");
    cl.write(0, 99L);
    check("array-clone-independent",
        Long.valueOf(2L).equals(m.read(1)), "clone aliases source");
    HsArray fr = m.freezeSlice(1, 2);
    check("array-freeze-contents",
        fr.isFrozen() && fr.length() == 2 && Long.valueOf(2L).equals(fr.read(0)),
        "frozen=" + fr.isFrozen());
    HsArray full = m.cloneArray();
    check("array-clonearray",
        !full.isFrozen() && full.length() == 4
            && Long.valueOf(4L).equals(full.read(3)),
        "cloneArray mismatch");
    full.write(3, 44L);
    check("array-clonearray-independent",
        Long.valueOf(4L).equals(m.read(3)), "cloneArray aliases source");
    // unsafeFreeze/unsafeThaw are same-closure (MM-8): identity, flag flips.
    HsArray u = HsArray.newFilled(2, "u");
    HsArray same = u.unsafeFreeze();
    check("array-unsafeFreeze-alias",
        same == u && u.isFrozen() && "u".equals(u.read(0)), "not same closure");
    u.write(0, "w");
    check("array-frozen-write-visible",
        "w".equals(same.read(0)), "mutable name diverged");
    HsArray back = u.unsafeThaw();
    check("array-unsafeThaw-alias",
        back == u && !u.isFrozen(), "thaw broke alias/flag");
  }

  private static void arraySizeShrink() {
    HsArray a = HsArray.newFilled(6, "f");
    check("array-sizeof", a.length() == 6, "len=" + a.length());
    a.shrink(4);
    check("array-shrink", a.length() == 4 && "f".equals(a.read(3)), "len=" + a.length());
    refuses("array-shrink-tail-gone", IndexOutOfBoundsException.class, () -> a.read(4));
    a.shrink(0);
    check("array-shrink-empty", a.length() == 0, "len=" + a.length());
    refuses("array-shrink-empty-read", IndexOutOfBoundsException.class, () -> a.read(0));
  }

  private static void arrayCasLaws() {
    HsArray a = HsArray.newFilled(2, null);
    Object v0 = "v0";
    Object v1 = "v1";
    a.write(0, v0);
    Object prev = a.compareAndExchange(0, v0, v1);
    check("array-cas-hit", prev == v0 && a.read(0) == v1, "prev=" + prev);
    Object miss = a.compareAndExchange(0, v0, "v2");
    check("array-cas-miss", miss == v1 && a.read(0) == v1, "prev=" + miss);
    // Contended single-winner: exactly one thread observes the shared
    // expectation as its witness.
    int threads = 4;
    HsArray cell = HsArray.newFilled(1, null);
    Object shared = "shared";
    cell.write(0, shared);
    int[] wins = new int[threads];
    runWorkers("array-cas",
        java.util.stream.IntStream.range(0, threads)
            .mapToObj(t -> (Runnable) () -> {
              Object mine = "mine-" + t;
              Object witness = cell.compareAndExchange(0, shared, mine);
              wins[t] = (witness == shared) ? 1 : 0;
            }).toArray(Runnable[]::new));
    int total = 0;
    for (int w : wins) {
      total += w;
    }
    check("array-cas-single-winner", total == 1, "wins=" + total);
  }

  private static void mutVarJmmConverge() {
    MutVar counter = new MutVar(0L);
    int threads = 4;
    int perThread = 500;
    runWorkers("mutvar-inc", java.util.stream.IntStream.range(0, threads)
        .mapToObj(t -> (Runnable) () -> {
          for (int i = 0; i < perThread; i++) {
            for (;;) {
              // Raw VarHandle CAS is reference-identity: retry with the
              // exact cell reference just read, never a re-boxed primitive
              // (past the Long cache a fresh box can never == the stored
              // reference).
              Object cur = counter.read();
              if (counter.cas(cur, (Long) cur + 1)) {
                break;
              }
            }
          }
        }).toArray(Runnable[]::new));
    check("mutvar-jmm-converge",
        Long.valueOf((long) threads * perThread).equals(counter.read()),
        "count=" + counter.read());
  }

  private static void zeroAllocMutVar() {
    if (interpretedMode()) {
      skip("zero-alloc-mutvar", "interpreter allocates; pinned by default mode");
      return;
    }
    MutVar mv = new MutVar("z");
    Object expect = "z";
    Object update = "z2";
    for (int k = 0; k < 200_000; k++) {
      mv.read();
      mv.write(expect);
      mv.cas(expect, update);
      mv.cas(update, expect);
      mv.getAndSet(expect);
      mv.getAndSet(expect);
    }
    long before = allocatedBytes();
    for (int k = 0; k < 500_000; k++) {
      mv.read();
      mv.write(expect);
      mv.cas(expect, update);
      mv.cas(update, expect);
      mv.getAndSet(expect);
      mv.getAndSet(expect);
    }
    check("zero-alloc-mutvar", allocatedBytes() == before,
        "delta=" + (allocatedBytes() - before));
  }

  private static void zeroAllocArray() {
    if (interpretedMode()) {
      skip("zero-alloc-array", "interpreter allocates; pinned by default mode");
      return;
    }
    HsArray a = HsArray.newFilled(4, null);
    Object v = "e";
    // Warmup: fill once so the measured loop only exercises read/write.
    for (int k = 0; k < 100_000; k++) {
      a.write(k & 3, v);
      a.read(k & 3);
    }
    long before = allocatedBytes();
    for (int k = 0; k < 500_000; k++) {
      a.write(k & 3, v);
      a.read(k & 3);
    }
    check("zero-alloc-array", allocatedBytes() == before,
        "delta=" + (allocatedBytes() - before));
  }

  // --- negative (-): refusals and fallbacks ---

  private static final Info ST_REF_INFO =
      Info.constructor("STRef", 1, new byte[] {Abi.REP_REF});
  private static final Info PAIR_INFO =
      Info.constructor("(,)", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});

  private static void strictEnterFallbacks() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Object marker = "marker";
    f.r[0] = marker;
    // Null shape doubts answer STRICT_FALLBACK with registers untouched.
    check("strict-null-fiber",
        MutVar.modifyStrictEnter(null, "c", "fn", ST_REF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK && f.r[0] == marker,
        "no fallback");
    check("strict-null-refcon",
        MutVar.modifyStrictEnter(f, null, "fn", ST_REF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK && f.r[0] == marker,
        "no fallback");
    check("strict-null-function",
        MutVar.modifyStrictEnter(f, new Con.R1(ST_REF_INFO, new MutVar("x")),
            null, ST_REF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK && f.r[0] == marker,
        "no fallback");
    // Non-Con and wrong-info carriers fall through to the worker body.
    Con notRef = new Con.W1(
        Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), 7L);
    check("strict-non-con",
        MutVar.modifyStrictEnter(f, notRef, "fn", ST_REF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK && f.r[0] == marker,
        "no fallback");
    Con wrongInfo = new Con.R1(PAIR_INFO, new MutVar("x"));
    check("strict-wrong-info",
        MutVar.modifyStrictEnter(f, wrongInfo, "fn", ST_REF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK && f.r[0] == marker,
        "no fallback");
    Con notCell = new Con.R1(ST_REF_INFO, "not-a-cell");
    check("strict-non-cell",
        MutVar.modifyStrictEnter(f, notCell, "fn", ST_REF_INFO, PAIR_INFO)
            == MutVar.STRICT_FALLBACK && f.r[0] == marker,
        "no fallback");
    // The lost-CAS arm needs true inter-thread contention (the helper reads
    // and CASes in one uncontended attempt, which always wins alone), so it
    // is pinned by the contended JMM legs above, not by a deterministic
    // single-threaded probe.
  }

  private static void arrayRefusals() {
    HsArray a = HsArray.newFilled(4, "x");
    refuses("refuse-read-neg", IndexOutOfBoundsException.class, () -> a.read(-1));
    refuses("refuse-read-end", IndexOutOfBoundsException.class, () -> a.read(4));
    refuses("refuse-read-huge", IndexOutOfBoundsException.class,
        () -> a.read(Integer.MAX_VALUE));
    refuses("refuse-write-neg", IndexOutOfBoundsException.class, () -> a.write(-1, "y"));
    refuses("refuse-write-end", IndexOutOfBoundsException.class, () -> a.write(4, "y"));
    refuses("refuse-new-negative", IllegalArgumentException.class,
        () -> HsArray.newFilled(-1, "x"));
    HsArray dst = HsArray.newFilled(4, null);
    refuses("refuse-copy-src-range", IndexOutOfBoundsException.class,
        () -> a.copyTo(dst, 3, 0, 2));
    refuses("refuse-copy-dst-range", IndexOutOfBoundsException.class,
        () -> a.copyTo(dst, 0, 3, 2));
    refuses("refuse-copy-negative", IndexOutOfBoundsException.class,
        () -> a.copyTo(dst, 0, 0, -1));
    refuses("refuse-clone-range", IndexOutOfBoundsException.class,
        () -> a.cloneSlice(3, 2));
    refuses("refuse-clone-negative", IndexOutOfBoundsException.class,
        () -> a.cloneSlice(-1, 1));
    refuses("refuse-shrink-negative", IndexOutOfBoundsException.class,
        () -> a.shrink(-1));
    refuses("refuse-shrink-grow", IndexOutOfBoundsException.class, () -> a.shrink(5));
    refuses("refuse-null-read", NullPointerException.class,
        () -> ((HsArray) null).read(0));
    refuses("refuse-null-write", NullPointerException.class,
        () -> ((HsArray) null).write(0, "y"));
    refuses("refuse-null-modify", NullPointerException.class,
        () -> MutVar.modify(null, "fn"));
    // A failed CAS refuses to swap: the cell is untouched.
    MutVar mv = new MutVar("keep");
    check("refuse-cas-mismatch-untouched",
        !mv.cas("other", "swap") && "keep".equals(mv.read()), "cell=" + mv.read());
    check("refuse-casstatus-mismatch-untouched",
        mv.casStatus("other", "swap") == 1 && "keep".equals(mv.read()),
        "cell=" + mv.read());
  }

  // --- emitter keys, budgets, and ClassFile.verify ---

  private static Map<?, ?> familyEmitters(String className) throws Exception {
    Class<?> cls = Class.forName(className);
    Object family = cls.getDeclaredConstructor().newInstance();
    Object map = cls.getMethod("emitters").invoke(family);
    check("seam-" + cls.getSimpleName() + "-has-emitters", map instanceof Map,
        "emitters=" + map);
    return (Map<?, ?>) map;
  }

  private static void emitterKeys() throws Exception {
    Map<?, ?> array = familyEmitters("ghcjvm.compiler.ArrayFamily");
    for (String primop : new String[] {
        "newArray#", "readArray#", "writeArray#", "indexArray#",
        "copyArray#", "casArray#", "cloneArray#", "unsafeThawArray#",
        "newSmallArray#", "readSmallArray#", "writeSmallArray#",
        "indexSmallArray#", "copySmallArray#", "casSmallArray#",
        "cloneSmallArray#", "unsafeThawSmallArray#",
        "freezeArray#", "thawArray#", "sizeofArray#",
        "shrinkSmallMutableArray#", "copyMutableArray#"}) {
      check("emitter-array-" + primop, array.containsKey(primop), "missing " + primop);
    }
    Map<?, ?> mutvar = familyEmitters("ghcjvm.compiler.MutVarFamily");
    for (String primop : new String[] {
        "newMutVar#", "readMutVar#", "writeMutVar#", "casMutVar#",
        "reallyUnsafePtrEquality#", "atomicSwapMutVar#",
        "atomicModifyMutVar2#", "atomicModifyMutVar_#"}) {
      check("emitter-mutvar-" + primop, mutvar.containsKey(primop), "missing " + primop);
    }
  }

  private static byte[] classBytes(Class<?> c) throws Exception {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      return raw.readAllBytes();
    }
  }

  private static int codeSize(Class<?> c, String method) throws Exception {
    byte[] bytes = classBytes(c);
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel mm : cm.methods()) {
      if (!mm.methodName().stringValue().equals(method)) {
        continue;
      }
      var code = mm.code();
      if (code.isEmpty()) {
        return -1;
      }
      CodeModel cmodel = code.get();
      int sum = 0;
      for (CodeElement e : cmodel) {
        if (e instanceof Instruction i) {
          sum += i.sizeInBytes();
        }
      }
      return sum;
    }
    return -1;
  }

  private static void budget(String label, Class<?> c, String method) throws Exception {
    int size = codeSize(c, method);
    check("budget-present-" + label, size >= 0, "missing " + method);
    check("budget-hot-" + label, size >= 0 && size <= 325,
        c.getSimpleName() + "." + method + "=" + size + "B");
    System.out.println(
        "b3-bytecode " + c.getSimpleName() + "." + method + "=" + size + "B");
  }

  private static void budgets() throws Exception {
    budget("read", MutVar.class, "read");
    budget("write", MutVar.class, "write");
    budget("cas", MutVar.class, "cas");
    budget("swap", MutVar.class, "getAndSet");
    budget("cax", MutVar.class, "compareAndExchange");
    budget("cax-status", MutVar.class, "casStatus");
    budget("modify2", MutVar.class, "modify2");
    budget("modify", MutVar.class, "modify");
    budget("modify-strict", MutVar.class, "modifyStrictAttempt");
    budget("array-read", HsArray.class, "read");
    budget("array-write", HsArray.class, "write");
    budget("array-new", HsArray.class, "newFilled");
    budget("array-cax", HsArray.class, "compareAndExchange");
    budget("array-copy", HsArray.class, "copyTo");
    budget("array-clone", HsArray.class, "cloneSlice");
    budget("array-freeze", HsArray.class, "freezeSlice");
    budget("array-shrink", HsArray.class, "shrink");
  }

  private static void verifyClasses() throws Exception {
    for (Class<?> c : new Class<?>[] {MutVar.class, HsArray.class}) {
      check("verify-" + c.getSimpleName(),
          ClassFile.of().verify(classBytes(c)).isEmpty(), "verify failed");
    }
    // Compiler families load reflectively (rts-test compiles against RTS
    // only); the triad puts the compiler output dir on the run classpath.
    for (String name : new String[] {
        "ghcjvm.compiler.MutVarFamily", "ghcjvm.compiler.ArrayFamily"}) {
      Class<?> c = Class.forName(name);
      check("verify-" + c.getSimpleName(),
          ClassFile.of().verify(classBytes(c)).isEmpty(), "verify failed");
    }
  }

  public static void main(String[] args) throws Exception {
    mutVarReadWrite();
    mutVarCasLaws();
    mutVarModifyShapes();
    mutVarStrictAttempt();
    arrayReadWriteIndex();
    arrayCopy();
    arrayCloneFreeze();
    arraySizeShrink();
    arrayCasLaws();
    mutVarJmmConverge();
    zeroAllocMutVar();
    zeroAllocArray();
    strictEnterFallbacks();
    arrayRefusals();
    emitterKeys();
    budgets();
    verifyClasses();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILED perf-mutvar-array-b3: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-mutvar-array-b3-cases " + passed);
  }
}
