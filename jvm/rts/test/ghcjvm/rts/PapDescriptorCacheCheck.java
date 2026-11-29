// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * rem-p2-perf-sub2x RTS check: per-FUNCTION cached flat-PAP descriptors.
 *
 * <p>{@link Pap#derivedInfo} pins the canonical {@code name + "/pap"}
 * descriptor on {@code Info.cachedPapDescriptor} at first derivation, so
 * every later flat-PAP {@code info()} call (and every undersaturated {@link
 * Apply} step that re-derives it via {@code infoOf}) pays one volatile read
 * instead of a string concatenation plus a descriptor-cache lookup.
 *
 * <p>INV-QUAL-007 triad, 100% pure in-process Java in both modes (the seam
 * is mode-independent, so {@link #main} runs the same legs with and without
 * {@code -Dghcjvm.fastRuntime=true}):
 * <ul>
 *   <li>regression: repeated {@code derivedInfo} calls return the identical
 *       ({@code ==}) canonical instance with the field populated, and a
 *       warmed derivation loop allocates ~0 bytes/op on {@link
 *       com.sun.management.ThreadMXBean} (the pre-fix path allocates a
 *       concatenation {@code String} plus backing array per call).</li>
 *   <li>positive (+): every flat shape's {@code info()} is that canonical
 *       instance; an undersaturated {@link Apply} chain agrees lane-for-lane
 *       with the directly built factory PAP; array-backed {@link Pap.N} keeps
 *       its stored descriptor; descriptor copies carry the cache.</li>
 *   <li>negative (-): distinct function names never share a descriptor;
 *       null-name functions keep the exact legacy {@code "null/pap"}
 *       behavior; concurrent derivations converge on one instance; PAP-kind
 *       descriptors never gain the cache entry.</li>
 * </ul>
 */
public final class PapDescriptorCacheCheck {
  private PapDescriptorCacheCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    try {
      identity();
    } catch (Throwable t) {
      check("desc-cache-identity-ran", false, t.toString());
    }
    try {
      allocationBytes();
    } catch (Throwable t) {
      check("desc-cache-alloc-ran", false, t.toString());
    }
    try {
      flatInfoIdentity();
    } catch (Throwable t) {
      check("desc-cache-flat-ran", false, t.toString());
    }
    try {
      applyParity();
    } catch (Throwable t) {
      check("desc-cache-parity-ran", false, t.toString());
    }
    try {
      arrayBackedStable();
    } catch (Throwable t) {
      check("desc-cache-n-ran", false, t.toString());
    }
    try {
      copyCarries();
    } catch (Throwable t) {
      check("desc-cache-copy-ran", false, t.toString());
    }
    try {
      distinctNames();
    } catch (Throwable t) {
      check("desc-cache-distinct-ran", false, t.toString());
    }
    try {
      nullName();
    } catch (Throwable t) {
      check("desc-cache-null-ran", false, t.toString());
    }
    try {
      concurrentConverge();
    } catch (Throwable t) {
      check("desc-cache-races-ran", false, t.toString());
    }
    try {
      papDescriptorUnpolluted();
    } catch (Throwable t) {
      check("desc-cache-unpolluted-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n == 0) {
      System.out.println("pap-desc-cache-cases ok failures=0");
    } else {
      System.out.println("pap-desc-cache-cases FAIL failures=" + n);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static Info papInfo(String name) {
    return Pap.descriptor(name);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---------------------------------------------------------- regression

  /** Repeated derivations return the identical canonical instance, cached. */
  private static void identity() {
    Info fun = funInfo("pdc-id", 1, 0, 2);
    Info d1 = Pap.derivedInfo(fun);
    Info d2 = Pap.derivedInfo(fun);
    Info canonical = Pap.descriptor("pdc-id/pap");
    check("desc-cache-identity",
        d1 == d2 && d1 == canonical && fun.cachedPapDescriptor == d1
            && "pdc-id/pap".equals(d1.name) && d1.kind == Abi.PAP,
        "d1=" + System.identityHashCode(d1) + " d2=" + System.identityHashCode(d2)
            + " canonical=" + System.identityHashCode(canonical));
  }

  /**
   * Regression: a warmed derivation loop must allocate ~0 bytes/op. The
   * pre-fix path concatenated {@code name + "/pap"} on every call (one
   * {@code String} plus its backing array, ~48+ bytes for short names), so a
   * 16 bytes/op budget fails before the fix and passes after.
   */
  private static void allocationBytes() {
    Info fun = funInfo("pdc-alloc", 1, 0, 2);
    for (int i = 0; i < 5_000; i++) {
      Pap.derivedInfo(fun);
    }
    java.lang.management.ThreadMXBean mx =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (!(mx instanceof com.sun.management.ThreadMXBean bean)
        || !bean.isThreadAllocatedMemorySupported()) {
      check("desc-cache-alloc-bytes", false, "allocated bytes not supported");
      return;
    }
    try {
      if (!bean.isThreadAllocatedMemoryEnabled()) {
        bean.setThreadAllocatedMemoryEnabled(true);
      }
    } catch (Throwable ignored) {
    }
    int iters = 50_000;
    long start = bean.getCurrentThreadAllocatedBytes();
    Info acc = null;
    for (int i = 0; i < iters; i++) {
      acc = Pap.derivedInfo(fun);
    }
    long end = bean.getCurrentThreadAllocatedBytes();
    if (acc == null || acc.kind != Abi.PAP) {
      check("desc-cache-alloc-bytes", false, "derivation lost");
      return;
    }
    double per = (double) (end - start) / iters;
    check("desc-cache-alloc-bytes", per <= 16.0, "bytes/op=" + per);
  }

  // ---------------------------------------------------------- positive (+)

  /** Every flat shape's info() is the cached canonical descriptor. */
  private static void flatInfoIdentity() {
    Info fun = funInfo("pdc-flat", 2, 2, 5);
    Info d = Pap.derivedInfo(fun);
    List<Pap> shapes = new ArrayList<>();
    shapes.add(Pap.of0(papInfo("p"), fun, 5));
    shapes.add(Pap.ofW1(papInfo("p"), fun, 1L, Pap.canonicalReps(0, 1), 4));
    shapes.add(Pap.ofW2(papInfo("p"), fun, 1L, 2L, Pap.canonicalReps(0, 2), 3));
    shapes.add(Pap.ofR1(papInfo("p"), fun, "a", Pap.canonicalReps(1, 1), 4));
    shapes.add(Pap.ofR2(papInfo("p"), fun, "a", "b", Pap.canonicalReps(0b11, 2), 3));
    shapes.add(Pap.ofW1R1(papInfo("p"), fun, 1L, "a", Pap.canonicalReps(0b10, 2), 3));
    shapes.add(Pap.ofW1R2(papInfo("p"), fun, 1L, "a", "b", Pap.canonicalReps(0b110, 3), 2));
    shapes.add(Pap.ofW2R1(papInfo("p"), fun, 1L, 2L, "a", Pap.canonicalReps(0b100, 3), 2));
    shapes.add(Pap.ofW2R2(papInfo("p"), fun, 1L, 2L, "a", "b", Pap.canonicalReps(0b1100, 4), 1));
    shapes.add(Pap.ofFunction(fun));
    boolean all = true;
    for (Pap p : shapes) {
      if (p.info() != d) {
        all = false;
      }
    }
    check("desc-cache-flat-info-identity", all && shapes.size() == 10,
        "shapes=" + shapes.size());
  }

  /**
   * An undersaturated Apply chain agrees lane-for-lane with the directly
   * built factory PAP, including the shared info() instance.
   */
  private static void applyParity() {
    Info fun = funInfo("pdc-par", 1, 1, 3);
    Pap root = Pap.ofFunction(fun);
    Fiber f = fiber();
    if (Apply.applyWord(f, root, 7L) != Abi.RETURN || !(f.r[0] instanceof Pap p1)) {
      check("desc-cache-apply-parity", false, "word step failed");
      return;
    }
    if (Apply.applyRef(f, p1, "s") != Abi.RETURN || !(f.r[0] instanceof Pap p2)) {
      check("desc-cache-apply-parity", false, "ref step failed");
      return;
    }
    Pap direct = Pap.ofW1R1(
        papInfo("p"), fun, 7L, "s", Pap.canonicalReps(0b10, 2), 1);
    boolean ok = p2.arityLeft == 1
        && p2.wordCount() == 1 && p2.wordAt(0) == 7L
        && p2.refCount() == 1 && "s".equals(p2.refAt(0))
        && Arrays.equals(p2.argReps(), direct.argReps())
        && p2.info() == direct.info()
        && p2.info() == Pap.derivedInfo(fun);
    check("desc-cache-apply-parity", ok,
        "left=" + p2.arityLeft + " info=" + System.identityHashCode(p2.info()));
  }

  /** Array-backed N keeps its stored (non-derived) descriptor. */
  private static void arrayBackedStable() {
    Info fun = funInfo("pdc-n", 9, 0, 10);
    Info stored = papInfo("pdc-n-stored");
    Pap n = Pap.ofN(stored, fun,
        new long[] {1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L}, new Object[0],
        new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT,
            Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT},
        1);
    check("desc-cache-n-stable",
        n.info() == stored && Pap.derivedInfo(fun) != stored
            && n.info() == stored,
        "n.info=" + System.identityHashCode(n.info()));
  }

  /** Descriptor copies carry the cache (same canonical instance). */
  private static void copyCarries() {
    Info fun = funInfo("pdc-copy", 1, 0, 2);
    Info d = Pap.derivedInfo(fun);
    Info copy = fun.withLexicalCostCenterId(fun.lexicalCostCenterId + 1);
    check("desc-cache-copy-carries",
        copy.cachedPapDescriptor == d && Pap.derivedInfo(copy) == d,
        "copy cache=" + (copy.cachedPapDescriptor == null
            ? "null" : Integer.toString(System.identityHashCode(copy.cachedPapDescriptor))));
  }

  // ---------------------------------------------------------- negative (-)

  /** Distinct function names never share a descriptor. */
  private static void distinctNames() {
    Info fa = funInfo("pdc-a", 1, 0, 2);
    Info fb = funInfo("pdc-b", 1, 0, 2);
    Info da = Pap.derivedInfo(fa);
    Info db = Pap.derivedInfo(fb);
    check("desc-cache-distinct-names",
        da != db && "pdc-a/pap".equals(da.name) && "pdc-b/pap".equals(db.name)
            && fa.cachedPapDescriptor == da && fb.cachedPapDescriptor == db,
        "da=" + da.name + " db=" + db.name);
  }

  /** Null-name functions keep the exact legacy "null/pap" behavior. */
  private static void nullName() {
    Info fun = Info.blockWithFormal(new DoneCode(null), 0, Abi.FUNCTION, null,
        1, 0, 2, 0, 0);
    Info d1 = Pap.derivedInfo(fun);
    Info d2 = Pap.derivedInfo(fun);
    check("desc-cache-null-name",
        d1 == d2 && "null/pap".equals(d1.name) && d1.kind == Abi.PAP,
        "name=" + d1.name);
  }

  /** Concurrent derivations converge on one instance without throwing. */
  private static void concurrentConverge() throws InterruptedException {
    Info fun = funInfo("pdc-race", 1, 0, 2);
    Info first = Pap.derivedInfo(fun);
    int threads = 4;
    int perThread = 5_000;
    Info[][] out = new Info[threads][1];
    Throwable[] errs = new Throwable[threads];
    Thread[] ts = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      int idx = t;
      ts[t] = new Thread(() -> {
        try {
          Info last = null;
          for (int i = 0; i < perThread; i++) {
            last = Pap.derivedInfo(fun);
          }
          out[idx][0] = last;
        } catch (Throwable e) {
          errs[idx] = e;
        }
      });
      ts[t].start();
    }
    for (Thread t : ts) {
      t.join(60_000);
    }
    boolean ok = true;
    for (int t = 0; t < threads; t++) {
      if (errs[t] != null || out[t][0] != first) {
        ok = false;
      }
    }
    check("desc-cache-races-converge", ok, "converged=" + ok);
  }

  /** PAP-kind descriptors never gain the cache entry. */
  private static void papDescriptorUnpolluted() {
    Info papDesc = Pap.descriptor("pdc-iso");
    check("desc-cache-pap-unpolluted",
        papDesc.cachedPapDescriptor == null && papDesc.isCodeFreePapDescriptor(),
        "polluted");
  }
}
