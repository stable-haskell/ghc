// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 10-2 RTS PAP metadata checks (WT 10-2): the canonical immutable
 * {@code argReps} table, defensive-copy preservation, recursive
 * {@code unsafeSharingEnv} + {@code seal()} publication, and concurrent
 * descriptor-cache collisions/retention.
 *
 * <ul>
 *   <li>Canonical table: {@code 0..8} lengths, all {@code 2^len} bitmasks
 *       (511 arrays), instance identity across calls, exact lane contents,
 *       and bounds refusal.</li>
 *   <li>Runtime identity: {@code Pap.applyWord/applyRef},
 *       {@code Apply.applyRR/RW/WR/WW} undersaturation and stacked-frame
 *       folds store the canonical instance (zero {@code byte[]} allocation
 *       for {@code <= 8} captured args); {@code > 8} and exotic prefixes
 *       fall back to fresh verbatim copies.</li>
 *   <li>{@code Pap.ofN(...)} keeps defensive cloning; {@code
 *       unsafeSharingEnv} shares array references with {@code seal()}
 *       publication.</li>
 *   <li>Descriptor cache: anonymous-canonical sharing, name correctness
 *       under slot collisions, bounded retention under pressure, and
 *       concurrent lookup/creation races.</li>
 * </ul>
 *
 * <p>Mode-independent: {@link #run} and {@link #runDefaultMode} execute the
 * same suite. Run this check in both default mode and with
 * {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave10PapMetadataCheck {
  private Wave10PapMetadataCheck() {}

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
      tableShape();
    } catch (Throwable t) {
      check("w10-meta-shape-ran", false, t.toString());
    }
    try {
      tableContents();
    } catch (Throwable t) {
      check("w10-meta-contents-ran", false, t.toString());
    }
    try {
      tableBounds();
    } catch (Throwable t) {
      check("w10-meta-bounds-ran", false, t.toString());
    }
    try {
      concatRepsBounds();
    } catch (Throwable t) {
      check("w10-meta-concat-ran", false, t.toString());
    }
    try {
      runtimeIdentity();
    } catch (Throwable t) {
      check("w10-meta-identity-ran", false, t.toString());
    }
    try {
      pairAndFallback();
    } catch (Throwable t) {
      check("w10-meta-fallback-ran", false, t.toString());
    }
    try {
      defensiveCopy();
    } catch (Throwable t) {
      check("w10-meta-copy-ran", false, t.toString());
    }
    try {
      sharingEnvSeal();
    } catch (Throwable t) {
      check("w10-meta-seal-ran", false, t.toString());
    }
    try {
      descriptorCache();
    } catch (Throwable t) {
      check("w10-meta-desc-ran", false, t.toString());
    }
    try {
      concurrentCache();
    } catch (Throwable t) {
      check("w10-meta-conc-ran", false, t.toString());
    }
    try {
      ofFunctionCache();
    } catch (Throwable t) {
      check("w10-meta-offunction-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static int runDefaultMode() {
    return run();
  }

  public static void main(String[] args) {
    if (run() != 0) {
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

  // ------------------------------------------------------- canonical table

  /** 511 distinct shared layouts; the empty layout is the shared empty. */
  private static void tableShape() {
    check("w10-meta-maxlen", Pap.CANONICAL_REPS_MAX_LEN == 8,
        "max=" + Pap.CANONICAL_REPS_MAX_LEN);
    Set<byte[]> distinct = Collections.newSetFromMap(new IdentityHashMap<>());
    int total = 0;
    for (int len = 0; len <= 8; len++) {
      int n = 1 << len;
      total += n;
      for (int mask = 0; mask < n; mask++) {
        byte[] a = Pap.canonicalReps(mask, len);
        if (a.length != len) {
          check("w10-meta-len-" + len, false, "mask=" + mask + " length=" + a.length);
          return;
        }
        distinct.add(a);
      }
    }
    check("w10-meta-count", total == 511, "total=" + total);
    check("w10-meta-distinct", distinct.size() == 511, "distinct=" + distinct.size());
    check("w10-meta-empty", Pap.canonicalReps(0, 0) == Pap.EMPTY_REPS,
        "empty layout is not the shared EMPTY_REPS");
  }

  /** Every layout decodes its bitmask: 1 -> REF, 0 -> word INT. */
  private static void tableContents() {
    for (int len = 0; len <= 8; len++) {
      int n = 1 << len;
      for (int mask = 0; mask < n; mask++) {
        byte[] a = Pap.canonicalReps(mask, len);
        for (int i = 0; i < len; i++) {
          byte want = ((mask >>> i) & 1) != 0 ? Abi.REP_REF : Abi.REP_INT;
          if (a[i] != want) {
            check("w10-meta-contents", false,
                "len=" + len + " mask=" + mask + " i=" + i + " got=" + a[i]);
            return;
          }
        }
      }
    }
    check("w10-meta-contents", true, "");
    // Spot identities across distant calls (table stability, not recompute).
    check("w10-meta-spot",
        Pap.canonicalReps(0b10101010, 8) == Pap.canonicalReps(0b10101010, 8)
            && Pap.canonicalReps(0b1, 1) == Pap.canonicalReps(0b1, 1)
            && Pap.canonicalReps(0, 5) == Pap.canonicalReps(0, 5)
            && Pap.canonicalReps(0b1, 1) != Pap.canonicalReps(0b0, 1),
        "spot identity failed");
    // Only lane reps appear anywhere in the table.
    boolean lanesOnly = true;
    outer:
    for (int len = 0; len <= 8; len++) {
      for (int mask = 0; mask < (1 << len); mask++) {
        for (byte b : Pap.canonicalReps(mask, len)) {
          if (b != Abi.REP_REF && b != Abi.REP_INT) {
            lanesOnly = false;
            break outer;
          }
        }
      }
    }
    check("w10-meta-lanes-only", lanesOnly, "exotic rep in canonical table");
  }

  /** Out-of-range lengths and bitmasks refuse. */
  private static void tableBounds() {
    boolean ok = true;
    int[][] bad = {{0, -1}, {0, 9}, {-1, 0}, {9, 0}, {1, -1}, {1, 2}, {2, 4}, {8, 256}, {8, -1}};
    for (int[] c : bad) {
      try {
        Pap.canonicalReps(c[1], c[0]);
        ok = false;
      } catch (IllegalArgumentException expected) {
        // Expected.
      }
    }
    // Boundary-valid calls must not throw.
    try {
      Pap.canonicalReps(0, 0);
      Pap.canonicalReps(255, 8);
      Pap.canonicalReps(1, 1);
    } catch (IllegalArgumentException t) {
      ok = false;
    }
    check("w10-meta-bounds", ok, "bounds refusal failed");
  }

  /**
   * P2 structural guard: unbounded lane counts must never reach the
   * {@code int}-bitmask decode. {@code concatReps} refuses suffix lengths
   * outside {@code 0..8} (any shift at lane 32+ would wrap mod 32), and
   * {@code repsMaskOrNegative} refuses layouts longer than 31 lanes; valid
   * short suffixes still share or copy exactly.
   */
  private static void concatRepsBounds() {
    int[] badLens = {-1, 9, 10, 31, 32, 33, 100, Integer.MAX_VALUE};
    boolean refused = true;
    for (int n : badLens) {
      try {
        Pap.concatReps(Pap.EMPTY_REPS, 0, n);
        refused = false;
      } catch (IllegalArgumentException expected) {
        // Expected: long suffixes fill element-by-element, never via mask.
      }
    }
    check("w10-meta-concat-refuse", refused, "long suffix accepted");
    // Boundary-valid suffixes still work: empty shares, short extends.
    boolean ok = Pap.concatReps(Pap.EMPTY_REPS, 0, 0) == Pap.EMPTY_REPS;
    byte[] prefix = Pap.canonicalReps(0b11, 2);
    ok = ok && Pap.concatReps(prefix, 0b01, 2) == Pap.canonicalReps(0b0111, 4);
    byte[] grown = Pap.concatReps(Pap.canonicalReps(0, 8), 1, 1);
    byte[] wantGrown = new byte[9];
    Arrays.fill(wantGrown, Abi.REP_INT);
    wantGrown[8] = Abi.REP_REF;
    ok = ok && Arrays.equals(grown, wantGrown);
    // A 33-lane lane-only layout has no int mask: refused, not wrapped.
    byte[] longReps = new byte[33];
    Arrays.fill(longReps, Abi.REP_INT);
    ok = ok && Pap.repsMaskOrNegative(longReps) == -1;
    byte[] w31 = new byte[31];
    Arrays.fill(w31, Abi.REP_INT);
    ok = ok && Pap.repsMaskOrNegative(w31) == 0;
    check("w10-meta-concat-shape", ok, "valid suffix or long-mask shape wrong");
  }

  /**
   * Runtime undersaturation stores the canonical instance: mixed
   * word/ref chains via {@code Pap.applyWord/applyRef} and the four
   * {@code Apply.applyRR/RW/WR/WW} pairs.
   */
  private static void runtimeIdentity() {
    // Pure-word chain of 8: mask 0, length 8.
    {
      Info fun = funInfo("w10-meta-w8", 8, 0, 9);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Object cur = pap;
      for (int i = 0; i < 8; i++) {
        int st = Apply.applyWord(f, cur, 100L + i);
        if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
          check("w10-meta-w8-step", false, "i=" + i + " status=" + st);
          return;
        }
        cur = f.r[0];
      }
      Pap p = (Pap) cur;
      check("w10-meta-w8", p.arityLeft == 1 && p.arrayWordsOrNull().length == 8
          && p.argReps() == Pap.canonicalReps(0, 8), "reps not canonical");
    }
    // Mixed chain W,R,W,R,W,R,W,R: mask 0b10101010 = 170, length 8.
    {
      Info fun = funInfo("w10-meta-mix8", 4, 4, 9);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Object cur = pap;
      for (int i = 0; i < 8; i++) {
        int st;
        if ((i & 1) == 0) {
          st = Apply.applyWord(f, cur, 10L + i);
        } else {
          st = Apply.applyRef(f, cur, "m" + i);
        }
        if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
          check("w10-meta-mix8-step", false, "i=" + i + " status=" + st);
          return;
        }
        cur = f.r[0];
      }
      Pap p = (Pap) cur;
      byte[] want = Pap.canonicalReps(0b10101010, 8);
      check("w10-meta-mix8", p.arityLeft == 1 && p.argReps() == want
          && p.arrayWordsOrNull().length == 4 && p.arrayRefsOrNull().length == 4, "reps not canonical mix8");
    }
    // Void actuals add no reps: the prefix instance is shared as-is.
    {
      Info fun = funInfo("w10-meta-void", 1, 0, 3);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      int st = Apply.applyWord(f, pap, 9L);
      Pap p1 = (Pap) f.r[0];
      byte[] before = p1.argReps();
      int st2 = Apply.applyVoid(f, p1);
      Pap p2 = (Pap) f.r[0];
      check("w10-meta-void-share", st == Abi.RETURN && st2 == Abi.RETURN
          && p2.argReps() == before && p2.arityLeft == 1, "status=" + st + "/" + st2);
    }
  }

  /**
   * The four two-arg pairs undersaturate to canonical reps; lengths past 8
   * and exotic external prefixes fall back to fresh verbatim copies.
   */
  private static void pairAndFallback() {
    pairCase("w10-meta-rr", 0, "a", "b", 0L, 0L, 0b11);
    pairCase("w10-meta-rw", 1, "a", null, 0L, 7L, 0b01);
    pairCase("w10-meta-wr", 2, null, "b", 7L, 0L, 0b10);
    pairCase("w10-meta-ww", 3, null, null, 7L, 8L, 0b00);
    // Nine captured words: length 9, all INT, mask decodes to 0.
    {
      Info fun = funInfo("w10-meta-w9", 9, 0, 10);
      Pap pap = Pap.ofFunction(fun);
      Fiber f = fiber();
      Object cur = pap;
      for (int i = 0; i < 9; i++) {
        int st = Apply.applyWord(f, cur, i);
        if (st != Abi.RETURN || !(f.r[0] instanceof Pap)) {
          check("w10-meta-w9-step", false, "i=" + i + " status=" + st);
          return;
        }
        cur = f.r[0];
      }
      Pap p = (Pap) cur;
      byte[] expect = new byte[9];
      Arrays.fill(expect, Abi.REP_INT);
      check("w10-meta-w9", p.arityLeft == 1 && Arrays.equals(p.argReps(), expect)
          && Pap.repsMaskOrNegative(p.argReps()) == 0, "len=" + p.argReps().length);
    }
    // Exotic external prefix (REP_WORD) survives the cloning constructor
    // and extends verbatim through applyWord.
    {
      Info fun = funInfo("w10-meta-exotic-fun", 1, 0, 3);
      Info pi = Pap.descriptor("w10-meta-exotic-pap");
      byte[] exotic = new byte[] {Abi.REP_WORD};
      Pap p0 = Pap.ofN(pi, fun, new long[] {1L}, new Object[0], exotic, 2);
      Object res = p0.applyWord(2L);
      Pap p1 = (Pap) res;
      check("w10-meta-exotic", p1.arrayWordsOrNull().length == 2
          && p1.argReps().length == 2
          && p1.argReps()[0] == Abi.REP_WORD
          && p1.argReps()[1] == Abi.REP_INT
          && Pap.repsMaskOrNegative(p1.argReps()) == -1,
          "exotic=" + Arrays.toString(p1.argReps()));
    }
  }

  private static void pairCase(
      String nm, int lanes, Object a0, Object a1, long w0, long w1, int mask) {
    Info fun = funInfo(nm,
        lanes == 3 ? 3 : (lanes == 2 ? 1 : (lanes == 1 ? 1 : 0)),
        lanes == 0 ? 4 : (lanes == 3 ? 0 : (lanes == 1 ? 2 : 1)), 4);
    Pap pap = Pap.ofFunction(fun);
    Fiber f = fiber();
    int st;
    switch (lanes) {
      case 0: st = Apply.applyRR(f, pap, a0, a1); break;
      case 1: st = Apply.applyRW(f, pap, a0, w1); break;
      case 2: st = Apply.applyWR(f, pap, w0, a1); break;
      default: st = Apply.applyWW(f, pap, w0, w1); break;
    }
    boolean good = st == Abi.RETURN && f.r[0] instanceof Pap p
        && p.arityLeft == 2 && p.argReps() == Pap.canonicalReps(mask, 2);
    check("w10-meta-pair-" + nm, good, "status=" + st);
  }

  /** The public constructor clones every lane; later source mutation is invisible. */
  private static void defensiveCopy() {
    Info fun = funInfo("w10-meta-copy-fun", 1, 1, 3);
    Info pi = Pap.descriptor("w10-meta-copy-pap");
    long[] words = {11L};
    Object[] refs = {"r"};
    byte[] reps = {Abi.REP_INT, Abi.REP_REF};
    Pap p = Pap.ofN(pi, fun, words, refs, reps, 2);
    words[0] = 99L;
    refs[0] = "mut";
    reps[0] = Abi.REP_REF;
    reps[1] = Abi.REP_INT;
    check("w10-meta-copy", p.arrayWordsOrNull()[0] == 11L && "r".equals(p.arrayRefsOrNull()[0])
        && p.argReps() != reps
        && p.argReps()[0] == Abi.REP_INT && p.argReps()[1] == Abi.REP_REF,
        "words=" + Arrays.toString(p.arrayWordsOrNull()) + " reps=" + Arrays.toString(p.argReps()));
  }

  /**
   * Recursive groups share array references, fill slots after construction,
   * and publish with {@code seal()} (release fence); both siblings observe
   * the filled payload.
   */
  private static void sharingEnvSeal() {
    Info fun = funInfo("w10-meta-seal-fun", 2, 1, 4);
    Info pi = Pap.descriptor("w10-meta-seal-pap");
    long[] words = new long[2];
    Object[] refs = new Object[1];
    byte[] reps = new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_REF};
    Pap p1 = Pap.unsafeSharingEnv(pi, fun, words, refs, reps, 4);
    Pap p2 = Pap.unsafeSharingEnv(pi, fun, words, refs, reps, 4);
    boolean shared = p1.arrayWordsOrNull() == words && p2.arrayWordsOrNull() == words
        && p1.arrayRefsOrNull() == refs && p2.arrayRefsOrNull() == refs && p1.argReps() == reps;
    words[0] = 5L;
    words[1] = 6L;
    refs[0] = "shared";
    Pap.seal();
    check("w10-meta-seal", shared
        && p1.arrayWordsOrNull()[0] == 5L && p1.arrayWordsOrNull()[1] == 6L && "shared".equals(p1.arrayRefsOrNull()[0])
        && p2.arrayWordsOrNull()[0] == 5L && p2.arrayWordsOrNull()[1] == 6L && "shared".equals(p2.arrayRefsOrNull()[0]),
        "shared=" + shared);
  }

  /** Descriptor cache: anon sharing, collisions, bounded retention. */
  private static void descriptorCache() {
    check("w10-meta-anon", Pap.descriptor(null) == Pap.descriptor(null), "anon not canonical");
    Info a = Pap.descriptor("w10-meta-desc-a");
    check("w10-meta-desc-same", Pap.descriptor("w10-meta-desc-a") == a, "re-lookup mismatch");
    check("w10-meta-desc-kind", a.kind == Abi.PAP, "kind=" + a.kind);
    // Find a genuine slot collision.
    HashMap<Integer, String> seen = new HashMap<>();
    String cA = null;
    String cB = null;
    for (int i = 0; i < 200000 && cA == null; i++) {
      String n = "w10-collide-" + i;
      int s = Pap.descriptorCacheSlot(n);
      String prev = seen.putIfAbsent(s, n);
      if (prev != null) {
        cA = prev;
        cB = n;
      }
    }
    check("w10-meta-collide-found", cA != null, "no collision in 200k names");
    if (cA == null) {
      return;
    }
    Info ia = Pap.descriptor(cA);
    Info ib = Pap.descriptor(cB);
    check("w10-meta-collide-names", cA.equals(ia.name) && cB.equals(ib.name)
        && Pap.descriptorCacheSlot(cA) == Pap.descriptorCacheSlot(cB),
        "a=" + ia.name + " b=" + ib.name);
    // The slot holds one entry at a time by design (ADR: collision evicts
    // cleanly and rebuilds on mismatch): sequential lookups must each
    // resolve the correct name, not the identical instance.
    check("w10-meta-collide-stable", Pap.descriptor(cA).name.equals(cA)
        && Pap.descriptor(cB).name.equals(cB)
        && Pap.descriptor(cA).name.equals(cA),
        "colliding slot misresolves: " + Pap.descriptor(cA).name);
    // Retention under pressure: bounded slots, every lookup names correctly.
    for (int i = 0; i < 6000; i++) {
      Pap.descriptor("w10-pressure-" + i);
    }
    int live = Pap.descriptorCacheLiveEntries();
    boolean bounded = live <= Pap.descriptorCacheCapacity();
    boolean namesOk = cA.equals(Pap.descriptor(cA).name) && cB.equals(Pap.descriptor(cB).name)
        && "w10-pressure-5999".equals(Pap.descriptor("w10-pressure-5999").name);
    check("w10-meta-retention", bounded && namesOk, "live=" + live);
  }

  /** Concurrent descriptor + ofFunction races: no failure, names/functions correct. */
  private static void concurrentCache() {
    final Info fun1 = funInfo("w10-meta-conc-1", 1, 0, 1);
    final Info fun2 = funInfo("w10-meta-conc-2", 0, 1, 1);
    final String nA = "w10-conc-a";
    final String nB = "w10-conc-b";
    final int threads = 8;
    final int iters = 500;
    final CountDownLatch start = new CountDownLatch(1);
    final CountDownLatch done = new CountDownLatch(threads);
    final AtomicReference<String> failure = new AtomicReference<>();
    for (int t = 0; t < threads; t++) {
      final int id = t;
      Thread th = new Thread(() -> {
        try {
          start.await();
          for (int i = 0; i < iters; i++) {
            Info da = Pap.descriptor(id % 2 == 0 ? nA : nB);
            if (!da.name.equals(id % 2 == 0 ? nA : nB)) {
              failure.compareAndSet(null, "wrong descriptor name: " + da.name);
              return;
            }
            Info db = Pap.descriptor(id % 2 == 0 ? nB : nA);
            if (!db.name.equals(id % 2 == 0 ? nB : nA)) {
              failure.compareAndSet(null, "wrong descriptor name: " + db.name);
              return;
            }
            Pap p = Pap.ofFunction(id % 2 == 0 ? fun1 : fun2);
            if (p.fun != (id % 2 == 0 ? fun1 : fun2) || p.arityLeft < 1) {
              failure.compareAndSet(null, "bad ofFunction result");
              return;
            }
          }
        } catch (Throwable th2) {
          failure.compareAndSet(null, th2.toString());
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    start.countDown();
    try {
      done.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("w10-meta-conc", false, "interrupted");
      return;
    }
    // After quiescence the per-Info cache is a single stable instance.
    Pap s1a = Pap.ofFunction(fun1);
    Pap s1b = Pap.ofFunction(fun1);
    Pap s2a = Pap.ofFunction(fun2);
    check("w10-meta-conc", failure.get() == null
        && s1a == s1b && s2a == Pap.ofFunction(fun2) && s1a != s2a,
        failure.get() == null ? "cache unstable" : failure.get());
  }

  /** ofFunction: zero-capture hit identity and argument faults. */
  private static void ofFunctionCache() {
    Info fun = funInfo("w10-meta-offun", 2, 1, 3);
    Pap p1 = Pap.ofFunction(fun);
    Pap p2 = Pap.ofFunction(fun);
    check("w10-meta-offun-hit", p1 == p2 && p1.arrayWordsOrNull().length == 0 && p1.arrayRefsOrNull().length == 0
        && p1.argReps().length == 0 && p1.arityLeft == 3 && p1.fun == fun,
        "miss or wrong payload");
    boolean faults = true;
    try {
      Pap.ofFunction(null);
      faults = false;
    } catch (IllegalArgumentException expected) {
      // Expected.
    }
    try {
      Pap.ofFunction(Pap.descriptor("w10-meta-offun-pap"));
      faults = false;
    } catch (IllegalArgumentException expected) {
      // Expected.
    }
    try {
      Pap.ofFunction(funInfo("w10-meta-offun-0", 0, 0, 0));
      faults = false;
    } catch (IllegalArgumentException expected) {
      // Expected.
    }
    check("w10-meta-offun-faults", faults, "missing ofFunction refusal");
  }
}
