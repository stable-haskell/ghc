// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Wave 29AH gate: sub-{@code 2.0x} FFI ({@code unsafe-downcall} and {@code
 * foreignptr-finalize}) plus the cross-space {@code memcmp} intrinsic for
 * NoFib {@code shootout/k-nucleotide} {@code entryMatches}.
 *
 * <p>Covers {@link MallocOps#memcmpCrossSpace} across every carrier pair
 * ({@code ByteArray} x {@code ByteArray}, {@code ByteArray} x {@code
 * NativeSegment}, {@code NativeSegment} x {@code ByteArray}, {@code
 * NativeSegment} x {@code NativeSegment}, {@code STATIC} literals, and
 * pure-zero), unsigned byte-diff signedness ({@code 0x80} vs {@code 0x7f}),
 * {@code n = 0..64} alignments, the {@code k = 1, 2, 3, 4, 6, 12, 18} genome
 * shape, and fail-closed edges ({@code NULL}, overruns, closed segments,
 * raw absolute and {@code MANAGED} addresses, negative lengths), all against
 * an independent in-test oracle. The {@link Weak} single-C-finalizer
 * lifecycle keeps multi-finalizer LIFO order, {@code finalizeWeak#}
 * idempotency, prompt unlink, and dead-graph clearing (ADR 0019
 * reachability). Micro-timings print the new zero-alloc path against the
 * boxed legacy {@code memcmp} downcall and the scalar {@code
 * unsafe-downcall} shape.
 */
public final class Wave29AHFfiAndMemcmpCheck {
  private Wave29AHFfiAndMemcmpCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  /** Independent oracle: first differing unsigned byte difference, like C. */
  private static long refMemcmp(byte[] a, int ao, byte[] b, int bo, int n) {
    for (int i = 0; i < n; i++) {
      int x = a[ao + i] & 0xFF;
      int y = b[bo + i] & 0xFF;
      if (x != y) {
        return (long) (x - y);
      }
    }
    return 0L;
  }

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) ((i * 31 + seed) & 0xFF);
    }
    return out;
  }

  private static NativeSegment filledSegment(byte[] pat) {
    NativeSegment ns = new NativeSegment(pat.length);
    for (int i = 0; i < pat.length; i++) {
      ns.setByte(i, pat[i]);
    }
    return ns;
  }

  private static ByteArray filledArray(byte[] pat) {
    ByteArray ba = new ByteArray(pat.length, false);
    for (int i = 0; i < pat.length; i++) {
      ba.writeInt8(i, pat[i]);
    }
    return ba;
  }

  private static void expectRefused(String label, Runnable r, Class<? extends RuntimeException> kind) {
    try {
      r.run();
    } catch (RuntimeException e) {
      check(label, kind.isInstance(e), "wrong refusal: " + e);
      return;
    }
    check(label, false, "no refusal");
  }

  public static void main(String[] args) {
    byte[] pat = pattern(256, 7);
    NativeSegment nsA = filledSegment(pat);
    NativeSegment nsB = filledSegment(pat);
    ByteArray baA = filledArray(pat);
    byte[] lit = pattern(256, 7);

    // A. Carrier matrix x (offset, length) sweep against the oracle.
    for (int o0 = 0; o0 < 8; o0++) {
      for (int o1 = 0; o1 < 8; o1++) {
        for (int n = 0; n <= 64; n++) {
          long exp = refMemcmp(pat, o0, pat, o1, n);
          String tag = "o0=" + o0 + " o1=" + o1 + " n=" + n;
          check("segxseg:" + tag,
              MallocOps.memcmpCrossSpace(nsA.addr(o0), nsB.addr(o1), n) == exp, tag);
          check("baxba:" + tag,
              MallocOps.memcmpCrossSpace(baA, filledArray(pat), n) == refMemcmp(pat, 0, pat, 0, n),
              tag);
          check("baxseg:" + tag,
              MallocOps.memcmpCrossSpace(baA, nsB.addr(o1), n)
                  == refMemcmp(pat, 0, pat, o1, n),
              tag);
          check("segxba:" + tag,
              MallocOps.memcmpCrossSpace(nsA.addr(o0), filledArray(pat), n)
                  == refMemcmp(pat, o0, pat, 0, n),
              tag);
          check("staticxseg:" + tag,
              MallocOps.memcmpCrossSpace(Addr.box(lit, o0), nsB.addr(o1), n) == exp, tag);
          check("segxstatic:" + tag,
              MallocOps.memcmpCrossSpace(nsA.addr(o0), Addr.box(lit, o1), n) == exp, tag);
          check("staticxstatic:" + tag,
              MallocOps.memcmpCrossSpace(Addr.box(lit, o0), Addr.box(lit, o1), n) == exp, tag);
        }
      }
    }

    // B. Unsigned signedness: 0x80 sorts above 0x7f.
    ByteArray hi = filledArray(new byte[] {(byte) 0x80});
    ByteArray lo = filledArray(new byte[] {(byte) 0x7F});
    check("unsigned:80>7f", MallocOps.memcmpCrossSpace(hi, lo, 1) == 1L, "got sign");
    check("unsigned:7f<80", MallocOps.memcmpCrossSpace(lo, hi, 1) == -1L, "got sign");
    byte[] twelveA = pattern(12, 1);
    byte[] twelveB = pattern(12, 1);
    twelveB[5] = (byte) (twelveB[5] + 1);
    NativeSegment ns12a = filledSegment(twelveA);
    NativeSegment ns12b = filledSegment(twelveB);
    check("firstdiff:idx5",
        MallocOps.memcmpCrossSpace(ns12a.addr(0), ns12b.addr(0), 12)
            == refMemcmp(twelveA, 0, twelveB, 0, 12),
        "twelve");
    check("firstdiff:zero", refMemcmp(twelveA, 0, twelveB, 0, 5) == 0L, "prefix");

    // C. k-nucleotide genome shape: pinned-view-like NATIVE Addr at interior
    // offsets vs malloc'd k-mer NATIVE Addr, k = 1, 2, 3, 4, 6, 12, 18.
    byte[] genome = new byte[4000];
    for (int i = 0; i < genome.length; i++) {
      genome[i] = (byte) "ACGT".charAt(i & 3);
    }
    NativeSegment nsG = filledSegment(genome);
    int[] ks = {1, 2, 3, 4, 6, 12, 18};
    int[] starts = {0, 7, 100, 1000, 3999 - 18};
    for (int k : ks) {
      for (int st : starts) {
        NativeSegment kmer = new NativeSegment(k);
        for (int i = 0; i < k; i++) {
          kmer.setByte(i, genome[st + i]);
        }
        Addr g = nsG.addr(st);
        Addr m = kmer.addr(0);
        check("knuc:eq:k=" + k + ":st=" + st,
            MallocOps.memcmpCrossSpace(g, m, k) == 0L, "missed k-mer");
        int flip = k / 2;
        byte was = genome[st + flip];
        byte flipped = was == (byte) 'A' ? (byte) 'C' : (byte) 'A';
        kmer.setByte(flip, flipped);
        byte[] mutated = new byte[k];
        for (int i = 0; i < k; i++) {
          mutated[i] = (i == flip) ? flipped : genome[st + i];
        }
        long exp = refMemcmp(genome, st, mutated, 0, k);
        check("knuc:diff:k=" + k + ":st=" + st,
            exp != 0L && MallocOps.memcmpCrossSpace(g, m, k) == exp, "bad diff");
        MallocOps.free(m);
      }
    }

    // D. Fail-closed edges.
    check("edge:n0-null", MallocOps.memcmpCrossSpace(null, null, 0) == 0L, "n=0");
    check("edge:n0-seg", MallocOps.memcmpCrossSpace(nsA.addr(200), nsB.addr(200), 0) == 0L, "n=0");
    expectRefused("edge:null", () -> MallocOps.memcmpCrossSpace(null, nsB.addr(0), 4),
        IndexOutOfBoundsException.class);
    expectRefused("edge:purezero", () -> MallocOps.memcmpCrossSpace(Addr.nullAddr(), nsB.addr(0), 4),
        IndexOutOfBoundsException.class);
    expectRefused("edge:overrun",
        () -> MallocOps.memcmpCrossSpace(nsA.addr(250), nsB.addr(0), 16),
        IndexOutOfBoundsException.class);
    expectRefused("edge:base-outside",
        () -> MallocOps.memcmpCrossSpace(nsA.addr(257), nsB.addr(0), 1L),
        IndexOutOfBoundsException.class);
    expectRefused("edge:static-overrun",
        () -> MallocOps.memcmpCrossSpace(Addr.box(lit, 255), nsB.addr(0), 3),
        IndexOutOfBoundsException.class);
    // STATIC NUL terminator: one past the 2-byte payload reads as 0.
    byte[] ab = new byte[] {(byte) 'A', (byte) 'B'};
    NativeSegment nsAb0 = filledSegment(new byte[] {(byte) 'A', (byte) 'B', (byte) 0});
    check("edge:static-nul",
        MallocOps.memcmpCrossSpace(Addr.box(ab, 0), nsAb0.addr(0), 3) == 0L, "nul");
    NativeSegment doomed = filledSegment(new byte[] {1, 2, 3, 4});
    Addr doomedAddr = doomed.addr(0);
    MallocOps.free(doomedAddr);
    expectRefused("edge:closed", () -> MallocOps.memcmpCrossSpace(doomedAddr, nsB.addr(0), 2),
        IllegalStateException.class);
    expectRefused("edge:rawabs",
        () -> MallocOps.memcmpCrossSpace(Addr.pure(0x1000L), nsB.addr(0), 2),
        IllegalStateException.class);
    Info isInfo = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    Con.W1 wkey = new Con.W1(isInfo, 42L);
    Addr managed = HeapAddrOps.fromValue(wkey);
    check("edge:managed-shape", managed.profile() == Addr.Profile.MANAGED, "profile");
    expectRefused("edge:managed", () -> MallocOps.memcmpCrossSpace(managed, nsB.addr(0), 2),
        IllegalStateException.class);
    expectRefused("edge:unsupported",
        () -> MallocOps.memcmpCrossSpace("not-an-addr", nsB.addr(0), 2),
        IllegalStateException.class);
    expectRefused("edge:negative", () -> MallocOps.memcmpCrossSpace(nsA.addr(0), nsB.addr(0), -1L),
        IllegalStateException.class);
    expectRefused("edge:ba-overrun",
        () -> MallocOps.memcmpCrossSpace(baA, nsB.addr(0), 257L),
        IndexOutOfBoundsException.class);

    // E. Weak single-C-finalizer lifecycle: LIFO, idempotency, prompt
    // unlink, dead-graph clearing (ADR 0019 reachability).
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Weak.resetForTest();
    int baseSize = Weak.registrySize();
    ByteArray wval = ByteArray.wrapWords(new long[] {1L, 2L}, 16);
    check("weak:mk", Weak.mkNoFinalizer(f, wkey, wval) == Abi.RETURN, "mk");
    Weak w = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    check("weak:addC1",
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w) == Abi.RETURN
            && f.w[0] == 1L && w.cFinalizerCount() == 1,
        "addC1");
    check("weak:addC2",
        Weak.addC(f, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w) == Abi.RETURN
            && f.w[0] == 1L && w.cFinalizerCount() == 2,
        "addC2");
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(w);
    check("weak:lifo",
        peek.size() == 2 && peek.get(0).fp == free && peek.get(1).fp == release, "order");
    check("weak:live", Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 1L && f.r[0] == wval, "live");
    check("weak:finalize",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "finalize");
    check("weak:prompt-unlink", Weak.registrySize() == baseSize, "size");
    check("weak:cleared", w.key() == null && w.value() == null && w.action() == null, "triple");
    check("weak:idem",
        Weak.finalizeExplicit(f, w) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "idem");
    check("weak:dead", Weak.deRef(f, w) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
        "dead");
    check("weak:addC-dead",
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w) == Abi.RETURN
            && f.w[0] == 0L && Weak.peekCFinalizers(w).isEmpty(),
        "addCdead");
    // Single-finalizer fast path: exactly one C finalizer, no Haskell action.
    check("weak:mk2", Weak.mkNoFinalizer(f, wkey, wval) == Abi.RETURN, "mk2");
    Weak w2 = (Weak) f.r[0];
    check("weak:addC-single",
        Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w2) == Abi.RETURN,
        "single");
    check("weak:single-count", w2.cFinalizerCount() == 1, "count");
    check("weak:single-fin",
        Weak.finalizeExplicit(f, w2) == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY
            && Weak.registrySize() == baseSize,
        "single-fin");

    // F. Micro-timings: new zero-alloc path vs the boxed legacy memcmp
    // downcall, plus the scalar unsafe-downcall shape (libc abs).
    NativeSegment tA = filledSegment(pattern(64, 3));
    NativeSegment tB = filledSegment(pattern(64, 3));
    Addr ta = tA.addr(0);
    Addr tb = tB.addr(8);
    long exp12 = refMemcmp(pattern(64, 3), 0, pattern(64, 3), 8, 12);
    int warm = 20000;
    int iters = 100000;
    for (int i = 0; i < warm; i++) {
      MallocOps.memcmpCrossSpace(ta, tb, 12);
    }
    long t0 = System.nanoTime();
    long acc = 0L;
    for (int i = 0; i < iters; i++) {
      acc += MallocOps.memcmpCrossSpace(ta, tb, 12);
    }
    long t1 = System.nanoTime();
    check("perf:crossspace", acc == exp12 * (long) iters, "acc=" + acc);
    double crossNs = (double) (t1 - t0) / iters;
    Object[] boxedArgs = new Object[] {ta, tb, 12L};
    for (int i = 0; i < warm; i++) {
      MallocOps.invokeForeign("memcmp", "addr,addr,word64->int32", boxedArgs);
    }
    long t2 = System.nanoTime();
    long accBox = 0L;
    for (int i = 0; i < iters; i++) {
      Object res = MallocOps.invokeForeign("memcmp", "addr,addr,word64->int32", boxedArgs);
      accBox += ((Number) res).longValue();
    }
    long t3 = System.nanoTime();
    check("perf:boxed", accBox == exp12 * (long) iters, "accBox=" + accBox);
    double boxedNs = (double) (t3 - t2) / iters;
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("perf:abs-plan", absPlan != null, "no abs plan");
    for (int i = 0; i < warm; i++) {
      MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -7L);
    }
    long t4 = System.nanoTime();
    long accAbs = 0L;
    for (int i = 0; i < iters; i++) {
      accAbs += MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -7L - (i & 1));
    }
    long t5 = System.nanoTime();
    check("perf:abs", accAbs == 7L * ((iters + 1) / 2) + 8L * (iters / 2), "accAbs=" + accAbs);
    double absNs = (double) (t5 - t4) / iters;
    System.out.println("w29ah: memcmpCrossSpace n=12 segxseg: " + String.format("%.1f", crossNs)
        + " ns/op; boxed legacy memcmp: " + String.format("%.1f", boxedNs)
        + " ns/op; unsafe-downcall abs(int32): " + String.format("%.1f", absNs) + " ns/op");

    System.out.println("Wave29AHFfiAndMemcmpCheck: " + passed + " checks passed");
  }
}
