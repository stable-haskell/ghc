// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Triad for {@link StaticPtrOps} (stable49): the direct {@code hs_spt_lookup}
 * / {@code hs_spt_key_count} / {@code hs_spt_keys} legs over the union of the
 * live MallocOps Con table and the deterministic StableTable backing.
 *
 * <p>Regression: previously {@code hs_spt_keys} enumerated only the Con
 * table while {@code hs_spt_key_count} counted the union, so a non-Con
 * insertion (StableTable-only) was counted but never enumerated. Positive:
 * Con registration round-trips identity, stable sorted key images decode
 * and truncate per native. Negative: null/miss keys answer nullAddr, a
 * managed key carrier and a non-closure referent refuse loudly, degenerate
 * {@code hs_spt_keys} arguments write nothing and answer 0.
 *
 * <p>Run: {@code java ghcjvm.rts.StaticPtrOps49Check}. One summary line.
 */
@SuppressWarnings("restricted")
public final class StaticPtrOps49Check {
  private StaticPtrOps49Check() {}

  private static int checks;

  private static final long W0 = 0x5350543439393031L;
  private static final long W1 = 0x7750343939386E6FL;

  private static final Info SPT_INFO =
      Info.constructor(
          "GHC.Internal.StaticPtr.StaticPtr",
          1,
          new byte[] {Abi.REP_WORD, Abi.REP_WORD, Abi.REP_REF});

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("StaticPtrOps49Check: " + name);
    }
    checks++;
  }

  private static Addr keyAddr(long w0, long w1, java.util.List<Object> keep) {
    NativeSegment seg = new NativeSegment(16);
    seg.setLong(0, w0);
    seg.setLong(8, w1);
    keep.add(seg);
    return Addr.nativeAddr(seg, 0);
  }

  private static java.util.Set<String> enumerated(int max, java.util.List<Object> keep) {
    NativeSegment out = new NativeSegment(Math.max(8L, (long) max * 8L));
    keep.add(out);
    int n = StaticPtrOps.hsSptKeys(Addr.nativeAddr(out, 0), max);
    java.util.Set<String> seen = new java.util.HashSet<>();
    for (int i = 0; i < n; i++) {
      long img = out.getLong((long) i * 8L);
      check("image 8-aligned nonzero", (img & 7L) == 0L && img != 0L);
      Addr ptr = out.addr(0).readAddrOff(i);
      seen.add(ptr.readInt64Off(0) + "/" + ptr.readInt64Off(1));
    }
    return seen;
  }

  private static boolean refuses(Runnable leg) {
    try {
      leg.run();
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: StaticPtrOps49Check");
    }
    java.util.List<Object> keep = new java.util.ArrayList<>();

    // Positive: Con registration (Con.make noteConstructed hook) round-trips.
    int base = StaticPtrOps.hsSptKeyCount();
    Con con = Con.make(SPT_INFO, new long[] {W0, W1}, new Object[] {"sp49"});
    check("count +1 for Con", StaticPtrOps.hsSptKeyCount() == base + 1);
    Addr hit = StaticPtrOps.hsSptLookup(keyAddr(W0, W1, keep));
    check("hit inverts to exact Con", HeapAddrOps.toValue(hit) == con);
    check("enumerated Con key", enumerated(base + 8, keep).contains(W0 + "/" + W1));

    // Regression: non-Con closure insertion is counted AND enumerated AND
    // resolves (old hs_spt_keys leg enumerated only the Con table).
    MVar mvar = new MVar();
    StablePtrOps.hsSptInsert(W0 + 1, W1, mvar);
    check("count +1 for non-Con", StaticPtrOps.hsSptKeyCount() == base + 2);
    check("enumerated non-Con key", enumerated(base + 8, keep).contains((W0 + 1) + "/" + W1));
    check(
        "non-Con lookup inverts",
        HeapAddrOps.toValue(StaticPtrOps.hsSptLookup(keyAddr(W0 + 1, W1, keep))) == mvar);
    Object viaForeign =
        MallocOps.invokeForeign(
            "hs_spt_keys", "addr,int32->int32",
            new Object[] {keyAddr(0, 0, keep), 0});
    check("foreign keys leg delegates (0 max)", ((Number) viaForeign).longValue() == 0L);

    // Positive: (0,0) fingerprint boundary + truncation.
    MallocOps.registerStaticPtr(0L, 0L, Con.make(SPT_INFO, new long[] {0L, 0L}, new Object[] {"z"}));
    check("zero key roundtrips", HeapAddrOps.toValue(StaticPtrOps.hsSptLookup(keyAddr(0, 0, keep))) instanceof Con);
    NativeSegment one = new NativeSegment(8);
    keep.add(one);
    check("truncate max=1", StaticPtrOps.hsSptKeys(Addr.nativeAddr(one, 0), 1) == 1);

    // Negative: null/miss answer nullAddr; managed key + non-closure refuse.
    check("miss is nullAddr", StaticPtrOps.hsSptLookup(keyAddr(W0 + 77, W1, keep)) == Addr.nullAddr());
    check("nullAddr key is nullAddr", StaticPtrOps.hsSptLookup(Addr.nullAddr()) == Addr.nullAddr());
    check("null carrier is nullAddr", StaticPtrOps.hsSptLookup(null) == Addr.nullAddr());
    Addr managed = HeapAddrOps.fromValue(con);
    check("managed key refuses", refuses(() -> StaticPtrOps.hsSptLookup(managed)));
    StablePtrOps.hsSptInsert(W0 + 2, W1, "not-a-closure");
    check(
        "non-closure referent refuses",
        refuses(() -> StaticPtrOps.hsSptLookup(keyAddr(W0 + 2, W1, keep))));

    try (NativeSegment shortBuf = new NativeSegment(7)) {
      check("truncated key", refuses(() -> StaticPtrOps.hsSptLookup(shortBuf.addr(0))));
      check("truncated output", refuses(() -> StaticPtrOps.hsSptKeys(shortBuf.addr(0), 1)));
    }

    // Negative: degenerate hs_spt_keys writes nothing, answers 0.
    NativeSegment buf = new NativeSegment(8);
    buf.setLong(0, 0x5151515151515151L);
    keep.add(buf);
    Addr bufAddr = Addr.nativeAddr(buf, 0);
    check("null out answers 0", StaticPtrOps.hsSptKeys(Addr.nullAddr(), 8) == 0);
    check("zero max answers 0", StaticPtrOps.hsSptKeys(bufAddr, 0) == 0);
    check("negative max answers 0", StaticPtrOps.hsSptKeys(bufAddr, -3) == 0);
    check("buffer untouched", buf.getLong(0) == 0x5151515151515151L);

    java.lang.ref.Reference.reachabilityFence(keep);
    System.out.println("staticptrops49-cases " + checks);
  }
}
